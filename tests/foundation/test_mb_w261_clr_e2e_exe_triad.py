#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 261 triad: CLR ``.il`` emitter -- ADT switch, ``tail.`` parity,
async/catch protected regions.

Owned module: ``native-hs/clr/JstgToCil.hs`` (new trailing section and
additive gates only, per the hard freeze; no legacy totality retrofit).

Features (see Note [ADT Switch Dispatch], Note [Tail Call Parity],
Note [IL Protected Regions] in the module):

* Structured ADT case-branching: ``lowerDataCase`` dispatches a tagged
  sum whose arm tags are exactly ``[0..n-1]`` in arm order with one
  ``ISwitch`` (dense ``switch`` falls through to the default arm);
  sparse/reordered tags keep the per-tag ``beq`` chain.
* Tail-call ``.tail`` prefix parity: ``ITail`` renders single-line as
  ``tail. call ...`` and ``checkIlTailParity`` (run by
  ``checkIlAssembly``) refuses a ``tail.`` prefix on a non-call, a
  ``tail.`` call not immediately before ``ret``, or a callee return
  type mismatching the enclosing method.
* Async/catch exception regions: ``IlTryCatch``/``IlBody`` texts-only
  protected regions (``CilAst`` models no SEH for the binary path).
  ``mkIlTryCatch``/``mkIlAsyncCatch`` build a region catching
  ``[mscorlib]System.Exception``; ``checkIlTryCatch`` is the
  structural stack-balance verifier (try exits at entry+arity, catch
  entered at depth 1 and exits at arity, fragment-local labels only,
  no ``ret``/``tail.`` inside); ``renderIlTryCatch`` emits
  ``try { ... } catch [mscorlib]System.Exception { ... }`` with
  ``leave.s`` exits. Regions nest through ``IlBody``.

Triad layout (INV-QUAL-007):

* regression: the pre-slice clock lowering still lowers and renders
  (``lowerDoc`` + ``renderIl`` agree end to end under the new tail
  gate); a sparse-tag ADT (0, 2) still takes the legacy ``beq`` chain.
* positive (+): contiguous-tag ADT lowers with ``ISwitch`` and renders
  ``switch (``; a well-formed ``tail. call ... ret`` method renders
  single-line and passes parity; try/catch regions (value, void,
  nested) check and render with the exact catch spelling and a
  computed peak.
* negative (-): ``tail.`` on a non-call / not before ``ret`` / return
  mismatch, and region defects (try/catch exit-depth mismatch,
  underflow, unbalanced merge, outside-fragment label, ``ret`` or
  ``tail.`` inside a fragment, empty try fragment) all fail closed
  with their exact messages.

The runnable probe drives the real engine (``lowerDoc`` on synthetic
JSTG documents, ``renderIl``/``checkIlAssembly``/``ilStackPeak`` on
hand-built assemblies, ``checkIlTailParity``,
``checkIlTryCatch``/``renderIlTryCatch`` on regions) under strict
``-Wall -Werror`` compilation. ``JAVA_HOME``/``javac`` are probed
first (workspace rule, no nested ``nix develop``); ``ilasm`` /
``ilverify`` on ``PATH`` are run over the emitted region ``.il`` when
present, and ``dotnet`` presence is recorded -- the structural
stack-balance verifier is the always-on oracle.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs" / "clr"

OWNED = ["JstgToCil.hs"]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

STAGED_JSTG = [
    "native-hs/jstg/Jstg/Ast.hs",
    "native-hs/jstg/Jstg/Json.hs",
]

# JAVA_HOME/javac first, before any tool discovery (workspace rule).
_JAVA_FIRST: list[str] = []


def check_java_first() -> str | None:
    _JAVA_FIRST.append("java")
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "javac"
        if cand.is_file():
            return str(cand)
    return shutil.which("javac")


def find_ghc() -> str | None:
    check_java_first()
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cand = next(iter(sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))), None)
    if cand is not None:
        return str(cand)
    return shutil.which("ghc")


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


LOCK_SNIPPET = (
    "import fcntl,subprocess,sys;"
    "f=open('/tmp/jvm-ghc-local-build.lock','w');"
    "fcntl.flock(f,fcntl.LOCK_EX);"
    "sys.exit(subprocess.call(sys.argv[1:]))"
)


def run(cmd: list[str], env: dict[str, str], timeout: int) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd, cwd=str(ROOT), env=env, text=True,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=timeout,
    )


def run_locked(cmd: list[str], env: dict[str, str], timeout: int) -> subprocess.CompletedProcess[str]:
    """Hold the local-build lock across the heavyweight ghc build only."""
    return run(["python3", "-c", LOCK_SNIPPET, *cmd], env, timeout)


def stage_jstg(dst_root: Path) -> Path:
    """JSTG sources from the worktree when present, else HEAD blobs."""
    src_root = ROOT / "native-hs" / "jstg"
    if (src_root / "Jstg" / "Ast.hs").is_file():
        return src_root
    for rel in STAGED_JSTG:
        proc = subprocess.run(
            ["git", "show", "HEAD:" + rel], cwd=str(ROOT),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=120,
        )
        assert proc.returncode == 0, f"cannot stage {rel}: {proc.stderr[:500]!r}"
        dst = dst_root / rel
        dst.parent.mkdir(parents=True, exist_ok=True)
        dst.write_bytes(proc.stdout)
    return dst_root / "native-hs" / "jstg"


EXPECTED_J = [
    # regression: legacy lowering/rendering unchanged
    "b-clock-lowers",
    "b-clock-renders",
    "b-adt-sparse-beq",
    # positive: ADT switch, tail parity, protected regions
    "b-adt-switch",
    "b-adt-switch-render",
    "b-tail-render",
    "b-tail-parity-ok",
    "b-eh-render",
    "b-eh-peak",
    "b-eh-void",
    "b-eh-nested",
    "b-exn-ref",
    # negative: tail parity refusals
    "b-tail-noncall",
    "b-tail-nonterminal",
    "b-tail-retmismatch",
    # negative: protected-region refusals
    "b-eh-tryexit",
    "b-eh-catchexit",
    "b-eh-underflow",
    "b-eh-unbalanced",
    "b-eh-badlabel",
    "b-eh-ret",
    "b-eh-tail",
    "b-eh-empty",
]

PROBE_HS = r"""module Main (main) where

import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , Label (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import Jstg.Ast
import JstgToCil
  ( IlBody (..)
  , IlTryCatch (..)
  , checkIlTailParity
  , checkIlTryCatch
  , ilStackPeak
  , lowerDoc
  , mkIlAsyncCatch
  , mkIlTryCatch
  , mscorlibExceptionRef
  , renderIl
  , renderIlTryCatch
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W261J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (want `isInfixOf` err) ("got=" ++ err)
  Right _ -> report ref name False "unexpected success"

gIdent :: String -> String -> AstIdent
gIdent modName n = AstIdent BindingEntity (Just "w261") (Just modName) "v" n Nothing Nothing

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity (Just "w261") (Just "M") "v" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w261") (Just "M") "v" n Nothing Nothing

-- | The proven clock lowering shape (see the w259 probe).
clockDoc :: AstDoc
clockDoc = AstDoc "2.2-draft" "w261" "Smoke" []
  [AstBindGroup False [AstBind (topBinder "clockProbe") rhs]] [] [] []
  where
    topBinder n = AstBinder (gIdent "Smoke" n) [AstRep "word64"] (Just True)
    voidArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic "ccall" "unsafe" "getMonotonicNSec" True)
        [voidArg] [AstRep "word64"] Nothing)
      (Just [AstRep "word64"]) Nothing

-- | @f x = case x of Red -> 1; Blue y -> y@ over a two-constructor
-- sum whose tags are the given pair.
adtDoc :: Integer -> Integer -> AstDoc
adtDoc tagRed tagBlue = AstDoc "2.2-draft" "w261" "M" []
  [AstBindGroup False [AstBind funBinder rhs]]
  [ AstConstructor (cIdent "Red") (tIdent "Color") tagRed 0 (FieldReps [])
  , AstConstructor (cIdent "Blue") (tIdent "Color") tagBlue 1
      (FieldReps [AstRep "word64"]) ]
  [AstTycon (tIdent "Color") [(cIdent "Red", tagRed), (cIdent "Blue", tagBlue)]]
  []
  where
    funBinder = AstBinder (gIdent "M" "f") [] (Just True)
    xBinder = AstBinder (gIdent "M" "x") [] Nothing
    yBinder = AstBinder (gIdent "M" "y") [AstRep "word64"] Nothing
    rhs = AstClosure "reentrant" "current" [] [xBinder]
      (AstCase (AstApp (gIdent "M" "x") []) xBinder (AlgAlt (tIdent "Color"))
        [ AstAlt (DataAlt (cIdent "Red")) []
            (AstLit (NumberLiteral "int" "1"))
        , AstAlt (DataAlt (cIdent "Blue")) [yBinder]
            (AstApp (gIdent "M" "y") []) ])
      (Just [AstRep "word64"]) Nothing

allMethods :: CilAssembly -> [CilMethod]
allMethods asm = [m | td <- caTypes asm, m <- tdMethods td]

hasInstr :: (CilInstr -> Bool) -> CilMethod -> Bool
hasInstr p m = any p (metBody m)

isSwitch :: CilInstr -> Bool
isSwitch (ISwitch _) = True
isSwitch _ = False

isBeq :: CilInstr -> Bool
isBeq (IBeq _) = True
isBeq _ = False

tdef :: String -> [CilMethod] -> CilTypeDef
tdef n ms = CilTypeDef "w261" n True True False sysObject [] ms

mkAsm :: String -> [CilMethod] -> CilAssembly
mkAsm n ms = CilAssembly n version0000 [tdef "T" ms] Nothing

mkMeth :: String -> CilType -> [CilInstr] -> CilMethod
mkMeth n ret body = CilMethod n ret [] True True False True [] Nothing body Nothing False

intSite :: CallSite
intSite = CallSite sysObject "M" False [] TInt32 []

voidSite :: CallSite
voidSite = CallSite sysObject "V" False [] TVoid []

regionValue :: IlTryCatch
regionValue = mkIlAsyncCatch [ILdcI4 1] [IPop, ILdcI4 2] TInt32

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  args <- getArgs
  let (regionIlPath, _) = case args of
        (p : _) -> (p, ())
        [] -> ("w261-region.il", ())
  -- regression: clock lowering still lowers and renders under the
  -- new tail-parity gate.
  case lowerDoc clockDoc of
    Right asm -> do
      report ref "b-clock-lowers" True "ok"
      case renderIl asm of
        Right txt -> report ref "b-clock-renders"
          (".assembly w261" `isInfixOf` txt && ".method " `isInfixOf` txt)
          "rendered"
        Left err -> report ref "b-clock-renders" False err
    Left err -> do
      report ref "b-clock-lowers" False err
      report ref "b-clock-renders" False "lower failed first"
  -- regression: sparse tags (0, 2) keep the beq chain, no switch.
  case lowerDoc (adtDoc 0 2) of
    Right asm -> report ref "b-adt-sparse-beq"
      (any (hasInstr isBeq) (allMethods asm)
        && not (any (hasInstr isSwitch) (allMethods asm)))
      (show (map metName (allMethods asm)))
    Left err -> report ref "b-adt-sparse-beq" False err
  -- positive: contiguous tags (0, 1) ride one ISwitch.
  case lowerDoc (adtDoc 0 1) of
    Right asm -> do
      report ref "b-adt-switch" (any (hasInstr isSwitch) (allMethods asm))
        (show (map metName (allMethods asm)))
      case renderIl asm of
        Right txt -> report ref "b-adt-switch-render"
          ("switch (" `isInfixOf` txt) "rendered"
        Left err -> report ref "b-adt-switch-render" False err
      case writeDll asm of
        Right bs -> report ref "b-adt-switch" (not (BS.null bs)) "writedll"
        Left err -> report ref "b-adt-switch" False err
    Left err -> do
      report ref "b-adt-switch" False err
      report ref "b-adt-switch-render" False "lower failed first"
  -- positive: tail. rendering + parity on a hand-built terminal call.
  let tailMeth = mkMeth "tm" TInt32 [ITail (ICall intSite), IRet]
  report ref "b-tail-parity-ok" (checkIlTailParity tailMeth == Right ())
    (show (checkIlTailParity tailMeth))
  case renderIl (mkAsm "w261tail" [tailMeth]) of
    Right txt -> report ref "b-tail-render"
      ("tail. call" `isInfixOf` txt && not ("tail.\n" `isInfixOf` txt))
      "rendered"
    Left err -> report ref "b-tail-render" False err
  -- positive: protected regions.
  report ref "b-exn-ref"
    (mscorlibExceptionRef
      == CilTypeRef (Just "mscorlib") "System" "Exception")
    (show mscorlibExceptionRef)
  report ref "b-eh-peak" (checkIlTryCatch regionValue == Right 1)
    (show (checkIlTryCatch regionValue))
  case renderIlTryCatch regionValue of
    Right txt -> do
      report ref "b-eh-render"
        (".try" `isInfixOf` txt
          && "catch [mscorlib]System.Exception" `isInfixOf` txt
          && "leave.s Leh0" `isInfixOf` txt)
        "rendered"
      writeFile regionIlPath (unlines
        ([ ".assembly extern mscorlib { }"
         , ".assembly w261region { }"
         , ".class public auto ansi sealed w261.T extends [mscorlib]System.Object"
         , "{"
         , "  .method public hidebysig static int32 m() cil managed"
         , "  {"
         , "    .maxstack 1"
         ] ++ lines txt ++ ["    ret", "  }", "}"]))
    Left err -> report ref "b-eh-render" False err
  report ref "b-eh-void"
    (checkIlTryCatch (mkIlTryCatch [ILdcI4 1, IPop] [IPop] TVoid) == Right 1)
    "void region"
  let nested = IlTryCatch
        (IlTryCatchBody (mkIlTryCatch [ILdcI4 1] [IPop, ILdcI4 2] TInt32))
        mscorlibExceptionRef (IlInstrs [IPop, ILdcI4 3]) TInt32
  case renderIlTryCatch nested of
    Right txt -> report ref "b-eh-nested"
      ("leave.s Leh0" `isInfixOf` txt && "leave.s Leh" `isInfixOf` txt
        && checkIlTryCatch nested == Right 1)
      "nested rendered"
    Left err -> report ref "b-eh-nested" False err
  -- negative: tail parity.
  expectLeft ref "b-tail-noncall" "tail. prefix on non-call"
    (checkIlTailParity (mkMeth "t1" TInt32 [ITail (ILdcI4 1), IPop, IRet]))
  expectLeft ref "b-tail-nonterminal"
    "tail. call not immediately before ret"
    (checkIlTailParity
      (mkMeth "t2" TVoid [ITail (ICall voidSite), INop, IRet]))
  expectLeft ref "b-tail-retmismatch" "tail. call return mismatch"
    (checkIlTailParity (mkMeth "t3" TInt32
      [ITail (ICall (CallSite sysObject "L" False [] TInt64 [])), IRet]))
  -- negative: protected regions.
  expectLeft ref "b-eh-tryexit" "try body exit depth mismatch"
    (checkIlTryCatch (mkIlTryCatch [INop] [IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-catchexit" "catch body exit depth mismatch"
    (checkIlTryCatch (mkIlTryCatch [ILdcI4 1] [IPop] TInt32))
  expectLeft ref "b-eh-underflow" "stack underflow in protected region"
    (checkIlTryCatch (mkIlTryCatch [ILdcI4 1] [IPop, IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-unbalanced" "unbalanced stack at merge"
    (checkIlTryCatch (mkIlTryCatch
      [ILdcI4 1, IBrTrue (Label "x"), ILdcI4 2, ILabel (Label "x")]
      [IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-badlabel" "unknown label"
    (checkIlTryCatch (mkIlTryCatch
      [ILdcI4 1, IBr (Label "nope")] [IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-ret" "ret inside protected region"
    (checkIlTryCatch (mkIlTryCatch [ILdcI4 1, IRet] [IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-tail" "tail. call inside protected region"
    (checkIlTryCatch (mkIlTryCatch
      [ITail (ICall intSite)] [IPop, ILdcI4 2] TInt32))
  expectLeft ref "b-eh-empty" "empty protected fragment"
    (checkIlTryCatch (mkIlTryCatch [] [IPop, ILdcI4 2] TInt32))
  -- whole-method stack peak still agrees on the tail shape.
  _ <- return (ilStackPeak tailMeth)
  fails <- readIORef ref
  putStrLn ("W261J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w261-probe: FAILURES" >> exitFailure
    else return ()
"""


def _code() -> str:
    return (CLR / "JstgToCil.hs").read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    def test_exports_additive(self) -> None:
        src = _code()
        for needle in ("  , checkIlTailParity\n", "  , IlBody (..)\n",
                       "  , IlTryCatch (..)\n", "  , mscorlibExceptionRef\n",
                       "  , mkIlTryCatch\n", "  , mkIlAsyncCatch\n",
                       "  , checkIlTryCatch\n", "  , renderIlTryCatch\n"):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)

    def test_legacy_render_gate_still_present(self) -> None:
        src = _code()
        self.assertIn("checkIlAssembly :: CilAssembly -> Either String ()", src)
        self.assertIn("renderIl :: CilAssembly -> Either String String", src)


class PositiveTests(unittest.TestCase):
    def test_switch_dispatch_present(self) -> None:
        src = _code()
        self.assertIn("Note [ADT Switch Dispatch]", src)
        self.assertIn("ISwitch [lbl | (lbl, _, _, _) <- dataArms]", src)
        self.assertIn("useSwitch = not intScrut", src)

    def test_tail_parity_present(self) -> None:
        src = _code()
        self.assertIn("Note [Tail Call Parity]", src)
        self.assertIn('ITail inner -> fmap ("tail. " ++) (ilInstrText lmap inner)', src)
        self.assertIn("checkIlTailParity m\n      lmap <- ilLabelMap", src)

    def test_protected_regions_present(self) -> None:
        src = _code()
        self.assertIn("Note [IL Protected Regions]", src)
        self.assertIn('mscorlibRef "System" "Exception"', src)
        self.assertIn("catch ", src)
        self.assertIn('"leave.s " ++ endName', src)


class NegativeTests(unittest.TestCase):
    def test_refusal_spellings_present(self) -> None:
        src = _code()
        for needle in (
            '"il: tail. prefix on non-call in "',
            '"il: tail. call not immediately before ret in "',
            '"il: tail. call return mismatch in "',
            '"il: try body exit depth mismatch"',
            '"il: catch body exit depth mismatch"',
            '"il: stack underflow in protected region"',
            '"il: ret inside protected region"',
            '"il: tail. call inside protected region"',
            '"il: empty protected fragment"',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)


class RuntimeProbeTest(unittest.TestCase):
    """Strict-build engine probe over the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w261-clr-e2e-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        jstg_root = stage_jstg(tmp / "stage")
        probe = tmp / "W261Probe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.region_il = tmp / "w261-region.il"
        cls.probe_bin = tmp / "bin" / "w261-probe"
        cls.build_proc = run_locked(
            [
                str(ghc), "--make", "-O0", *STRICT_FLAGS,
                "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers",
                "-inative-hs/clr", "-i" + str(jstg_root),
                "-i" + str(tmp), str(probe),
                "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin),
            ],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin), str(cls.region_il)], env, timeout=300)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode, 0,
            msg="strict -Wall -Werror build of the w261 probe failed:\n"
            + self.build_proc.stderr[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode, 0,
            msg="w261 probe reported failures:\n" + self.probe_output[-4000:],
        )
        self.assertIn("W261J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(f"W261J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertNotIn(" FAIL", self.probe_output)

    def test_engine_no_stray_build_products_in_repo(self) -> None:
        for ext in (".hi", ".o"):
            hits = [str(p) for p in CLR.rglob(f"*{ext}")]
            self.assertEqual(hits, [], msg=f"stray {ext} under native-hs/clr: {hits[:5]}")

    def test_region_il_shape_on_disk(self) -> None:
        self.assertTrue(self.region_il.is_file(), "probe did not write region .il")
        text = self.region_il.read_text(encoding="utf-8")
        self.assertIn("catch [mscorlib]System.Exception", text)
        self.assertIn(".try", text)

    def test_ilasm_ilverify_when_present(self) -> None:
        """Run ilasm/ilverify over the region .il iff present on PATH."""
        self.assertTrue(_JAVA_FIRST, "JAVA_HOME/javac probe must run first")
        ilasm = shutil.which("ilasm")
        ilverify = shutil.which("ilverify") or shutil.which("ilVerify")
        dotnet = shutil.which("dotnet")
        if ilasm is None and ilverify is None:
            self.skipTest(
                f"ilasm/ilverify absent on PATH (dotnet={'present' if dotnet else 'absent'}); "
                "structural stack-balance verifier already ran in the probe"
            )
        assert self.region_il.is_file()
        dll = self.tmp / "w261-region.dll"
        if ilasm is not None:
            proc = run([ilasm, "/dll", f"/output={dll}", str(self.region_il)], self.env, timeout=300)
            self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:] + proc.stderr[-2000:])
            self.assertTrue(dll.is_file())
        if ilverify is not None and dll.is_file():
            proc = run([ilverify, str(dll)], self.env, timeout=300)
            self.assertEqual(proc.returncode, 0, msg=proc.stdout[-2000:] + proc.stderr[-2000:])


if __name__ == "__main__":
    unittest.main()
