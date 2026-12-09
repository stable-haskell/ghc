#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 259 task 14 triad: real CLR ``.il`` / CIL emission end to end.

Strengthens the Day-1 CIL backend in the owned ``native-hs/clr/``
module ``JstgToCil`` with an Ecma-335 ilasm text renderer plus a
fail-closed structural/stack-balance checker (INV-QUAL-002), covered
by an INV-QUAL-007 ``+`` / ``-`` / regression triad.

Owned ``native-hs/clr/`` module: ``JstgToCil`` (new trailing section
only, per the hard freeze; no totality/foldl retrofit of legacy
code). New exports: ``renderIl``, ``checkIlAssembly``,
``ilStackPeak``.

Defects fixed in this slice (the renderer/checker are new
capability, and the triad pins their exact failure modes):

* No ``.il`` text emission existed: ``CilAssembly`` could only leave
  the backend as encoded PE bytes, so ilasm/CoreCLR metadata syntax
  (``.assembly`` / ``.class`` / ``.method`` / ``.maxstack`` / typed
  ``.locals``) was never exercised. ``renderIl`` now renders the
  whole Day-1 instruction set, including the ``GhcMVar``
  blocking-take cell, the ``CatchFrame`` / ``Fault`` exception
  helpers (``newobj`` + ``throw``), the per-assembly ``PapApplyK``
  dispatchers, and native ``pinvokeimpl`` leaves.
* No standalone stack-balance oracle existed outside the binary
  encoder. ``ilStackPeak`` computes the evaluation-stack peak with
  the writer's worklist discipline and fails closed on underflow,
  unbalanced merges, ``ret`` height mismatches, unknown labels, and
  empty bodies; ``checkIlAssembly`` adds name, duplicate-type,
  extern, operand-range, and entrypoint gates.
* Tool discovery never covered the ``ilasm`` / ``ilverify`` leg.
  This test probes ``PATH`` then the nix store for ``dotnet`` /
  ``ilasm`` / ``ilverify`` (``JAVA_HOME`` / ``javac`` first, and no
  nested ``nix develop`` anywhere), runs real ``ilasm`` assembly and
  ``ilverify`` verification when the tools are present, and
  otherwise proves the fallback: the fail-closed checker plus
  ``writeDll`` / ``verifyDll`` / ``maxStackVerify`` agreement over
  the same lowered assembly.

Triad layout (INV-QUAL-007):

* regression: the pre-slice lowering still succeeds and now also
  renders (``lowerDoc`` accepts the clock probe; the text carries
  ``.assembly`` / ``.class`` / ``.method`` / ``.maxstack`` /
  ``.assembly extern`` plus the ``GhcMVar`` / ``PapApply0`` /
  ``throw`` / ``Fault`` runtime shape and typed ``.locals``; the
  same assembly still encodes via ``writeDll``).
* positive (+): a known body peaks exactly (``ldc,ldc,add,ret`` is
  2 and renders ``.maxstack 2``); every lowered method's computed
  peak agrees with its rendered ``.maxstack``; ``verifyDll``
  accepts the bytes; ``maxStackVerify`` computed == declared for
  every method; ``throw``, ``pinvokeimpl`` (cdecl), quoted names,
  and ``.entrypoint`` render.
* negative (-): empty assembly names, empty bodies, stack
  underflow, unbalanced merges, unknown/duplicate labels, ``ret``
  height mismatches, pinned-``.maxstack`` disagreement, out-of-range
  locals, unquotable identifiers, dangling entrypoints, bodies on
  ``pinvoke`` leaves, and unknown calling conventions all refuse
  closed with their exact messages.

The runnable probe drives the real lowering engine through the
public interface (``lowerDoc`` on a synthetic JSTG doc,
``renderIl`` / ``ilStackPeak`` / ``checkIlAssembly`` on real and
hand-built assemblies, ``writeDll`` / ``verifyDll`` /
``maxStackVerify``). Strict ``-Wall -Werror`` compilation of the
probe on GHC 9.14 is the compile gate. No ``nix develop`` is used:
the probe builds with the pinned ``ghc-9.14`` store binary directly
(or ``PINNED_GHC914`` / ``PINNED_GHC`` / ``PATH``), so nested Nix
evaluation inside an active Nix shell cannot occur.
"""
from __future__ import annotations

import glob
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

# Ordered discovery log: the JAVA_HOME/javac check must precede any
# nix-store probing (workspace rule for Java/Nix tests).
_ORDER: list[str] = []


def check_java_first() -> str | None:
    """Record the Java check first; return the javac path if any."""
    _ORDER.append("java")
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "javac"
        if cand.is_file():
            return str(cand)
    return shutil.which("javac")


def find_ghc914() -> str | None:
    for env in ("PINNED_GHC914", "PINNED_GHC"):
        cand = os.environ.get(env, "")
        if cand and Path(cand).is_file():
            return cand
    cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc*"))
    for cand in cands:
        if cand.is_file() and cand.name in ("ghc", "ghc-9.14.1"):
            return str(cand)
    which = shutil.which("ghc")
    if which:
        return which
    return None


def _store_bin(name: str) -> str | None:
    """One candidate binary under a nix-store ``bin`` directory."""
    _ORDER.append("nix-store")
    for cand in sorted(glob.glob(f"/nix/store/*/bin/{name}")):
        if Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def find_tool(name: str) -> str | None:
    """PATH first, then the nix store; None when absent."""
    check_java_first()
    found = shutil.which(name)
    if found:
        return found
    return _store_bin(name)


def find_dotnet() -> str | None:
    return find_tool("dotnet")


def find_ilasm() -> str | None:
    return find_tool("ilasm")


def find_ilverify() -> str | None:
    found = find_tool("ilverify")
    if found is not None:
        return found
    check_java_first()
    alt = shutil.which("ilVerify")
    if alt:
        return alt
    return _store_bin("ilVerify")


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc = find_ghc914()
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


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=timeout,
    )


def run_locked(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    """Hold the local-build lock across one heavyweight compile."""
    return run(["python3", "-c", LOCK_SNIPPET, *cmd], env, timeout)


# Every engine-probe case the Haskell driver must report PASS for.
EXPECTED_J = [
    # -- regression: pre-slice lowering still lowers and now renders --
    "b-clock-lowers",
    "b-clock-renders",
    "b-clock-headers",
    "b-clock-rts",
    "b-clock-locals",
    "b-clock-writedll",
    # -- positive: peaks, verifier agreement, helper spellings -------
    "b-peak-known",
    "b-peak-agrees",
    "b-verifydll",
    "b-maxstack-verify",
    "b-throw-shape",
    "b-pinvoke-shape",
    "b-quoted-name",
    "b-entry-shape",
    "b-check-ok",
    # -- negative: every corrupt descriptor fails closed -------------
    "b-empty-name",
    "b-empty-body",
    "b-underflow",
    "b-unbalanced",
    "b-unknown-label",
    "b-dup-label",
    "b-ret-mismatch",
    "b-maxstack-mismatch",
    "b-local-range",
    "b-bad-ident",
    "b-dangling-entry",
    "b-pinvoke-body",
    "b-pinvoke-conv",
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
  , CilEntryPoint (..)
  , CilInstr (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , Label (..)
  , sysObject
  , version0000
  )
import CilDllWriter (writeDll)
import PeCliVerifier (maxStackVerify, verifyDll)
import Jstg.Ast
import JstgToCil
  (checkIlAssembly, ilStackPeak, lowerDoc, renderIl)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W259J " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 200 detail)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w259") (Just "Smoke") "v" n Nothing Nothing

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "word64"] (Just True)

-- | Proven lowering shape: the exact-scope @getMonotonicNSec@ clock
-- probe (see @clockProbeDoc@ in @CilDllWriterCheck@).
clockDoc :: AstDoc
clockDoc = AstDoc "2.2-draft" "w259" "Smoke" []
  [AstBindGroup False [AstBind (topBinder "clockProbe") rhs]] [] [] []
  where
    voidArg = AstVar (AstIdent BindingEntity (Just "ghc-internal")
      (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (ForeignStatic "ccall" "unsafe" "getMonotonicNSec" True)
        [voidArg] [AstRep "word64"] Nothing)
      (Just [AstRep "word64"]) Nothing

tdef :: String -> [CilMethod] -> CilTypeDef
tdef n ms = CilTypeDef "w259" n True True False sysObject [] ms

mkAsm :: String -> [CilMethod] -> CilAssembly
mkAsm n ms = CilAssembly n version0000 [tdef "T" ms] Nothing

mkMeth :: String -> CilType -> [(String, CilType)] -> [CilInstr]
  -> CilMethod
mkMeth n ret params body = CilMethod n ret params True True False
  True [] Nothing body Nothing False

expectRight :: IORef Int -> String -> Either String a -> IO (Maybe a)
expectRight ref name res = case res of
  Right a -> report ref name True "ok" >> return (Just a)
  Left err -> report ref name False err >> return Nothing

expectLeft :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeft ref name want res = case res of
  Left err -> report ref name (err == want) ("got=" ++ err)
  Right _ -> report ref name False "unexpected success"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  args <- getArgs
  let (ilPath, dllPath) = case args of
        [i, d] -> (i, d)
        _ -> ("w259.il", "w259.dll")
  -- regression: pre-slice lowering still lowers and now renders ----
  mAsm <- expectRight ref "b-clock-lowers" (lowerDoc clockDoc)
  mText <- case mAsm of
    Just asm -> expectRight ref "b-clock-renders" (renderIl asm)
    Nothing -> report ref "b-clock-renders" False "lower failed first"
      >> return Nothing
  case mText of
    Just text -> do
      writeFile ilPath text
      report ref "b-clock-headers"
        (all (`isInfixOf` text)
          [".assembly w259", ".class ", ".method ", ".maxstack "
          , ".assembly extern"])
        "headers"
      report ref "b-clock-rts"
        (all (`isInfixOf` text) ["GhcMVar", "PapApply0", "throw", "Fault"])
        "mvar+pap+exn"
      report ref "b-clock-locals"
        (".locals init (int64" `isInfixOf` text)
        "typed locals"
    Nothing -> do
      report ref "b-clock-headers" False "render failed first"
      report ref "b-clock-rts" False "render failed first"
      report ref "b-clock-locals" False "render failed first"
  case mAsm of
    Just asm -> case writeDll asm of
      Right dll -> do
        report ref "b-clock-writedll" (not (BS.null dll))
          ("bytes=" ++ show (BS.length dll))
        BS.writeFile dllPath dll
        case verifyDll dll of
          Right _ -> report ref "b-verifydll" True "pe verified"
          Left err -> report ref "b-verifydll" False err
        case maxStackVerify dll of
          Right triples
            | all (\(_, c, d) -> c == d) triples ->
                report ref "b-maxstack-verify" True
                  ("methods=" ++ show (length triples))
            | otherwise -> report ref "b-maxstack-verify" False
                "computed/declared disagree"
          Left err -> report ref "b-maxstack-verify" False err
      Left err -> do
        report ref "b-clock-writedll" False err
        report ref "b-verifydll" False "encode failed first"
        report ref "b-maxstack-verify" False "encode failed first"
    Nothing -> do
      report ref "b-clock-writedll" False "lower failed first"
      report ref "b-verifydll" False "lower failed first"
      report ref "b-maxstack-verify" False "lower failed first"
  -- positive: exact peak on a known body ---------------------------
  let known = mkMeth "k" TInt32 [] [ILdcI4 5, ILdcI4 6, IAdd, IRet]
  case ilStackPeak known of
    Right 2 -> case renderIl (mkAsm "peak" [known]) of
      Right text -> report ref "b-peak-known"
        (".maxstack 2" `isInfixOf` text) "peak 2"
      Left err -> report ref "b-peak-known" False err
    Right p -> report ref "b-peak-known" False ("peak=" ++ show p)
    Left err -> report ref "b-peak-known" False err
  -- positive: every lowered peak agrees with its .maxstack --------
  case (mAsm, mText) of
    (Just asm, Just text) -> do
      let methods = [m | td <- caTypes asm, m <- tdMethods td]
          peaks = map ilStackPeak methods
      case sequence peaks of
        Right ps -> report ref "b-peak-agrees"
          (all (\p -> (".maxstack " ++ show p) `isInfixOf` text) ps)
          ("methods=" ++ show (length ps))
        Left err -> report ref "b-peak-agrees" False err
    _ -> report ref "b-peak-agrees" False "lower/render failed first"
  -- positive: throw helper shape -----------------------------------
  let exnSite = CallSite sysObject ".ctor" False [] TVoid []
      thrower = mkMeth "t" TVoid [] [INewObj exnSite, IThrow]
  case renderIl (mkAsm "exn" [thrower]) of
    Right text -> report ref "b-throw-shape"
      ("throw" `isInfixOf` text && ".maxstack 1" `isInfixOf` text)
      "newobj+throw"
    Left err -> report ref "b-throw-shape" False err
  -- positive: native pinvoke leaf shape ----------------------------
  let leaf = (mkMeth "p" TInt32 [] [])
        { metPInvoke = Just (CilPInvoke "libc" "getpid" 514) }
  case renderIl (mkAsm "ffi" [leaf]) of
    Right text -> report ref "b-pinvoke-shape"
      ("pinvokeimpl(\"libc\" as \"getpid\" ansi cdecl)" `isInfixOf` text)
      "pinvokeimpl"
    Left err -> report ref "b-pinvoke-shape" False err
  -- positive: awkward names quote instead of breaking ------------
  let quoted = mkMeth "my method" TVoid [] [IRet]
  case renderIl (mkAsm "q" [quoted]) of
    Right text -> report ref "b-quoted-name"
      ("'my method'" `isInfixOf` text) "quoted"
    Left err -> report ref "b-quoted-name" False err
  -- positive: entry point renders .entrypoint ----------------------
  let entryAsm = CilAssembly "e" version0000
        [tdef "T" [CilMethod "Main" TVoid [("args", TSzArray TString)]
          True True False True [] Nothing [IRet] Nothing False]]
        (Just (CilEntryPoint "w259" "T" "Main"))
  case renderIl entryAsm of
    Right text -> report ref "b-entry-shape"
      (".entrypoint" `isInfixOf` text) "entrypoint"
    Left err -> report ref "b-entry-shape" False err
  -- negative: corrupt descriptors fail closed ---------------------
  expectLeft ref "b-empty-name"
    "il: assembly name: il: empty identifier"
    (renderIl (mkAsm "" [known]))
  expectLeft ref "b-empty-body"
    "il: empty method body"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid [] []]))
  expectLeft ref "b-underflow"
    "il: stack underflow"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid [] [IPop, IRet]]))
  expectLeft ref "b-unbalanced"
    "il: unbalanced stack at merge"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid []
      [ ILdcI4 1, IBrTrue (Label "t"), ILdcI4 1, IBr (Label "end")
      , ILabel (Label "t"), ILabel (Label "end")
      , ILdNull, IPop, IRet ]]))
  expectLeft ref "b-unknown-label"
    "il: unknown label"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid []
      [IBr (Label "missing"), IRet]]))
  expectLeft ref "b-dup-label"
    "il: duplicate label: x"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid []
      [ILabel (Label "x"), ILabel (Label "x"), IRet]]))
  expectLeft ref "b-ret-mismatch"
    "il: stack mismatch at ret"
    (renderIl (mkAsm "e" [mkMeth "m" TInt32 [] [IRet]]))
  let pinned = (mkMeth "m" TInt32 [] [ILdcI4 1, IRet]) { metMaxStack = Just 99 }
  expectLeft ref "b-maxstack-mismatch"
    "il: maxstack mismatch in m"
    (renderIl (mkAsm "e" [pinned]))
  expectLeft ref "b-local-range"
    "il: local index out of range in m"
    (renderIl (mkAsm "e" [mkMeth "m" TVoid [] [ILdLoc 5, IPop, IRet]]))
  expectLeft ref "b-bad-ident"
    "il: method name: il: unquotable identifier: we'ird"
    (renderIl (mkAsm "e" [mkMeth "we'ird" TVoid [] [IRet]]))
  let dangling = (mkAsm "e" [mkMeth "m" TVoid [] [IRet]])
        { caEntryPoint = Just (CilEntryPoint "w259" "T" "Nope") }
  expectLeft ref "b-dangling-entry"
    "il: dangling entrypoint"
    (renderIl dangling)
  let bodied = (mkMeth "m" TInt32 [] [IRet])
        { metPInvoke = Just (CilPInvoke "libc" "getpid" 514) }
  expectLeft ref "b-pinvoke-body"
    "il: pinvoke method with body: m"
    (renderIl (mkAsm "e" [bodied]))
  let badconv = (mkMeth "m" TInt32 [] [])
        { metPInvoke = Just (CilPInvoke "libc" "getpid" 1792) }
  expectLeft ref "b-pinvoke-conv"
    "il: unknown pinvoke calling convention"
    (renderIl (mkAsm "e" [badconv]))
  case checkIlAssembly (mkAsm "ok" [known]) of
    Right _ -> report ref "b-check-ok" True "ok"
    Left err -> report ref "b-check-ok" False err
  fails <- readIORef ref
  putStrLn ("W259J SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w259-probe: FAILURES" >> exitFailure
    else return ()
"""


def _code() -> str:
    return (CLR / "JstgToCil.hs").read_text(encoding="utf-8")


class RegressionTests(unittest.TestCase):
    """Pre-slice lowering is preserved and now also renders."""

    def test_owned_file_only(self) -> None:
        self.assertEqual(OWNED, ["JstgToCil.hs"])

    def test_new_exports_present(self) -> None:
        src = _code()
        for needle in ("  , renderIl\n", "  , checkIlAssembly\n", "  , ilStackPeak\n"):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)

    def test_emission_note_present(self) -> None:
        src = _code()
        self.assertIn("Note [IL Text Emission and Stack Discipline]", src)

    def test_seh_boundary_documented_not_fabricated(self) -> None:
        # The model names no protected regions, so none are emitted.
        src = _code()
        self.assertIn("Emitting protected regions the model cannot name", src)

    def test_throw_renders(self) -> None:
        src = _code()
        self.assertIn('IThrow -> Right "throw"', src)

    def test_maxstack_locals_render(self) -> None:
        src = _code()
        self.assertIn(".maxstack ", src)
        self.assertIn(".locals init (", src)

    def test_pinvoke_leaf_renders(self) -> None:
        src = _code()
        self.assertIn("pinvokeimpl(", src)


class PositiveTests(unittest.TestCase):
    """Valid assemblies render with clean ilasm metadata syntax."""

    def test_assembly_extern_shape(self) -> None:
        src = _code()
        self.assertIn('".assembly extern "', src)
        self.assertIn(".assembly ", src)

    def test_entrypoint_shape(self) -> None:
        src = _code()
        self.assertIn(".entrypoint", src)

    def test_call_shapes(self) -> None:
        src = _code()
        for needle in ('"call " ++', '"callvirt " ++', '"newobj " ++'):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)

    def test_unbalanced_merge_refusal_spelling(self) -> None:
        src = _code()
        self.assertIn('"il: unbalanced stack at merge"', src)

    def test_peak_gate_spelling(self) -> None:
        src = _code()
        self.assertIn("ilStackPeak :: CilMethod -> Either String Int", src)
        self.assertIn('"il: stack underflow"', src)


class NegativeTests(unittest.TestCase):
    """Every corrupt descriptor fails closed with a distinct message."""

    def test_refusal_spellings_present(self) -> None:
        src = _code()
        for needle in (
            '"il: empty method body"',
            '"il: unknown label"',
            '"il: duplicate label: "',
            '"il: stack mismatch at ret"',
            '"il: empty identifier"',
            '"il: dangling entrypoint"',
            '"il: local index out of range in "',
            '"il: maxstack mismatch in "',
            '"il: unknown pinvoke calling convention"',
            '"il: unquotable identifier: "',
            '"il: pinvoke method with body: "',
            '"il: fall-through past last instruction"',
            '"il: bad branch target"',
            '"il: empty field name"',
            '"il: void field type: "',
        ):
            with self.subTest(needle=needle):
                self.assertIn(needle, src)


class ToolDiscoveryTests(unittest.TestCase):
    """dotnet/ilasm/ilverify discovery: PATH first, then nix store."""

    def test_java_check_runs_before_store_probe(self) -> None:
        global _ORDER
        _ORDER = []
        check_java_first()
        _store_bin("definitely-not-a-tool-xyz")
        self.assertEqual(_ORDER[0], "java")

    def test_javac_discoverable(self) -> None:
        self.assertIsNotNone(
            check_java_first(),
            msg="javac must be discoverable before any nix-store probing",
        )

    def test_dotnet_discovered(self) -> None:
        dotnet = find_dotnet()
        self.assertIsNotNone(dotnet, msg="dotnet SDK expected under nix store")
        assert dotnet is not None
        self.assertTrue(Path(dotnet).is_file(), msg=f"dotnet not a file: {dotnet}")

    def test_discovery_is_total(self) -> None:
        for finder in (find_ilasm, find_ilverify):
            with self.subTest(finder=finder.__name__):
                found = finder()
                self.assertTrue(
                    found is None or Path(found).is_file(),
                    msg=f"discovery must be None or a file: {found}",
                )


class RuntimeProbeTest(unittest.TestCase):
    """Lowering-engine probe: real inputs through the public interface."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w259-clr-ilverify-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W259Probe.hs"
        probe.write_text(PROBE_HS, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w259-probe"
        cls.il_path = tmp / "bin" / "w259.il"
        cls.dll_path = tmp / "bin" / "w259.dll"
        cls.build_proc = run_locked(
            [
                str(ghc), "--make", "-O0", *STRICT_FLAGS,
                "-hide-all-packages",
                "-package", "base", "-package", "bytestring",
                "-package", "containers",
                "-inative-hs/clr", "-inative-hs/jstg",
                "-i" + str(tmp), str(probe),
                "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin),
            ],
            env,
            timeout=900,
        ) if cls.ghc_ok else None
        if cls.build_proc is not None and cls.build_proc.returncode == 0:
            cls.probe_proc = run(
                [str(cls.probe_bin), str(cls.il_path), str(cls.dll_path)],
                env, timeout=300,
            )
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    def test_engine_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w259 engine probe failed:\n"
            + self.build_proc.stderr[-4000:],
        )

    def test_engine_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every engine shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w259 clr-ilverify engine probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W259J SUMMARY failures=0", self.probe_output)

    def test_engine_all_cases_present(self) -> None:
        """No engine case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED_J:
            with self.subTest(case=name):
                self.assertIn(
                    f"W259J {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_engine_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-clock-lowers",
            "b-clock-renders",
            "b-clock-headers",
            "b-clock-rts",
            "b-clock-locals",
            "b-clock-writedll",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W259J {name} PASS", self.probe_output)

    def test_engine_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-peak-known",
            "b-peak-agrees",
            "b-verifydll",
            "b-maxstack-verify",
            "b-throw-shape",
            "b-pinvoke-shape",
            "b-quoted-name",
            "b-entry-shape",
            "b-check-ok",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W259J {name} PASS", self.probe_output)

    def test_engine_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in (
            "b-empty-name",
            "b-empty-body",
            "b-underflow",
            "b-unbalanced",
            "b-unknown-label",
            "b-dup-label",
            "b-ret-mismatch",
            "b-maxstack-mismatch",
            "b-local-range",
            "b-bad-ident",
            "b-dangling-entry",
            "b-pinvoke-body",
            "b-pinvoke-conv",
        ):
            with self.subTest(case=name):
                self.assertIn(f"W259J {name} PASS", self.probe_output)

    def test_engine_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)

    def test_il_artifact_emitted(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertTrue(self.il_path.is_file(), msg="probe wrote no .il file")
        text = self.il_path.read_text(encoding="utf-8")
        self.assertTrue(text.startswith(".assembly"), msg=text[:200])
        self.assertIn(".maxstack", text)
        self.assertIn("GhcMVar", text)

    def test_ilasm_conditional(self) -> None:
        """Real ilasm assembly when the tool exists; documented skip."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        ilasm = find_ilasm()
        if ilasm is None:
            self.assertIsNone(find_ilasm(), msg="ilasm must be absent, not broken")
            return
        out = self.tmp / "bin" / "w259-ilasm.dll"
        proc = run([ilasm, str(self.il_path), "/dll", f"/output:{out}"],
                   self.env, timeout=300)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])
        self.assertTrue(out.is_file())

    def test_ilverify_conditional(self) -> None:
        """Real ilverify over the encoded DLL when present; else PE gate."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        ilverify = find_ilverify()
        if ilverify is None:
            self.assertIsNone(find_ilverify(), msg="ilverify must be absent, not broken")
            # Fallback already proven by b-verifydll + b-maxstack-verify.
            self.assertIn("W259J b-verifydll PASS", self.probe_output)
            self.assertIn("W259J b-maxstack-verify PASS", self.probe_output)
            return
        self.assertTrue(self.dll_path.is_file(), msg="probe wrote no DLL")
        proc = run([ilverify, str(self.dll_path)], self.env, timeout=300)
        self.assertEqual(proc.returncode, 0, msg=proc.stderr[-2000:])

    def test_engine_no_stray_build_products_in_repo(self) -> None:
        for ext in (".hi", ".o"):
            hits = [str(p) for p in CLR.rglob(f"*{ext}")]
            self.assertEqual(hits, [], msg=f"stray {ext} under native-hs/clr: {hits[:5]}")


if __name__ == "__main__":
    unittest.main()
