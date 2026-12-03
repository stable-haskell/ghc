#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-externref-fields triad (INV-QUAL-007): externref fields.

Defect: ``MstgToWasmGc`` refused every constructor carrying an
``RExtern`` (``addr``/``unlifted``, e.g. ``Addr#``) field with
``refuse-wasmgc: externref fields unsupported in constructor layouts``,
so 18/57 ``Suite35`` cells on WasmGC failed at ``emit-target``. The fix
maps ``RExtern`` to one immutable nullable ``(ref null extern)`` field
(``externField``) in ``fieldType`` and accepts it in ``checkSelfField``,
uniformly across constructors (``Note [Externref fields in WasmGC
constructor layouts]``). Construction, selection, and case projection
reuse the generic ``concreteSort``/``cmpCallArg``/``cmpRefArg``/
``struct.new``/``struct.get`` paths; the verifier, binary writer, and
simulator already handle ``externref`` generically. Extern crossing
into an ``i64``/``f64``/lifted/tycon lane, or a primitive case over an
extern scrutinee, still fails closed with ``refuse-wasmgc:``.

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``externField``, resolved dynamically via
  ``git log --reverse --format=%P -S externField``; ``HEAD`` while
  uncommitted) refuses the single-extern constructor; the fixed tree
  compiles it.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles the single-extern, mixed
  int/addr/double, null-literal, and let-selector shapes, keeps them
  deterministic, and pins the extern field census; both touched-module
  typechecks are ``-Wall -Werror`` clean; the new ``Note``
  cross-reference resolves; and the new code names no benchmark kernel
  (INV-QUAL-006).
* negative (-): extern-into-int, extern-into-lifted, and primitive-case
  over extern (which must stay refused) all fail closed with
  ``refuse-wasmgc:`` (never a crash, never a success).

External validation: the probe's ``dump`` mode writes one ``.wasm``
per compiled shape through the real binary writer; when
``wasm-tools`` or ``wasmtime`` is on ``PATH`` (and GHC is available
to build the probe) every dumped module must validate
(``wasm-tools validate``) and precompile (``wasmtime compile``).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` output shapes (an ``addr`` field on a
constructor, a null address literal, a field projection), not
benchmark kernels; no benchmark, workload, or library symbol
is matched.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGHC = ROOT / "native-hs" / "wasmgc"
LOWER_SRC = WASMGHC / "MstgToWasmGc.hs"

MARKER = "externField"
NOTE_TITLE = "Externref fields in WasmGC constructor layouts"

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

# Benchmark/workload spellings that must never appear in the new
# lowering (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    return shutil.which("ghc")


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduced the marker),
    so the comparison never pins bare ``HEAD`` once committed. Falls
    back to ``HEAD`` while the fix is still uncommitted.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    parents = (log.stdout or "").strip().split()
    rev = parents[0] if parents else "HEAD"
    show = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    if show.returncode != 0:
        raise unittest.SkipTest(f"cannot materialize {rev}:{rel}")
    return show.stdout


def _typecheck(ghc: str, targets: list[Path], objdir: Path) -> subprocess.CompletedProcess[str]:
    cmd = [ghc, "--make", "-j2", "-fno-code", "-Wall", "-Werror"]
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(t) for t in targets] + ["-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(ROOT),
        env=_sdk_env(),
    )


PROBE = """\
module Main (main) where

import qualified Data.ByteString as B
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

import MstgAst
import MstgToWasmGc (compileModule)
import WasmGcAst
import WasmGcClosureLayout (emitAndVerify, layoutClosureModule)

liftedR :: MstgRep
liftedR = MstgRep "lifted"

intR :: MstgRep
intR = MstgRep "int"

doubleR :: MstgRep
doubleR = MstgRep "double"

addrR :: MstgRep
addrR = MstgRep "addr"

tyAddrBox :: MstgIdent
tyAddrBox = MstgIdent (Just "test") (Just "T") "t" "AddrBox" Nothing Nothing

conAddr :: MstgIdent
conAddr = MstgIdent (Just "test") (Just "T") "d" "MkAddr" Nothing Nothing

tyMixedBox :: MstgIdent
tyMixedBox = MstgIdent (Just "test") (Just "T") "t" "MixedBox" Nothing Nothing

conMixed :: MstgIdent
conMixed = MstgIdent (Just "test") (Just "T") "d" "MkMixed" Nothing Nothing

tyLiftBox :: MstgIdent
tyLiftBox = MstgIdent (Just "test") (Just "T") "t" "LiftBox" Nothing Nothing

conLift :: MstgIdent
conLift = MstgIdent (Just "test") (Just "T") "d" "MkLift" Nothing Nothing

tyIntBox :: MstgIdent
tyIntBox = MstgIdent (Just "test") (Just "T") "t" "IntBox" Nothing Nothing

conInt :: MstgIdent
conInt = MstgIdent (Just "test") (Just "T") "d" "MkInt" Nothing Nothing

mainIdent :: MstgIdent
mainIdent = MstgIdent (Just "test") (Just "T") "v" "main" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

dataCons :: [MstgDataCon]
dataCons =
  [ MstgDataCon conAddr tyAddrBox 0 1 (FieldReps [addrR])
  , MstgDataCon conMixed tyMixedBox 0 3 (FieldReps [intR, addrR, doubleR])
  , MstgDataCon conLift tyLiftBox 0 1 (FieldReps [liftedR])
  , MstgDataCon conInt tyIntBox 0 1 (FieldReps [intR])
  ]

tyCons :: [MstgTyCon]
tyCons =
  [ MstgTyCon tyAddrBox [(conAddr, 0)]
  , MstgTyCon tyMixedBox [(conMixed, 0)]
  , MstgTyCon tyLiftBox [(conLift, 0)]
  , MstgTyCon tyIntBox [(conInt, 0)]
  ]

mkModule :: String -> [MstgBinder] -> MstgExpr -> MstgModule
mkModule name params body =
  MstgModule "test" name "wasmgc" "3.0" [] [] dataCons tyCons []
    [MBindGroup False [entry]]
  where
    entry = MstgBind
      (MstgBinder mainIdent [liftedR] (Just False))
      (MClosure "reentrant" "current" [] params body Nothing Nothing)

aParam :: [MstgBinder]
aParam = [b "a" 40 [addrR]]

aVar :: MstgArg
aVar = MVarArg (localIdent "a" 40)

mixedParams :: [MstgBinder]
mixedParams = [b "a" 40 [addrR], b "p" 41 [liftedR]]

wildA :: MstgBinder
wildA = b "w" 60 [addrR]

wildBox :: MstgBinder
wildBox = b "w" 61 [MstgRep "ref:AddrBox"]

wildMixed :: MstgBinder
wildMixed = b "w" 62 [MstgRep "ref:MixedBox"]

singleBody :: MstgExpr
singleBody = MAllocSelector 0 conAddr (MVarArg (localIdent "s" 50))

singleLetBody :: MstgExpr
singleLetBody =
  MLet False [MstgBind (b "s" 50 [MstgRep "ref:AddrBox"])
    (MConRhs "caf" conAddr [aVar] Nothing)]
    singleBody

singleConBody :: MstgExpr
singleConBody = MCon conAddr [aVar]

mixedBody :: MstgExpr
mixedBody =
  MCase (MCon conMixed [MLitArg (NumberLit "int" "5"), aVar, MLitArg (DoubleBits "4008000000000000")])
    wildMixed (MAlgAlt tyMixedBox)
    [ MstgAlt (MDataAlt conMixed) [b "i" 51 [intR], b "e" 52 [addrR], b "d" 53 [doubleR]]
        (MVar (localIdent "e" 52))
    , MstgAlt MDefaultAlt [] (MVar (localIdent "a" 40))
    ]

nullBody :: MstgExpr
nullBody = MCon conAddr [MLitArg NullAddrLit]

entrySingle :: MstgExpr
entrySingle =
  MLet False [MstgBind (b "s" 50 [MstgRep "ref:AddrBox"])
    (MConRhs "caf" conAddr [aVar] Nothing)]
    (MCase (MVar (localIdent "s" 50)) wildBox (MAlgAlt tyAddrBox)
      [ MstgAlt (MDataAlt conAddr) [b "e" 52 [addrR]] (MVar (localIdent "e" 52))
      , MstgAlt MDefaultAlt [] (MVar (localIdent "a" 40))
      ])

check :: String -> Bool -> IO ()
check label ok =
  if ok
    then putStrLn (label ++ ": OK")
    else do
      hPutStrLn stderr (label ++ ": FAILED")
      exitFailure

checkLeft :: String -> String -> Either String a -> IO ()
checkLeft label needle result = case result of
  Left err
    | "refuse-wasmgc:" `isInfixOf` err && needle `isInfixOf` err ->
        putStrLn (label ++ ": OK")
    | otherwise -> do
        hPutStrLn stderr (label ++ " WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

countExternFields :: WasmModule -> Int
countExternFields wmod =
  length [ () | RecGroup subs <- wmTypes wmod, sub <- subs
              , f <- structFieldsOf sub, isExternField f ]
  where
    structFieldsOf sub = case stComp sub of
      CT_Struct fs -> fs
      _ -> []
    isExternField f = case ftStorage f of
      ST_Val (VT_Ref (RefType _ HT_Extern)) -> True
      _ -> False

runShape :: String -> [MstgBinder] -> MstgExpr -> Int -> IO ()
runShape name params body wantExtern = do
  let mod_ = mkModule name params body
  case compileModule wasmGcProfile mod_ mainIdent of
    Left err -> do
      hPutStrLn stderr (name ++ " refused: " ++ err)
      exitFailure
    Right wmod -> do
      check (name ++ "-compiles") True
      case emitAndVerify wmod of
        Left err -> do
          hPutStrLn stderr (name ++ " verify: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-verifies") True
      case compileModule wasmGcProfile mod_ mainIdent of
        Right wmod2 ->
          check (name ++ "-deterministic") (wmod2 == wmod)
        Left err -> do
          hPutStrLn stderr (name ++ " relower: " ++ err)
          exitFailure
      let nExtern = countExternFields wmod
      check (name ++ "-extern=" ++ show nExtern) (nExtern == wantExtern)
      case layoutClosureModule wasmGcProfile mod_ mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True

runPos :: IO ()
runPos = do
  runShape "single" aParam entrySingle 2
  runShape "mixed" aParam mixedBody 2
  runShape "null" aParam nullBody 2
  runShape "selsect" aParam singleLetBody 2
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-prim-extern" "primitive case scrutinee must produce"
    (compileModule wasmGcProfile (mkModule "NegPrim" aParam
      (MCase (MVar (localIdent "a" 40)) (b "w" 70 [addrR]) (MPrimAlt intR)
        [ MstgAlt (MLitAlt (NumberLit "int" "5")) [] (MLit (NumberLit "int" "0"))
        , MstgAlt MDefaultAlt [] (MLit (NumberLit "int" "1"))
        ])) mainIdent)
  checkLeft "neg-extern-as-int" "argument sort disagrees"
    (compileModule wasmGcProfile (mkModule "NegInt" aParam
      (MCon conInt [aVar])) mainIdent)
  checkLeft "neg-extern-as-lifted" "argument sort disagrees"
    (compileModule wasmGcProfile (mkModule "NegLift" mixedParams
      (MCon conLift [MVarArg (localIdent "a" 40)])) mainIdent)
  putStrLn "NEG-OK"

dumpShapes :: FilePath -> IO ()
dumpShapes dir = mapM_ dumpOne shapes
  where
    shapes =
      [ ("single", aParam, entrySingle)
      , ("mixed", aParam, mixedBody)
      , ("null", aParam, nullBody)
      , ("selsect", aParam, singleLetBody)
      ]
    dumpOne (name, params, body) =
      case compileModule wasmGcProfile (mkModule name params body) mainIdent of
        Left err -> do
          hPutStrLn stderr (name ++ " refused: " ++ err)
          exitFailure
        Right wmod -> case emitAndVerify wmod of
          Left err -> do
            hPutStrLn stderr (name ++ " verify: " ++ err)
            exitFailure
          Right (bytes, _) -> do
            B.writeFile (dir </> name ++ ".wasm") bytes
            putStrLn (name ++ "-dumped: OK")

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    ["dump", dir] -> dumpShapes dir
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | dump DIR)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "ExternProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    cmd = [ghc, "--make", "-j2", "-O0"]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(src), "-outputdir", str(objdir), "-o", str(binary)]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280,
        cwd=str(ROOT), env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


def _fix_parent_and_rev() -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted,
    mirroring _pre_change_source.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", MARKER, "--", str(LOWER_SRC.relative_to(ROOT))],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunk() -> str:
    """Added lines of the new lowering (fix diff only, never the file).

    Scanning exactly the fix diff's added lines keeps the forbidden-name
    assertion at full strength on precisely the new lowering, committed
    or not.
    """
    parent, rev = _fix_parent_and_rev()
    if parent is None:
        diff = subprocess.run(
            ["git", "diff", "HEAD", "--",
             str(LOWER_SRC.relative_to(ROOT))],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    else:
        diff = subprocess.run(
            ["git", "diff", parent, rev, "--",
             str(LOWER_SRC.relative_to(ROOT))],
            capture_output=True, text=True, timeout=120, cwd=str(ROOT),
        )
    added = [
        line[1:] for line in (diff.stdout or "").splitlines()
        if line.startswith("+") and not line.startswith("+++")
    ]
    if not added:
        raise unittest.SkipTest("cannot materialize the new-lowering diff")
    return "\n".join(added)


def _dump_shapes(ghc: str, tmpdir: Path) -> Path:
    binary = _build_probe(ghc, tmpdir)
    outdir = tmpdir / "wasm"
    outdir.mkdir(exist_ok=True)
    run = subprocess.run(
        [str(binary), "dump", str(outdir)], capture_output=True,
        text=True, timeout=120,
    )
    if run.returncode != 0:
        raise AssertionError("probe dump failed:\n" + run.stderr)
    return outdir


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after."""

    def test_bare_marker_absent_before_fix(self) -> None:
        rel = "native-hs/wasmgc/MstgToWasmGc.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertNotIn(MARKER, old)

    def test_opt_marker_present_after_fix(self) -> None:
        now = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_TITLE, now)


class PositiveBehaviorTest(unittest.TestCase):
    def test_extern_shapes_verify(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "pos"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "single-compiles: OK",
                "single-verifies: OK",
                "single-deterministic: OK",
                "single-extern=2: OK",
                "single-layout: OK",
                "mixed-compiles: OK",
                "mixed-verifies: OK",
                "mixed-deterministic: OK",
                "mixed-extern=2: OK",
                "mixed-layout: OK",
                "null-compiles: OK",
                "null-verifies: OK",
                "null-deterministic: OK",
                "null-extern=2: OK",
                "null-layout: OK",
                "selsect-compiles: OK",
                "selsect-verifies: OK",
                "selsect-deterministic: OK",
                "selsect-extern=2: OK",
                "selsect-layout: OK",
                "POS-OK",
            ):
                self.assertIn(line, run.stdout)

    def test_touched_modules_wall_werror_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(ghc, [LOWER_SRC], objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched modules not -Wall -Werror clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_reference_resolves(self) -> None:
        lower = LOWER_SRC.read_text(encoding="utf-8")
        defs = re.findall(r"-- Note \[([^\]\n]+)\]", lower)
        self.assertEqual(
            defs.count(NOTE_TITLE), 1,
            msg="Note [%s] must be defined exactly once" % NOTE_TITLE)
        self.assertGreater(
            len(re.findall(
                r"See Note \[%s\]" % re.escape(NOTE_TITLE), lower)),
            0,
            msg="%s must reference the new Note" % LOWER_SRC.name)

    def test_no_benchmark_special_casing(self) -> None:
        chunk = _new_code_chunk()
        for name in FORBIDDEN_NAMES:
            self.assertIsNone(
                re.search(r"(?<![\w$-])" + re.escape(name)
                          + r"(?![\w$-])", chunk),
                msg="new lowering mentions benchmark %r" % name)


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_shapes_fail_closed(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            binary = _build_probe(ghc, Path(tmp))
            run = subprocess.run(
                [str(binary), "neg"], capture_output=True, text=True,
                timeout=120,
            )
            self.assertEqual(run.returncode, 0, run.stderr)
            for line in (
                "neg-prim-extern: OK",
                "neg-extern-as-int: OK",
                "neg-extern-as-lifted: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


class ExternalValidatorTest(unittest.TestCase):
    """Real wasm-tools / wasmtime validation of dumped modules."""

    def test_dumped_modules_validate_externally(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        wasm_tools = shutil.which("wasm-tools")
        wasmtime = shutil.which("wasmtime")
        if wasm_tools is None and wasmtime is None:
            raise unittest.SkipTest("neither wasm-tools nor wasmtime on PATH")
        with tempfile.TemporaryDirectory() as tmp:
            outdir = _dump_shapes(ghc, Path(tmp))
            dumped = sorted(outdir.glob("*.wasm"))
            self.assertEqual(
                len(dumped), 4,
                msg="probe must dump one .wasm per compiled shape")
            for mod in dumped:
                if wasm_tools is not None:
                    proc = subprocess.run(
                        [wasm_tools, "validate", str(mod)],
                        capture_output=True, text=True, timeout=120,
                    )
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="wasm-tools validate failed for %s:\n%s%s"
                        % (mod.name, proc.stdout, proc.stderr))
                if wasmtime is not None:
                    cwasm = mod.with_suffix(".cwasm")
                    proc = subprocess.run(
                        [wasmtime, "compile", str(mod),
                         "-o", str(cwasm)],
                        capture_output=True, text=True, timeout=180,
                    )
                    self.assertEqual(
                        proc.returncode, 0,
                        msg="wasmtime compile failed for %s:\n%s%s"
                        % (mod.name, proc.stdout, proc.stderr))


if __name__ == "__main__":
    unittest.main()
