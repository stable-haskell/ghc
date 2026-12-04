#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-ext-funs triad (INV-QUAL-007): boot-entry external refs.

Defect: ``MstgToWasmGc.compileWith`` refused every program whose entry
is the GHC boot wrapper (``:Main.main`` delegating through
``GHC.Internal.TopHandler.runMainIO1`` to the user ``Main.main``) with
``refuse-wasmgc: unknown function: ... runMainIO1`` -- 18/57
``suite35`` cells on WasmGC failed at ``emit-target``. The adapter and
the wrappers are external RTS glue with no home definition, so
compiling the entry through them refuses on the glue and masks the
genuine gap (the first unlowerable ``IO`` call of the real user
closure). The fix unwraps the boot entry before reachability
(``unwrapBootEntry``): follow void-only delegations to another home
closure and the exact-identity ``runMainIO1`` sequencing builtin to
its action closure (mirroring ``WasmGcWasiDriver.isRunMainIO`` and its
wrapper-following, the CLR backend's transparent ``runMainIO1`` call,
and LLVM's ``runMainIO1Builtin``). Matching is exact on GHC identity
for the sequencer and purely structural (void-only) for delegations;
the walk is cycle-guarded and fail-soft, so genuine unknown non-boot
calls still fail closed loudly downstream. No benchmark, workload, or
library symbol appears in the new code (``Note [Boot entry unwrapping
in WasmGC]``).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``unwrapBootEntry``, resolved dynamically via
  ``git log --reverse --format=%P -S unwrapBootEntry``; ``HEAD`` while
  uncommitted) has no boot unwrapping; the fixed tree has it under
  the new ``Note``.
* positive (+): a probe through the REAL pipeline
  (``compileModule`` + ``verifyWasmGcBytes`` + ``layoutClosureModule``
  + ``emitAndVerify``) compiles direct, void-delegated,
  ``runMainIO1``-sequenced (both ``GHC.Internal.TopHandler`` and
  legacy ``GHC.TopHandler`` spellings), and chained wrapper entries
  over a home closure, keeps them deterministic, and pins the
  ``Note`` cross-reference; both touched-module typechecks are
  ``-Wall -Werror`` clean; and the new code names no benchmark kernel
  (INV-QUAL-006).
* negative (-): a genuinely unknown callee, a ``runMainIO1``
  application whose action is NOT a home closure, and same-named
  sequencers under the wrong module or the wrong unit (exact
  identity on unit, module, and name -- never name-only) all stay
  refused with ``refuse-wasmgc: unknown function:`` (never a crash,
  never a success).

Real fixtures: when the in-tree ``canonical-multibackend-compile``
binary is available (plus GHC), ``nqueens`` / ``wheel-sieve1`` /
``higher-order-pap`` compile for ``wasmgc`` through the real
``GHC -> StgToMstg -> MstgLint -> MstgOpt -> wasmgc`` pipeline and the
outcome -- ``CANONICAL_COMPILE_OK`` or an honest
``CANONICAL_COMPILE_UNSUPPORTED`` gap -- never mentions
``runMainIO1``: the boot glue no longer masks the genuine verdict.

External validation: the probe's ``dump`` mode writes one ``.wasm``
per compiled shape through the real binary writer; when
``wasm-tools`` or ``wasmtime`` is on ``PATH`` (and GHC is available
to build the probe) every dumped module must validate
(``wasm-tools validate``) and precompile (``wasmtime compile``).

INV-TEST-004: the fixtures are minimal compiler-behavior probes
mirroring ``StgToMstg`` boot-wrapper output shapes (a void closure
delegating to a home closure, the ``runMainIO1`` sequencing shape);
no benchmark, workload, or library symbol is matched.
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
DRIVER_SRC = WASMGHC / "WasmGcWasiDriver.hs"
COMPILER_BIN = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"

MARKER = "unwrapBootEntry"
NOTE_TITLE = "Boot entry unwrapping in WasmGC"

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

# Real canonical fixtures exercised through the full in-tree pipeline.
FIXTURE_SOURCES = (
    "benchmarks/suite/tier1/nqueens/Main.hs",
    "benchmarks/suite/tier2/wheel-sieve1/Main.hs",
    "benchmarks/suite/tier1/higher-order-pap/Main.hs",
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

tyBox :: MstgIdent
tyBox = MstgIdent (Just "test") (Just "T") "t" "Box" Nothing Nothing

conBox :: MstgIdent
conBox = MstgIdent (Just "test") (Just "T") "d" "MkBox" Nothing Nothing

userIdent :: MstgIdent
userIdent = MstgIdent (Just "test") (Just "T") "v" "userMain" Nothing Nothing

bootIdent :: MstgIdent
bootIdent = MstgIdent (Just "test") (Just "T") "v" "bootMain" Nothing Nothing

midIdent :: MstgIdent
midIdent = MstgIdent (Just "test") (Just "T") "v" "midMain" Nothing Nothing

topIdent :: MstgIdent
topIdent = MstgIdent (Just "test") (Just "T") "v" "topMain" Nothing Nothing

badIdent :: MstgIdent
badIdent = MstgIdent (Just "test") (Just "T") "v" "badMain" Nothing Nothing

extActIdent :: MstgIdent
extActIdent = MstgIdent (Just "ext") (Just "E") "v" "extAction" Nothing Nothing

noSuchIdent :: MstgIdent
noSuchIdent = MstgIdent (Just "test") (Just "T") "v" "noSuchCallee" Nothing Nothing

seqTop :: MstgIdent
seqTop = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.TopHandler") "v" "runMainIO1" Nothing Nothing

seqLegacy :: MstgIdent
seqLegacy = MstgIdent (Just "ghc-internal") (Just "GHC.TopHandler") "v" "runMainIO1" Nothing Nothing

seqWrongMod :: MstgIdent
seqWrongMod = MstgIdent (Just "ghc-internal") (Just "GHC.Other") "v" "runMainIO1" Nothing Nothing

seqWrongUnit :: MstgIdent
seqWrongUnit = MstgIdent (Just "test") (Just "GHC.Internal.TopHandler") "v" "runMainIO1" Nothing Nothing

b :: String -> Integer -> [MstgRep] -> MstgBinder
b name ord reps = MstgBinder (localIdent name ord) reps Nothing

voidBinder :: MstgBinder
voidBinder = b "void" 90 []

voidArg :: MstgArg
voidArg = MVarArg (localIdent "void" 90)

dataCons :: [MstgDataCon]
dataCons = [MstgDataCon conBox tyBox 0 1 (FieldReps [intR])]

tyCons :: [MstgTyCon]
tyCons = [MstgTyCon tyBox [(conBox, 0)]]

userBind :: MstgBind
userBind = MstgBind
  (MstgBinder userIdent [liftedR] (Just False))
  (MClosure "reentrant" "current" [] []
    (MCon conBox [MLitArg (NumberLit "int" "7")]) Nothing Nothing)

voidWrap :: MstgIdent -> MstgIdent -> MstgBind
voidWrap entry target = MstgBind
  (MstgBinder entry [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [voidBinder]
    (MApp target [voidArg]) Nothing Nothing)

seqWrap :: MstgIdent -> MstgIdent -> MstgIdent -> MstgBind
seqWrap entry seq action = MstgBind
  (MstgBinder entry [liftedR] (Just False))
  (MClosure "reentrant" "current" [] [voidBinder]
    (MApp seq [MVarArg action, voidArg]) Nothing Nothing)

mkModule :: String -> [MstgBind] -> MstgModule
mkModule name binds =
  MstgModule "test" name "wasmgc" "3.0" [] [] dataCons tyCons []
    [MBindGroup False binds]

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

runShape :: String -> MstgModule -> MstgIdent -> IO WasmModule
runShape name mod_ entry = do
  case compileModule wasmGcProfile mod_ entry of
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
      case compileModule wasmGcProfile mod_ entry of
        Right wmod2 ->
          check (name ++ "-deterministic") (wmod2 == wmod)
        Left err -> do
          hPutStrLn stderr (name ++ " relower: " ++ err)
          exitFailure
      case layoutClosureModule wasmGcProfile mod_ entry of
        Left err -> do
          hPutStrLn stderr (name ++ " layout: " ++ err)
          exitFailure
        Right _ -> check (name ++ "-layout") True
      return wmod

runPos :: IO ()
runPos = do
  _ <- runShape "direct" (mkModule "Direct" [userBind]) userIdent
  _ <- runShape "voidhop" (mkModule "VoidHop" [userBind, voidWrap bootIdent userIdent]) bootIdent
  _ <- runShape "seqhop" (mkModule "SeqHop" [userBind, seqWrap bootIdent seqTop userIdent]) bootIdent
  _ <- runShape "seqlegacy" (mkModule "SeqLegacy" [userBind, seqWrap bootIdent seqLegacy userIdent]) bootIdent
  _ <- runShape "chain"
    (mkModule "Chain" [userBind, seqWrap midIdent seqTop userIdent, voidWrap topIdent midIdent]) topIdent
  putStrLn "POS-OK"

runNeg :: IO ()
runNeg = do
  checkLeft "neg-unknown-callee" "unknown function"
    (compileModule wasmGcProfile
      (mkModule "NegUnknown" [userBind, voidWrap badIdent noSuchIdent]) badIdent)
  checkLeft "neg-sequencer-external-action" "runMainIO1"
    (compileModule wasmGcProfile
      (mkModule "NegExtAct" [userBind, seqWrap badIdent seqTop extActIdent]) badIdent)
  checkLeft "neg-sequencer-wrong-module" "unknown function"
    (compileModule wasmGcProfile
      (mkModule "NegWrongMod" [userBind, seqWrap badIdent seqWrongMod userIdent]) badIdent)
  checkLeft "neg-sequencer-wrong-unit" "unknown function"
    (compileModule wasmGcProfile
      (mkModule "NegWrongUnit" [userBind, seqWrap badIdent seqWrongUnit userIdent]) badIdent)
  putStrLn "NEG-OK"

dumpShapes :: FilePath -> IO ()
dumpShapes dir = mapM_ dumpOne shapes
  where
    shapes =
      [ ("direct", mkModule "Direct" [userBind], userIdent)
      , ("voidhop", mkModule "VoidHop" [userBind, voidWrap bootIdent userIdent], bootIdent)
      , ("seqhop", mkModule "SeqHop" [userBind, seqWrap bootIdent seqTop userIdent], bootIdent)
      , ("seqlegacy", mkModule "SeqLegacy" [userBind, seqWrap bootIdent seqLegacy userIdent], bootIdent)
      , ("chain"
        , mkModule "Chain" [userBind, seqWrap midIdent seqTop userIdent, voidWrap topIdent midIdent]
        , topIdent)
      ]
    dumpOne (name, mod_, entry) =
      case compileModule wasmGcProfile mod_ entry of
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
    src = tmpdir / "BootEntryProbe.hs"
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
    or not. Covers both touched modules.
    """
    parent, rev = _fix_parent_and_rev()
    chunks = []
    for src in (LOWER_SRC, DRIVER_SRC):
        rel = str(src.relative_to(ROOT))
        if parent is None:
            diff = subprocess.run(
                ["git", "diff", "HEAD", "--", rel],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT),
            )
        else:
            diff = subprocess.run(
                ["git", "diff", parent, rev, "--", rel],
                capture_output=True, text=True, timeout=120, cwd=str(ROOT),
            )
        chunks += [
            line[1:] for line in (diff.stdout or "").splitlines()
            if line.startswith("+") and not line.startswith("+++")
        ]
    if not chunks:
        raise unittest.SkipTest("cannot materialize the new-lowering diff")
    return "\n".join(chunks)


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

    def test_marker_absent_before_fix(self) -> None:
        rel = "native-hs/wasmgc/MstgToWasmGc.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertNotIn(MARKER, old)

    def test_marker_present_after_fix(self) -> None:
        now = LOWER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_TITLE, now)


class PositiveBehaviorTest(unittest.TestCase):
    def test_boot_entries_compile_verify_layout(self) -> None:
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
                "direct-compiles: OK",
                "direct-verifies: OK",
                "direct-deterministic: OK",
                "direct-layout: OK",
                "voidhop-compiles: OK",
                "voidhop-verifies: OK",
                "voidhop-deterministic: OK",
                "voidhop-layout: OK",
                "seqhop-compiles: OK",
                "seqhop-verifies: OK",
                "seqhop-deterministic: OK",
                "seqhop-layout: OK",
                "seqlegacy-compiles: OK",
                "seqlegacy-verifies: OK",
                "seqlegacy-deterministic: OK",
                "seqlegacy-layout: OK",
                "chain-compiles: OK",
                "chain-verifies: OK",
                "chain-deterministic: OK",
                "chain-layout: OK",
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
            for src in (LOWER_SRC, DRIVER_SRC):
                proc = _typecheck(ghc, [src], objdir)
                self.assertEqual(
                    proc.returncode, 0,
                    "touched module not -Wall -Werror clean "
                    f"({src.name}):\n" + proc.stdout + proc.stderr,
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
    def test_non_boot_unknowns_fail_closed(self) -> None:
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
                "neg-unknown-callee: OK",
                "neg-sequencer-external-action: OK",
                "neg-sequencer-wrong-module: OK",
                "neg-sequencer-wrong-unit: OK",
                "NEG-OK",
            ):
                self.assertIn(line, run.stdout)


class RealFixtureTest(unittest.TestCase):
    """Real canonical fixtures through the full in-tree pipeline.

    Whatever each fixture's wasmgc verdict is -- a compiled artifact
    or an honest ``CANONICAL_COMPILE_UNSUPPORTED`` gap -- the boot
    glue (``runMainIO1``) must never be the named refusal again.
    """

    def test_fixtures_never_refuse_on_boot_glue(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        if not COMPILER_BIN.is_file():
            raise unittest.SkipTest(
                "canonical-multibackend-compile not built "
                "(make canonical-multibackend-build)")
        for rel in FIXTURE_SOURCES:
            src = ROOT / rel
            self.assertTrue(src.is_file(), "missing fixture %s" % rel)
            with tempfile.TemporaryDirectory() as tmp:
                tmpdir = Path(tmp)
                out = tmpdir / "target"
                work = tmpdir / "work"
                cmd = [str(COMPILER_BIN), "--target", "wasmgc",
                       "--source", str(src),
                       "--harness-dir", str(HARNESS_DIR),
                       "--out", str(out),
                       "--workdir", str(work)]
                try:
                    proc = subprocess.run(
                        cmd, capture_output=True, text=True, timeout=570,
                        cwd=str(ROOT),
                    )
                except subprocess.TimeoutExpired:
                    self.fail("fixture compile timed out: %s" % rel)
                combined = (proc.stdout or "") + (proc.stderr or "")
                self.assertNotIn(
                    "runMainIO1", combined,
                    msg="boot glue masks the verdict for %s:\n%s"
                    % (rel, combined[-2000:]))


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
                len(dumped), 5,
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


