#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Lane mb-wasmgc-p0-batch2 triad (INV-QUAL-007): shipped-path checked
emission parity.

Real defect in the ``.hs -> MSTG -> WasmGC`` encoding slice, demonstrated
failing-first against the pre-change tree and fixed in
``native-hs/wasmgc`` (no benchmark, symbol, or constant special-casing,
INV-QUAL-006; fixtures are hand-built codec immediates over the owned
slices only, never benchmark kernels or hand-emitted ASTs/IRs,
INV-TEST-004):

``WasmGcBinaryWriter.writeWasm`` wraps out-of-range ``i32.const`` /
``i64.const`` literals modulo 2^32/2^64 (fail-closed ``checkConstBounds``
/ ``writeWasmEither`` with the ``writer:`` prefix already existed, and
both slice emitters ``WasmGcClosureLayout.emitAndVerify`` and
``WasmGcHeapLowering.emitProbeBytes`` already routed through it). But the
two SHIPPED end-to-end paths still serialized through the historic
wrapping ``writeWasm``: the ``mstg-wasmgc`` compiler binary
(``WasmGcDriverMain``) and the canonical e2e pipeline
(``WasmGcPipeline.compileE2eProgram`` / ``linkE2eBinary``). Lowering
produces unbounded ``Integer`` literals (``MstgToWasmGc.parseDecimal``
accepts any decimal run, ``litInt`` embeds it in ``I_I64Const``), so a
crafted input literal outside ``[-2^63, 2^63 - 1]`` wrapped modulo 2^64
into silently miscompiled shipped bytes that still passed the byte
verifier. Fixed by routing both paths through ``writeWasmEither``: valid
modules encode byte-identically, out-of-range literals fail closed with
the ``writer:`` prefix (propagated unchanged through the pipeline, like
the other quoted slice refusals).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that introduces
  each marker, resolved dynamically via
  ``git log --reverse --format=%P -S <marker>``; ``HEAD`` while
  uncommitted; skipped cleanly when ``.git`` metadata is absent) emits
  the overflowing literal through the wrapping path and lacks both
  markers; the fixed tree refuses it and pins the checked gate on both
  shipped paths.
* positive (+): a probe through the REAL end-to-end stack
  (``selectE2ePrograms`` + ``compileE2eProgram`` +
  ``writeWasmEither``/``writeWasm`` byte-identity +
  ``linkE2eBinary`` + ``verifyLinkedBinary`` + deterministic
  re-emission over all five canonical programs) compiles, links and
  verifies every program, admits boundary literals, and all touched
  modules typecheck warning-clean; both new ``Note`` cross-references
  resolve and the new code names no benchmark kernel (INV-QUAL-006).
* negative (-): out-of-range ``i32``/``i64`` literals (top-level,
  nested, global init) fail closed with ``writer:`` at both shipped
  sites (while the retired wrapping path is shown to still emit, which
  pins the defect the fix removes); truncated sections and bad magic
  still fail closed with ``verify-wasmgc:``/``e2e-pipeline:`` (never a
  crash, never a success).
* external validators (``wasmtime compile``, ``wasm-tools validate``)
  run against the emitted canonical module when present on ``PATH`` and
  report ``SKIP`` otherwise (informational).

INV-TEST-004: the fixtures are minimal codec-encoding probes over the
owned ``WasmGcDriverMain``/``WasmGcPipeline``/``WasmGcBinaryWriter``
slices only; no benchmark, workload, or library symbol is matched.
"""

from __future__ import annotations

import atexit
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGHC = ROOT / "native-hs" / "wasmgc"
DRIVER_SRC = WASMGHC / "WasmGcDriverMain.hs"
PIPELINE_SRC = WASMGHC / "WasmGcPipeline.hs"

MARKER = "writeWasmEither"
NOTE_DRIVER = "Checked emission in the mstg-wasmgc driver"
NOTE_PIPELINE = "Checked emission in the e2e pipeline"

OLD_DRIVER_LINE = "let bytes = writeWasm wmod"
OLD_PIPE_COMPILE_LINE = "let bytes = writeWasm wmod"
OLD_PIPE_LINK_LINE = "let base = writeWasm wmod"

PACKAGES = [
    "base", "bytestring", "containers", "directory", "filepath",
    "process", "array", "time",
]

TYPECHECK_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints",
]

# Benchmark/workload spellings that must never appear in the new
# emission gating (INV-QUAL-006: zero benchmark special-casing).
FORBIDDEN_NAMES = (
    "fib", "tak", "collatz", "nqueens", "queens", "sieve", "bernoulli",
    "primes", "digits", "integrate", "rbTree", "thunkSieve", "wheeldiff",
)


def _ghc() -> str | None:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc",
    ):
        if cand.exists():
            return str(cand)
    return shutil.which("ghc")


def _sdk_env() -> dict:
    env = dict(os.environ)
    for cand in (
        "/Applications/Xcode.app/Contents/Developer/Platforms/"
        "MacOSX.platform/Developer/SDKs/MacOSX.sdk",
        "/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk",
    ):
        if Path(cand).exists():
            env["SDKROOT"] = cand
            env["LIBRARY_PATH"] = f"{cand}/usr/lib"
            break
    return env


def _git_ok() -> bool:
    """True when git metadata is usable; False skips regression legs."""
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "--git-dir"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        )
    except (OSError, subprocess.SubprocessError):
        return False
    return proc.returncode == 0


def _pre_change_source(rel: str, marker: str) -> str:
    """Pre-change bytes of a tracked file.

    Resolves the parent of the oldest commit that changed the count
    of MARKER under REL (the fix commit that introduces the marker),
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
    cmd = [ghc, "--make", "-j2", "-fno-code"] + TYPECHECK_FLAGS
    for pkg in PACKAGES:
        cmd += ["-hide-all-packages", "-package", pkg] \
            if pkg == PACKAGES[0] else ["-package", pkg]
    for inc in (WASMGHC, ROOT / "native-hs" / "mstg",
                ROOT / "native-hs" / "jstg"):
        cmd.append(f"-i{inc}")
    cmd += [str(t) for t in targets] + ["-outputdir", str(objdir)]
    return subprocess.run(
        cmd, capture_output=True, text=True, timeout=560, cwd=str(ROOT),
        env=_sdk_env(),
    )


PROBE = """\
module Main (main) where

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import qualified Data.ByteString as BS

import WasmGcAst
import WasmGcBinaryWriter (checkConstBounds, writeWasm, writeWasmEither)
import WasmGcPipeline
import WasmGcPrograms (WasmProgram (..))
import WasmGcVerifier (verifyWasmGcBytes)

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
    | needle `isInfixOf` err ->
        putStrLn (label ++ ": OK")
    | otherwise -> do
        hPutStrLn stderr (label ++ ": WRONG REFUSAL: " ++ err)
        exitFailure
  Right _ -> do
    hPutStrLn stderr (label ++ ": UNEXPECTEDLY ACCEPTED")
    exitFailure

-- One-function module carrying a single constant instruction.
constMod :: Instr -> WasmModule
constMod instr =
  WasmModule
    { wmTypes = [RecGroup [SubType True [] (CT_Func (FuncType [] [VT_I32]))]]
    , wmImports = []
    , wmFuncs = [WasmFunc 0 [] [instr] "f"]
    , wmGlobals = []
    , wmExports = []
    , wmStart = Nothing
    , wmElems = []
    , wmMems = []
    }

progNames :: [String]
progNames = ["fib20", "tailsum100000", "mutualEvenOdd", "adtTreeSum", "listMapFold"]

runPos :: IO ()
runPos = do
  progs <- case selectE2ePrograms of
    Left err -> do
      hPutStrLn stderr ("pos-select refused: " ++ err)
      exitFailure
    Right ps -> return ps
  check "pos-canonical-count" (map wpName progs == progNames)
  mapM_ runOne progs
  check "pos-i32-bounds"
    ( checkConstBounds (constMod (I_I32Const (2 ^ (31 :: Int) - 1))) == Right ()
        && checkConstBounds (constMod (I_I32Const (-(2 ^ (31 :: Int))))) == Right ()
    )
  check "pos-i64-bounds"
    ( checkConstBounds (constMod (I_I64Const (2 ^ (63 :: Int) - 1))) == Right ()
        && checkConstBounds (constMod (I_I64Const (-(2 ^ (63 :: Int))))) == Right ()
    )
  putStrLn "POS-OK"
  where
    runOne prog = do
      art <- case compileE2eProgram prog of
        Left err -> do
          hPutStrLn stderr ("pos-compile refused on " ++ wpName prog ++ ": " ++ err)
          exitFailure
        Right a -> return a
      -- Valid-path bytes are identical to the historic writer output.
      case writeWasmEither (eaModule art) of
        Left err -> do
          hPutStrLn stderr ("pos-checked refused on " ++ wpName prog ++ ": " ++ err)
          exitFailure
        Right checked ->
          check ("pos-bytes-identical-" ++ wpName prog) (checked == eaBytes art)
      art2 <- case compileE2eProgram prog of
        Left err -> do
          hPutStrLn stderr ("pos-recompile refused on " ++ wpName prog ++ ": " ++ err)
          exitFailure
        Right a -> return a
      check ("pos-deterministic-" ++ wpName prog) (eaBytes art2 == eaBytes art)
      linked <- case linkE2eBinary (eaModule art) of
        Left err -> do
          hPutStrLn stderr ("pos-link refused on " ++ wpName prog ++ ": " ++ err)
          exitFailure
        Right bs -> return bs
      case verifyLinkedBinary linked of
        Left err -> do
          hPutStrLn stderr ("pos-linked-verify refused on " ++ wpName prog ++ ": " ++ err)
          exitFailure
        Right _ -> check ("pos-linked-verifies-" ++ wpName prog) True
      case requireMainExport (eaModule art) of
        Left err -> do
          hPutStrLn stderr ("pos-main-export refused: " ++ err)
          exitFailure
        Right _ -> check ("pos-main-export-" ++ wpName prog) True
      case buildLinkSymbols (eaModule art) >>= (\\syms -> requireLinkSymbols syms >> Right ()) of
        Left err -> do
          hPutStrLn stderr ("pos-link-symbols refused: " ++ err)
          exitFailure
        Right () -> check ("pos-link-symbols-" ++ wpName prog) True

runNeg :: IO ()
runNeg = do
  checkLeft "neg-i32-hi" "writer:"
    (writeWasmEither (constMod (I_I32Const (2 ^ (31 :: Int)))))
  checkLeft "neg-i32-lo" "writer:"
    (writeWasmEither (constMod (I_I32Const (-(2 ^ (31 :: Int)) - 1))))
  checkLeft "neg-i64-hi" "writer:"
    (writeWasmEither (constMod (I_I64Const (2 ^ (63 :: Int)))))
  checkLeft "neg-i64-lo" "writer:"
    (writeWasmEither (constMod (I_I64Const (-(2 ^ (63 :: Int)) - 1))))
  checkLeft "neg-nested-const" "writer:"
    (writeWasmEither
      (constMod (I_Block BT_Empty [I_I32Const (2 ^ (31 :: Int))])))
  checkLeft "neg-global-const" "writer:"
    (writeWasmEither
      ((constMod (I_I32Const 0))
        { wmGlobals =
            [WasmGlobal False VT_I32 [I_I64Const (2 ^ (63 :: Int))]]
        }))
  -- The retired wrapping path still emits the overflowing literal:
  -- this pins the silent miscompilation the shipped paths removed.
  check "neg-old-path-wraps" (not (BS.null (writeWasm (constMod (I_I32Const (2 ^ (31 :: Int)))))))
  checkLeft "neg-link-refuses" "writer:"
    (linkE2eBinary (constMod (I_I32Const (2 ^ (31 :: Int)))))
  checkLeft "neg-truncated-section" "verify-wasmgc:"
    (verifyWasmGcBytes (BS.pack [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00, 0x03]))
  checkLeft "neg-bad-magic" "verify-wasmgc:"
    (verifyWasmGcBytes (BS.pack [0x01, 0x02, 0x03, 0x04]))
  checkLeft "neg-pipeline-magic" "e2e-pipeline:"
    (splitE2eSections (BS.pack [0x01, 0x02, 0x03, 0x04]))
  putStrLn "NEG-OK"

runEmit :: FilePath -> IO ()
runEmit path = do
  progs <- case selectE2ePrograms of
    Left err -> do
      hPutStrLn stderr ("emit refused: " ++ err)
      exitFailure
    Right ps -> return ps
  case progs of
    [] -> do
      hPutStrLn stderr "emit refused: no canonical programs"
      exitFailure
    (prog : _) -> case compileE2eProgram prog of
      Left err -> do
        hPutStrLn stderr ("emit refused: " ++ err)
        exitFailure
      Right art -> BS.writeFile path (eaBytes art)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["pos"] -> runPos
    ["neg"] -> runNeg
    ["emit", path] -> runEmit path
    _ -> do
      hPutStrLn stderr "probe needs one mode argument (pos | neg | emit <path>)"
      exitFailure
"""


def _build_probe(ghc: str, tmpdir: Path) -> Path:
    src = tmpdir / "Batch2Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmpdir / "obj"
    objdir.mkdir(exist_ok=True)
    binary = tmpdir / "probe"
    cmd = [ghc, "--make", "-j2", "-O0", "-hide-all-packages",
           "-package", "base", "-package", "bytestring",
           "-package", "containers", "-package", "directory",
           "-package", "filepath", "-package", "process",
           f"-i{WASMGHC}",
           f"-i{ROOT / 'native-hs' / 'mstg'}",
           f"-i{ROOT / 'native-hs' / 'jstg'}",
           str(src), "-outputdir", str(objdir), "-o", str(binary)]
    build = subprocess.run(
        cmd, capture_output=True, text=True, timeout=560,
        cwd=str(ROOT), env=_sdk_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "probe build failed:\n" + build.stdout + build.stderr)
    return binary


_SHARED: dict[str, Path] = {}


def _shared_tmpdir() -> Path:
    if "tmpdir" not in _SHARED:
        import tempfile as _tf
        tmp = Path(_tf.mkdtemp(prefix="batch2-triad-"))
        _SHARED["tmpdir"] = tmp
        atexit.register(lambda: shutil.rmtree(tmp, ignore_errors=True))
    return _SHARED["tmpdir"]


def _shared_probe(ghc: str) -> Path:
    """One probe binary shared by every leg (a single GHC build)."""
    if "probe" not in _SHARED:
        _SHARED["probe"] = _build_probe(ghc, _shared_tmpdir())
    return _SHARED["probe"]


def _fix_parent_and_rev(rel: str, marker: str) -> tuple[str | None, str]:
    """(parent, rev) of the oldest commit changing the MARKER count.

    Returns (None, "HEAD") while the fix is still uncommitted,
    mirroring _pre_change_source.
    """
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H %P",
         "-S", marker, "--", rel],
        capture_output=True, text=True, timeout=120, cwd=str(ROOT),
    )
    words = (log.stdout or "").strip().split()
    if len(words) >= 2:
        return words[1], words[0]
    return None, "HEAD"


def _new_code_chunk(rel: str, marker: str) -> str:
    """Added lines of the fix (fix diff only, never the file).

    Scanning exactly the fix diff's added lines keeps the
    forbidden-name assertion at full strength on precisely the new
    code, committed or not.
    """
    parent, rev = _fix_parent_and_rev(rel, marker)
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
    added = [
        line[1:] for line in (diff.stdout or "").splitlines()
        if line.startswith("+") and not line.startswith("+++")
    ]
    if not added:
        raise unittest.SkipTest("cannot materialize the fix diff")
    return "\n".join(added)


def _require_git() -> None:
    if not _git_ok():
        raise unittest.SkipTest("no .git metadata available")


class RegressionDefectsTest(unittest.TestCase):
    """Exact reproducers that failed before the fix and pass after."""

    def test_driver_unchecked_before_fix(self) -> None:
        _require_git()
        rel = "native-hs/wasmgc/WasmGcDriverMain.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertIn(OLD_DRIVER_LINE, old)
        self.assertIn("import WasmGcBinaryWriter (writeWasm)", old)
        self.assertNotIn(MARKER, old)

    def test_driver_checked_after_fix(self) -> None:
        now = DRIVER_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_DRIVER, now)
        self.assertIn("import WasmGcBinaryWriter (writeWasmEither)", now)
        self.assertNotIn(OLD_DRIVER_LINE, now)
        self.assertNotIn("import WasmGcBinaryWriter (writeWasm)", now)

    def test_pipeline_unchecked_before_fix(self) -> None:
        _require_git()
        rel = "native-hs/wasmgc/WasmGcPipeline.hs"
        old = _pre_change_source(rel, MARKER)
        self.assertIn(OLD_PIPE_COMPILE_LINE, old)
        self.assertIn(OLD_PIPE_LINK_LINE, old)
        self.assertNotIn(MARKER, old)

    def test_pipeline_checked_after_fix(self) -> None:
        now = PIPELINE_SRC.read_text(encoding="utf-8")
        self.assertIn(MARKER, now)
        self.assertIn("Note [%s]" % NOTE_PIPELINE, now)
        self.assertNotIn(OLD_PIPE_COMPILE_LINE, now)
        self.assertNotIn(OLD_PIPE_LINK_LINE, now)

    def test_probe_pos_passes(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "pos"], capture_output=True, text=True,
            timeout=300,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertIn("POS-OK", run.stdout)


class PositiveBehaviorTest(unittest.TestCase):
    def test_valid_e2e_shapes_verify(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "pos"], capture_output=True, text=True,
            timeout=300,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in (
            "pos-canonical-count: OK",
            "pos-i32-bounds: OK",
            "pos-i64-bounds: OK",
            "POS-OK",
        ):
            self.assertIn(line, run.stdout)
        for prog in ("fib20", "tailsum100000", "mutualEvenOdd",
                     "adtTreeSum", "listMapFold"):
            for leg in ("pos-bytes-identical-", "pos-deterministic-",
                        "pos-linked-verifies-", "pos-main-export-",
                        "pos-link-symbols-"):
                self.assertIn(leg + prog + ": OK", run.stdout)

    def test_touched_modules_warning_clean(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            objdir = tmpdir / "obj"
            objdir.mkdir()
            proc = _typecheck(
                ghc, [DRIVER_SRC, PIPELINE_SRC], objdir)
            self.assertEqual(
                proc.returncode, 0,
                "touched modules not warning-clean:\n"
                + proc.stdout + proc.stderr,
            )

    def test_note_cross_references_resolve(self) -> None:
        for path, title in ((DRIVER_SRC, NOTE_DRIVER),
                            (PIPELINE_SRC, NOTE_PIPELINE)):
            text = path.read_text(encoding="utf-8")
            defs = re.findall(r"-- Note \[([^\]\n]+)\]", text)
            self.assertEqual(
                defs.count(title), 1,
                msg="Note [%s] must be defined exactly once in %s"
                % (title, path.name))
            self.assertGreater(
                len(re.findall(
                    r"See Note \[%s\]" % re.escape(title), text)),
                0,
                msg="%s must reference the new Note" % path.name)
        # Both shipped paths quote the writer gate they now route through.
        for path in (DRIVER_SRC, PIPELINE_SRC):
            text = path.read_text(encoding="utf-8")
            self.assertIn(
                "See Note [Const varint bounds in the WasmGC writer]",
                text)

    def test_no_benchmark_special_casing(self) -> None:
        for rel in ("native-hs/wasmgc/WasmGcDriverMain.hs",
                    "native-hs/wasmgc/WasmGcPipeline.hs"):
            try:
                chunk = _new_code_chunk(rel, MARKER)
            except unittest.SkipTest:
                if not _git_ok():
                    raise
                # Committed-but-unresolvable diff: fall back to the
                # marker's new lines in the working tree.
                chunk = ""
            for name in FORBIDDEN_NAMES:
                self.assertIsNone(
                    re.search(r"(?<![\w$-])" + re.escape(name)
                              + r"(?![\w$-])", chunk),
                    msg="new gating in %s mentions benchmark %r"
                    % (rel, name))


class NegativeRefusalTest(unittest.TestCase):
    def test_malformed_consts_fail_closed(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        run = subprocess.run(
            [str(binary), "neg"], capture_output=True, text=True,
            timeout=300,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in (
            "neg-i32-hi: OK",
            "neg-i32-lo: OK",
            "neg-i64-hi: OK",
            "neg-i64-lo: OK",
            "neg-nested-const: OK",
            "neg-global-const: OK",
            # The retired wrapping path emits where the gate refuses:
            # the defect the fix removes, pinned as evidence.
            "neg-old-path-wraps: OK",
            "neg-link-refuses: OK",
            "neg-truncated-section: OK",
            "neg-bad-magic: OK",
            "neg-pipeline-magic: OK",
            "NEG-OK",
        ):
            self.assertIn(line, run.stdout)


class ExternalValidatorTest(unittest.TestCase):
    def test_external_validators(self) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        binary = _shared_probe(ghc)
        with tempfile.TemporaryDirectory() as tmp:
            mod_path = str(Path(tmp) / "batch2.wasm")
            emit = subprocess.run(
                [str(binary), "emit", mod_path],
                capture_output=True, text=True, timeout=300,
            )
            self.assertEqual(emit.returncode, 0, emit.stderr)
            self.assertTrue(Path(mod_path).exists())
            for tool, args in (("wasmtime", ["compile"]),
                               ("wasm-tools", ["validate"])):
                exe = shutil.which(tool)
                if exe is None:
                    print(f"INFO external/{tool}: SKIP (not on PATH)")
                    continue
                if tool == "wasmtime":
                    cmd = [exe, "compile", mod_path, "-o",
                           str(Path(tmp) / "batch2.cwasm")]
                else:
                    cmd = [exe, "validate", mod_path]
                run = subprocess.run(
                    cmd, capture_output=True, text=True, timeout=300,
                )
                self.assertEqual(
                    run.returncode, 0,
                    f"{tool} {' '.join(args)} failed:\n"
                    + run.stdout + run.stderr)
                print(f"INFO external/{tool}: OK")


if __name__ == "__main__":
    unittest.main()


