# SPDX-License-Identifier: Apache-2.0
"""LLVM Phase-B ``tier2/primes`` SIGTRAP triad.

Covers the recursive lambda-lifting join-point capture bug in
``native-hs/mstg/MstgOptGeneral.hs`` (``passLambdaLift``/``tryLift``):
lifting a worker that captures ``jumped-to`` join points floated the
control labels as leading value parameters, so every rewritten call
passed labels where the worker body expects values. The LLVM backend
then materialized each label as a first-class function closure whose
``funTag`` its unboxing check rejects, trapping the program with
``llvm.trap`` (``SIGTRAP``, ``rc=133``) on every input size -- even
``count=20`` -- while ``opt -passes=verify`` stayed clean and native
paired byte-identically.

INV-QUAL-007 triad: (+) probes pair byte-identical native/target
stdout on two canary seeds through the real pipeline (``opt
-passes=verify`` + ``clang`` link, zero Python at compile time);
(-) probes refuse or fail closed loudly and deterministically
(corrupt ``.bc`` never links, unknown C symbols fail the link naming
the symbol); the regression probe below failed before this slice as a
``Trace/BPT trap`` (``rc=133``) at canonical size and pairs after it.
The fix is keyed strictly on the ``jumped-to`` update flag -- no
benchmark, module, or symbol name appears in any trigger position
(INV-QUAL-006) -- and the LLVM backend itself is untouched: its
``funTag`` rejection is the correct fail-closed behavior for a broken
input, so no assertion or oracle is weakened (INV-TEST-003).

Kept files: ``native-hs/llvm/MstgToLlvmBitcode.hs``,
``native-hs/mstg/MstgOpt.hs``, ``native-hs/clr/`` and
``native-hs/wasmgc/`` are untouched by this slice.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

LLVM_BACKEND = REPO / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
LAMBDA_LIFT = REPO / "native-hs" / "mstg" / "MstgOptGeneral.hs"
RUNNER = REPO / "scripts" / "run_canonical_multibackend.py"
HARNESS_DIR = REPO / "benchmarks" / "harness"
SUITE_DIR = REPO / "benchmarks" / "suite"

COMPILE_TIMEOUT = 900
PROBE_TIMEOUT = 600
RUN_TIMEOUT = 300
LINK_TIMEOUT = 300

BC_MAGIC = b"BC\xc0\xde"

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"


def find_pinned_ghc() -> str:
    """The oracle must be the pinned GHC 9.14."""
    candidates = []
    env = os.environ.get("PINNED_GHC")
    if env:
        candidates.append(env)
    import glob as _glob
    candidates.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        candidates.append(which)
    if not candidates:
        raise AssertionError("no GHC found for the oracle leg")
    return candidates[0]


def find_clang() -> str:
    clang = shutil.which("clang")
    if clang is None:
        raise AssertionError("clang not on PATH (target link leg)")
    return clang


def llvm_tool(name: str) -> str:
    """Absolute path of an LLVM tool via ``LLVM_BIN``, or PATH."""
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    cand = bindir / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    found = shutil.which(name)
    if found is not None:
        return found
    raise AssertionError(f"missing LLVM tool {name}")


def run_capture(argv: list[str], timeout: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"command timed out after {timeout}s: {argv[0]}") from exc


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    """The oracle must be the pinned GHC 9.14."""
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14",
                  (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def build_native(ghc: str, source: Path, harness: Path, src_inc: Path,
                 work: Path, tag: str) -> tuple[Path, subprocess.CompletedProcess]:
    """Compile one probe natively."""
    work.mkdir(parents=True, exist_ok=True)
    exe = work / tag
    argv = ([ghc, "-O2", str(source)]
            + ["-i" + str(harness), "-i" + str(src_inc),
               "-I" + str(src_inc), "-o", str(exe)])
    return exe, run_capture(argv, COMPILE_TIMEOUT)


def compile_target(compiler: str, target: str, source: Path, work: Path,
                   tag: str) -> tuple[Path, subprocess.CompletedProcess]:
    work.mkdir(parents=True, exist_ok=True)
    artifact = work / tag
    argv = [compiler, "--target", target, "--source", str(source),
            "--harness-dir", str(HARNESS_DIR), "--out", str(artifact),
            "--workdir", str(work / (tag + ".work"))]
    return artifact, run_capture(argv, COMPILE_TIMEOUT)


def link_target(test: unittest.TestCase, clang: str, artifact: Path,
                work: Path, tag: str) -> Path:
    """Link one target ``.bc``."""
    exe = work / tag
    proc = run_capture([clang, str(artifact), "-o", str(exe)], LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="clang link of target .bc failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    return exe


def run_suite_parity(test: unittest.TestCase, compiler: str, ghc: str,
                     clang: str, opt: str, bench: str, variant: str,
                     params: dict[str, int], work: Path) -> None:
    """Compile one canonical suite cell natively and to llvm-pb, verify
    the ``.bc``, link, and prove byte-identical stdout on both canary
    seeds (INV-TEST-004)."""
    cell_dir = SUITE_DIR / "tier2" / bench
    source = cell_dir / "Main.hs"
    src_hash = cmb.sha256_file(source)
    test.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
    assert_pinned_ghc(test, ghc)
    run_dir = work / "run"
    run_dir.mkdir(parents=True, exist_ok=True)
    native_exe, proc = build_native(ghc, source, HARNESS_DIR, cell_dir,
                                    run_dir, f"native-{bench}-{variant}")
    test.assertEqual(proc.returncode, 0,
                     msg="pinned ghc -O2 failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    artifact, proc = compile_target(compiler, "llvm-pb", source, run_dir,
                                    f"{bench}-{variant}.bc")
    test.assertEqual(proc.returncode, 0,
                     msg="target compile failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    test.assertEqual(artifact.read_bytes()[:4], BC_MAGIC)
    proc = run_capture([opt, "-passes=verify", str(artifact),
                        "-o", str(run_dir / f"{bench}-{variant}.verified.bc")],
                       LINK_TIMEOUT)
    test.assertEqual(proc.returncode, 0,
                     msg="opt -passes=verify failed: "
                     + (proc.stderr or b"").decode("utf-8",
                                                   "replace")[:2000])
    target_exe = link_target(test, clang, artifact, run_dir,
                             f"target-{bench}-{variant}")
    seed2 = cmb.canary_seed(1)
    test.assertNotEqual(1, seed2)
    native_out: dict[int, bytes] = {}
    target_out: dict[int, bytes] = {}
    for seed in (1, seed2):
        argv = (cmb.build_argv(dict(params, variant=variant), 1, 0, seed)
                + [f"--metrics-out={run_dir / f'n-{bench}-{variant}-{seed}.txt'}"])
        got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg=f"native execution failed seed={seed}")
        native_out[seed] = got.stdout or b""
        argv = (cmb.build_argv(dict(params, variant=variant), 1, 0, seed)
                + [f"--metrics-out={run_dir / f't-{bench}-{variant}-{seed}.txt'}"])
        got = run_capture([str(target_exe)] + argv, RUN_TIMEOUT)
        test.assertEqual(got.returncode, 0,
                         msg="target execution failed "
                         f"seed={seed} (rc={got.returncode})")
        target_out[seed] = got.stdout or b""
        test.assertEqual(target_out[seed], native_out[seed],
                         msg=f"stdout differs seed={seed}: "
                         f"native {len(native_out[seed])}B vs "
                         f"target {len(target_out[seed])}B; "
                         "no ratio may be paired")
        test.assertNotEqual(target_out[seed], b"",
                            msg="empty target stdout")
        test.assertNotEqual(native_out[seed], b"",
                            msg="empty native stdout")
    test.assertNotEqual(native_out[1], native_out[seed2],
                        msg="oracle stdout constant across seeds: "
                        "seeded canary is required")


class PhaseBPrimesContractTests(unittest.TestCase):
    """Source contract: the lambda-lift join-point guard exists and
    stays general.

    Failing-first history: before this slice the recursive
    lambda-lift floated join-capturing workers to top level, so
    ``tier2/primes`` trapped (``rc=133``) at every input size while
    ``opt -passes=verify`` stayed clean and native paired.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_join_capture_guard(self) -> None:
        src = self._read(LAMBDA_LIFT)
        self.assertIn("Note [Lambda lifting skips join-point captures]",
                      src,
                      msg="missing join-point capture Note")
        self.assertIn("See Note [Lambda lifting skips join-point captures]",
                      src,
                      msg="dangling Note [Lambda lifting skips join-point captures]")
        self.assertIn("joinsOf", src,
                      msg="missing join-point binder collector")
        self.assertIn('"jumped-to"', src,
                      msg="join-point detection must key on the update flag")
        guard = src.split("length needed > lambdaLiftCap")[1].split(
            "boundIdentsExpr body")[0]
        self.assertIn("joins", guard,
                      msg="lift guard must consult the enclosing join set")
        self.assertIn("needed", guard,
                      msg="lift guard must inspect the captured locals")

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name/symbol special-casing (INV-QUAL-006): no
        # benchmark id or bench-local C symbol may appear as a code
        # literal on the canonical path.
        quoted = re.compile(
            r"\"(?:mvar-pingpong|exception-catch-unwind|thread-ring|"
            r"ffi-downcall-upcall|stm-contended-bank|bernoulli|"
            r"bignum-arith-show|fib|tak|collatz|nqueens|wheel-sieve1|"
            r"integer-divmod|bytestring-builder-binary|"
            r"bytearray-compare-copy|"
            r"binary-protocol-codec|huffman-codec-roundtrip|"
            r"incremental-ast-transform|lsm-sorted-run-merge|"
            r"primes|carry-overflow|"
            r"bench_transform|bench_call_cb|ffi_helper)\"")
        for path in (LAMBDA_LIFT, LLVM_BACKEND, RUNNER):
            src = self._read(path)
            hits = quoted.findall(src)
            self.assertEqual(hits, [],
                             msg=f"benchmark literal on canonical path "
                             f"in {path.name}: {hits[:5]}")

    def test_notes_cross_referenced(self) -> None:
        # Every new Note the contract names must have its ``See Note``
        # back-link (mechanical Note discipline, INV-QUAL-004).
        src = self._read(LAMBDA_LIFT)
        self.assertIn("Note [Lambda lifting skips join-point captures]",
                      src)
        self.assertIn("See Note [Lambda lifting skips join-point captures]",
                      src,
                      msg="dangling Note [Lambda lifting skips join-point captures]")


class PhaseBPrimesLiveParityTests(unittest.TestCase):
    """(+) live legs: the primes suite cell pairs through the real
    pipeline (``opt -passes=verify`` + ``clang`` link) at canonical
    and boundary sizes."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="primes-triad-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def _parity(self, bench: str, variant: str,
                params: dict[str, int]) -> None:
        run_suite_parity(self, self.compiler, self.ghc, self.clang,
                         self.opt, bench, variant, params,
                         self.tmp / f"{bench}-{variant}")

    def test_live_primes_default_canonical(self) -> None:
        # Regression: every input size trapped (``rc=133``) before the
        # slice; pairs byte-identically after it.
        self._parity("primes", "default", {"count": 2000})

    def test_live_primes_small_boundary(self) -> None:
        # Positive boundary: the smallest supported count still pairs.
        self._parity("primes", "default", {"count": 100})

    def test_live_primes_upper_boundary(self) -> None:
        # Positive boundary: the largest supported count pairs with no
        # scaling trap.
        self._parity("primes", "default", {"count": 10000})


class PhaseBPrimesNegativeTests(unittest.TestCase):
    """(-) closed-failure legs: gates stay fail-closed after the
    refactor."""

    def setUp(self) -> None:
        self.tmp = Path(tempfile.mkdtemp(prefix="primes-neg-"))
        self.compiler = str(REPO / ".build" / "native-cli" / "bin"
                            / "canonical-multibackend-compile")
        if not Path(self.compiler).is_file():
            self.skipTest("canonical-multibackend-compile not built")
        self.ghc = find_pinned_ghc()
        self.clang = find_clang()
        self.opt = llvm_tool("opt")

    def test_negative_corrupt_bc_never_links(self) -> None:
        cell_dir = SUITE_DIR / "tier1" / "fib"
        source = cell_dir / "Main.hs"
        work = self.tmp / "corrupt"
        _, proc = compile_target(self.compiler, "llvm-pb", source,
                                 work / "run", "corrupt.bc")
        self.assertEqual(proc.returncode, 0)
        artifact = work / "run" / "corrupt.bc"
        raw = bytearray(artifact.read_bytes())
        self.assertGreater(len(raw), 64)
        raw[32] ^= 0xFF
        bad = work / "corrupt-flipped.bc"
        bad.write_bytes(bytes(raw))
        proc = run_capture([self.opt, "-passes=verify", str(bad),
                            "-o", str(work / "corrupt.verified.bc")],
                           LINK_TIMEOUT)
        if proc.returncode == 0:
            proc = run_capture([self.clang, str(bad), "-o",
                                str(work / "target-corrupt")],
                               LINK_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                msg="corrupt .bc linked: the gate "
                                "must fail closed")

    def test_negative_unknown_ffi_label_link_fails(self) -> None:
        # The link leg still fails closed naming the missing symbol
        # (the lambda-lift refactor must not weaken C-linkage errors).
        hs = r"""{-# LANGUAGE ForeignFunctionInterface #-}
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where
import BenchmarkHarness (Params (..), parseParam, runBenchmark)
import Data.Word (Word32)
foreign import ccall unsafe "ext_symbol_that_does_not_exist_xyz" c_missing
  :: Word32 -> IO Word32
kernel :: Int -> Int -> IO Int
kernel n seed = do
  r <- c_missing (fromIntegral (seed + n))
  pure (fromIntegral r)
prepare :: Params -> IO (Int -> IO Int)
prepare params = do
  let n = parseParam params "n" 200
  pure $ \seed -> kernel n seed
main :: IO ()
main = runBenchmark "ext-missing" prepare
"""
        work = self.tmp / "missing"
        work.mkdir(parents=True, exist_ok=True)
        src = work / "missing.hs"
        src.write_text(hs, encoding="utf-8")
        artifact, proc = compile_target(self.compiler, "llvm-pb", src,
                                        work / "run", "missing.bc")
        self.assertEqual(proc.returncode, 0,
                         msg="unknown-label probe should compile: "
                         + (proc.stderr or b"").decode("utf-8",
                                                       "replace")[:1500])
        proc = run_capture([self.opt, "-passes=verify", str(artifact),
                            "-o", str(work / "missing.verified.bc")],
                           LINK_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         msg="well-formed unknown-label .bc verifies")
        proc = run_capture([self.clang, str(artifact), "-o",
                            str(work / "target-missing")], LINK_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            msg="link must fail on the undefined "
                            "C symbol")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertIn("ext_symbol_that_does_not_exist_xyz", err,
                      msg="link failure must name the missing symbol")
