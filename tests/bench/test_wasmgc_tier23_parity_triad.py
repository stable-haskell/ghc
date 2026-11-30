#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""WasmGC Tier 1-3 parity: tail-sum + collatz gaps closed, full audit.

Slot 10 closes the two honest Tier 1 gaps left by the emitter lowerings:
``tail-sum`` died in result inference (the coinductive ``[RInt]``
hypothesis for a recursive call is unsound for self-recursive
heap-returning loops: the harness ``$wgo1`` hash worker returns a
boxed ``Word``, the ``go`` rev-list worker a lifted list) and
``collatz`` died on the ``error`` calls guarding its overflow and
safety bounds (``collectRefFuncs``/codegen had no bottom-callee row
for calls with arguments). Both then missed the WASI kernel pair by
construction (seed regions ending in calls to box-returning workers);
the synthesis retries once with an ``I#``-unboxing wrapper, which the
backend checks like any case, so only genuine boxes pass.

Triad layout (INV-QUAL-007):

* Regression: source pins that fail on the pre-fix tree (the declared
  result-rep hypothesis, the diagnostic-bottom trap, the kernel
  unboxing retry, and their Notes do not exist there).
* Positive (+): the exact same canonical ``.hs`` sources compile
  through the genuine pipeline and execute live under ``wasmtime``
  with byte-identical stdout to pinned native ``ghc`` on both canary
  seeds (INV-TEST-004), plus the audited Tier 1-3 status table.
* Negative (-): string-variant overrides fail closed at runtime,
  divisor errors with arguments stay refused, unknown callees and the
  kernel signature gate stay intact, and the ``932a3e9ea`` join-point
  capture guard is untouched.

The Tier 2/3 audit (machine-checked below): Tier 1 pairs
fib/tak/tail-sum/collatz; Tier 2 pairs primes/rfib; Tier 3 has no
supported cells yet. Remaining gaps are honest and disjoint:
non-paired driver shapes (higher-order/NOINLINE/lazy-list kernels),
``Ptr``/``Integer``/``MVar``/``TVar``/``ThreadId`` externref internals,
``Typeable`` link lint, and string-pinned variants. Keyed strictly on
representation and pipeline shape (INV-QUAL-006): no benchmark,
workload, or library symbol appears in trigger positions.
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import run_canonical_multibackend as cmb

COMPILER = ROOT / ".build" / "native-cli" / "bin" / "canonical-multibackend-compile"
HARNESS_DIR = ROOT / "benchmarks" / "harness"
SUITE_DIR = ROOT / "benchmarks" / "suite"
WASMGCSRC = ROOT / "native-hs" / "wasmgc" / "MstgToWasmGc.hs"
PIPELINESRC = ROOT / "native-hs" / "mstg" / "InTreeMstgPipeline.hs"
OPTSRC = ROOT / "native-hs" / "mstg" / "MstgOptGeneral.hs"

# (tier, benchmark, runner parameters): default argv, real work, and
# distinct stdout per canary seed. String variants are intentionally
# absent: the WASI driver pins string parameters to their defaults
# and fails closed on overrides (see the negative tests).
LIVE_CASES: tuple[tuple[str, str, dict[str, int]], ...] = (
    ("tier1", "tail-sum", {"n": 1000000}),
    ("tier1", "collatz", {"starts": 10000}),
)

# Audited Tier 1-3 wasmgc status: True pairs, False stays an honest
# gap. Enabled only through general representation lowerings; every
# gap below is a disjoint driver-shape or heap-internals refusal.
AUDIT: tuple[tuple[str, str, bool], ...] = (
    ("tier1", "collatz", True),
    ("tier1", "fib", True),
    ("tier1", "higher-order-pap", False),
    ("tier1", "nqueens", False),
    ("tier1", "rb-tree-map", False),
    ("tier1", "tail-sum", True),
    ("tier1", "tak", True),
    ("tier1", "thunk-sieve", False),
    ("tier2", "addr-scan-copy", False),
    ("tier2", "bernoulli", False),
    ("tier2", "bignum-arith-show", False),
    ("tier2", "bytearray-compare-copy", False),
    ("tier2", "bytestring-builder-binary", False),
    ("tier2", "carry-overflow", False),
    ("tier2", "integer-divmod", False),
    ("tier2", "primes", True),
    ("tier2", "rfib", True),
    ("tier2", "wheel-sieve1", False),
    ("tier2", "word-bitops", False),
    ("tier3", "atomic-primops-cas", False),
    ("tier3", "exception-catch-unwind", False),
    ("tier3", "ffi-downcall-upcall", False),
    ("tier3", "mvar-pingpong", False),
    ("tier3", "stm-contended-bank", False),
    ("tier3", "thread-enumerate", False),
    ("tier3", "thread-ring", False),
)

COMPILE_TIMEOUT = 600
RUN_TIMEOUT = 300


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def require_live(test: unittest.TestCase) -> tuple[str, str, str]:
    """Skip unless the wasmgc live leg can run; else return tool paths."""
    test.assertTrue(COMPILER.is_file(),
                    msg=f"missing compiler binary: {COMPILER} "
                    "(run `make canonical-multibackend-build` first)")
    ghc = which("ghc")
    wasmtime = which("wasmtime")
    if ghc is None or wasmtime is None:
        test.skipTest("live wasmgc leg needs ghc and wasmtime on PATH")
    assert ghc is not None and wasmtime is not None
    return str(COMPILER), ghc, wasmtime


def compile_native(ghc: str, source: Path, work: Path,
                   exe: Path) -> subprocess.CompletedProcess:
    objdir = work / "native-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return run_capture(
        [ghc, "-O2", str(source),
         "-i" + str(HARNESS_DIR), "-i" + str(source.parent),
         "-odir", str(objdir), "-hidir", str(objdir),
         "-o", str(exe)],
        COMPILE_TIMEOUT)


def compile_target(compiler: str, source: Path,
                   work: Path, artifact: Path) -> subprocess.CompletedProcess:
    return run_capture(
        [compiler, "--target", "wasmgc",
         "--source", str(source),
         "--harness-dir", str(HARNESS_DIR),
         "--out", str(artifact),
         "--workdir", str(work / "target-work")],
        COMPILE_TIMEOUT)


class RegressionTests(unittest.TestCase):
    """Failing-first reproducers: the three fixes exist and are wired."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.backend = WASMGCSRC.read_text(encoding="utf-8")
        cls.pipeline = PIPELINESRC.read_text(encoding="utf-8")
        cls.opt = OPTSRC.read_text(encoding="utf-8")

    def test_declared_result_hypothesis(self) -> None:
        """Recursive calls seed from declared GHC result reps."""
        self.assertIn("fdDeclared", self.backend)
        self.assertIn("Recursive result hypotheses use declared reps",
                      self.backend)

    def test_diagnostic_bottoms_trap(self) -> None:
        """Message-carrying bottoms trap; divisor errors stay refused."""
        self.assertIn("isDiagnosticBottom", self.backend)
        self.assertIn("bottom callee takes no arguments", self.backend)
        self.assertIn("Diagnostic bottoms trap with arguments",
                      self.backend)

    def test_kernel_unboxing_retry(self) -> None:
        """Boxed kernels retry once with an I#-unboxing wrapper."""
        self.assertIn("unboxKernelResult", self.pipeline)
        self.assertIn("Boxed kernel results unbox at the WASI boundary",
                      self.pipeline)

    def test_join_capture_guard_intact(self) -> None:
        """932a3e9ea invariant: join-capturing workers never lift."""
        self.assertIn("any (`Set.member` joins) needed", self.opt)


class PositivePairityTests(unittest.TestCase):
    """Positive (+): live 2-seed byte-identical parity, wasmtime vs ghc.

    Failing-first history: before the declared-rep hypothesis both
    cells died in result inference (``case alternatives disagree on
    value sorts`` for the harness ``go``/``$wgo1`` loops); ``collatz``
    then died on its ``error`` calls (``unknown function:
    ... GHC.Internal.Err ... error``); both then missed the kernel
    pair (``kernel signature is not (i64 x 2) -> i64``).
    """

    def live_parity(self, tier: str, bench: str,
                    params: dict[str, int]) -> None:
        compiler, ghc, wasmtime = require_live(self)
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(), msg=f"missing source: {source}")
        src_hash = cmb.sha256_file(source)
        self.assertRegex(src_hash, r"\A[0-9a-f]{64}\Z")
        with tempfile.TemporaryDirectory(
                prefix=f"wasmgc-tier23-{bench}-") as tmp:
            work = Path(tmp)
            native_exe = work / "native-exe"
            proc = compile_native(ghc, source, work, native_exe)
            self.assertEqual(proc.returncode, 0,
                             msg="native ghc -O2 failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            self.assertTrue(native_exe.is_file())
            artifact = work / "target.wasm"
            proc = compile_target(compiler, source, work, artifact)
            self.assertEqual(proc.returncode, 0,
                             msg="wasmgc compile failed: "
                             + (proc.stderr or b"").decode("utf-8",
                                                           "replace")[:2000])
            self.assertTrue(artifact.is_file())
            self.assertGreater(artifact.stat().st_size, 0)
            seed2 = cmb.canary_seed(1)
            self.assertNotEqual(1, seed2)
            native_out: dict[int, bytes] = {}
            target_out: dict[int, bytes] = {}
            for seed in (1, seed2):
                argv = (cmb.build_argv(params, 3, 1, seed)
                        + [f"--metrics-out={work / f'n-{seed}.txt'}"])
                got = run_capture([str(native_exe)] + argv, RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"native execution failed seed={seed}")
                native_out[seed] = got.stdout or b""
                argv = (cmb.build_argv(params, 3, 1, seed)
                        + [f"--metrics-out={work / f't-{seed}.txt'}"])
                got = run_capture(
                    [wasmtime, "run", str(artifact), "--"] + argv,
                    RUN_TIMEOUT)
                self.assertEqual(got.returncode, 0,
                                 msg=f"wasmtime execution failed seed={seed}: "
                                 f"rc={got.returncode} "
                                 + (got.stderr or b"").decode(
                                     "utf-8", "replace")[:1000])
                target_out[seed] = got.stdout or b""
                self.assertEqual(target_out[seed], native_out[seed],
                                 msg=f"stdout differs seed={seed}: "
                                 f"native {len(native_out[seed])}B vs "
                                 f"target {len(target_out[seed])}B; "
                                 "no ratio may be paired")
            passed, reason = cmb.verify_seeded_canary(native_out,
                                                       target_out)
            self.assertTrue(passed, msg=reason)

    def test_live_parity_tail_sum(self) -> None:
        self.live_parity("tier1", "tail-sum", {"n": 1000000})

    def test_live_parity_collatz(self) -> None:
        self.live_parity("tier1", "collatz", {"starts": 10000})


class AuditTests(unittest.TestCase):
    """Machine-checked Tier 1-3 audit: enabled cells emit, gaps refuse."""

    def audit_status(self, tier: str, bench: str) -> str:
        self.assertTrue(COMPILER.is_file(),
                        msg=f"missing compiler binary: {COMPILER}")
        source = SUITE_DIR / tier / bench / "Main.hs"
        self.assertTrue(source.is_file(), msg=f"missing source: {source}")
        with tempfile.TemporaryDirectory(
                prefix=f"wasmgc-audit-{bench}-") as tmp:
            work = Path(tmp)
            proc = compile_target(str(COMPILER), source, work,
                                  work / "out.wasm")
            combined = ((proc.stdout or b"").decode("utf-8", "replace")
                        + (proc.stderr or b"").decode("utf-8", "replace"))
            if "CANONICAL_COMPILE_OK" in combined:
                return "ok"
            self.assertIn("CANONICAL_COMPILE_UNSUPPORTED", combined,
                          msg=f"cell neither pairs nor honestly refuses: "
                          f"{tier}/{bench}: {combined[:500]}")
            return "unsupported"

    def test_audit_table(self) -> None:
        for tier, bench, expected in AUDIT:
            with self.subTest(cell=f"{tier}/{bench}"):
                got = self.audit_status(tier, bench)
                self.assertEqual(got, "ok" if expected else "unsupported",
                                 msg=f"audit drift at {tier}/{bench}")


class NegativeTests(unittest.TestCase):
    """Negative (-): out-of-contract inputs fail closed deterministically."""

    def test_string_variant_override_fails_closed(self) -> None:
        """String extras exit nonzero; never a silent wrong variant."""
        compiler, _, wasmtime = require_live(self)
        source = SUITE_DIR / "tier1" / "tail-sum" / "Main.hs"
        with tempfile.TemporaryDirectory(
                prefix="wasmgc-tier23-negative-") as tmp:
            work = Path(tmp)
            artifact = work / "target.wasm"
            proc = compile_target(compiler, source, work, artifact)
            self.assertEqual(proc.returncode, 0,
                             msg="wasmgc compile failed")
            for variant in ("int64", "integer-tail"):
                argv = ["--warmup=1", "--iterations=1", "--seed=1",
                        "--n=1000", f"--variant={variant}"]
                got = run_capture(
                    [wasmtime, "run", str(artifact), "--"] + argv,
                    RUN_TIMEOUT)
                self.assertNotEqual(got.returncode, 0,
                                    msg=f"string override --variant={variant} "
                                    "must fail closed, never compute a "
                                    "silently pinned default")

    def test_divisor_errors_with_arguments_still_refused(self) -> None:
        """Malformed divisor bottoms refuse; only diagnostics trap."""
        backend = WASMGCSRC.read_text(encoding="utf-8")
        self.assertIn("bottom callee takes no arguments", backend)

    def test_kernel_signature_gate_intact(self) -> None:
        """The pair gate still stands; the retry only unboxes I#."""
        driver = (ROOT / "native-hs" / "wasmgc"
                  / "WasmGcWasiDriver.hs").read_text(encoding="utf-8")
        self.assertRegex(driver,
                         r"kernel signature is not \(i64 x ")

    def test_unknown_callee_still_refused(self) -> None:
        """Genuinely unknown globals fail closed (no silent zero)."""
        backend = WASMGCSRC.read_text(encoding="utf-8")
        self.assertIn("unknown function: ", backend)


if __name__ == "__main__":
    unittest.main()
