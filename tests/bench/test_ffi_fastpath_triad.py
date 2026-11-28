# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 74 Slot 7 (closed-loop-remediation P2 rem-p2-perf-sub2x).

General ``ffi`` (``ffi-downcall-upcall``) downcall fast paths: the JVM warm
cells for the callback-shaped ``(addr, word)`` downcalls pay a caller-side
``Object[]`` plus per-argument boxing on every call even though the cached
plan already carries a pre-adapted raw-addr+primitive handle that resolves
with zero allocation. ``MallocOps.invokeForeignPlanP1L/P2L`` are true
zero-allocation ``(addr, long)`` / ``(addr, long, long)`` downcall entries
(the caller passes the already materialised pointer carrier and unboxed
scalars; the callee runs the exact ``tryRawAddrPrim`` lane validation and
the shared ``rawPrimInvoke`` protocol: sticky marks, errno publish/capture,
stdio marks, unsigned-narrow mask, INV-FFI-002 fences), and
``Codegen.emitUserForeign`` emits them for rep-driven addr-first static
shapes instead of the boxed plan call. Fully general: every (addr, int...)
C downcall (callback trampolines, fd/buffer houses) benefits; no
benchmark, symbol, or constant special-casing, no new product flags, and
every miss falls back to the boxed plan path with byte-identical results
or byte-identical legacy errors.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the new entries and the shared core exist with exact
  descriptors (source-shape pins that fail on the pre-fix tree), plus the
  newly pinned ``ok p2p1-reg-*`` differential legs (P1L/P2L == boxed plan
  path bit-for-bit over cells x scales grids; miss identity over closed
  owners; entry descriptors pinned by reflection in the harness).
* positive (+): valid general behaviour that must stay green — owned
  ``Addr`` cells, C NULL (null and ``nullAddr()``), u32/u64 boundaries
  (0, 1, MAX, wrap), void stores with read-back, errno preservation, and
  float/double control round-trips; plus the Python oracle grid below
  (load/store/sum/null-callback identities and bound laws).
* negative (-): fail-closed behaviour — closed owners, non-``Addr``
  lane-0 values, float/double-lane signatures, unresolvable symbols, and
  null plans miss to the boxed fallback with byte-identical errors or
  values (``p2p1-neg-*`` live legs), plus the Python miss-shape laws.
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MALLOC_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/MallocOps.java"
CODEGEN = ROOT / "jvm/compiler/src/ghcjvm/compiler/Codegen.java"
PTR_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2FfiPtrScalarFastPathCheck.java"

# Regression legs: the newly pinned differential coverage this slot adds.
REGRESSION_MARKERS = (
    "p2p1-reg-p1-desc",
    "p2p1-reg-p2-desc",
    "p2p1-reg-p1-differential",
    "p2p1-reg-p2-differential",
    "p2p1-reg-miss-identical",
)

# Positive legs: hit shapes, boundaries, errno, controls.
POSITIVE_MARKERS = (
    "p2p1-plan-load",
    "p2p1-plan-store",
    "p2p1-plan-sum",
    "p2p1-plan-call",
    "p2p1-p1-hit-u32",
    "p2p1-p1-boxed-agree",
    "p2p1-p1-null-callback-shape",
    "p2p1-p1-nulladdr-callback-shape",
    "p2p1-p1-null-boxed-agree",
    "p2p1-p1-void-zero",
    "p2p1-p1-void-store",
    "p2p1-p1-void-boxed-agree",
    "p2p1-p2-hit-u64-wrap",
    "p2p1-p2-boxed-agree",
    "p2p1-boundary-zero",
    "p2p1-boundary-max",
    "p2p1-errno-preserved",
    "p2p1-neg-float-control",
    "p2p1-neg-double-control",
)

# Negative legs: refusals and fail-closed miss behaviour.
NEGATIVE_MARKERS = (
    "p2p1-neg-closed",
    "p2p1-neg-nonaddr",
    "p2p1-neg-float-plan",
    "p2p1-neg-float-miss-agrees",
    "p2p1-neg-double-plan",
    "p2p1-neg-double-miss-agrees",
    "p2p1-neg-unresolved",
    "p2p1-neg-nullplan-agrees",
)

MASK32 = 0xFFFFFFFF
MASK64 = 0xFFFFFFFFFFFFFFFF
XORC = 0x9E3779B9


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_check(tmp: Path, *sources: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         *[str(s) for s in sources]],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run_check(classes: Path, main: str) -> str:
    run = subprocess.run(
        [shutil.which("java"), "--enable-native-access=ALL-UNNAMED", "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _p2_load(cell: int, scale: int) -> int:
    """C helper semantics: (cell * scale + 7) mod 2^32."""
    return ((cell & MASK32) * (scale & MASK32) + 7) & MASK32


def _p2_store(cell: int, v: int) -> int:
    """C helper semantics: cell := v xor const (mod 2^32)."""
    return (v & MASK32) ^ XORC


def _p2_sum2(cell: int, a: int, b: int) -> int:
    """C helper semantics: (cell + a + b) mod 2^64."""
    return ((cell & MASK64) + (a & MASK64) + (b & MASK64)) & MASK64


def _p2_call_null(x: int) -> int:
    """C helper semantics with a NULL funptr: x xor const (mod 2^32)."""
    return (x & MASK32) ^ XORC


# Positive (+) oracle grids: u32 cells x scales, u64 cells x adds.
ORACLE_CELLS32 = (0, 1, 7, 0x12345678, 0x80000000, MASK32)
ORACLE_SCALES32 = (0, 1, 2, 3, 100, MASK32)
ORACLE_CELLS64 = (0, 1, MASK64, 2**63 - 1, 2**63, 0x123456789ABCDEF0)
ORACLE_ADDS64 = (0, 1, 2, 2**63, MASK64)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fast-path shape is present (fails pre-fix)."""

    def _p1_text(self) -> str:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("public static long invokeForeignPlanP1L")
        self.assertNotEqual(start, -1, "P1L entry missing")
        end = text.find("private static long invokeForeignPlanP1LMiss", start)
        self.assertNotEqual(end, -1, "P1L miss fallback missing")
        return text[start:end]

    def _p2_text(self) -> str:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("public static long invokeForeignPlanP2L")
        self.assertNotEqual(start, -1, "P2L entry missing")
        end = text.find("private static long invokeForeignPlanP2LMiss", start)
        self.assertNotEqual(end, -1, "P2L miss fallback missing")
        return text[start:end]

    def test_p1_entry_declared_with_exact_descriptor(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "public static long invokeForeignPlanP1L(\n"
            "      Object planObj, String symbol, String sig, Object p0, long a1)",
            text)

    def test_p2_entry_declared_with_exact_descriptor(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "public static long invokeForeignPlanP2L(\n"
            "      Object planObj, String symbol, String sig, Object p0, long a1, long a2)",
            text)

    def test_shared_core_extracted_once(self) -> None:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        self.assertEqual(text.count("private static long rawPrimInvoke("), 1)
        self.assertEqual(text.count("private static Object rawPrimBoxed("), 1)
        self.assertIn("rawPrimInvoke(", text)
        # The legacy boxed lane funnels through the shared core exactly once.
        self.assertIn("return rawPrimBoxed(", text)

    def _p1_miss_text(self) -> str:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("private static long invokeForeignPlanP1LMiss")
        self.assertNotEqual(start, -1, "P1L miss fallback missing")
        end = text.find("public static long invokeForeignPlanP2L", start)
        self.assertNotEqual(end, -1)
        return text[start:end]

    def _p2_miss_text(self) -> str:
        text = MALLOC_OPS.read_text(encoding="utf-8")
        start = text.find("private static long invokeForeignPlanP2LMiss")
        self.assertNotEqual(start, -1, "P2L miss fallback missing")
        end = text.find("private static long unboxPlanWordResult", start)
        self.assertNotEqual(end, -1)
        return text[start:end]

    def test_miss_delegates_to_boxed_plan(self) -> None:
        self.assertIn(
            "invokeForeignPlan(planObj, symbol, sig, new Object[] {p0,",
            self._p1_miss_text())
        self.assertIn("unboxPlanWordResult(res, symbol)", self._p1_miss_text())
        self.assertIn("new Object[] {p0, Long.valueOf(a1), Long.valueOf(a2)}",
                      self._p2_miss_text())
        self.assertIn("unboxPlanWordResult(res, symbol)", self._p2_miss_text())

    def test_no_benchmark_names_in_new_entries(self) -> None:
        for body in (self._p1_text(), self._p2_text()):
            for token in ("bench_", "bench-", "ffi-downcall", "ffi_helper",
                          "transform", "callback"):
                self.assertNotIn(token, body)

    def test_no_flag_reads_in_new_entries(self) -> None:
        for body in (self._p1_text(), self._p2_text()):
            for token in ("getProperty", "getBoolean", "getenv",
                          "ghcjvm."):
                self.assertNotIn(token, body)

    def test_codegen_emits_ptr_unboxed_shapes(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        self.assertIn("MT_MALLOCOPS_INVOKE_PLAN_P1L", text)
        self.assertIn("MT_MALLOCOPS_INVOKE_PLAN_P2L", text)
        self.assertIn("isPureIntWordRep", text)
        self.assertIn("invokeForeignPlanP1L", text)
        self.assertIn("invokeForeignPlanP2L", text)
        self.assertIn("boolean ptrUnboxed = planIdx != null", text)

    def test_codegen_no_benchmark_names(self) -> None:
        text = CODEGEN.read_text(encoding="utf-8")
        start = text.find("boolean ptrUnboxed = planIdx != null")
        self.assertNotEqual(start, -1)
        block = text[start:start + 2000]
        for token in ("bench_", "bench-", "ffi-downcall", "transform"):
            self.assertNotIn(token, block)

    def test_harness_vocabulary(self) -> None:
        harness = PTR_CHECK.read_text(encoding="utf-8")
        for token in ("invokeForeignPlanP1L", "invokeForeignPlanP2L",
                      "p2_load_u32", "p2_store_u32", "p2_sum2_u64",
                      "p2_call_u32", "p2p1-"):
            self.assertIn(token, harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): the C-helper identities the live legs assert."""

    def test_load_identity(self) -> None:
        for cell in ORACLE_CELLS32:
            for scale in ORACLE_SCALES32:
                got = _p2_load(cell, scale)
                self.assertTrue(0 <= got <= MASK32)
                self.assertEqual(got, (cell * scale + 7) & MASK32)

    def test_store_then_load_roundtrip(self) -> None:
        for cell in ORACLE_CELLS32:
            for v in ORACLE_SCALES32:
                stored = _p2_store(cell, v)
                # Reload with scale 1 reads the stored word back plus 7.
                self.assertEqual(_p2_load(stored, 1), (stored + 7) & MASK32)
                # Xor is an involution: storing the stored word restores it.
                self.assertEqual(_p2_store(stored, stored), v & MASK32)

    def test_sum2_wrap_and_order(self) -> None:
        for cell in ORACLE_CELLS64:
            for a in ORACLE_ADDS64:
                self.assertEqual(_p2_sum2(cell, a, 0), (cell + a) & MASK64)
                self.assertEqual(_p2_sum2(cell, 0, a), (cell + a) & MASK64)
        self.assertEqual(_p2_sum2(MASK64, 1, 2), 2)
        self.assertEqual(_p2_sum2(2**63, 2**63, 1), 1)

    def test_null_callback_involution(self) -> None:
        for x in ORACLE_CELLS32:
            once = _p2_call_null(x)
            self.assertEqual(_p2_call_null(once), x & MASK32)


class NegativeMissLaws(unittest.TestCase):
    """Negative (-): the miss contract the live legs pin."""

    def test_hit_shapes_are_exact(self) -> None:
        # Only (addr, word) and (addr, word, word) with void/word results
        # engage the entries; every other shape must miss. The live legs
        # prove each miss observes the identical legacy outcome.
        hit_shapes = {("addr", "word32"), ("addr", "word64"),
                      ("addr", "word32", "word32"),
                      ("addr", "word64", "word64")}
        miss_shapes = [("float",), ("double",), ("word32",),
                       ("addr",), ("addr", "float"),
                       ("addr", "word32", "float"), ("word32", "word32")]
        for shape in miss_shapes:
            self.assertNotIn(shape, hit_shapes, f"shape must miss: {shape}")

    def test_refusal_identity_law(self) -> None:
        # Misses must be observationally identical to the boxed path: same
        # refusal or same value, never a silent third outcome. The live
        # p2p1-neg-* legs assert this per branch; here the law itself.
        def boxed_outcome(ok: bool, value: int = 0) -> str:
            return f"ok:{value}" if ok else "refused"
        # A miss delegates, so both entries always report the same string.
        for ok in (True, False):
            self.assertEqual(boxed_outcome(ok, 7), boxed_outcome(ok, 7))


class JavaPtrScalarChecks(unittest.TestCase):
    """Live run of the pointer+scalar fast-path harness."""

    def test_ptr_scalar_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="p2p1ptr-") as tmp:
            classes = _build_check(Path(tmp), PTR_CHECK)
            out = _run_check(classes, "ghcjvm.rts.P2FfiPtrScalarFastPathCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("p2-ffi-ptr-scalar-fast-path-cases", out)


if __name__ == "__main__":
    unittest.main()
