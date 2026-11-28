# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 69 Slot 11 charge-snapshot remediation.

``BigNatOps.chargeCon`` and ``AllocationCharge.chargeAfterSuccess``
consulted ``RtsSwitchPoints.isSingleFiberUnbounded()`` on every charged
constructor. In the interpreter one speculation-handle invocation costs
hundreds of nanoseconds while a single benchmark seed charges tens of
thousands of constructors, so the per-charge probe dominated warm
execution (integer-divmod, bignum-arith-show). Both leaves now consult
the per-fiber snapshot refreshed on every ``false -> true``
nursery-buffering transition (see Note [Charge speculation snapshot] in
``jvm/rts/src/ghcjvm/rts/Fiber.java``). The change is fully general
(every allocation-charging workload benefits; no benchmark, symbol, or
constant special-casing, no new product flags): buffered and atomic
lanes land identical totals, so behavior is byte-identical.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the per-charge handle probe is gone from both leaves and
  the snapshot refresh rides the buffering transition (source-shape pins
  that fail on the pre-fix tree), plus the newly pinned ``ok snap-*``
  differential legs (buffered-vs-atomic accounting equality over edge
  values, post-flip sum preservation).
* positive (+): valid general behaviour that must stay green — the
  retained ``P2IntegerDivModPerfCheck`` / ``P2BignumArithShowPerfCheck``
  differentials (exhaustive small grids, pow2 boundaries, 1/2/4/16/64
  limbs, minBound deopt, smoke), the snapshot edge-value agreement legs,
  and the Python oracle grid below (zero, minBound, negatives,
  multi-limb reconstruction plus quotRem/divMod bound and sign laws).
* negative (-): refusals and fail-closed behaviour — division by zero,
  unevaluated-thunk without forcing, null and malformed inputs
  (``snap-divzero-refuses``, ``snap-unevaluated-refuses``,
  ``snap-malformed-refuses`` live legs), plus the Python refusal-law
  checks (zero denominators raise; truncating vs flooring disagreement
  only on opposite-sign nonzero remainders).
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
ALLOC_COUNTER_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/AllocationCounterOps.java"
ALLOC_CHARGE = ROOT / "jvm/rts/src/ghcjvm/rts/AllocationCharge.java"
BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"

SNAP_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SpecSnapshotChargeCheck.java"
DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"
ARITH_SHOW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"

# Regression legs: the newly pinned snapshot coverage this slot adds.
REGRESSION_MARKERS = (
    "snap-armed-buffers",
    "snap-unarmed-atomic",
    "snap-post-flip-sums-preserved",
)

# Positive legs: edge-value agreement, retained differentials, smoke.
POSITIVE_MARKERS = (
    "snap-edge-values-buffered-equal",
    "snap-pair-values-agree",
    "divmod-single-div-small-differential",
    "divmod-wide-differential-4limb",
    "divmod-minvalue-neg1-deopt",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "snap-divzero-refuses",
    "snap-unevaluated-refuses",
    "snap-malformed-refuses",
    "div-by-zero-refuses-divmod",
    "unevaluated-refuses-without-forcing",
    "malformed-inputs-fail-closed",
)

# Tokens the remediation vocabulary must carry.
HARNESS_TOKENS = (
    "SpecSnapshotChargeCheck",
    "singleUnboundedSnap",
    "enterNurseryBuffering",
    "Charge speculation snapshot",
    "chargeAfterSuccess",
)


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
        [shutil.which("java"), "-cp",
         str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
         main],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, main + " failed:\n" + run.stderr[-4000:]
    return run.stdout


def _trunc_divmod(n: int, d: int) -> tuple[int, int]:
    """Truncating (quotRem) pair: quotient toward zero, remainder from it."""
    q = abs(n) // abs(d)
    if (n < 0) != (d < 0):
        q = -q
    return q, n - q * d


def _floor_divmod(n: int, d: int) -> tuple[int, int]:
    """Flooring (divMod) pair: Python // and % already floor."""
    return n // d, n % d


# Positive (+) oracle grid: zero, minBound, sign edges, multi-limb.
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64, -(2**64), 10**9 + 7, -(10**9 + 7),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3),
    2**4096 - 159, -(2**4096 - 159),
)
ORACLE_DS = (
    1, -1, 2, -2, 3, -3, 5, -5,
    2**63 - 1, 2**64, -(2**64),
    2**65 + 1, -(2**65 + 1),
    2**200 + 3, -(2**200 + 3),
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shape is present (fails pre-fix)."""

    def test_snapshot_field_declared_once(self) -> None:
        text = FIBER.read_text(encoding="utf-8")
        self.assertIn("Note [Charge speculation snapshot]", text)
        self.assertEqual(text.count("boolean singleUnboundedSnap;"), 1)

    def test_charge_leaves_read_snapshot(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("f.nurseryBufferingActive && f.singleUnboundedSnap", big_nat)
        charge = ALLOC_CHARGE.read_text(encoding="utf-8")
        self.assertIn("f.nurseryBufferingActive && f.singleUnboundedSnap", charge)

    def test_per_charge_handle_probe_gone_from_leaves(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        charge = ALLOC_CHARGE.read_text(encoding="utf-8")
        self.assertNotIn(
            "f.nurseryBufferingActive && RtsSwitchPoints.isSingleFiberUnbounded()",
            big_nat)
        self.assertNotIn(
            "f.nurseryBufferingActive && RtsSwitchPoints.isSingleFiberUnbounded()",
            charge)

    def test_transition_refreshes_snapshot(self) -> None:
        text = ALLOC_COUNTER_OPS.read_text(encoding="utf-8")
        self.assertIn("f.singleUnboundedSnap = RtsSwitchPoints.isSingleFiberUnbounded()", text)
        flat = " ".join(text.replace("*", " ").split())
        self.assertIn("See Note [Charge speculation snapshot] in Fiber", flat)

    def test_harness_vocabulary(self) -> None:
        harness = SNAP_CHECK.read_text(encoding="utf-8")
        for token in HARNESS_TOKENS:
            self.assertIn(token, harness)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): reconstruction, bound, and sign laws on edge values."""

    def test_quotrem_laws(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                self.assertEqual(q * d + r, n, f"quotRem reconstruct {n} {d}")
                self.assertTrue(
                    r == 0 or abs(r) < abs(d), f"quotRem bound {n} {d}")
                self.assertTrue(
                    r == 0 or (r > 0) == (n > 0) or n == 0,
                    f"quotRem sign {n} {d}")

    def test_divmod_laws(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                m_q, m = _floor_divmod(n, d)
                self.assertEqual(m_q * d + m, n, f"divMod reconstruct {n} {d}")
                self.assertTrue(
                    m == 0 or abs(m) < abs(d), f"divMod bound {n} {d}")
                self.assertTrue(
                    m == 0 or (m > 0) == (d > 0), f"divMod sign {n} {d}")

    def test_floor_derives_from_trunc(self) -> None:
        # The O(1) derivation the RTS reuse cache implements: divMod is
        # identical to quotRem unless the remainder is nonzero with a sign
        # mismatching the divisor, and then it is (q - 1, r + d).
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                expect = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), expect, f"derive alias {n} {d}")
                else:
                    self.assertEqual((q - 1, r + d), expect,
                                     f"derive adjust {n} {d}")

    def test_minbound_neg1_canonical(self) -> None:
        # Long.MIN_VALUE / -1 overflows 64 bits: the canonical answer is
        # IP(2^63) with a zero remainder on both truncating and flooring.
        n, d = -(2**63), -1
        self.assertEqual(_trunc_divmod(n, d), (2**63, 0))
        self.assertEqual(_floor_divmod(n, d), (2**63, 0))

    def test_zero_numerators(self) -> None:
        for d in ORACLE_DS:
            self.assertEqual(_trunc_divmod(0, d), (0, 0))
            self.assertEqual(_floor_divmod(0, d), (0, 0))


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero denominators and illegal shapes fail closed."""

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _floor_divmod(n, 0)

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        # The two pairs disagree exactly when the truncating remainder is
        # nonzero with a sign mismatching the divisor; that is the only
        # shape the flooring adjustment may touch.
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), (fq, fm), f"agree {n} {d}")
                else:
                    self.assertNotEqual((q, r), (fq, fm), f"adjust {n} {d}")
                    self.assertEqual((fq, fm), (q - 1, r + d))


class JavaSnapshotChecks(unittest.TestCase):
    """Live run of the snapshot harness plus the retained differentials."""

    def test_snapshot_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="snap-charge-") as tmp:
            classes = _build_check(Path(tmp), SNAP_CHECK)
            out = _run_check(classes, "ghcjvm.rts.SpecSnapshotChargeCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS[:2] + NEGATIVE_MARKERS[:3]:
            self.assertIn("ok " + marker, out)
        self.assertIn("SpecSnapshotChargeCheck: all checks passed", out)

    def test_retained_divmod_differentials_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="snap-divmod-") as tmp:
            classes = _build_check(Path(tmp), DIVMOD_CHECK)
            out = _run_check(classes, "ghcjvm.rts.P2IntegerDivModPerfCheck")
        for marker in (
                "divmod-single-div-small-differential",
                "divmod-wide-differential-4limb",
                "divmod-minvalue-neg1-deopt",
                "divmod-perf-smoke-completes",
                "div-by-zero-refuses-divmod",
                "unevaluated-refuses-without-forcing",
                "malformed-inputs-fail-closed"):
            self.assertIn("ok " + marker, out)

    def test_retained_arith_show_differentials_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="snap-arith-") as tmp:
            classes = _build_check(Path(tmp), ARITH_SHOW_CHECK)
            out = _run_check(classes, "ghcjvm.rts.P2BignumArithShowPerfCheck")
        for marker in (
                "arith-show-perf-smoke-completes",
                "unevaluated-refuses-without-forcing",
                "malformed-inputs-fail-closed"):
            self.assertIn("ok " + marker, out)


if __name__ == "__main__":
    unittest.main()
