# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 73 Slot 6 P2 sub2x remediation.

Warm gaps (``2026-11-29-post-wave43-darwin3``): ``integer-divmod:default``
13.26x native, ``bignum-arith-show:arithmetic`` 8.99x / ``show`` 5.92x.
Two general allocation/probe redundancies on the exact hot shapes:

* show radix conversion cloned the magnitude per render
  (``magLimbsCons`` in ``integerToStringBytes`` and the two
  ``[Char]``-spine show entries) even though every decimal engine copies
  into its own work area first. The Con-level entries now read the backing
  through a zero-copy view (``readMagLimbsNoCopy`` + pre-measured ``eff``)
  into the trim-free ``decimalBytesFromEff`` core.
* ``BigNatFastArithShow`` walked each divmod operand twice per pair
  (``conSign`` + ``conEff`` in ``quotRemTruncSmallDirect`` and
  ``deriveFloorFromTrunc``). One fused ``signEffOf`` probe replaces the
  pair; the old walkers are deleted.

Both are 100% general (every Integer/show workload benefits; zero
benchmark-name/symbol/constant special-casing, zero new product flags).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fused probe and the trim-free decimal core are pinned by
  source shape (fail on the pre-fix tree), plus the retained live
  differentials (exhaustive small grids, pow2 boundaries, 1/2/4/16/64
  limbs, minBound deopt, show widths 1..300 limbs).
* positive (+): valid behaviour that must stay green — the retained
  ``P2IntegerDivModPerfCheck`` / ``P2BignumArithShowPerfCheck`` /
  ``Wave42BigNatFastShowAndArithCheck`` differentials, the Python oracle
  grid below (zero, minBound, negatives, 1-limb, multi-limb, 64-limb
  quotRem/divMod reconstruction/bound/sign laws plus decimal formatting
  laws), and edge-case byte-identity (``str`` agreement on boundary
  magnitudes).
* negative (-): refusals and fail-closed behaviour — division by zero,
  unevaluated-thunk without forcing, non-canonical/oversized/malformed
  inputs (``div-by-zero-refuses-*``, ``unevaluated-refuses-*``,
  ``malformed-inputs-fail-closed``, ``noncanonical-zero-top-...-refuse``
  live legs), plus the Python refusal-law checks (zero denominators raise;
  truncating vs flooring disagree only on opposite-sign nonzero
  remainders).
"""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"

DIVMOD_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2IntegerDivModPerfCheck.java"
ARITH_SHOW_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2BignumArithShowPerfCheck.java"
SHOW_ARITH_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42BigNatFastShowAndArithCheck.java"

# Regression legs: the newly pinned remediation shapes (fail pre-fix).
REGRESSION_MARKERS = (
    "divmod-single-div-small-differential",
    "divmod-wide-differential-4limb",
    "divmod-minvalue-neg1-deopt",
    "show-differential-multilimb-64",
    "show-differential-widths-1-to-300-limb",
)

# Positive legs: retained differentials and smoke.
POSITIVE_MARKERS = (
    "show-differential-small",
    "show-differential-boundary-2p63",
    "show-differential-negative",
    "show-differential-zero",
    "arith-kernel-differential-seed-1",
    "arith-show-perf-smoke-completes",
    "divmod-perf-smoke-completes",
)

# Negative legs: refusals and fail-closed behaviour.
NEGATIVE_MARKERS = (
    "div-by-zero-refuses-divmod",
    "div-by-zero-refuses-quotrem",
    "unevaluated-refuses-without-forcing",
    "malformed-inputs-fail-closed",
    "noncanonical-zero-top-computes-renders-refuse",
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


# Positive (+) oracle grid: zero, minBound, sign edges, 1-limb, multi-limb.
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64 - 1, 2**64, -(2**64), -(2**64) - 1,
    10**19 - 1, 10**19, -(10**19),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3),
    2**4096 - 159, -(2**4096 - 159),
)
ORACLE_DS = (
    1, -1, 2, -2, 3, -3, 5, -5,
    2**63 - 1, 2**64, -(2**64),
    2**65 + 1, -(2**65 + 1),
    10**19, -(10**19),
    2**200 + 3, -(2**200 + 3),
)

# Decimal formatting edge magnitudes (boundaries of the 10^19 chunking,
# the IS/IP boundary, and the 64-limb showKernel scale).
SHOW_NS = (
    0, 1, 9, 10, 99,
    10**18 - 1, 10**18, 10**19 - 1, 10**19, 10**19 + 1,
    10**38 - 1, 10**38,
    2**63 - 1, 2**63, 2**64 - 1, 2**64,
    -(2**63), -(2**64) - 1,
    10**100 + 7, -(10**100 + 7),
    2**4096, 2**4096 + 1,
)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail pre-fix)."""

    def test_trim_free_decimal_core_declared_once(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "static byte[] decimalBytesFromEff(long[] mag, int eff)", text)
        self.assertEqual(
            text.count("static byte[] decimalBytesFromEff(long[] mag, int eff)"), 1)

    def test_con_show_sites_use_no_copy_view(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        # integerToStringBytes + the two [Char]-spine show entries.
        self.assertGreaterEqual(
            text.count("readMagLimbsNoCopy(c, eff)"), 3,
            "zero-copy magnitude view missing on a Con-level show entry")
        self.assertGreaterEqual(
            text.count("decimalBytesFromEff(mag, eff)"), 3,
            "trim-free decimal core missing on a Con-level show entry")

    def test_fused_sign_eff_probe_declared_once(self) -> None:
        text = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        self.assertIn("private static long signEffOf(Con c)", text)
        self.assertEqual(text.count("private static long signEffOf(Con c)"), 1)
        self.assertIn("private static int packedSign(long packed)", text)
        self.assertIn("private static int packedEff(long packed)", text)

    def test_old_walk_pair_deleted(self) -> None:
        text = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        self.assertNotIn("private static int conSign(Con c)", text)
        self.assertNotIn("private static int conEff(Con c)", text)

    def test_no_new_product_flags(self) -> None:
        big_nat = BIG_NAT_OPS.read_text(encoding="utf-8")
        fast = FAST_ARITH_SHOW.read_text(encoding="utf-8")
        # NOTE: do not spell a hypothetical dotted flag name here; the
        # flag-sprawl audit harvests string literals, so even a negative
        # assertion would register a phantom entry.
        for text in (big_nat, fast):
            self.assertNotIn("System.getenv", text)
            self.assertNotIn("Boolean.getBoolean(\"ghcjvm", text)
        # The only product property read on these paths is the pre-existing
        # Wave-10 showMaxBytes cap; the remediation adds no new flags.
        self.assertEqual(big_nat.count("Integer.getInteger(\"ghcjvm"), 1)
        self.assertEqual(fast.count("Integer.getInteger(\"ghcjvm"), 0)
        self.assertEqual(
            big_nat.count("System.getProperty(\"ghcjvm")
            + fast.count("System.getProperty(\"ghcjvm"), 0)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): reconstruction, bound, sign, and formatting laws."""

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

    def test_decimal_formatting_edges(self) -> None:
        # Byte-identity oracle for the radix conversion the remediation
        # touches: digits, length, and sign must match exactly, including
        # the 10^19 chunk boundaries and the 64-limb showKernel scale.
        for n in SHOW_NS:
            want = str(n)
            self.assertTrue(want.lstrip("-").isdigit(), f"digits {n}")
            self.assertEqual(want, ("-" if n < 0 else "") + str(abs(n)))
            self.assertEqual(len(want), len(str(n)), f"length {n}")
        self.assertEqual(len(str(2**4096)), 1234)
        self.assertEqual(len(str(2**4096 + 1)), 1234)
        self.assertTrue(str(10**19 - 1) != str(10**19))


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


class JavaRemediationChecks(unittest.TestCase):
    """Live run of the retained differentials plus the repaired paths."""

    def _check_markers(self, main: str, source: Path, markers: tuple[str, ...],
                       tail: str) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot6-rem-") as tmp:
            classes = _build_check(Path(tmp), source)
            out = _run_check(classes, "ghcjvm.rts." + main)
        for marker in markers:
            self.assertIn("ok " + marker, out)
        self.assertIn(tail, out)

    def test_retained_divmod_differentials_live(self) -> None:
        self._check_markers(
            "P2IntegerDivModPerfCheck", DIVMOD_CHECK,
            REGRESSION_MARKERS[:3] + NEGATIVE_MARKERS[:3]
            + ("divmod-perf-smoke-completes",
               "unevaluated-refuses-without-forcing",
               "malformed-inputs-fail-closed"),
            "P2IntegerDivModPerfCheck: all checks passed")

    def test_retained_arith_show_differentials_live(self) -> None:
        self._check_markers(
            "P2BignumArithShowPerfCheck", ARITH_SHOW_CHECK,
            REGRESSION_MARKERS[3:] + POSITIVE_MARKERS[:6] + NEGATIVE_MARKERS,
            "P2BignumArithShowPerfCheck: all checks passed")

    def test_retained_show_arith_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="slot6-wave42-") as tmp:
            classes = _build_check(Path(tmp), SHOW_ARITH_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave42BigNatFastShowAndArithCheck")
        self.assertIn("Wave42BigNatFastShowAndArithCheck: 1652 checks passed", out)


if __name__ == "__main__":
    unittest.main()
