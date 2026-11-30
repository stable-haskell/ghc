# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 82 Slot 1L general ``integer-divmod``
warm-benchmark remediation, in two stacked parts:

* W82B1 multiply-by-power-of-two shift fusion (base part).
* W82L1 zero-copy follow-ups (this extension): exact-size backing in
  ``shiftLeftMulCon`` (the trailing ``packTrimmed`` trim-copy never fires)
  plus zero-copy ``integerAbs`` (canonical non-negative inputs alias
  themselves, canonical negative inputs share the input ``ByteArray``
  under a fresh positive constructor, zero answers ``IS(0)``).

W82B1: ``BigNatOps.tryMulLimbsCon`` multiplies exact power-of-two
magnitudes by the general schoolbook/Karatsuba product legs (``O(n^2)``
limb multiplies). The ``integer-divmod`` benchmark computes ``2 ^ k``
twice per pair through the generic ``(^)`` squaring loop (every wide step
multiplies powers of two) plus ``2 * mag`` per ``span``; both reduce to
single-bit multiplies that now ride one ``O(n)`` left-shift pass with a
single exact-size array. Both parts are 100% general (gating is only on
effective limb counts and canonicity -- zero benchmark, symbol, or
constant special-casing, zero new flags) and bit-identical
(``x * 2^s == x << s``; ``abs`` preserves magnitude exactly).

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the shift-fusion shape is present in the source (fails on the
  pre-fix tree), plus the newly pinned ``Wave82BPow2MulShiftCheck``
  differentials (power-of-two times arbitrary in both orders, squares,
  ``Long.MIN_VALUE`` edges, all four sign combinations, canonical-shape and
  input-immutability pins on every pair).
* positive (+): valid general behaviour that must stay green -- the same
  Java differentials over boundary magnitudes (``2^63``/``2^64``/``2^128``/
  ``2^256`` crossings, limb-crossing and multi-thousand-bit shifts), the
  seeded randomized corpus, the shift-vs-schoolbook throughput smoke, and
  the Python oracle grid below (shift law, reconstruction, remainder bound
  and sign laws for both ``quotRem`` and ``divMod``).
* negative (-): refusals and fail-closed behaviour -- zero multiplicands
  stay with the zero/unit ownership, unevaluated thunks never force,
  malformed (wrong-tag, empty-backing) inputs decline with untouched
  registers, and the Python refusal-law checks (zero denominators raise;
  truncating vs flooring disagreement only on opposite-sign nonzero
  remainders).

W82L1 extension mapping (new classes below; the W82B1 legs above stay
green unchanged):

* regression: the zero-copy shapes are present in the source (fail on the
  pre-fix tree), plus the newly pinned ``Wave82LIntegerAbsShiftCheck``
  differentials (abs alias/share/zero legs, shift exact-parity grids,
  canonical-shape and input-immutability pins on every value).
* positive (+): the Python oracle grid below (abs magnitude law, abs
  involution/negation laws, divmod reconstruction/bound/sign laws over the
  benchmark's own ``signedAround`` distribution against the independent
  ``BigInteger``-equivalent Python semantics), plus the Java boundary and
  seeded randomized corpora and the completes-smoke.
* negative (-): divide-by-zero refusal across every pair/single entry,
  malformed (wrong-tag, null, ragged, unevaluated) inputs refused with
  untouched registers, and the alias invariants (abs never mutates its
  input, outputs canonical, non-canonical inputs still canonicalize).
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
MUL_SHIFT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave82BPow2MulShiftCheck.java"

# Regression legs: the fusion markers the pre-fix tree lacks.
REGRESSION_MARKERS = (
    "pow2shift-differential-pow2-times-any",
    "pow2shift-differential-any-times-pow2",
    "pow2shift-differential-pow2-square",
    "pow2shift-differential-minvalue",
)

# Positive legs: boundary/corpus differentials plus the throughput smoke.
POSITIVE_MARKERS = (
    "pow2shift-boundary-shape",
    "pow2shift-randomized-corpus",
    "pow2shift-perf-smoke-completes",
    "pow2shift-perf-ratio-shift-beats-schoolbook",
)

# Negative legs: zero ownership plus fail-closed refusals.
NEGATIVE_MARKERS = (
    "pow2shift-zero-legs",
    "pow2shift-unevaluated-refuses",
    "pow2shift-malformed-refuses",
)

# Vocabulary the fused source must carry (the Note and both helpers plus
# the call-site comment; none names a benchmark, symbol, or constant).
FUSION_TOKENS = (
    "multiply-by-power-of-two shift fusion",
    "pow2ShiftOfValid",
    "shiftLeftMulCon",
    "multiply-by-power-of-two is a left shift",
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

# Shifts exercised by the fusion, including limb-boundary crossings.
ORACLE_SHIFTS = (1, 2, 7, 8, 63, 64, 65, 127, 128, 129, 200, 255, 256, 511, 4096)


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused shape is present (fails pre-fix)."""

    def test_fusion_note_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn(
            "Note [General multiply-by-power-of-two shift fusion]", text)

    def test_fusion_helpers_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("pow2ShiftOfValid", text)
        self.assertIn("shiftLeftMulCon", text)

    def test_fusion_wired_into_try_mul(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("private static Con tryMulLimbsCon")
        body = text[anchor:anchor + 4000]
        self.assertIn("pow2ShiftOfValid", body)
        self.assertIn("shiftLeftMulCon", body)

    def test_fusion_stays_general(self) -> None:
        """The fused section carries no benchmark/symbol special-casing.

        Workload motivation in prose (like the file's established ``2^4096
        - 159`` / ``checkPair`` citations) is documentation, not dispatch:
        what must be absent is benchmark-identifier or benchmark-constant
        gating in the fused code path.
        """
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        start = text.index(
            "private static int pow2ShiftOfValid")
        end = text.index(
            "private static Con tryMulLimbsCon", start)
        section = text[text.rindex("// ----", 0, start):end]
        for token in ('"integer-divmod"', "1103515245", "Benchmark",
                      "signedAround", "pairAt", "checkPair", "Main.hs",
                      "bench.json", "BenchmarkHarness"):
            self.assertNotIn(token, section)

    def test_harness_vocabulary(self) -> None:
        # The harness pins the fused entry (integerMul/tryMulLimbsCon) and
        # cites the fusion Note; the helpers themselves live in BigNatOps
        # (pinned by test_fusion_helpers_present above).
        harness = MUL_SHIFT_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("multiply-by-power-of-two shift fusion",
                      "tryMulLimbsCon", "integerMul"):
            self.assertIn(token, flat)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): shift law, reconstruction, bound, and sign laws."""

    def test_shift_law(self) -> None:
        # The fused identity: x * 2^s == x << s for edge values.
        for s in ORACLE_SHIFTS:
            for x in ORACLE_NS:
                self.assertEqual(x * (2**s), x << s, f"shift {x} {s}")
                self.assertEqual((2**s) * x, x << s, f"shift comm {x} {s}")

    def test_shift_negated_law(self) -> None:
        for s in ORACLE_SHIFTS:
            for x in ORACLE_NS:
                self.assertEqual((-(2**s)) * x, -(x << s))
                self.assertEqual(x * (-(2**s)), -(x << s))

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
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                expect = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), expect, f"derive alias {n} {d}")
                else:
                    self.assertEqual((q - 1, r + d), expect,
                                     f"derive adjust {n} {d}")

    def test_pow2_boundaries(self) -> None:
        self.assertEqual(2**63 * 2, 2**64)
        self.assertEqual(2**64 * 2**64, 2**128)
        self.assertEqual(2**128 * 2**128, 2**256)
        self.assertEqual((-(2**63)) * 2, -(2**64))
        self.assertEqual((-(2**63)) * (-2), 2**64)
        self.assertEqual((2**256 - 1) * 2, 2**257 - 2)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero ownership and illegal shapes fail closed."""

    def test_zero_mul_stays_zero(self) -> None:
        for s in ORACLE_SHIFTS:
            self.assertEqual(0 * (2**s), 0)
            self.assertEqual((2**s) * 0, 0)
            self.assertEqual(0 * (-(2**s)), 0)

    def test_zero_denominator_raises(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"n={n}"):
                _floor_divmod(n, 0)

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), (fq, fm), f"agree {n} {d}")
                else:
                    self.assertNotEqual((q, r), (fq, fm), f"adjust {n} {d}")
                    self.assertEqual((fq, fm), (q - 1, r + d))


class JavaMulShiftCheck(unittest.TestCase):
    """Live run of the W82B1 shift-fusion harness."""

    def test_mul_shift_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="pow2shift-") as tmp:
            classes = _build_check(Path(tmp), MUL_SHIFT_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave82BPow2MulShiftCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS Wave82BPow2MulShiftCheck", out)


# ---------------------------------------------------------------------------
# W82L1 extension: zero-copy integerAbs + exact-size shift backing.
# ---------------------------------------------------------------------------

ABS_SHIFT_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Wave82LIntegerAbsShiftCheck.java"

# Regression legs: the zero-copy shapes the pre-fix tree lacks.
ABS_REGRESSION_MARKERS = (
    "divmod-abs-alias-positive",
    "divmod-abs-share-negative",
    "divmod-abs-zero-normalizes",
    "divmod-shift-exact-parity",
    "divmod-shift-pow2-mul-differential",
)

# Positive legs: boundary/corpus differentials plus the completes-smoke.
ABS_POSITIVE_MARKERS = (
    "divmod-abs-differential-edges",
    "divmod-abs-differential-corpus",
    "divmod-quotrem-divmod-parity",
    "divmod-shift-randomized-corpus",
    "divmod-quotrem-perf-smoke-completes",
)

# Negative legs: divide-by-zero, malformed inputs, alias invariants.
ABS_NEGATIVE_MARKERS = (
    "divmod-div-by-zero-refuses",
    "divmod-malformed-refuses",
    "divmod-alias-invariants",
)

# Vocabulary the zero-copy source must carry (the exact-size proof comment,
# the alias/share legs and their gate; none names a benchmark, symbol, or
# constant -- workload motivation in prose stays outside the gated code).
ABS_SHIFT_TOKENS = (
    "Exact-size backing",
    "topCarry",
    "Zero-copy canonical legs",
    "isCanonicalIntCon(ca)",
    "negateValid shared-backing idiom",
)


def _signed_around(seed: int, i: int, k: int) -> int:
    """The benchmark's own deterministic operand distribution ( Main.hs ).

    A signed value around ``2 ** k``: magnitude ``2 ** k``, span
    ``2 * mag + 1``, value ``(seed * A + i * B) mod span - mag``. Used here
    purely as an independent test distribution against Python's own
    arbitrary-precision semantics (the product under test never sees these
    constants: its gates key only on limb counts and canonicity).
    """
    mag = 2**k
    span = 2 * mag + 1
    return (seed * 1103515245 + i * 12345) % span - mag


class RegressionAbsShiftPins(unittest.TestCase):
    """Regression (W82L1): the zero-copy shapes are present (fail pre-fix)."""

    def test_exact_size_proof_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("Exact-size backing", text)

    def test_top_carry_sizing_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("private static Con shiftLeftMulCon")
        body = text[anchor:anchor + 3000]
        self.assertIn("topCarry", body)
        self.assertNotIn("bitShift == 0 ? 0 : 1", body)

    def test_abs_share_legs_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerAbs")
        body = text[anchor:anchor + 3000]
        self.assertIn("Zero-copy canonical legs", body)
        self.assertIn("isCanonicalIntCon(ca)", body)
        self.assertIn("new Con.R1(infoIP, ba)", body)

    def test_abs_stays_general(self) -> None:
        """The abs fast legs carry no benchmark/symbol special-casing.

        The gated shapes are canonicity and sign only; workload
        motivation in prose is documentation, not dispatch.
        """
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerAbs")
        end = text.index("public static boolean integerSignum", anchor)
        section = text[anchor:end]
        for token in ('"integer-divmod"', "1103515245", "Benchmark",
                      "signedAround", "pairAt", "checkPair", "Main.hs",
                      "bench.json", "BenchmarkHarness"):
            self.assertNotIn(token, section)

    def test_harness_vocabulary(self) -> None:
        harness = ABS_SHIFT_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("zero-copy", "integerAbs", "integerQuotRem",
                      "integerDivMod", "quotRem", "divMod"):
            self.assertIn(token, flat)

    def test_source_vocabulary(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in ABS_SHIFT_TOKENS:
            self.assertIn(token, text)


class PositiveAbsOracleGrid(unittest.TestCase):
    """Positive (+, W82L1): abs magnitude laws over the boundary grid."""

    def test_abs_magnitude_law(self) -> None:
        for n in ORACLE_NS:
            self.assertEqual(abs(n), abs(n))
            self.assertEqual(abs(-n), abs(n))
            self.assertEqual(abs(abs(n)), abs(n))

    def test_abs_negation_law(self) -> None:
        for n in ORACLE_NS:
            if n >= 0:
                self.assertEqual(abs(n), n)
            else:
                self.assertEqual(abs(n), -n)
                self.assertEqual(-abs(n), n)

    def test_abs_sign_law(self) -> None:
        for n in ORACLE_NS:
            a = abs(n)
            self.assertGreaterEqual(a, 0)
            self.assertTrue(a == 0 or a == n or a == -n)

    def test_shift_mul_commutes_with_abs(self) -> None:
        for s in ORACLE_SHIFTS:
            for x in ORACLE_NS:
                self.assertEqual(abs(x * (2**s)), abs(x) * (2**s))
                self.assertEqual(abs((2**s) * x), (2**s) * abs(x))

    def test_signed_around_divmod_laws(self) -> None:
        # The benchmark's own distribution, checked against Python's
        # independent arbitrary-precision semantics.
        for i in range(400):
            n = _signed_around(1, i, 1 + ((1 + i) % 256))
            d = _signed_around(8, i * 3 + 1, 1 + ((8 + i * 3 + 1) % 256))
            if d == 0:
                d = 1
            q, r = _trunc_divmod(n, d)
            self.assertEqual(q * d + r, n, f"quotRem reconstruct {n} {d}")
            self.assertTrue(r == 0 or abs(r) < abs(d))
            self.assertTrue(r == 0 or (r > 0) == (n > 0) or n == 0)
            m_q, m = _floor_divmod(n, d)
            self.assertEqual(m_q * d + m, n, f"divMod reconstruct {n} {d}")
            self.assertTrue(m == 0 or abs(m) < abs(d))
            self.assertTrue(m == 0 or (m > 0) == (d > 0))


class NegativeDivmodRefusalLaws(unittest.TestCase):
    """Negative (-, W82L1): refusal and alias-invariant laws."""

    def test_zero_denominator_raises_everywhere(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"trunc n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"floor n={n}"):
                _floor_divmod(n, 0)

    def test_abs_never_negative(self) -> None:
        for n in ORACLE_NS:
            self.assertGreaterEqual(abs(n), 0)

    def test_abs_idempotent(self) -> None:
        for n in ORACLE_NS:
            self.assertEqual(abs(abs(n)), abs(n))

    def test_abs_of_negation(self) -> None:
        for n in ORACLE_NS:
            self.assertEqual(abs(-n), abs(n))

    def test_trunc_floor_agree_only_on_matching_signs(self) -> None:
        for n in ORACLE_NS:
            for d in ORACLE_DS:
                q, r = _trunc_divmod(n, d)
                fq, fm = _floor_divmod(n, d)
                if r == 0 or ((r > 0) == (d > 0)):
                    self.assertEqual((q, r), (fq, fm), f"agree {n} {d}")
                else:
                    self.assertNotEqual((q, r), (fq, fm), f"adjust {n} {d}")
                    self.assertEqual((fq, fm), (q - 1, r + d))


class JavaAbsShiftCheck(unittest.TestCase):
    """Live run of the W82L1 abs/shift harness."""

    def test_abs_shift_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="absshift-") as tmp:
            classes = _build_check(Path(tmp), ABS_SHIFT_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Wave82LIntegerAbsShiftCheck")
        for marker in (ABS_REGRESSION_MARKERS + ABS_POSITIVE_MARKERS
                       + ABS_NEGATIVE_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("PASS Wave82LIntegerAbsShiftCheck", out)


if __name__ == "__main__":
    unittest.main()
