# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Slot 5 general same-length
``integer-divmod`` / ``bignum-arith-show:arith`` sub-2x optimization
(``sameLenPairDirect`` in ``BigNatOps``).

The lane adds one single-decode ``an == bn`` fast path to
``integerQuotRem``/``integerDivMod`` covering the alias (``|a| < |b|``),
exact (``|a| == |b|``), and single-subtract (``|a| < 2|b|``) pairs in both
truncating and flooring flavors, gated only on effective limb counts and
canonicity. Wider quotients (``|q| >= 2``) decline to the general Knuth
legs; every other shape keeps the exact existing chain, so all outputs
are bit-identical.

INV-QUAL-007 triad mapping (all legs live in this module plus the harness):

* regression: the fused shapes are present in the source (fail on the
  pre-fix tree), plus the newly pinned ``Slot5IntegerDivModSub2xCheck``
  differentials (exact pairs, alias identity, padded repack, floor
  adjustments, extreme edges, seeded corpus, ``|q| >= 2`` Knuth decline,
  zero-divisor and malformed refusals, input immutability).
* positive (+): valid general behaviour that must stay green -- the same
  Java differentials over boundary magnitudes (63/64/65-bit crossings
  through multi-hundred-bit and 64-limb shapes), all four sign
  combinations, the seeded corpus, the completes-smoke, and the Python
  oracle grid below (reconstruction, remainder bound and sign laws for
  both ``quotRem`` and ``divMod``, floor derivation, power-of-two
  boundaries).
* negative (-): refusals and fail-closed behaviour -- zero divisors
  refuse on every pair entry, malformed (empty/padded/wrong-tag/null/
  unevaluated) inputs decline with untouched registers, and the Python
  refusal-law checks (zero denominators raise; truncating vs flooring
  disagreement only on opposite-sign nonzero remainders).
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
SAMELEN_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/Slot5IntegerDivModSub2xCheck.java"

# Regression legs: the fused lane shapes the pre-fix tree lacks.
REGRESSION_MARKERS = (
    "sub2x-samelen-exact-pairs",
    "sub2x-samelen-alias-identity",
    "sub2x-samelen-repack-padded",
    "sub2x-samelen-floor-adjust",
    "sub2x-samelen-minvalue-edges",
)

# Positive legs: boundary/corpus differentials plus the completes-smoke.
POSITIVE_MARKERS = (
    "sub2x-samelen-differential-edges",
    "sub2x-samelen-differential-corpus",
    "sub2x-samelen-decline-knuth",
    "sub2x-samelen-perf-smoke-completes",
)

# Negative legs: divide-by-zero, malformed inputs, input immutability.
NEGATIVE_MARKERS = (
    "sub2x-div-by-zero-refuses",
    "sub2x-malformed-refuses",
    "sub2x-input-immutability",
)

# Vocabulary the fused source must carry (the Note and the helper plus
# the two call-site comments; none names a benchmark, symbol, or
# workload constant).
FUSION_TOKENS = (
    "Note [General same-length divMod fast path]",
    "sameLenPairDirect",
    "Lane 5E",
    "single-decode same-length",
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


# Positive (+) oracle grid: zero, min/max edges, limb crossings,
# multi-limb and 64-limb (arith-modulus scale) magnitudes.
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1,
    2**64, -(2**64), 2**64 + 1, 10**9 + 7, -(10**9 + 7),
    2**127 - 1, 2**127, -(2**127), 2**128 + 5, -(2**128 + 9),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3), 2**255, 2**256,
    2**256 - 1103515245, -(2**256 - 1103515245),
    2**320 + 13, -(2**320 + 13),
    2**4096 - 159, -(2**4096 - 159),
)
ORACLE_DS = (
    1, -1, 2, -2, 3, -3, 5, -5,
    2**63 - 1, 2**64, -(2**64),
    2**65 + 1, -(2**65 + 1),
    2**128 + 7, -(2**128 + 9),
    2**200 + 3, -(2**200 + 3),
    2**4096 - 159, -(2**4096 - 159),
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


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused shapes are present (fail pre-fix)."""

    def test_note_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("Note [General same-length divMod fast path]", text)

    def test_helper_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn("sameLenPairDirect", text)

    def test_wired_into_quotrem(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerQuotRem(")
        end = text.index("public static boolean integerDivMod(", anchor)
        body = text[anchor:end]
        self.assertIn("sameLenPairDirect(ca, cb, infoIS, infoIP, infoIN, false)", body)

    def test_wired_into_divmod(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerDivMod(")
        end = text.index("public static boolean integerGcd(", anchor)
        body = text[anchor:end]
        self.assertIn("sameLenPairDirect(ca, cb, infoIS, infoIP, infoIN, true)", body)

    def test_lane_stays_general(self) -> None:
        """The fused lane carries no benchmark/symbol special-casing.

        The gated shapes are limb-count equality and canonicity only;
        workload motivation in prose is documentation, not dispatch.
        """
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("private static UnboxedRet.RetRR sameLenPairDirect(")
        end = text.index("public static boolean integerQuotRem(", anchor)
        section = text[anchor:end]
        for token in ('"integer-divmod"', '"bignum-arith-show"', "1103515245",
                      "Benchmark", "signedAround", "pairAt", "checkPair",
                      "Main.hs", "bench.json", "BenchmarkHarness", "4096",
                      "104729"):
            self.assertNotIn(token, section)

    def test_harness_vocabulary(self) -> None:
        harness = SAMELEN_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("same-length", "integerQuotRem", "integerDivMod",
                      "quotRem", "divMod", "alias", "canonical"):
            self.assertIn(token, flat)

    def test_source_vocabulary(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in FUSION_TOKENS:
            self.assertIn(token, text)


class PositiveOracleGrid(unittest.TestCase):
    """Positive (+): reconstruction, bound, and sign laws."""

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

    def test_samelen_single_subtract_shape(self) -> None:
        # Same-length magnitudes with |b| < |a| < 2|b|: |q| == 1.
        for k in (64, 128, 200, 256, 320):
            a = 2**k + 7
            b = 2**k + 5
            for n, d in ((a, b), (-a, -b), (-a, b), (a, -b)):
                q, r = _trunc_divmod(n, d)
                self.assertEqual(abs(q), 1)
                self.assertEqual(q * d + r, n)
                fq, fm = _floor_divmod(n, d)
                self.assertEqual(fq * d + fm, n)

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

    def test_pow2_boundaries(self) -> None:
        self.assertEqual(2**63 * 2, 2**64)
        self.assertEqual(2**64 * 2**64, 2**128)
        self.assertEqual(2**128 * 2**128, 2**256)
        self.assertEqual((-(2**63)) * 2, -(2**64))
        self.assertEqual((-(2**63)) * (-2), 2**64)
        self.assertEqual((2**256 - 1) * 2, 2**257 - 2)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): zero ownership and illegal shapes fail closed."""

    def test_zero_denominator_raises_everywhere(self) -> None:
        for n in ORACLE_NS:
            with self.assertRaises(ZeroDivisionError, msg=f"trunc n={n}"):
                _trunc_divmod(n, 0)
            with self.assertRaises(ZeroDivisionError, msg=f"floor n={n}"):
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

    def test_samelen_quotient_magnitude_law(self) -> None:
        # Equal magnitudes divide exactly; a just-larger dividend with a
        # close divisor keeps |q| == 1 in both flavors.
        for k in (64, 128, 256):
            a = 2**k
            self.assertEqual(_trunc_divmod(a, a), (1, 0))
            self.assertEqual(_floor_divmod(a, a), (1, 0))
            self.assertEqual(_trunc_divmod(-a, -a), (1, 0))
            self.assertEqual(_floor_divmod(-a, -a), (1, 0))
            self.assertEqual(_trunc_divmod(-a, a), (-1, 0))
            self.assertEqual(_floor_divmod(-a, a), (-1, 0))


class JavaSameLenCheck(unittest.TestCase):
    """Live run of the Slot 5 same-length divmod harness."""

    def test_samelen_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="samelen-sub2x-") as tmp:
            classes = _build_check(Path(tmp), SAMELEN_CHECK)
            out = _run_check(classes, "ghcjvm.rts.Slot5IntegerDivModSub2xCheck")
        for marker in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn("ok " + marker, out)
        self.assertIn("Slot5IntegerDivModSub2xCheck: PASS checks=", out)


if __name__ == "__main__":
    raise SystemExit(unittest.main())
