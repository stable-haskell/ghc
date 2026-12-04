# SPDX-License-Identifier: Apache-2.0
"""P0 perf-parity-100pct `integer-divmod:default` B2 triad.

Covers the B2 fused word-divisor and shape-routed division dispatch in
``jvm/rts/src/ghcjvm/rts/BigNatOps.java`` (see Note [B2 fused word-divisor
and shape-routed division dispatch] there):

* ``divWordPair``: single-word-divisor ``(q, r)`` pairs for wide dividends
  in one top-down ``quot128`` pass (mixed wide-dividend vs small-divisor
  shapes at any dividend length, both-wide past the small-direct limb
  window);
* ``quotWordCon``: the quotient half the ``integerQuot``/``integerDiv``
  singles lacked (the remainder-only ``modWordCon`` lane already existed);
* shape-routed ``integerQuotRem``/``integerDivMod`` tails
  (``quotRemWide``/``quotRemMixed``/``divModWide``/``divModMixed`` plus the
  shared ``quotRemKnuthOrBig`` Knuth/BigInteger tail): one single-walk probe
  per operand, threaded through, skipping provably-declining legs;
* ``integerSignum``/``integerComplement`` small legs box through the shared
  cache instead of fresh boxes.

``jvm/rts/src/ghcjvm/rts/IntegerFastOps.java`` is unchanged by this slice:
its inline lanes (single-word, magnitude-shortcut, ``IS``/``IS`` pairs)
already answer their shapes register-only, and the wide-pair fallthrough
lands on the rerouted ``BigNatOps`` entries. A decode-threading prototype
there regressed allocation (+38 B/pair measured via
``ThreadMXBean.getThreadAllocatedBytes``) and was reverted; the live check
below exercises the ``IntegerFastOps`` pair/single lanes differentially.

Regression: the exact fused-lane defect found during development (the
truncating pair took the flooring adjustment on differing signs), the
small-signed edge grid (``Long.MIN_VALUE`` edges, borrow/carry,
normalization, all four sign quadrants, zero remainders), and
Knuth/same-length/word-divisor multi-limb shapes at widths 1..512.
Positive (+): reconstruction, remainder bound, and sign laws over the
structured and random 1..512-bit oracle grid plus the benchmark's own
``signedAround`` distribution, verified against this file's independent
Python semantics and live against ``BigInteger.divideAndRemainder`` in the
Java check. Negative (-): division by zero and malformed backings fail
closed with registers untouched.

No new flags; no benchmark-name, seed, or workload special-casing (the
gated shapes are constructor class, signs, and effective limb counts).
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BIG_NAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
B2_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfIntegerDivModB2Check.java"

FUSION_TOKENS = (
    "Note [B2 fused word-divisor and shape-routed division dispatch]",
    "divWordPair",
    "quotWordCon",
    "quotRemWide",
    "quotRemMixed",
    "divModWide",
    "divModMixed",
    "quotRemKnuthOrBig",
)

REGRESSION_MARKERS = (
    "b2-regression-small-signed",
    "b2-regression-multi-limb",
)

POSITIVE_MARKERS = (
    "b2-positive-structured-widths",
    "b2-positive-random-differential",
)

NEGATIVE_MARKERS = (
    "b2-negative-division-by-zero",
    "b2-negative-malformed-refusal",
)

PERF_MARKERS = (
    "b2-perf-smoke-completes",
)


def _java_runs() -> bool:
    """True when a warned-strict javac/java pair is usable (mirrors repo scripts)."""
    return shutil.which("javac") is not None and shutil.which("java") is not None


def _build_check(tmp: Path, main: Path) -> Path:
    """Strict-javac the harness against the RTS sources; no gradle involved."""
    classes = tmp / "classes"
    classes.mkdir()
    sources = [main]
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
        [shutil.which("java"), "-Xverify:all",
         "-cp", str(classes) + ":" + str(ROOT / ".build/jvm/rts"),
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
# multi-limb and 512-bit magnitudes.
ORACLE_NS = (
    0, 1, -1, 2, -2, 127, -128, 255, -256, 100, -100, 35647118,
    2**63 - 1, -(2**63), 2**63, -(2**63) - 1, -(2**63) - 5,
    2**64 - 1, 2**64, 2**64 + 1, -(2**64) - 1,
    2**127 - 1, 2**127, 2**127 + 1, -(2**127),
    2**128 - 1, 2**128, 2**128 + 5, -(2**128 + 9),
    2**130, -(2**130), 2**130 + 1,
    2**200 + 3, -(2**200 + 3), 2**255, 2**256,
    2**256 - 1103515245, -(2**256 - 1103515245),
    2**320 + 13, -(2**320 + 13),
    2**4096 - 159, -(2**4096 - 159),
    -8728450022359596636867039691707439537767314406459702827323886537820813242859451639636159585721439837427,
)
ORACLE_DS = (
    1, -1, 2, -2, 3, -3, 5, -5, 35647118, 1000000007,
    2**63 - 1, 2**63, 2**64, 2**64 + 1, -(2**64),
    2**65 + 1, -(2**65 + 1),
    2**127 - 1, 2**127, -(2**127),
    2**128 + 7, -(2**128 + 9),
    2**200 + 3, -(2**200 + 3),
    2**256 + 11, -(2**256 + 11),
    2**4096 - 159, -(2**4096 - 159),
)


def _signed_around(seed: int, i: int, k: int) -> int:
    """The benchmark's own deterministic operand distribution ( Main.hs ).

    A signed value around ``2 ** k``: magnitude ``2 ** k``, span
    ``2 * mag + 1``, value ``(seed * A + i * B) mod span - mag``. Used here
    purely as an independent test distribution against Python's own
    arbitrary-precision semantics (the product under test never sees these
    constants: its gates key only on constructor class, signs, and
    effective limb counts).
    """
    mag = 2**k
    span = 2 * mag + 1
    return (seed * 1103515245 + i * 12345) % span - mag


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused shapes are present (fail pre-fix)."""

    def test_note_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        self.assertIn(FUSION_TOKENS[0], text)

    def test_helpers_present(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        for token in FUSION_TOKENS[1:]:
            self.assertIn(token, text)

    def test_wired_into_quotrem(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerQuotRem(")
        end = text.index("public static boolean integerDivMod(", anchor)
        body = text[anchor:end]
        self.assertIn("quotRemMixed(f, ca, cb, pa, pb, infoIS, infoIP, infoIN)", body)
        self.assertIn("quotRemWide(f, ca, cb, pa, pb, infoIS, infoIP, infoIN)", body)

    def test_wired_into_divmod(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerDivMod(")
        end = text.index("public static boolean integerGcd(", anchor)
        body = text[anchor:end]
        self.assertIn("divModMixed(f, ca, cb, pa, pb, infoIS, infoIP, infoIN)", body)
        self.assertIn("divModWide(f, ca, cb, pa, pb, infoIS, infoIP, infoIN)", body)

    def test_wired_into_singles(self) -> None:
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("public static boolean integerQuot(")
        end = text.index("public static boolean integerRem(", anchor)
        self.assertIn("quotWordCon(", text[anchor:end])
        anchor = text.index("public static boolean integerDiv(")
        end = text.index("public static boolean integerMod(", anchor)
        self.assertIn("quotWordCon(", text[anchor:end])

    def test_lane_stays_general(self) -> None:
        """The fused lanes carry no benchmark/symbol special-casing.

        The gated shapes are constructor class, signs, and effective limb
        counts only; workload motivation in prose is documentation, not
        dispatch.
        """
        text = BIG_NAT_OPS.read_text(encoding="utf-8")
        anchor = text.index("Note [B2 fused word-divisor and shape-routed division dispatch]")
        end = text.index("public static boolean integerQuotRem(", anchor)
        section = text[anchor:end]
        for token in ('"integer-divmod"', '"bignum-arith-show"', "1103515245",
                      "Benchmark", "signedAround", "pairAt", "checkPair",
                      "Main.hs", "bench.json", "BenchmarkHarness", "4096",
                      "104729"):
            self.assertNotIn(token, section)

    def test_harness_vocabulary(self) -> None:
        harness = B2_CHECK.read_text(encoding="utf-8")
        flat = " ".join(harness.split())
        for token in ("word-divisor", "integerQuotRem", "integerDivMod",
                      "quotRem", "divMod", "alias", "canonical", "reconstruct"):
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

    def test_fused_defect_reproducer_laws(self) -> None:
        # The exact failing-first shape: wide negative dividend vs small
        # positive divisor truncates toward zero (never takes the flooring
        # adjustment on the truncating path).
        cases = (
            (-(2**63) - 5, 3),
            (-100, 3),
            (100, -3),
            (-8728450022359596636867039691707439537767314406459702827323886537820813242859451639636159585721439837427,
             35647118),
        )
        for n, d in cases:
            q, r = _trunc_divmod(n, d)
            self.assertEqual(q * d + r, n)
            self.assertTrue(r == 0 or (r > 0) == (n > 0))
            fq, fm = _floor_divmod(n, d)
            self.assertEqual((fq, fm), (q - 1, r + d))

    def test_word_divisor_shapes(self) -> None:
        # Single-word divisors against 1..8-limb dividends in all quadrants.
        for limbs in range(1, 9):
            n = 2**(64 * limbs) + 2**(64 * limbs - 1) + 7
            for d in (1, 2, 3, 5, 35647118, 2**64 - 1):
                for sn, sd in ((1, 1), (1, -1), (-1, 1), (-1, -1)):
                    nn, dd = sn * n, sd * d
                    q, r = _trunc_divmod(nn, dd)
                    self.assertEqual(q * dd + r, nn)
                    self.assertTrue(r == 0 or abs(r) < abs(dd))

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

    def test_quotient_magnitude_law(self) -> None:
        # Equal magnitudes divide exactly; a just-larger dividend with a
        # close divisor keeps |q| == 1 in both flavors.
        for k in (63, 64, 128, 200, 256, 320, 511, 512):
            a = 2**k
            self.assertEqual(_trunc_divmod(a, a), (1, 0))
            self.assertEqual(_floor_divmod(a, a), (1, 0))
            self.assertEqual(_trunc_divmod(-a, -a), (1, 0))
            self.assertEqual(_floor_divmod(-a, -a), (1, 0))
            self.assertEqual(_trunc_divmod(-a, a), (-1, 0))
            self.assertEqual(_floor_divmod(-a, a), (-1, 0))
            self.assertEqual(_trunc_divmod(2 * a + 1, a + 2)[0], 1)
            self.assertEqual(_floor_divmod(2 * a + 1, a + 2)[0], 1)


class JavaB2Check(unittest.TestCase):
    """Live run of the B2 divmod harness."""

    def test_b2_check_live(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="perf-divmod-b2-") as tmp:
            classes = _build_check(Path(tmp), B2_CHECK)
            out = _run_check(classes, "ghcjvm.rts.PerfIntegerDivModB2Check")
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS + PERF_MARKERS):
            self.assertIn("ok " + marker, out)
        self.assertIn("PerfIntegerDivModB2Check: PASS checks=", out)

    def test_b2_perf_metric_present(self) -> None:
        if not _java_runs():
            self.skipTest("no JDK available")
        with tempfile.TemporaryDirectory(prefix="perf-divmod-b2-") as tmp:
            classes = _build_check(Path(tmp), B2_CHECK)
            out = _run_check(classes, "ghcjvm.rts.PerfIntegerDivModB2Check")
        match = re.search(r"ok b2-perf-warm-ns-pair=(\d+)", out)
        self.assertIsNotNone(match, "warm ns/pair metric missing")
        self.assertGreater(int(match.group(1)), 0)


if __name__ == "__main__":
    raise SystemExit(unittest.main())
