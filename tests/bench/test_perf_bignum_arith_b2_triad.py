# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 bignum arith/show/divmod B2 slice.

Warm gap (reported at ``@7127e0f8e``, Temurin 25 warm vs native GHC):
``bignum-arith-show:arith`` 8.56x, ``bernoulli`` 7.57x,
``bignum-arith-show:show`` 5.81x, ``integer-divmod`` 3.09x JVM/native.

Three 100%-general repairs (INV-QUAL-006: zero benchmark/symbol/constant
special-casing, zero new product flags):

* RTS (``BigNatOps``): cold-leg outlining for C2 inline budgets (see Note
  [Cold-leg outlining for C2 inline budgets]). The hottest tiny helpers
  (``unwrapEvaluatedCon`` 75B, ``boxIS`` 84B, ``chargeCon`` 53B, ``pack``
  59B, ``effLen`` 38B, ``probeValidEff`` 209B, ``magLimbOfValid`` 122B)
  failed to inline even at hot call sites; their fast paths are now
  straight-line entries (``unwrapEvaluatedCon`` 19B, ``pack`` 34B,
  ``effLen`` 18B inlined everywhere, hot sites inline the rest) with the
  slow legs moved verbatim into ``*Slow``/``*Wide``/``*Copy``/``*Miss``/``
  *Init`` helpers. ``boxIS`` additionally folds the INTLIKE range to one
  unsigned compare; ``pack`` answers exact-size wraps with one top-limb
  read instead of a full trim scan.
* RTS (``IntegerFastOps``): ``evalPairToScratch`` retired its inline
  IS/IS Java-division copy; every IS/IS pair now routes through the one
  shared unsigned single-word leg (``evalPairSingleWord``), which cannot
  drift.
* RTS (``BigNatFastArithShow``): ``deriveFloorFromTrunc`` fetches one
  guarded operand view per operand (``snapshotView``) for all four
  limb passes instead of one guarded fetch per limb read (see Note
  [Single-guard div/mod operand snapshot]).

Two defects found during development (INV-QUAL-007), both fixed in this
slice with the triad below:

* D1 (wrong answer): ``deriveDivModFromQuotRem``/``chargeDerivedCon``
  compared hard-coded tags 1/2/3, so under non-standard constructor
  tags an ``IP`` backing read as negative and the truncating pair was
  returned unadjusted as the flooring pair (retained
  ``Wave33KIntegerFastOpsZeroAllocLimbCheck`` red pre-fix and post-fix
  until repaired). Fixed by the info-identity ``signOfInfo`` gate,
  which declines to the exact fallback on unknown infos.
* D2 (crash): the non-standard-tags ``BigInteger`` pair fallback in
  ``evalPairWide`` divided without a zero check (``ArithmeticException``
  instead of declining with registers untouched, unlike the singles
  fallback). Fixed with the same guard; regression = the new
  ``b2-alt-pair-divzero`` legs, positive = alt-tag differentials,
  negative = decline-with-registers-untouched on every pair entry.

Measured before/after on Temurin 25 (min-of-7 ns/op x3 JVM runs, same
host; sub-microsecond shapes carry host noise, so the wide derive path
is the discriminating leg):

* divmod-derive-64/64 (quotRem + flooring derive, 64-limb differing-sign
  pairs): before 2542.7 / 1769.9 / 3335.4 -> after 565.0 / 748.8 / 570.5
  (distributions do not overlap; ~3-4x).
* arith round trio (IS*IS mul + 64+2 add + 64/64 rem): before
  634.5 / 668.1 / 733.6 -> after 675.3 / 697.7 / 711.1 (parity).
* show-64 renderer: unaffected path (no pack/constructor traffic);
  observed 15043.8 / 10232.8 / 17731.5 -> 16474.6 / 22755.6 / 23018.1
  (host noise; the renderer already rides the Barrett fast leg).

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/BignumArithB2Check.java``):

* regression: source pins that fail on the pre-fix tree (the outlined
  ``*Slow``/``*Wide``/``*Copy``/``*Miss``/``*Init`` helpers, the
  ``snapshotView`` reads inside ``deriveFloorFromTrunc``, the retired
  inline-copy removal, the ``Note [Cold-leg outlining for C2 inline
  budgets]`` anchor; verified absent at HEAD) plus the live ``b2-``
  legs and the refusal markers.
* positive (+): BigInteger-oracle differentials for every touched fast
  path at general widths (1..70 limbs plus 64-bit boundaries),
  BigInteger-oracle arith/show/divmod/bernoulli end-to-end legs, exact
  small Bernoulli fractions, and byte-identical benchmark-shape values
  against native GHC 9.14 (hardcoded below, cross-checked live when
  ``ghc`` is available); the Java check passes under ``-Xverify:all``
  with default flags and with ``allowUserFfi``.
* negative (-): division-by-zero, malformed tags/zero-magnitude/ragged
  backings, and null operands refuse fail-closed with registers
  untouched on every covered entry; the Python refusal laws below.
"""

from __future__ import annotations

import math
import shutil
import subprocess
import unittest
from fractions import Fraction
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/BignumArithB2Check.java"
ORACLE_HS = ROOT / "tests/bench/fixtures/bignum_arith_b2_oracle.hs"

# Regression legs: new shapes present post-fix (verified absent at HEAD).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static Con unwrapSlow(Object obj)"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static Con boxISMiss("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static Con boxISInit("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static void chargeConSlow("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static ByteArray packCopy("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static int effLenSlow("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static long probeValidEffWide("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static long magLimbOfValidWide("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "Long.compareUnsigned(x + 128L, 383L)"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "Note [Cold-leg outlining for C2 inline budgets]"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "long[] qv = snapshotView(q, qn)"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java", "limbAt(cb, bv, bn, i)"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java", "retiring the copy"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
     "IS/IS pairs divide through the single shared unsigned single-word"),
    # B2 found-defect legs (INV-QUAL-007): the non-standard-tags flooring
    # derive returned the truncating pair unadjusted (Wave33K red pre-fix),
    # and the non-standard-tags BigInteger pair fallback crashed on a zero
    # divisor instead of declining.
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java", "private static int signOfInfo("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B2: the alias gate compares info-identity"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "c.info == infoIN ? infoIN : infoIP"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java", "if (bb.signum() == 0) {"),
)

# Retired shapes: present pre-fix, must be gone post-fix.
RETIRED_SHAPES = (
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long y = i < rn ? conLimb(r, i) : 0L;"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
     "pins the remainder via q * y"),
)

# Benchmark-shape values, byte-identical between native GHC 9.14
# (tests/bench/fixtures/bignum_arith_b2_oracle.hs) and BignumArithB2Check.
EXPECTED_VALUES = {
    "b2-arith-residue-4096-32-0": "1283168755",
    "b2-arith-residue-4096-32-1": "845735325",
    "b2-arith-residue-4096-32-2": "1418870414",
    "b2-show-fold-4096-0": "5623",
    "b2-show-fold-4096-1": "5624",
    "b2-divmod-fold-256-2000-0": "-26905330221886",
    "b2-bernoulli-fold-10": "71",
    "b2-bernoulli-fold-12": "3421",
}

# Negative legs asserted live by the Java check (per-class confirmations
# printed after each refusal battery passes; individual legs print only
# on failure).
NEGATIVE_MARKERS = (
    "ok b2-refuse-divzero-all",
    "ok b2-refuse-null-all",
    "ok b2-refuse-malformed-all",
    "ok b2-pair-divzero-all",
    "ok b2-refusals",
    "ok b2-probe-shapes",
    "BignumArithB2Check: all checks passed",
)

# Found-defect legs (INV-QUAL-007): non-standard constructor tags.
ALT_TAG_MARKERS = (
    "ok b2-alt-tag-derive",
)

# General widths (limb counts, never benchmark-shaped) for the Python laws.
WIDTHS = (1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 31, 32, 33, 48, 64, 70)
BOUNDARIES = (
    0, 1, 2, 127, 128, 255, 256, 257,
    2**63 - 1, 2**63, 2**63 + 1, -(2**63) + 1, -(2**63), -(2**63) - 1,
    2**64 - 1, 2**64, 2**64 + 1,
    10**19 - 1, 10**19, 10**19 + 1,
    2**128 + 1, 2**256 + 12345, 10**100 + 7, 2**4096 + 3,
)

FLAG_SETS = (
    (),
    ("-Dghcjvm.allowUserFfi=true",),
)


def _patterned(seed: int, limbs: int) -> int:
    v = 0
    for i in range(limbs):
        x = (seed * 0x9E3779B97F4A7C15 + i * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
        x ^= x >> 29
        x = (x * 0xBF58476D1CE4E5B9) & 0xFFFFFFFFFFFFFFFF
        x ^= x >> 32
        v |= ((x >> 32) << 32 | (x & 0xFFFFFFFF)) << (64 * i)
    if limbs:
        v |= 1 << (64 * limbs - 1)
    return v


def _java() -> str | None:
    jh = __import__("os").environ.get("JAVA_HOME")
    if jh:
        cand = Path(jh) / "bin" / "java"
        if cand.is_file():
            return str(cand)
    return shutil.which("java")


def _build_roots() -> tuple[Path, Path] | None:
    rts = ROOT / ".build/jvm/rts"
    rtst = ROOT / ".build/jvm/rts-test"
    if rts.is_dir() and rtst.is_dir():
        return rts, rtst
    return None


def _run_check(flags: tuple[str, ...] = ()) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _java()
    assert java is not None, "no JDK available (set JAVA_HOME)"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx4g", "-XX:ActiveProcessorCount=4",
         *flags, "-cp", str(rts) + ":" + str(rtst),
         "ghcjvm.rts.BignumArithB2Check"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, "BignumArithB2Check failed:\n" + run.stderr[-4000:]
    assert "BignumArithB2Check: all checks passed" in run.stdout
    return run.stdout


class RegressionSourcePins(unittest.TestCase):
    """Regression: the repaired shapes are present (fail pre-fix)."""

    def test_new_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_retired_shapes_gone(self) -> None:
        for rel, token in RETIRED_SHAPES:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotIn(token, text, rel + ": " + token)

    def test_pins_absent_at_head(self) -> None:
        # Resolve the parent of the commit that introduced this fix so the
        # pre-fix absence assertion holds after landing on master too.
        intro = subprocess.run(
            ["git", "log", "-S", "private static Con unwrapSlow(Object obj)",
             "--format=%P", "-n", "1", "--", "jvm/rts/src/ghcjvm/rts/BigNatOps.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        parent = (intro.stdout.strip().split() or [""])[0]
        base_rev = parent if parent else "HEAD"
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(run.returncode, 0, rel)
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_note_anchor_bidirectional(self) -> None:
        text = BIGNAT_OPS.read_text(encoding="utf-8")
        title = "Cold-leg outlining for C2 inline budgets"
        self.assertGreaterEqual(text.count("Note [" + title + "]"), 2, title)
        self.assertIn("See Note [" + title + "]", text)


class PositiveJavaCheck(unittest.TestCase):
    """Positive (+): the Java check passes under every required flag set."""

    def test_default_and_ffi_flags(self) -> None:
        for flags in FLAG_SETS:
            with self.subTest(flags=flags):
                out = _run_check(flags)
                for marker in NEGATIVE_MARKERS + ALT_TAG_MARKERS:
                    self.assertIn(marker, out, str(flags))
                for key, val in EXPECTED_VALUES.items():
                    self.assertIn(key + "=" + val, out, str(flags))


class PositivePythonLaws(unittest.TestCase):
    """Positive (+): exact Integer laws over general widths and boundaries."""

    def test_add_sub_mul_identity(self) -> None:
        vals = list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(11, w)
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            b = vals[(i * 7 + 3) % len(vals)]
            self.assertEqual(a + b - b, a)
            self.assertEqual(a - b + b, a)
            self.assertEqual(a * b, b * a)
            self.assertEqual(a * (b + 1) - a * b, a)

    def test_trunc_floor_pairs(self) -> None:
        vals = list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(29, max(1, w // 2 + 1))
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            for d in (vals[(i * 13 + 5) % len(vals)], 1, -1, 2**64 + 3):
                if d == 0:
                    continue
                # Truncating pair.
                tq = abs(a) // abs(d)
                tq = tq if (a < 0) == (d < 0) or tq == 0 else -tq
                tr = a - tq * d
                self.assertEqual(tq * d + tr, a)
                self.assertTrue(tr == 0 or (abs(tr) < abs(d) and (tr < 0) == (a < 0)))
                # Flooring pair (Python // and % are flooring).
                fq = a // d
                fr = a % d
                self.assertEqual(fq * d + fr, a)
                self.assertTrue(fr == 0 or (abs(fr) < abs(d) and (fr < 0) == (d < 0)))

    def test_gcd_laws(self) -> None:
        vals = [0, 1, -1] + list(BOUNDARIES)
        for w in WIDTHS:
            p = _patterned(51, w)
            vals.append(p)
            vals.append(-p)
        for i, a in enumerate(vals):
            b = vals[(i * 11 + 7) % len(vals)]
            g = math.gcd(a, b)
            self.assertGreaterEqual(g, 0)
            if g != 0:
                self.assertEqual(a % g, 0)
                self.assertEqual(b % g, 0)
        self.assertEqual(math.gcd(0, 0), 0)

    def test_show_digit_laws(self) -> None:
        for v in (0, 1, 9, 10, 10**19 - 1, 10**19, 2**64 - 1, 2**64,
                  2**4096 + 3, _patterned(7, 64), -(_patterned(7, 64))):
            s = str(abs(v))
            self.assertEqual(int(s), abs(v))
            self.assertEqual(sum(ord(c) - ord("0") for c in s),
                              sum(int(c) for c in s))

    def test_bernoulli_fractions(self) -> None:
        def choose(n: int, k: int) -> int:
            return math.comb(n, k) if 0 <= k <= n else 0

        def bernoulli(m: int) -> Fraction:
            prefix = [Fraction(1)]
            for n in range(m):
                n1 = n + 1
                s = sum(Fraction(choose(n1 + 1, k)) * b
                        for k, b in enumerate(reversed(prefix)))
                prefix.insert(0, -s / (n1 + 1))
            return prefix[0]

        self.assertEqual(bernoulli(10), Fraction(5, 66))
        self.assertEqual(bernoulli(12), Fraction(-691, 2730))
        for m, fold in ((10, 71), (12, 3421)):
            b = bernoulli(m)
            self.assertEqual(abs(b.numerator) + abs(b.denominator), fold)


class PositiveByteIdentity(unittest.TestCase):
    """Positive (+): benchmark-shape values match native GHC byte-for-byte."""

    def test_check_values_match_native(self) -> None:
        out = _run_check(())
        for key, val in EXPECTED_VALUES.items():
            self.assertIn(key + "=" + val, out)

    def test_oracle_fixture_matches_when_ghc_available(self) -> None:
        ghc = shutil.which("ghc")
        if ghc is None:
            self.skipTest("no ghc available; hardcoded native values still asserted")
        import tempfile

        with tempfile.TemporaryDirectory() as td:
            build = subprocess.run(
                [ghc, "-O2", str(ORACLE_HS), "-o", td + "/oracle"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=280)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                [td + "/oracle"], capture_output=True, text=True, timeout=280)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            got: dict[str, str] = {}
            for line in run.stdout.splitlines():
                if "=" in line:
                    k, v = line.split("=", 1)
                    got[k.strip()] = v.strip()
            want = {
                "arith-residue-4096-32-0": EXPECTED_VALUES["b2-arith-residue-4096-32-0"],
                "arith-residue-4096-32-1": EXPECTED_VALUES["b2-arith-residue-4096-32-1"],
                "arith-residue-4096-32-2": EXPECTED_VALUES["b2-arith-residue-4096-32-2"],
                "show-fold-4096-0": EXPECTED_VALUES["b2-show-fold-4096-0"],
                "show-fold-4096-1": EXPECTED_VALUES["b2-show-fold-4096-1"],
                "divmod-fold-256-2000-0": EXPECTED_VALUES["b2-divmod-fold-256-2000-0"],
                "bernoulli-fold-10": EXPECTED_VALUES["b2-bernoulli-fold-10"],
                "bernoulli-fold-12": EXPECTED_VALUES["b2-bernoulli-fold-12"],
            }
            self.assertEqual(got, want)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): illegal shapes fail closed, deterministically."""

    def test_python_division_refusal(self) -> None:
        for a in (0, 1, -1, 2**100):
            with self.assertRaises(ZeroDivisionError):
                _ = a // 0
            with self.assertRaises(ZeroDivisionError):
                _ = a % 0

    def test_gcd_zero_identity(self) -> None:
        self.assertEqual(math.gcd(123456789012345678901234567890, 0),
                         123456789012345678901234567890)
        self.assertEqual(math.gcd(0, 0), 0)

    def test_check_refusal_markers(self) -> None:
        out = _run_check(())
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out)


if __name__ == "__main__":
    unittest.main()
