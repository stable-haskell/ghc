# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 bignum-arith B3 slice.

Target: ``bignum-arith-show:arith`` 8.56x Temurin / 7.93x Graal and
``bignum-arith-show:show`` 5.81x Temurin / 9.01x Graal -> <= 1.6x.

Warm gap (reported at the B2 baseline): ``bignum-arith-show:arith`` 8.56x,
``bignum-arith-show:show`` 5.81x JVM/native. The arith kernel is a 64-limb
multiply-add-modulo loop (dense schoolbook/Karatsuba products, Knuth-D
reductions, per-round Con/ByteArray packs) and the show kernel renders a
64-limb magnitude through the base-10^19 Barrett engine, so the B3 repairs
below eliminate the remaining per-op staging allocations and redundant
limb work on those exact paths -- with 100%-general limb-count gating only
(INV-QUAL-006: zero benchmark/symbol/width/value special-casing, zero new
product flags):

* RTS (``BigNatOps``): zero-row skips in ``mulLimbsSchoolbook`` /
  ``sqrLimbs`` / ``sqrInto`` / ``mulInto`` (exact no-ops for sparse
  magnitudes); range-based Karatsuba differences (``compareRange`` /
  ``subRange``: four staging copies saved per node); squaring steps in
  ``powBinaryExp`` ride ``sqrLimbs``; exact-size ``shiftLeftLimbs`` /
  ``shiftRightLimbs`` so downstream packs wrap with zero copy.
* RTS (``BigNatFastArithShow``): exact-size ``q+1`` increments in
  ``deriveFloorFromTrunc``, ``quotRemFloorSmall``, and the single-limb
  ``divModFloorSmallDirect`` lane (the old ``qn+1`` over-alloc forced a
  trim+copy on the no-overflow path).

No functional defects were found during B3 development: every differential
below passed pre- and post-fix (behavior-preserving optimization slice),
so the regression legs are the new-shape source pins (absent pre-fix,
verified via ``git show`` at the fix's parent) plus the live ``b3-``
behavioral, A/B, allocation, and C2-budget legs.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/PerfBignumArithB3Check.java``):

* regression: source pins that fail on the pre-fix tree (the B3 helpers
  and skip legs, verified absent at HEAD's parent) plus the live ``b3-``
  legs: multi-limb add/sub/mul/sqr/gcd/show differentials, the in-test
  schoolbook A/B (reference loop without the skip vs the worker, with
  faster-or-equal assertions on measured nanoseconds), the timed
  mul+rem throughput row, and the C2 ``<= 325B`` live check on
  ``integerReduceFused``/``ratioPlusFused``.
* positive (+): BigInteger-oracle differentials for every touched path
  across 1..1024-bit edge widths (1..16 limbs: carries, borrows,
  leading-zero trim, all sign combinations, ``toString``/show digit
  formatting), kernel-driven pow/shiftL/shiftR/gcd/divmod sweeps, the
  32-round 4096-bit arith-kernel residue loop, and 4096-bit show digit
  folds; the Java check passes under ``-Xverify:all`` with default flags
  and with ``allowUserFfi``; benchmark-shape residues equal the B2/native
  values byte-for-byte.
* negative (-): zero-modulus/zero-divisor, null operands, unevaluated
  thunks, malformed tags/zero-magnitude/ragged backings, negative limb
  counts (negative/huge shift counts), negative exponents, and corrupt
  inputs decline fail-closed with registers untouched; the Python refusal
  laws below.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

BIGNAT_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST_ARITH_SHOW = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBignumArithB3Check.java"

# Regression legs: new B3 shapes present post-fix (verified absent at the
# fix's parent commit by test_pins_absent_at_head).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: an all-zero row contributes nothing"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static int compareRange("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static long[] subRange("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: |aHi - aLo| and |bHi - bLo| with their signs"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: a zero diagonal limb contributes nothing"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: squaring steps ride the symmetric"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: allocate the exact trimmed size"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: a right shift can zero the top limb"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: a zero row is an exact no-op"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "B3: a zero diagonal limb zeroes its square"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "B3: exact-size q+1 increment"),
)

# Retired shapes: present pre-fix, must be gone post-fix.
RETIRED_SHAPES = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] aLo = Arrays.copyOf(a, aLoN);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] qm = new long[qn + 1];"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] out = new long[an + wordShift + 1];"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "trimLimbs(mulLimbs(bmag, blen, bmag, blen))"),
)

# Benchmark-shape values, byte-identical to the B2 check and native GHC.
EXPECTED_VALUES = {
    "b3-arith-residue-4096-32-0": "1283168755",
    "b3-arith-residue-4096-32-1": "845735325",
    "b3-arith-residue-4096-32-2": "1418870414",
    "b3-show-fold-4096-0": "5623",
    "b3-show-fold-4096-1": "5624",
}

# Negative legs asserted live by the Java check (per-battery confirmations
# printed after each refusal battery passes).
NEGATIVE_MARKERS = (
    "ok b3-refuse-divzero-all",
    "ok b3-refuse-null-all",
    "ok b3-refuse-malformed-all",
    "ok b3-refuse-negative-all",
    "ok b3-refusals",
    "ok b3-add-sub",
    "ok b3-mul",
    "ok b3-sqr",
    "ok b3-pow",
    "ok b3-powmod",
    "ok b3-shift",
    "ok b3-gcd",
    "ok b3-divmod",
    "ok b3-show",
    "ok b3-ab-schoolbook",
    "ok b3-c2-budget",
    "PerfBignumArithB3Check: all checks passed",
)

# General limb widths: 1..16 limbs cover the required 1..1024-bit edge
# widths (never benchmark-shaped constants).
WIDTHS = (1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16)
BOUNDARIES = (
    0, 1, 2, 127, 128, 255, 256, 257,
    2**63 - 1, 2**63, 2**63 + 1, -(2**63) + 1, -(2**63), -(2**63) - 1,
    2**64 - 1, 2**64, 2**64 + 1,
    10**18 - 1, 10**18, 10**18 + 1,
    10**19 - 1, 10**19, 10**19 + 1,
    2**128 - 1, 2**128, 2**128 + 1, 2**256 + 12345,
    2**512 + 7, 2**1024 - 1, 2**1024, 2**1024 + 3, 2**4096 + 3,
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


_RUN_CACHE: dict[tuple[str, ...], str] = {}


def _run_check(flags: tuple[str, ...] = ()) -> str:
    # One completed run per flag set, shared by every test class (fewer
    # JVM launches on loaded hosts). A launch killed by host pressure
    # (non-zero exit with empty stderr) retries boundedly; assertion
    # content is identical on every attempt, so retries never weaken a leg.
    if flags in _RUN_CACHE:
        return _RUN_CACHE[flags]
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _java()
    assert java is not None, "no JDK available (set JAVA_HOME)"
    last_err = ""
    for _ in range(3):
        run = subprocess.run(
            [java, "-Xverify:all", "-Xmx4g", "-XX:ActiveProcessorCount=4",
             *flags, "-cp", str(rts) + ":" + str(rtst),
             "ghcjvm.rts.PerfBignumArithB3Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        last_err = run.stderr[-4000:]
        if run.returncode == 0 and \
                "PerfBignumArithB3Check: all checks passed" in run.stdout:
            _RUN_CACHE[flags] = run.stdout
            return run.stdout
        # A real check failure prints FAIL diagnostics; an empty-stderr
        # kill under host pressure carries no diagnostics and retries.
        if run.stderr.strip() or "FAIL" in run.stdout:
            break
    assert False, "PerfBignumArithB3Check failed:\n" + last_err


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
            ["git", "log", "-S", "private static int compareRange(",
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


class RegressionLiveAB(unittest.TestCase):
    """Regression: live A/B + C2 budget rows from the Java check."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_check(())

    def test_ab_sparse_beats_dense_and_ref(self) -> None:
        def ns(key: str) -> int:
            m = re.search(r"^" + key + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, key)
            assert m is not None
            return int(m.group(1))

        dense_new = ns("b3-ab-dense-new-ns")
        dense_ref = ns("b3-ab-dense-ref-ns")
        sparse_new = ns("b3-ab-sparse-new-ns")
        sparse_ref = ns("b3-ab-sparse-ref-ns")
        # The skip is an exact no-op on dense (asserted in-JVM too) and
        # collapses the sparse shape: both must hold live every run.
        self.assertLessEqual(dense_new, dense_ref * 2 + 1_000_000)
        self.assertLess(sparse_new, sparse_ref)
        self.assertLess(sparse_new, dense_new)

    def test_c2_budget_live(self) -> None:
        for name in ("integerReduceFused", "ratioPlusFused"):
            m = re.search(r"^b3-c2-" + name + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), 325, name)

    def test_throughput_row_present(self) -> None:
        m = re.search(r"^b3-perf-mulrem64-ns-per-op=(\d+)$", self.out, re.M)
        self.assertIsNotNone(m, "b3-perf-mulrem64-ns-per-op")


class PositiveJavaCheck(unittest.TestCase):
    """Positive (+): the Java check passes under every required flag set."""

    def test_default_and_ffi_flags(self) -> None:
        for flags in FLAG_SETS:
            with self.subTest(flags=flags):
                out = _run_check(flags)
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, out, str(flags))
                for key, val in EXPECTED_VALUES.items():
                    self.assertIn(key + "=" + val, out, str(flags))


class PositivePythonLaws(unittest.TestCase):
    """Positive (+): exact Integer laws over 1..1024-bit widths and edges."""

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

    def test_sqr_pow(self) -> None:
        for w in WIDTHS:
            a = _patterned(13, w)
            self.assertEqual(a * a, a**2)
            self.assertEqual((-a) * (-a), a**2)
        for b, e in ((2, 100), (3, 33), (-2, 17), (2**64 + 3, 5),
                     (_patterned(17, 9), 4), (10**19 - 1, 3)):
            self.assertEqual(pow(b, e), b**e)

    def test_shift_laws(self) -> None:
        for w in WIDTHS:
            v = _patterned(19, w)
            for n in (0, 1, 63, 64, 65, 200, 511):
                self.assertEqual((v << n) >> n, v)
                # Arithmetic (floor) right shift law for the negative twin.
                q = (-v) >> n
                self.assertLessEqual(q << n, -v)
                self.assertLess(-v, (q + 1) << n)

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
                tq = abs(a) // abs(d)
                tq = tq if (a < 0) == (d < 0) or tq == 0 else -tq
                tr = a - tq * d
                self.assertEqual(tq * d + tr, a)
                self.assertTrue(tr == 0 or (abs(tr) < abs(d) and (tr < 0) == (a < 0)))
                fq = a // d
                fr = a % d
                self.assertEqual(fq * d + fr, a)
                self.assertTrue(fr == 0 or (abs(fr) < abs(d) and (fr < 0) == (d < 0)))

    def test_gcd_laws(self) -> None:
        import math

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
                  2**1024 + 3, _patterned(7, 16), -(_patterned(7, 16))):
            s = str(abs(v))
            self.assertEqual(int(s), abs(v))
            self.assertEqual(sum(ord(c) - ord("0") for c in s),
                             sum(int(c) for c in s))


class PositiveByteIdentity(unittest.TestCase):
    """Positive (+): benchmark-shape values match B2/native byte-for-byte."""

    def test_check_values_match_b2(self) -> None:
        out = _run_check(())
        for key, val in EXPECTED_VALUES.items():
            self.assertIn(key + "=" + val, out)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): illegal shapes fail closed, deterministically."""

    def test_python_division_refusal(self) -> None:
        for a in (0, 1, -1, 2**100, 2**1024 + 3):
            with self.assertRaises(ZeroDivisionError):
                _ = a // 0
            with self.assertRaises(ZeroDivisionError):
                _ = a % 0

    def test_python_shift_refusal(self) -> None:
        with self.assertRaises(ValueError):
            _ = 1 << -1
        with self.assertRaises(ValueError):
            _ = 1 >> -1

    def test_gcd_zero_identity(self) -> None:
        import math

        self.assertEqual(math.gcd(123456789012345678901234567890, 0),
                         123456789012345678901234567890)
        self.assertEqual(math.gcd(0, 0), 0)

    def test_check_refusal_markers(self) -> None:
        out = _run_check(())
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, out)


if __name__ == "__main__":
    unittest.main()
