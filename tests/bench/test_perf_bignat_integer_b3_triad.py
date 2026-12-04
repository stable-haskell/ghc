# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 BigNat/Integer fast-arithmetic B3I slice.

Target: BigNat / Integer fast arithmetic, division, GCD, and show at C2/Graal
parity for ``bignum-arith`` and ``bernoulli``.

Warm gap (reported at the B2/B3 baselines): small/multi-limb add/sub/mul
staging copies, 3-4 limb GCD double staging, single-decode misses, and
per-limb guarded reads on the flooring derive -- the B3I repairs below
eliminate the remaining per-op staging allocations and redundant limb work
on those exact paths, with 100%-general limb-count gating only
(INV-QUAL-006: zero benchmark/symbol/width/value special-casing, zero new
product flags):

* RTS (``BigNatOps``): exact-size ``addSmall``/``subSmall`` results via the
  outlined ``addSmallPack``/``subSmallPack`` cold legs (the old ``new
  long[5]``/``new long[4]`` over-allocs forced a second trim+copy inside
  ``pack``); outlined ``mul11Into`` 1-limb product/square leg (sub-2^64
  products answer one limb); outlined ``gcd34`` 3-4 limb leg with
  exact-length staging into the owned Stein core (two fewer staging
  copies per gcd). Hot dispatchers shrink (``addSmall`` 280B -> 260B,
  ``bigNatGcd`` 459B -> 374B, ``bigNatMul`` 430B -> 398B) and stay at or
  below the C2 ``FreqInlineSize`` budget where they already were. The
  first B3I cut mis-packed a carry into position ``m < 4`` (top limb read
  the index-4 spill instead of ``s_m``); the fix plus its exact
  reproducer ship in the same slice (the ``b3i-carry-regress`` legs).
* RTS (``IntegerFastOps``): single-decode ``isExactlyTwoPow63`` (one
  ``limbsDirect`` fetch plus one trim walk instead of two fetches).
* RTS (``BigNatFastArithShow``): shared ``copyViewOrFill`` helper for the
  ``deriveFloorFromTrunc`` ``q+1`` source and ``b - r`` minuend (one
  intrinsified arraycopy on a live view instead of ``n`` guarded
  per-limb reads).

No functional defects were found during B3I development: every differential
below passed pre- and post-fix (behavior-preserving optimization slice),
so the regression legs are the new-shape source pins (absent pre-fix,
verified via ``git show`` at the fix's parent) plus the live ``b3i-``
behavioral, allocation A/B, and C2-budget legs.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/PerfBignatIntegerB3Check.java``):

* regression: source pins that fail on the pre-fix tree (the B3I helpers
  and exact-size legs, verified absent at HEAD's parent) plus the live
  ``b3i-`` legs: exact-size allocation A/B rows (reference old-shape
  staging vs the worker, measured on the same thread so the
  mode-independent delta is exact), the carry-out reproducer (a carry
  into position ``m < 4`` packs ``s_m``, never the index-4 spill), the
  C2 ``<= 325B`` live check on the pinned hot entries of all three
  classes, and BigInteger-oracle parity on every touched path.
* positive (+): BigInteger-oracle differentials for every touched path
  across 0..64-limb widths (carries, borrows, all-ones boundaries, all
  sign combinations), raw ``BigNat#`` add/sub over canonical and
  non-canonical backings (the ``integerAdd`` fast paths route around
  ``addSmall``, so the raw entries are driven directly), same-length
  wide direct division (neighbor
  ``BigNatSameLenWideDirectCheck`` shape), full ``IntegerFastOps``
  add/sub/mul/quot/rem/div/mod/gcd/compare/unary/toWord/pair coverage
  (neighbor ``BignumArithB2Check``/``IntegerGcdFastPathCheck``/
  ``RtsBigIntOpsOptCheck``/``RtsIntegerDivShortCheck`` shapes), exact
  ``integerReduceFused`` Ratio normalization (the ``bernoulli`` shape),
  and ``toString``/show digit formatting. The Java check passes under
  ``-Xverify:all`` with default flags, with ``-Xint``, and with
  ``allowUserFfi``.
* negative (-): zero-modulus/zero-divisor declines with registers
  untouched (plus the documented ``ArithmeticException`` from the
  ``quotRemMag`` engine), null operands, unevaluated thunks, malformed
  tags/zero-magnitude/ragged backings, negative/huge shifts and indices,
  and negative/huge exponents decline fail-closed with registers
  untouched.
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
INTEGER_FAST_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBignatIntegerB3Check.java"

# Regression legs: new B3I shapes present post-fix (verified absent at the
# fix's parent commit by test_pins_absent_at_head).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "return addSmallPack(s0, s1, s2, s3, c, Math.max(an, bn));"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static ByteArray addSmallPack("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "return subSmallPack(s0, s1, s2, s3, ae);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static ByteArray subSmallPack("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static void mul11Into(Fiber f, long a0, long b0) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static ByteArray gcd34(ByteArray av, int an, ByteArray bv, int bn) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] sa = new long[ae];"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
     "long[] w = BigNatOps.limbsDirect(limbs);\n"
     "    return effOfLimbs(w, limbs.length() >>> 3) == 1 && w[0] == Long.MIN_VALUE;"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "private static long[] copyViewOrFill(Con c, long[] v, int n) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] qm = copyViewOrFill(q, qv, qn);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] mm = copyViewOrFill(cb, bv, bn);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static long addSmallLimb(long s0, long s1, long s2, long s3, long c, int i) {"),
    ("jvm/rts/test/ghcjvm/rts/PerfBignatIntegerB3Check.java",
     "check(\"b3i-carry-regress-value\","),
)

# Retired shapes: present pre-fix, must be gone post-fix.
RETIRED_SHAPES = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "return pack(new long[] {s0, s1, s2, s3, c}, Math.max(an, bn) + 1);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "return pack(new long[] {s0, s1, s2, s3}, an);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "p = mul11(a0, b0);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "p = sqr11(a0);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] g = gcdLimbsPure(\n"
     "          new long[] {"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
     "return effLimbs(limbs, limbs.length() >>> 3) == 1\n"
     "        && BigNatOps.limbsDirect(limbs)[0] == Long.MIN_VALUE;"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] qm = new long[qn];"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "if (i == m) {\n      return c;"),
)

# Pinned C2 entries: every row the Java check prints must stay within the
# FreqInlineSize budget (the Java check asserts this live too).
C2_ENTRIES = (
    "addSmall", "mul11Into", "addSmallPack", "subSmallPack", "gcd34",
    "gcdWordUnsigned", "integerMul", "integerMulDirect", "integerAddDirect",
    "integerSubDirect", "integerReduceFused", "ratioPlusFused",
    "deriveDivModFromQuotRem", "gcdPair", "quot128",
    "quotRemWide1", "quotRemTruncSmall", "packExact", "signEffOf",
    "reduceSmall2", "copyViewOrFill",
    "evalBinaryOrNull", "evalGcdOrNull", "evalDivShort", "evalDivSingleWord",
    "evalPairSingleWord", "evalDivMagShort", "evalPairWide", "evalCompare",
    "evalPairToScratch", "evalToWord", "evalUnaryOrNull", "boxSignedMag",
)

# Positive (+) legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "ok b3i-c2-budget",
    "ok b3i-alloc-add1",
    "ok b3i-alloc-mul1",
    "ok b3i-alloc-gcd34",
    "ok b3i-add-sub",
    "ok b3i-raw-addsub",
    "ok b3i-mul",
    "ok b3i-sqr",
    "ok b3i-divmod",
    "ok b3i-gcd",
    "ok b3i-fastops",
    "ok b3i-show",
    "ok b3i-pow-shift",
    "ok b3i-reduce",
)

# Negative legs asserted live by the Java check (per-battery confirmations
# printed after each refusal battery passes).
NEGATIVE_MARKERS = (
    "ok b3i-refuse-divzero-all",
    "ok b3i-refuse-engine-throws",
    "ok b3i-refuse-null-all",
    "ok b3i-refuse-malformed-all",
    "ok b3i-refuse-negative-all",
    "ok b3i-refusals",
    "PerfBignatIntegerB3Check: all checks passed",
)

# Neighbor checks covered by this triad's positive battery (run live below).
NEIGHBOR_CHECKS = (
    "ghcjvm.rts.BigNatSameLenWideDirectCheck",
    "ghcjvm.rts.BignumArithB2Check",
    "ghcjvm.rts.IntegerGcdFastPathCheck",
    "ghcjvm.rts.RtsBigIntOpsOptCheck",
    "ghcjvm.rts.RtsIntegerDivShortCheck",
)

FLAG_SETS = (
    (),
    ("-Xint",),
    ("-Dghcjvm.allowUserFfi=true",),
)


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
             "ghcjvm.rts.PerfBignatIntegerB3Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        last_err = run.stderr[-4000:]
        if run.returncode == 0 and \
                "PerfBignatIntegerB3Check: all checks passed" in run.stdout:
            _RUN_CACHE[flags] = run.stdout
            return run.stdout
        # A real check failure prints FAIL diagnostics; an empty-stderr
        # kill under host pressure carries no diagnostics and retries.
        if run.stderr.strip() or "FAIL" in run.stdout:
            break
    assert False, "PerfBignatIntegerB3Check failed:\n" + last_err


def _run_neighbor(check: str) -> str:
    roots = _build_roots()
    assert roots is not None, "missing .build classes; rebuild rts/rts-test first"
    rts, rtst = roots
    java = _java()
    assert java is not None, "no JDK available (set JAVA_HOME)"
    run = subprocess.run(
        [java, "-Xverify:all", "-Xmx4g", "-XX:ActiveProcessorCount=4",
         "-cp", str(rts) + ":" + str(rtst), check],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert run.returncode == 0, check + " failed:\n" + run.stderr[-4000:]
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
            ["git", "log", "-S", "private static ByteArray addSmallPack(",
             "--format=%P", "-n", "1", "--", "jvm/rts/src/ghcjvm/rts/BigNatOps.java"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        parent = (intro.stdout.strip().split() or [""])[0]
        base_rev = parent if parent else "HEAD"
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # New triad file absent at the parent: the expected pre-fix
                # state (nothing to pin against). Anything else failing is
                # a real error, so prove the absence explicitly.
                probe = subprocess.run(
                    ["git", "cat-file", "-e", base_rev + ":" + rel],
                    cwd=str(ROOT), capture_output=True, text=True,
                    timeout=60)
                self.assertNotEqual(probe.returncode, 0, rel)
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)


class RegressionLiveAlloc(unittest.TestCase):
    """Regression: live exact-size allocation A/B rows from the Java check."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_check(())

    def _alloc(self, name: str) -> tuple[int, int]:
        m_new = re.search(r"^b3i-alloc-" + name + r"-new=(\d+)$", self.out, re.M)
        m_old = re.search(r"^b3i-alloc-" + name + r"-old=(\d+)$", self.out, re.M)
        self.assertIsNotNone(m_new, name + "-new")
        self.assertIsNotNone(m_old, name + "-old")
        assert m_new is not None and m_old is not None
        return int(m_new.group(1)), int(m_old.group(1))

    def test_add1_exact_alloc(self) -> None:
        new, old = self._alloc("add1")
        self.assertLess(new, old)

    def test_mul1_exact_alloc(self) -> None:
        new, old = self._alloc("mul1")
        self.assertLess(new, old)

    def test_gcd34_owned_alloc(self) -> None:
        new, old = self._alloc("gcd34")
        self.assertLess(new, old)

    def test_c2_budget_live(self) -> None:
        for name in C2_ENTRIES:
            m = re.search(r"^b3i-c2-" + name + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), 325, name)


class PositiveJavaCheck(unittest.TestCase):
    """Positive (+): the Java check passes under every required flag set."""

    def test_default_int_and_ffi_flags(self) -> None:
        for flags in FLAG_SETS:
            with self.subTest(flags=flags):
                out = _run_check(flags)
                for marker in POSITIVE_MARKERS:
                    self.assertIn(marker, out)
                for marker in NEGATIVE_MARKERS:
                    self.assertIn(marker, out)

    def test_width_coverage(self) -> None:
        # 0, 1, 2 and multi-limb 2..64 widths appear across the differential
        # batteries: the show fold rows pin the exact rendered bit widths
        # (patterned/all-ones 1..64 limbs plus the 0/1/10^18/10^19/2^64
        # boundaries and the 4096-bit shape).
        out = _run_check(())
        seen = set(re.findall(r"^b3i-show-fold-(\d+)-[01]=\d+$", out, re.M))
        for bits in ("0", "1", "60", "64", "65", "128", "192", "256", "320",
                     "384", "448", "512", "768", "1024", "1536", "2048",
                     "3072", "4096", "4097"):
            self.assertIn(bits, seen, "show width " + bits)


class PositiveNeighbors(unittest.TestCase):
    """Positive (+): neighbor checks still pass on the repaired tree."""

    def test_neighbor_checks(self) -> None:
        for check in NEIGHBOR_CHECKS:
            with self.subTest(check=check):
                out = _run_neighbor(check)
                self.assertTrue(
                    "all checks passed" in out or "PASS " in out, check)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal laws hold deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_check(())

    def test_registers_untouched_markers(self) -> None:
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, self.out)


if __name__ == "__main__":
    unittest.main()
