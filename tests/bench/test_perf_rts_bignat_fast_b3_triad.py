# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 BigNat/Integer/Float-encode fast B3 slice.

Target: BigNat division/remainder hot paths, Stein GCD finishing shift,
powMod wide-decline staging, word-division and comparison views,
``IntegerFastOps`` decode ordering, and the audited zero-alloc float
encode/classify leaves, at C2/Graal parity for warm integer workloads.

Warm gap: the div/rem entries ran up to six trim walks per op (zero-divisor
scan, magnitude-compare double trim, a second ``effLen`` pair, a third pair
on the 1-4 limb leg, and ``effectiveLength`` over the Knuth staging copies);
the word-division and comparison scans paid one volatile read per limb; the
wide powMod decline staged both operand clones before declining; and each
Stein-loop exit cloned twice through ``shlTrimmed``. The B3 repairs fuse
the trims into one probe per operand, read through one pinned view fetch
per scan, hoist the wide gates before any staging clone, alias exact
buffers through the shift, and probe the short division legs before the
``2^64``-divisor leg -- all with general limb-count gating only
(INV-QUAL-006: zero benchmark/symbol/width/value special-casing, zero new
product flags).

No functional defects were found during B3 development: every differential
below passed pre- and post-fix (behavior-preserving optimization slice),
so the regression legs are the new-shape source pins (absent pre-fix,
verified via ``git show`` at the fix's parent) plus the live ``b3-``
behavioral, allocation A/B, and C2-budget legs.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/PerfRtsBignatFastB3Check.java``):

* regression: source pins that fail on the pre-fix tree (the B3 helpers
  and fused legs, verified absent at HEAD's parent) plus the live ``b3-``
  legs: the powMod wide-decline allocation A/B row (retired double
  staging vs the worker, measured on the same thread so the
  mode-independent delta is exact), the C2 ``<= 325B`` live check on the
  pinned hot entries of all six classes, and BigInteger-oracle parity on
  every touched path.
* positive (+): BigInteger-oracle differentials for every touched path
  across 0..64-limb widths (carries, borrows, all-ones boundaries, zero
  and ragged/pinned backings, all sign combinations, the ``2^64``-divisor
  shapes, ``MIN_VALUE / -1``), full ``IntegerFastOps``
  add/sub/mul/quot/rem/div/mod/gcd/compare/unary/toWord/pair coverage,
  float encode bit tables (incl. the ``INT64_MIN`` wrap lanes and the
  exact-bits witness), classify/rint truth tables, conversion
  round-trips, and warm microbench rows. The Java check passes under
  ``-Xverify:all`` with default flags, with ``-Xint``, and with
  ``allowUserFfi``.
* negative (-): zero-modulus/zero-divisor declines with registers
  untouched on every worker entry (plus the documented
  ``ArithmeticException`` from the ``quotRemMag`` engine), null operands,
  negative/huge shifts, unevaluated thunks, malformed tags, and the
  ``MIN_VALUE / -1`` overflow shape decline fail-closed with registers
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
PRIM_FLOAT_ENCODE = ROOT / "jvm/rts/src/ghcjvm/rts/PrimFloatEncodeOps.java"
DOUBLE_CLASSIFY = ROOT / "jvm/rts/src/ghcjvm/rts/DoubleClassifyOps.java"
FLOAT_CLASSIFY = ROOT / "jvm/rts/src/ghcjvm/rts/FloatClassifyOps.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfRtsBignatFastB3Check.java"

SLICE_SOURCES = (
    BIGNAT_OPS,
    FAST_ARITH_SHOW,
    INTEGER_FAST_OPS,
    PRIM_FLOAT_ENCODE,
    DOUBLE_CLASSIFY,
    FLOAT_CLASSIFY,
    RTS_CHECK,
)

# Regression legs: new B3 shapes present post-fix (verified absent at the
# fix's parent commit by test_pins_absent_at_head).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "Note [B3 BigNat Fast Inline Budget]"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static boolean magLessThan("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static long limbViewOrRead("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static boolean powModBig("),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "int ae = av == null ? 0 : effLen(av, an0);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] v = av == null ? null : av.wordsIfUnpinned();"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "n == x.length ? x : Arrays.copyOf(x, n)"),
    ("jvm/rts/src/ghcjvm/rts/IntegerFastOps.java",
     "B3: this probe runs before the 2^64 divisor leg below"),
    ("jvm/rts/test/ghcjvm/rts/PerfRtsBignatFastB3Check.java",
     "ok(\"b3-refl-entries\");"),
    ("jvm/rts/test/ghcjvm/rts/PerfRtsBignatFastB3Check.java",
     "b3-alloc-powmod-new="),
)

# Retired shapes: present pre-fix, must be gone post-fix (code-specific
# pins so the B3 note prose, which names the old shapes, never matches).
RETIRED_SHAPES = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static boolean isZeroDivisor(ByteArray bv) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static int compareByteArrays(ByteArray a, ByteArray b) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "if (isZeroDivisor(bv)) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "if (compareByteArrays(av, bv) < 0) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] res = shiftLeftLimbs(Arrays.copyOf(x, n), shift);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long[] r = powModLimbs(b, effectiveLength(b, b.length),"),
)

# Pinned C2 entries: every row the Java check prints must stay within the
# FreqInlineSize budget (the Java check asserts this live too).
C2_ENTRIES = (
    "bigNatQuot", "bigNatRem", "bigNatQuotRem",
    "bigNatQuotWord", "bigNatRemWord", "bigNatQuotRemWord",
    "remWordDirect", "quotRemWordInto", "compareRawLimbs",
    "magLessThan", "limbViewOrRead", "shlTrimmed",
    "bigNatPowMod", "powModBig", "bigNatGcd", "gcdSmallInto",
    "bigNatShiftL", "bigNatShiftR",
    "quotScalarLeg", "quotWideLeg", "remScalarLeg", "remWideLeg",
    "quotRemScalarLeg", "quotRemWideLeg",
    "evalBinaryOrNull", "evalBinaryWide", "evalDivShort",
    "evalDivSingleWord", "evalDivMagShort", "evalPairShort",
    "evalPairSingleWord", "evalPairToScratch", "evalGcdOrNull",
    "evalCompare", "evalToWord", "evalUnaryOrNull", "boxSignedMag",
    "wordEncodeDouble", "intEncodeDouble",
    "wordEncodeFloat", "intEncodeFloat", "rintDouble", "rintFloat",
    "isDoubleNaN", "isDoubleInfinite", "isDoubleDenormalized",
    "isDoubleNegativeZero", "isDoubleFinite",
    "isFloatNaN", "isFloatInfinite", "isFloatDenormalized",
    "isFloatNegativeZero", "isFloatFinite",
)

# Pre-existing over-budget dispatchers, untouched by this slice (their
# bodies are byte-identical to the fix parent; sizes measured on this
# tree): pinned no-growth so the slice never silently bloats them.
# bigNatAdd/bigNatMul outlining is recorded follow-up, not this slice.
DISPATCHER_NOGROWTH = {
    "bigNatAdd": 412,
    "bigNatMul": 398,
}

# Positive (+) legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "ok b3-c2-budget",
    "ok b3-refl-entries",
    "ok b3-divrem",
    "ok b3-gcd",
    "ok b3-powmod",
    "ok b3-shift",
    "ok b3-fastops",
    "ok b3-gcdtotal",
    "ok b3-floatencode",
    "ok b3-classify",
    "ok b3-rint",
    "ok b3-roundtrip",
    "ok b3-micro",
    "ok b3-alloc-powmod",
)

# Negative legs asserted live by the Java check (per-battery confirmations
# printed after each refusal battery passes).
NEGATIVE_MARKERS = (
    "ok b3-refuse-divzero-all",
    "ok b3-refuse-engine-throws",
    "ok b3-refusals",
    "PerfRtsBignatFastB3Check: all checks passed",
)

# Benchmark-name tokens with zero pre-existing hits in the slice sources:
# a full-file scan proves the slice adds no special-casing. Tokens with
# pre-existing prose hits are pinned by count-equality against the fix
# parent instead (see test_preexisting_tokens_unchanged).
BANNED_TOKENS = (
    "queens", "knights",
    "suite35", "exception-catch",
    "closure-licm", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
)

# Tokens with pre-existing prose hits in BigNatOps/BigNatFastArithShow/
# IntegerFastOps (workload mentions in older notes, never gating): the
# slice must not add new mentions, pinned by count-equality.
COUNT_PINNED_TOKENS = (
    "bignum", "bernoulli", "NoFib", "NOFIB", "nofib", "spectral", "pidigits",
)

# Toggle-mechanism tokens with zero pre-existing hits in the slice
# sources (the grandfathered showMaxBytes flag is a lowercase
# `-Dghcjvm.bignat.showMaxBytes` doc mention read through
# Integer.getInteger, never these mechanisms, so it never matches).
TOGGLE_TOKENS = (
    "System.getProperty", "System.getenv", "GHC_JVM",
    "getenv(", "getArgs", "System.Environment",
)

# Neighbor checks covered by this triad's positive battery (run live below).
NEIGHBOR_CHECKS = (
    "ghcjvm.rts.BigNatSameLenWideDirectCheck",
    "ghcjvm.rts.BignumArithB2Check",
    "ghcjvm.rts.IntegerGcdFastPathCheck",
    "ghcjvm.rts.RtsBigIntOpsOptCheck",
    "ghcjvm.rts.RtsIntegerDivShortCheck",
    "ghcjvm.rts.DoubleClassifyCheck",
    "ghcjvm.rts.FloatClassifyCheck",
    "ghcjvm.rts.PrimFloatEncodeCheck",
    "ghcjvm.rts.PerfMathFloatB3Check",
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
             "ghcjvm.rts.PerfRtsBignatFastB3Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        last_err = run.stderr[-4000:]
        if run.returncode == 0 and \
                "PerfRtsBignatFastB3Check: all checks passed" in run.stdout:
            _RUN_CACHE[flags] = run.stdout
            return run.stdout
        # A real check failure prints FAIL diagnostics; an empty-stderr
        # kill under host pressure carries no diagnostics and retries.
        if run.stderr.strip() or "FAIL" in run.stdout:
            break
    assert False, "PerfRtsBignatFastB3Check failed:\n" + last_err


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


def _fix_parent() -> str:
    # The commit that introduced this fix's first new shape; absence is
    # pinned against its parent so the legs fail pre-fix and pass post-fix
    # (and keep passing after landing on master).
    intro = subprocess.run(
        ["git", "log", "-S", "private static boolean magLessThan(",
         "--format=%H", "-n", "1", "--", "jvm/rts/src/ghcjvm/rts/BigNatOps.java"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = intro.stdout.strip().split()
    return rev[0] + "^" if rev else "HEAD"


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
        parent = _fix_parent()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", parent + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # New triad file absent at the parent: the expected pre-fix
                # state (nothing to pin against). Anything else failing is
                # a real error, so prove the absence explicitly.
                probe = subprocess.run(
                    ["git", "cat-file", "-e", parent + ":" + rel],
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
        m_new = re.search(r"^b3-alloc-" + name + r"-new=(\d+)$", self.out, re.M)
        m_old = re.search(r"^b3-alloc-" + name + r"-old=(\d+)$", self.out, re.M)
        self.assertIsNotNone(m_new, name + "-new")
        self.assertIsNotNone(m_old, name + "-old")
        assert m_new is not None and m_old is not None
        return int(m_new.group(1)), int(m_old.group(1))

    def test_powmod_wide_exact_alloc(self) -> None:
        new, old = self._alloc("powmod")
        self.assertLess(new, old)

    def test_c2_budget_live(self) -> None:
        for name in C2_ENTRIES:
            m = re.search(r"^b3-c2-" + name + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), 325, name)

    def test_micro_rows_present(self) -> None:
        for name in ("divrem8", "divrem64", "gcd8"):
            m = re.search(r"^b3-micro-" + name + r"-ns=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertGreaterEqual(int(m.group(1)), 0, name)

    def test_preexisting_dispatchers_no_growth(self) -> None:
        for name, cap in DISPATCHER_NOGROWTH.items():
            m = re.search(r"^b3-size-" + name + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), cap, name)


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


class PositiveNeighbors(unittest.TestCase):
    """Positive (+): neighbor checks still pass on the repaired tree."""

    def test_neighbor_checks(self) -> None:
        for check in NEIGHBOR_CHECKS:
            with self.subTest(check=check):
                out = _run_neighbor(check)
                # Every neighbor exits 0 with no FAIL diagnostic; tally
                # formats differ per check ("all checks passed", "PASS ",
                # "N passed, 0 failed", "primfloatencode-checks N"), so
                # require the no-FAIL invariant plus that check's own
                # success marker rather than one global string.
                self.assertNotRegex(out, r"(?m)^FAIL ", check)
                self.assertTrue(
                    "all checks passed" in out
                    or "PASS " in out
                    or "passed, 0 failed" in out
                    or "primfloatencode-checks" in out,
                    check)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal laws hold deterministically."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_check(())

    def test_registers_untouched_markers(self) -> None:
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, self.out)


class NoSpecialCasing(unittest.TestCase):
    """INV-QUAL-006: no benchmark, workload, or symbol special-casing."""

    def test_no_benchmark_special_casing(self) -> None:
        # Scoped strictly to this slice's source files (never the triad
        # itself): these tokens have zero pre-existing hits there, so any
        # hit is a special-case this slice introduced.
        for src in SLICE_SOURCES:
            text = src.read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_preexisting_tokens_unchanged(self) -> None:
        # Tokens with older prose hits (never gating): the slice must add
        # no new mentions -- counts at HEAD equal the fix parent's.
        parent = _fix_parent()
        for token in COUNT_PINNED_TOKENS:
            for src in SLICE_SOURCES:
                rel = str(src.relative_to(ROOT))
                now = src.read_text(encoding="utf-8").count(token)
                run = subprocess.run(
                    ["git", "show", parent + ":" + rel],
                    cwd=str(ROOT), capture_output=True, text=True,
                    timeout=60)
                if run.returncode != 0:
                    # New file (the Check): every mention is new, so pin
                    # the exact surviving count instead of parent equality.
                    self.assertLessEqual(now, 2, rel + ": " + token)
                    continue
                then = run.stdout.count(token)
                self.assertEqual(now, then, rel + ": " + token)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new flags: no CLI/env/sysprop toggle is read by the slice
        # sources (the grandfathered showMaxBytes flag reads through
        # Integer.getInteger, never these mechanisms).
        for src in SLICE_SOURCES:
            text = src.read_text(encoding="utf-8")
            for token in TOGGLE_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)


if __name__ == "__main__":
    unittest.main()
