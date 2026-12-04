# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 BigNat/ByteString/PrimFloatEncode B3 slice.

Target: raw ``BigNat#`` subtraction/division shaping, ByteString
index/pack reuse, and primitive float encoding at C2/Graal parity.

Warm gap (measured at the B3 baseline): ``subSmall`` carried its whole
effective-length trim plus top-down compare inline (``467B``, over the C2
``FreqInlineSize`` budget); ``quotRemFloorSmall`` duplicated its fresh
truncating quotient with ``Arrays.copyOf(qm, qm.length)`` on every
flooring division and carried the ``|b| - |r|`` tail inline (``338B``);
``quotRem1Limb`` carried its exact-size pack tail inline (``342B``); both
pack shapes allocated a fresh staging ``byte[]`` per call. The B3 repairs
below outline the cold legs and remove the redundant copy/allocation on
those exact paths, with 100%-general limb-count/byte-count gating only
(INV-QUAL-006: zero benchmark/symbol/width/value special-casing, zero new
product flags):

* RTS (``BigNatOps``): ``subSmall`` preamble (trims, compare, decline
  verdict) moves to the outlined ``subSmallPreamble`` cold leg; the hot
  straight-line kernel (eight limb reads, shift unpacks, borrow chain,
  exact-size pack) shrinks ``467B -> 255B`` and stays under the C2 budget.
* RTS (``BigNatFastArithShow``): ``quotRemFloorSmall`` increments the
  fresh truncating quotient in place (the retired copy duplicated a
  just-allocated array; the length-0 ``EMPTY_MAG`` path never writes
  before extending) and the ``|b| - |r|`` tail moves to the outlined
  ``floorSmallRemTail`` cold leg (``338B -> 172B``); ``quotRem1Limb``
  packs through the outlined ``packQuot1Limb`` cold leg (``342B ->
  213B``).
* RTS (``ByteStringPackOps``): both pack shapes stage into one reusable
  per-thread buffer (never escapes, declines publish nothing, primitive
  bytes only so no GC roots are retained) instead of a fresh ``byte[]``
  per call.
* RTS (``ByteStringOps``/``PrimFloatEncodeOps``): audit pins the hot
  entries unchanged (``tryIndexByte`` ``308B``, every encode entry ``<=
  113B``) -- single bounds checks, no boxed allocations, no redundant
  copies found.

No functional defects were found during B3 development: every differential
below passed pre- and post-fix (behavior-preserving optimization slice),
so the regression legs are the new-shape source pins (absent pre-fix,
verified via ``git show`` at the fix's parent) plus the live ``b3-``
behavioral, determinism, and C2-budget legs.

INV-QUAL-007 triad mapping (all legs live in this module plus the Java
check ``jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java``):

* regression: source pins that fail on the pre-fix tree (the B3I helpers
  and exact-size legs, verified absent at HEAD's parent) plus the live
  ``b3-`` legs: the multi-limb borrow reproducer, the flooring
  carry-extension shape (``q = 2^128 - 1 -> 2^128``), pack-buffer reuse
  determinism, the C2 ``<= 325B`` live check on the pinned hot entries of
  all five classes, and BigInteger-oracle parity on every touched path.
* positive (+): BigInteger-oracle differentials for raw add/sub (0..4
  limbs, carry/borrow edges, all-ones boundaries), flooring division over
  small shapes (all sign combinations, exact and inexact), ByteString
  index over boundary indices in both layouts, counted/uncounted pack
  over 0/1/odd/64/511/exact-cap shapes in both layouts, float-encode edge
  pins (signed zero, ``INT64_MIN`` wrap, the double-rounding trap lane,
  overflow/underflow), small-magnitude ``Math.scalb`` parity, and a
  4000-sample ``rint`` lattice against the pinned bit-rule oracle. The
  Java check passes under ``-Xverify:all`` with default flags, with
  ``-Xint``, at ``TieredStopAtLevel=1``, and with
  ``-XX:+UseCompactObjectHeaders``.
* negative (-): zero-modulus/zero-divisor declines with registers
  untouched (plus the documented ``ArithmeticException`` from the
  ``quotRemMag`` engine), null operands, unevaluated thunks, malformed
  tags/ragged backings, negative/over-cap lengths and indices, and
  saturating extreme exponents decline (or saturate without throwing, for
  encode) fail-closed with registers untouched.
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
BYTESTRING_PACK_OPS = ROOT / "jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java"
RTS_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java"

# Regression legs: new B3 shapes present post-fix (verified absent at the
# fix's parent commit by test_pins_absent_at_head).
REGRESSION_TOKENS = (
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "private static long subSmallPreamble(long a0, long a1, long a2, long a3, int an,"),
    ("jvm/rts/src/ghcjvm/rts/BigNatOps.java",
     "long pre = subSmallPreamble(a0, a1, a2, a3, an, b0, b1, b2, b3, bn);"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "private static long[] floorSmallRemTail(Con cb, int bn, long[] rm) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "private static long[][] packQuot1Limb(long q0, long q1, long q2, long q3, int qn, long rem) {"),
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] qq = qm;"),
    ("jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
     "private static final ThreadLocal<byte[]> STAGE ="),
    ("jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
     "byte[] staged = STAGE.get();"),
    ("jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java",
     "check(\"b3-sub-borrow-value\","),
    ("jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java",
     "check(\"b3-floor-extend-q\","),
    ("jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java",
     "check(\"b3-pack-reuse-value\","),
    ("jvm/rts/test/ghcjvm/rts/PerfBignatByteStringB3Check.java",
     "check(\"b3-enc-float-trap\","),
)

# Retired shapes: present pre-fix, must be gone post-fix.
RETIRED_SHAPES = (
    ("jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java",
     "long[] qq = Arrays.copyOf(qm, qm.length);"),
    ("jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
     "byte[] staged = new byte[MAX_PACK + 1];"),
    ("jvm/rts/src/ghcjvm/rts/ByteStringPackOps.java",
     "byte[] staged = new byte[n];"),
)

# Pinned C2 entries: every row the Java check prints must stay within the
# FreqInlineSize budget (the Java check asserts this live too).
C2_ENTRIES = (
    "addSmall", "subSmall", "subSmallPreamble", "addSmallPack", "subSmallPack",
    "mul11Into", "gcd34", "gcdWordUnsigned",
    "signEffOf", "packExact", "copyViewOrFill", "quotRemTruncSmall", "quotRemWide1",
    "reduceSmall2", "quotRemFloorSmall", "floorSmallRemTail", "quotRem1Limb",
    "packQuot1Limb",
    "tryIndexByte",
    "tryPackShort", "packUncounted", "packCounted", "stageSpine", "publishPacked",
    "wordEncodeDouble", "intEncodeDouble", "wordEncodeFloat", "intEncodeFloat",
    "uint64ToFloat", "rintDouble", "rintFloat",
)

# Positive (+) legs asserted live by the Java check.
POSITIVE_MARKERS = (
    "ok b3-c2-budget",
    "ok b3-sub-borrow",
    "ok b3-floor-extend",
    "ok b3-add-sub",
    "ok b3-floor-div",
    "ok b3-index",
    "ok b3-pack",
    "ok b3-pack-reuse",
    "ok b3-encode",
    "ok b3-rint",
)

# Negative legs asserted live by the Java check (per-battery confirmations
# printed after each refusal battery passes).
NEGATIVE_MARKERS = (
    "ok b3-refuse-null-all",
    "ok b3-refuse-divzero-all",
    "ok b3-refuse-engine-throws",
    "ok b3-refuse-malformed-all",
    "ok b3-refuse-negative-all",
    "ok b3-refusals",
    "PerfBignatByteStringB3Check: all checks passed",
)

# Neighbor checks covered by this triad's positive battery (run live below).
NEIGHBOR_CHECKS = (
    "ghcjvm.rts.PerfBignatIntegerB3Check",
    "ghcjvm.rts.PerfByteStringOpsB2Check",
    "ghcjvm.rts.PerfMathFloatB3Check",
)

FLAG_SETS = (
    (),
    ("-Xint",),
    ("-XX:TieredStopAtLevel=1",),
    ("-XX:+UseCompactObjectHeaders",),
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
             "ghcjvm.rts.PerfBignatByteStringB3Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        last_err = run.stderr[-4000:]
        if run.returncode == 0 and \
                "PerfBignatByteStringB3Check: all checks passed" in run.stdout:
            _RUN_CACHE[flags] = run.stdout
            return run.stdout
        # A real check failure prints FAIL diagnostics; an empty-stderr
        # kill under host pressure carries no diagnostics and retries.
        if run.stderr.strip() or "FAIL" in run.stdout:
            break
    assert False, "PerfBignatByteStringB3Check failed:\n" + last_err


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
            ["git", "log", "-S", "private static long subSmallPreamble(",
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


class RegressionLiveBudget(unittest.TestCase):
    """Regression: live C2 budget rows from the Java check."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run_check(())

    def test_c2_budget_live(self) -> None:
        for name in C2_ENTRIES:
            m = re.search(r"^b3-c2-" + name + r"=(\d+)$", self.out, re.M)
            self.assertIsNotNone(m, name)
            assert m is not None
            self.assertLessEqual(int(m.group(1)), 325, name)


class PositiveJavaCheck(unittest.TestCase):
    """Positive (+): the Java check passes under every required flag set."""

    def test_default_int_tiered_compact_flags(self) -> None:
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
                self.assertTrue(
                    "all checks passed" in out or "PASS " in out
                    or "failures=0" in out, check)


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
