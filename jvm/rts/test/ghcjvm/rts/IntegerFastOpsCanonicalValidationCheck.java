// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Behavioral check for Note [Single-pass canonical validation] in
 * {@link IntegerFastOps}: one guarded validation pass proves the raw cap
 * and the non-zero top of a wide operand, consuming legs reuse the packed
 * observation, and certification of a monitor-virgin canonical magnitude
 * creates no {@code Pin} monitor.
 *
 * <p>INV-QUAL-007 triad: (regression) with the no-pin-or-shrink
 * speculation retired by an unrelated pin, canonical IP operands still
 * answer exactly through the unary, division, and GCD entries while
 * {@code isPinnedPlain()} stays false -- pre-fix certification called
 * {@code length()} first and installed a Pin on the operand backing;
 * (positive) padded, multi-limb, negative, pinned, and shrunk backings
 * answer with exact oracle values end to end, backings unmutated;
 * (negative) all-zero, ragged, foreign, over-raw-cap, and zero-divisor
 * shapes decline with {@code f.r[0]} preserved.
 */
public final class IntegerFastOpsCanonicalValidationCheck {
  private IntegerFastOpsCanonicalValidationCheck() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final boolean LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Con wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }

  private static ByteArray backing(Con c) {
    return (ByteArray) ((Con.R1) c).r0;
  }

  private static Con pinnedWide(long[] limbs, Info info) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(info, ba);
  }

  private static BigInteger magnitude(Con c) {
    return BigNatOps.toBigInteger(backing(c));
  }

  private static BigInteger decode(Con c) {
    check("decode-evaluated", c != null, "null result");
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = magnitude(c);
    return c.info == IN ? mag.negate() : mag;
  }

  private static void expectBinary(String label, int op, Object a, Object b, BigInteger want) {
    Con got = IntegerFastOps.evalBinaryOrNull(fiber(), op, a, b, IS, IP, IN);
    check(label, got != null && decode(got).equals(want),
        "got=" + (got == null ? null : decode(got)) + " want=" + want);
  }

  private static void expectDecline(String label, Con got, Fiber f, Object sentinel) {
    check(label + "-declines", got == null, "answered instead of declining");
    check(label + "-r0-preserved", f.r[0] == sentinel, "clobbered f.r[0]");
  }

  public static void main(String[] args) {
    // Retire the single-capability no-pin-or-shrink speculation with an
    // unrelated pin, so a plain length() read takes the synchronized
    // slow lane -- the profiled environment. Canonical operands created
    // afterwards are monitor-virgin (pin == null).
    ByteArray dummy = new ByteArray(8);
    dummy.pin();
    dummy.unpin();

    Con one = new Con.W1(IS, 1L);
    Con zero = new Con.W1(IS, 0L);

    // REGRESSION: certification alone (SIGNUM/ABS legs, unit GCD,
    // single-word QUOT) answers exactly and installs no Pin monitor on
    // the canonical operand backing. Pre-fix these legs called
    // length() during certification and created one.
    {
      Con ip5 = wide(new long[] {5L}, IP);
      check("regression-virgin-before", !backing(ip5).isPinnedPlain(), "operand born pinned");
      Con got = IntegerFastOps.evalUnaryOrNull(fiber(), IntegerFastOps.SIGNUM, ip5, IS, IP, IN);
      check("regression-signum-value", got != null && decode(got).equals(BigInteger.ONE),
          "got=" + (got == null ? null : decode(got)));
      Con abs = IntegerFastOps.evalUnaryOrNull(fiber(), IntegerFastOps.ABS, ip5, IS, IP, IN);
      check("regression-abs-alias", abs == ip5, "ABS of IP must alias the constructor");
      if (LE) {
        check("regression-no-pin-created", !backing(ip5).isPinnedPlain(),
            "validation installed a Pin monitor on a virgin canonical backing");
      }
    }
    {
      Con ip37 = wide(new long[] {37L}, IP);
      expectBinary("regression-quot", IntegerFastOps.QUOT, ip37,
          new Con.W1(IS, 5L), BigInteger.valueOf(7));
      Con unit = IntegerFastOps.evalGcdOrNull(fiber(), ip37, one, IS, IP, IN);
      check("regression-gcd-unit", unit != null && decode(unit).equals(BigInteger.ONE),
          "got=" + (unit == null ? null : decode(unit)));
      if (LE) {
        check("regression-no-pin-created-wide-legs", !backing(ip37).isPinnedPlain(),
            "consuming legs re-measured and installed a Pin monitor");
      }
    }

    // POSITIVE: padded canonical shapes trim in the single pass and
    // answer exactly on both signs; backings are byte-identical after.
    long[] padded = new long[64];
    padded[0] = 5L;
    padded[1] = 1L;
    long[] paddedBefore = padded.clone();
    BigInteger bigValue = BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5));
    expectBinary("padded-ip-mul", IntegerFastOps.MUL, wide(padded, IP),
        new Con.W1(IS, 3L), bigValue.multiply(BigInteger.valueOf(3)));
    check("padded-backing-unmutated", Arrays.equals(padded, paddedBefore),
        "validation mutated the operand backing");
    expectBinary("padded-in-add", IntegerFastOps.ADD, wide(padded, IN),
        new Con.W1(IS, 5L), bigValue.negate().add(BigInteger.valueOf(5)));
    Con dividend = wide(new long[] {100L, 0L, 7L}, IP);
    expectBinary("canonical-quot", IntegerFastOps.QUOT, dividend,
        new Con.W1(IS, 10L), magnitude(dividend).divide(BigInteger.TEN));
    Con eqA = wide(new long[] {9L, 0L, 4L, 0L}, IP);
    Con eqB = wide(new long[] {9L, 0L, 4L}, IN);
    Con gcdEq = IntegerFastOps.evalGcdOrNull(fiber(), eqA, eqB, IS, IP, IN);
    check("canonical-gcd-equal-magnitudes",
        gcdEq != null && decode(gcdEq).equals(magnitude(eqA)),
        "got=" + (gcdEq == null ? null : decode(gcdEq)));

    // POSITIVE: pair, shift, float, and compare legs reuse the same
    // packed observation and answer exactly on canonical shapes.
    {
      Fiber f = fiber();
      boolean ok = IntegerFastOps.evalPairToScratch(
          f, IntegerFastOps.QUOT_REM, wide(new long[] {37L}, IP),
          new Con.W1(IS, 5L), IS, IP, IN);
      check("canonical-pair-ok", ok, "pair division declined");
      check("canonical-pair-quot",
          decode((Con) f.r[0]).equals(BigInteger.valueOf(7)), "quot=" + decode((Con) f.r[0]));
      check("canonical-pair-rem",
          decode((Con) f.r[1]).equals(BigInteger.valueOf(2)), "rem=" + decode((Con) f.r[1]));
    }
    {
      Con got = IntegerFastOps.evalShiftOrNull(fiber(), IntegerFastOps.SHIFT_R,
          wide(new long[] {16L}, IP), 2L, IS, IP, IN);
      check("canonical-shift-r", got != null && decode(got).equals(BigInteger.valueOf(4)),
          "got=" + (got == null ? null : decode(got)));
      Fiber f = fiber();
      boolean ok = IntegerFastOps.evalToFloat(f, IntegerFastOps.TO_DOUBLE,
          wide(new long[] {16L}, IN), IS, IP, IN);
      check("canonical-to-double",
          ok && Double.longBitsToDouble(f.w[0]) == -16.0d, "bits=" + f.w[0]);
      int cmp = IntegerFastOps.evalCompare(
          new Con.W1(IS, Long.MIN_VALUE), wide(new long[] {Long.MIN_VALUE}, IN), IS, IP, IN);
      check("canonical-compare-min-edge", cmp == 0, "cmp=" + cmp);
    }

    // POSITIVE: pinned backings take the general lane and answer
    // exactly, unmutated; a shrunk backing answers its live length
    // only (no resurrect through capacity).
    long[] pinnedLimbs = {5L, 1L, 0L, 0L};
    Con pinnedBig = pinnedWide(pinnedLimbs, IP);
    expectBinary("pinned-ip-add", IntegerFastOps.ADD, pinnedBig, one,
        bigValue.add(BigInteger.ONE));
    for (int i = 0; i < pinnedLimbs.length; i++) {
      check("pinned-backing-unmutated-" + i,
          backing(pinnedBig).readInt64(i << 3) == pinnedLimbs[i], "pinned limb " + i);
    }
    {
      ByteArray ba = ByteArray.wrapWords(new long[] {5L, 1L, 0L, 0L}, 32);
      ba.shrink(8);
      expectBinary("shrunk-ip-add", IntegerFastOps.ADD, new Con.R1(IP, ba),
          new Con.W1(IS, 37L), BigInteger.valueOf(42));
      check("shrunk-took-general-lane", ba.isPinnedPlain(),
          "shrink must install the Pin retiring the canonical lane");
    }

    // NEGATIVE: refused shapes decline fail-closed, registers untouched.
    Con allZero = wide(new long[] {0L, 0L, 0L}, IP);
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.ADD, allZero, one, IS, IP, IN);
      expectDecline("all-zero-canonical", got, f, sentinel);
      if (LE) {
        check("all-zero-no-pin-created", !backing(allZero).isPinnedPlain(),
            "declining validation installed a Pin monitor");
      }
    }
    long[] overRaw = new long[1025];
    overRaw[0] = 7L;
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.ADD, wide(overRaw, IP), one, IS, IP, IN);
      expectDecline("over-raw-cap-padded", got, f, sentinel);
    }
    Object[][] declines = {
      {"ragged", new Con.R1(IN, new ByteArray(12)), one},
      {"empty", new Con.R1(IP, new ByteArray(0)), one},
      {"foreign-payload", new Con.R1(IP, new Object()), one},
      {"non-con", new Object(), one},
    };
    for (Object[] row : declines) {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.ADD, row[1], row[2], IS, IP, IN);
      expectDecline((String) row[0], got, f, sentinel);
    }
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.QUOT, wide(new long[] {37L}, IP), zero, IS, IP, IN);
      expectDecline("zero-divisor-canonical", got, f, sentinel);
    }

    System.out.println("integer-fastops-canonical-validation ok (" + passed + " checks)");
  }
}
