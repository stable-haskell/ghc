// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteOrder;
import java.util.Arrays;

/**
 * Behavioral check for {@link IntegerFastOps#evalPairBoundedToScratch}: the bounded pair
 * entry shares the unbounded worker but declines padded wide operands (raw != effective
 * limbs) and raw backings over 1024 limbs before the quotRem cache derive, any division,
 * charge, or register write. INV-QUAL-007 triad: (regression) padded, over-limit, and
 * padded cached-derive pairs decline with registers/allocation unchanged while the
 * unbounded entry answers them exactly; (positive) canonical pairs answer oracle q/r;
 * (negative) padded divisor, zero, malformed, null, and bad-operator shapes decline.
 */
public final class IntegerPairBoundedCheck {
  private IntegerPairBoundedCheck() {}
  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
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
    Fiber f = new Fiber(1000, 1000, false);
    AllocationCounterOps.setCurrent(f, 1_000_000L);
    return f;
  }

  private static Con wide(long[] limbs, Info info) {
    return new Con.R1(info, ByteArray.wrapWords(limbs, limbs.length << 3));
  }

  private static BigInteger decode(Con c) {
    check("decode-evaluated", c != null, "null result");
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == IN ? mag.negate() : mag;
  }

  private static BigInteger[] oracle(BigInteger n, BigInteger d, boolean floor) {
    BigInteger[] qr = n.divideAndRemainder(d);
    if (floor && qr[1].signum() != 0 && ((qr[1].signum() < 0) != (d.signum() < 0))) {
      qr[0] = qr[0].subtract(BigInteger.ONE);
      qr[1] = qr[1].add(d);
    }
    return qr;
  }

  private static boolean pair(Fiber f, boolean bounded, int op, Object a, Object b) {
    return bounded
        ? IntegerFastOps.evalPairBoundedToScratch(f, op, a, b, IS, IP, IN)
        : IntegerFastOps.evalPairToScratch(f, op, a, b, IS, IP, IN);
  }

  private static void expectPair(String label, boolean bounded, int op, Object a, Object b,
      BigInteger n, BigInteger d) {
    Fiber f = fiber();
    BigInteger[] want = oracle(n, d, op == IntegerFastOps.DIV_MOD);
    check(label + "-runs", pair(f, bounded, op, a, b), "pair division declined");
    check(label + "-q", decode((Con) f.r[0]).equals(want[0]), "q=" + decode((Con) f.r[0]));
    check(label + "-r", decode((Con) f.r[1]).equals(want[1]), "r=" + decode((Con) f.r[1]));
  }

  private static void expectDecline(String label, int op, Object a, Object b) {
    Fiber f = fiber();
    Object s0 = new Object();
    Object s1 = new Object();
    f.r[0] = s0;
    f.r[1] = s1;
    long allocBefore = AllocationCounterOps.readCurrent(f);
    check(label + "-declines", !pair(f, true, op, a, b), "answered instead of declining");
    check(label + "-regs-unchanged", f.r[0] == s0 && f.r[1] == s1, "registers clobbered");
    check(label + "-alloc-unchanged", AllocationCounterOps.readCurrent(f) == allocBefore,
        "allocation counter charged");
  }

  public static void main(String[] args) {
    Con three = new Con.W1(IS, 3L);
    BigInteger two64Plus5 = BigInteger.ONE.shiftLeft(64).add(BigInteger.valueOf(5));
    // REGRESSION: padded dividend declines bounded, untouched; unbounded answers it.
    long[] pad = {5L, 1L, 0L, 0L};
    Con padded = wide(pad, IP);
    expectDecline("regression-padded-dividend", IntegerFastOps.QUOT_REM, padded, three);
    check("regression-padded-unmutated", Arrays.equals(pad, new long[] {5L, 1L, 0L, 0L}),
        "backing mutated");
    if (LE) {
      ByteArray padBacking = (ByteArray) ((Con.R1) padded).r0;
      check("regression-padded-no-pin", !padBacking.isPinnedPlain(), "decline installed a Pin");
    }
    expectPair("regression-padded-unbounded", false, IntegerFastOps.QUOT_REM, padded, three,
        two64Plus5, BigInteger.valueOf(3));
    // REGRESSION: raw 1025 limbs declines before any scan or charge.
    long[] over = new long[1025];
    over[0] = 7L;
    over[1024] = 1L;
    Con overWide = wide(over, IP);
    expectDecline("regression-over-limit", IntegerFastOps.QUOT_REM, overWide, three);
    if (LE) {
      ByteArray overBacking = (ByteArray) ((Con.R1) overWide).r0;
      check("regression-over-limit-no-pin", !overBacking.isPinnedPlain(),
          "decline installed a Pin");
    }
    // REGRESSION: opposite-sign cache-primed pair -- bounded DIV_MOD declines on the
    // padded operand before the derive; unbounded DIV_MOD derives the floor pair.
    Con negPadded = wide(new long[] {5L, 1L, 0L, 0L}, IN);
    Con posWide = wide(new long[] {1L, 1L}, IP);
    BigInteger nVal = two64Plus5.negate();
    BigInteger dVal = BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE);
    expectPair("regression-cache-prime", false, IntegerFastOps.QUOT_REM, negPadded, posWide,
        nVal, dVal);
    expectDecline("regression-padded-cached-derive", IntegerFastOps.DIV_MOD, negPadded, posWide);
    expectPair("regression-padded-derive-unbounded", false, IntegerFastOps.DIV_MOD, negPadded,
        posWide, nVal, dVal);
    // POSITIVE: canonical pairs answer oracle q/r on both pair operators.
    expectPair("canonical-wide-quotrem", true, IntegerFastOps.QUOT_REM,
        wide(new long[] {37L}, IP), new Con.W1(IS, 5L), BigInteger.valueOf(37),
        BigInteger.valueOf(5));
    expectPair("canonical-negative-divmod", true, IntegerFastOps.DIV_MOD,
        wide(new long[] {37L}, IN), new Con.W1(IS, 5L), BigInteger.valueOf(-37),
        BigInteger.valueOf(5));
    expectPair("canonical-multilimb-quotrem", true, IntegerFastOps.QUOT_REM,
        wide(new long[] {5L, 1L}, IP), wide(new long[] {7L}, IP), two64Plus5,
        BigInteger.valueOf(7));
    expectPair("canonical-is-min-neg1", true, IntegerFastOps.QUOT_REM,
        new Con.W1(IS, Long.MIN_VALUE), new Con.W1(IS, -1L),
        BigInteger.ONE.shiftLeft(63).negate(), BigInteger.ONE.negate());
    // POSITIVE: 1024 raw limbs accepted on either side; smaller dividend aliases as r.
    long[] limbs1024 = new long[1024];
    limbs1024[0] = 11L;
    limbs1024[1023] = 1L;
    BigInteger boundary = BigInteger.ONE.shiftLeft(1023 * 64).add(BigInteger.valueOf(11));
    Con boundaryWide = wide(limbs1024, IP);
    expectPair("boundary-1024-dividend", true, IntegerFastOps.QUOT_REM, boundaryWide, three,
        boundary, BigInteger.valueOf(3));
    Con smallDividend = wide(new long[] {5L}, IP);
    Fiber aliasFiber = fiber();
    check("boundary-1024-divisor-runs", IntegerFastOps.evalPairBoundedToScratch(aliasFiber,
        IntegerFastOps.QUOT_REM, smallDividend, boundaryWide, IS, IP, IN), "declined");
    check("boundary-1024-alias-q", decode((Con) aliasFiber.r[0]).equals(BigInteger.ZERO),
        "q nonzero");
    check("boundary-1024-alias-r", aliasFiber.r[1] == smallDividend, "remainder not aliased");
    // POSITIVE: canonical opposite-sign cached derive answers the floor pair.
    Con negWide = wide(new long[] {5L, 1L}, IN);
    Con posWide2 = wide(new long[] {1L, 1L}, IP);
    expectPair("canonical-cache-prime", true, IntegerFastOps.QUOT_REM, negWide, posWide2,
        nVal, dVal);
    expectPair("canonical-cached-derive", true, IntegerFastOps.DIV_MOD, negWide, posWide2,
        nVal, dVal);
    // NEGATIVE: padded divisor, zero shapes, malformed carriers, bad operator.
    expectDecline("padded-divisor", IntegerFastOps.QUOT_REM, wide(new long[] {37L}, IP),
        wide(new long[] {5L, 0L, 0L}, IP));
    expectDecline("zero-divisor-is", IntegerFastOps.DIV_MOD, wide(new long[] {37L}, IP),
        new Con.W1(IS, 0L));
    expectDecline("zero-divisor-wide", IntegerFastOps.QUOT_REM, wide(new long[] {37L}, IP),
        wide(new long[] {0L, 0L}, IP));
    expectDecline("all-zero-dividend", IntegerFastOps.QUOT_REM, wide(new long[] {0L}, IP), three);
    Object[][] malformed = {
      {"ragged", new Con.R1(IP, new ByteArray(12))},
      {"foreign-payload", new Con.R1(IP, new Object())},
      {"non-con", new Object()},
      {"null-operand", null},
    };
    for (Object[] row : malformed) {
      expectDecline((String) row[0], IntegerFastOps.QUOT_REM, row[1], three);
    }
    expectDecline("unsupported-operator", 99, wide(new long[] {37L}, IP), new Con.W1(IS, 5L));
    System.out.println("integer-pair-bounded ok (" + passed + " checks)");
  }
}
