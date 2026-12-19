// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Behavioral check for the deferred-loan probe in {@link IntegerFastOps}
 * {@code evalDivShort}/{@code evalDivMagShort}: limb values are fetched
 * only for the leg that decides the answer (one limb for the
 * single-word leg, limb counts for unequal magnitudes, a loan only for
 * an equal-length compare), never two up-front magnitude copies.
 *
 * <p>INV-QUAL-007 triad: (regression) pinned backings -- the lane whose
 * up-front {@code limbsDirect} used to pay a {@code limbsOf} copy per
 * wide operand -- with unequal effective lengths answer with exact
 * oracle values on the shortcut and fallback paths alike, alias the
 * dividend for {@code REM}/{@code MOD} when {@code |a| < |b|}, and leave
 * every backing byte-identical; (positive) pinned single-limb padded
 * backings (unsigned magnitudes at and above {@code 2^63}, including a
 * {@code Long.MIN_VALUE} dividend), pinned/unpinned equal-length
 * compares, and negative padded shapes across all four operators;
 * (negative) zero and all-zero wide divisors decline with registers
 * preserved, and a differing-sign flooring modulus with
 * {@code |a| < |b|} still answers the exact delegated value.
 */
public final class IntegerFastOpsDivLoanCheck {
  private IntegerFastOpsDivLoanCheck() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_WORD});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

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

  private static Con pinnedWide(long[] limbs, Info info) {
    ByteArray ba = new ByteArray(limbs.length << 3, true);
    for (int i = 0; i < limbs.length; i++) {
      ba.writeInt64(i << 3, limbs[i]);
    }
    return new Con.R1(info, ba);
  }

  /** Independent oracle value of a little-endian limb magnitude. */
  private static BigInteger valueOf(long[] limbs, boolean neg) {
    BigInteger v = BigInteger.ZERO;
    for (int i = limbs.length - 1; i >= 0; i--) {
      v = v.shiftLeft(64).or(BigInteger.valueOf(limbs[i]).mod(BigInteger.ONE.shiftLeft(64)));
    }
    return neg ? v.negate() : v;
  }

  private static BigInteger decode(Con c) {
    check("decode-evaluated", c != null, "null result");
    if (c.info == IS) {
      return BigInteger.valueOf(((Con.W1) c).w0);
    }
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info == IN ? mag.negate() : mag;
  }

  private static BigInteger oracle(int op, BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    if (op == IntegerFastOps.QUOT) {
      return qr[0];
    }
    if (op == IntegerFastOps.REM) {
      return qr[1];
    }
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (r.signum() != 0 && ((r.signum() < 0) != (d.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(d);
    }
    return op == IntegerFastOps.DIV ? q : r;
  }

  private static final int[] DIV_OPS = {
    IntegerFastOps.QUOT, IntegerFastOps.REM, IntegerFastOps.DIV, IntegerFastOps.MOD
  };

  private static void expectAll(String label, Object a, Object b, BigInteger n, BigInteger d) {
    for (int op : DIV_OPS) {
      Con got = IntegerFastOps.evalBinaryOrNull(fiber(), op, a, b, IS, IP, IN);
      check(label + "-op" + op, got != null && decode(got).equals(oracle(op, n, d)),
          "got=" + (got == null ? null : decode(got)) + " want=" + oracle(op, n, d));
    }
  }

  private static void checkPinnedUnmutated(String label, Con c, long[] limbs) {
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    for (int i = 0; i < limbs.length; i++) {
      check(label + "-" + i, ba.readInt64(i << 3) == limbs[i], "pinned limb " + i + " changed");
    }
  }

  public static void main(String[] args) {
    long[] a2 = {12345L, 6789L};
    long[] b5 = {999L, 5L, 77L, 31337L, 1L};
    BigInteger va2 = valueOf(a2, false);
    BigInteger vb5 = valueOf(b5, false);

    // REGRESSION: pinned unequal lengths -- counts alone decide |a|<|b|
    // (no copy needed) and |a|>|b| (fallback; entry still exact).
    Con pa = pinnedWide(a2, IP);
    Con pb = pinnedWide(b5, IP);
    expectAll("pinned-lt-2x5", pa, pb, va2, vb5);
    expectAll("pinned-lt-2x5-negdiv", pa, pinnedWide(b5, IN), va2, vb5.negate());
    expectAll("pinned-gt-5x2", pb, pa, vb5, va2);
    expectAll("pinned-gt-5x2-negnum", pinnedWide(b5, IN), pa, vb5.negate(), va2);
    check("rem-alias-lt",
        IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.REM, pa, pb, IS, IP, IN) == pa,
        "REM with |a|<|b| must alias the dividend");
    check("mod-alias-lt-samesign",
        IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.MOD, pa, pb, IS, IP, IN) == pa,
        "same-sign MOD with |a|<|b| must alias the dividend");
    checkPinnedUnmutated("pinned-a2", pa, a2);
    checkPinnedUnmutated("pinned-b5", pb, b5);

    // REGRESSION: IS against pinned multi-limb, counts decide both ways.
    Con isSmall = new Con.W1(IS, -42L);
    expectAll("is-lt-pinnedwide", isSmall, pb, BigInteger.valueOf(-42), vb5);
    expectAll("pinnedwide-gt-is", pb, new Con.W1(IS, 1000L), vb5, BigInteger.valueOf(1000));

    // POSITIVE: pinned single-limb leg over a padded backing, unsigned
    // magnitude 2^64-1 (limb pattern -1L), both operand positions.
    long[] paddedMax = new long[300];
    paddedMax[0] = -1L;
    Con pMax = pinnedWide(paddedMax, IP);
    BigInteger vmax = valueOf(new long[] {-1L}, false);
    expectAll("pinned-padded-single-dividend", pMax, new Con.W1(IS, 7L),
        vmax, BigInteger.valueOf(7));
    expectAll("pinned-padded-single-divisor", new Con.W1(IS, 123456789L), pMax,
        BigInteger.valueOf(123456789L), vmax);
    expectAll("pinned-padded-single-negdivisor", pMax, new Con.W1(IS, -9L),
        vmax, BigInteger.valueOf(-9));

    // POSITIVE: Long.MIN_VALUE (magnitude 2^63 as unsigned pattern)
    // through the pinned single-limb leg, both signs of divisor.
    Con min = new Con.W1(IS, Long.MIN_VALUE);
    expectAll("minb-by-pinned-single", min, pMax,
        BigInteger.valueOf(Long.MIN_VALUE), vmax);
    long[] paddedTwo63 = new long[64];
    paddedTwo63[0] = Long.MIN_VALUE;
    Con pTwo63 = pinnedWide(paddedTwo63, IP);
    expectAll("negminb-divisor", min, pTwo63,
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE.shiftLeft(63));
    Con quotMin = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        min, new Con.W1(IS, -1L), IS, IP, IN);
    // Integer division stays exact across the signed machine-word boundary.
    check("minb-neg1-quot-ip",
        quotMin instanceof Con.R1 && quotMin.info == IP
            && decode(quotMin).equals(BigInteger.ONE.shiftLeft(63)),
        "MIN_VALUE / -1 must box as IP 2^63");
    expectAll("minb-neg1", min, new Con.W1(IS, -1L),
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.ONE.negate());
    Con quotByOne = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.QUOT,
        min, new Con.W1(IS, 1L), IS, IP, IN);
    check("minb-pos1-quot-is",
        quotByOne instanceof Con.W1 w && w.info == IS && w.w0 == Long.MIN_VALUE,
        "MIN_VALUE / 1 must box as IS MIN_VALUE");
    checkPinnedUnmutated("pinned-max", pMax, paddedMax);

    // POSITIVE: equal-length compares (pinned/pinned, pinned/unpinned,
    // equal magnitudes, off-by-one either way), all sign mixes.
    long[] e1 = {111L, 222L, 333L};
    long[] e2 = {111L, 222L, 333L};
    long[] e3 = {110L, 222L, 333L};
    long[] e4 = {112L, 222L, 333L};
    BigInteger ve = valueOf(e1, false);
    expectAll("pinned-eq-eq", pinnedWide(e1, IP), pinnedWide(e2, IP), ve, ve);
    expectAll("pinned-eq-negdiv", pinnedWide(e1, IP), pinnedWide(e2, IN), ve, ve.negate());
    expectAll("pinned-eq-lt-by-lo", pinnedWide(e3, IP), pinnedWide(e2, IP),
        valueOf(e3, false), ve);
    expectAll("pinned-eq-gt-by-lo", pinnedWide(e4, IP), wide(e2, IP),
        valueOf(e4, false), ve);
    expectAll("unpinned-eq-eq", wide(e1, IN), wide(e2, IP), ve.negate(), ve);
    expectAll("mixed-eq-negnum", wide(e1, IN), pinnedWide(e2, IP), ve.negate(), ve);

    // Pin before publishing the operands. The live low limb reverses
    // the comparison against e1, so consulting stale words would give
    // a zero quotient and an incorrect dividend alias.
    ByteArray live = ByteArray.wrapWords(e3.clone(), e3.length << 3);
    live.pin().order(java.nio.ByteOrder.LITTLE_ENDIAN).putLong(0, e4[0]);
    try {
      Con dividend = new Con.R1(IP, live.freeze());
      Con divisor = pinnedWide(e1, IP);
      expectAll("live-gt", dividend, divisor, valueOf(e4, false), ve);
      expectAll("live-lt", divisor, dividend, ve, valueOf(e4, false));
      checkPinnedUnmutated("live-preserved", dividend, e4);
    } finally {
      live.unpin();
    }
    check("live-writeback", live.readInt64(0) == e4[0], "wrong limb after unpin");

    // POSITIVE: negative padded multi-limb shapes (count-trimmed).
    long[] negPadded = {9L, 0L, 0L, 1L, 0L, 0L};
    expectAll("pinned-neg-padded-lt", pinnedWide(negPadded, IN), pb,
        valueOf(negPadded, true), vb5);

    // NEGATIVE: zero divisors decline, registers preserved.
    Con zero = new Con.W1(IS, 0L);
    for (int op : DIV_OPS) {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(f, op, pa, zero, IS, IP, IN);
      check("zero-divisor-declines-op" + op, got == null && f.r[0] == sentinel,
          "zero divisor must decline untouched");
    }
    Con allZeroWide = pinnedWide(new long[] {0L, 0L, 0L}, IP);
    {
      Fiber f = fiber();
      Object sentinel = new Object();
      f.r[0] = sentinel;
      Con got = IntegerFastOps.evalBinaryOrNull(
          f, IntegerFastOps.DIV, pa, allZeroWide, IS, IP, IN);
      check("allzero-wide-divisor-declines", got == null && f.r[0] == sentinel,
          "all-zero wide divisor must decline untouched");
    }
    // Differing-sign flooring modulus with |a| < |b| is delegated, never
    // answered by the shortcut with a wrong sign (exact oracle above via
    // pinned-lt-2x5-negdiv covers MOD; assert the dividend is not aliased).
    Con modDiff = IntegerFastOps.evalBinaryOrNull(fiber(), IntegerFastOps.MOD,
        pa, pinnedWide(b5, IN), IS, IP, IN);
    check("mod-diffsign-not-aliased", modDiff != null && modDiff != pa,
        "differing-sign MOD must not alias a positive dividend");

    System.out.println("integer-fastops-div-loan ok (" + passed + " checks)");
  }
}
