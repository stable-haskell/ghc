// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * P0 lane triad for the width-general same-length direct div/mod lanes and
 * the single-guard small div lanes (See Note [Width-general same-length
 * direct div/mod] and Note [Single-guard div/mod operand snapshot] in
 * {@link BigNatFastArithShow}).
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_bignum_show_arith_p0_triad.py}):
 *
 * <ul>
 * <li>regression (fail pre-fix): wide same-length pairs ({@code 6..70}
 * limbs) answer through {@code quotRemSameLenWide} /
 * {@code divModSameLenWide} instead of declining (the pre-fix
 * {@code an > 5} decline returned {@code null}); the refactored
 * {@code quotRemTruncSmall} scalar reads stay value-identical on
 * {@code 2..5}-limb shapes.</li>
 * <li>positive (+): {@link BigInteger}-oracle differentials for truncating
 * and flooring pairs across widths {@code 1..70}, all four sign
 * combinations, exact/equal/less/inexact shapes, {@code W1}/{@code R1}
 * mixes, {@code needQ}/{@code needR} partial packing, and the
 * {@code 5}-limb same-length shape the old guard declined.</li>
 * <li>negative (-): division-by-zero, zero dividend, malformed tags,
 * {@code |a| < |b|} same-length declines, inexact {@code |q| >= 2}
 * declines, and null operands refuse fail-closed with {@code null}.</li>
 * </ul>
 *
 * <p>100% general (INV-QUAL-006): every leg keys only on probed signs and
 * effective limb counts, never on benchmark names, symbols, widths, or
 * values.
 */
public final class BigNatSameLenWideDirectCheck {
  private BigNatSameLenWideDirectCheck() {}

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_BAD = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info != null && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("BigNatSameLenWideDirectCheck: undecodable con");
  }

  /** Deterministic magnitude with exact effective limb count {@code e}. */
  private static BigInteger magEff(int seed, int e) {
    BigInteger low = BigInteger.ZERO;
    for (int i = 0; i < e - 1; i++) {
      long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0x94D049BB133111EBL;
      low = low.shiftLeft(64)
          .or(BigInteger.valueOf(x).and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
    }
    // Top limb: high bit set (exact width), low bit set (odd, no cancel).
    BigInteger top = BigInteger.ONE.shiftLeft(63).add(BigInteger.ONE);
    return top.shiftLeft(64 * (e - 1)).or(low);
  }

  private static Con conOf(BigInteger v) {
    Con c = BigNatOps.unwrapEvaluatedCon(conInteger(v));
    if (c == null) {
      throw new AssertionError("BigNatSameLenWideDirectCheck: con build failed for " + v);
    }
    return c;
  }

  /** Truncating oracle: {@link BigInteger#divideAndRemainder} semantics. */
  private static BigInteger[] oracleTrunc(BigInteger a, BigInteger b) {
    return a.divideAndRemainder(b);
  }

  /** Flooring oracle: quotient rounds toward negative infinity. */
  private static BigInteger[] oracleFloor(BigInteger a, BigInteger b) {
    BigInteger[] t = a.divideAndRemainder(b);
    if (t[1].signum() != 0 && (t[1].signum() < 0) != (b.signum() < 0)) {
      return new BigInteger[] {t[0].subtract(BigInteger.ONE), t[1].add(b)};
    }
    return t;
  }

  private static void checkTrunc(String name, BigInteger a, BigInteger b) {
    Con ca = conOf(a);
    Con cb = conOf(b);
    UnboxedRet.RetRR rr = BigNatFastArithShow.quotRemTruncSmallDirect(
        ca, cb, INFO_IS, INFO_IP, INFO_IN);
    if (rr == null || rr.r0 == null || rr.r1 == null) {
      check(name, false);
      return;
    }
    BigInteger[] want = oracleTrunc(a, b);
    check(name, decodeInteger(rr.r0).equals(want[0]) && decodeInteger(rr.r1).equals(want[1]));
  }

  private static void checkFloor(String name, BigInteger a, BigInteger b) {
    checkFloorNeed(name, a, b, true, true);
  }

  private static void checkFloorNeed(
      String name, BigInteger a, BigInteger b, boolean needQ, boolean needR) {
    Con ca = conOf(a);
    Con cb = conOf(b);
    UnboxedRet.RetRR rr = BigNatFastArithShow.divModFloorSmallDirect(
        ca, cb, INFO_IS, INFO_IP, INFO_IN, needQ, needR);
    if (rr == null) {
      check(name, false);
      return;
    }
    BigInteger[] want = oracleFloor(a, b);
    boolean okQ = !needQ ? rr.r0 == null : rr.r0 != null && decodeInteger(rr.r0).equals(want[0]);
    boolean okR = !needR ? rr.r1 == null : rr.r1 != null && decodeInteger(rr.r1).equals(want[1]);
    check(name, okQ && okR);
  }

  private static void checkDecline(String name, BigInteger a, BigInteger b) {
    Con ca = conOf(a);
    Con cb = conOf(b);
    boolean truncDeclines = BigNatFastArithShow.quotRemTruncSmallDirect(
        ca, cb, INFO_IS, INFO_IP, INFO_IN) == null;
    boolean floorDeclines = BigNatFastArithShow.divModFloorSmallDirect(
        ca, cb, INFO_IS, INFO_IP, INFO_IN, true, true) == null;
    check(name, truncDeclines && floorDeclines);
  }

  // ------------------------------------------------------------ regression

  /** Wide same-length shapes hit the new lanes (pre-fix: {@code null}). */
  private static void wideSameLenHits() {
    int[] widths = {6, 7, 8, 13, 16, 32, 64, 65, 70};
    for (int e : widths) {
      BigInteger m = magEff(31, e);
      // Exact: |a| == |b|.
      checkTrunc("p0-wide-trunc-exact-" + e, m, m);
      checkFloor("p0-wide-floor-exact-" + e, m.negate(), m);
      // Inexact |q| == 1: a = m + 1 (no top-limb overflow by construction).
      checkTrunc("p0-wide-trunc-q1-" + e, m.add(BigInteger.ONE), m);
      checkFloor("p0-wide-floor-q1-" + e, m.add(BigInteger.ONE), m.negate());
      checkFloor("p0-wide-floor-q1neg-" + e, m.negate().subtract(BigInteger.ONE), m);
    }
    // The 5-limb same-length shape the old guard declined (bn > 4).
    BigInteger m5 = magEff(17, 5);
    checkTrunc("p0-samelen5-trunc-q1", m5.add(BigInteger.ONE), m5);
    checkFloor("p0-samelen5-floor-q1", m5.add(BigInteger.ONE), m5.negate());
    check("p0-samelen5-decline-less",
        BigNatFastArithShow.quotRemTruncSmallDirect(
            conOf(m5), conOf(m5.add(BigInteger.ONE)), INFO_IS, INFO_IP, INFO_IN) == null);
  }

  // ------------------------------------------------------------ positive

  /** Oracle differentials across widths, signs, and relations. */
  private static void wideDifferentials() {
    int[] widths = {1, 2, 3, 4, 5, 6, 9, 16, 33, 64};
    int[][] signs = {{1, 1}, {1, -1}, {-1, 1}, {-1, -1}};
    for (int e : widths) {
      BigInteger m = magEff(77, e);
      BigInteger mp1 = m.add(BigInteger.ONE);
      for (int[] s : signs) {
        BigInteger sm = s[0] < 0 ? m.negate() : m;
        BigInteger tm = s[1] < 0 ? m.negate() : m;
        BigInteger smp1 = s[0] < 0 ? mp1.negate() : mp1;
        checkTrunc("p0-diff-trunc-eq-" + e + "-" + s[0] + s[1], sm, tm);
        checkFloor("p0-diff-floor-eq-" + e + "-" + s[0] + s[1], sm, tm);
        checkTrunc("p0-diff-trunc-q1-" + e + "-" + s[0] + s[1], smp1, tm);
        checkFloor("p0-diff-floor-q1-" + e + "-" + s[0] + s[1], smp1, tm);
      }
    }
    // W1/R1 mixes at effective length 1.
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    checkTrunc("p0-mix-w1-r1-trunc", two63.negate(), two63);
    checkFloor("p0-mix-w1-r1-floor", two63.negate(), two63);
    checkTrunc("p0-mix-r1-w1-trunc", two63, two63.subtract(BigInteger.ONE).negate());
    // Partial needQ/needR packing on a wide shape.
    BigInteger m = magEff(41, 24);
    checkFloorNeed("p0-need-r-only", m.add(BigInteger.ONE), m.negate(), false, true);
    checkFloorNeed("p0-need-q-only", m.add(BigInteger.ONE), m.negate(), true, false);
  }

  /** The refactored small lanes stay value-identical on 2..5-limb shapes. */
  private static void smallLaneDifferentials() {
    int[][] shapes = {{3, 1}, {4, 1}, {4, 2}, {5, 1}, {3, 2}};
    for (int[] sh : shapes) {
      BigInteger a = magEff(101, sh[0]).add(BigInteger.ONE);
      BigInteger b = magEff(103, sh[1]);
      checkTrunc("p0-small-trunc-" + sh[0] + "v" + sh[1], a, b);
      checkTrunc("p0-small-trunc-neg-" + sh[0] + "v" + sh[1], a.negate(), b);
      checkFloor("p0-small-floor-" + sh[0] + "v" + sh[1], a, b.negate());
      checkFloor("p0-small-floor-neg-" + sh[0] + "v" + sh[1], a.negate(), b.negate());
    }
    // Same-length small shapes answer with |q| == 1 through the inline lane.
    int[] sames = {2, 3, 4};
    for (int e : sames) {
      BigInteger m = magEff(113, e);
      BigInteger mp1 = m.add(BigInteger.ONE);
      checkTrunc("p0-small-trunc-eq-" + e + "v" + e, m, m);
      checkFloor("p0-small-floor-eq-" + e + "v" + e, m.negate(), m);
      checkTrunc("p0-small-trunc-q1-" + e + "v" + e, mp1, m);
      checkFloor("p0-small-floor-q1-" + e + "v" + e, mp1, m.negate());
    }
    // Both sides at most 2 limbs stay on the scalar leg (decline preserved).
    BigInteger a2 = magEff(107, 2).add(BigInteger.ONE);
    BigInteger b1 = magEff(109, 1);
    check("p0-small-decline-2v1",
        BigNatFastArithShow.quotRemTruncSmall(
            conOf(a2), conOf(b1), 2, 1) == null);
  }

  // ------------------------------------------------------------ negative

  /** Declines and refusals stay fail-closed. */
  private static void declinesAndRefusals() {
    BigInteger m = magEff(55, 24);
    BigInteger mp1 = m.add(BigInteger.ONE);
    // |a| < |b| at the same width: the caller owns the q = 0 alias leg.
    checkDecline("p0-decline-less-24", m, mp1);
    checkDecline("p0-decline-less-24-neg", m.negate(), mp1);
    // Inexact |q| >= 2 at the same width: the Knuth legs own it.
    BigInteger b = magEff(59, 16);
    BigInteger a3 = b.multiply(BigInteger.valueOf(3));
    checkDecline("p0-decline-q3-16", a3, b);
    checkDecline("p0-decline-q3-16-neg", a3.negate(), b);
    // Zero divisor / zero dividend.
    Con ca = conOf(m);
    Con zero = conOf(BigInteger.ZERO);
    check("p0-refuse-div-zero",
        BigNatFastArithShow.quotRemTruncSmallDirect(ca, zero, INFO_IS, INFO_IP, INFO_IN) == null
            && BigNatFastArithShow.divModFloorSmallDirect(
                ca, zero, INFO_IS, INFO_IP, INFO_IN, true, true) == null);
    check("p0-refuse-zero-dividend",
        BigNatFastArithShow.quotRemTruncSmallDirect(zero, ca, INFO_IS, INFO_IP, INFO_IN) == null
            && BigNatFastArithShow.divModFloorSmallDirect(
                zero, ca, INFO_IS, INFO_IP, INFO_IN, true, true) == null);
    // Null operands.
    check("p0-refuse-null",
        BigNatFastArithShow.quotRemTruncSmallDirect(null, ca, INFO_IS, INFO_IP, INFO_IN) == null
            && BigNatFastArithShow.quotRemTruncSmallDirect(ca, null, INFO_IS, INFO_IP, INFO_IN)
                == null
            && BigNatFastArithShow.divModFloorSmallDirect(
                null, ca, INFO_IS, INFO_IP, INFO_IN, true, true) == null);
    // Malformed tags (tag 9 is not IS/IP/IN).
    Con badW1 = new Con.W1(INFO_BAD, 5L);
    Con badR1 = new Con.R1(INFO_BAD, BigNatOps.fromBigInteger(BigInteger.valueOf(42)));
    check("p0-refuse-malformed",
        BigNatFastArithShow.quotRemTruncSmallDirect(badW1, ca, INFO_IS, INFO_IP, INFO_IN) == null
            && BigNatFastArithShow.quotRemTruncSmallDirect(
                badR1, ca, INFO_IS, INFO_IP, INFO_IN) == null
            && BigNatFastArithShow.divModFloorSmallDirect(
                badR1, ca, INFO_IS, INFO_IP, INFO_IN, true, true) == null);
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    wideSameLenHits();
    wideDifferentials();
    smallLaneDifferentials();
    declinesAndRefusals();
    RtsSwitchPoints.resetForTests();
    if (failures != 0) {
      System.out.println("BigNatSameLenWideDirectCheck FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("BigNatSameLenWideDirectCheck: all checks passed");
  }
}
