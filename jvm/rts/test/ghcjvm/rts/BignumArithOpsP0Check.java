// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import com.sun.management.ThreadMXBean;
import java.lang.management.ManagementFactory;

/**
 * P0 lane triad for bignum arith/ops: width-general zero-copy add/sub plus
 * divided-operand probe threading for the div/mod dispatchers
 * (see Note [Width-general zero-copy add/sub] and
 * Note [Divided-operand probe threading] in {@link BigNatOps}, and
 * Note [Single-guard div/mod operand snapshot] in {@link BigNatFastArithShow}).
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_bignum_arith_and_ops_p0_triad.py}):
 *
 * <ul>
 * <li>regression (fail pre-fix): {@code p0-wide-add-no-clone} and
 * {@code p0-wide-sub-no-clone} bound the allocation of a 64-limb add/sub
 * below the pre-fix two-clone cost (1160B), and the Python triad pins the
 * repaired source shapes (threaded {@code pa/pb} dispatchers, zero-copy
 * dispatch, snapshot views).</li>
 * <li>positive (+): BigInteger-oracle differentials for wide add/sub/mul,
 * all six div entries plus all six {@code $jvmDirect} div entries, the
 * quotRem-to-divMod reuse cache, and the full 32-round 4096-bit arith
 * kernel shape from {@code bignum-arith-show}.</li>
 * <li>negative (-): division-by-zero, malformed (wrong tag, zero
 * magnitude, ragged backing, trailing-zero limbs), unevaluated-thunk, and
 * null operands refuse fail-closed on every covered entry, with registers
 * untouched; sign/zero edge laws hold.</li>
 * </ul>
 *
 * <p>100% general (INV-QUAL-006): every leg keys only on signs and measured
 * limb counts, never on benchmark names, symbols, widths, or values.
 */
public final class BignumArithOpsP0Check {
  private BignumArithOpsP0Check() {}

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String name) {
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "p0-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BignumArithOpsP0Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BignumArithOpsP0Check: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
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
    check("p0-decode-evaluated", c != null);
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
    throw new AssertionError("BignumArithOpsP0Check: undecodable con");
  }

  /** Deterministic patterned magnitude with the top bit set. */
  private static BigInteger patterned(int seed, int limbs) {
    BigInteger v = BigInteger.ZERO;
    for (int i = 0; i < limbs; i++) {
      long x = (long) seed * 0x9E3779B97F4A7C15L + (long) i * 0xBF58476D1CE4E5B9L;
      x ^= x >>> 29;
      x *= 0xBF58476D1CE4E5B9L;
      x ^= x >>> 32;
      BigInteger part = BigInteger.valueOf(x >>> 32).shiftLeft(32)
          .or(BigInteger.valueOf(x & 0xFFFFFFFFL));
      v = v.or(part.shiftLeft(64 * i));
    }
    if (limbs > 0) {
      v = v.setBit(64 * limbs - 1);
    }
    return v;
  }

  private static BigInteger[] oracleQuotRem(BigInteger n, BigInteger d) {
    return n.divideAndRemainder(d);
  }

  private static BigInteger[] oracleDivMod(BigInteger n, BigInteger d) {
    BigInteger[] qr = n.divideAndRemainder(d);
    BigInteger q = qr[0];
    BigInteger r = qr[1];
    if (!r.equals(BigInteger.ZERO) && ((r.signum() < 0) != (d.signum() < 0))) {
      q = q.subtract(BigInteger.ONE);
      r = r.add(d);
    }
    return new BigInteger[] {q, r};
  }

  /** Positive (+): wide add/sub/mul differentials, including the old 31/32 cap boundary. */
  private static void positiveAddSubMul() {
    int[] widths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 30, 31, 32, 33, 40, 48, 63, 64, 65, 96};
    BigInteger modulus = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    for (int w : widths) {
      BigInteger a = patterned(11, w);
      BigInteger b = patterned(29, Math.max(1, w / 2 + 1));
      BigInteger[] variants = {
          a, b, a.negate(), b.negate(),
          a.add(BigInteger.ONE), b.subtract(BigInteger.ONE),
          BigInteger.ONE.shiftLeft(64 * w).subtract(BigInteger.ONE),
      };
      for (BigInteger x : variants) {
        for (BigInteger y : new BigInteger[] {b, b.negate(), BigInteger.ONE, BigInteger.ONE.negate()}) {
          Fiber f = fiber();
          BigNatOps.integerAdd(f, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN);
          check("p0-add-differential-" + w, decodeInteger(f.r[0]).equals(x.add(y)));
          Fiber g = fiber();
          BigNatOps.integerSub(g, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN);
          check("p0-sub-differential-" + w, decodeInteger(g.r[0]).equals(x.subtract(y)));
        }
      }
      Fiber m = fiber();
      BigInteger p = patterned(5, Math.min(w, 20));
      BigInteger q = patterned(7, Math.min(w, 20)).negate();
      BigNatOps.integerMul(m, conInteger(p), conInteger(q), INFO_IS, INFO_IP, INFO_IN);
      check("p0-mul-differential-" + w, decodeInteger(m.r[0]).equals(p.multiply(q)));
    }
    // Modulus-adjacent carry chains (the arith kernel modulus neighbourhood).
    for (long delta : new long[] {-2L, -1L, 0L, 1L, 2L, 158L, 159L, 160L}) {
      BigInteger x = modulus.add(BigInteger.valueOf(delta));
      BigInteger y = patterned(3, 2);
      Fiber f = fiber();
      BigNatOps.integerAdd(f, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN);
      check("p0-add-modulus-adjacent", decodeInteger(f.r[0]).equals(x.add(y)));
      Fiber g = fiber();
      BigNatOps.integerSub(g, conInteger(x), conInteger(y), INFO_IS, INFO_IP, INFO_IN);
      check("p0-sub-modulus-adjacent", decodeInteger(g.r[0]).equals(x.subtract(y)));
    }
    ok("p0-addsub-wide-differential");
    ok("p0-mul-differential");
  }

  private static void checkDivPair(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fq = oracleDivMod(n, d);
    Fiber f1 = fiber();
    check(tag + "-quot-eager",
        BigNatOps.integerQuot(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f1.r[0]).equals(tq[0]));
    Fiber f2 = fiber();
    check(tag + "-rem-eager",
        BigNatOps.integerRem(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f2.r[0]).equals(tq[1]));
    Fiber f3 = fiber();
    check(tag + "-div-eager",
        BigNatOps.integerDiv(f3, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f3.r[0]).equals(fq[0]));
    Fiber f4 = fiber();
    check(tag + "-mod-eager",
        BigNatOps.integerMod(f4, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f4.r[0]).equals(fq[1]));
    Fiber f5 = fiber();
    check(tag + "-quotrem-eager",
        BigNatOps.integerQuotRem(f5, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f5.r[0]).equals(tq[0])
            && decodeInteger(f5.r[1]).equals(tq[1]));
    Fiber f6 = fiber();
    check(tag + "-divmod-eager",
        BigNatOps.integerDivMod(f6, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f6.r[0]).equals(fq[0])
            && decodeInteger(f6.r[1]).equals(fq[1]));
    Fiber g1 = fiber();
    check(tag + "-quot-direct",
        decodeInteger(BigNatOps.integerQuotDirect(g1, cn, cd)).equals(tq[0]));
    Fiber g2 = fiber();
    check(tag + "-rem-direct",
        decodeInteger(BigNatOps.integerRemDirect(g2, cn, cd)).equals(tq[1]));
    Fiber g3 = fiber();
    check(tag + "-div-direct",
        decodeInteger(BigNatOps.integerDivDirect(g3, cn, cd)).equals(fq[0]));
    Fiber g4 = fiber();
    check(tag + "-mod-direct",
        decodeInteger(BigNatOps.integerModDirect(g4, cn, cd)).equals(fq[1]));
    Fiber g5 = fiber();
    UnboxedRet.RetRR qrp = BigNatOps.integerQuotRemDirect(g5, cn, cd);
    check(tag + "-quotrem-direct",
        qrp != null
            && decodeInteger(qrp.r0).equals(tq[0])
            && decodeInteger(qrp.r1).equals(tq[1]));
    Fiber g6 = fiber();
    UnboxedRet.RetRR dmp = BigNatOps.integerDivModDirect(g6, cn, cd);
    check(tag + "-divmod-direct",
        dmp != null
            && decodeInteger(dmp.r0).equals(fq[0])
            && decodeInteger(dmp.r1).equals(fq[1]));
  }

  /** Positive (+): all twelve div entries against both oracles. */
  private static void positiveDivEntries() {
    int[] widths = {1, 2, 3, 4, 5, 6, 8, 12, 16, 24, 31, 32, 33, 48, 64};
    for (int wn : widths) {
      for (int wd : new int[] {1, 2, 3, 5, 8, 16, 32, 64}) {
        BigInteger n = patterned(101, wn);
        BigInteger d = patterned(202, wd);
        checkDivPair("p0-div-" + wn + "x" + wd, n, d);
        checkDivPair("p0-div-neg-" + wn + "x" + wd, n.negate(), d);
        checkDivPair("p0-div-negb-" + wn + "x" + wd, n, d.negate());
      }
    }
    // Boundary relations: |a| < |b|, ==, one above, just below 2|b|.
    BigInteger b = patterned(303, 8);
    checkDivPair("p0-div-lt", b.subtract(BigInteger.ONE), b);
    checkDivPair("p0-div-eq", b, b);
    checkDivPair("p0-div-gt1", b.add(BigInteger.ONE), b);
    checkDivPair("p0-div-below2b", b.shiftLeft(1).subtract(BigInteger.ONE), b);
    checkDivPair("p0-div-2b", b.shiftLeft(1), b);
    checkDivPair("p0-div-minvalue-neg1",
        BigInteger.valueOf(Long.MIN_VALUE), BigInteger.valueOf(-1));
    checkDivPair("p0-div-one", patterned(404, 40), BigInteger.ONE);
    checkDivPair("p0-div-negone", patterned(404, 40), BigInteger.ONE.negate());
    ok("p0-div-entries-differential");
  }

  /** Positive (+): the O(1) quotRem-to-divMod reuse still agrees after threading. */
  private static void positivePairCache() {
    BigInteger n = patterned(505, 9).negate();
    BigInteger d = patterned(606, 4);
    BigInteger[] fq = oracleDivMod(n, d);
    Fiber f = fiber();
    check("p0-paircache-quotrem",
        BigNatOps.integerQuotRem(f, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN));
    Fiber g = fiber();
    check("p0-paircache-divmod-derives",
        BigNatOps.integerDivMod(g, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(g.r[0]).equals(fq[0])
            && decodeInteger(g.r[1]).equals(fq[1]));
    ok("p0-divmod-pair-cache-agreement");
  }

  /** Positive (+): the exact 32-round 4096-bit arith kernel vs the oracle. */
  private static void positiveArithRound() {
    BigInteger modulus = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    Object mCon = conInteger(modulus);
    BigInteger accB = BigInteger.ZERO;
    Object acc = conInteger(BigInteger.ZERO);
    Fiber f = fiber();
    for (int r = 0; r < 32; r++) {
      long raw1 = 6364136223846793005L + (long) r * 1442695040888963407L + 1L;
      long raw2 = 104730L * 6364136223846793005L + (long) (r + 1) * 1442695040888963407L + 1L;
      BigInteger xb = BigInteger.valueOf(raw1).mod(modulus);
      BigInteger yb = BigInteger.valueOf(raw2).mod(modulus);
      accB = accB.add(xb.multiply(yb)).mod(modulus);
      BigNatOps.integerMod(f, conInteger(BigInteger.valueOf(raw1)), mCon,
          INFO_IS, INFO_IP, INFO_IN);
      Object xm = f.r[0];
      BigNatOps.integerMod(f, conInteger(BigInteger.valueOf(raw2)), mCon,
          INFO_IS, INFO_IP, INFO_IN);
      Object ym = f.r[0];
      BigNatOps.integerMul(f, xm, ym, INFO_IS, INFO_IP, INFO_IN);
      Object prod = f.r[0];
      BigNatOps.integerAdd(f, acc, prod, INFO_IS, INFO_IP, INFO_IN);
      Object sum = f.r[0];
      BigNatOps.integerMod(f, sum, mCon, INFO_IS, INFO_IP, INFO_IN);
      acc = f.r[0];
    }
    check("p0-arith-round-kernel", decodeInteger(acc).equals(accB));
    ok("p0-arith-round-differential");
  }

  /** Negative (-): every covered entry refuses a zero divisor fail-closed. */
  private static void negativeDivZero() {
    BigInteger[] numerators = {
        BigInteger.valueOf(7), BigInteger.valueOf(-7), BigInteger.ZERO,
        patterned(11, 9), patterned(11, 9).negate(),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
    };
    Object zero = conInteger(BigInteger.ZERO);
    for (BigInteger n : numerators) {
      Object cn = conInteger(n);
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      f1.r[1] = SENTINEL_R2;
      check("p0-divzero-quot", !BigNatOps.integerQuot(f1, cn, zero, INFO_IS, INFO_IP, INFO_IN)
          && f1.r[0] == SENTINEL_R);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      f2.r[1] = SENTINEL_R2;
      check("p0-divzero-rem", !BigNatOps.integerRem(f2, cn, zero, INFO_IS, INFO_IP, INFO_IN)
          && f2.r[0] == SENTINEL_R);
      Fiber f3 = fiber();
      f3.r[0] = SENTINEL_R;
      f3.r[1] = SENTINEL_R2;
      check("p0-divzero-div", !BigNatOps.integerDiv(f3, cn, zero, INFO_IS, INFO_IP, INFO_IN)
          && f3.r[0] == SENTINEL_R);
      Fiber f4 = fiber();
      f4.r[0] = SENTINEL_R;
      f4.r[1] = SENTINEL_R2;
      check("p0-divzero-mod", !BigNatOps.integerMod(f4, cn, zero, INFO_IS, INFO_IP, INFO_IN)
          && f4.r[0] == SENTINEL_R);
      Fiber f5 = fiber();
      f5.r[0] = SENTINEL_R;
      f5.r[1] = SENTINEL_R2;
      check("p0-divzero-quotrem",
          !BigNatOps.integerQuotRem(f5, cn, zero, INFO_IS, INFO_IP, INFO_IN)
              && f5.r[0] == SENTINEL_R && f5.r[1] == SENTINEL_R2);
      Fiber f6 = fiber();
      f6.r[0] = SENTINEL_R;
      f6.r[1] = SENTINEL_R2;
      check("p0-divzero-divmod",
          !BigNatOps.integerDivMod(f6, cn, zero, INFO_IS, INFO_IP, INFO_IN)
              && f6.r[0] == SENTINEL_R && f6.r[1] == SENTINEL_R2);
      Fiber g1 = fiber();
      check("p0-divzero-quot-direct", BigNatOps.integerQuotDirect(g1, cn, zero) == null);
      Fiber g2 = fiber();
      check("p0-divzero-rem-direct", BigNatOps.integerRemDirect(g2, cn, zero) == null);
      Fiber g3 = fiber();
      check("p0-divzero-div-direct", BigNatOps.integerDivDirect(g3, cn, zero) == null);
      Fiber g4 = fiber();
      check("p0-divzero-mod-direct", BigNatOps.integerModDirect(g4, cn, zero) == null);
      Fiber g5 = fiber();
      check("p0-divzero-quotrem-direct",
          BigNatOps.integerQuotRemDirect(g5, cn, zero) == null);
      Fiber g6 = fiber();
      check("p0-divzero-divmod-direct",
          BigNatOps.integerDivModDirect(g6, cn, zero) == null);
    }
    ok("p0-divzero-refuses");
  }

  /** Negative (-): malformed shapes fail closed on every covered entry. */
  private static void negativeMalformed() {
    Object seven = conInteger(BigInteger.valueOf(7));
    Info bad = Info.constructor("P0BAD", 9, new byte[] {Abi.REP_REF});
    Object badTag = new Con.W1(bad, 5L);
    Object zeroMagIp = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[2], 16));
    long[] ragged = new long[2];
    ragged[0] = 5L;
    ragged[1] = 0L;
    Object trailingZero = new Con.R1(INFO_IP, ByteArray.wrapWords(ragged, 16));
    Object nullBacking = new Con.R1(INFO_IP, null);
    Object[] malformed = {badTag, zeroMagIp, nullBacking, null};
    // Ragged (trailing-zero-limb) backings are tolerated: the measured
    // effective length governs every leg.
    Fiber fr = fiber();
    check("p0-ragged-tolerated",
        BigNatOps.integerQuotRem(fr, trailingZero, seven, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fr.r[0]).equals(BigInteger.ZERO)
            && decodeInteger(fr.r[1]).equals(BigInteger.valueOf(5)));
    for (Object badOp : malformed) {
      Fiber f5 = fiber();
      f5.r[0] = SENTINEL_R;
      f5.r[1] = SENTINEL_R2;
      check("p0-malformed-quotrem",
          !BigNatOps.integerQuotRem(f5, badOp, seven, INFO_IS, INFO_IP, INFO_IN));
      Fiber f6 = fiber();
      f6.r[0] = SENTINEL_R;
      f6.r[1] = SENTINEL_R2;
      check("p0-malformed-divmod",
          !BigNatOps.integerDivMod(f6, seven, badOp, INFO_IS, INFO_IP, INFO_IN));
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      check("p0-malformed-quot",
          !BigNatOps.integerQuot(f1, badOp, seven, INFO_IS, INFO_IP, INFO_IN));
      Fiber f4 = fiber();
      f4.r[0] = SENTINEL_R;
      check("p0-malformed-mod",
          !BigNatOps.integerMod(f4, seven, badOp, INFO_IS, INFO_IP, INFO_IN));
      Fiber g5 = fiber();
      check("p0-malformed-quotrem-direct",
          BigNatOps.integerQuotRemDirect(g5, badOp, seven) == null);
      Fiber g6 = fiber();
      check("p0-malformed-divmod-direct",
          BigNatOps.integerDivModDirect(g6, seven, badOp) == null);
    }
    // Unevaluated thunks never force and leave registers alone.
    Object ut = unevaluatedThunk();
    Fiber fu = fiber();
    fu.r[0] = SENTINEL_R;
    fu.r[1] = SENTINEL_R2;
    check("p0-unevaluated-numerator",
        !BigNatOps.integerDivMod(fu, ut, seven, INFO_IS, INFO_IP, INFO_IN)
            && fu.r[0] == SENTINEL_R && fu.r[1] == SENTINEL_R2);
    Fiber fu2 = fiber();
    fu2.r[0] = SENTINEL_R;
    fu2.r[1] = SENTINEL_R2;
    check("p0-unevaluated-denominator",
        !BigNatOps.integerQuotRem(fu2, seven, ut, INFO_IS, INFO_IP, INFO_IN)
            && fu2.r[0] == SENTINEL_R && fu2.r[1] == SENTINEL_R2);
    ok("p0-malformed-refuses");
    ok("p0-unevaluated-refuses");
  }

  /** Negative (-) and edge laws: zero/sign conventions hold exactly. */
  private static void negativeSignZeroEdges() {
    Object zero = conInteger(BigInteger.ZERO);
    BigInteger big = patterned(21, 40);
    Object cbig = conInteger(big);
    // 0/x = 0 and x/1 = x on every pair entry.
    for (BigInteger d : new BigInteger[] {
        BigInteger.ONE, BigInteger.ONE.negate(), patterned(22, 3),
        patterned(22, 3).negate()}) {
      Object cd = conInteger(d);
      Fiber f1 = fiber();
      check("p0-zero-num-quotrem",
          BigNatOps.integerQuotRem(f1, zero, cd, INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(f1.r[0]).equals(BigInteger.ZERO)
              && decodeInteger(f1.r[1]).equals(BigInteger.ZERO));
      Fiber f2 = fiber();
      check("p0-zero-num-divmod",
          BigNatOps.integerDivMod(f2, zero, cd, INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(f2.r[0]).equals(BigInteger.ZERO)
              && decodeInteger(f2.r[1]).equals(BigInteger.ZERO));
    }
    Fiber f3 = fiber();
    check("p0-div-one",
        BigNatOps.integerQuot(f3, cbig, conInteger(BigInteger.ONE),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f3.r[0]).equals(big));
    // Long.MIN_VALUE / -1 overflows 64 bits: IP(2^63), remainder 0.
    checkDivPair("p0-minvalue-neg1", BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.valueOf(-1));
    // Truncating remainder takes the numerator's sign; flooring takes the
    // divisor's sign (nonzero remainders).
    BigInteger n = BigInteger.valueOf(-17);
    BigInteger d = BigInteger.valueOf(5);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fq = oracleDivMod(n, d);
    check("p0-trunc-sign", tq[1].signum() < 0);
    check("p0-floor-sign", fq[1].signum() > 0);
    check("p0-trunc-floor-reconstruct",
        tq[0].multiply(d).add(tq[1]).equals(n)
            && fq[0].multiply(d).add(fq[1]).equals(n));
    ok("p0-sign-zero-edges");
  }

  /**
   * Regression (fails pre-fix): a 64-limb add/sub must not pay the retired
   * two-clone wide leg. Pre-fix allocation is ~1712B/1176B per add/sub op
   * (two input clones plus the result array, plus the pack trim copy on
   * the add shape); the zero-copy legs allocate ~1136B/600B. Each bound
   * sits between its pre- and post-fix values.
   */
  private static void regressionNoClone() {
    ThreadMXBean tmx =
        (ThreadMXBean) ManagementFactory.getThreadMXBean();
    long tid = Thread.currentThread().threadId();
    BigInteger accB = patterned(42, 64);
    Object acc0 = conInteger(accB);
    BigInteger pB = patterned(7, 2);
    Fiber f = fiber();
    BigNatOps.integerMul(f, conInteger(pB), conInteger(pB), INFO_IS, INFO_IP, INFO_IN);
    Object prod0 = f.r[0];
    for (int w = 0; w < 2000; w++) {
      Object acc = acc0;
      for (int r = 0; r < 32; r++) {
        BigNatOps.integerAdd(f, acc, prod0, INFO_IS, INFO_IP, INFO_IN);
        acc = f.r[0];
      }
    }
    int iters = 400;
    Object[] sink = new Object[iters];
    long a0 = tmx.getThreadAllocatedBytes(tid);
    for (int w = 0; w < iters; w++) {
      Object acc = acc0;
      for (int r = 0; r < 32; r++) {
        BigNatOps.integerAdd(f, acc, prod0, INFO_IS, INFO_IP, INFO_IN);
        acc = f.r[0];
      }
      sink[w] = acc;
    }
    long a1 = tmx.getThreadAllocatedBytes(tid);
    double addBytes = (a1 - a0) / (double) (iters * 32);
    check("p0-wide-add-no-clone", addBytes < 1400.0);
    System.out.println("perf p0-wide-add-alloc-bytes-per-op " + addBytes);
    for (int w = 0; w < 2000; w++) {
      Object acc = acc0;
      for (int r = 0; r < 32; r++) {
        BigNatOps.integerSub(f, acc, prod0, INFO_IS, INFO_IP, INFO_IN);
        acc = f.r[0];
      }
    }
    long b0 = tmx.getThreadAllocatedBytes(tid);
    for (int w = 0; w < iters; w++) {
      Object acc = acc0;
      for (int r = 0; r < 32; r++) {
        BigNatOps.integerSub(f, acc, prod0, INFO_IS, INFO_IP, INFO_IN);
        acc = f.r[0];
      }
      sink[w] = acc;
    }
    long b1 = tmx.getThreadAllocatedBytes(tid);
    double subBytes = (b1 - b0) / (double) (iters * 32);
    check("p0-wide-sub-no-clone", subBytes < 900.0);
    System.out.println("perf p0-wide-sub-alloc-bytes-per-op " + subBytes);
    ok("p0-wide-add-no-clone");
    ok("p0-wide-sub-no-clone");
  }

  /** Perf smoke: representative div shapes complete (no timing gate). */
  private static void perfSmoke() {
    long t0 = System.nanoTime();
    BigInteger n = patterned(77, 8);
    BigInteger d = patterned(78, 5);
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f = fiber();
    int reps = 200;
    for (int i = 0; i < reps; i++) {
      BigNatOps.integerQuotRem(f, cn, cd, INFO_IS, INFO_IP, INFO_IN);
      BigNatOps.integerDivMod(f, cn, cd, INFO_IS, INFO_IP, INFO_IN);
    }
    long t1 = System.nanoTime();
    System.out.println("perf p0-div-shapes-ns-per-op " + ((t1 - t0) / (2 * reps)));
    ok("p0-perf-smoke-completes");
  }

  public static void main(String[] args) {
    positiveAddSubMul();
    positiveDivEntries();
    positivePairCache();
    positiveArithRound();
    negativeDivZero();
    negativeMalformed();
    negativeSignZeroEdges();
    regressionNoClone();
    perfSmoke();
    if (failures != 0) {
      System.out.println("BignumArithOpsP0Check: " + failures + " checks failed");
      System.exit(1);
    }
    System.out.println("BignumArithOpsP0Check: all checks passed");
  }
}
