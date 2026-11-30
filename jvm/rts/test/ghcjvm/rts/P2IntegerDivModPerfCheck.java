// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * P2 remediation triad harness for the single-division flooring {@code divMod}
 * repair (Batch 34 Slot 1B): the compiler pair emission
 * ({@code Codegen} {@code isPair}, {@code BigNatIntrinsic}
 * {@code emitQuotRemPairSpec}) and the RTS small legs
 * ({@link BigNatOps#integerDivMod}, {@link IntegerFastOps#evalPairToScratch})
 * previously paid two hardware divisions per small {@code divMod} pair
 * ({@code Math.floorDiv} + {@code Math.floorMod}, where the latter re-runs
 * the former's division); they now divide once ({@code ldiv}/{@code lrem})
 * plus an O(1) truncating-to-flooring correction.
 *
 * <p>Every leg differentials against a {@link BigInteger} oracle with general
 * inputs (no benchmark values): exhaustive small grids, boundary magnitudes,
 * deterministic multi-limb shapes, both evaluation orders around the
 * quotRem/divMod reuse cache, and fail-closed refusal legs.
 *
 * <p>Run: {@code java -cp <classes> ghcjvm.rts.P2IntegerDivModPerfCheck}.
 * Prints {@code ok <leg>} lines; any failure throws.
 */
public final class P2IntegerDivModPerfCheck {
  private P2IntegerDivModPerfCheck() {}

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static void check(String name, boolean cond) {
    if (!cond) {
      throw new AssertionError("P2IntegerDivModPerfCheck: " + name);
    }
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "p2-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("P2IntegerDivModPerfCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("P2IntegerDivModPerfCheck: thunk info read");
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
    check("decode-evaluated", c != null);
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
    throw new AssertionError("P2IntegerDivModPerfCheck: undecodable con");
  }

  /** Truncating oracle pair. */
  private static BigInteger[] oracleQuotRem(BigInteger n, BigInteger d) {
    return n.divideAndRemainder(d);
  }

  /** Flooring oracle pair derived from the truncating one (single division). */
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

  private static void checkPairLegs(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    BigInteger[] tq = oracleQuotRem(n, d);
    BigInteger[] fl = oracleDivMod(n, d);
    // BigNatOps direct entries.
    Fiber f1 = fiber();
    check(tag + "-quotrem-runs", BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-quotrem-q", decodeInteger(f1.r[0]).equals(tq[0]));
    check(tag + "-quotrem-r", decodeInteger(f1.r[1]).equals(tq[1]));
    Fiber f2 = fiber();
    check(tag + "-divmod-runs", BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-divmod-q", decodeInteger(f2.r[0]).equals(fl[0]));
    check(tag + "-divmod-r", decodeInteger(f2.r[1]).equals(fl[1]));
    // IntegerFastOps scratch pair entries (both orders around the reuse cache).
    Fiber f3 = fiber();
    check(tag + "-scratch-quotrem",
        IntegerFastOps.evalPairToScratch(f3, IntegerFastOps.QUOT_REM, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-scratch-quotrem-q", decodeInteger(f3.r[0]).equals(tq[0]));
    check(tag + "-scratch-quotrem-r", decodeInteger(f3.r[1]).equals(tq[1]));
    Fiber f4 = fiber();
    check(tag + "-scratch-divmod-after-quotrem",
        IntegerFastOps.evalPairToScratch(f4, IntegerFastOps.DIV_MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-scratch-divmod-q", decodeInteger(f4.r[0]).equals(fl[0]));
    check(tag + "-scratch-divmod-r", decodeInteger(f4.r[1]).equals(fl[1]));
    Fiber f5 = fiber();
    check(tag + "-scratch-divmod-alone",
        IntegerFastOps.evalPairToScratch(f5, IntegerFastOps.DIV_MOD, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-scratch-divmod-alone-q", decodeInteger(f5.r[0]).equals(fl[0]));
    check(tag + "-scratch-divmod-alone-r", decodeInteger(f5.r[1]).equals(fl[1]));
    // Single ops.
    Fiber f6 = fiber();
    check(tag + "-quot-runs", BigNatOps.integerQuot(f6, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-quot", decodeInteger(f6.r[0]).equals(tq[0]));
    Fiber f7 = fiber();
    check(tag + "-rem-runs", BigNatOps.integerRem(f7, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-rem", decodeInteger(f7.r[0]).equals(tq[1]));
    Fiber f8 = fiber();
    check(tag + "-div-runs", BigNatOps.integerDiv(f8, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-div", decodeInteger(f8.r[0]).equals(fl[0]));
    Fiber f9 = fiber();
    check(tag + "-mod-runs", BigNatOps.integerMod(f9, cn, cd, INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-mod", decodeInteger(f9.r[0]).equals(fl[1]));
    // Reconstruction and sign/bound laws (the benchmark's own oracle laws).
    check(tag + "-quotrem-reconstruct",
        tq[0].multiply(d).add(tq[1]).equals(n));
    check(tag + "-divmod-reconstruct",
        fl[0].multiply(d).add(fl[1]).equals(n));
    check(tag + "-divmod-bound",
        fl[1].abs().compareTo(d.abs()) < 0
            && (fl[1].signum() == 0 || fl[1].signum() == d.signum()));
    check(tag + "-quotrem-bound",
        tq[1].abs().compareTo(d.abs()) < 0
            && (tq[1].signum() == 0 || tq[1].signum() == n.signum()));
  }

  /**
   * Flooring small-direct leg: fresh Cons per entry (derive cache misses),
   * differentials the pair, div, and mod entries against the BigInteger
   * oracle with reconstruction/bound/sign laws.
   */
  private static void checkFloorDirectLegs(String tag, BigInteger n, BigInteger d) {
    BigInteger[] fl = oracleDivMod(n, d);
    Fiber f1 = fiber();
    check(tag + "-divmod-alone-runs",
        BigNatOps.integerDivMod(f1, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-divmod-alone-q", decodeInteger(f1.r[0]).equals(fl[0]));
    check(tag + "-divmod-alone-r", decodeInteger(f1.r[1]).equals(fl[1]));
    Fiber f2 = fiber();
    check(tag + "-div-runs",
        BigNatOps.integerDiv(f2, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-div", decodeInteger(f2.r[0]).equals(fl[0]));
    Fiber f3 = fiber();
    check(tag + "-mod-runs",
        BigNatOps.integerMod(f3, conInteger(n), conInteger(d),
            INFO_IS, INFO_IP, INFO_IN));
    check(tag + "-mod", decodeInteger(f3.r[0]).equals(fl[1]));
    check(tag + "-divmod-reconstruct", fl[0].multiply(d).add(fl[1]).equals(n));
    check(tag + "-divmod-bound", fl[1].abs().compareTo(d.abs()) < 0
        && (fl[1].signum() == 0 || fl[1].signum() == d.signum()));
  }

  private static void expectRefusal(String tag, BigInteger n, BigInteger d) {
    Object cn = conInteger(n);
    Object cd = conInteger(d);
    Fiber f1 = fiber();
    f1.r[0] = SENTINEL_R;
    f1.r[1] = SENTINEL_R2;
    check(tag + "-quotrem-refuses",
        !BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2);
    Fiber f2 = fiber();
    f2.r[0] = SENTINEL_R;
    f2.r[1] = SENTINEL_R2;
    check(tag + "-divmod-refuses",
        !BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2);
    Fiber f3 = fiber();
    f3.r[0] = SENTINEL_R;
    f3.r[1] = SENTINEL_R2;
    check(tag + "-scratch-quotrem-refuses",
        !IntegerFastOps.evalPairToScratch(f3, IntegerFastOps.QUOT_REM, cn, cd,
            INFO_IS, INFO_IP, INFO_IN)
            && f3.r[0] == SENTINEL_R && f3.r[1] == SENTINEL_R2);
    Fiber f4 = fiber();
    f4.r[0] = SENTINEL_R;
    f4.r[1] = SENTINEL_R2;
    check(tag + "-scratch-divmod-refuses",
        !IntegerFastOps.evalPairToScratch(f4, IntegerFastOps.DIV_MOD, cn, cd,
            INFO_IS, INFO_IP, INFO_IN)
            && f4.r[0] == SENTINEL_R && f4.r[1] == SENTINEL_R2);
    Fiber f5 = fiber();
    f5.r[0] = SENTINEL_R;
    check(tag + "-quot-refuses",
        !BigNatOps.integerQuot(f5, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f5.r[0] == SENTINEL_R);
    Fiber f6 = fiber();
    f6.r[0] = SENTINEL_R;
    check(tag + "-div-refuses",
        !BigNatOps.integerDiv(f6, cn, cd, INFO_IS, INFO_IP, INFO_IN)
            && f6.r[0] == SENTINEL_R);
  }

  public static void main(String[] args) {
    // Regression: the repaired single-division flooring path, pinned by an
    // exhaustive small grid plus every boundary magnitude. The pre-fix tree
    // paid two hardware divisions per small divMod pair (Math.floorDiv +
    // Math.floorMod); these legs pin the corrected single-division legs and
    // the sign-correction arm (r != 0 with mismatched signs).
    long[] edges = {
        0L, 1L, -1L, 2L, -2L, 3L, -3L, 127L, -128L, 255L, -256L,
        0x7FFFFFFFFFFFFFFFL, 0x8000000000000000L, 0x7FFFFFFFFFFFFFFEL,
        0x8000000000000001L, 4294967295L, -4294967296L,
        1000000007L, -1000000007L, 6364136223846793005L, -6364136223846793005L
    };
    for (long x : edges) {
      for (long y : edges) {
        if (y == 0L) {
          continue;
        }
        if (x == Long.MIN_VALUE && y == -1L) {
          continue;
        }
        checkPairLegs("small", BigInteger.valueOf(x), BigInteger.valueOf(y));
      }
    }
    ok("divmod-single-div-small-differential");
    // Powers of two and their neighbours across the IS/IP boundary.
    for (int k = 1; k <= 130; k++) {
      BigInteger p = BigInteger.ONE.shiftLeft(k);
      BigInteger[] cands = {
          p, p.subtract(BigInteger.ONE), p.add(BigInteger.ONE),
          p.negate(), p.negate().add(BigInteger.ONE), p.negate().subtract(BigInteger.ONE)
      };
      for (BigInteger n : cands) {
        for (BigInteger d : cands) {
          if (d.signum() == 0) {
            continue;
          }
          if (n.equals(BigInteger.ONE.shiftLeft(63).negate())
              && d.equals(BigInteger.ONE.negate())) {
            continue;
          }
          checkPairLegs("pow2", n, d);
        }
      }
    }
    ok("divmod-single-div-pow2-boundary-differential");
    // Positive (+): deterministic multi-limb shapes (1, 2, 4, 16, 64 limbs)
    // with mixed signs through every entry, both cache orders.
    long state = 0x9E3779B97F4A7C15L;
    int[] shapes = {1, 2, 4, 16, 64};
    for (int limbs : shapes) {
      for (int i = 0; i < 24; i++) {
        BigInteger n = BigInteger.ZERO;
        BigInteger d = BigInteger.ZERO;
        for (int l = 0; l < limbs; l++) {
          state = state * 6364136223846793005L + 1442695040888963407L;
          n = n.shiftLeft(64).or(BigInteger.valueOf(state).and(
              BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
          state = state * 6364136223846793005L + 1442695040888963407L + 1L;
          d = d.shiftLeft(64).or(BigInteger.valueOf(state).and(
              BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)));
        }
        if ((i & 1) != 0) {
          n = n.negate();
        }
        if ((i & 2) != 0) {
          d = d.negate();
        }
        if (d.signum() == 0) {
          d = BigInteger.ONE;
        }
        checkPairLegs("wide" + limbs, n, d);
      }
      ok("divmod-wide-differential-" + limbs + "limb");
    }
    // MIN_VALUE / -1 overflows 64 bits: canonical IP(2^63), never a wrap.
    BigInteger min = BigInteger.ONE.shiftLeft(63).negate();
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    Object cmin = conInteger(min);
    Object cneg1 = conInteger(BigInteger.ONE.negate());
    Fiber fq = fiber();
    check("minvalue-quot-runs",
        BigNatOps.integerQuotRem(fq, cmin, cneg1, INFO_IS, INFO_IP, INFO_IN));
    check("minvalue-quot", decodeInteger(fq.r[0]).equals(two63));
    check("minvalue-rem", decodeInteger(fq.r[1]).equals(BigInteger.ZERO));
    Fiber fd = fiber();
    check("minvalue-divmod-runs",
        BigNatOps.integerDivMod(fd, cmin, cneg1, INFO_IS, INFO_IP, INFO_IN));
    check("minvalue-div", decodeInteger(fd.r[0]).equals(two63));
    check("minvalue-mod", decodeInteger(fd.r[1]).equals(BigInteger.ZERO));
    ok("divmod-minvalue-neg1-deopt");
    // Flooring small-direct differentials: the 3- and 5-limb shapes (plus
    // the 5x1 quot128 chain and the same-length opposite-sign adjust) that
    // only the divModFloorSmallDirect lane serves directly. Fresh Cons per
    // call so the derive cache misses and the new lane takes the division;
    // every case differentials the pair, div, and mod entries against the
    // BigInteger oracle with reconstruction/bound/sign laws.
    // Limb-count key: 2^100 is 2 limbs, 2^130 is 3 limbs, 2^200 is 4 limbs,
    // 2^300 is 5 limbs, 2^63 is a 1-limb IP.
    BigInteger p100 = BigInteger.ONE.shiftLeft(100);
    BigInteger p130 = BigInteger.ONE.shiftLeft(130);
    BigInteger p200 = BigInteger.ONE.shiftLeft(200);
    BigInteger p300 = BigInteger.ONE.shiftLeft(300);
    BigInteger[][] floorDirectCases = {
        // 3-limb vs 2-limb, both sign combinations.
        {p130.add(BigInteger.valueOf(12345)), p100.add(BigInteger.valueOf(7))},
        {p130.add(BigInteger.valueOf(12345)).negate(), p100.add(BigInteger.valueOf(7))},
        // 3x3 same length: single-subtract hit, same and opposite signs.
        {p130.add(BigInteger.valueOf(999)), p130.subtract(BigInteger.valueOf(3))},
        {p130.add(BigInteger.valueOf(999)).negate(), p130.subtract(BigInteger.valueOf(3))},
        // 3x3 equal magnitudes, opposite signs: exact, q = -1, m = 0.
        {p130.add(BigInteger.ONE), p130.add(BigInteger.ONE).negate()},
        // 4x1 and 5x1 chains, same and opposite signs.
        {p200.add(BigInteger.valueOf(5)), BigInteger.valueOf(1000000007L)},
        {p200.add(BigInteger.valueOf(5)).negate(), BigInteger.valueOf(1000000007L)},
        {p300.add(BigInteger.valueOf(17)), BigInteger.valueOf(999983L)},
        {p300.add(BigInteger.valueOf(17)).negate(), BigInteger.valueOf(999983L)},
        // 5x3 and 5x4: above the lane's 4-limb divider cap, so they decline
        // to the Knuth legs with the lane installed (coverage parity with
        // the truncating lane, which declines the same shapes).
        {p300.add(BigInteger.valueOf(17)), p130.add(BigInteger.valueOf(3))},
        {p300.add(BigInteger.valueOf(17)).negate(), p200.add(BigInteger.valueOf(9))},
        // 5x5: above the lane's bn <= 4 gate, so Knuth handles the adjust.
        {p300.add(BigInteger.valueOf(101)).negate(), p300.subtract(BigInteger.valueOf(7))},
        // 5x5 |n| < |d|: decline to the alias leg with the lane installed.
        {p300.subtract(BigInteger.valueOf(7)), p300.add(BigInteger.valueOf(101))},
        // 2x2 and 1-limb IP shapes through the new lane.
        {p130.add(BigInteger.valueOf(999)).negate(),
            BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(3)).negate()},
        {BigInteger.ONE.shiftLeft(63), BigInteger.valueOf(7)},
        {BigInteger.ONE.shiftLeft(63).negate(), BigInteger.valueOf(7)},
    };
    for (BigInteger[] c : floorDirectCases) {
      checkFloorDirectLegs("floordirect", c[0], c[1]);
    }
    ok("divmod-floor-direct-differential-3limb");
    ok("divmod-floor-direct-differential-5limb");
    ok("divmod-floor-direct-differential-samelen-adjust");
    // Negative (-): fail-closed refusal legs.
    expectRefusal("div-by-zero", BigInteger.valueOf(7), BigInteger.ZERO);
    expectRefusal("div-by-zero-wide",
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)), BigInteger.ZERO);
    // Unevaluated and malformed inputs never force and leave registers alone.
    Fiber fu = fiber();
    fu.r[0] = SENTINEL_R;
    fu.r[1] = SENTINEL_R2;
    Object ut = unevaluatedThunk();
    Object seven = conInteger(BigInteger.valueOf(7));
    check("unevaluated-numerator-refuses",
        !BigNatOps.integerDivMod(fu, ut, seven, INFO_IS, INFO_IP, INFO_IN)
            && fu.r[0] == SENTINEL_R && fu.r[1] == SENTINEL_R2);
    Fiber fu2 = fiber();
    fu2.r[0] = SENTINEL_R;
    fu2.r[1] = SENTINEL_R2;
    check("unevaluated-denominator-refuses",
        !BigNatOps.integerQuotRem(fu2, seven, ut, INFO_IS, INFO_IP, INFO_IN)
            && fu2.r[0] == SENTINEL_R && fu2.r[1] == SENTINEL_R2);
    Fiber fm = fiber();
    fm.r[0] = SENTINEL_R;
    fm.r[1] = SENTINEL_R2;
    check("null-inputs-refuse",
        !BigNatOps.integerDivMod(fm, null, seven, INFO_IS, INFO_IP, INFO_IN)
            && fm.r[0] == SENTINEL_R && fm.r[1] == SENTINEL_R2);
    Fiber fm2 = fiber();
    fm2.r[0] = SENTINEL_R;
    fm2.r[1] = SENTINEL_R2;
    Info bad = Info.constructor("BAD", 9, new byte[] {Abi.REP_REF});
    check("wrong-tag-refuses",
        !BigNatOps.integerQuotRem(fm2, new Con.W1(bad, 5L), seven,
            INFO_IS, INFO_IP, INFO_IN)
            && fm2.r[0] == SENTINEL_R && fm2.r[1] == SENTINEL_R2);
    ok("div-by-zero-refuses-quotrem");
    ok("div-by-zero-refuses-divmod");
    ok("unevaluated-refuses-without-forcing");
    ok("malformed-inputs-fail-closed");
    // Perf smoke: the repaired path completes a representative batch (no
    // timing gate here; the campaign owns ratios. This leg fails closed on a
    // hang or an exception in the repaired legs).
    Fiber fp = fiber();
    Object one = conInteger(BigInteger.ONE);
    Object three = conInteger(BigInteger.valueOf(3));
    for (int i = 0; i < 20000; i++) {
      if (!IntegerFastOps.evalPairToScratch(fp, IntegerFastOps.DIV_MOD, one, three,
          INFO_IS, INFO_IP, INFO_IN)) {
        throw new AssertionError("P2IntegerDivModPerfCheck: smoke divmod refused");
      }
      if (!decodeInteger(fp.r[0]).equals(BigInteger.ZERO)
          || !decodeInteger(fp.r[1]).equals(BigInteger.ONE)) {
        throw new AssertionError("P2IntegerDivModPerfCheck: smoke divmod wrong");
      }
    }
    ok("divmod-perf-smoke-completes");
    System.out.println("P2IntegerDivModPerfCheck: all checks passed");
  }
}
