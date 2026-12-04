// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * B2 P0 lane triad for bignum arith/show: cold-leg outlining for C2 inline
 * budgets (see Note [Cold-leg outlining for C2 inline budgets] in {@link
 * BigNatOps}), the single-shared-IS/IS pair leg in {@link IntegerFastOps},
 * and the single-guard operand snapshot across {@link
 * BigNatFastArithShow#deriveFloorFromTrunc} (see Note [Single-guard div/mod
 * operand snapshot]).
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_bignum_arith_b2_triad.py}):
 *
 * <ul>
 * <li>regression (fail pre-fix): the source pins for the outlined slow legs
 * ({@code unwrapSlow}, {@code boxISMiss}, {@code boxISInit}, {@code
 * chargeConSlow}, {@code packCopy}, {@code effLenSlow}, {@code
 * probeValidEffWide}, {@code magLimbOfValidWide}), the unsigned boxIS range
 * fold, the retired inline IS/IS pair copy, and the {@code snapshotView}
 * reads inside {@code deriveFloorFromTrunc}; the {@code Note [Cold-leg
 * outlining for C2 inline budgets]} anchor; plus the live {@code
 * b2-} legs below.</li>
 * <li>positive (+): BigInteger-oracle differentials for every touched fast
 * path (unwrap/boxIS/pack/effLen/probe/magLimb/div-short/pair/gcd/show),
 * the full 32-round 4096-bit arith-kernel residue loop, the 4096-bit show
 * digit folds, the 2000-pair divmod law sweep, and kernel-driven exact
 * Bernoulli fractions; all pass under {@code -Xverify:all} with default
 * flags and with {@code allowUserFfi}.</li>
 * <li>negative (-): division-by-zero, malformed tags/zero-magnitude/ragged
 * backings, null operands, and decline shapes refuse fail-closed with
 * registers untouched; unequal-pair flooring without a cached quotRem
 * falls back exactly.</li>
 * </ul>
 *
 * <p>100% general (INV-QUAL-006): every leg keys only on constructor shape,
 * signs, and measured limb counts, never on benchmark names, symbols,
 * widths, or values. Widths below sweep general limb counts (1..70) plus
 * 64-bit boundary magnitudes, never benchmark-shaped constants.
 */
public final class BignumArithB2Check {
  private BignumArithB2Check() {}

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
    return new Fiber(100000, 100000, false);
  }

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b2-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("BignumArithB2Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("BignumArithB2Check: thunk info read");
    }
  }

  private static Thunk unevaluatedThunk() {
    return new Thunk(new NeverRun().entry());
  }

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 62) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check("b2-decode-evaluated", c != null);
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
    throw new AssertionError("BignumArithB2Check: undecodable con");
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

  /** Fast-path unwrapping: direct Cons, null, foreign objects, thunks. */
  private static void fastUnwrap() {
    Object is = new Con.W1(INFO_IS, 42L);
    check("b2-unwrap-direct", BigNatOps.unwrapEvaluatedCon(is) == is);
    Object ip = conInteger(BigInteger.TWO.pow(70));
    check("b2-unwrap-direct-wide", BigNatOps.unwrapEvaluatedCon(ip) == ip);
    check("b2-unwrap-null", BigNatOps.unwrapEvaluatedCon(null) == null);
    check("b2-unwrap-foreign", BigNatOps.unwrapEvaluatedCon("not-a-con") == null);
    // Unevaluated thunks decline (the slow leg traverses INDIRECTION chains
    // but never forces); the NeverRun body proves no forcing happened.
    check("b2-unwrap-thunk-decline",
        BigNatOps.unwrapEvaluatedCon(unevaluatedThunk()) == null);
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    check("b2-unwrap-thunk-add-decline",
        !BigNatOps.integerAdd(f, unevaluatedThunk(), is, INFO_IS, INFO_IP, INFO_IN));
    check("b2-unwrap-thunk-regs", f.r[0] == SENTINEL_R);
    ok("b2-unwrap-fast");
  }

  /** boxIS edges: INTLIKE window, identity sharing, misses, null info. */
  private static void boxISES() {
    Fiber f = fiber();
    long[] edges = {
        Long.MIN_VALUE, Long.MIN_VALUE + 1, -129L, -128L, -127L, -1L, 0L, 1L,
        254L, 255L, 256L, 257L, Long.MAX_VALUE - 1, Long.MAX_VALUE
    };
    for (long x : edges) {
      Con c = BigNatOps.boxIS(f, x, INFO_IS);
      check("b2-boxis-value-" + x,
          c instanceof Con.W1 w && w.w0 == x && c.info == INFO_IS);
    }
    // Shared-box identity inside the window; fresh boxes outside.
    Con a = BigNatOps.boxIS(f, 7L, INFO_IS);
    Con b = BigNatOps.boxIS(f, 7L, INFO_IS);
    check("b2-boxis-shared", a == b);
    Con lo = BigNatOps.boxIS(f, -128L, INFO_IS);
    check("b2-boxis-shared-lo", lo == BigNatOps.boxIS(f, -128L, INFO_IS));
    Con hi = BigNatOps.boxIS(f, 255L, INFO_IS);
    check("b2-boxis-shared-hi", hi == BigNatOps.boxIS(f, 255L, INFO_IS));
    Con m1 = BigNatOps.boxIS(f, 256L, INFO_IS);
    Con m2 = BigNatOps.boxIS(f, 256L, INFO_IS);
    check("b2-boxis-miss-fresh", m1 != m2
        && m1 instanceof Con.W1 w1 && w1.w0 == 256L
        && m2 instanceof Con.W1 w2 && w2.w0 == 256L);
    Con n1 = BigNatOps.boxIS(f, -129L, INFO_IS);
    check("b2-boxis-miss-neg", n1 instanceof Con.W1 w && w.w0 == -129L && n1 != a);
    Con min = BigNatOps.boxIS(f, Long.MIN_VALUE, INFO_IS);
    check("b2-boxis-min", min instanceof Con.W1 w && w.w0 == Long.MIN_VALUE);
    // Null info still boxes a fresh W1 (the miss leg, never the cache).
    Con u = BigNatOps.boxIS(f, 3L, null);
    check("b2-boxis-null-info", u instanceof Con.W1 w && w.w0 == 3L);
    ok("b2-boxis-edges");
  }

  /** pack trims high zeros, keeps zero empty, wraps exact sizes. */
  private static void packShapes() {
    ByteArray z = BigNatOps.pack(new long[] {0L, 0L, 0L}, 3);
    check("b2-pack-zero", z.length() == 0);
    ByteArray e = BigNatOps.pack(new long[0], 0);
    check("b2-pack-empty", e.length() == 0);
    ByteArray t = BigNatOps.pack(new long[] {5L, 0L, 0L}, 3);
    check("b2-pack-trim", t.length() == 8 && t.readInt64(0) == 5L);
    long[] exact = new long[] {1L, 2L, 3L | Long.MIN_VALUE};
    ByteArray w = BigNatOps.pack(exact, 3);
    check("b2-pack-exact", w.length() == 24 && w.readInt64(16) == exact[2]);
    // Ragged (shorter-than-backing) inputs trim then copy.
    ByteArray r = BigNatOps.pack(new long[] {7L, 9L, 0L, 0L}, 2);
    check("b2-pack-ragged", r.length() == 16 && r.readInt64(8) == 9L);
    ok("b2-pack-shapes");
  }

  /** Probe/eff/magLimb differentials across W1/R1/zero/malformed shapes. */
  private static void probeShapes() {
    long[] magVals = {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL};
    for (long x : magVals) {
      Object c = new Con.W1(INFO_IS, x);
      Con pc = BigNatOps.unwrapEvaluatedCon(c);
      check("b2-probe-w1-valid-" + x, pc == c);
    }
    BigInteger[] wides = {
        BigInteger.ONE, BigInteger.TWO.pow(63), BigInteger.TWO.pow(64),
        BigInteger.TWO.pow(64).add(BigInteger.ONE),
        patterned(3, 6), patterned(5, 33), patterned(7, 64)
    };
    for (BigInteger v : wides) {
      for (BigInteger sv : new BigInteger[] {v, v.negate()}) {
        if (sv.signum() == 0) {
          continue;
        }
        Object c = conInteger(sv);
        Con pc = BigNatOps.unwrapEvaluatedCon(c);
        check("b2-probe-wide-valid", pc == c);
        Fiber f = fiber();
        f.r[0] = SENTINEL_R;
        // add(x, 0) exercises probeValidEff + magLimbOfValid on both legs.
        Object zero = new Con.W1(INFO_IS, 0L);
        check("b2-probe-addzero-" + sv.bitLength(),
            BigNatOps.integerAdd(f, c, zero, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(sv));
      }
    }
    // Trailing-zero backings are tolerated (canonicalized downstream).
    long[] ragged = new long[] {5L, 0L};
    Object trailingZero = new Con.R1(INFO_IP, ByteArray.wrapWords(ragged, 16));
    Fiber ft = fiber();
    check("b2-probe-ragged-tolerated",
        BigNatOps.integerAdd(ft, trailingZero, new Con.W1(INFO_IS, 1L),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(ft.r[0]).equals(BigInteger.valueOf(6)));
    // Malformed shapes decline every entry with registers untouched.
    Object zeroMag = new Con.R1(INFO_IP, new ByteArray(0));
    Object badTag = new Con.W1(Info.constructor("XX", 9, new byte[] {Abi.REP_INT}), 4L);
    for (Object bad : new Object[] {zeroMag, badTag, null, "foreign"}) {
      Fiber f = fiber();
      f.r[0] = SENTINEL_R;
      check("b2-probe-malformed-add",
          !BigNatOps.integerAdd(f, bad, new Con.W1(INFO_IS, 1L), INFO_IS, INFO_IP, INFO_IN));
      check("b2-probe-malformed-regs", f.r[0] == SENTINEL_R);
    }
    ok("b2-probe-shapes");
  }

  /** Exhaustive IS/IS pair matrix over both pair ops plus all four singles. */
  private static void pairSingleWordShare() {
    long[] vals = {
        Long.MIN_VALUE, Long.MIN_VALUE + 1, -1L << 63, -(1L << 40), -257L, -256L,
        -129L, -128L, -2L, -1L, 0L, 1L, 2L, 127L, 128L, 255L, 256L, 257L,
        (1L << 40), (1L << 62), (1L << 62) + 1, Long.MAX_VALUE - 1, Long.MAX_VALUE
    };
    for (long x : vals) {
      for (long y : vals) {
        BigInteger bx = BigInteger.valueOf(x);
        BigInteger by = BigInteger.valueOf(y);
        Object cx = new Con.W1(INFO_IS, x);
        Object cy = new Con.W1(INFO_IS, y);
        if (y == 0L) {
          Fiber f = fiber();
          f.r[0] = SENTINEL_R;
          f.r[1] = SENTINEL_R2;
          check("b2-pair-divzero-" + x,
              !IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM, cx, cy,
                  INFO_IS, INFO_IP, INFO_IN));
          check("b2-pair-divzero-regs-" + x, f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
          Fiber g = fiber();
          g.r[0] = SENTINEL_R;
          g.r[1] = SENTINEL_R2;
          check("b2-pair-divzero-floor-" + x,
              !IntegerFastOps.evalPairToScratch(g, IntegerFastOps.DIV_MOD, cx, cy,
                  INFO_IS, INFO_IP, INFO_IN));
          check("b2-pair-divzero-floor-regs-" + x,
              g.r[0] == SENTINEL_R && g.r[1] == SENTINEL_R2);
          continue;
        }
        BigInteger[] tq = bx.divideAndRemainder(by);
        BigInteger fq = tq[0];
        BigInteger fr = tq[1];
        if (!fr.equals(BigInteger.ZERO)
            && ((fr.signum() < 0) != (by.signum() < 0))) {
          fq = fq.subtract(BigInteger.ONE);
          fr = fr.add(by);
        }
        Fiber fq1 = fiber();
        check("b2-pair-trunc-" + x + "-" + y,
            IntegerFastOps.evalPairToScratch(fq1, IntegerFastOps.QUOT_REM, cx, cy,
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fq1.r[0]).equals(tq[0])
                && decodeInteger(fq1.r[1]).equals(tq[1]));
        // Same objects: DIV_MOD derives from the cached QUOT_REM above.
        Fiber fq2 = fiber();
        check("b2-pair-derive-" + x + "-" + y,
            IntegerFastOps.evalPairToScratch(fq2, IntegerFastOps.DIV_MOD, cx, cy,
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fq2.r[0]).equals(fq)
                && decodeInteger(fq2.r[1]).equals(fr));
        // Fresh objects: no cached pair, so DIV_MOD takes the shared
        // single-word leg directly (covers the retired-copy replacement).
        Object dx = new Con.W1(INFO_IS, x);
        Object dy = new Con.W1(INFO_IS, y);
        Fiber fq3 = fiber();
        check("b2-pair-floor-direct-" + x + "-" + y,
            IntegerFastOps.evalPairToScratch(fq3, IntegerFastOps.DIV_MOD, dx, dy,
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fq3.r[0]).equals(fq)
                && decodeInteger(fq3.r[1]).equals(fr));
        // Singles agree too.
        Fiber f1 = fiber();
        check("b2-single-quot-" + x + "-" + y,
            IntegerFastOps.evalBinaryOrNull(f1, IntegerFastOps.QUOT, cx, cy,
                INFO_IS, INFO_IP, INFO_IN) != null
                && decodeInteger(
                    IntegerFastOps.evalBinaryOrNull(f1, IntegerFastOps.QUOT, cx, cy,
                        INFO_IS, INFO_IP, INFO_IN)).equals(tq[0]));
        Fiber f2 = fiber();
        Con rem = IntegerFastOps.evalBinaryOrNull(f2, IntegerFastOps.REM, cx, cy,
            INFO_IS, INFO_IP, INFO_IN);
        check("b2-single-rem-" + x + "-" + y,
            rem != null && decodeInteger(rem).equals(tq[1]));
        Fiber f3 = fiber();
        Con div = IntegerFastOps.evalBinaryOrNull(f3, IntegerFastOps.DIV, cx, cy,
            INFO_IS, INFO_IP, INFO_IN);
        check("b2-single-div-" + x + "-" + y,
            div != null && decodeInteger(div).equals(fq));
        Fiber f4 = fiber();
        Con mod = IntegerFastOps.evalBinaryOrNull(f4, IntegerFastOps.MOD, cx, cy,
            INFO_IS, INFO_IP, INFO_IN);
        check("b2-single-mod-" + x + "-" + y,
            mod != null && decodeInteger(mod).equals(fr));
      }
    }
    ok("b2-pair-divzero-all");
    ok("b2-pair-singleword-share");
  }

  /** Wide flooring derivation across general widths and sign mixes. */
  private static void deriveFloorWide() {
    int[] widths = {1, 2, 3, 4, 5, 6, 7, 8, 12, 16, 24, 31, 32, 33, 48, 64, 70};
    for (int w : widths) {
      BigInteger a = patterned(11, w);
      BigInteger b = patterned(29, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {a, a.negate(), a.add(BigInteger.ONE)}) {
        for (BigInteger y : new BigInteger[] {b, b.negate()}) {
          BigInteger[] tq = x.divideAndRemainder(y);
          BigInteger fq = tq[0];
          BigInteger fr = tq[1];
          if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (y.signum() < 0))) {
            fq = fq.subtract(BigInteger.ONE);
            fr = fr.add(y);
          }
          Object cx = conInteger(x);
          Object cy = conInteger(y);
          Fiber f1 = fiber();
          check("b2-wide-quotrem-" + w,
              BigNatOps.integerQuotRem(f1, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f1.r[0]).equals(tq[0])
                  && decodeInteger(f1.r[1]).equals(tq[1]));
          // Same objects: DIV_MOD derives from the cached truncating pair
          // through deriveFloorFromTrunc (covers the snapshot edit).
          Fiber f2 = fiber();
          check("b2-wide-divmod-" + w,
              BigNatOps.integerDivMod(f2, cx, cy, INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f2.r[0]).equals(fq)
                  && decodeInteger(f2.r[1]).equals(fr));
          // Fresh objects: the full Knuth/singleton chain agrees too.
          Fiber f3 = fiber();
          check("b2-wide-divmod-fresh-" + w,
              BigNatOps.integerDivMod(f3, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f3.r[0]).equals(fq)
                  && decodeInteger(f3.r[1]).equals(fr));
        }
      }
    }
    // Direct unit coverage of deriveFloorFromTrunc on a 64-limb shape with
    // differing signs and a nonzero remainder (the snapshot path).
    BigInteger ba = patterned(41, 64);
    BigInteger bb = patterned(43, 64);
    BigInteger[] tq = ba.divideAndRemainder(bb);
    Con ca = (Con) conInteger(ba);
    Con cb = (Con) conInteger(bb.negate());
    Fiber f = fiber();
    check("b2-derive-direct-setup",
        BigNatOps.integerQuotRem(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
    Con q = (Con) f.r[0];
    Con r = (Con) f.r[1];
    // Truncation takes the dividend's sign: ba/(-bb) = (-Q, +R).
    check("b2-derive-direct-setup-values",
        decodeInteger(q).equals(tq[0].negate()) && decodeInteger(r).equals(tq[1]));
    UnboxedRet.RetRR adj =
        BigNatFastArithShow.deriveFloorFromTrunc(ca, cb, q, r, INFO_IS, INFO_IP, INFO_IN);
    BigInteger ef = tq[0].negate();
    BigInteger er = tq[1];
    if (!er.equals(BigInteger.ZERO)) {
      ef = ef.subtract(BigInteger.ONE);
      er = er.subtract(bb);
    }
    check("b2-derive-direct",
        adj != null && decodeInteger(adj.r0).equals(ef) && decodeInteger(adj.r1).equals(er));
    // Exact division derives to the alias pair (no adjustment needed).
    BigInteger exact = bb.multiply(BigInteger.valueOf(-7));
    Con ce = (Con) conInteger(exact);
    Fiber f2 = fiber();
    check("b2-derive-exact-setup",
        BigNatOps.integerQuotRem(f2, ce, cb, INFO_IS, INFO_IP, INFO_IN));
    UnboxedRet.RetRR adj2 = BigNatFastArithShow.deriveFloorFromTrunc(
        ce, cb, (Con) f2.r[0], (Con) f2.r[1], INFO_IS, INFO_IP, INFO_IN);
    check("b2-derive-exact",
        adj2 != null && decodeInteger(adj2.r0).equals(BigInteger.valueOf(7))
            && decodeInteger(adj2.r1).equals(BigInteger.ZERO));
    ok("b2-derive-floor-wide");
  }

  /** Exact unbounded limb, mirroring the benchmark's Haskell formula. */
  private static BigInteger exactLimb(int seed, int r) {
    return BigInteger.valueOf(Math.abs((long) seed) + 1)
        .multiply(BigInteger.valueOf(6364136223846793005L))
        .add(BigInteger.valueOf((long) r).multiply(BigInteger.valueOf(1442695040888963407L)))
        .add(new BigInteger("9E3779B97F4A7C15", 16));
  }

  /** The exact bignum-arith-show arith kernel, driven through the kernels. */
  private static BigInteger arithKernel(int bits, int rounds, int seed) {
    BigInteger modulus = BigInteger.TWO.pow(bits).subtract(BigInteger.valueOf(159));
    Object cmod = conInteger(modulus);
    BigInteger eAcc = BigInteger.ZERO;
    Object cacc = new Con.W1(INFO_IS, 0L);
    for (int r = 0; r < rounds; r++) {
      BigInteger ox = exactLimb(seed, r).mod(modulus);
      BigInteger oy = exactLimb(seed + 104729, r + 1).mod(modulus);
      Object cx = conInteger(ox);
      Object cy = conInteger(oy);
      Fiber fm = fiber();
      check("b2-arith-mul", BigNatOps.integerMul(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN));
      Fiber fa = fiber();
      check("b2-arith-add",
          BigNatOps.integerAdd(fa, cacc, (Con) fm.r[0], INFO_IS, INFO_IP, INFO_IN));
      Fiber fr = fiber();
      check("b2-arith-rem",
          BigNatOps.integerRem(fr, (Con) fa.r[0], cmod, INFO_IS, INFO_IP, INFO_IN));
      cacc = (Con) fr.r[0];
      // Independent unbounded oracle, same formulas as the benchmark.
      eAcc = eAcc.add(ox.multiply(oy)).mod(modulus);
      check("b2-arith-acc-" + r, decodeInteger(cacc).equals(eAcc));
    }
    return eAcc;
  }

  /** bignum-arith-show:show digit fold through the limb-direct renderer. */
  private static int showFold(int bits, int seed) {
    BigInteger v = BigInteger.TWO.pow(bits).add(BigInteger.valueOf(seed));
    long[] mag = BigNatOps.bigIntegerToLimbs(v);
    String s = BigNatOps.decimalStringFromMag(mag);
    check("b2-show-oracle-" + bits + "-" + seed, s.equals(v.toString()));
    int fold = 0;
    for (int i = 0; i < s.length(); i++) {
      fold += s.charAt(i) - '0';
    }
    return fold;
  }

  /** integer-divmod checkPair laws over deterministic pairs. */
  private static BigInteger divmodFold(int seed, int bits, int pairs) {
    BigInteger fA = BigInteger.ZERO;
    BigInteger fB = BigInteger.ZERO;
    for (int i = 0; i < pairs; i++) {
      int k = 1 + ((seed + i) % bits);
      BigInteger mag = BigInteger.TWO.pow(k);
      BigInteger range = mag.multiply(BigInteger.TWO).add(BigInteger.ONE);
      // Haskell `mod` with a positive divisor is nonnegative (BigInteger
      // mod matches; truncating remainder would differ on negatives).
      BigInteger n = BigInteger.valueOf((long) seed * 1103515245L + (long) i * 12345L)
          .mod(range).subtract(mag);
      BigInteger d = BigInteger.valueOf((long) (seed + 7) * 1103515245L + (long) (i * 3 + 1) * 12345L)
          .mod(range).subtract(mag);
      if (d.signum() == 0) {
        d = BigInteger.ONE;
      }
      Object cn = conInteger(n);
      Object cd = conInteger(d);
      BigInteger[] tq = n.divideAndRemainder(d);
      BigInteger fq = tq[0];
      BigInteger fr = tq[1];
      if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (d.signum() < 0))) {
        fq = fq.subtract(BigInteger.ONE);
        fr = fr.add(d);
      }
      Fiber f1 = fiber();
      check("b2-divmod-quotrem",
          BigNatOps.integerQuotRem(f1, cn, cd, INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(f1.r[0]).equals(tq[0])
              && decodeInteger(f1.r[1]).equals(tq[1]));
      // Reconstruction + sign/bound laws, mirroring the benchmark's checkPair.
      check("b2-divmod-recon",
          tq[0].multiply(d).add(tq[1]).equals(n)
              && (tq[1].signum() == 0 || tq[1].abs().compareTo(d.abs()) < 0));
      Fiber f2 = fiber();
      check("b2-divmod-divmod",
          BigNatOps.integerDivMod(f2, cn, cd, INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(f2.r[0]).equals(fq)
              && decodeInteger(f2.r[1]).equals(fr));
      check("b2-divmod-recon-floor",
          fq.multiply(d).add(fr).equals(n)
              && (fr.signum() == 0 || (fr.abs().compareTo(d.abs()) < 0
                  && fr.signum() == d.signum())));
      fA = fA.add(tq[0]).add(fq);
      fB = fB.add(tq[1]).add(fr);
    }
    return fA.add(fB);
  }

  /** Kernel-driven exact Rational arithmetic (bernoulli normalization). */
  private static BigInteger kmul(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b2-bernoulli-mul",
        BigNatOps.integerMul(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kadd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b2-bernoulli-add",
        BigNatOps.integerAdd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kneg(BigInteger a) {
    Fiber f = fiber();
    check("b2-bernoulli-neg",
        BigNatOps.integerNegate(f, conInteger(a), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kgcd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b2-bernoulli-gcd",
        BigNatOps.integerGcd(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    return decodeInteger(f.r[0]);
  }

  private static BigInteger kexactQuot(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b2-bernoulli-qurem",
        BigNatOps.integerQuotRem(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    BigInteger q = decodeInteger(f.r[0]);
    check("b2-bernoulli-exact", decodeInteger(f.r[1]).equals(BigInteger.ZERO));
    return q;
  }

  /** Normalized [num, den] with den > 0, gcd-reduced, via kernel ops. */
  private static BigInteger[] norm(BigInteger n, BigInteger d) {
    BigInteger g = kgcd(n.abs(), d.abs());
    BigInteger qn = kexactQuot(n, g);
    BigInteger qd = kexactQuot(d, g);
    if (qd.signum() < 0) {
      qn = kneg(qn);
      qd = kneg(qd);
    }
    return new BigInteger[] {qn, qd};
  }

  private static BigInteger kchoose(int n, int k) {
    if (k < 0 || k > n) {
      return BigInteger.ZERO;
    }
    BigInteger num = BigInteger.ONE;
    for (int i = n - k + 1; i <= n; i++) {
      num = kmul(num, BigInteger.valueOf(i));
    }
    BigInteger den = BigInteger.ONE;
    for (int i = 2; i <= k; i++) {
      den = kmul(den, BigInteger.valueOf(i));
    }
    return kexactQuot(num, den);
  }

  /** Exact Bernoulli number B_m via the textbook recurrence, kernel-driven. */
  private static BigInteger[] bernoulli(int m) {
    java.util.ArrayList<BigInteger[]> prefix = new java.util.ArrayList<>();
    prefix.add(new BigInteger[] {BigInteger.ONE, BigInteger.ONE});
    for (int n = 0; n < m; n++) {
      int n1 = n + 1;
      BigInteger sNum = BigInteger.ZERO;
      BigInteger sDen = BigInteger.ONE;
      java.util.List<BigInteger[]> rev = new java.util.ArrayList<>(prefix);
      java.util.Collections.reverse(rev);
      for (int k = 0; k <= n; k++) {
        BigInteger c = kchoose(n1 + 1, k);
        BigInteger[] bk = rev.get(k);
        // s += c * B_k
        BigInteger tNum = kmul(c, bk[0]);
        BigInteger tDen = bk[1];
        BigInteger nNum = kadd(kmul(sNum, tDen), kmul(tNum, sDen));
        BigInteger nDen = kmul(sDen, tDen);
        BigInteger[] nn = norm(nNum, nDen);
        sNum = nn[0];
        sDen = nn[1];
      }
      BigInteger[] nb = norm(kneg(sNum), sDen.multiply(BigInteger.valueOf(n1 + 1)));
      prefix.add(0, nb);
    }
    return prefix.get(0);
  }

  private static void bernoulliKernel() {
    // Primitive differentials at bernoulli-representative widths first.
    int[] widths = {8, 16, 24};
    for (int w : widths) {
      BigInteger a = patterned(51, w);
      BigInteger b = patterned(53, Math.max(1, w - 2));
      Fiber f = fiber();
      check("b2-bernoulli-prim-mul-" + w,
          BigNatOps.integerMul(f, conInteger(a), conInteger(b.negate()),
              INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(f.r[0]).equals(a.multiply(b.negate())));
      check("b2-bernoulli-prim-gcd-" + w,
          kgcd(a, b).equals(a.gcd(b)));
      BigInteger[] tq = a.divideAndRemainder(b);
      Fiber g = fiber();
      check("b2-bernoulli-prim-qr-" + w,
          BigNatOps.integerQuotRem(g, conInteger(a), conInteger(b),
              INFO_IS, INFO_IP, INFO_IN)
              && decodeInteger(g.r[0]).equals(tq[0])
              && decodeInteger(g.r[1]).equals(tq[1]));
    }
    // Exact small Bernoulli numbers through the kernel-driven recurrence.
    int[] ms = {10, 12};
    BigInteger[][] known = {
        {BigInteger.valueOf(5), BigInteger.valueOf(66)},
        {BigInteger.valueOf(-691), BigInteger.valueOf(2730)}
    };
    for (int i = 0; i < ms.length; i++) {
      BigInteger[] b = bernoulli(ms[i]);
      check("b2-bernoulli-exact-" + ms[i],
          b[0].equals(known[i][0]) && b[1].equals(known[i][1]));
      System.out.println("b2-bernoulli-fold-" + ms[i] + "="
          + b[0].abs().add(b[1].abs()));
    }
    ok("b2-bernoulli-kernel");
  }

  /** Refusals: div-by-zero, null, malformed, with registers untouched. */
  private static void refusals() {
    Object one = new Con.W1(INFO_IS, 1L);
    Object zero = new Con.W1(INFO_IS, 0L);
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    check("b2-refuse-quot-zero", !BigNatOps.integerQuot(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-quot-regs", f.r[0] == SENTINEL_R);
    check("b2-refuse-rem-zero", !BigNatOps.integerRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-div-zero", !BigNatOps.integerDiv(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-mod-zero", !BigNatOps.integerMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-qr-zero",
        !BigNatOps.integerQuotRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-dm-zero",
        !BigNatOps.integerDivMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    Con nq = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, one, zero,
        INFO_IS, INFO_IP, INFO_IN);
    check("b2-refuse-ifast-quot", nq == null && f.r[0] == SENTINEL_R);
    ok("b2-refuse-divzero-all");
    check("b2-refuse-null-add", !BigNatOps.integerAdd(f, null, one, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-null-mul", !BigNatOps.integerMul(f, one, null, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-null-qr",
        !BigNatOps.integerQuotRem(f, null, null, INFO_IS, INFO_IP, INFO_IN));
    check("b2-refuse-null-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    ok("b2-refuse-null-all");
    // |a| < |b| same shape answers q = 0 with the dividend aliased as r.
    BigInteger big = patterned(61, 6);
    Object cb = conInteger(big);
    Object cs = conInteger(BigInteger.valueOf(42));
    Fiber g = fiber();
    check("b2-decline-less",
        BigNatOps.integerQuotRem(g, cs, cb, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(g.r[0]).equals(BigInteger.ZERO)
            && g.r[1] == cs);
    // |q| >= 2 decline shapes still answer exactly via the general legs.
    BigInteger qa = big.multiply(BigInteger.valueOf(3)).add(BigInteger.ONE);
    Fiber h = fiber();
    check("b2-decline-q3",
        BigNatOps.integerQuotRem(h, conInteger(qa), cb, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(h.r[0]).equals(BigInteger.valueOf(3))
            && decodeInteger(h.r[1]).equals(BigInteger.ONE));
    // packInteger transitions: 2^63-1 IS, 2^63 IP, -2^63 IS, -2^63-1 IN.
    check("b2-packint-p63",
        BigNatOps.packInteger(fiber(), BigInteger.valueOf(Long.MAX_VALUE),
            INFO_IS, INFO_IP, INFO_IN) instanceof Con.W1);
    Object ip63 = BigNatOps.packInteger(fiber(), BigInteger.ONE.shiftLeft(63),
        INFO_IS, INFO_IP, INFO_IN);
    check("b2-packint-2p63", ip63 instanceof Con.R1
        && ((Con.R1) ip63).info == INFO_IP);
    check("b2-packint-min",
        decodeInteger(BigNatOps.packInteger(fiber(), BigInteger.valueOf(Long.MIN_VALUE),
            INFO_IS, INFO_IP, INFO_IN)).equals(BigInteger.valueOf(Long.MIN_VALUE)));
    Object in64 = BigNatOps.packInteger(fiber(),
        BigInteger.valueOf(Long.MIN_VALUE).subtract(BigInteger.ONE),
        INFO_IS, INFO_IP, INFO_IN);
    check("b2-packint-neg-overflow", in64 instanceof Con.R1
        && ((Con.R1) in64).info == INFO_IN);
    // Zero magnitude renders as "0".
    check("b2-show-zero", BigNatOps.decimalStringFromMag(new long[0]).equals("0"));
    ok("b2-refuse-malformed-all");
    ok("b2-refusals");
  }

  /** Non-standard constructor tags: the flooring derive must still adjust. */
  private static void altTagDerive() {
    Info altIS = Info.constructor("IS", 10, new byte[] {Abi.REP_WORD});
    Info altIP = Info.constructor("IP", 20, new byte[] {Abi.REP_REF});
    Info altIN = Info.constructor("IN", 30, new byte[] {Abi.REP_REF});
    java.util.function.Function<Object, BigInteger> altDecode = o -> {
      Con c = BigNatOps.unwrapEvaluatedCon(o);
      if (c instanceof Con.W1 w) {
        return BigInteger.valueOf(w.w0);
      }
      if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
        BigInteger mag = BigNatOps.toBigInteger(ba);
        if (c.info == altIP) {
          return mag;
        }
        if (c.info == altIN) {
          return mag.negate();
        }
      }
      throw new AssertionError("BignumArithB2Check: undecodable alt con");
    };
    java.util.function.Function<BigInteger, Object> altCon = v -> {
      if (v.bitLength() <= 62) {
        return new Con.W1(altIS, v.longValue());
      }
      if (v.signum() > 0) {
        return new Con.R1(altIP, BigNatOps.fromBigInteger(v));
      }
      return new Con.R1(altIN, BigNatOps.fromBigInteger(v.negate()));
    };
    BigInteger two63 = BigInteger.ONE.shiftLeft(63);
    BigInteger[][] vecs = {
        {BigInteger.valueOf(-1), two63},
        {BigInteger.valueOf(7), BigInteger.valueOf(-3)},
        {BigInteger.valueOf(-7), BigInteger.valueOf(3)},
        {two63.negate(), two63.add(BigInteger.ONE)},
        {patterned(71, 9), patterned(73, 5).negate()},
        {patterned(75, 5).negate(), patterned(77, 9)},
    };
    for (BigInteger[] ab : vecs) {
      BigInteger a = ab[0];
      BigInteger b = ab[1];
      if (b.signum() == 0) {
        continue;
      }
      BigInteger[] tq = a.divideAndRemainder(b);
      BigInteger fq = tq[0];
      BigInteger fr = tq[1];
      if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (b.signum() < 0))) {
        fq = fq.subtract(BigInteger.ONE);
        fr = fr.add(b);
      }
      Object ca = altCon.apply(a);
      Object cb = altCon.apply(b);
      // The BigNatOps entries are tag-gated by design: non-standard
      // constructors decline to STG with registers untouched.
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      f1.r[1] = SENTINEL_R2;
      check("b2-alt-quotrem-decline-" + a.bitLength(),
          !BigNatOps.integerQuotRem(f1, ca, cb, altIS, altIP, altIN)
              && f1.r[0] == SENTINEL_R && f1.r[1] == SENTINEL_R2);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      f2.r[1] = SENTINEL_R2;
      check("b2-alt-divmod-decline-" + a.bitLength(),
          !BigNatOps.integerDivMod(f2, ca, cb, altIS, altIP, altIN)
              && f2.r[0] == SENTINEL_R && f2.r[1] == SENTINEL_R2);
      Fiber fqr = fiber();
      check("b2-alt-pair-trunc-" + a.bitLength(),
          IntegerFastOps.evalPairToScratch(fqr, IntegerFastOps.QUOT_REM, ca, cb,
              altIS, altIP, altIN)
              && altDecode.apply(fqr.r[0]).equals(tq[0])
              && altDecode.apply(fqr.r[1]).equals(tq[1]));
      Fiber f3 = fiber();
      check("b2-alt-pair-divmod-" + a.bitLength(),
          IntegerFastOps.evalPairToScratch(f3, IntegerFastOps.DIV_MOD, ca, cb,
              altIS, altIP, altIN)
              && altDecode.apply(f3.r[0]).equals(fq)
              && altDecode.apply(f3.r[1]).equals(fr));
    }
    // Alt-tagged zero divisors decline on every pair entry (never crash).
    Object zIS = new Con.W1(altIS, 0L);
    Object zIP = new Con.R1(altIP, new ByteArray(0));
    Object one7 = new Con.W1(altIS, 7L);
    Object wideA = altCon.apply(patterned(79, 3));
    for (Object aa : new Object[] {one7, wideA}) {
      for (Object zz : new Object[] {zIS, zIP}) {
        for (int pop : new int[] {IntegerFastOps.QUOT_REM, IntegerFastOps.DIV_MOD}) {
          Fiber fz = fiber();
          fz.r[0] = SENTINEL_R;
          fz.r[1] = SENTINEL_R2;
          check("b2-alt-pair-divzero-" + pop,
              !IntegerFastOps.evalPairToScratch(fz, pop, aa, zz, altIS, altIP, altIN)
                  && fz.r[0] == SENTINEL_R && fz.r[1] == SENTINEL_R2);
        }
      }
    }
    ok("b2-alt-tag-derive");
  }

  public static void main(String[] args) {
    fastUnwrap();
    boxISES();
    packShapes();
    probeShapes();
    pairSingleWordShare();
    deriveFloorWide();
    // Benchmark-shape end-to-end legs (values also cross-checked against
    // native GHC by tests/bench/test_perf_bignum_arith_b2_triad.py).
    for (int seed = 0; seed <= 2; seed++) {
      BigInteger residue = arithKernel(4096, 32, seed);
      System.out.println("b2-arith-residue-4096-32-" + seed + "="
          + residue.mod(BigInteger.valueOf(2147483647L)));
    }
    for (int seed = 0; seed <= 1; seed++) {
      System.out.println(
          "b2-show-fold-4096-" + seed + "=" + showFold(4096, seed));
    }
    System.out.println("b2-divmod-fold-256-2000-0=" + divmodFold(0, 256, 2000));
    bernoulliKernel();
    refusals();
    altTagDerive();
    if (failures != 0) {
      System.out.println("BignumArithB2Check: " + failures + " FAILURES");
      System.exit(1);
    }
    System.out.println("BignumArithB2Check: all checks passed");
  }
}
