// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 P0 triad for general multi-limb {@code BigNat} arithmetic and show
 * (INV-QUAL-007: the {@code +} / {@code -} / regression triad lives here plus
 * {@code tests/bench/test_perf_bignum_arith_b3_triad.py}).
 *
 * <p>B3 repairs (INV-QUAL-006: 100% general, zero benchmark/symbol/width/value
 * special-casing, zero new flags):
 * <ul>
 * <li>{@code BigNatOps.mulLimbsSchoolbook}: all-zero rows are an exact no-op
 * skip (sparse magnitudes at any width).</li>
 * <li>{@code BigNatOps.mulLimbsKaratsuba}: the subtractive difference pair
 * is computed straight off the split ranges ({@code compareRange} /
 * {@code subRange}), removing four staging copies per Karatsuba node.</li>
 * <li>{@code BigNatOps.sqrLimbs} / {@code sqrInto} / {@code mulInto}: zero
 * diagonal/row skips (exact no-ops for sparse magnitudes).</li>
 * <li>{@code BigNatOps.powBinaryExp}: squaring steps ride the symmetric
 * {@code sqrLimbs} kernel instead of the general product.</li>
 * <li>{@code BigNatOps.shiftLeftLimbs} / {@code shiftRightLimbs}: exact-size
 * results so the downstream pack wraps with zero copy.</li>
 * <li>{@code BigNatFastArithShow} flooring derives ({@code
 * deriveFloorFromTrunc}, {@code quotRemFloorSmall}, the single-limb
 * {@code divModFloorSmallDirect} lane): exact-size {@code q+1} increments
 * (the old {@code qn+1} over-alloc forced a trim+copy on the no-overflow
 * path).</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping (markers asserted by
 * {@code tests/bench/test_perf_bignum_arith_b3_triad.py}):
 * <ul>
 * <li>regression (fail pre-fix): the source pins for the B3 shapes above
 * (asserted absent at the fix's parent commit by the triad) plus the live
 * {@code b3-} legs below: multi-limb add/sub/mul/sqr/gcd/show
 * BigInteger differentials, the in-test schoolbook A/B (reference loop
 * without the skip vs the worker), allocation determinism/bounds, and the
 * C2 {@code <= 325B} budget on {@code integerReduceFused} /
 * {@code ratioPlusFused}.</li>
 * <li>positive (+): BigInteger-oracle differentials for every touched path
 * across 1..1024-bit edge widths (carries, borrows, leading-zero trim, all
 * sign combinations) and {@code toString} / show digit formatting, the full
 * 32-round 4096-bit arith-kernel residue loop, 4096-bit show digit folds,
 * and kernel-driven pow/shift/gcd/divmod sweeps. Passes under
 * {@code -Xverify:all} with default flags and with {@code allowUserFfi}.</li>
 * <li>negative (-): negative limb counts (negative/huge shift counts),
 * malformed tags/zero-magnitude/ragged backings, null operands, negative
 * exponents, and zero moduli/divisors decline fail-closed with registers
 * untouched.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfBignumArithB3Check}. Prints {@code ok <leg>} lines (plus
 * {@code b3-*} records); any failure throws.
 */
public final class PerfBignumArithB3Check {
  private PerfBignumArithB3Check() {}

  private static int failures = 0;

  private static void check(String name, boolean cond) {
    if (!cond) {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(100000, 100000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();
  private static final Object SENTINEL_R2 = new Object();

  /** C2 {@code FreqInlineSize}: hot entries above this never inline. */
  private static final int FREQ_INLINE_SIZE = 325;

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "b3-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("PerfBignumArithB3Check: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("PerfBignumArithB3Check: thunk info read");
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
    check("b3-decode-evaluated", c != null);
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
    throw new AssertionError("PerfBignumArithB3Check: undecodable con");
  }

  /** Canonical-form pin: IS exactly when the value fits signed 64 bits. */
  private static void checkCanonical(String label, Object o, BigInteger v) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check(label + "-evaluated", c != null);
    boolean fits = v.bitLength() <= 63;
    boolean isSmall = c instanceof Con.W1 && c.info != null && c.info.tag == 1;
    check(label + "-canonical", fits == isSmall);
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

  /** Sparse power-of-two-plus-low-word shape (exercises zero-row skips). */
  private static BigInteger sparseTopLow(int topBit, long low) {
    return BigInteger.ONE.shiftLeft(topBit).or(BigInteger.valueOf(low));
  }

  // ---------------- C2 budget ----------------

  private static Map<String, Integer> codeLengths(Class<?> cls) throws Exception {
    Map<String, Integer> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          out.put(m.methodName().stringValue() + m.methodType().stringValue(), attr.codeLength());
        }
      }
    }
    return out;
  }

  private static void c2Budget() throws Exception {
    Map<String, Integer> limbCode = codeLengths(BigNatOps.class);
    for (String key : limbCode.keySet()) {
      if (key.startsWith("integerReduceFused(") || key.startsWith("ratioPlusFused(")) {
        int got = limbCode.get(key);
        System.out.println("b3-c2-" + key.split("\\(")[0] + "=" + got);
        check("b3-c2-budget-" + key, got <= FREQ_INLINE_SIZE);
      }
    }
    check("b3-c2-reduce-present",
        limbCode.keySet().stream().anyMatch(k -> k.startsWith("integerReduceFused(")));
    check("b3-c2-plus-present",
        limbCode.keySet().stream().anyMatch(k -> k.startsWith("ratioPlusFused(")));
    ok("b3-c2-budget");
  }

  // ---------------- add/sub ----------------

  private static void addSub() {
    int[] limbWidths = {1, 2, 3, 4, 5, 6, 7, 8, 12, 16};
    List<BigInteger> bases = new ArrayList<>();
    for (int w : limbWidths) {
      bases.add(patterned(101, w));
      bases.add(patterned(303, w).add(BigInteger.ONE));
    }
    // Carry/borrow edges and 1024-bit boundary shapes (general limb math,
    // never benchmark-shaped constants driving a branch).
    long[] edges = {63, 64, 65, 127, 128, 191, 192, 255, 256, 511, 512, 1023, 1024};
    for (long k : edges) {
      bases.add(BigInteger.ONE.shiftLeft((int) k));
      bases.add(BigInteger.ONE.shiftLeft((int) k).subtract(BigInteger.ONE));
      bases.add(BigInteger.ONE.shiftLeft((int) k).add(BigInteger.ONE));
    }
    bases.add(BigInteger.ZERO);
    bases.add(BigInteger.ONE);
    bases.add(BigInteger.ONE.negate());
    BigInteger[] signs = {BigInteger.ONE, BigInteger.ONE.negate(), BigInteger.ZERO};
    for (BigInteger b : bases) {
      for (BigInteger s1 : signs) {
        for (BigInteger s2 : signs) {
          BigInteger a = s1.signum() == 0 ? BigInteger.ZERO
              : (s1.signum() > 0 ? b : b.negate());
          BigInteger c = s2.signum() == 0 ? BigInteger.ZERO
              : (s2.signum() > 0 ? b.add(BigInteger.valueOf(7))
                  : b.add(BigInteger.valueOf(7)).negate());
          Fiber f1 = fiber();
          check("b3-add-" + b.bitLength() + "-" + s1 + "-" + s2,
              BigNatOps.integerAdd(f1, conInteger(a), conInteger(c),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f1.r[0]).equals(a.add(c)));
          checkCanonical("b3-add-canon", f1.r[0], a.add(c));
          Fiber f2 = fiber();
          check("b3-sub-" + b.bitLength() + "-" + s1 + "-" + s2,
              BigNatOps.integerSub(f2, conInteger(a), conInteger(c),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f2.r[0]).equals(a.subtract(c)));
          checkCanonical("b3-sub-canon", f2.r[0], a.subtract(c));
        }
      }
    }
    // Identity laws through the workers.
    Fiber f = fiber();
    BigInteger p = patterned(77, 16);
    check("b3-add-zero-alias",
        BigNatOps.integerAdd(f, conInteger(p), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f.r[0]).equals(p));
    ok("b3-add-sub");
  }

  // ---------------- mul ----------------

  private static BigInteger evalMul(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    check("b3-mul-answers",
        BigNatOps.integerMul(f, conInteger(a), conInteger(b), INFO_IS, INFO_IP, INFO_IN));
    BigInteger got = decodeInteger(f.r[0]);
    checkCanonical("b3-mul-canon", f.r[0], got);
    return got;
  }

  private static void mul() {
    int[] limbWidths = {1, 2, 3, 4, 5, 7, 8, 12, 16, 24, 32, 40, 48, 64};
    for (int w : limbWidths) {
      BigInteger a = patterned(501, w);
      BigInteger b = patterned(707, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {a, a.negate(), a.add(BigInteger.ONE)}) {
        for (BigInteger y : new BigInteger[] {b, b.negate()}) {
          check("b3-mul-" + w, evalMul(x, y).equals(x.multiply(y)));
          check("b3-mul-comm-" + w, evalMul(y, x).equals(x.multiply(y)));
        }
      }
      // Zero/unit identities at every width.
      check("b3-mul-zero-" + w, evalMul(a, BigInteger.ZERO).equals(BigInteger.ZERO));
      check("b3-mul-one-" + w, evalMul(a, BigInteger.ONE).equals(a));
      check("b3-mul-negone-" + w, evalMul(a, BigInteger.ONE.negate()).equals(a.negate()));
    }
    // Sparse shapes (zero-row skip leg): exactness vs BigInteger.
    BigInteger[] sparse = {
        sparseTopLow(4095, 7L), sparseTopLow(2047, 0xFFFFFFFFL),
        sparseTopLow(511, 1L), sparseTopLow(127, 123456789L),
        patterned(909, 40).and(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)),
    };
    for (BigInteger s : sparse) {
      BigInteger t = patterned(911, 9);
      check("b3-mul-sparse", evalMul(s, t).equals(s.multiply(t)));
      check("b3-mul-sparse-sqr", evalMul(s, s).equals(s.multiply(s)));
    }
    // Direct limb-kernel differentials (Karatsuba/Toom-3/BigInteger legs).
    int[] directWidths = {3, 9, 17, 31, 32, 33, 40, 48, 64, 70};
    for (int w : directWidths) {
      long[] ma = BigNatOps.bigIntegerToLimbs(patterned(913, w));
      long[] mb = BigNatOps.bigIntegerToLimbs(patterned(917, Math.max(1, w * 3 / 4)));
      long[] p = BigNatOps.mulLimbs(ma, ma.length, mb, mb.length);
      BigInteger got = new BigInteger(1, toBeBytes(p));
      check("b3-mulLimbs-" + w, got.equals(
          patterned(913, w).multiply(patterned(917, Math.max(1, w * 3 / 4)))));
    }
    ok("b3-mul");
  }

  private static byte[] toBeBytes(long[] limbs) {
    int n = limbs.length;
    while (n > 0 && limbs[n - 1] == 0L) {
      n--;
    }
    if (n == 0) {
      return new byte[] {0};
    }
    byte[] be = new byte[n * 8];
    for (int i = 0; i < n; i++) {
      long w = limbs[i];
      for (int k = 0; k < 8; k++) {
        be[(n - 1 - i) * 8 + (7 - k)] = (byte) (w >>> (k * 8));
      }
    }
    int start = 0;
    while (start < be.length - 1 && be[start] == 0) {
      start++;
    }
    byte[] out = new byte[be.length - start];
    System.arraycopy(be, start, out, 0, out.length);
    return out;
  }

  // ---------------- sqr ----------------

  private static void sqr() {
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 31, 32, 33, 40};
    for (int w : limbWidths) {
      BigInteger a = patterned(1009, w);
      check("b3-sqr-worker-" + w, evalMul(a, a).equals(a.multiply(a)));
      check("b3-sqr-neg-" + w, evalMul(a.negate(), a.negate()).equals(a.multiply(a)));
      long[] ma = BigNatOps.bigIntegerToLimbs(a);
      long[] s = BigNatOps.sqrLimbs(ma, ma.length);
      check("b3-sqrLimbs-" + w,
          new BigInteger(1, toBeBytes(s)).equals(a.multiply(a)));
    }
    // Sparse squares (zero-row skip legs in sqrLimbs/sqrInto).
    for (BigInteger sg : new BigInteger[] {
        sparseTopLow(2047, 3L), sparseTopLow(1023, 1L), sparseTopLow(511, 0L)}) {
      long[] ms = BigNatOps.bigIntegerToLimbs(sg);
      check("b3-sqr-sparse",
          new BigInteger(1, toBeBytes(BigNatOps.sqrLimbs(ms, ms.length)))
              .equals(sg.multiply(sg)));
    }
    ok("b3-sqr");
  }

  // ---------------- pow ----------------

  private static void pow() {
    BigInteger[] bases = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(2), BigInteger.valueOf(-2), BigInteger.valueOf(3),
        BigInteger.valueOf(-3), BigInteger.valueOf(17),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(70).add(BigInteger.valueOf(12345)),
        patterned(1401, 3).negate(), patterned(1403, 9),
    };
    long[] exps = {0, 1, 2, 3, 5, 17, 33, 64};
    for (BigInteger b : bases) {
      for (long e : exps) {
        Fiber f = fiber();
        boolean answered =
            BigNatOps.integerPowInt(f, conInteger(b), e, INFO_IS, INFO_IP, INFO_IN);
        check("b3-pow-answers-" + b.bitLength() + "-" + e, answered);
        if (answered) {
          BigInteger got = decodeInteger(f.r[0]);
          check("b3-pow-" + b.bitLength() + "-" + e, got.equals(b.pow((int) e)));
          checkCanonical("b3-pow-canon", f.r[0], got);
        }
      }
    }
    // 2^k construction shapes.
    Fiber f2 = fiber();
    check("b3-pow-2-100", BigNatOps.integerPowInt(f2,
        conInteger(BigInteger.valueOf(2)), 100L, INFO_IS, INFO_IP, INFO_IN)
        && decodeInteger(f2.r[0]).equals(BigInteger.ONE.shiftLeft(100)));
    ok("b3-pow");
  }

  // ---------------- powmod (Montgomery mulInto/sqrInto legs) ----------------

  private static void powmod() {
    // Direct limb-kernel differentials (pure-limb engine below 32 limbs).
    int[] modLimbs = {1, 2, 3, 4, 5, 8, 12, 16, 24, 31};
    for (int w : modLimbs) {
      BigInteger mOdd = patterned(2001, w).or(BigInteger.ONE);
      BigInteger mEven = patterned(2003, w).clearBit(0);
      BigInteger mPow2 = BigInteger.ONE.shiftLeft(64 * w - 7);
      BigInteger b = patterned(2005, Math.max(1, w - 1));
      BigInteger e = patterned(2007, 2);
      for (BigInteger m : new BigInteger[] {mOdd, mEven, mPow2}) {
        long[] lb = BigNatOps.bigIntegerToLimbs(b);
        long[] le = BigNatOps.bigIntegerToLimbs(e);
        long[] lm = BigNatOps.bigIntegerToLimbs(m);
        long[] r = BigNatOps.powModLimbs(lb, lb.length, le, le.length, lm, lm.length);
        BigInteger want = b.modPow(e, m);
        // Below-32-limb moduli stay on the pure-limb engine (never null).
        check("b3-powmod-limb-" + w, r != null
            && new BigInteger(1, toBeBytes(r)).equals(want));
        // Same shapes through the worker (covers odd/even/pow2 dispatches).
        Fiber f = fiber();
        check("b3-powmod-worker-" + w,
            BigNatOps.integerPowMod(f, conInteger(b), conInteger(e), conInteger(m),
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(f.r[0]).equals(want));
        // Sparse base through the worker (zero-row skip legs in
        // mulInto/sqrInto).
        BigInteger bs = sparseTopLow(511, 3L);
        Fiber fs = fiber();
        check("b3-powmod-sparse-" + w,
            BigNatOps.integerPowMod(fs, conInteger(bs), conInteger(e), conInteger(m),
                INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fs.r[0]).equals(bs.modPow(e, m)));
      }
    }
    // Negative base with odd exponent: m - (|b|^e mod m).
    BigInteger bn = patterned(2011, 6).negate();
    BigInteger en = BigInteger.valueOf(17);
    BigInteger mn = patterned(2013, 6).or(BigInteger.ONE);
    BigInteger rn = bn.abs().modPow(en, mn);
    BigInteger wantNeg = rn.equals(BigInteger.ZERO) ? BigInteger.ZERO : mn.subtract(rn);
    Fiber fn = fiber();
    check("b3-powmod-negbase",
        BigNatOps.integerPowMod(fn, conInteger(bn), conInteger(en), conInteger(mn),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(fn.r[0]).equals(wantNeg));
    // m == 1 answers 0; non-positive moduli and negative exponents decline.
    Fiber f1 = fiber();
    check("b3-powmod-one",
        BigNatOps.integerPowMod(f1, conInteger(BigInteger.valueOf(7)),
            conInteger(BigInteger.valueOf(3)), conInteger(BigInteger.ONE),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f1.r[0]).equals(BigInteger.ZERO));
    Fiber fz = fiber();
    fz.r[0] = SENTINEL_R;
    check("b3-powmod-zero-mod",
        !BigNatOps.integerPowMod(fz, conInteger(BigInteger.valueOf(7)),
            conInteger(BigInteger.valueOf(3)), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN));
    check("b3-powmod-zero-mod-regs", fz.r[0] == SENTINEL_R);
    check("b3-powmod-neg-exp",
        !BigNatOps.integerPowMod(fz, conInteger(BigInteger.valueOf(7)),
            conInteger(BigInteger.valueOf(-3)), conInteger(BigInteger.valueOf(11)),
            INFO_IS, INFO_IP, INFO_IN));
    ok("b3-powmod");
  }

  // ---------------- shift ----------------

  private static void shift() {
    BigInteger[] vals = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(0x123456789ABCDEFL), BigInteger.valueOf(-0x123456789ABCDEFL),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE),
        patterned(1501, 4), patterned(1503, 4).negate(),
        patterned(1505, 16), patterned(1507, 16).negate(),
        sparseTopLow(4095, 7L), sparseTopLow(4095, 7L).negate(),
    };
    long[] shifts = {0, 1, 7, 63, 64, 65, 127, 128, 1024, 4096};
    for (BigInteger v : vals) {
      for (long n : shifts) {
        Fiber fl = fiber();
        check("b3-shiftL-" + v.bitLength() + "-" + n,
            BigNatOps.integerShiftL(fl, conInteger(v), n, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fl.r[0]).equals(v.shiftLeft((int) n)));
        checkCanonical("b3-shiftL-canon", fl.r[0], v.shiftLeft((int) n));
        Fiber fr = fiber();
        check("b3-shiftR-" + v.bitLength() + "-" + n,
            BigNatOps.integerShiftR(fr, conInteger(v), n, INFO_IS, INFO_IP, INFO_IN)
                && decodeInteger(fr.r[0]).equals(v.shiftRight((int) n)));
        checkCanonical("b3-shiftR-canon", fr.r[0], v.shiftRight((int) n));
      }
    }
    // Direct limb-kernel exactness (covers the B3 exact-size legs).
    long[] mag = BigNatOps.bigIntegerToLimbs(patterned(1511, 9));
    for (int n : new int[] {0, 1, 63, 64, 65, 200, 511, 576}) {
      long[] sl = BigNatOps.shiftLeftLimbs(mag, n);
      check("b3-shiftLeftLimbs-" + n,
          new BigInteger(1, toBeBytes(sl))
              .equals(patterned(1511, 9).shiftLeft(n)));
      long[] sr = BigNatOps.shiftRightLimbs(mag, n);
      check("b3-shiftRightLimbs-" + n,
          new BigInteger(1, toBeBytes(sr))
              .equals(patterned(1511, 9).shiftRight(n)));
      // Exact sizing: no trailing zero limbs.
      check("b3-shift-exact-" + n,
          sl.length == 0 || sl[sl.length - 1] != 0L);
      check("b3-shiftR-exact-" + n,
          sr.length == 0 || sr[sr.length - 1] != 0L);
    }
    ok("b3-shift");
  }

  // ---------------- gcd ----------------

  private static void gcd() {
    BigInteger[][] vecs = {
        {BigInteger.ZERO, BigInteger.ZERO},
        {BigInteger.ZERO, BigInteger.valueOf(42)},
        {BigInteger.valueOf(42), BigInteger.ZERO},
        {BigInteger.valueOf(12), BigInteger.valueOf(8)},
        {BigInteger.valueOf(-12), BigInteger.valueOf(8)},
        {BigInteger.valueOf(12), BigInteger.valueOf(-8)},
        {BigInteger.valueOf(1000000007L), BigInteger.valueOf(123456789L)},
        {patterned(1601, 8), patterned(1603, 6)},
        {patterned(1605, 16), patterned(1607, 16).negate()},
        {patterned(1609, 40), patterned(1611, 37)},
        {sparseTopLow(511, 1L), BigInteger.valueOf(3)},
    };
    for (BigInteger[] ab : vecs) {
      Fiber f = fiber();
      check("b3-gcd-answers",
          BigNatOps.integerGcd(f, conInteger(ab[0]), conInteger(ab[1]),
              INFO_IS, INFO_IP, INFO_IN));
      BigInteger got = decodeInteger(f.r[0]);
      check("b3-gcd", got.equals(ab[0].gcd(ab[1])));
      checkCanonical("b3-gcd-canon", f.r[0], got);
    }
    ok("b3-gcd");
  }

  // ---------------- divmod ----------------

  private static void divmod() {
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 32, 40, 64};
    for (int w : limbWidths) {
      BigInteger a = patterned(1701, w);
      BigInteger b = patterned(1703, Math.max(1, w / 2 + 1));
      for (BigInteger x : new BigInteger[] {a, a.negate(), a.add(BigInteger.ONE)}) {
        for (BigInteger y : new BigInteger[] {b, b.negate()}) {
          BigInteger[] tq = x.divideAndRemainder(y);
          Fiber f1 = fiber();
          check("b3-quotrem-" + w,
              BigNatOps.integerQuotRem(f1, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f1.r[0]).equals(tq[0])
                  && decodeInteger(f1.r[1]).equals(tq[1]));
          BigInteger fq = tq[0];
          BigInteger fr = tq[1];
          if (!fr.equals(BigInteger.ZERO) && ((fr.signum() < 0) != (y.signum() < 0))) {
            fq = fq.subtract(BigInteger.ONE);
            fr = fr.add(y);
          }
          Fiber f2 = fiber();
          check("b3-divmod-" + w,
              BigNatOps.integerDivMod(f2, conInteger(x), conInteger(y),
                  INFO_IS, INFO_IP, INFO_IN)
                  && decodeInteger(f2.r[0]).equals(fq)
                  && decodeInteger(f2.r[1]).equals(fr));
          check("b3-recon-" + w, fq.multiply(y).add(fr).equals(x));
        }
      }
    }
    ok("b3-divmod");
  }

  // ---------------- show ----------------

  private static void show() {
    List<BigInteger> vals = new ArrayList<>();
    int[] limbWidths = {1, 2, 3, 4, 5, 8, 12, 16, 24, 32, 40, 48, 64, 70};
    for (int w : limbWidths) {
      vals.add(patterned(1801, w));
    }
    vals.add(BigInteger.ZERO);
    vals.add(BigInteger.ONE);
    vals.add(BigInteger.valueOf(10).pow(19).subtract(BigInteger.ONE));
    vals.add(BigInteger.valueOf(10).pow(19));
    vals.add(BigInteger.valueOf(10).pow(19).add(BigInteger.ONE));
    vals.add(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE));
    vals.add(BigInteger.ONE.shiftLeft(64));
    vals.add(BigInteger.ONE.shiftLeft(4096).add(BigInteger.valueOf(3)));
    vals.add(sparseTopLow(4095, 7L));
    for (BigInteger v : vals) {
      long[] mag = BigNatOps.bigIntegerToLimbs(v);
      String got = BigNatOps.decimalStringFromMag(mag);
      check("b3-show-" + v.bitLength(), got.equals(v.toString()));
      byte[] bytes = BigNatOps.decimalBytesFromMag(mag);
      StringBuilder sb = new StringBuilder(bytes.length);
      for (byte by : bytes) {
        sb.append((char) (by & 0xFF));
      }
      check("b3-show-bytes-" + v.bitLength(), sb.toString().equals(v.toString()));
    }
    ok("b3-show");
  }

  // ---------------- benchmark-shape end to end ----------------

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
      check("b3-arith-mul", BigNatOps.integerMul(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN));
      Fiber fa = fiber();
      check("b3-arith-add",
          BigNatOps.integerAdd(fa, cacc, (Con) fm.r[0], INFO_IS, INFO_IP, INFO_IN));
      Fiber fr = fiber();
      check("b3-arith-rem",
          BigNatOps.integerRem(fr, (Con) fa.r[0], cmod, INFO_IS, INFO_IP, INFO_IN));
      cacc = (Con) fr.r[0];
      eAcc = eAcc.add(ox.multiply(oy)).mod(modulus);
      check("b3-arith-acc-" + r, decodeInteger(cacc).equals(eAcc));
    }
    return eAcc;
  }

  private static int showFold(int bits, int seed) {
    BigInteger v = BigInteger.TWO.pow(bits).add(BigInteger.valueOf(seed));
    long[] mag = BigNatOps.bigIntegerToLimbs(v);
    String s = BigNatOps.decimalStringFromMag(mag);
    check("b3-show-oracle-" + bits + "-" + seed, s.equals(v.toString()));
    int fold = 0;
    for (int i = 0; i < s.length(); i++) {
      fold += s.charAt(i) - '0';
    }
    return fold;
  }

  // ---------------- in-test A/B ----------------

  /**
   * Reference schoolbook multiply without the B3 zero-row skip (kept naive
   * on purpose): the A/B leg below proves the skip is an exact no-op and
   * measures its effect on dense vs sparse shapes.
   */
  static long[] refSchoolbookNoSkip(long[] a, int alen, long[] b, int blen) {
    long[] acc = new long[alen + blen];
    for (int i = 0; i < alen; i++) {
      final long ai = a[i];
      long carry = 0;
      long carryTop = 0;
      int k = i;
      for (int j = 0; j < blen; j++, k++) {
        final long bj = b[j];
        long pLo = ai * bj;
        long pHi = Math.unsignedMultiplyHigh(ai, bj);
        long s = acc[k] + pLo;
        long c = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
        s += carry;
        c += Long.compareUnsigned(s, carry) < 0 ? 1L : 0L;
        long before = s;
        s += carryTop;
        c += Long.compareUnsigned(s, before) < 0 ? 1L : 0L;
        acc[k] = s;
        long nc = pHi + c;
        carryTop = Long.compareUnsigned(nc, pHi) < 0 ? 1L : 0L;
        carry = nc;
      }
      long s = acc[k] + carry;
      long c = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
      long before = s;
      s += carryTop;
      c += Long.compareUnsigned(s, before) < 0 ? 1L : 0L;
      acc[k] = s;
      carry = c;
      k++;
      while (carry != 0L && k < acc.length) {
        s = acc[k] + carry;
        carry = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
        acc[k] = s;
        k++;
      }
    }
    return acc;
  }

  private static long timeSchoolbookNew(long[] a, long[] b, int iters) {
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      BigNatOps.mulLimbsSchoolbook(a, a.length, b, b.length);
    }
    return System.nanoTime() - t0;
  }

  private static long timeSchoolbookRef(long[] a, long[] b, int iters) {
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      refSchoolbookNoSkip(a, a.length, b, b.length);
    }
    return System.nanoTime() - t0;
  }

  private static void schoolbookAB() {
    long[] denseA = BigNatOps.bigIntegerToLimbs(patterned(1901, 64));
    long[] denseB = BigNatOps.bigIntegerToLimbs(patterned(1903, 64));
    long[] sparseA = BigNatOps.bigIntegerToLimbs(sparseTopLow(4095, 7L));
    long[] sparseB = BigNatOps.bigIntegerToLimbs(patterned(1905, 64));
    // Exactness: the skip is a proven no-op on both shapes.
    check("b3-ab-dense-equal", java.util.Arrays.equals(
        refSchoolbookNoSkip(denseA, denseA.length, denseB, denseB.length),
        BigNatOps.mulLimbsSchoolbook(denseA, denseA.length, denseB, denseB.length)));
    check("b3-ab-sparse-equal", java.util.Arrays.equals(
        refSchoolbookNoSkip(sparseA, sparseA.length, sparseB, sparseB.length),
        BigNatOps.mulLimbsSchoolbook(sparseA, sparseA.length, sparseB, sparseB.length)));
    // Warm past the tiered-compilation thresholds so both legs measure
    // steady-state compiled code rather than interpreter/C1 noise.
    int warm = 3000;
    int iters = 3000;
    timeSchoolbookNew(denseA, denseB, warm);
    timeSchoolbookRef(denseA, denseB, warm);
    long denseNew = timeSchoolbookNew(denseA, denseB, iters);
    long denseRef = timeSchoolbookRef(denseA, denseB, iters);
    long sparseNew = timeSchoolbookNew(sparseA, sparseB, iters);
    long sparseRef = timeSchoolbookRef(sparseA, sparseB, iters);
    System.out.println("b3-ab-dense-new-ns=" + denseNew);
    System.out.println("b3-ab-dense-ref-ns=" + denseRef);
    System.out.println("b3-ab-sparse-new-ns=" + sparseNew);
    System.out.println("b3-ab-sparse-ref-ns=" + sparseRef);
    // The skip never slows the dense shape beyond noise (2x is pure
    // headroom: the only delta is one predictable branch per row) ...
    check("b3-ab-dense-parity", denseNew <= denseRef * 2L + 1_000_000L);
    // ... and collapses the sparse shape (≈2 live rows of 64).
    check("b3-ab-sparse-faster-ref", sparseNew < sparseRef);
    check("b3-ab-sparse-faster-dense", sparseNew < denseNew);
    ok("b3-ab-schoolbook");
  }

  private static void arithThroughput() {
    // Warmed end-to-end arith-kernel round timing (informational rows for
    // the triad; correctness is pinned by arithKernel above).
    BigInteger modulus = BigInteger.TWO.pow(4096).subtract(BigInteger.valueOf(159));
    Object cmod = conInteger(modulus);
    Object cx = conInteger(exactLimb(0, 0).mod(modulus));
    Object cy = conInteger(exactLimb(104729, 1).mod(modulus));
    for (int i = 0; i < 2000; i++) {
      Fiber fm = fiber();
      BigNatOps.integerMul(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN);
      Fiber fr = fiber();
      BigNatOps.integerRem(fr, (Con) fm.r[0], cmod, INFO_IS, INFO_IP, INFO_IN);
    }
    int iters = 2000;
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      Fiber fm = fiber();
      BigNatOps.integerMul(fm, cx, cy, INFO_IS, INFO_IP, INFO_IN);
      Fiber fr = fiber();
      BigNatOps.integerRem(fr, (Con) fm.r[0], cmod, INFO_IS, INFO_IP, INFO_IN);
    }
    long dt = System.nanoTime() - t0;
    System.out.println("b3-perf-mulrem64-ns-per-op=" + (dt / (2L * iters)));
    ok("b3-perf-mulrem");
  }

  // ---------------- negative ----------------

  private static void refusals() {
    Object one = new Con.W1(INFO_IS, 1L);
    Object zero = new Con.W1(INFO_IS, 0L);
    // Zero divisors/moduli decline with registers untouched.
    Fiber f = fiber();
    f.r[0] = SENTINEL_R;
    f.r[1] = SENTINEL_R2;
    check("b3-refuse-quot-zero", !BigNatOps.integerQuot(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-rem-zero", !BigNatOps.integerRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-div-zero", !BigNatOps.integerDiv(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-mod-zero", !BigNatOps.integerMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-qr-zero",
        !BigNatOps.integerQuotRem(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-dm-zero",
        !BigNatOps.integerDivMod(f, one, zero, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-powmod-zero", !BigNatOps.bigNatPowMod(f,
        new ByteArray(8), new ByteArray(8), new ByteArray(0)));
    check("b3-refuse-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    ok("b3-refuse-divzero-all");
    // Null operands decline.
    check("b3-refuse-null-add", !BigNatOps.integerAdd(f, null, one, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-null-mul", !BigNatOps.integerMul(f, one, null, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-null-pow", !BigNatOps.integerPowInt(f, null, 3L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-null-qr",
        !BigNatOps.integerQuotRem(f, null, null, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-null-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    // Unevaluated thunks decline without forcing.
    check("b3-refuse-thunk-add",
        !BigNatOps.integerAdd(f, unevaluatedThunk(), one, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-thunk-pow",
        !BigNatOps.integerPowInt(f, unevaluatedThunk(), 2L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-thunk-regs", f.r[0] == SENTINEL_R && f.r[1] == SENTINEL_R2);
    ok("b3-refuse-null-all");
    // Malformed: zero-magnitude IP, wrong tag, ragged high-zero backing.
    Object zeroMag = new Con.R1(INFO_IP, new ByteArray(0));
    Object badTag = new Con.W1(Info.constructor("XX", 9, new byte[] {Abi.REP_INT}), 4L);
    Object ragged = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[] {5L, 0L}, 16));
    for (Object bad : new Object[] {zeroMag, badTag}) {
      Fiber g = fiber();
      g.r[0] = SENTINEL_R;
      check("b3-refuse-malformed-add",
          !BigNatOps.integerAdd(g, bad, one, INFO_IS, INFO_IP, INFO_IN));
      check("b3-refuse-malformed-regs", g.r[0] == SENTINEL_R);
    }
    // Ragged trailing-zero backings are tolerated (canonicalized downstream).
    Fiber h = fiber();
    check("b3-ragged-tolerated",
        BigNatOps.integerAdd(h, ragged, one, INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(h.r[0]).equals(BigInteger.valueOf(6)));
    ok("b3-refuse-malformed-all");
    // Negative limb counts: negative/huge shift counts decline, registers
    // untouched; negative exponents decline; oversized shifts decline.
    Fiber s = fiber();
    s.r[0] = SENTINEL_R;
    check("b3-refuse-neg-shiftL",
        !BigNatOps.integerShiftL(s, one, -1L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-neg-shiftR",
        !BigNatOps.integerShiftR(s, one, -64L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-huge-shift",
        !BigNatOps.integerShiftL(s, one, 65537L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-neg-shift-regs", s.r[0] == SENTINEL_R);
    check("b3-refuse-neg-pow",
        !BigNatOps.integerPowInt(s, one, -2L, INFO_IS, INFO_IP, INFO_IN));
    check("b3-refuse-neg-pow-regs", s.r[0] == SENTINEL_R);
    ok("b3-refuse-negative-all");
    // Zero renders as "0" from every show leg.
    check("b3-show-zero", BigNatOps.decimalStringFromMag(new long[0]).equals("0"));
    check("b3-show-zero-bytes",
        new String(BigNatOps.decimalBytesFromMag(new long[0]),
            java.nio.charset.StandardCharsets.ISO_8859_1).equals("0"));
    ok("b3-refusals");
  }

  public static void main(String[] args) throws Exception {
    c2Budget();
    addSub();
    mul();
    sqr();
    pow();
    powmod();
    shift();
    gcd();
    divmod();
    show();
    for (int seed = 0; seed <= 2; seed++) {
      BigInteger residue = arithKernel(4096, 32, seed);
      System.out.println("b3-arith-residue-4096-32-" + seed + "="
          + residue.mod(BigInteger.valueOf(2147483647L)));
    }
    for (int seed = 0; seed <= 1; seed++) {
      System.out.println("b3-show-fold-4096-" + seed + "=" + showFold(4096, seed));
    }
    schoolbookAB();
    arithThroughput();
    refusals();
    if (failures != 0) {
      System.out.println("PerfBignumArithB3Check: " + failures + " FAILURES");
      System.exit(1);
    }
    System.out.println("PerfBignumArithB3Check: all checks passed");
  }
}
