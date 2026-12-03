// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Check for {@code Note [Single-limb-magnitude Integer fast paths]} in
 * {@link BigNatOps}: the `integerAdd`/`integerSub`/`integerMul` single-limb
 * entries that serve every exact-`Ratio` normalization (`reduce`, `%`,
 * `+` through {@link RealFastOps}) and every small-`Integer`
 * `product`/`sum` loop of the exact-recurrence style.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code smallmag-mul-*}, {@code
 *   smallmag-add-*}, {@code smallmag-sub-*}, {@code smallmag-zero-absorb}
 *   markers): the new behavior the pre-fix tree lacks -- single-limb
 *   magnitudes answered on plain {@code long}s (unsigned 128-bit product,
 *   65-bit add, magnitude subtract) through the same
 *   {@code packSignedLimbs} canonicalizer, all pinned against the {@link
 *   BigInteger} oracle.</li>
 *   <li><b>POSITIVE (+) leg</b>: valid general behavior -- {@link
 *   BigInteger} add/sub/mul differentials over {@code IS} edges ({@code
 *   Long#MIN_VALUE}, zero, signs), single-limb wide crossings ({@code
 *   2^63}/{@code 2^64}), a seeded multi-limb corpus (covered and
 *   fall-through shapes alike), plus {@link RealFastOps} {@code
 *   reduce}/{@code %}/{@code +} differentials and totality laws
 *   (commutativity, zero, sign).</li>
 *   <li><b>NEGATIVE (-) leg</b>: deterministic refusal -- unevaluated
 *   thunks and malformed (wrong-tag, zero-magnitude, null-backing, null)
 *   inputs decline ({@code false}/{@code null}) with registers untouched;
 *   zero divisors still decline; every answer keeps canonical form
 *   ({@code IS} exactly when the magnitude fits signed 64 bits).</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): gating is only on probed
 * signs and effective limb counts -- no benchmark names, symbol names, or
 * value special-casing anywhere in this check or in the legs it exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.RatioRationalFastOpsCheck}. Prints one {@code ok} line per
 * leg plus a final PASS line; any mismatch throws.
 */
public final class RatioRationalFastOpsCheck {
  private RatioRationalFastOpsCheck() {}

  private static void check(String label, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
  }

  private static void ok(String leg) {
    System.out.println("ok " + leg);
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static final Object SENTINEL_R = new Object();

  /** Never-entered thunk code: entering it fails the run. */
  private static final class NeverRun extends Code {
    private final Info self = Info.thunk(this, 0, "smallmag-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("RatioRationalFastOpsCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("RatioRationalFastOpsCheck: thunk info read");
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
    check("decode-evaluated", c != null, "null con");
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
    throw new AssertionError("RatioRationalFastOpsCheck: undecodable con");
  }

  /** Canonical-form pin: IS exactly when the value fits signed 64 bits. */
  private static void checkCanonical(String label, Object o, BigInteger v) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    check(label + "-evaluated", c != null, "v=" + v);
    boolean fits = v.bitLength() <= 63;
    boolean isSmall = c instanceof Con.W1 && c.info != null && c.info.tag == 1;
    check(label + "-canonical", fits == isSmall, "v=" + v + " fits=" + fits);
  }

  private static BigInteger evalAdd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    boolean okRun = BigNatOps.integerAdd(f, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("add-answers", okRun, "a=" + a + " b=" + b);
    BigInteger r = decodeInteger(f.r[0]);
    checkCanonical("add", f.r[0], r);
    return r;
  }

  private static BigInteger evalSub(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    boolean okRun = BigNatOps.integerSub(f, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("sub-answers", okRun, "a=" + a + " b=" + b);
    BigInteger r = decodeInteger(f.r[0]);
    checkCanonical("sub", f.r[0], r);
    return r;
  }

  private static BigInteger evalMul(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    boolean okRun = BigNatOps.integerMul(f, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("mul-answers", okRun, "a=" + a + " b=" + b);
    BigInteger r = decodeInteger(f.r[0]);
    checkCanonical("mul", f.r[0], r);
    return r;
  }

  private static BigInteger evalFunnel(int op, BigInteger a, BigInteger b) {
    Fiber f = fiber();
    Con r = IntegerFastOps.evalBinaryOrNull(f, op, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("funnel-answers", r != null, "op=" + op + " a=" + a + " b=" + b);
    BigInteger v = decodeInteger(r);
    checkCanonical("funnel", r, v);
    return v;
  }

  /** Exact `Ratio` reduce oracle: `(x `quot` g, y `quot` g)` for `g = gcd`. */
  private static BigInteger[] reduceOracle(BigInteger x, BigInteger y) {
    BigInteger g = x.gcd(y);
    return new BigInteger[] {x.divide(g), y.divide(g)};
  }

  private static BigInteger[] evalReduce(BigInteger x, BigInteger y) {
    Fiber f = fiber();
    boolean okRun = RealFastOps.reducePairToScratch(f, conInteger(x), conInteger(y),
        INFO_IS, INFO_IP, INFO_IN);
    check("reduce-answers", okRun, "x=" + x + " y=" + y);
    return new BigInteger[] {decodeInteger(f.r[0]), decodeInteger(f.r[1])};
  }

  private static void checkOracle(String label, BigInteger a, BigInteger b) {
    check(label, evalAdd(a, b).equals(a.add(b)), "a=" + a + " b=" + b);
    check(label + "-comm", evalAdd(b, a).equals(a.add(b)), "a=" + a + " b=" + b);
    check(label + "-sub", evalSub(a, b).equals(a.subtract(b)), "a=" + a + " b=" + b);
    check(label + "-mul", evalMul(a, b).equals(a.multiply(b)), "a=" + a + " b=" + b);
    check(label + "-mul-comm", evalMul(b, a).equals(a.multiply(b)), "a=" + a + " b=" + b);
    check(label + "-funnel-add",
        evalFunnel(IntegerFastOps.ADD, a, b).equals(a.add(b)), "a=" + a + " b=" + b);
    check(label + "-funnel-sub",
        evalFunnel(IntegerFastOps.SUB, a, b).equals(a.subtract(b)), "a=" + a + " b=" + b);
    check(label + "-funnel-mul",
        evalFunnel(IntegerFastOps.MUL, a, b).equals(a.multiply(b)), "a=" + a + " b=" + b);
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

  public static void main(String[] args) {
    BigInteger[] edges = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(2), BigInteger.valueOf(-2),
        BigInteger.valueOf(127), BigInteger.valueOf(-128),
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(64).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(128), BigInteger.ONE.shiftLeft(128).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(999)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
    };
    // ---------------- REGRESSION: single-limb-magnitude differentials ----------------
    BigInteger[] singles = {
        BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(63).negate(),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.valueOf(3).shiftLeft(63),
        BigInteger.valueOf(1000000007L),
        BigInteger.valueOf(97), BigInteger.valueOf(-97),
    };
    for (BigInteger s : singles) {
      for (BigInteger t : singles) {
        check("smallmag-mul-differential",
            evalMul(s, t).equals(s.multiply(t)), "s=" + s + " t=" + t);
        check("smallmag-add-differential",
            evalAdd(s, t).equals(s.add(t)), "s=" + s + " t=" + t);
        check("smallmag-sub-differential",
            evalSub(s, t).equals(s.subtract(t)), "s=" + s + " t=" + t);
      }
    }
    ok("smallmag-mul-differential");
    ok("smallmag-add-differential");
    ok("smallmag-sub-differential");
    for (BigInteger v : edges) {
      check("smallmag-zero-absorb",
          evalMul(v, BigInteger.ZERO).equals(BigInteger.ZERO), "v=" + v);
      check("smallmag-zero-absorb-comm",
          evalMul(BigInteger.ZERO, v).equals(BigInteger.ZERO), "v=" + v);
      check("smallmag-zero-add",
          evalAdd(v, BigInteger.ZERO).equals(v), "v=" + v);
      check("smallmag-zero-sub",
          evalSub(v, BigInteger.ZERO).equals(v), "v=" + v);
    }
    ok("smallmag-zero-absorb");
    // ---------------- POSITIVE (+): oracle grid + laws + Ratio workers ----------------
    for (BigInteger a : edges) {
      for (BigInteger b : edges) {
        checkOracle("smallmag-oracle-edges", a, b);
      }
    }
    ok("smallmag-oracle-edges");
    Random rnd = new Random(0xBE11);
    for (int i = 0; i < 48; i++) {
      int la = 1 + rnd.nextInt(6);
      int lb = 1 + rnd.nextInt(6);
      BigInteger a = patterned(1000 + i, la);
      BigInteger b = patterned(2000 + i, lb);
      if (rnd.nextBoolean()) {
        a = a.negate();
      }
      if (rnd.nextBoolean()) {
        b = b.negate();
      }
      checkOracle("smallmag-oracle-corpus", a, b);
    }
    ok("smallmag-oracle-corpus");
    for (BigInteger v : edges) {
      check("smallmag-sign-add-comm",
          evalAdd(v, v.negate()).equals(BigInteger.ZERO), "v=" + v);
      check("smallmag-sign-sub-self",
          evalSub(v, v).equals(BigInteger.ZERO), "v=" + v);
      check("smallmag-sign-mul-neg-one",
          evalMul(v, BigInteger.ONE.negate()).equals(v.negate()), "v=" + v);
    }
    ok("smallmag-sign-laws");
    // Exact-Ratio `reduce` / `%` / `+` worker differentials.
    BigInteger[][] ratios = {
        {BigInteger.valueOf(6), BigInteger.valueOf(8)},
        {BigInteger.valueOf(-6), BigInteger.valueOf(8)},
        {BigInteger.valueOf(6), BigInteger.valueOf(-8)},
        {BigInteger.ONE.shiftLeft(64), BigInteger.valueOf(97)},
        {BigInteger.valueOf(1000000007L), BigInteger.ONE.shiftLeft(64)},
        {BigInteger.valueOf(123456789L), BigInteger.valueOf(987654321L).negate()},
        {patterned(7, 3), patterned(8, 2)},
        {patterned(9, 2).negate(), patterned(10, 3)},
    };
    for (BigInteger[] r : ratios) {
      BigInteger x = r[0];
      BigInteger y = r[1];
      BigInteger[] expect = reduceOracle(x, y);
      BigInteger[] got = evalReduce(x, y);
      check("ratio-reduce-oracle",
          got[0].equals(expect[0]) && got[1].equals(expect[1]),
          "x=" + x + " y=" + y);
      // `%`: reduce (x * signum y) (abs y).
      BigInteger sx = x.multiply(BigInteger.valueOf(y.signum()));
      BigInteger ay = y.abs();
      BigInteger[] pExpect = reduceOracle(sx, ay);
      Fiber pf = fiber();
      boolean pOk = RealFastOps.percentPairToScratch(pf, conInteger(x), conInteger(y),
          INFO_IS, INFO_IP, INFO_IN);
      check("ratio-percent-oracle-runs", pOk, "x=" + x + " y=" + y);
      check("ratio-percent-oracle",
          decodeInteger(pf.r[0]).equals(pExpect[0])
              && decodeInteger(pf.r[1]).equals(pExpect[1]),
          "x=" + x + " y=" + y);
    }
    ok("ratio-reduce-oracle");
    // `+`: reduce (a*d + c*b) (b*d) with the worker forcing order.
    for (int i = 0; i < ratios.length; i++) {
      BigInteger a = ratios[i][0];
      BigInteger b = ratios[i][1].abs().add(BigInteger.ONE);
      BigInteger c = ratios[(i + 1) % ratios.length][0];
      BigInteger d = ratios[(i + 1) % ratios.length][1].abs().add(BigInteger.ONE);
      BigInteger n = a.multiply(d).add(c.multiply(b));
      BigInteger dd = b.multiply(d);
      BigInteger[] expect = reduceOracle(n, dd);
      Fiber qf = fiber();
      boolean qOk = RealFastOps.plusPairToScratch(qf,
          conInteger(a), conInteger(b), conInteger(c), conInteger(d),
          INFO_IS, INFO_IP, INFO_IN);
      check("ratio-plus-oracle-runs", qOk, "i=" + i);
      check("ratio-plus-oracle",
          decodeInteger(qf.r[0]).equals(expect[0])
              && decodeInteger(qf.r[1]).equals(expect[1]),
          "i=" + i);
    }
    ok("ratio-plus-oracle");
    // ---------------- NEGATIVE (-): decline fail-closed ----------------
    Object seven = conInteger(BigInteger.valueOf(7));
    Object[] badSides = {unevaluatedThunk(), null};
    for (Object badSide : badSides) {
      for (int op = 0; op <= 2; op++) {
        final int fop = op;
        Fiber f1 = fiber();
        f1.r[0] = SENTINEL_R;
        boolean declined1;
        try {
          declined1 = IntegerFastOps.evalBinaryOrNull(
              f1, fop, badSide, seven, INFO_IS, INFO_IP, INFO_IN) == null
              && f1.r[0] == SENTINEL_R;
        } catch (RuntimeException ex) {
          declined1 = false;
        }
        check("smallmag-thunk-declines", declined1, "op=" + fop);
        Fiber f2 = fiber();
        f2.r[0] = SENTINEL_R;
        boolean declined2;
        try {
          declined2 = IntegerFastOps.evalBinaryOrNull(
              f2, fop, seven, badSide, INFO_IS, INFO_IP, INFO_IN) == null
              && f2.r[0] == SENTINEL_R;
        } catch (RuntimeException ex) {
          declined2 = false;
        }
        check("smallmag-thunk-declines-comm", declined2, "op=" + fop);
      }
      Fiber g1 = fiber();
      g1.r[0] = SENTINEL_R;
      check("smallmag-add-declines",
          !BigNatOps.integerAdd(g1, badSide, seven, INFO_IS, INFO_IP, INFO_IN)
              && g1.r[0] == SENTINEL_R, "bad=" + badSide);
      Fiber g2 = fiber();
      g2.r[0] = SENTINEL_R;
      check("smallmag-sub-declines",
          !BigNatOps.integerSub(g2, badSide, seven, INFO_IS, INFO_IP, INFO_IN)
              && g2.r[0] == SENTINEL_R, "bad=" + badSide);
      Fiber g3 = fiber();
      g3.r[0] = SENTINEL_R;
      check("smallmag-mul-declines",
          !BigNatOps.integerMul(g3, badSide, seven, INFO_IS, INFO_IP, INFO_IN)
              && g3.r[0] == SENTINEL_R, "bad=" + badSide);
    }
    ok("smallmag-thunk-declines");
    Info bad = Info.constructor("SMALLMAGBAD", 9, new byte[] {Abi.REP_REF});
    Object badTag = new Con.W1(bad, 5L);
    Object zeroMagIp = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[2], 16));
    Object nullBacking = new Con.R1(INFO_IP, null);
    for (Object malformed : new Object[] {badTag, zeroMagIp, nullBacking}) {
      Fiber h1 = fiber();
      h1.r[0] = SENTINEL_R;
      check("smallmag-malformed-declines",
          !BigNatOps.integerAdd(h1, malformed, seven, INFO_IS, INFO_IP, INFO_IN)
              && h1.r[0] == SENTINEL_R, "malformed");
      Fiber h2 = fiber();
      h2.r[0] = SENTINEL_R;
      check("smallmag-malformed-declines-sub",
          !BigNatOps.integerSub(h2, seven, malformed, INFO_IS, INFO_IP, INFO_IN)
              && h2.r[0] == SENTINEL_R, "malformed");
      Fiber h3 = fiber();
      h3.r[0] = SENTINEL_R;
      check("smallmag-malformed-declines-mul",
          !BigNatOps.integerMul(h3, malformed, seven, INFO_IS, INFO_IP, INFO_IN)
              && h3.r[0] == SENTINEL_R, "malformed");
    }
    ok("smallmag-malformed-declines");
    // Zero divisors still decline with registers untouched.
    Object zero = conInteger(BigInteger.ZERO);
    Fiber z1 = fiber();
    z1.r[0] = SENTINEL_R;
    check("smallmag-divzero-declines",
        !BigNatOps.integerQuot(z1, seven, zero, INFO_IS, INFO_IP, INFO_IN)
            && z1.r[0] == SENTINEL_R, "quot-zero");
    Fiber z2 = fiber();
    z2.r[0] = SENTINEL_R;
    check("smallmag-reduce-zero-den-declines",
        !RealFastOps.reducePairToScratch(z2, seven, zero, INFO_IS, INFO_IP, INFO_IN)
            && z2.r[0] == SENTINEL_R, "reduce-zero-den");
    ok("smallmag-canonical-form");
    System.out.println("PASS RatioRationalFastOpsCheck");
  }
}
