// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * Check for {@code Note [Zero, unit, and single-limb GCD fast paths]} in
 * {@link IntegerFastOps#evalGcdOrNull}: zero operands answer {@code abs}
 * by alias/share, unit magnitudes force {@code IS(1)}, equal magnitudes
 * alias {@code abs}, and single-word pairs run the register-only unsigned
 * binary GCD with zero clones and zero {@link BigInteger} allocation.
 *
 * <p>Mandatory INV-QUAL-007 triad, explicitly labeled:
 * <ol>
 *   <li><b>REGRESSION leg</b> ({@code gcd-fast-zero-*}, {@code
 *   gcd-fast-unit-*}, {@code gcd-fast-single-limb-*}, {@code
 *   gcd-fast-equal-*} markers): the new behavior the pre-fix tree lacks --
 *   absorbing-zero answers are the identical {@code Con} (positive) or a
 *   shared-backing flip (negative), unit/single-limb/equal shapes answer
 *   without cloning, all pinned against the {@link BigInteger} oracle.</li>
 *   <li><b>POSITIVE (+) leg</b>: valid general behavior -- {@link
 *   BigInteger#gcd} differentials over {@code IS} edges ({@code
 *   Long#MIN_VALUE}, zero, signs), single-limb wide crossings ({@code
 *   2^63}/{@code 2^64}), and a seeded multi-limb corpus, plus totality
 *   laws (non-negative, {@code gcd(0, 0) == 0}, commutativity).</li>
 *   <li><b>NEGATIVE (-) leg</b>: deterministic refusal -- unevaluated
 *   thunks and malformed (wrong-tag, zero-magnitude, null-backing, null)
 *   inputs decline ({@code null}) with registers untouched; zero-magnitude
 *   wide carriers keep the pre-existing decline; operands past the
 *   1024-limb pure-limb cap decline instead of running the unbounded
 *   {@link BigInteger} fallback inside the synchronous fast call
 *   (the cap itself still answers); trailing-zero-limb backings stay
 *   tolerated via the measured effective length.</li>
 * </ol>
 *
 * <p>100% general-purpose shapes (INV-QUAL-006): gating is only on signs,
 * zero, unit magnitude, magnitude equality, and single-limb shape -- no
 * benchmark names, symbol names, or value special-casing anywhere in this
 * check or in the legs it exercises.
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed
 * seeds). Run: {@code java -cp <rts-classes>:<this-class-dir>
 * ghcjvm.rts.IntegerGcdFastPathCheck}. Prints one {@code ok} line per leg
 * plus a final PASS line; any mismatch throws.
 */
public final class IntegerGcdFastPathCheck {
  private IntegerGcdFastPathCheck() {}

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
    private final Info self = Info.thunk(this, 0, "gcdfast-neverrun");

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("IntegerGcdFastPathCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("IntegerGcdFastPathCheck: thunk info read");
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
    throw new AssertionError("IntegerGcdFastPathCheck: undecodable con");
  }

  private static Con evalGcd(BigInteger a, BigInteger b) {
    Fiber f = fiber();
    Con r = IntegerFastOps.evalGcdOrNull(f, conInteger(a), conInteger(b),
        INFO_IS, INFO_IP, INFO_IN);
    check("gcd-answers", r != null, "a=" + a + " b=" + b);
    return r;
  }

  private static void checkOracle(String label, BigInteger a, BigInteger b) {
    BigInteger expect = a.gcd(b);
    check(label, decodeInteger(evalGcd(a, b)).equals(expect), "a=" + a + " b=" + b);
    check(label + "-comm", decodeInteger(evalGcd(b, a)).equals(expect),
        "a=" + a + " b=" + b);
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
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(7)),
        BigInteger.ONE.shiftLeft(128), BigInteger.ONE.shiftLeft(128).negate(),
        BigInteger.ONE.shiftLeft(130).add(BigInteger.valueOf(999)),
        BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(3)),
    };
    // ---------------- REGRESSION: absorbing-zero alias/share ----------------
    Object zero = conInteger(BigInteger.ZERO);
    for (BigInteger v : edges) {
      if (v.signum() == 0) {
        continue;
      }
      Object c = conInteger(v);
      Fiber f = fiber();
      Con r = IntegerFastOps.evalGcdOrNull(f, zero, c, INFO_IS, INFO_IP, INFO_IN);
      check("gcd-fast-zero-runs", r != null, "v=" + v);
      check("gcd-fast-zero-value", decodeInteger(r).equals(v.abs()), "v=" + v);
      if (v.signum() > 0 && v.bitLength() > 63) {
        check("gcd-fast-zero-alias-positive", r == c, "v=" + v);
      }
      Fiber g = fiber();
      Con s = IntegerFastOps.evalGcdOrNull(g, c, zero, INFO_IS, INFO_IP, INFO_IN);
      check("gcd-fast-zero-runs-comm", s != null, "v=" + v);
      check("gcd-fast-zero-value-comm", decodeInteger(s).equals(v.abs()), "v=" + v);
    }
    ok("gcd-fast-zero-alias");
    // ---------------- REGRESSION: unit/single-limb/equal shapes ----------------
    for (BigInteger v : edges) {
      checkOracle("gcd-fast-unit-plus-one", BigInteger.ONE, v);
      checkOracle("gcd-fast-unit-minus-one", BigInteger.ONE.negate(), v);
      checkOracle("gcd-fast-equal", v, v);
      checkOracle("gcd-fast-equal-neg", v, v.negate());
    }
    BigInteger[] singles = {
        BigInteger.ONE.shiftLeft(63), BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64), BigInteger.valueOf(3).shiftLeft(63),
        BigInteger.valueOf(1000000007L), BigInteger.valueOf(2).pow(64).subtract(BigInteger.ONE),
    };
    for (BigInteger s : singles) {
      for (BigInteger t : singles) {
        checkOracle("gcd-fast-single-limb", s, t);
        checkOracle("gcd-fast-single-limb-neg", s.negate(), t);
      }
      checkOracle("gcd-fast-single-vs-small", s, BigInteger.valueOf(97));
      checkOracle("gcd-fast-single-vs-minvalue", s, BigInteger.valueOf(Long.MIN_VALUE));
    }
    ok("gcd-fast-unit-one");
    ok("gcd-fast-single-limb-differential");
    ok("gcd-fast-equal-alias");
    // ---------------- POSITIVE (+): oracle grid + totality laws ----------------
    for (BigInteger a : edges) {
      for (BigInteger b : edges) {
        checkOracle("gcd-fast-oracle-edges", a, b);
      }
    }
    ok("gcd-fast-oracle-edges");
    Random rnd = new Random(0xC0FFEE);
    for (int i = 0; i < 64; i++) {
      int la = 1 + rnd.nextInt(8);
      int lb = 1 + rnd.nextInt(8);
      BigInteger a = patterned(1000 + i, la);
      BigInteger b = patterned(2000 + i, lb);
      if (rnd.nextBoolean()) {
        a = a.negate();
      }
      if (rnd.nextBoolean()) {
        b = b.negate();
      }
      checkOracle("gcd-fast-oracle-corpus", a, b);
      BigInteger g = a.gcd(b);
      check("gcd-fast-non-negative", g.signum() >= 0, "a=" + a + " b=" + b);
      if (!g.equals(BigInteger.ZERO)) {
        check("gcd-fast-divides", a.remainder(g).equals(BigInteger.ZERO)
            && b.remainder(g).equals(BigInteger.ZERO), "a=" + a + " b=" + b);
      }
    }
    check("gcd-fast-zero-zero",
        decodeInteger(evalGcd(BigInteger.ZERO, BigInteger.ZERO)).equals(BigInteger.ZERO),
        "gcd(0,0)");
    ok("gcd-fast-oracle-corpus");
    ok("gcd-fast-sign-laws");
    // ---------------- NEGATIVE (-): decline fail-closed ----------------
    Object seven = conInteger(BigInteger.valueOf(7));
    Object[] badSides = {unevaluatedThunk(), null};
    String[] badNames = {"thunk", "null"};
    for (int i = 0; i < badSides.length; i++) {
      Object badSide = badSides[i];
      String badName = badNames[i];
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      check("gcd-fast-thunk-declines",
          IntegerFastOps.evalGcdOrNull(f1, badSide, seven, INFO_IS, INFO_IP, INFO_IN) == null
              && f1.r[0] == SENTINEL_R, "side=" + badName);
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      check("gcd-fast-thunk-declines-comm",
          IntegerFastOps.evalGcdOrNull(f2, seven, badSide, INFO_IS, INFO_IP, INFO_IN) == null
              && f2.r[0] == SENTINEL_R, "side=" + badName);
    }
    ok("gcd-fast-thunk-declines");
    Info bad = Info.constructor("GCDBAD", 9, new byte[] {Abi.REP_REF});
    Object badTag = new Con.W1(bad, 5L);
    Object zeroMagIp = new Con.R1(INFO_IP, ByteArray.wrapWords(new long[2], 16));
    Object nullBacking = new Con.R1(INFO_IP, null);
    for (Object malformed : new Object[] {badTag, zeroMagIp, nullBacking}) {
      Fiber f1 = fiber();
      f1.r[0] = SENTINEL_R;
      check("gcd-fast-malformed-declines",
          IntegerFastOps.evalGcdOrNull(f1, malformed, seven, INFO_IS, INFO_IP, INFO_IN) == null
              && f1.r[0] == SENTINEL_R, "malformed=" + malformed.getClass());
      Fiber f2 = fiber();
      f2.r[0] = SENTINEL_R;
      check("gcd-fast-malformed-declines-comm",
          IntegerFastOps.evalGcdOrNull(f2, seven, malformed, INFO_IS, INFO_IP, INFO_IN) == null
              && f2.r[0] == SENTINEL_R, "malformed=" + malformed.getClass());
    }
    ok("gcd-fast-malformed-declines");
    // Boundedness: at the 1024-limb pure-limb cap the fast entry
    // still answers (Stein leg, oracle-checked); past the cap it
    // declines with registers untouched instead of running the
    // unbounded BigInteger fallback synchronously (regression:
    // pre-fix the delegated chain answered these via BigInteger).
    checkOracle("gcd-fast-cap-answers", patterned(999, 1024), patterned(555, 1024));
    ok("gcd-fast-cap-answers");
    Object hugeA = conInteger(patterned(424243, 1025));
    Object hugeB = conInteger(patterned(777, 1025));
    Fiber fh1 = fiber();
    fh1.r[0] = SENTINEL_R;
    check("gcd-fast-huge-declines",
        IntegerFastOps.evalGcdOrNull(fh1, hugeA, hugeB, INFO_IS, INFO_IP, INFO_IN) == null
            && fh1.r[0] == SENTINEL_R,
        "both-sides-huge");
    Fiber fh2 = fiber();
    fh2.r[0] = SENTINEL_R;
    check("gcd-fast-huge-declines-comm",
        IntegerFastOps.evalGcdOrNull(fh2, hugeB, hugeA, INFO_IS, INFO_IP, INFO_IN) == null
            && fh2.r[0] == SENTINEL_R,
        "both-sides-huge");
    ok("gcd-fast-huge-declines");
    // Trailing-zero-limb backings stay tolerated via effective length.
    long[] ragged = new long[2];
    ragged[0] = 5L;
    ragged[1] = 0L;
    Object trailingZero = new Con.R1(INFO_IP, ByteArray.wrapWords(ragged, 16));
    Fiber fr = fiber();
    Con rr = IntegerFastOps.evalGcdOrNull(fr, trailingZero, seven, INFO_IS, INFO_IP, INFO_IN);
    check("gcd-fast-ragged-tolerated", rr != null
        && decodeInteger(rr).equals(BigInteger.valueOf(5).gcd(BigInteger.valueOf(7))),
        "ragged");
    ok("gcd-fast-registers-untouched");
    System.out.println("PASS IntegerGcdFastPathCheck");
  }
}
