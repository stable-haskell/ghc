// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * Lane rts-gcd-dedup check for the single-copy GCD repair in {@link BigNatOps}.
 *
 * <p>The pure-limb Stein GCD used to pay two allocations per operand on the
 * {@code integerGcd} path: one {@code magLimbsCons} copy plus one
 * {@code Arrays.copyOf} working pair inside {@code gcdLimbsPure}. The repair
 * adds a caller-owned leg ({@link BigNatOps#gcdLimbsOwned}) that reduces the
 * allocation-side arrays in place, sharing one in-place core with the
 * non-mutating borrowed leg ({@link BigNatOps#gcdLimbsPure}). Sites that read
 * the magnitudes after the GCD (LCM exact division/multiply, the rational
 * normalizer, over-long staged limbs) deliberately keep the borrowed leg.
 *
 * <p>Every expectation is checked against a direct {@link BigInteger} oracle
 * (used only inside this test). Three sections:
 *
 * <ul>
 *   <li>regression: the owned leg agrees with the borrowed leg and the
 *   oracle on the exact shapes the dedup touches (multi-limb Stein loop,
 *   equal/unequal lengths, powers of two, zero legs), and the borrowed
 *   leg still refuses to mutate its inputs.
 *   <li>{@code +} positive: valid general and boundary inputs across
 *   {@code integerGcd}, {@code naturalGcd}, {@code bigNatGcd},
 *   {@code integerLcm}, and {@code naturalLcm} (signs, zeros, 1-9 limb
 *   magnitudes, wide fallback shapes) match the oracle.
 *   <li>{@code -} negative: over-cap shapes decline the pure legs
 *   ({@code null}, no throw, no hang) while the public entries fall back
 *   to the oracle result; {@code gcd(0, 0)} stays total.
 * </ul>
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed seed).
 * Run: {@code java -cp <rts-classes>:<this-class-dir> ghcjvm.rts.GcdDedupCheck}.
 * Prints one deterministic summary line; any mismatch throws.
 */
public final class GcdDedupCheck {
  private GcdDedupCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("GcdDedupCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static final Info INFO_NS = Info.constructor("NS", 1, new byte[] {Abi.REP_WORD});
  private static final Info INFO_NB = Info.constructor("NB", 2, new byte[] {Abi.REP_REF});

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
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new AssertionError("GcdDedupCheck: not an Integer: " + o);
  }

  private static Object conNatural(BigInteger v) {
    if (v.bitLength() <= 64) {
      return new Con.W1(INFO_NS, v.longValue());
    }
    return new Con.R1(INFO_NB, BigNatOps.fromBigInteger(v));
  }

  private static BigInteger decodeNatural(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info.tag == 1) {
      return BigNatOps.unsignedWordToBigInteger(w.w0);
    }
    if (c instanceof Con.R1 r && c.info.tag == 2 && r.r0 instanceof ByteArray ba) {
      return BigNatOps.toBigInteger(ba);
    }
    throw new AssertionError("GcdDedupCheck: not a Natural: " + o);
  }

  /** Deterministic 64-bit xorshift; fixed seed, no platform dependence. */
  private static final class XorShift {
    private long s;
    XorShift(long seed) {
      s = seed != 0L ? seed : 0x9E3779B97F4A7C15L;
    }
    long next() {
      long x = s;
      x ^= x << 13;
      x ^= x >>> 7;
      x ^= x << 17;
      s = x;
      return x;
    }
  }

  private static BigInteger limbBig(int limbs, long seed) {
    XorShift rng = new XorShift(seed);
    byte[] be = new byte[limbs * 8];
    for (int i = 0; i < be.length; i++) {
      be[i] = (byte) rng.next();
    }
    be[0] = (byte) (be[0] | 0x80);
    BigInteger v = new BigInteger(1, be);
    int have = (v.bitLength() + 63) / 64;
    if (have < limbs) {
      v = v.add(BigInteger.ONE.shiftLeft((limbs - 1) * 64));
    }
    return v;
  }

  private static boolean limbsEqual(long[] a, long[] b) {
    return Arrays.equals(a, b);
  }

  // ---------------------------------------------------------- regression
  // The exact shapes the dedup touches: owned-vs-borrowed-vs-oracle
  // agreement, borrowed-leg immutability, owned zero-leg identity.

  private static void regressionOwnedParity() {
    BigInteger[] mags = {
        BigInteger.ZERO,
        BigInteger.ONE,
        BigInteger.TWO,
        BigInteger.valueOf(3L),
        BigInteger.valueOf(42L),
        BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(64),
        BigInteger.ONE.shiftLeft(65),
        BigInteger.ONE.shiftLeft(128).add(BigInteger.valueOf(7L)),
        limbBig(3, 0x31L),
        limbBig(4, 0x34L),
        limbBig(5, 0x35L),
        limbBig(9, 0x39L),
        limbBig(33, 0x21L),
        BigInteger.ONE.shiftLeft(2048).subtract(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(4096),
        BigInteger.ONE.shiftLeft(2048),
    };
    for (int i = 0; i < mags.length; i++) {
      for (int j = 0; j < mags.length; j++) {
        BigInteger a = mags[i];
        BigInteger b = mags[j];
        BigInteger want = a.gcd(b);
        long[] la = BigNatOps.bigIntegerToLimbs(a);
        long[] lb = BigNatOps.bigIntegerToLimbs(b);
        long[] pure = BigNatOps.gcdLimbsPure(la, la.length, lb, lb.length);
        long[] owned = BigNatOps.gcdLimbsOwned(
            BigNatOps.bigIntegerToLimbs(a),
            BigNatOps.bigIntegerToLimbs(a).length,
            BigNatOps.bigIntegerToLimbs(b),
            BigNatOps.bigIntegerToLimbs(b).length);
        BigInteger gotPure = pure.length == 0
            ? BigInteger.ZERO : new BigInteger(1, beBytes(pure));
        BigInteger gotOwned = owned.length == 0
            ? BigInteger.ZERO : new BigInteger(1, beBytes(owned));
        check("regression-owned-pure-agree-" + i + "-" + j,
            limbsEqual(trim(pure), trim(owned)));
        check("regression-owned-oracle-" + i + "-" + j, gotOwned.equals(want));
        check("regression-pure-oracle-" + i + "-" + j, gotPure.equals(want));
      }
    }
  }

  private static void regressionPureImmutable() {
    BigInteger[] mags = {
        limbBig(3, 0xA3L), limbBig(5, 0xA5L), limbBig(9, 0xA9L),
        BigInteger.ONE.shiftLeft(65), BigInteger.ONE.shiftLeft(130).add(BigInteger.ONE),
    };
    for (int i = 0; i < mags.length; i++) {
      for (int j = 0; j < mags.length; j++) {
        long[] la = BigNatOps.bigIntegerToLimbs(mags[i]);
        long[] lb = BigNatOps.bigIntegerToLimbs(mags[j]);
        long[] sa = la.clone();
        long[] sb = lb.clone();
        BigNatOps.gcdLimbsPure(la, la.length, lb, lb.length);
        check("regression-pure-immutable-a-" + i + "-" + j, limbsEqual(la, sa));
        check("regression-pure-immutable-b-" + i + "-" + j, limbsEqual(lb, sb));
      }
    }
  }

  private static void regressionOwnedZeroLegIdentity() {
    long[] b = BigNatOps.bigIntegerToLimbs(limbBig(5, 0xB5L));
    long[] g = BigNatOps.gcdLimbsOwned(new long[0], 0, b, b.length);
    check("regression-owned-zero-identity", g == b);
    long[] a = BigNatOps.bigIntegerToLimbs(limbBig(4, 0xB4L));
    long[] h = BigNatOps.gcdLimbsOwned(a, a.length, new long[0], 0);
    check("regression-owned-zero-identity-r", h == a);
    long[] e = BigNatOps.gcdLimbsOwned(new long[0], 0, new long[0], 0);
    check("regression-owned-zero-zero", e.length == 0);
    // Borrowed zero legs copy exactly once (fresh array, equal content).
    long[] p = BigNatOps.gcdLimbsPure(new long[0], 0, b, b.length);
    check("regression-pure-zero-copy", p != b && limbsEqual(trim(p), trim(b)));
  }

  private static void regressionOwnedConsumesBuffers() {
    // 2^65 vs 2^66: stripping the shared factor of two visibly rewrites
    // the caller's arrays, proving the working buffers ARE the inputs.
    long[] a = {0L, 2L};
    long[] b = {0L, 0L, 4L};
    long[] g = BigNatOps.gcdLimbsOwned(a, 2, b, 3);
    check("regression-owned-result", new BigInteger(1, beBytes(g))
        .equals(BigInteger.ONE.shiftLeft(65)));
    check("regression-owned-consumed", a[0] != 0L || a[1] != 2L || b[0] != 0L);
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveIntegerGcd() {
    BigInteger[] vals = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.TWO.negate(), BigInteger.valueOf(42L),
        BigInteger.valueOf(-42L), BigInteger.valueOf(Long.MAX_VALUE),
        BigInteger.valueOf(Long.MIN_VALUE),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).negate(),
        BigInteger.ONE.shiftLeft(65).add(BigInteger.valueOf(3L)),
        limbBig(3, 0xC3L), limbBig(3, 0xC4L).negate(),
        limbBig(5, 0xC5L), limbBig(9, 0xC9L).negate(),
        limbBig(33, 0x2DL),
    };
    for (int i = 0; i < vals.length; i++) {
      for (int j = 0; j < vals.length; j++) {
        BigInteger a = vals[i];
        BigInteger b = vals[j];
        Fiber f = fiber();
        check("pos-gcd-runs-" + i + "-" + j,
            BigNatOps.integerGcd(f, conInteger(a), conInteger(b),
                INFO_IS, INFO_IP, INFO_IN));
        check("pos-gcd-" + i + "-" + j, decodeInteger(f.r[0]).equals(a.gcd(b)));
      }
    }
  }

  private static void positiveNaturalAndBigNatGcd() {
    BigInteger[] vals = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.TWO,
        BigInteger.valueOf(42L),
        BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(65),
        limbBig(3, 0xD3L), limbBig(5, 0xD5L), limbBig(9, 0xD9L),
        limbBig(33, 0x2BL),
    };
    for (int i = 0; i < vals.length; i++) {
      for (int j = 0; j < vals.length; j++) {
        BigInteger a = vals[i];
        BigInteger b = vals[j];
        Fiber f = fiber();
        check("pos-ngcd-runs-" + i + "-" + j,
            BigNatOps.naturalGcd(f, conNatural(a), conNatural(b), INFO_NS, INFO_NB));
        check("pos-ngcd-" + i + "-" + j, decodeNatural(f.r[0]).equals(a.gcd(b)));
        Fiber g = fiber();
        check("pos-bignat-gcd-runs-" + i + "-" + j,
            BigNatOps.bigNatGcd(g, BigNatOps.fromBigInteger(a), BigNatOps.fromBigInteger(b)));
        check("pos-bignat-gcd-is-bytes-" + i + "-" + j, g.r[0] instanceof ByteArray);
        ByteArray packed = (ByteArray) g.r[0];
        BigInteger got = packed.length() == 0
            ? BigInteger.ZERO : BigNatOps.toBigInteger(packed);
        check("pos-bignat-gcd-" + i + "-" + j, got.equals(a.gcd(b)));
      }
    }
  }

  private static void positiveLcmStaysExact() {
    // LCM legs reuse the magnitudes after the GCD: they pin the retained
    // borrowed leg and prove no aliasing leak from the owned migration.
    BigInteger[] vals = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.ONE.negate(),
        BigInteger.valueOf(12L), BigInteger.valueOf(-18L),
        BigInteger.ONE.shiftLeft(65), limbBig(3, 0xE3L), limbBig(4, 0xE4L),
    };
    for (int i = 0; i < vals.length; i++) {
      for (int j = 0; j < vals.length; j++) {
        BigInteger a = vals[i];
        BigInteger b = vals[j];
        BigInteger g = a.gcd(b);
        BigInteger want = g.equals(BigInteger.ZERO)
            ? BigInteger.ZERO
            : a.divide(g).multiply(b).abs();
        Fiber f = fiber();
        check("pos-lcm-runs-" + i + "-" + j,
            BigNatOps.integerLcm(f, conInteger(a), conInteger(b),
                INFO_IS, INFO_IP, INFO_IN));
        check("pos-lcm-" + i + "-" + j, decodeInteger(f.r[0]).equals(want));
      }
    }
    BigInteger[] nats = {
        BigInteger.ZERO, BigInteger.ONE, BigInteger.valueOf(12L),
        BigInteger.valueOf(18L), BigInteger.ONE.shiftLeft(65), limbBig(3, 0xE5L),
    };
    for (int i = 0; i < nats.length; i++) {
      for (int j = 0; j < nats.length; j++) {
        BigInteger a = nats[i];
        BigInteger b = nats[j];
        BigInteger g = a.gcd(b);
        BigInteger want = g.equals(BigInteger.ZERO)
            ? BigInteger.ZERO : a.divide(g).multiply(b);
        Fiber f = fiber();
        check("pos-nlcm-runs-" + i + "-" + j,
            BigNatOps.naturalLcm(f, conNatural(a), conNatural(b), INFO_NS, INFO_NB));
        check("pos-nlcm-" + i + "-" + j, decodeNatural(f.r[0]).equals(want));
      }
    }
  }

  // ---------------------------------------------------------- negative (-)

  private static void negativeOverCap() {
    // Over-cap shapes decline the pure legs (null, no throw, no hang);
    // the public entries still answer via the fallback.
    BigInteger wide1 = limbBig(1100, 0xF1L);
    BigInteger wide2 = limbBig(1099, 0xF2L);
    long[] la = BigNatOps.bigIntegerToLimbs(wide1);
    long[] lb = BigNatOps.bigIntegerToLimbs(wide2);
    check("neg-pure-overcap-null", BigNatOps.gcdLimbsPure(la, la.length, lb, lb.length) == null);
    check("neg-owned-overcap-null",
        BigNatOps.gcdLimbsOwned(la.clone(), la.length, lb.clone(), lb.length) == null);
    Fiber f = fiber();
    check("neg-wide-gcd-fallback",
        BigNatOps.integerGcd(f, conInteger(wide1), conInteger(wide2),
            INFO_IS, INFO_IP, INFO_IN)
            && decodeInteger(f.r[0]).equals(wide1.gcd(wide2)));
    check("neg-gcd-zero-zero-runs",
        BigNatOps.integerGcd(fiber(), conInteger(BigInteger.ZERO),
            conInteger(BigInteger.ZERO), INFO_IS, INFO_IP, INFO_IN));
  }

  // ------------------------------------------------------------- helpers

  private static long[] trim(long[] limbs) {
    int n = limbs.length;
    while (n > 0 && limbs[n - 1] == 0L) {
      n--;
    }
    return Arrays.copyOf(limbs, n);
  }

  private static byte[] beBytes(long[] limbs) {
    if (limbs.length == 0) {
      return new byte[] {0};
    }
    byte[] be = new byte[limbs.length * 8];
    for (int i = 0; i < limbs.length; i++) {
      long w = limbs[i];
      for (int k = 0; k < 8; k++) {
        be[(limbs.length - 1 - i) * 8 + k] = (byte) (w >>> (56 - 8 * k));
      }
    }
    int s = 0;
    while (s < be.length - 1 && be[s] == 0) {
      s++;
    }
    return Arrays.copyOfRange(be, s, be.length);
  }

  public static void main(String[] args) {
    regressionOwnedParity();
    regressionPureImmutable();
    regressionOwnedZeroLegIdentity();
    regressionOwnedConsumesBuffers();
    positiveIntegerGcd();
    positiveNaturalAndBigNatGcd();
    positiveLcmStaysExact();
    negativeOverCap();
    System.out.println("GcdDedupCheck: " + checks + " checks passed");
  }
}
