// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Lane 5D (WO-RTS-BIGNAT-SUB2X) check triad for the {@link BigNatOps} fast
 * show radix conversion (reusable thread-local {@code ShowScratch}
 * {@code long[]}/{@code byte[]} decimal-chunk buffers plus the
 * {@code 10^18}/base-{@code 10^9} two-digit {@code DEC_PAIRS} lookup) and the
 * general medium-limb ({@code 4..31} limbs) {@code mul}/{@code sqr}/
 * {@code add}/{@code sub} fast paths.
 *
 * <p>Zero benchmark-specific special-casing (INV-QUAL-006): every threshold
 * exercised here is a general limb-count window ({@code 31/32} Karatsuba and
 * show-crossover boundaries), never a benchmark shape.
 *
 * <p>Every expectation is checked against a direct {@link BigInteger} oracle
 * (used only inside this test): zero divergence between the fast legs and
 * the oracle at every size. Three sections:
 *
 * <ul>
 *   <li>{@code +} positive: valid general, boundary, and sized
 *   {@code 0/1/2/4..31/>=32}-limb inputs across {@code mul}/{@code sqr}/
 *   {@code add}/{@code sub} (both {@code BigNat} and boxed
 *   {@code Integer} legs, all sign combinations) plus decimal
 *   {@code show} at every show-engine boundary.
 *   <li>{@code -} negative: corrupt/out-of-range/ill-typed inputs fail
 *   closed deterministically (subtract/divide underflow refusals, zero
 *   divisors, negative-magnitude construction, oversized/ill-typed show
 *   refusals) with zero throws past the documented contract, zero hangs,
 *   and zero silent miscompilation.
 *   <li>regression: the exact boundary shapes the Lane 5D legs could
 *   misrender or misroute ({@code 10^19-1}/{@code 10^18}/{@code 10^9}
 *   chunk splits, {@code 31}-vs-{@code 32}-limb crossover pairs,
 *   scratch-reuse interleavings, and signed-{@code long} fit boundaries).
 * </ul>
 *
 * <p>Standalone: no flags, no system properties, deterministic (fixed seed).
 * Run: {@code java -cp <rts-classes>:<this-class-dir> ghcjvm.rts.Wave42BigNatFastShowAndArithCheck}.
 * Prints one deterministic summary line; any mismatch throws.
 */
public final class Wave42BigNatFastShowAndArithCheck {
  private Wave42BigNatFastShowAndArithCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave42BigNatFastShowAndArithCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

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
    throw new AssertionError("Wave42BigNatFastShowAndArithCheck: not an Integer: " + o);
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

  /** Exactly-n-limb positive magnitude (top byte MSB set, top limb nonzero). */
  private static BigInteger sizedMag(int limbs, XorShift rng) {
    if (limbs <= 0) {
      return BigInteger.ZERO;
    }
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

  // ------------------------------------------------------------- regression

  /** Chunk-split boundaries the pair-table formatter must render exactly. */
  private static void regressionShowChunks() {
    BigInteger[] edges = {
      BigInteger.ZERO,
      BigInteger.ONE,
      BigInteger.valueOf(99L),
      BigInteger.valueOf(100L),
      BigInteger.valueOf(1_000_000_000L - 1), // 10^9 - 1 (half max)
      BigInteger.valueOf(1_000_000_000L), // 10^9 (half split)
      BigInteger.valueOf(1_000_000_000L + 1),
      new BigInteger("999999999999999999"), // 10^18 - 1 (remainder max)
      new BigInteger("1000000000000000000"), // 10^18 (top-digit step)
      new BigInteger("1000000000000000001"),
      new BigInteger("9999999999999999999"), // 10^19 - 1 (chunk max)
      new BigInteger("10000000000000000000"), // 10^19 (carry to 2 chunks)
      new BigInteger("123456789012345678901234567890"),
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE), // 2^64 - 1
      BigInteger.ONE.shiftLeft(64), // 2^64 (limb carry)
      BigInteger.ONE.shiftLeft(63), // 2^63 (signed-fit edge)
      BigInteger.ONE.shiftLeft(63).subtract(BigInteger.ONE), // 2^63 - 1
    };
    for (int i = 0; i < edges.length; i++) {
      BigInteger v = edges[i];
      String want = v.toString();
      long[] limbs = BigNatOps.bigIntegerToLimbs(v);
      check("regression-show-string-" + i, BigNatOps.decimalStringFromMag(limbs).equals(want));
      byte[] got = BigNatOps.decimalBytesFromMag(limbs);
      check("regression-show-bytes-" + i,
          new String(got, java.nio.charset.StandardCharsets.ISO_8859_1).equals(want));
      Object con = conInteger(v);
      byte[] boxed = BigNatOps.integerToStringBytes(con);
      check("regression-show-boxed-" + i,
          boxed != null
              && new String(boxed, java.nio.charset.StandardCharsets.ISO_8859_1).equals(want));
    }
    // Negative boxed show keeps the exact '-' prefix.
    Object neg = conInteger(new BigInteger("-123456789012345678901234567890"));
    byte[] nb = BigNatOps.integerToStringBytes(neg);
    check("regression-show-neg",
        nb != null && new String(nb, java.nio.charset.StandardCharsets.ISO_8859_1)
            .equals("-123456789012345678901234567890"));
  }

  /** 31-vs-32-limb crossover pairs: the medium legs must equal the oracle. */
  private static void regressionCrossovers() {
    XorShift rng = new XorShift(0x51AB5D5D5D5D5D5DL);
    int[][] pairs = {{31, 31}, {31, 32}, {32, 31}, {32, 32}, {32, 33}, {4, 31}, {5, 5}};
    for (int t = 0; t < pairs.length; t++) {
      BigInteger a = sizedMag(pairs[t][0], rng);
      BigInteger b = sizedMag(pairs[t][1], rng);
      if (a.compareTo(b) < 0) {
        BigInteger tmp = a;
        a = b;
        b = tmp;
      }
      Fiber f = fiber();
      check("regression-xo-bigadd-" + t, BigNatOps.bigNatAdd(f, BigNatOps.fromBigInteger(a),
          BigNatOps.fromBigInteger(b)));
      check("regression-xo-bigadd-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.add(b)));
      check("regression-xo-bigsub-" + t, BigNatOps.bigNatSub(f, BigNatOps.fromBigInteger(a),
          BigNatOps.fromBigInteger(b)));
      check("regression-xo-bigsub-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.subtract(b)));
      check("regression-xo-bigmul-" + t, BigNatOps.bigNatMul(f, BigNatOps.fromBigInteger(a),
          BigNatOps.fromBigInteger(b)));
      check("regression-xo-bigmul-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.multiply(b)));
      check("regression-xo-bigsqr-" + t,
          BigNatOps.bigNatSqr(f, BigNatOps.fromBigInteger(a)));
      check("regression-xo-bigsqr-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(a.multiply(a)));
      Object ca = conInteger(a);
      Object cb = conInteger(b);
      check("regression-xo-intadd-" + t,
          BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("regression-xo-intadd-v-" + t, decodeInteger(f.r[0]).equals(a.add(b)));
      check("regression-xo-intsub-" + t,
          BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("regression-xo-intsub-v-" + t, decodeInteger(f.r[0]).equals(a.subtract(b)));
      check("regression-xo-intmul-" + t,
          BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
      check("regression-xo-intmul-v-" + t, decodeInteger(f.r[0]).equals(a.multiply(b)));
      check("regression-xo-intsqr-" + t,
          BigNatOps.integerSqr(f, ca, INFO_IS, INFO_IP, INFO_IN));
      check("regression-xo-intsqr-v-" + t, decodeInteger(f.r[0]).equals(a.multiply(a)));
      // Show at the same crossover sizes (limb leg, D&C leg, BigInteger leg).
      for (int s = 0; s < 2; s++) {
        BigInteger v = s == 0 ? a : b;
        check("regression-xo-show-" + t + "-" + s,
            BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(v)).equals(v.toString()));
      }
    }
  }

  /** Scratch-reuse interleaving: stale buffers must never leak digits. */
  private static void regressionScratchInterleave() {
    XorShift rng = new XorShift(0x1EAF5EED1EAF5EEDL);
    int[] sizes = {31, 1, 31, 2, 32, 1, 8, 31, 3, 16, 1, 31};
    BigInteger[] vals = new BigInteger[sizes.length];
    for (int i = 0; i < sizes.length; i++) {
      vals[i] = sizedMag(sizes[i], rng);
    }
    for (int i = 0; i < vals.length; i++) {
      BigInteger v = vals[i];
      check("regression-interleave-" + i, BigNatOps.decimalStringFromMag(
          BigNatOps.bigIntegerToLimbs(v)).equals(v.toString()));
    }
    // Same values again: the second pass rents warm buffers and must agree.
    for (int i = 0; i < vals.length; i++) {
      BigInteger v = vals[i];
      check("regression-interleave-warm-" + i, BigNatOps.decimalStringFromMag(
          BigNatOps.bigIntegerToLimbs(v)).equals(v.toString()));
    }
  }

  /** Signed-long fit boundaries through the medium legs. */
  private static void regressionSignFits() {
    BigInteger p63 = BigInteger.ONE.shiftLeft(63);
    BigInteger[] fits = {
      BigInteger.valueOf(Long.MAX_VALUE), BigInteger.valueOf(Long.MIN_VALUE),
      p63, p63.subtract(BigInteger.ONE), p63.add(BigInteger.ONE),
      p63.negate(), p63.negate().subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(64), BigInteger.ONE.shiftLeft(64).negate(),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
    };
    for (int i = 0; i < fits.length; i++) {
      for (int j = 0; j < fits.length; j++) {
        BigInteger a = fits[i];
        BigInteger b = fits[j];
        Fiber f = fiber();
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        check("regression-fit-add-" + i + "-" + j,
            BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("regression-fit-add-v-" + i + "-" + j, decodeInteger(f.r[0]).equals(a.add(b)));
        check("regression-fit-sub-" + i + "-" + j,
            BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("regression-fit-sub-v-" + i + "-" + j, decodeInteger(f.r[0]).equals(a.subtract(b)));
        check("regression-fit-mul-" + i + "-" + j,
            BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("regression-fit-mul-v-" + i + "-" + j, decodeInteger(f.r[0]).equals(a.multiply(b)));
      }
      Fiber f = fiber();
      check("regression-fit-sqr-" + i,
          BigNatOps.integerSqr(f, conInteger(fits[i]), INFO_IS, INFO_IP, INFO_IN));
      check("regression-fit-sqr-v-" + i,
          decodeInteger(f.r[0]).equals(fits[i].multiply(fits[i])));
    }
  }

  // ------------------------------------------------------------------ plus

  /** General randomized differential vs BigInteger across the limb windows. */
  private static void positiveArithSweep() {
    XorShift rng = new XorShift(0x42C0FFEE42C0FFEEL);
    int[] sizes = {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 15, 16, 17, 24, 30, 31, 32, 33, 48, 64};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger ma = sizedMag(sizes[t], rng);
      BigInteger mb = sizedMag(sizes[(t * 7 + 3) % sizes.length], rng);
      // All four sign combinations.
      BigInteger[][] signs = {{ma, mb}, {ma.negate(), mb}, {ma, mb.negate()},
          {ma.negate(), mb.negate()}};
      for (int s = 0; s < signs.length; s++) {
        BigInteger a = signs[s][0];
        BigInteger b = signs[s][1];
        Fiber f = fiber();
        Object ca = conInteger(a);
        Object cb = conInteger(b);
        check("pos-intadd-" + t + "-" + s,
            BigNatOps.integerAdd(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-intadd-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.add(b)));
        check("pos-intsub-" + t + "-" + s,
            BigNatOps.integerSub(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-intsub-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.subtract(b)));
        check("pos-intmul-" + t + "-" + s,
            BigNatOps.integerMul(f, ca, cb, INFO_IS, INFO_IP, INFO_IN));
        check("pos-intmul-v-" + t + "-" + s, decodeInteger(f.r[0]).equals(a.multiply(b)));
      }
      // Unsigned BigNat legs on magnitudes (sub needs a >= b).
      BigInteger hi = ma.max(mb);
      BigInteger lo = ma.min(mb);
      Fiber f = fiber();
      check("pos-bigadd-" + t, BigNatOps.bigNatAdd(f, BigNatOps.fromBigInteger(ma),
          BigNatOps.fromBigInteger(mb)));
      check("pos-bigadd-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(ma.add(mb)));
      check("pos-bigsub-" + t, BigNatOps.bigNatSub(f, BigNatOps.fromBigInteger(hi),
          BigNatOps.fromBigInteger(lo)));
      check("pos-bigsub-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(hi.subtract(lo)));
      check("pos-bigmul-" + t, BigNatOps.bigNatMul(f, BigNatOps.fromBigInteger(ma),
          BigNatOps.fromBigInteger(mb)));
      check("pos-bigmul-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(ma.multiply(mb)));
      check("pos-bigsqr-" + t, BigNatOps.bigNatSqr(f, BigNatOps.fromBigInteger(ma)));
      check("pos-bigsqr-v-" + t,
          BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(ma.multiply(ma)));
      check("pos-intsqr-" + t,
          BigNatOps.integerSqr(f, conInteger(ma), INFO_IS, INFO_IP, INFO_IN));
      check("pos-intsqr-v-" + t, decodeInteger(f.r[0]).equals(ma.multiply(ma)));
      check("pos-intsqr-neg-" + t,
          BigNatOps.integerSqr(f, conInteger(ma.negate()), INFO_IS, INFO_IP, INFO_IN));
      check("pos-intsqr-neg-v-" + t, decodeInteger(f.r[0]).equals(ma.multiply(ma)));
    }
  }

  /** Show differential across every decimal-engine boundary. */
  private static void positiveShowSweep() {
    XorShift rng = new XorShift(0x5EED5EED5EED5EEDL);
    int[] sizes = {0, 1, 2, 3, 4, 5, 8, 9, 16, 17, 31, 32, 33, 64, 65, 127, 128, 129,
        255, 256, 257};
    for (int t = 0; t < sizes.length; t++) {
      BigInteger v = sizedMag(sizes[t], rng);
      String want = v.toString();
      check("pos-show-string-" + t,
          BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(v)).equals(want));
      byte[] got = BigNatOps.decimalBytesFromMag(BigNatOps.bigIntegerToLimbs(v));
      check("pos-show-bytes-" + t,
          new String(got, java.nio.charset.StandardCharsets.ISO_8859_1).equals(want));
      // All-ones (maximal carry chains) at the same size.
      BigInteger ones = sizes[t] == 0 ? BigInteger.ZERO
          : BigInteger.ONE.shiftLeft(sizes[t] * 64).subtract(BigInteger.ONE);
      check("pos-show-ones-" + t,
          BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(ones))
              .equals(ones.toString()));
      // Powers of two and neighbors (single-bit limbs) at the same size.
      if (sizes[t] > 0) {
        BigInteger p2 = BigInteger.ONE.shiftLeft(sizes[t] * 64 - 1);
        check("pos-show-pow2-" + t,
            BigNatOps.decimalStringFromMag(BigNatOps.bigIntegerToLimbs(p2))
                .equals(p2.toString()));
      }
    }
  }

  // ----------------------------------------------------------------- minus

  /** Refusal and adversarial inputs fail closed deterministically. */
  private static void negativeRefusals() {
    Fiber f = fiber();
    ByteArray one = BigNatOps.fromBigInteger(BigInteger.ONE);
    ByteArray two = BigNatOps.fromBigInteger(BigInteger.TWO);
    ByteArray zero = BigNatOps.fromBigInteger(BigInteger.ZERO);
    // Subtract underflow refuses (falls back to STG), never wraps.
    check("neg-sub-underflow", !BigNatOps.bigNatSub(f, one, two));
    check("neg-sub-unsafe-underflow", !BigNatOps.bigNatSubUnsafe(f, one, two));
    check("neg-sub-zero", BigNatOps.bigNatSub(f, one, one));
    check("neg-sub-zero-v",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ZERO));
    check("neg-sub-zero-shape", ((ByteArray) f.r[0]).length() == 0);
    // Zero divisors refuse on every division leg.
    check("neg-quot-zero", !BigNatOps.bigNatQuot(f, two, zero));
    check("neg-rem-zero", !BigNatOps.bigNatRem(f, two, zero));
    check("neg-quotrem-zero", !BigNatOps.bigNatQuotRem(f, two, zero));
    check("neg-intquot-zero",
        !BigNatOps.integerQuot(f, conInteger(BigInteger.TWO), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN));
    check("neg-intrem-zero",
        !BigNatOps.integerRem(f, conInteger(BigInteger.TWO), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN));
    // Negative magnitudes are not BigNat values: construction rejects.
    boolean threw = false;
    try {
      BigNatOps.fromBigInteger(BigInteger.valueOf(-1L));
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("neg-frombig-negative", threw);
    // Zero builds the canonical empty carrier.
    check("neg-frombig-zero-shape", BigNatOps.fromBigInteger(BigInteger.ZERO).length() == 0);
    // Oversized show refuses with null instead of materializing digits.
    BigInteger wide = BigInteger.ONE.shiftLeft(257 * 64);
    Object wideCon = conInteger(wide);
    check("neg-show-oversized", BigNatOps.integerToStringBytes(wideCon) == null);
    // Ill-typed show inputs refuse with null, never throw.
    check("neg-show-illtyped", BigNatOps.integerToStringBytes("not-an-integer") == null);
    check("neg-show-null", BigNatOps.integerToStringBytes(null) == null);
    check("neg-showlen-illtyped", BigNatOps.integerShowLength("not-an-integer") == -1L);
    // Zero shows as exactly "0" on every leg.
    check("neg-show-zero", BigNatOps.decimalStringFromMag(new long[0]).equals("0"));
    check("neg-show-zero-trimmed",
        BigNatOps.decimalStringFromMag(new long[] {0L, 0L}).equals("0"));
    check("neg-showlen-zero", BigNatOps.integerShowLength(conInteger(BigInteger.ZERO)) == 1L);
    // Mul/sqr by zero answer canonical zero on every leg.
    check("neg-bigmul-zero", BigNatOps.bigNatMul(f, two, zero));
    check("neg-bigmul-zero-v",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ZERO));
    check("neg-bigsqr-zero", BigNatOps.bigNatSqr(f, zero));
    check("neg-bigsqr-zero-v",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ZERO));
    check("neg-intmul-zero",
        BigNatOps.integerMul(f, conInteger(BigInteger.TWO), conInteger(BigInteger.ZERO),
            INFO_IS, INFO_IP, INFO_IN));
    check("neg-intmul-zero-v", decodeInteger(f.r[0]).equals(BigInteger.ZERO));
    // A 32-limb all-ones square (first BigInteger-crossover size) still
    // matches the oracle exactly through the crossover.
    BigInteger c32 = BigInteger.ONE.shiftLeft(2048).subtract(BigInteger.ONE);
    check("neg-sqr32", BigNatOps.bigNatSqr(f, BigNatOps.fromBigInteger(c32)));
    check("neg-sqr32-v",
        BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(c32.multiply(c32)));
  }

  public static void main(String[] args) {
    regressionShowChunks();
    regressionCrossovers();
    regressionScratchInterleave();
    regressionSignFits();
    positiveArithSweep();
    positiveShowSweep();
    negativeRefusals();

    System.out.println("Wave42BigNatFastShowAndArithCheck: " + checks + " checks passed");
  }
}
