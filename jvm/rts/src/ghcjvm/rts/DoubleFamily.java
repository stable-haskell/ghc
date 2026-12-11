// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Phase-2 perf {@code Double#}/{@code Float#} fast helpers: fused
 * NaN/subnormal classification, scalar (array-free) decode, pinned
 * encode delegation, and direct {@link Math} transcendentals.
 *
 * <p>Note [W278 Fused Float Classify and Scalar Decode]: the former
 * per-predicate shape re-extracted exponent and fraction for every
 * question ({@code isNaN}, {@code isInfinite}, ...) and Haskell
 * {@code decodeFloat} ports materialized boxes/arrays for the
 * {@code (mantissa, exponent)} pair. Here {@link #doubleClass} /
 * {@link #floatClass} extract once and return the packed class+sign,
 * decode returns each scalar independently (no allocation, loop only
 * on the subnormal normalize path, bounded by 52/23 iterations), and
 * encode delegates to {@link PrimFloatEncodeOps} so the pinned
 * convert-then-scale single rounding (including the {@code INT64_MIN}
 * wrap) is never reimplemented divergently. Transcendentals are direct
 * {@code Math.*} calls on primitives: no {@code Double}/{@code Float}
 * boxing, no streams, no arrays.
 *
 * <p>Decode mirrors pinned {@code StgPrimFloat.c}
 * {@code __decodeDouble_Int64}/{@code __decodeFloat_Int} exactly as
 * emitted by the compiler families: zero (either sign) decodes to
 * {@code (0, 0)}; normals gain the hidden bit; subnormals normalize;
 * infinity/NaN take the normal mechanical path. Pure leaf helpers:
 * no Haskell state (INV-STACK-001..004).
 */
public final class DoubleFamily {
  private DoubleFamily() {}

  /** Packed class codes (low 3 bits); bit 3 is the sign. */
  public static final int ZERO = 0, SUBNORMAL = 1, NORMAL = 2, INFINITE = 3, NAN = 4;
  private static final int SIGN = 8;

  /** Fused binary64 class+sign from one exponent/fraction extraction. */
  public static int doubleClass(long bits) {
    long mag = bits & 0x7FFFFFFFFFFFFFFFL;
    int exp = (int) (mag >>> 52);
    int cls;
    if (exp == 0x7FF) {
      cls = (mag & 0xFFFFFFFFFFFFFL) == 0L ? INFINITE : NAN;
    } else if (exp == 0) {
      cls = mag == 0L ? ZERO : SUBNORMAL;
    } else {
      cls = NORMAL;
    }
    return cls | (bits < 0 ? SIGN : 0);
  }

  /** Fused binary32 class+sign from one exponent/fraction extraction. */
  public static int floatClass(int bits) {
    int mag = bits & 0x7FFFFFFF;
    int exp = mag >>> 23;
    int cls;
    if (exp == 0xFF) {
      cls = (mag & 0x7FFFFF) == 0 ? INFINITE : NAN;
    } else if (exp == 0) {
      cls = mag == 0 ? ZERO : SUBNORMAL;
    } else {
      cls = NORMAL;
    }
    return cls | (bits < 0 ? SIGN : 0);
  }

  /*
   * Note [W290 FP Scalar Lane Conversion Elimination]
   *
   * <p>The Haskell carrier for {@code Double#} is raw {@code long} bits and
   * for {@code Float#} zero-extended raw {@code int} bits, so the predicate
   * fast paths take the carrier directly: {@link #isNaNBits(long)},
   * {@link #isSubnormalBits(long)}, {@link #isFiniteBits(long)} and the
   * {@code *F(int)} float mirrors classify via one {@link #doubleClass} /
   * {@link #floatClass} extraction with zero {@code longBitsToDouble} /
   * {@code doubleToRawLongBits} (or {@code intBitsToFloat} /
   * {@code floatToRawIntBits}) round trip. Previously only the
   * {@code double}-value predicates existed, so every carrier caller paid
   * that identity round trip (and the float side had no bits predicate at
   * all). The value overloads keep their API and verdicts bit-for-bit by
   * delegating through the single intrinsic conversion. No payload, sign,
   * or subnormal verdict changes: classification still reads the raw bits.
   */
  /** Raw-bits carrier predicate: classifies {@code bits} with no conversion. */
  public static boolean isNaNBits(long bits) {
    return (doubleClass(bits) & 7) == NAN;
  }

  /** Raw-bits carrier predicate: classifies {@code bits} with no conversion. */
  public static boolean isSubnormalBits(long bits) {
    return (doubleClass(bits) & 7) == SUBNORMAL;
  }

  /** Raw-bits carrier predicate: classifies {@code bits} with no conversion. */
  public static boolean isFiniteBits(long bits) {
    int c = doubleClass(bits) & 7;
    return c != INFINITE && c != NAN;
  }

  public static boolean isNaNBits(double bits) {
    return isNaNBits(Double.doubleToRawLongBits(bits));
  }

  public static boolean isSubnormalBits(double bits) {
    return isSubnormalBits(Double.doubleToRawLongBits(bits));
  }

  public static boolean isFiniteBits(double bits) {
    return isFiniteBits(Double.doubleToRawLongBits(bits));
  }

  /** Raw {@code int} carrier predicate for {@code Float#}: no conversion. */
  public static boolean isNaNBitsF(int bits) {
    return (floatClass(bits) & 7) == NAN;
  }

  /** Raw {@code int} carrier predicate for {@code Float#}: no conversion. */
  public static boolean isSubnormalBitsF(int bits) {
    return (floatClass(bits) & 7) == SUBNORMAL;
  }

  /** Raw {@code int} carrier predicate for {@code Float#}: no conversion. */
  public static boolean isFiniteBitsF(int bits) {
    int c = floatClass(bits) & 7;
    return c != INFINITE && c != NAN;
  }

  public static boolean isNaNBitsF(float bits) {
    return isNaNBitsF(Float.floatToRawIntBits(bits));
  }

  public static boolean isSubnormalBitsF(float bits) {
    return isSubnormalBitsF(Float.floatToRawIntBits(bits));
  }

  public static boolean isFiniteBitsF(float bits) {
    return isFiniteBitsF(Float.floatToRawIntBits(bits));
  }

  /** Bit-exact negation/absoluteness on raw bits (NaN payloads kept). */
  public static long negateBits(long bits) { return bits ^ Long.MIN_VALUE; }
  public static long absBits(long bits) { return bits & Long.MAX_VALUE; }
  public static int negateBitsF(int bits) { return bits ^ Integer.MIN_VALUE; }
  public static int absBitsF(int bits) { return bits & Integer.MAX_VALUE; }

  /** Signed mantissa of {@code __decodeDouble_Int64}; zero decodes to 0. */
  public static long decodeDoubleMantissa(long bits) {
    long mag = bits & 0x7FFFFFFFFFFFFFFFL;
    if (mag == 0L) return 0L;
    long m = mag & 0xFFFFFFFFFFFFFL;
    if (((mag >>> 52) & 0x7FFL) != 0L) m |= 1L << 52;
    else { while ((m & (1L << 52)) == 0L) m <<= 1; }
    return bits < 0 ? -m : m;
  }

  /** Exponent of {@code __decodeDouble_Int64}; zero decodes to 0. */
  public static long decodeDoubleExponent(long bits) {
    long mag = bits & 0x7FFFFFFFFFFFFFFFL;
    if (mag == 0L) return 0L;
    long e = ((mag >>> 52) & 0x7FFL) - 1075L;
    if (e == -1075L) { // subnormal: pinned loop shifts mantissa up, exp down
      long m = mag & 0xFFFFFFFFFFFFFL;
      e++;
      while ((m & (1L << 52)) == 0L) { m <<= 1; e--; }
    }
    return e;
  }

  /** Signed mantissa of {@code __decodeFloat_Int}; zero decodes to 0. */
  public static int decodeFloatMantissa(int bits) {
    int mag = bits & 0x7FFFFFFF;
    if (mag == 0) return 0;
    int m = mag & 0x7FFFFF;
    if ((mag >>> 23) != 0) m |= 1 << 23;
    else { while ((m & (1 << 23)) == 0) m <<= 1; }
    return bits < 0 ? -m : m;
  }

  /** Exponent of {@code __decodeFloat_Int}; zero decodes to 0. */
  public static int decodeFloatExponent(int bits) {
    int mag = bits & 0x7FFFFFFF;
    if (mag == 0) return 0;
    int e = (mag >>> 23) - 150;
    if (e == -150) {
      int m = mag & 0x7FFFFF;
      e++;
      while ((m & (1 << 23)) == 0) { m <<= 1; e--; }
    }
    return e;
  }

  // Encode: pinned convert-then-scale in PrimFloatEncodeOps (never fused).
  public static double intEncodeDouble(long m, long e) { return PrimFloatEncodeOps.intEncodeDouble(m, e); }
  public static double wordEncodeDouble(long m, long e) { return PrimFloatEncodeOps.wordEncodeDouble(m, e); }
  public static float intEncodeFloat(long m, long e) { return PrimFloatEncodeOps.intEncodeFloat(m, e); }
  public static float wordEncodeFloat(long m, long e) { return PrimFloatEncodeOps.wordEncodeFloat(m, e); }
  public static double rintDouble(double d) { return PrimFloatEncodeOps.rintDouble(d); }
  public static float rintFloat(float f) { return PrimFloatEncodeOps.rintFloat(f); }

  // Transcendentals: direct primitive Math intrinsics, no boxing.
  public static double exp(double x) { return Math.exp(x); }
  public static double log(double x) { return Math.log(x); }
  public static double log10(double x) { return Math.log10(x); }
  public static double sin(double x) { return Math.sin(x); }
  public static double cos(double x) { return Math.cos(x); }
  public static double tan(double x) { return Math.tan(x); }
  public static double asin(double x) { return Math.asin(x); }
  public static double acos(double x) { return Math.acos(x); }
  public static double atan(double x) { return Math.atan(x); }
  public static double atan2(double y, double x) { return Math.atan2(y, x); }
  public static double sinh(double x) { return Math.sinh(x); }
  public static double cosh(double x) { return Math.cosh(x); }
  public static double tanh(double x) { return Math.tanh(x); }
  public static double sqrt(double x) { return Math.sqrt(x); }
  public static double pow(double x, double y) { return Math.pow(x, y); }
  public static double expm1(double x) { return Math.expm1(x); }
  public static double log1p(double x) { return Math.log1p(x); }
  public static double hypot(double x, double y) { return Math.hypot(x, y); }
  public static float expF(float x) { return (float) Math.exp(x); }
  public static float logF(float x) { return (float) Math.log(x); }
  public static float sinF(float x) { return (float) Math.sin(x); }
  public static float cosF(float x) { return (float) Math.cos(x); }
  public static float tanF(float x) { return (float) Math.tan(x); }
  public static float sqrtF(float x) { return (float) Math.sqrt(x); }
  public static float powF(float x, float y) { return (float) Math.pow(x, y); }
}
