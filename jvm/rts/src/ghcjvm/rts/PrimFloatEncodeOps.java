// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Machine-word {@code Double#}/{@code Float#} constructors over an
 * {@code (Int#/Word# mantissa, Int# exponent)} pair, mirroring the pinned
 * GHC RTS helpers {@code __int_encodeDouble}, {@code __word_encodeDouble},
 * {@code __int_encodeFloat}, {@code __word_encodeFloat}
 * ({@code rts/StgPrimFloat.c:51-133}, {@code rts/include/rts/PrimFloat.h:14-19}).
 *
 * <p>Pinned semantics (never improvise; order is load-bearing):
 *
 * <ol>
 *   <li>Convert the mantissa to result precision first (single
 *       round-to-nearest-even of the exact integer magnitude).
 *   <li>Scale with {@code ldexp} (here {@link Math#scalb}, which is the same
 *       correctly-rounded radix-2 operation), after saturating the 64-bit
 *       exponent into C {@code int} range ({@code #15271}).
 *   <li>On the signed path, reapply the sign <em>after</em> scaling, so a
 *       negative underflow yields signed zero ({@code -0.0}), never
 *       positive zero.
 * </ol>
 *
 * <p>The two conversion roundings are observable: a single exact-rational
 * parse of {@code mantissa * 2^exponent} can round differently from the
 * native convert-then-scale sequence, so an implementation must never fuse
 * the two steps (witness pinned in {@code PrimFloatEncodeCheck}).
 *
 * <p>Unsigned-64 conversion rounds correctly (round-to-nearest-even of the
 * exact {@code 0..2^64-1} magnitude):
 *
 * <ul>
 *   <li>{@code double}: values below {@code 2^63} use the JLS
 *       correctly-rounded {@code long}-to-{@code double} conversion; values
 *       at or above {@code 2^63} split into exact high/low 32-bit halves
 *       whose exact sum is the magnitude, so the single floating-point
 *       addition is the correctly-rounded result.
 *   <li>{@code float}: values below {@code 2^63} use the JLS
 *       correctly-rounded {@code long}-to-{@code float} conversion; values
 *       at or above {@code 2^63} round the exact 64-bit pattern with an
 *       explicit guard/round/sticky pass over the low 40 bits. A
 *       {@code (float)(double)} detour is <em>wrong</em> here (double
 *       rounding: e.g. {@code 2^63+2^39+1} would yield {@code 2^63f}
 *       instead of {@code 2^63f+2^40f}), so the exact-bits path is
 *       mandatory, not an optimization.
 * </ul>
 *
 * <p>{@code INT64_MIN} boundary: the pinned C code computes
 * {@code (StgDouble)__abs(j)} where {@code __abs(INT64_MIN)} wraps to
 * {@code INT64_MIN} itself (still negative), so the converted value stays
 * negative ({@code -2^63}, exactly representable in both precisions);
 * {@code ldexp} scales that negative value and the trailing
 * {@code if (j < 0) r = -r} negates it to POSITIVE. This port implements
 * exactly that convert/scale/sign order. The pinned-native capture over
 * {@code tests/primops/fixtures/primfloatencode/primfloatencode-native.txt}
 * (sha256 {@code c0b4e72a8e9ff4d22a54505d8ab0bba1858f228aebee481e9b1b3f24b558ed90},
 * 86 lanes) confirms it: lanes 15/16/17/18 are
 * {@code +2^63/+2^64/+0/+inf} (lane 15 bit-identical to lane 14) and lanes
 * 62/63/64 are {@code +2^63f/+0/+inf}. Any disagreement is evidence about
 * the pinned toolchain, never a cue to weaken a row — no silent weakening.
 *
 * <p>Java-stack discipline (INV-STACK-001..004): pure static leaf helpers,
 * no Haskell state held anywhere.
 */
public final class PrimFloatEncodeOps {
  private PrimFloatEncodeOps() {}

  /**
   * Saturate a 64-bit exponent into C {@code int} range before scaling
   * (pinned {@code truncExponent}; {@code INT_MAX < STG_INT_MAX} and
   * {@code INT_MIN > STG_INT_MIN} on 64-bit targets, so both ends clamp).
   */
  private static int truncExponent(long exponent) {
    if (exponent > Integer.MAX_VALUE) {
      return Integer.MAX_VALUE;
    }
    if (exponent < Integer.MIN_VALUE) {
      return Integer.MIN_VALUE;
    }
    return (int) exponent;
  }

  /**
   * Correctly-rounded {@code double} of the exact unsigned-64 magnitude
   * held in {@code bits}.
   */
  private static double uint64ToDouble(long bits) {
    if (bits >= 0) {
      // JLS long-to-double: correctly rounded.
      return (double) bits;
    }
    // bits >= 2^63 as an unsigned value. Both halves are below 2^32, hence
    // exactly representable; scaling the high half by 2^32 is exact (no
    // overflow below 2^64); the exact sum of the two terms is the
    // magnitude, so this single addition rounds it exactly once,
    // round-to-nearest-even.
    return (double) (bits >>> 32) * 0x1.0p32 + (double) (bits & 0xFFFFFFFFL);
  }

  /**
   * Correctly-rounded {@code float} of the exact unsigned-64 magnitude held
   * in {@code bits}.
   */
  private static float uint64ToFloat(long bits) {
    if (bits >= 0) {
      // JLS long-to-float: correctly rounded.
      return (float) bits;
    }
    // Value in [2^63, 2^64): keep the top 24 bits, round with
    // guard/round/sticky over the exact low 40 bits, round-half-even.
    int kept = (int) (bits >>> 40);
    long rest = bits & 0xFFFFFFFFFFL;
    boolean guard = (rest & 0x8000000000L) != 0L;
    boolean sticky = (rest & 0x7FFFFFFFFFL) != 0L;
    int rounded = kept;
    if (guard && (sticky || (rounded & 1) == 1)) {
      rounded++;
    }
    // Unbiased exponent 63; a carry out of the 24-bit significand
    // renormalizes to 2^23 with exponent 64. Overflow past float range is
    // impossible (2^64 << FLT_MAX).
    int biased = 127 + 63;
    if (rounded == 0x1000000) {
      rounded = 0x800000;
      biased++;
    }
    return Float.intBitsToFloat((biased << 23) | (rounded & 0x7FFFFF));
  }

  /**
   * Pinned {@code (StgDouble)__abs(j)}: the converted mantissa <em>before</em>
   * scaling and sign reapplication. For every mantissa except
   * {@code Long.MIN_VALUE} this is the positive magnitude; for
   * {@code Long.MIN_VALUE} the C {@code __abs} wraps to the negative input
   * itself, so this is exactly {@code -2^63} and the trailing negation in
   * {@link #intEncodeDouble} yields POSITIVE (see the class note on the
   * {@code INT64_MIN} boundary).
   */
  private static double cAbsToDouble(long mantissa) {
    if (mantissa == Long.MIN_VALUE) {
      // (double) Long.MIN_VALUE is exactly -2^63: the wrap-consistent
      // pre-scale value, negative by construction (captured lane 15 = +2^63).
      return (double) Long.MIN_VALUE;
    }
    return (double) (mantissa < 0 ? -mantissa : mantissa);
  }

  /**
   * Pinned {@code (StgFloat)__abs(j)}: the converted mantissa <em>before</em>
   * scaling and sign reapplication. For every mantissa except
   * {@code Long.MIN_VALUE} this is the positive magnitude; for
   * {@code Long.MIN_VALUE} the C {@code __abs} wraps to the negative input
   * itself, so this is exactly {@code -2^63f} and the trailing negation in
   * {@link #intEncodeFloat} yields POSITIVE (see the class note on the
   * {@code INT64_MIN} boundary).
   */
  private static float cAbsToFloat(long mantissa) {
    if (mantissa == Long.MIN_VALUE) {
      // (float) Long.MIN_VALUE is exactly -2^63: the wrap-consistent
      // pre-scale value, negative by construction (captured lane 62 = +2^63f).
      return (float) Long.MIN_VALUE;
    }
    return (float) (mantissa < 0 ? -mantissa : mantissa);
  }

  /**
   * {@code Word# mantissa -> Int# exponent -> Double#}
   * (pinned {@code __word_encodeDouble}).
   */
  public static double wordEncodeDouble(long mantissa, long exponent) {
    double result = uint64ToDouble(mantissa);
    if (result != 0.0) {
      result = Math.scalb(result, truncExponent(exponent));
    }
    return result;
  }

  /**
   * {@code Int# mantissa -> Int# exponent -> Double#}
   * (pinned {@code __int_encodeDouble}).
   */
  public static double intEncodeDouble(long mantissa, long exponent) {
    double result = cAbsToDouble(mantissa);
    if (result != 0.0) {
      result = Math.scalb(result, truncExponent(exponent));
    }
    if (mantissa < 0) {
      // Pinned trailing `if (j < 0) r = -r`: for INT64_MIN the scaled value
      // is negative (wrap-consistent convert step), so this yields POSITIVE.
      result = -result;
    }
    return result;
  }

  /**
   * {@code Word# mantissa -> Int# exponent -> Float#}
   * (pinned {@code __word_encodeFloat}).
   *
   * <p>The pinned C code scales through {@code ldexp}, which promotes the
   * {@code float} magnitude to {@code double} and narrows back. Scaling by
   * a power of two is exact short of over/underflow, and both the widened
   * and direct paths round the over/underflow cases identically (the exact
   * product is the same; each rounds it once to {@code float}), so a
   * direct correctly-rounded {@code float} scale is bit-identical here.
   */
  public static float wordEncodeFloat(long mantissa, long exponent) {
    float result = uint64ToFloat(mantissa);
    if (result != 0.0f) {
      result = Math.scalb(result, truncExponent(exponent));
    }
    return result;
  }

  /**
   * {@code Int# mantissa -> Int# exponent -> Float#}
   * (pinned {@code __int_encodeFloat}).
   */
  public static float intEncodeFloat(long mantissa, long exponent) {
    float result = cAbsToFloat(mantissa);
    if (result != 0.0f) {
      result = Math.scalb(result, truncExponent(exponent));
    }
    if (mantissa < 0) {
      // Pinned trailing `if (j < 0) r = -r`: for INT64_MIN the scaled value
      // is negative (wrap-consistent convert step), so this yields POSITIVE.
      result = -result;
    }
    return result;
  }

  /**
   * Pinned {@code rintDouble} ({@code libraries/ghc-internal/cbits/primFloat.c},
   * round-half-to-even over the raw biased exponent {@code exp}):
   *
   * <ul>
   *   <li>{@code exp > 1074}: already integral, infinite, or NaN — return
   *       {@code d} unchanged (exact NaN bits preserved).
   *   <li>{@code exp < 1022} ({@code |d| < 0.5}): positive zero.
   *   <li>{@code |d| == 0.5} (rounds to 0): positive zero.
   *   <li>Otherwise {@link Math#rint} (round-half-to-even).
   * </ul>
   *
   * <p>Java-stack discipline (INV-STACK-001..004): pure static leaf helper,
   * no Haskell state held anywhere.
   */
  public static double rintDouble(double d) {
    long bits = Double.doubleToRawLongBits(d);
    int exp = (int) ((bits >>> 52) & 0x7FFL);
    if (exp > 1074) {
      return d;
    }
    if (exp < 1022) {
      return +0.0d;
    }
    // B3 (perf-math-float-b3): exact |d| == 0.5 test on the magnitude
    // bits, with no Math.abs floating-point call. This line is reached
    // only for finite exponents in [1022, 1074] (infinities and NaNs
    // returned above), where clearing the sign bit and comparing against
    // 0x3FE0000000000000L (0.5) matches exactly the replaced
    // absolute-value comparison: both signs of 0.5 match and every other
    // finite value differs.
    if ((bits & 0x7FFFFFFFFFFFFFFFL) == 0x3FE0000000000000L) {
      return +0.0d;
    }
    return Math.rint(d);
  }

  /**
   * Pinned {@code rintFloat} ({@code libraries/ghc-internal/cbits/primFloat.c},
   * round-half-to-even over the raw biased exponent {@code exp}):
   *
   * <ul>
   *   <li>{@code exp > 149}: already integral, infinite, or NaN — return
   *       {@code f} unchanged (exact NaN bits preserved).
   *   <li>{@code exp < 126} ({@code |f| < 0.5}): positive zero.
   *   <li>{@code |f| == 0.5} (rounds to 0): positive zero.
   *   <li>Otherwise {@link Math#rint} narrowed to {@code float}.
   * </ul>
   *
   * <p>Java-stack discipline (INV-STACK-001..004): pure static leaf helper,
   * no Haskell state held anywhere.
   */
  public static float rintFloat(float f) {
    int bits = Float.floatToRawIntBits(f);
    int exp = (bits >>> 23) & 0xFF;
    if (exp > 149) {
      return f;
    }
    if (exp < 126) {
      return +0.0f;
    }
    // B3 (perf-math-float-b3): exact |f| == 0.5 test on the magnitude
    // bits, with no Math.abs floating-point call. Reached only for finite
    // exponents in [126, 149] (infinities and NaNs returned above), where
    // 0x3F000000 (0.5f) matches exactly both signs of 0.5f and nothing else.
    if ((bits & 0x7FFFFFFF) == 0x3F000000) {
      return +0.0f;
    }
    return (float) Math.rint((double) f);
  }
}
