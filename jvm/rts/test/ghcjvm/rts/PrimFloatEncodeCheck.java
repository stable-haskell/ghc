// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * Edge coverage for {@link PrimFloatEncodeOps}: hand-derived exact-bit
 * expectations over zero, signed/unsigned boundaries, mantissa
 * tie-rounding, subnormals, under/overflow, and beyond-Int32 exponents,
 * plus a deterministic exact-rational sweep and convert-then-scale order
 * witnesses. Standalone plain {@code main}; staged only, coordinator-owned
 * wiring decides family admission.
 *
 * <p>Every table row pins the raw IEEE-754 bit pattern derived by hand
 * from the pinned C semantics (convert mantissa to result precision,
 * {@code ldexp} with the exponent saturated to C {@code int}, sign
 * reapplied last on the signed path). Rows shared with
 * {@code tests/primops/fixtures/primfloatencode/PrimFloatEncodeSlice.hs}
 * use the same lane numbers; the pinned-native capture
 * ({@code primfloatencode-native.txt}, sha256 {@code c0b4e72a...}, 86 lanes)
 * is the differential arbiter for all of them, and specifically for the
 * {@code INT64_MIN} wrap-consistent rows (15-18, 62-64), whose ALL-POSITIVE
 * outputs it confirms.
 */
public final class PrimFloatEncodeCheck {
  private static int checks;

  private PrimFloatEncodeCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  // Opcodes into PrimFloatEncodeOps.
  private static final int INT_DOUBLE = 0;
  private static final int WORD_DOUBLE = 1;
  private static final int INT_FLOAT = 2;
  private static final int WORD_FLOAT = 3;

  // {op, mantissa, exponent, expected raw bits}. Float rows store the
  // unsigned 32-bit pattern. Lane numbers match PrimFloatEncodeSlice.hs.
  private static final long[][] TABLE = {
    // intEncodeDouble: zero ignores the exponent (pinned r != 0 guard).
    {INT_DOUBLE, 0L, 0L, 0x0000000000000000L}, // 0
    {INT_DOUBLE, 0L, 12345L, 0x0000000000000000L}, // 1
    {INT_DOUBLE, 0L, 1099511627776L, 0x0000000000000000L}, // 2
    // intEncodeDouble: exact small values and signed under/overflow zero.
    {INT_DOUBLE, 1L, 0L, 0x3FF0000000000000L}, // 3: 1.0
    {INT_DOUBLE, 1L, 1L, 0x4000000000000000L}, // 4: 2.0
    {INT_DOUBLE, 1L, -1L, 0x3FE0000000000000L}, // 5: 0.5
    {INT_DOUBLE, -1L, 0L, 0xBFF0000000000000L}, // 6: -1.0
    {INT_DOUBLE, -1L, -2000L, 0x8000000000000000L}, // 7: -0.0, sign after scale
    {INT_DOUBLE, 1L, -2000L, 0x0000000000000000L}, // 8: +0.0
    {INT_DOUBLE, 1L, 2000L, 0x7FF0000000000000L}, // 9: +inf
    {INT_DOUBLE, -1L, 2000L, 0xFFF0000000000000L}, // 10: -inf
    // intEncodeDouble: subnormal boundary (ulp 2^-1074).
    {INT_DOUBLE, 1L, -1074L, 0x0000000000000001L}, // 11: min subnormal
    {INT_DOUBLE, 1L, -1075L, 0x0000000000000000L}, // 12: tie -> even -> +0
    {INT_DOUBLE, 3L, -1076L, 0x0000000000000001L}, // 13: 0.75 ulp -> 1
    // intEncodeDouble: signed boundaries (15-18: __abs(INT64_MIN) wraps to
    // the negative input, so convert/scale stay negative and the trailing
    // negation yields POSITIVE; pinned-native capture lanes 15-18).
    {INT_DOUBLE, 9223372036854775807L, 0L, 0x43E0000000000000L}, // 14: 2^63-1 -> 2^63
    {INT_DOUBLE, Long.MIN_VALUE, 0L, 0x43E0000000000000L}, // 15: +2^63, bit-identical to 14
    {INT_DOUBLE, Long.MIN_VALUE, 1L, 0x43F0000000000000L}, // 16: +2^64
    {INT_DOUBLE, Long.MIN_VALUE, -2000L, 0x0000000000000000L}, // 17: +0.0
    {INT_DOUBLE, Long.MIN_VALUE, 2000L, 0x7FF0000000000000L}, // 18: +inf
    // intEncodeDouble: mantissa tie-rounding (quantum 2 at 2^53).
    {INT_DOUBLE, 9007199254740993L, 0L, 0x4340000000000000L}, // 19: 2^53+1 tie -> 2^53
    {INT_DOUBLE, 9007199254740995L, 0L, 0x4340000000000002L}, // 20: 2^53+3 tie -> 2^53+4
    {INT_DOUBLE, -9007199254740993L, 0L, 0xC340000000000000L}, // 21: -(2^53)
    {INT_DOUBLE, 9007199254740993L, -53L, 0x3FF0000000000000L}, // 22: 2^53 x 2^-53 = 1.0
    {INT_DOUBLE, 9223372036854775807L, 5L, 0x4430000000000000L}, // 23: 2^63 x 32 = 2^68
    // intEncodeDouble: exponent saturation (#15271).
    {INT_DOUBLE, 1L, 2147483647L, 0x7FF0000000000000L}, // 24: INT_MAX, no clamp
    {INT_DOUBLE, 1L, 2147483648L, 0x7FF0000000000000L}, // 25: clamps to INT_MAX
    {INT_DOUBLE, 1L, 1099511627776L, 0x7FF0000000000000L}, // 26: 2^40 clamps
    {INT_DOUBLE, 1L, -1099511627776L, 0x0000000000000000L}, // 27: -2^40 clamps
    {INT_DOUBLE, 1L, -2147483648L, 0x0000000000000000L}, // 28: INT_MIN, no clamp
    {INT_DOUBLE, 1L, -2147483649L, 0x0000000000000000L}, // 29: clamps to INT_MIN
    // intEncodeDouble: general odd mantissa, exact scaling.
    {INT_DOUBLE, -7L, 100L, 0xC65C000000000000L}, // 30: -(1.75 x 2^102)
    {INT_DOUBLE, 3L, -30L, 0x3E28000000000000L}, // 31: 1.5 x 2^-29
    // wordEncodeDouble: zero and exact small values.
    {WORD_DOUBLE, 0L, 0L, 0x0000000000000000L}, // 32
    {WORD_DOUBLE, 0L, -1099511627776L, 0x0000000000000000L}, // 33
    {WORD_DOUBLE, 1L, 0L, 0x3FF0000000000000L}, // 34: 1.0
    // wordEncodeDouble: unsigned boundaries (quantum 2048 at 2^63).
    {WORD_DOUBLE, 0xFFFFFFFFFFFFFFFFL, 0L, 0x43F0000000000000L}, // 35: 2^64-1 -> 2^64
    {WORD_DOUBLE, 0x8000000000000000L, 0L, 0x43E0000000000000L}, // 36: 2^63 exact
    {WORD_DOUBLE, 0x8000000000000001L, 0L, 0x43E0000000000000L}, // 37: 2^63+1 -> 2^63
    {WORD_DOUBLE, 0x8000000000000400L, 0L, 0x43E0000000000000L}, // 38: midpoint tie -> even
    {WORD_DOUBLE, 0x8000000000000401L, 0L, 0x43E0000000000001L}, // 39: -> 2^63+2048
    {WORD_DOUBLE, 0xFFFFFFFFFFFFFFFFL, -2000L, 0x0000000000000000L}, // 40: +0.0
    {WORD_DOUBLE, 0xFFFFFFFFFFFFFFFFL, 1000L, 0x7FF0000000000000L}, // 41: +inf
    {WORD_DOUBLE, 0x8000000000000000L, -1137L, 0x0000000000000001L}, // 42: 2^-1074
    {WORD_DOUBLE, 0x8000000000000000L, -1138L, 0x0000000000000000L}, // 43: 2^-1075 tie -> 0
    {WORD_DOUBLE, 0xC000000000000000L, -1138L, 0x0000000000000001L}, // 44: 3 x 2^-1076 -> 1
    {WORD_DOUBLE, 0xFFFFFFFFFFFFF800L, 0L, 0x43EFFFFFFFFFFFFFL}, // 45: 2^64-2048 exact
    {WORD_DOUBLE, 0xFFFFFFFFFFFFFC00L, 0L, 0x43F0000000000000L}, // 46: midpoint tie -> 2^64
    {WORD_DOUBLE, 0xFFFFFFFFFFFFFFFFL, 1099511627776L, 0x7FF0000000000000L}, // 47: +inf
    {WORD_DOUBLE, 5L, -1099511627776L, 0x0000000000000000L}, // 48: +0.0
    // wordEncodeDouble: convert-then-scale order witness (one exact-rational
    // parse would yield 0x3; pinned two-stage rounding yields 0x2).
    {WORD_DOUBLE, 0x50000000000001L, -1127L, 0x0000000000000002L}, // 49
    // intEncodeFloat: zero, exact small values, signed under/overflow zero.
    {INT_FLOAT, 0L, 0L, 0x00000000L}, // 50
    {INT_FLOAT, 0L, 999L, 0x00000000L}, // 51
    {INT_FLOAT, 1L, 0L, 0x3F800000L}, // 52: 1.0f
    {INT_FLOAT, -1L, 0L, 0xBF800000L}, // 53: -1.0f
    {INT_FLOAT, -1L, -2000L, 0x80000000L}, // 54: -0.0f
    {INT_FLOAT, 1L, -2000L, 0x00000000L}, // 55: +0.0f
    {INT_FLOAT, 1L, 2000L, 0x7F800000L}, // 56: +inf
    {INT_FLOAT, -1L, 2000L, 0xFF800000L}, // 57: -inf
    // intEncodeFloat: subnormal boundary (ulp 2^-149).
    {INT_FLOAT, 1L, -149L, 0x00000001L}, // 58: min subnormal
    {INT_FLOAT, 1L, -150L, 0x00000000L}, // 59: tie -> +0
    {INT_FLOAT, 3L, -151L, 0x00000001L}, // 60: 0.75 ulp -> 1
    // intEncodeFloat: signed boundaries (62-64: wrap-consistent convert
    // stays negative, trailing negation yields POSITIVE; capture lanes 62-64).
    {INT_FLOAT, 9223372036854775807L, 0L, 0x5F000000L}, // 61: 2^63-1 -> 2^63f
    {INT_FLOAT, Long.MIN_VALUE, 0L, 0x5F000000L}, // 62: +2^63f, bit-identical to 61
    {INT_FLOAT, Long.MIN_VALUE, -2000L, 0x00000000L}, // 63: +0.0f
    {INT_FLOAT, Long.MIN_VALUE, 200L, 0x7F800000L}, // 64: +inf
    // intEncodeFloat: mantissa tie-rounding (quantum 2 at 2^24).
    {INT_FLOAT, 16777217L, 0L, 0x4B800000L}, // 65: 2^24+1 tie -> 2^24
    {INT_FLOAT, 16777219L, 0L, 0x4B800002L}, // 66: 2^24+3 tie -> 2^24+4
    {INT_FLOAT, -16777217L, 0L, 0xCB800000L}, // 67: -(2^24)
    // intEncodeFloat: exponent saturation.
    {INT_FLOAT, 1L, 2147483647L, 0x7F800000L}, // 68: INT_MAX
    {INT_FLOAT, 1L, 1099511627776L, 0x7F800000L}, // 69: 2^40 clamps
    {INT_FLOAT, 1L, -1099511627776L, 0x00000000L}, // 70: -2^40 clamps
    // intEncodeFloat: general odd mantissa, exact scaling.
    {INT_FLOAT, 7L, -30L, 0x31E00000L}, // 71: 1.75 x 2^-28
    {INT_FLOAT, 16777217L, -24L, 0x3F800000L}, // 72: 2^24 x 2^-24 = 1.0f
    // wordEncodeFloat: zero and unsigned boundaries (quantum 2^40 at 2^63).
    {WORD_FLOAT, 0L, 0L, 0x00000000L}, // 73
    {WORD_FLOAT, 0xFFFFFFFFFFFFFFFFL, 0L, 0x5F800000L}, // 74: 2^64-1 -> 2^64f
    {WORD_FLOAT, 0x8000000000000000L, 0L, 0x5F000000L}, // 75: 2^63f exact
    {WORD_FLOAT, 0x8000008000000000L, 0L, 0x5F000000L}, // 76: 2^63+2^39 tie -> even
    {WORD_FLOAT, 0x8000008000000001L, 0L, 0x5F000001L}, // 77: -> 2^63+2^40
    {WORD_FLOAT, 0xFFFFFF0000000000L, 0L, 0x5F7FFFFFL}, // 78: 2^64-2^40 exact
    {WORD_FLOAT, 0xFFFFFF8000000000L, 0L, 0x5F800000L}, // 79: midpoint tie -> 2^64
    {WORD_FLOAT, 0x8000000000000000L, -211L, 0x00000002L}, // 80: 2^-148
    {WORD_FLOAT, 0x8000000000000000L, -212L, 0x00000001L}, // 81: 2^-149
    {WORD_FLOAT, 0x8000000000000000L, -213L, 0x00000000L}, // 82: 2^-150 tie -> 0
    {WORD_FLOAT, 9L, 1099511627776L, 0x7F800000L}, // 83: +inf
    {WORD_FLOAT, 9L, -1099511627776L, 0x00000000L}, // 84: +0.0f
    // wordEncodeFloat: convert-then-scale order witness (one-shot 0x3).
    {WORD_FLOAT, 20971521L, -172L, 0x00000002L}, // 85
  };

  // Exact-rational oracle over BigInteger: an independent restatement of the
  // pinned two-stage algorithm (round the exact magnitude to result
  // precision, scale by the saturated exponent, apply sign last — except
  // INT64_MIN, where the wrap-consistent convert step stays negative and
  // the trailing negation yields POSITIVE, so no sign bit is applied).
  // It shares no code with PrimFloatEncodeOps (no Math.scalb, no split
  // trick, no guard/sticky float construction); the hand-derived table
  // above, not this oracle, carries each pinned expectation.
  private static int saturate(long exponent) {
    if (exponent > Integer.MAX_VALUE) {
      return Integer.MAX_VALUE;
    }
    if (exponent < Integer.MIN_VALUE) {
      return Integer.MIN_VALUE;
    }
    return (int) exponent;
  }

  /** Round {@code mag} to a {@code sig}-bit significand; returns {q, E}. */
  private static BigInteger[] roundMagnitude(BigInteger mag, int sig) {
    int length = mag.bitLength();
    if (length <= sig) {
      return new BigInteger[] {mag, BigInteger.ZERO};
    }
    int shift = length - sig;
    BigInteger significand = mag.shiftRight(shift);
    boolean guard = mag.testBit(shift - 1);
    int lowest = mag.getLowestSetBit();
    boolean sticky = lowest >= 0 && lowest < shift - 1;
    if (guard && (sticky || significand.testBit(0))) {
      significand = significand.add(BigInteger.ONE);
    }
    BigInteger exp = BigInteger.valueOf(shift);
    if (significand.bitLength() > sig) {
      significand = significand.shiftRight(1);
      exp = exp.add(BigInteger.ONE);
    }
    return new BigInteger[] {significand, exp};
  }

  /**
   * Round the exact value {@code q * 2^f} once to the target format
   * ({@code sig} significand bits, unbiased exponent range
   * {@code [emin, emax]}); returns the unsigned pattern as a long.
   */
  private static long roundScaled(BigInteger q, long f, int sig, int emax, int emin, int prec) {
    int frac = sig - 1;
    long top = f + q.bitLength() - 1; // unbiased binary exponent of the value
    if (top > emax) {
      return prec == 64 ? 0x7FF0000000000000L : 0x7F800000L;
    }
    if (top >= emin) {
      BigInteger nq = q;
      long tt = top;
      if (nq.bitLength() > sig) {
        // One-shot inputs only; two-stage significands already fit.
        int drop = nq.bitLength() - sig;
        boolean guard = nq.testBit(drop - 1);
        int lowest = nq.getLowestSetBit();
        boolean sticky = lowest >= 0 && lowest < drop - 1;
        nq = nq.shiftRight(drop);
        if (guard && (sticky || nq.testBit(0))) {
          nq = nq.add(BigInteger.ONE);
        }
        if (nq.bitLength() > sig) {
          nq = nq.shiftRight(1);
          tt++;
          if (tt > emax) {
            return prec == 64 ? 0x7FF0000000000000L : 0x7F800000L;
          }
        }
      }
      BigInteger field =
          nq.shiftLeft(sig - nq.bitLength())
              .and(BigInteger.ONE.shiftLeft(frac).subtract(BigInteger.ONE));
      long expBits = tt + emax; // bias equals max unbiased exponent here
      if (prec == 64) {
        return (expBits << 52) | field.longValueExact();
      }
      return (expBits << 23) | field.longValueExact();
    }
    // Subnormal or zero: round against ulp 2^(emin-frac).
    long rel = f - (emin - frac);
    BigInteger rounded;
    if (rel >= 0) {
      rounded = q.shiftLeft((int) rel);
    } else {
      int drop = (int) -rel;
      BigInteger keep = q.shiftRight(drop);
      boolean guard = q.testBit(drop - 1);
      int lowest = q.getLowestSetBit();
      boolean sticky = lowest >= 0 && lowest < drop - 1;
      if (guard && (sticky || keep.testBit(0))) {
        keep = keep.add(BigInteger.ONE);
      }
      rounded = keep;
    }
    if (rounded.compareTo(BigInteger.ONE.shiftLeft(frac)) >= 0) {
      long expBits = emin + emax;
      return prec == 64 ? expBits << 52 : expBits << 23;
    }
    return rounded.longValueExact();
  }

  private static long oracleDouble(BigInteger mag, long exp, boolean neg) {
    if (mag.signum() == 0) {
      return 0L;
    }
    BigInteger[] stage = roundMagnitude(mag, 53);
    long bits = roundScaled(stage[0], stage[1].longValueExact() + saturate(exp), 53, 1023, -1022, 64);
    return neg ? bits | 0x8000000000000000L : bits;
  }

  private static long oracleFloat(BigInteger mag, long exp, boolean neg) {
    if (mag.signum() == 0) {
      return 0L;
    }
    BigInteger[] stage = roundMagnitude(mag, 24);
    long bits = roundScaled(stage[0], stage[1].longValueExact() + saturate(exp), 24, 127, -126, 32);
    return neg ? bits | 0x80000000L : bits;
  }

  /** Single exact-rational rounding (the forbidden fused reading). */
  private static long oneShotDouble(BigInteger mag, long exp) {
    return mag.signum() == 0 ? 0L : roundScaled(mag, saturate(exp), 53, 1023, -1022, 64);
  }

  /** Single exact-rational rounding (the forbidden fused reading). */
  private static long oneShotFloat(BigInteger mag, long exp) {
    return mag.signum() == 0 ? 0L : roundScaled(mag, saturate(exp), 24, 127, -126, 32);
  }

  private static BigInteger unsigned(long bits) {
    if (bits >= 0) {
      return BigInteger.valueOf(bits);
    }
    return BigInteger.valueOf(bits & Long.MAX_VALUE).setBit(63);
  }

  private static BigInteger signedMagnitude(long mantissa) {
    if (mantissa == Long.MIN_VALUE) {
      return BigInteger.ONE.shiftLeft(63);
    }
    return BigInteger.valueOf(mantissa < 0 ? -mantissa : mantissa);
  }

  private static void table() {
    for (int lane = 0; lane < TABLE.length; lane++) {
      long[] row = TABLE[lane];
      int op = (int) row[0];
      long mantissa = row[1];
      long exponent = row[2];
      long expected = row[3];
      long actual;
      switch (op) {
        case INT_DOUBLE:
          actual = Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(mantissa, exponent));
          break;
        case WORD_DOUBLE:
          actual =
              Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(mantissa, exponent));
          break;
        case INT_FLOAT:
          actual =
              Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(mantissa, exponent))
                  & 0xFFFFFFFFL;
          break;
        default:
          actual =
              Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(mantissa, exponent))
                  & 0xFFFFFFFFL;
          break;
      }
      check("lane-" + lane + "-op-" + op, actual == expected);
    }
  }

  private static void witnessesDiscriminate() {
    // Lanes 49 and 85 must separate the pinned two-stage reading (0x2)
    // from the forbidden fused exact-rational reading (0x3).
    check("witness-double-fused",
        oneShotDouble(new BigInteger("50000000000001", 16), -1127) == 0x3L);
    check("witness-float-fused", oneShotFloat(BigInteger.valueOf(20971521L), -172) == 0x3L);
  }

  private static long lcg;

  private static long nextBits() {
    lcg = lcg * 6364136223846793005L + 1442695040888963407L;
    return lcg >>> 11;
  }

  private static long sweepExponent(int i) {
    long r = nextBits();
    switch (i % 8) {
      case 0:
        return r % 4401 - 2200;
      case 1:
        return r % 21 - 10;
      case 2:
        return nextBits() | (nextBits() << 21);
      case 3:
        return (r & 1) == 0 ? Integer.MAX_VALUE + r % 1000 : Integer.MIN_VALUE - r % 1000;
      case 4:
        return -1074 - r % 10;
      case 5:
        return 1024 + r % 10;
      case 6:
        return -149 - r % 10;
      default:
        return 128 + r % 10;
    }
  }

  private static void sweep() {
    lcg = 0x123456789ABCDEFL;
    int iterations = 20000;
    for (int i = 0; i < iterations; i++) {
      long mantissa = nextBits() | (nextBits() << 21) | (i * 0x9E3779B97F4A7C15L);
      if (i % 7 == 0) {
        mantissa = nextBits() & 0xFFFFFL;
      }
      if (i % 11 == 0) {
        mantissa = Long.MIN_VALUE + (i % 5);
      }
      long exponent = sweepExponent(i);
      // Wrap-consistent sign: for INT64_MIN the pre-scale value is -2^63
      // and the trailing pinned negation yields POSITIVE (native capture
      // lanes 15-18/62-64), so the oracle applies no sign bit there.
      boolean neg = mantissa < 0 && mantissa != Long.MIN_VALUE;
      check("sweep-" + i + "-word-double",
          Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(mantissa, exponent))
              == oracleDouble(unsigned(mantissa), exponent, false));
      check("sweep-" + i + "-word-float",
          (Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(mantissa, exponent))
                  & 0xFFFFFFFFL)
              == oracleFloat(unsigned(mantissa), exponent, false));
      check("sweep-" + i + "-int-double",
          Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(mantissa, exponent))
              == oracleDouble(signedMagnitude(mantissa), exponent, neg));
      check("sweep-" + i + "-int-float",
          (Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(mantissa, exponent))
                  & 0xFFFFFFFFL)
              == oracleFloat(signedMagnitude(mantissa), exponent, neg));
    }
  }

  public static void main(String[] args) {
    table();
    witnessesDiscriminate();
    sweep();
    System.out.println("primfloatencode-checks " + checks);
  }
}
