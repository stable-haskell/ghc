// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure IEEE-754 binary32 classifiers over raw bit patterns.
 *
 * <p>Frozen ABI: five entries, each {@code public static long
 * NAME(long rawBits)}, reading only the LOW 32 bits of {@code rawBits}
 * and returning {@code 1L} or {@code 0L}. Bit layout: sign bit 31,
 * exponent bits 30-23, fraction bits 22-0.
 *
 * <ul>
 *   <li>{@link #isFloatNaN}: exponent {@code 0xFF} and fraction != 0.</li>
 *   <li>{@link #isFloatInfinite}: exponent {@code 0xFF} and fraction == 0.</li>
 *   <li>{@link #isFloatDenormalized}: exponent == 0 and fraction != 0
 *       (subnormal).</li>
 *   <li>{@link #isFloatNegativeZero}: bits == {@code 0x80000000}.</li>
 *   <li>{@link #isFloatFinite}: exponent != {@code 0xFF}.</li>
 * </ul>
 *
 * <p>Pure bit tests: no allocation, no scheduler interaction, no native
 * lookup. Upper 32 bits of {@code rawBits} are ignored.
 *
 * <p><b>RED-UNVERIFIED.</b> Source-only slice: the coordinator builds and
 * runs the check in the integration batch; no run result is claimed here.
 */
public final class FloatClassifyOps {
  private FloatClassifyOps() {}

  private static int low32(long rawBits) {
    return (int) (rawBits & 0xFFFFFFFFL);
  }

  private static int exponent(int bits) {
    return (bits >>> 23) & 0xFF;
  }

  private static int fraction(int bits) {
    return bits & 0x7FFFFF;
  }

  /** Returns {@code 1L} iff the low 32 bits are a NaN (quiet or signaling). */
  public static long isFloatNaN(long rawBits) {
    int bits = low32(rawBits);
    return (exponent(bits) == 0xFF && fraction(bits) != 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are +infinity or -infinity. */
  public static long isFloatInfinite(long rawBits) {
    int bits = low32(rawBits);
    return (exponent(bits) == 0xFF && fraction(bits) == 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are a subnormal (either sign). */
  public static long isFloatDenormalized(long rawBits) {
    int bits = low32(rawBits);
    return (exponent(bits) == 0 && fraction(bits) != 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are exactly negative zero. */
  public static long isFloatNegativeZero(long rawBits) {
    return low32(rawBits) == 0x80000000 ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are finite (exponent != 0xFF). */
  public static long isFloatFinite(long rawBits) {
    return exponent(low32(rawBits)) != 0xFF ? 1L : 0L;
  }
}
