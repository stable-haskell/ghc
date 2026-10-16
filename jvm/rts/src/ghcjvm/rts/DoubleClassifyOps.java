// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure IEEE-754 binary64 classifiers over raw bit patterns.
 *
 * <p>Frozen ABI: five entries, each {@code public static long
 * NAME(long rawBits)}, reading the FULL 64 bits of {@code rawBits}
 * and returning {@code 1L} or {@code 0L}. Bit layout: sign bit 63,
 * exponent bits 62-52, fraction bits 51-0. Mirrors
 * {@code FloatClassifyOps}, widened from binary32 to binary64.
 *
 * <ul>
 *   <li>{@link #isDoubleNaN}: exponent {@code 0x7FF} and fraction != 0.</li>
 *   <li>{@link #isDoubleInfinite}: exponent {@code 0x7FF} and fraction == 0.</li>
 *   <li>{@link #isDoubleDenormalized}: exponent == 0 and fraction != 0
 *       (subnormal).</li>
 *   <li>{@link #isDoubleNegativeZero}: bits == {@code 0x8000000000000000L}.</li>
 *   <li>{@link #isDoubleFinite}: exponent != {@code 0x7FF}.</li>
 * </ul>
 *
 * <p>Pure bit tests: no allocation, no scheduler interaction, no native
 * lookup.
 *
 * <p><b>RED-UNVERIFIED.</b> Source-only slice: the coordinator builds and
 * runs the check in the integration batch; no run result is claimed here.
 */
public final class DoubleClassifyOps {
  private DoubleClassifyOps() {}

  private static int exponent(long rawBits) {
    return (int) ((rawBits >>> 52) & 0x7FFL);
  }

  private static long fraction(long rawBits) {
    return rawBits & 0xFFFFFFFFFFFFFL;
  }

  /** Returns {@code 1L} iff the 64 bits are a NaN (quiet or signaling). */
  public static long isDoubleNaN(long rawBits) {
    return (exponent(rawBits) == 0x7FF && fraction(rawBits) != 0L) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the 64 bits are +infinity or -infinity. */
  public static long isDoubleInfinite(long rawBits) {
    return (exponent(rawBits) == 0x7FF && fraction(rawBits) == 0L) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the 64 bits are a subnormal (either sign). */
  public static long isDoubleDenormalized(long rawBits) {
    return (exponent(rawBits) == 0 && fraction(rawBits) != 0L) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the 64 bits are exactly negative zero. */
  public static long isDoubleNegativeZero(long rawBits) {
    return rawBits == 0x8000000000000000L ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the 64 bits are finite (exponent != 0x7FF). */
  public static long isDoubleFinite(long rawBits) {
    return exponent(rawBits) != 0x7FF ? 1L : 0L;
  }
}
