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
 * <p>B3 shape (perf-math-float-b3): every entry is one branchless masked
 * comparison over the low 32 bits, with no helper call. The five former
 * helpers ({@code low32}/{@code exponent}/{@code fraction}) cost one
 * {@code invokestatic} each per predicate; inlining them keeps every
 * method body well under {@code -XX:FreqInlineSize=325} so C2 inlines the
 * classifiers at every call site. Semantics are bit-identical: the masks
 * below test exactly the exponent/fraction fields the helpers extracted.
 */
public final class FloatClassifyOps {
  private FloatClassifyOps() {}

  /** Returns {@code 1L} iff the low 32 bits are a NaN (quiet or signaling). */
  public static long isFloatNaN(long rawBits) {
    int bits = (int) rawBits;
    return (((bits >>> 23) & 0xFF) == 0xFF && (bits & 0x7FFFFF) != 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are +infinity or -infinity. */
  public static long isFloatInfinite(long rawBits) {
    int bits = (int) rawBits;
    return (((bits >>> 23) & 0xFF) == 0xFF && (bits & 0x7FFFFF) == 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are a subnormal (either sign). */
  public static long isFloatDenormalized(long rawBits) {
    int bits = (int) rawBits;
    return (((bits >>> 23) & 0xFF) == 0 && (bits & 0x7FFFFF) != 0) ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are exactly negative zero. */
  public static long isFloatNegativeZero(long rawBits) {
    return (int) rawBits == 0x80000000 ? 1L : 0L;
  }

  /** Returns {@code 1L} iff the low 32 bits are finite (exponent != 0xFF). */
  public static long isFloatFinite(long rawBits) {
    return (((int) rawBits >>> 23) & 0xFF) != 0xFF ? 1L : 0L;
  }
}
