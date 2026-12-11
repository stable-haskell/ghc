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
 * <p>B3 shape (perf-math-float-b3): every entry is one inlined masked
 * comparison over the low 32 bits, with no helper call. The five former
 * helpers ({@code low32}/{@code exponent}/{@code fraction}) cost one
 * {@code invokestatic} each per predicate; inlining them keeps every
 * method body well under {@code -XX:FreqInlineSize=325} so C2 inlines the
 * classifiers at every call site. Semantics are bit-identical: the masks
 * below test exactly the exponent/fraction fields the helpers extracted.
 *
 * <p>w287-e15: the ternaries became straight-line arithmetic (no branch,
 * no compare-and-select) over the sign-stripped magnitude
 * {@code mag = bits & 0x7FFFFFFF} (range {@code [0, 2^31)}), so every
 * field test is a sign-bit extraction: for {@code v} in that range,
 * {@code v != 0} is {@code 1 ^ ((v - 1) >>> 31)}, {@code v == 0} is
 * {@code (v - 1) >>> 31}, and {@code mag < K} is
 * {@code 1 ^ ((K - 1 - mag) >>> 31)}. NaN is {@code mag >= 0x7F800001},
 * infinity is {@code mag == 0x7F800000}, subnormal is
 * {@code 0 < mag < 0x00800000}, negative zero is sign bit set with
 * {@code mag == 0}, and finite is {@code mag < 0x7F800000}. Each body is
 * a handful of ALU ops with zero branches and zero calls, keeping every
 * predicate trivially inlinable under {@code FreqInlineSize=325}.
 */
public final class FloatClassifyOps {
  private FloatClassifyOps() {}

  /** Returns {@code 1L} iff the low 32 bits are a NaN (quiet or signaling). */
  public static long isFloatNaN(long rawBits) {
    int mag = (int) rawBits & 0x7FFFFFFF;
    return 1 ^ ((mag - 0x7F800001) >>> 31);
  }

  /** Returns {@code 1L} iff the low 32 bits are +infinity or -infinity. */
  public static long isFloatInfinite(long rawBits) {
    int mag = (int) rawBits & 0x7FFFFFFF;
    return ((mag ^ 0x7F800000) - 1) >>> 31;
  }

  /** Returns {@code 1L} iff the low 32 bits are a subnormal (either sign). */
  public static long isFloatDenormalized(long rawBits) {
    int mag = (int) rawBits & 0x7FFFFFFF;
    return (1 ^ ((mag - 1) >>> 31)) & (1 ^ ((0x007FFFFF - mag) >>> 31));
  }

  /** Returns {@code 1L} iff the low 32 bits are exactly negative zero. */
  public static long isFloatNegativeZero(long rawBits) {
    int bits = (int) rawBits;
    return (bits >> 31) & (((bits & 0x7FFFFFFF) - 1) >>> 31);
  }

  /** Returns {@code 1L} iff the low 32 bits are finite (exponent != 0xFF). */
  public static long isFloatFinite(long rawBits) {
    int mag = (int) rawBits & 0x7FFFFFFF;
    return 1 ^ ((0x7F7FFFFF - mag) >>> 31);
  }
}
