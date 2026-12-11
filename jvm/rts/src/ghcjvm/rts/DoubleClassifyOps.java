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
 * <p>B3 shape (perf-math-float-b3): every entry is one inlined masked
 * comparison over the full 64 bits, with no helper call. The two former
 * helpers ({@code exponent}/{@code fraction}) cost one
 * {@code invokestatic} each per predicate; inlining them keeps every
 * method body well under {@code -XX:FreqInlineSize=325} so C2 inlines the
 * classifiers at every call site. Semantics are bit-identical: the masks
 * below test exactly the exponent/fraction fields the helpers extracted.
 *
 * <p>w287-e15: the ternaries became straight-line arithmetic (no branch,
 * no compare-and-select) over the sign-stripped magnitude
 * {@code mag = bits & 0x7FFFFFFFFFFFFFFF} (range {@code [0, 2^63)}), the
 * widened twin of {@code FloatClassifyOps}: {@code v != 0} is
 * {@code 1 ^ ((v - 1) >>> 63)}, {@code mag < K} is
 * {@code 1 ^ ((K - 1 - mag) >>> 63)}. NaN is
 * {@code mag >= 0x7FF0000000000001}, infinity is
 * {@code mag == 0x7FF0000000000000}, subnormal is
 * {@code 0 < mag < 0x0010000000000000}, negative zero is sign bit set
 * with {@code mag == 0}, and finite is {@code mag < 0x7FF0000000000000}.
 * Zero branches, zero calls per predicate.
 */
public final class DoubleClassifyOps {
  private DoubleClassifyOps() {}

  /** Returns {@code 1L} iff the 64 bits are a NaN (quiet or signaling). */
  public static long isDoubleNaN(long rawBits) {
    long mag = rawBits & 0x7FFFFFFFFFFFFFFFL;
    return 1L ^ ((mag - 0x7FF0000000000001L) >>> 63);
  }

  /** Returns {@code 1L} iff the 64 bits are +infinity or -infinity. */
  public static long isDoubleInfinite(long rawBits) {
    long mag = rawBits & 0x7FFFFFFFFFFFFFFFL;
    return ((mag ^ 0x7FF0000000000000L) - 1L) >>> 63;
  }

  /** Returns {@code 1L} iff the 64 bits are a subnormal (either sign). */
  public static long isDoubleDenormalized(long rawBits) {
    long mag = rawBits & 0x7FFFFFFFFFFFFFFFL;
    return (1L ^ ((mag - 1L) >>> 63)) & (1L ^ ((0x000FFFFFFFFFFFFFL - mag) >>> 63));
  }

  /** Returns {@code 1L} iff the 64 bits are exactly negative zero. */
  public static long isDoubleNegativeZero(long rawBits) {
    return (rawBits >> 63) & (((rawBits & 0x7FFFFFFFFFFFFFFFL) - 1L) >>> 63);
  }

  /** Returns {@code 1L} iff the 64 bits are finite (exponent != 0x7FF). */
  public static long isDoubleFinite(long rawBits) {
    long mag = rawBits & 0x7FFFFFFFFFFFFFFFL;
    return 1L ^ ((0x7FEFFFFFFFFFFFFFL - mag) >>> 63);
  }
}
