// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * w279-s1c ({@code integer-divmod} Phase-2 perf): direct static
 * {@code Word#} &lt;-&gt; {@code Integer} conversion entries. A caller holding
 * a raw {@code Word#} payload calls {@link #word2Integer} without first
 * boxing a temporary {@code Integer}; a caller holding an evaluated
 * {@code Integer} calls {@link #integer2Word} and reads the raw word from
 * {@code f.w[0]} (the {@link IntegerFastOps#evalToWord} scratch convention),
 * again with no temporary box. Both entries delegate to the certified
 * {@link IntegerFastOps} legs, so canonical packing ({@code IS} for
 * sub-{@code 2^63} words, single-limb {@code IP} at or above), low-64-bit
 * truncation for negative values, and allocation charges are exactly the
 * existing {@code integerFromWord#} / {@code integerToWord#} behaviour.
 * An unevaluated argument declines ({@code false}, scratch untouched) so
 * the caller runs the normal imported call in its original forcing order.
 */
public final class Word64Ops {
  private Word64Ops() {}

  /** Unsigned three-way compare of two raw {@code Word#} payloads. */
  public static int compareWord64(long x, long y) {
    return Long.compareUnsigned(x, y);
  }

  /**
   * Direct {@code word2Integer}: the unsigned word as an {@code Integer}.
   * Infallible (every 64-bit pattern is a non-negative integer below
   * {@code 2^64}); high-bit words pack a single {@code IP} limb.
   */
  public static Con word2Integer(Fiber f, long w, Info isInfo, Info ipInfo) {
    return IntegerFastOps.evalFromWord(f, w, isInfo, ipInfo);
  }

  /**
   * Direct {@code integer2Word}: the low 64 bits of an evaluated
   * {@code Integer} (two's-complement truncation, {@code IN} negating its
   * low limb) into {@code f.w[0]}. Returns {@code false} with the scratch
   * word untouched on any unevaluated argument.
   */
  public static boolean integer2Word(
      Fiber f, Object a, Info isInfo, Info ipInfo, Info inInfo) {
    return IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD, a, isInfo, ipInfo, inInfo);
  }
}
