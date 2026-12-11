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

  /**
   * w280: register-only unsigned 64-bit GCD ({@code gcd(0,0) == 0}).
   * Zero allocation; delegates to the certified Stein word loop.
   */
  public static long gcdWord64(long x, long y) {
    return BigNatOps.gcdWordUnsigned(x, y);
  }

  /**
   * w280: register-only {@code (x * y) mod m} for unsigned 64-bit
   * operands. Both sides are reduced mod {@code m} first (the 128-bit
   * product step requires reduced operands), so x/y need not be
   * reduced. {@code m} must be nonzero (zero throws
   * {@link ArithmeticException} from the unsigned division,
   * fail-closed). Zero allocation.
   */
  public static long mulModWord64(long x, long y, long m) {
    return BigNatOps.mulModWord(
        Long.remainderUnsigned(x, m), Long.remainderUnsigned(y, m), m);
  }

  /**
   * w280: register-only {@code base^exp mod m} over scalar words
   * (left-to-right binary method on {@link #mulModWord64}; {@code m}
   * nonzero, {@code m == 1} answers 0). Zero allocation.
   */
  public static long powModWord64(long base, long exp, long m) {
    if (m == 1L) {
      return 0L;
    }
    if (m == 0L) {
      throw new ArithmeticException("/ by zero");
    }
    long acc = 1L;
    long b = Long.remainderUnsigned(base, m);
    for (int bit = 63 - Long.numberOfLeadingZeros(exp); bit >= 0; bit--) {
      acc = BigNatOps.mulModWord(acc, acc, m);
      if (((exp >>> bit) & 1L) != 0L) {
        acc = BigNatOps.mulModWord(acc, b, m);
      }
    }
    return acc;
  }

  /**
   * w280: 128-bit GCD of two (hi:lo) word pairs, packed into its
   * result {@code ByteArray} (register core; only the exact payload
   * allocates). Total: zero pairs answer the other side.
   */
  public static ByteArray gcdWord128(long a1, long a0, long b1, long b0) {
    return BigNatOps.gcd128Packed(a1, a0, b1, b0);
  }

  /** w280: decimal digit count of an unsigned word (zero allocation). */
  public static int decimalDigitsUnsigned64(long w) {
    // w281-s4a: descending power-of-ten ladder: at most four unsigned
    // divisions for any word instead of up to eighteen divide-by-ten
    // steps. Each rung is exact: dividing by 10^k when v >= 10^k adds
    // exactly k digits and leaves the higher digits to the lower rungs.
    int n = 1;
    long v = w;
    if (Long.compareUnsigned(v, 10000000000L) >= 0) {
      v = Long.divideUnsigned(v, 10000000000L);
      n += 10;
    }
    if (Long.compareUnsigned(v, 100000000L) >= 0) {
      v = Long.divideUnsigned(v, 100000000L);
      n += 8;
    }
    if (Long.compareUnsigned(v, 10000L) >= 0) {
      v = Long.divideUnsigned(v, 10000L);
      n += 4;
    }
    if (Long.compareUnsigned(v, 100L) >= 0) {
      v = Long.divideUnsigned(v, 100L);
      n += 2;
    }
    if (Long.compareUnsigned(v, 10L) >= 0) {
      n += 1;
    }
    return n;
  }

  /**
   * w280: write the minimal decimal digits of an unsigned word into
   * caller {@code out} at {@code off} (backwards division, zero
   * allocation); answers the end offset. Caller guarantees room for
   * {@link #decimalDigitsUnsigned64} bytes.
   */
  public static int formatUnsigned64(long w, byte[] out, int off) {
    int end = off + decimalDigitsUnsigned64(w);
    int p = end;
    long v = w;
    while (p > off) {
      long q = Long.divideUnsigned(v, 10L);
      out[--p] = (byte) ('0' + (int) (v - q * 10L));
      v = q;
    }
    return end;
  }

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
