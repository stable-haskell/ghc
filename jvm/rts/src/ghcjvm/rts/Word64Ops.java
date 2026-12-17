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
    // w287-e15: skip the reduction division when an operand is already
    // reduced (the powMod loop shape keeps every factor below m after
    // the first step). m == 0 still fails closed through the unsigned
    // remainder below.
    long xm = Long.compareUnsigned(x, m) < 0L ? x : Long.remainderUnsigned(x, m);
    long ym = Long.compareUnsigned(y, m) < 0L ? y : Long.remainderUnsigned(y, m);
    return BigNatOps.mulModWord(xm, ym, m);
  }

  /**
   * w287-e15: unsigned division ({@code x / y} over {@code Word#}
   * patterns). When both patterns are non-negative as signed longs the
   * plain signed division is exact and skips the unsigned-correction
   * sequence in {@link Long#divideUnsigned}. A zero divisor throws
   * {@link ArithmeticException} on either leg (fail-closed).
   */
  public static long divUnsigned64(long x, long y) {
    return (x | y) >= 0L ? x / y : Long.divideUnsigned(x, y);
  }

  /**
   * w287-e15: unsigned remainder. The signed-non-negative leg uses
   * {@code %}; otherwise one unsigned division plus an exact
   * multiply-subtract ({@code q*y <= x} unsigned, so the product never
   * wraps past {@code 2^64}). Zero divisor throws.
   */
  public static long remUnsigned64(long x, long y) {
    if ((x | y) >= 0L) {
      return x % y;
    }
    return x - Long.divideUnsigned(x, y) * y;
  }

  /**
   * w287-e15: fused unsigned quotRem in ONE hardware division (the
   * separate {@link Long#divideUnsigned}/{@link Long#remainderUnsigned}
   * pair divides twice). Writes {@code f.w[0] = q} / {@code f.w[1] = r}
   * and returns {@code true}; a zero divisor returns {@code false} with
   * both scratch words untouched (the {@link IntegerFastOps} pair
   * convention), so the caller runs its normal error path.
   */
  public static boolean quotRemUnsigned64(Fiber f, long x, long y) {
    if (y == 0L) {
      return false;
    }
    // Preflight the scratch pair before either word is stored: a short
    // scratch would otherwise leave f.w[0] written when f.w[1] faults.
    if (f == null || f.w == null || f.w.length < 2) {
      throw scratchFail(f);
    }
    long q = divUnsigned64(x, y);
    f.w[0] = q;
    f.w[1] = x - q * y;
    return true;
  }

  /**
   * w287-e15: count of leading zero bits of a {@code Word#} pattern
   * ({@code clz}; {@code 64} for zero). Delegates to the
   * {@link Long#numberOfLeadingZeros} intrinsic.
   */
  public static int countLeadingZeros64(long x) {
    return Long.numberOfLeadingZeros(x);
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
   * allocation); answers the end offset. Room for
   * {@link #decimalDigitsUnsigned64} bytes at {@code off} is verified
   * before any digit is written (w307): a null buffer throws
   * {@link NullPointerException} and a short/negative span throws
   * {@link IndexOutOfBoundsException}, both with {@code out} untouched.
   */
  public static int formatUnsigned64(long w, byte[] out, int off) {
    // w307: preflight the destination before writing any digit. A short
    // or negatively-offset buffer used to fault mid-write (AIOOBE after
    // a partial prefix); the caller-guaranteed room is now verified
    // fail-closed (null out NPE, bad span IndexOutOfBoundsException)
    // with the buffer untouched.
    if (out == null) {
      throw new NullPointerException("out");
    }
    int digits = decimalDigitsUnsigned64(w);
    if (off < 0 || digits > out.length - off) {
      throw formatSpanFail(out, off, digits);
    }
    // w287-e15: two digits per division (one divideUnsigned per digit
    // pair instead of per digit); the odd leading digit, when the
    // digit count is odd, is emitted last from the residual v < 10.
    int end = off + digits;
    int p = end;
    long v = w;
    while (p > off + 1) {
      long q = Long.divideUnsigned(v, 100L);
      int r = (int) (v - q * 100L);
      out[--p] = (byte) ('0' + r % 10);
      out[--p] = (byte) ('0' + r / 10);
      v = q;
    }
    if (p > off) {
      out[--p] = (byte) ('0' + (int) v);
    }
    return end;
  }

  /** Cold scratch-pair refusal (never on a hot quotRem path). */
  private static IndexOutOfBoundsException scratchFail(Fiber f) {
    return new IndexOutOfBoundsException(
        "quotRemUnsigned64 needs f.w of length >= 2, got "
            + (f == null || f.w == null ? "null" : Integer.toString(f.w.length)));
  }

  /** Cold destination-span refusal (never on a hot format path). */
  private static IndexOutOfBoundsException formatSpanFail(byte[] out, int off, int digits) {
    return new IndexOutOfBoundsException(
        "formatUnsigned64 span off=" + off + " digits=" + digits + " out=" + out.length);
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
