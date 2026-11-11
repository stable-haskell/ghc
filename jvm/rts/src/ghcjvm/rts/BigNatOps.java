// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;

/**
 * JVM-native {@code BigNat#} worker intrinsics (PERF-WAVE W4-2).
 *
 * <p>A {@code BigNat#} is an unlifted {@code WordArray#} carried at runtime by
 * {@link ByteArray}: little-endian 64-bit limbs, limb {@code i} at byte
 * offset {@code i * 8} ({@link ByteArray#readInt64} takes a <em>byte</em>
 * offset). The canonical normalization invariant holds on every value this
 * class produces: zero is the empty 0-byte array, and any non-zero value has
 * a non-zero most-significant limb (high zero limbs are always trimmed
 * before allocating the result).
 *
 * <p>Each worker takes already-extracted arguments (the code generator binds
 * entry-block parameters into JVM locals before calling), installs its
 * results directly into the fiber registers ({@code f.r} for
 * {@code unlifted}, {@code f.w} for {@code word}), and returns {@code true}
 * when handled. A {@code false} return leaves the fiber registers untouched
 * so the entry block falls through to the normal compiled STG body
 * (division by zero, which must raise via {@code raiseDivZero}, and the
 * {@code Unsafe} underflow legs).
 */
public final class BigNatOps {
  private BigNatOps() {}

  /** Canonical zero: the shared empty 0-byte array (never written through). */
  private static final ByteArray ZERO = new ByteArray(0);

  /** Maximum limb count handled by the {@code long[]} schoolbook multiply. */
  private static final int SCHOOLBOOK_LIMB_CAP = 64;

  private static final long MASK32 = 0xFFFF_FFFFL;

  // ------------------------------------------------------------ conversions

  /** Number of canonical 64-bit limbs ({@code length()} is a byte count). */
  public static int nLimbs(ByteArray a) {
    if (a == null) {
      return 0;
    }
    return a.length() >>> 3;
  }

  /** Unsigned magnitude view of a canonical {@code BigNat#}. */
  public static BigInteger toBigInteger(ByteArray a) {
    int n = nLimbs(a);
    if (n == 0) {
      return BigInteger.ZERO;
    }
    byte[] be = new byte[n * 8];
    for (int i = 0; i < n; i++) {
      long limb = a.readInt64(i << 3);
      int base = (n - 1 - i) << 3;
      for (int k = 0; k < 8; k++) {
        be[base + k] = (byte) (limb >>> (56 - 8 * k));
      }
    }
    return new BigInteger(1, be);
  }

  /** Canonical {@code BigNat#} for an unsigned magnitude (zero is empty). */
  public static ByteArray fromBigInteger(BigInteger v) {
    if (v == null || v.signum() == 0) {
      return new ByteArray(0);
    }
    if (v.signum() < 0) {
      throw new IllegalArgumentException("BigNat magnitude must be non-negative");
    }
    byte[] be = v.toByteArray();
    int start = 0;
    while (start < be.length && be[start] == 0) {
      start++;
    }
    int len = be.length - start;
    if (len == 0) {
      return new ByteArray(0);
    }
    int n = (len + 7) >>> 3;
    long[] limbs = new long[n];
    for (int i = 0; i < n; i++) {
      long limb = 0;
      for (int k = 0; k < 8; k++) {
        int idx = be.length - 1 - (i << 3) - k;
        if (idx < start) {
          break;
        }
        limb |= (be[idx] & 0xFFL) << (k << 3);
      }
      limbs[i] = limb;
    }
    return pack(limbs, n);
  }

  /** Copy the live limbs of {@code a} into a fresh little-endian array. */
  static long[] limbsOf(ByteArray a) {
    int n = nLimbs(a);
    long[] out = new long[n];
    for (int i = 0; i < n; i++) {
      out[i] = a.readInt64(i << 3);
    }
    return out;
  }

  /**
   * Allocate the canonical {@code BigNat#} for the first {@code n} entries of
   * {@code limbs}, trimming high zero limbs (zero becomes the empty array).
   */
  static ByteArray pack(long[] limbs, int n) {
    while (n > 0 && limbs[n - 1] == 0L) {
      n--;
    }
    if (n == 0) {
      return new ByteArray(0);
    }
    ByteArray out = new ByteArray(n << 3);
    for (int i = 0; i < n; i++) {
      out.writeInt64(i << 3, limbs[i]);
    }
    return out;
  }

  /** Unsigned {@code a >= b} comparison on canonical limb arrays. */
  private static int compareLimbs(long[] a, int an, long[] b, int bn) {
    if (an != bn) {
      return an < bn ? -1 : 1;
    }
    for (int i = an - 1; i >= 0; i--) {
      int c = Long.compareUnsigned(a[i], b[i]);
      if (c != 0) {
        return c;
      }
    }
    return 0;
  }

  /** Zero-allocation unsigned comparison on canonical {@code BigNat#} ByteArrays. */
  private static int compareByteArrays(ByteArray a, ByteArray b) {
    int an = nLimbs(a);
    int bn = nLimbs(b);
    while (an > 0 && a.readInt64((an - 1) << 3) == 0L) {
      an--;
    }
    while (bn > 0 && b.readInt64((bn - 1) << 3) == 0L) {
      bn--;
    }
    if (an != bn) {
      return an < bn ? -1 : 1;
    }
    for (int i = an - 1; i >= 0; i--) {
      int c = Long.compareUnsigned(a.readInt64(i << 3), b.readInt64(i << 3));
      if (c != 0) {
        return c;
      }
    }
    return 0;
  }

  // ------------------------------------------------------------------- add

  /** {@code bigNatAdd}: unsigned multi-limb addition with carry. */
  public static boolean bigNatAdd(Fiber f, ByteArray av, ByteArray bv) {
    long[] a = limbsOf(av);
    long[] b = limbsOf(bv);
    int n = Math.max(a.length, b.length);
    long[] out = new long[n + 1];
    long carry = 0;
    for (int i = 0; i < n; i++) {
      long x = i < a.length ? a[i] : 0L;
      long y = i < b.length ? b[i] : 0L;
      long s = x + y;
      long c = Long.compareUnsigned(s, x) < 0 ? 1L : 0L;
      s += carry;
      c += Long.compareUnsigned(s, carry) < 0 ? 1L : 0L;
      out[i] = s;
      carry = c;
    }
    out[n] = carry;
    f.r[0] = pack(out, n + 1);
    return true;
  }

  /** {@code bigNatAddWord#}: add a single unsigned 64-bit word. */
  public static boolean bigNatAddWord(Fiber f, ByteArray av, long w) {
    long[] a = limbsOf(av);
    int n = a.length;
    long[] out = new long[n + 1];
    long carry = w;
    int i = 0;
    while (i < n && carry != 0L) {
      long s = a[i] + carry;
      carry = Long.compareUnsigned(s, a[i]) < 0 ? 1L : 0L;
      out[i] = s;
      i++;
    }
    while (i < n) {
      out[i] = a[i];
      i++;
    }
    out[n] = carry;
    f.r[0] = pack(out, n + 1);
    return true;
  }

  // ------------------------------------------------------------------- sub

  /**
   * {@code bigNatSub}: {@code a - b} returning unboxed sum {@code (# 2#, diff #)}
   * when {@code a >= b}; returns {@code false} (fall back to STG for the
   * {@code (# 1#, absentSumFieldError #)} underflow leg) when {@code a < b}.
   */
  public static boolean bigNatSub(Fiber f, ByteArray av, ByteArray bv) {
    if (!bigNatSubUnsafe(f, av, bv)) {
      return false;
    }
    f.w[0] = 2L;
    return true;
  }

  /**
   * {@code bigNatSubUnsafe}: {@code a - b} assuming {@code a >= b}; returns
   * {@code false} (fall back to STG) when {@code a < b}.
   */
  public static boolean bigNatSubUnsafe(Fiber f, ByteArray av, ByteArray bv) {
    long[] a = limbsOf(av);
    long[] b = limbsOf(bv);
    int an = effectiveLength(a, a.length);
    int bn = effectiveLength(b, b.length);
    if (compareLimbs(a, an, b, bn) < 0) {
      return false;
    }
    f.r[0] = pack(subLimbs(a, b), a.length);
    return true;
  }

  /**
   * {@code bigNatSubWord#}: {@code a - w} returning unboxed sum
   * {@code (# 2#, diff #)} when {@code a >= w}; returns {@code false} when
   * {@code a < w}.
   */
  public static boolean bigNatSubWord(Fiber f, ByteArray av, long w) {
    if (!bigNatSubWordUnsafe(f, av, w)) {
      return false;
    }
    f.w[0] = 2L;
    return true;
  }

  /**
   * {@code bigNatSubWordUnsafe#}: {@code a - b} assuming {@code a >= b};
   * returns {@code false} when {@code a < b}.
   */
  public static boolean bigNatSubWordUnsafe(Fiber f, ByteArray av, long w) {
    long[] a = limbsOf(av);
    int n = a.length;
    if (n == 0) {
      if (w != 0L) {
        return false;
      }
      f.r[0] = new ByteArray(0);
      return true;
    }
    if (n == 1) {
      if (Long.compareUnsigned(a[0], w) < 0) {
        return false;
      }
      long[] out = new long[]{a[0] - w};
      f.r[0] = pack(out, 1);
      return true;
    }
    // n >= 2 exceeds any single word.
    long[] out = new long[n];
    long s = a[0] - w;
    long borrow = Long.compareUnsigned(s, a[0]) > 0 ? 1L : 0L;
    out[0] = s;
    for (int i = 1; i < n; i++) {
      s = a[i] - borrow;
      borrow = Long.compareUnsigned(s, a[i]) > 0 ? 1L : 0L;
      out[i] = s;
      if (borrow == 0L) {
        System.arraycopy(a, i + 1, out, i + 1, n - i - 1);
        break;
      }
    }
    f.r[0] = pack(out, n);
    return true;
  }

  /** Effective (trimmed) length of a limb array. */
  private static int effectiveLength(long[] limbs, int n) {
    while (n > 0 && limbs[n - 1] == 0L) {
      n--;
    }
    return n;
  }

  /** Unsigned {@code a - b} given {@code a >= b} (both canonical). */
  private static long[] subLimbs(long[] a, long[] b) {
    int n = a.length;
    long[] out = new long[n];
    long borrow = 0;
    for (int i = 0; i < n; i++) {
      long y = i < b.length ? b[i] : 0L;
      long s = a[i] - y - borrow;
      // A borrow out occurs iff s > a[i] after subtracting, i.e. the total
      // subtrahend (y + borrow) exceeds a[i]; y + borrow itself can wrap
      // only when y == MAX and borrow == 1, which also borrows.
      borrow = Long.compareUnsigned(a[i], y) < 0
          || (borrow != 0L && a[i] - y == 0L) ? 1L : 0L;
      out[i] = s;
      if (borrow == 0L && i + 1 >= b.length) {
        System.arraycopy(a, i + 1, out, i + 1, n - i - 1);
        break;
      }
    }
    return out;
  }

  // ------------------------------------------------------------------- mul

  /** {@code bigNatMul}: schoolbook for small sizes, BigInteger above. */
  public static boolean bigNatMul(Fiber f, ByteArray av, ByteArray bv) {
    long[] a = limbsOf(av);
    long[] b = limbsOf(bv);
    if (a.length == 0 || b.length == 0) {
      f.r[0] = new ByteArray(0);
      return true;
    }
    long[] p;
    if (a.length <= SCHOOLBOOK_LIMB_CAP && b.length <= SCHOOLBOOK_LIMB_CAP) {
      p = mulSchoolbook(a, b);
    } else {
      p = limbsOf(fromBigInteger(toBigInteger(av).multiply(toBigInteger(bv))));
    }
    f.r[0] = pack(p, p.length);
    return true;
  }

  /** {@code bigNatSqr}: delegates to the multiply path. */
  public static boolean bigNatSqr(Fiber f, ByteArray av) {
    return bigNatMul(f, av, av);
  }

  /** {@code bigNatMulWord#}: multiply by an unsigned 64-bit word. */
  public static boolean bigNatMulWord(Fiber f, ByteArray av, long w) {
    long[] a = limbsOf(av);
    if (a.length == 0 || w == 0L) {
      f.r[0] = new ByteArray(0);
      return true;
    }
    long[] out = new long[a.length + 1];
    long carry = 0;
    for (int i = 0; i < a.length; i++) {
      long lo = a[i] * w;
      long hi = Math.unsignedMultiplyHigh(a[i], w);
      long s = lo + carry;
      long c = Long.compareUnsigned(s, lo) < 0 ? 1L : 0L;
      out[i] = s;
      carry = hi + c;
    }
    out[a.length] = carry;
    f.r[0] = pack(out, out.length);
    return true;
  }

  /**
   * Exact schoolbook multiply. The per-step carry is a full 64-bit value
   * plus a one-bit overflow extension: {@code pHi <= 2^64 - 2} always (the
   * largest 64x64-bit product is {@code (2^64-1)^2}), so {@code pHi + c}
   * with {@code c <= 3} wraps at most once and {@code (carry, carryTop)}
   * always represents the true carry exactly.
   */
  static long[] mulSchoolbook(long[] a, long[] b) {
    int n = a.length;
    int m = b.length;
    long[] acc = new long[n + m];
    for (int i = 0; i < n; i++) {
      long carry = 0;
      long carryTop = 0;
      int k = i;
      for (int j = 0; j < m; j++, k++) {
        long pLo = a[i] * b[j];
        long pHi = Math.unsignedMultiplyHigh(a[i], b[j]);
        long s = acc[k] + pLo;
        long c = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
        s += carry;
        c += Long.compareUnsigned(s, carry) < 0 ? 1L : 0L;
        // carryTop is 0 or 1: adding it wraps at most once.
        long before = s;
        s += carryTop;
        c += Long.compareUnsigned(s, before) < 0 ? 1L : 0L;
        acc[k] = s;
        long nc = pHi + c;
        carryTop = Long.compareUnsigned(nc, pHi) < 0 ? 1L : 0L;
        carry = nc;
      }
      // Flush the (carry, carryTop) pair past the inner-loop window.
      long s = acc[k] + carry;
      long c = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
      long before = s;
      s += carryTop;
      c += Long.compareUnsigned(s, before) < 0 ? 1L : 0L;
      acc[k] = s;
      carry = c;
      k++;
      while (carry != 0L && k < acc.length) {
        s = acc[k] + carry;
        carry = Long.compareUnsigned(s, acc[k]) < 0 ? 1L : 0L;
        acc[k] = s;
        k++;
      }
    }
    return acc;
  }

  // ------------------------------------------------------- word quot / rem

  /**
   * Unsigned 128-by-64 division step: {@code (u1:u0) / v} with {@code u1 < v}
   * (Warren, Hacker's Delight 2nd ed., Figure 9-3 {@code divlu2}). Zero heap
   * allocations on both the single-word and two-word paths.
   */
  private static long quot128(long u1, long u0, long v) {
    if (u1 == 0L) {
      return Long.divideUnsigned(u0, v);
    }
    int s = Long.numberOfLeadingZeros(v);
    long vn = v << s;
    long vn1 = vn >>> 32;
    long vn0 = vn & MASK32;
    long un32 = s == 0 ? u1 : (u1 << s) | (u0 >>> (64 - s));
    long un10 = u0 << s;
    long un1 = un10 >>> 32;
    long un0 = un10 & MASK32;
    long q1 = Long.divideUnsigned(un32, vn1);
    long rhat = un32 - q1 * vn1;
    while ((q1 >>> 32) != 0L || Long.compareUnsigned(q1 * vn0, (rhat << 32) | un1) > 0) {
      q1--;
      rhat += vn1;
      if ((rhat >>> 32) != 0L) {
        break;
      }
    }
    long un21 = (un32 << 32) + un1 - q1 * vn;
    long q0 = Long.divideUnsigned(un21, vn1);
    rhat = un21 - q0 * vn1;
    while ((q0 >>> 32) != 0L || Long.compareUnsigned(q0 * vn0, (rhat << 32) | un0) > 0) {
      q0--;
      rhat += vn1;
      if ((rhat >>> 32) != 0L) {
        break;
      }
    }
    return (q1 << 32) | q0;
  }

  /** Unsigned 128-by-64 remainder step: {@code (u1:u0) % v}. */
  private static long rem128(long u1, long u0, long v) {
    if (u1 == 0L) {
      return Long.remainderUnsigned(u0, v);
    }
    long q = quot128(u1, u0, v);
    return u0 - q * v;
  }

  /**
   * {@code bigNatRemWord#}: unsigned remainder; {@code false} on a zero
   * divisor so STG runs {@code raiseDivZero}.
   */
  public static boolean bigNatRemWord(Fiber f, ByteArray av, long d) {
    if (d == 0L) {
      return false;
    }
    int n = nLimbs(av);
    long rem = 0;
    for (int i = n - 1; i >= 0; i--) {
      rem = rem128(rem, av.readInt64(i << 3), d);
    }
    f.w[0] = rem;
    return true;
  }

  /**
   * {@code bigNatQuotWord#}: unsigned quotient; {@code false} on a zero
   * divisor.
   */
  public static boolean bigNatQuotWord(Fiber f, ByteArray av, long d) {
    if (d == 0L) {
      return false;
    }
    int n = nLimbs(av);
    long[] q = new long[n];
    long rem = 0;
    for (int i = n - 1; i >= 0; i--) {
      long limb = av.readInt64(i << 3);
      long qi = quot128(rem, limb, d);
      q[i] = qi;
      rem = limb - qi * d;
    }
    f.r[0] = pack(q, n);
    return true;
  }

  /**
   * {@code bigNatQuotRemWord#}: unsigned quotient and remainder in one
   * pass; {@code false} on a zero divisor.
   */
  public static boolean bigNatQuotRemWord(Fiber f, ByteArray av, long d) {
    if (d == 0L) {
      return false;
    }
    int n = nLimbs(av);
    long[] q = new long[n];
    long rem = 0;
    for (int i = n - 1; i >= 0; i--) {
      long limb = av.readInt64(i << 3);
      long qi = quot128(rem, limb, d);
      q[i] = qi;
      rem = limb - qi * d;
    }
    f.r[0] = pack(q, n);
    f.w[0] = rem;
    return true;
  }

  // ------------------------------------------------------- multi quot / rem

  /**
   * {@code bigNatQuot}: {@code false} when {@code b == 0}; single-limb
   * divisors use the word path, wider ones go through {@link BigInteger}.
   */
  public static boolean bigNatQuot(Fiber f, ByteArray av, ByteArray bv) {
    int bn = nLimbs(bv);
    if (bn == 0) {
      return false;
    }
    if (compareByteArrays(av, bv) < 0) {
      f.r[0] = ZERO;
      return true;
    }
    if (bn == 1) {
      return bigNatQuotWord(f, av, bv.readInt64(0));
    }
    f.r[0] = fromBigInteger(toBigInteger(av).divide(toBigInteger(bv)));
    return true;
  }

  /** {@code bigNatRem}: {@code false} when {@code b == 0}. */
  public static boolean bigNatRem(Fiber f, ByteArray av, ByteArray bv) {
    int bn = nLimbs(bv);
    if (bn == 0) {
      return false;
    }
    if (compareByteArrays(av, bv) < 0) {
      f.r[0] = nLimbs(av) == 0 ? ZERO : av;
      return true;
    }
    if (bn == 1) {
      long d = bv.readInt64(0);
      long rem = 0;
      int an = nLimbs(av);
      for (int i = an - 1; i >= 0; i--) {
        rem = rem128(rem, av.readInt64(i << 3), d);
      }
      f.r[0] = rem == 0L ? ZERO : pack(new long[]{rem}, 1);
      return true;
    }
    f.r[0] = fromBigInteger(toBigInteger(av).remainder(toBigInteger(bv)));
    return true;
  }

  /**
   * {@code bigNatQuotRem#}: {@code false} when {@code b == 0}; otherwise
   * installs the quotient in {@code f.r[0]} and the remainder in
   * {@code f.r[1]}.
   */
  public static boolean bigNatQuotRem(Fiber f, ByteArray av, ByteArray bv) {
    int bn = nLimbs(bv);
    if (bn == 0) {
      return false;
    }
    if (compareByteArrays(av, bv) < 0) {
      f.r[0] = ZERO;
      f.r[1] = nLimbs(av) == 0 ? ZERO : av;
      return true;
    }
    if (bn == 1) {
      long d = bv.readInt64(0);
      int an = nLimbs(av);
      long[] q = new long[an];
      long rem = 0;
      for (int i = an - 1; i >= 0; i--) {
        long limb = av.readInt64(i << 3);
        long qi = quot128(rem, limb, d);
        q[i] = qi;
        rem = limb - qi * d;
      }
      f.r[0] = pack(q, q.length);
      f.r[1] = rem == 0L ? ZERO : pack(new long[]{rem}, 1);
      return true;
    }
    BigInteger[] qr = toBigInteger(av).divideAndRemainder(toBigInteger(bv));
    f.r[0] = fromBigInteger(qr[0]);
    f.r[1] = fromBigInteger(qr[1]);
    return true;
  }

  // ----------------------------------------------------------------- gcd/pow

  /** {@code bigNatGcd}: Euclid on words, {@link BigInteger} above one limb. */
  public static boolean bigNatGcd(Fiber f, ByteArray av, ByteArray bv) {
    int an = nLimbs(av);
    int bn = nLimbs(bv);
    if (an <= 1 && bn <= 1) {
      long x = an == 0 ? 0L : av.readInt64(0);
      long y = bn == 0 ? 0L : bv.readInt64(0);
      while (y != 0L) {
        long t = Long.remainderUnsigned(x, y);
        x = y;
        y = t;
      }
      f.r[0] = pack(new long[]{x}, 1);
      return true;
    }
    f.r[0] = fromBigInteger(toBigInteger(av).gcd(toBigInteger(bv)));
    return true;
  }

  /**
   * {@code bigNatPowMod}: {@code false} when {@code m == 0}; {@code m == 1}
   * maps every base to the canonical zero.
   */
  public static boolean bigNatPowMod(Fiber f, ByteArray bv, ByteArray ev, ByteArray mv) {
    int mn = nLimbs(mv);
    if (mn == 0) {
      return false;
    }
    if (mn == 1 && mv.readInt64(0) == 1L) {
      f.r[0] = new ByteArray(0);
      return true;
    }
    f.r[0] = fromBigInteger(
        toBigInteger(bv).modPow(toBigInteger(ev), toBigInteger(mv)));
    return true;
  }
}
