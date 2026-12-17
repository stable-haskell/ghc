// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Objects;

/**
 * Pinned {@code bytestring-0.12.2.0} C primitives ({@code cbits/fpstring.c},
 * {@code cbits/shortbytestring.c}) over this RTS's {@link Addr}/{@link
 * ByteArray} carriers, with the exact FFI argument order of {@code
 * Data/ByteString/Internal/Type.hs} ({@code fps_reverse(q,p,n)},
 * {@code fps_intersperse(q,p,n,c)}, {@code fps_maximum(p,len)},
 * {@code fps_minimum(p,len)}, {@code fps_count(str,len,w)} — valid for both
 * pointers and {@code ByteArray#} — {@code fps_sort(p,len)},
 * {@code sbs_elem_index(s,c,n)}).
 *
 * <p>All spans are validated (profile, mutability, subtraction-form bounds,
 * overflow) before any byte is written, so a refusal leaves every
 * destination byte untouched. Unsigned byte values are carried in {@code
 * long} lanes and must lie in {@code [0,255]}. Readable addresses are open
 * native segments and static {@code byte[]} regions (the literal NUL
 * terminator is never inside a validated span); writable addresses are open
 * native segments only — static, pure, and managed addresses refuse writes.
 */
public final class ByteStringPrimitives {
  private ByteStringPrimitives() {}

  /** Exact owner capacity for a readable/writable {@code Addr} span, else refuse. */
  private static long readableCapacity(Addr a, String op) {
    Objects.requireNonNull(a, op + " addr");
    Object owner = a.owner;
    if (owner instanceof byte[] bytes) {
      return bytes.length;
    }
    if (owner instanceof NativeSegment seg) {
      if (seg.isClosed()) {
        throw new IllegalStateException("REFUSED: " + op + " on closed NativeSegment");
      }
      return seg.byteSize();
    }
    throw new IllegalStateException(
        "REFUSED: " + op + " on " + a.profile() + " Addr (no byte span)");
  }

  /** Validate {@code [token, token+len)} inside the owner (subtraction form, no wrap). */
  private static void checkAddrSpan(Addr a, long len, String op, boolean writable) {
    Objects.requireNonNull(a, op + " addr");
    // W304 zero-length read parity (cf. AddrCopyOps Note [W168 Empty
    // nullAddr# Source]): the exact nullAddr# (owner null, token 0, not
    // inert) reads no bytes at len 0, so read-only lanes over it are
    // no-ops (reverse/intersperse sources, count). Writable spans keep
    // full destination validation — a nullAddr# destination still refuses.
    if (len == 0L && !writable && a.owner == null && a.token == 0L && !a.isInertWord()) {
      return;
    }
    long capacity = readableCapacity(a, op);
    if (writable && (!(a.owner instanceof NativeSegment seg) || seg.segment().isReadOnly())) {
      throw new IllegalStateException("REFUSED: " + op + " writes to immutable Addr");
    }
    if (len < 0L) {
      throw new IndexOutOfBoundsException(op + " negative length " + len);
    }
    long token = a.token;
    if (token < 0L || token > capacity || len > capacity - token) {
      throw new IndexOutOfBoundsException(
          op + " span [+" + token + ",+" + len + ") over " + capacity + " bytes");
    }
    if (writable) {
      a.refuseIfLiftedIntersect(op, token, len);
    }
  }

  private static byte checkWord8(long w, String op) {
    if (w < 0L || w > 0xFFL) {
      throw new IllegalArgumentException("REFUSED: " + op + " byte value out of range: " + w);
    }
    return (byte) w;
  }

  /** {@code fps_reverse(q,p,n)}: {@code dst[i] = src[n-1-i]} (C loop order). */
  public static void reverse(Addr dst, Addr src, long len) {
    checkAddrSpan(src, len, "fps_reverse src", false);
    checkAddrSpan(dst, len, "fps_reverse dst", true);
    for (long i = 0L; i < len; i++) {
      dst.writeInt8Off(i, src.readInt8Off(len - 1L - i));
    }
  }

  /** {@code fps_intersperse(q,p,n,c)}: output length {@code 0} if {@code n==0} else {@code 2n-1}. */
  public static void intersperse(Addr dst, Addr src, long len, long sep) {
    byte c = checkWord8(sep, "fps_intersperse");
    long outLen;
    try {
      outLen = len == 0L ? 0L : Math.addExact(Math.multiplyExact(len, 2L), -1L);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("fps_intersperse output length overflow: " + len);
    }
    if (outLen < 0L) {
      throw new IndexOutOfBoundsException("fps_intersperse negative length " + len);
    }
    checkAddrSpan(src, len, "fps_intersperse src", false);
    checkAddrSpan(dst, outLen, "fps_intersperse dst", true);
    long i = 0L;
    while (i < len) {
      if (i > 0L) {
        dst.writeInt8Off(2L * i - 1L, c);
      }
      dst.writeInt8Off(2L * i, src.readInt8Off(i));
      i++;
    }
  }

  /** {@code fps_maximum(p,len)}: unsigned maximum; empty refuses (C dereferences {@code *p}). */
  public static long maximum(Addr src, long len) {
    checkAddrSpan(src, len, "fps_maximum", false);
    if (len == 0L) {
      throw new IllegalArgumentException("REFUSED: fps_maximum on empty span");
    }
    long best = src.readInt8Off(0L) & 0xFFL;
    for (long i = 1L; i < len; i++) {
      long v = src.readInt8Off(i) & 0xFFL;
      if (v > best) {
        best = v;
      }
    }
    return best;
  }

  /** {@code fps_minimum(p,len)}: unsigned minimum; empty refuses (C dereferences {@code *p}). */
  public static long minimum(Addr src, long len) {
    checkAddrSpan(src, len, "fps_minimum", false);
    if (len == 0L) {
      throw new IllegalArgumentException("REFUSED: fps_minimum on empty span");
    }
    long best = src.readInt8Off(0L) & 0xFFL;
    for (long i = 1L; i < len; i++) {
      long v = src.readInt8Off(i) & 0xFFL;
      if (v < best) {
        best = v;
      }
    }
    return best;
  }

  /** {@code fps_count(str,len,w)} over an {@link Addr} or a {@link ByteArray}. */
  public static long count(Object carrier, long len, long word) {
    byte w = checkWord8(word, "fps_count");
    long n = 0L;
    if (carrier instanceof Addr a) {
      checkAddrSpan(a, len, "fps_count", false);
      for (long i = 0L; i < len; i++) {
        if (a.readInt8Off(i) == w) {
          n++;
        }
      }
      return n;
    }
    if (carrier instanceof ByteArray ba) {
      checkByteArraySpan(ba, len, "fps_count");
      for (long i = 0L; i < len; i++) {
        if (ba.readInt8((int) i) == w) {
          n++;
        }
      }
      return n;
    }
    throw new IllegalStateException(
        "REFUSED: fps_count carrier " + (carrier == null ? "null" : carrier.getClass().getName()));
  }

  /** {@code fps_sort(p,len)}: ascending unsigned order (qsort result; counting sort). */
  public static void sort(Addr dst, long len) {
    checkAddrSpan(dst, len, "fps_sort", true);
    long[] counts = new long[256];
    for (long i = 0L; i < len; i++) {
      counts[dst.readInt8Off(i) & 0xFF]++;
    }
    long at = 0L;
    for (int v = 0; v < 256; v++) {
      for (long k = 0L; k < counts[v]; k++) {
        dst.writeInt8Off(at++, (byte) v);
      }
    }
  }

  /** {@code sbs_elem_index(s,c,n)}: first index of {@code word} in {@code [0,n)}, or {@code -1}. */
  public static long elemIndex(ByteArray ba, long word, long len) {
    byte w = checkWord8(word, "sbs_elem_index");
    Objects.requireNonNull(ba, "sbs_elem_index ByteArray");
    checkByteArraySpan(ba, len, "sbs_elem_index");
    for (long i = 0L; i < len; i++) {
      if (ba.readInt8((int) i) == w) {
        return i;
      }
    }
    return -1L;
  }

  private static void checkByteArraySpan(ByteArray ba, long len, String op) {
    if (len < 0L || len > ba.length()) {
      throw new IndexOutOfBoundsException(
          op + " length " + len + " over ByteArray length " + ba.length());
    }
  }
}
