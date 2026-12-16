// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pinned {@code text-2.1.3} C primitives over RTS byte storage: the Java
 * bodies of {@code _hs_text_measure_off}, {@code _hs_text_memchr},
 * {@code _hs_text_is_ascii_offset}, {@code _hs_text_is_ascii}, and
 * {@code _hs_text_reverse} (cbits {@code measure_off.c}, {@code utils.c},
 * {@code is_ascii.c}, {@code reverse.c}), as declared by
 * {@code Data.Text.Internal.Measure}, {@code .ArrayUtils}, {@code .IsAscii},
 * and {@code .Reverse}.
 *
 * <p>Argument order mirrors the C signatures exactly. Offsets and lengths
 * are byte counts (code units); {@code measureOff} counts code points.
 * Every entry point fails closed before any mutation: a null array, a
 * negative or overflowing offset/length/count, a span past the logical
 * length, a malformed UTF-8 sequence (invalid lead bytes, continuation
 * bytes {@code 0x80..0xBF}, truncation, overlong forms, UTF-16 surrogate
 * code points, values past U+10FFFF), a frozen reverse destination, or an unsupported
 * {@link Addr} profile refuses deterministically. The C routines assume
 * valid UTF-8 and do not check it; the structural validation here runs
 * over exactly the bytes the C body would consume, so results on valid
 * input are identical and malformed input never yields a miscount or a
 * partial write.
 */
public final class TextPrimitives {
  private TextPrimitives() {}

  /**
   * {@code _hs_text_measure_off(arr, off, len, cnt)}: byte length of the
   * first {@code cnt} code points in {@code arr[off, off+len)} when the
   * span holds at least {@code cnt}, else the negated total code-point
   * count of the span. {@code cnt == 0} or an empty span returns 0.
   */
  public static long measureOff(ByteArray arr, long off, long len, long cnt) {
    checkSpan(arr, off, len, "measureOff");
    // cnt is an unsigned CSize. Large values request the entire buffer.
    long pos = off;
    long end = off + len;
    long seen = 0;
    while (Long.compareUnsigned(seen, cnt) < 0 && pos < end) {
      pos += checkedWidth(arr, pos, end, "measureOff");
      seen++;
    }
    return seen == cnt ? pos - off : -seen;
  }

  /**
   * {@code _hs_text_memchr(arr, off, len, byte)}: offset relative to
   * {@code off} of the first {@code byte} in {@code arr[off, off+len)},
   * or {@code -1} when absent. {@code byte} must fit in {@code [0, 255]}
   * (the Haskell {@code Word8} domain); anything else refuses.
   */
  public static long memchr(ByteArray arr, long off, long len, long needle) {
    checkSpan(arr, off, len, "memchr");
    if (needle < 0 || needle > 0xFF) {
      throw bounds("memchr byte " + needle);
    }
    return arr.elemIndex((int) off, (int) len, (byte) needle);
  }

  /**
   * {@code _hs_text_is_ascii_offset(arr, off, len)}: length of the
   * ASCII-compatible prefix (bytes {@code < 0x80}) of
   * {@code arr[off, off+len)}. A byte-count distinction only: no UTF-8
   * validation runs, and the first byte {@code >= 0x80} (lead or stray
   * continuation) ends the prefix exactly as in C.
   */
  public static long isAsciiOffset(ByteArray arr, long off, long len) {
    checkSpan(arr, off, len, "isAsciiOffset");
    long end = off + len;
    long pos = off;
    while (pos < end && (arr.readInt8((int) pos) & 0xFF) < 0x80) {
      pos++;
    }
    return pos - off;
  }

  /**
   * {@code _hs_text_is_ascii(start, end)}: length of the ASCII-compatible
   * prefix of the span from {@code start} up to but not including
   * {@code end}. Both addresses must share one supported profile
   * ({@code NATIVE} on one open segment, or {@code STATIC} on one byte
   * owner) with {@code start <= end} inside that owner; pure and managed
   * identity addresses carry no byte span and refuse.
   */
  public static long isAscii(Addr start, Addr end) {
    if (start == null || end == null) {
      throw refused("isAscii null Addr");
    }
    Addr.Profile profile = start.profile();
    if (profile != end.profile()) {
      throw refused("isAscii cross-profile " + profile + " vs " + end.profile());
    }
    switch (profile) {
      case NATIVE -> {
        if (start.owner != end.owner
            || !(start.owner instanceof NativeSegment seg)
            || seg.isClosed()) {
          throw refused("isAscii NATIVE across distinct or closed owners");
        }
        long size = seg.byteSize();
        checkAddrSpan(start.token, end.token, size, "isAscii");
        long pos = start.token;
        while (pos < end.token && (seg.getByte(pos) & 0xFF) < 0x80) {
          pos++;
        }
        return pos - start.token;
      }
      case STATIC -> {
        byte[] bytes = (byte[]) start.owner;
        if (start.owner != end.owner) {
          throw refused("isAscii STATIC across distinct owners");
        }
        checkAddrSpan(start.token, end.token, bytes.length, "isAscii");
        long pos = start.token;
        while (pos < end.token && (bytes[(int) pos] & 0xFF) < 0x80) {
          pos++;
        }
        return pos - start.token;
      }
      default -> throw refused("isAscii on " + profile + " Addr (no byte span)");
    }
  }

  /**
   * {@code _hs_text_reverse(dst, src, off, len)}: writes the code-point
   * reversal of {@code src[off, off+len)} into {@code dst[0, len)},
   * preserving each multi-byte sequence. The whole source is snapshotted
   * and structurally validated before the first store, so a malformed
   * span, a frozen destination, or a short destination refuses with
   * {@code dst} untouched, and an aliased destination reverses correctly.
   */
  public static void reverse(ByteArray dst, ByteArray src, long off, long len) {
    if (dst == null || src == null) {
      throw refused("reverse null ByteArray");
    }
    checkSpan(src, off, len, "reverse");
    if (len > dst.length()) {
      throw bounds("reverse len " + len + " over dst length " + dst.length());
    }
    if (dst.isFrozen()) {
      throw refused("reverse into frozen ByteArray");
    }
    int n = (int) len;
    byte[] snap = new byte[n];
    for (int i = 0; i < n; i++) {
      snap[i] = src.readInt8((int) off + i);
    }
    long end = len;
    long pos = 0;
    while (pos < end) {
      pos += checkedWidth(snap, pos, end, "reverse");
    }
    long dstPos = len;
    pos = 0;
    while (pos < end) {
      int w = widthOf(snap[(int) pos] & 0xFF);
      dstPos -= w;
      for (int k = 0; k < w; k++) {
        dst.writeInt8((int) dstPos + k, snap[(int) pos + k]);
      }
      pos += w;
    }
  }

  /**
   * Lead-byte width dispatch shared with the C bodies and {@code
   * utf8LengthByLeader}. Invalid leads refuse (W304): stray continuations
   * {@code 0x80..0xBF}, overlong-only {@code 0xC0..0xC1}, and {@code
   * 0xF5..0xFF} (past U+10FFFF) start no valid scalar.
   */
  private static int widthOf(int lead) {
    if (lead < 0x80) {
      return 1;
    }
    if (lead >= 0xC2 && lead <= 0xDF) {
      return 2;
    }
    if (lead >= 0xE0 && lead <= 0xEF) {
      return 3;
    }
    if (lead >= 0xF0 && lead <= 0xF4) {
      return 4;
    }
    throw refused("malformed UTF-8 lead byte 0x" + Integer.toHexString(lead));
  }

  /** Second-byte scalar constraints: overlong E0/F0 floors, ED surrogate cap, F4 ceiling. */
  private static boolean badSecond(int lead, int second) {
    return (lead == 0xE0 && second < 0xA0)
        || (lead == 0xED && second > 0x9F)
        || (lead == 0xF0 && second < 0x90)
        || (lead == 0xF4 && second > 0x8F);
  }

  /** Width of the sequence at {@code pos} in {@code arr}, refusing malformed structure. */
  private static long checkedWidth(ByteArray arr, long pos, long end, String op) {
    int lead = arr.readInt8((int) pos) & 0xFF;
    int w = widthOf(lead);
    if (w > end - pos) {
      throw refused(op + " truncated UTF-8 sequence at " + pos);
    }
    if (w > 1 && badSecond(lead, arr.readInt8((int) (pos + 1)) & 0xFF)) {
      throw refused(op + " malformed UTF-8 scalar (overlong/surrogate/range) at " + pos);
    }
    for (int k = 1; k < w; k++) {
      int b = arr.readInt8((int) (pos + k)) & 0xFF;
      if (b < 0x80 || b > 0xBF) {
        throw refused(op + " malformed UTF-8 continuation at " + (pos + k));
      }
    }
    return w;
  }

  /** Width of the sequence at {@code pos} in {@code snap}, refusing malformed structure. */
  private static long checkedWidth(byte[] snap, long pos, long end, String op) {
    int lead = snap[(int) pos] & 0xFF;
    int w = widthOf(lead);
    if (w > end - pos) {
      throw refused(op + " truncated UTF-8 sequence at " + pos);
    }
    if (w > 1 && badSecond(lead, snap[(int) (pos + 1)] & 0xFF)) {
      throw refused(op + " malformed UTF-8 scalar (overlong/surrogate/range) at " + pos);
    }
    for (int k = 1; k < w; k++) {
      int b = snap[(int) (pos + k)] & 0xFF;
      if (b < 0x80 || b > 0xBF) {
        throw refused(op + " malformed UTF-8 continuation at " + (pos + k));
      }
    }
    return w;
  }

  private static void checkSpan(ByteArray arr, long off, long len, String op) {
    if (arr == null) {
      throw refused(op + " null ByteArray");
    }
    long limit = arr.length();
    if (off < 0 || len < 0 || off > limit || len > limit - off) {
      throw bounds(op + " span [" + off + ", +" + len + ") over length " + limit);
    }
  }

  private static void checkAddrSpan(long start, long end, long size, String op) {
    if (start < 0 || end < start || end > size) {
      throw bounds(op + " span [" + start + ", " + end + ") over " + size + " bytes");
    }
  }

  private static IndexOutOfBoundsException bounds(String detail) {
    return new IndexOutOfBoundsException("REFUSED: " + detail);
  }

  private static IllegalStateException refused(String detail) {
    return new IllegalStateException("REFUSED: " + detail);
  }
}
