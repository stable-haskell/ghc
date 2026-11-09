// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Primop-facing ByteArray# / MutableByteArray# helpers (W1.13).
 * Word lanes are {@code long}; reference lanes are {@link ByteArray}.
 * Multi-byte accesses use {@link ByteArray#NATIVE_ORDER} (little-endian).
 */
public final class ByteArrayOps {
  private ByteArrayOps() {}

  public static ByteArray newByteArray(long nBytes) {
    return new ByteArray(checkSize(nBytes), false);
  }

  public static ByteArray newPinnedByteArray(long nBytes) {
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      return new ByteArray(checkSize(nBytes), true, 16L);
    }
    return new ByteArray(checkSize(nBytes), true);
  }

  public static ByteArray newAlignedPinnedByteArray(long nBytes, long align) {
    // GHC requires a power-of-two alignment. Its pinned allocator supplies at
    // least word alignment, so requests below the 64-bit word size normalize
    // to the existing 8-byte direct-storage minimum here as well.
    if (align <= 0 || (align & (align - 1L)) != 0L) {
      throw new IllegalArgumentException("align " + align);
    }
    long effectiveAlignment = Math.max(8L, align);
    return new ByteArray(checkSize(nBytes), true, effectiveAlignment);
  }

  public static long isPinned(Object ba) {
    return asBA(ba).isPinned() ? 1L : 0L;
  }

  public static long isWeaklyPinned(Object ba) {
    return asBA(ba).isWeaklyPinned() ? 1L : 0L;
  }

  /** Mutable pinned storage only; no silent pinning or frozen snapshot. */
  public static Addr mutableByteArrayContents(Object ba) {
    return asBA(ba).mutableContents();
  }

  /** Frozen pinned storage only; retains the writable canonical Addr view. */
  public static Addr byteArrayContents(Object ba) {
    return asBA(ba).immutableContents();
  }

  public static void shrink(Object ba, long n) {
    asBA(ba).shrink(checkSize(n));
  }

  public static ByteArray resize(Object ba, long n) {
    return asBA(ba).resize(checkSize(n));
  }

  public static ByteArray freeze(Object ba) {
    return asBA(ba).freeze();
  }

  public static ByteArray thaw(Object ba) {
    return asBA(ba).thaw();
  }

  public static long sizeof(Object ba) {
    return asBA(ba).length();
  }

  public static void set(Object ba, long off, long len, long byteVal) {
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/setRange exactly as unchecked.
    asBA(ba).setRange(checkSize(off), checkSize(len), (byte) byteVal);
  }

  public static void copy(
      Object src, long srcOff, Object dst, long dstOff, long n) {
    if (Boolean.getBoolean("ghcjvm.checkPrimBounds")) {
      ByteArray s = asBA(src);
      ByteArray d = asBA(dst);
      // D-122: no zero-length early return: the range validation below
      // still runs on empty ranges (end-exact OK, past-end refused).
      if (n > 0 && s.isFrozen() && s.sharesStorageWith(d)
          && Math.max(srcOff, dstOff) < Math.min(srcOff + n, dstOff + n)) {
        throw new IndexOutOfBoundsException("memcpy range overlap");
      }
    }
    ByteArray.copy(asBA(src), checkSize(srcOff), asBA(dst), checkSize(dstOff), checkSize(n));
  }

  public static long compare(
      Object a, long aOff, Object b, long bOff, long n) {
    // D-122: no zero-length shortcut on the checked path: negative and
    // past-end offsets refuse via checkSize/compare exactly as unchecked.
    return ByteArray.compare(
        asBA(a), checkSize(aOff), asBA(b), checkSize(bOff), checkSize(n));
  }

  // --- byte index (Word8 / Int8 / Char as byte) ---

  public static long indexWord8(Object ba, long i) {
    return asBA(ba).readInt8(checkSize(i)) & 0xffL;
  }

  public static long indexInt8(Object ba, long i) {
    return asBA(ba).readInt8(checkSize(i));
  }

  public static void writeWord8(Object ba, long i, long v) {
    asBA(ba).writeInt8(checkSize(i), (byte) v);
  }

  public static void writeInt8(Object ba, long i, long v) {
    asBA(ba).writeInt8(checkSize(i), (byte) v);
  }

  // --- element-indexed widths (index in elements) ---

  public static long indexWord16(Object ba, long i) {
    return asBA(ba).readInt16(elem(i, 2)) & 0xffffL;
  }

  public static long indexInt16(Object ba, long i) {
    return asBA(ba).readInt16(elem(i, 2));
  }

  public static void writeWord16(Object ba, long i, long v) {
    asBA(ba).writeInt16(elem(i, 2), (short) v);
  }

  public static void writeInt16(Object ba, long i, long v) {
    asBA(ba).writeInt16(elem(i, 2), (short) v);
  }

  public static long indexWord32(Object ba, long i) {
    return asBA(ba).readInt32(elem(i, 4)) & 0xffffffffL;
  }

  public static long indexInt32(Object ba, long i) {
    return asBA(ba).readInt32(elem(i, 4));
  }

  public static void writeWord32(Object ba, long i, long v) {
    asBA(ba).writeInt32(elem(i, 4), (int) v);
  }

  public static void writeInt32(Object ba, long i, long v) {
    asBA(ba).writeInt32(elem(i, 4), (int) v);
  }

  public static long indexWord64(Object ba, long i) {
    return asBA(ba).readInt64(elem(i, 8));
  }

  public static long indexInt64(Object ba, long i) {
    return asBA(ba).readInt64(elem(i, 8));
  }

  public static void writeWord64(Object ba, long i, long v) {
    asBA(ba).writeInt64(elem(i, 8), v);
  }

  public static void writeInt64(Object ba, long i, long v) {
    asBA(ba).writeInt64(elem(i, 8), v);
  }

  public static long indexWord(Object ba, long i) {
    return indexWord64(ba, i);
  }

  public static long indexInt(Object ba, long i) {
    return indexInt64(ba, i);
  }

  public static void writeWord(Object ba, long i, long v) {
    writeWord64(ba, i, v);
  }

  public static void writeInt(Object ba, long i, long v) {
    writeInt64(ba, i, v);
  }

  public static long indexFloatBits(Object ba, long i) {
    return Float.floatToRawIntBits(asBA(ba).readFloat(elem(i, 4))) & 0xffffffffL;
  }

  public static void writeFloatBits(Object ba, long i, long bits) {
    asBA(ba).writeFloat(elem(i, 4), Float.intBitsToFloat((int) bits));
  }

  public static long indexDoubleBits(Object ba, long i) {
    return Double.doubleToRawLongBits(asBA(ba).readDouble(elem(i, 8)));
  }

  public static void writeDoubleBits(Object ba, long i, long bits) {
    asBA(ba).writeDouble(elem(i, 8), Double.longBitsToDouble(bits));
  }

  public static long indexChar(Object ba, long i) {
    // GHC CharArray# / indexCharArray#: 1-byte Latin-1 element (WideChar is 4).
    return indexWord8(ba, i);
  }

  public static void writeChar(Object ba, long i, long v) {
    writeWord8(ba, i, v);
  }

  public static long indexWideChar(Object ba, long i) {
    return indexWord32(ba, i);
  }

  public static void writeWideChar(Object ba, long i, long v) {
    writeWord32(ba, i, v);
  }

  // --- Word8ArrayAs* (byte offset) ---

  public static long asWord16(Object ba, long off) {
    return asBA(ba).readInt16(checkSize(off)) & 0xffffL;
  }

  public static long asInt16(Object ba, long off) {
    return asBA(ba).readInt16(checkSize(off));
  }

  public static void writeAsWord16(Object ba, long off, long v) {
    asBA(ba).writeInt16(checkSize(off), (short) v);
  }

  public static void writeAsInt16(Object ba, long off, long v) {
    asBA(ba).writeInt16(checkSize(off), (short) v);
  }

  public static long asWord32(Object ba, long off) {
    return asBA(ba).readInt32(checkSize(off)) & 0xffffffffL;
  }

  public static long asInt32(Object ba, long off) {
    return asBA(ba).readInt32(checkSize(off));
  }

  public static void writeAsWord32(Object ba, long off, long v) {
    asBA(ba).writeInt32(checkSize(off), (int) v);
  }

  public static void writeAsInt32(Object ba, long off, long v) {
    asBA(ba).writeInt32(checkSize(off), (int) v);
  }

  public static long asWord64(Object ba, long off) {
    return asBA(ba).readInt64(checkSize(off));
  }

  public static long asInt64(Object ba, long off) {
    return asBA(ba).readInt64(checkSize(off));
  }

  public static void writeAsWord64(Object ba, long off, long v) {
    asBA(ba).writeInt64(checkSize(off), v);
  }

  public static void writeAsInt64(Object ba, long off, long v) {
    asBA(ba).writeInt64(checkSize(off), v);
  }

  public static long asWord(Object ba, long off) {
    return asWord64(ba, off);
  }

  public static long asInt(Object ba, long off) {
    return asInt64(ba, off);
  }

  public static void writeAsWord(Object ba, long off, long v) {
    writeAsWord64(ba, off, v);
  }

  public static void writeAsInt(Object ba, long off, long v) {
    writeAsInt64(ba, off, v);
  }

  public static long asFloatBits(Object ba, long off) {
    return Float.floatToRawIntBits(asBA(ba).readFloat(checkSize(off))) & 0xffffffffL;
  }

  public static void writeAsFloatBits(Object ba, long off, long bits) {
    asBA(ba).writeFloat(checkSize(off), Float.intBitsToFloat((int) bits));
  }

  public static long asDoubleBits(Object ba, long off) {
    return Double.doubleToRawLongBits(asBA(ba).readDouble(checkSize(off)));
  }

  public static void writeAsDoubleBits(Object ba, long off, long bits) {
    asBA(ba).writeDouble(checkSize(off), Double.longBitsToDouble(bits));
  }

  public static long asChar(Object ba, long off) {
    // Word8ArrayAsChar#: 1-byte read at a byte offset (zero-extended).
    return indexWord8(ba, off);
  }

  public static void writeAsChar(Object ba, long off, long v) {
    writeWord8(ba, off, v);
  }

  public static long asWideChar(Object ba, long off) {
    return asWord32(ba, off);
  }

  public static void writeAsWideChar(Object ba, long off, long v) {
    writeAsWord32(ba, off, v);
  }

  private static ByteArray asBA(Object o) {
    if (!(o instanceof ByteArray ba)) {
      throw new IllegalArgumentException("not a ByteArray: " + o);
    }
    return ba;
  }

  /** R-8 / AR-7: out-of-int sizes fault with {@link ArithmeticException}. */
  private static int checkSize(long n) {
    if (n < 0) {
      throw new IndexOutOfBoundsException("size " + n);
    }
    try {
      return Math.toIntExact(n);
    } catch (ArithmeticException e) {
      throw new ArithmeticException("size " + n);
    }
  }

  // --- word/32/64 atomics (ADR 0022 D4; element-indexed lanes) ---

  public static long atomicReadWord(Object ba, long i) {
    return asBA(ba).atomicReadWord(elem(i, 8));
  }

  public static void atomicWriteWord(Object ba, long i, long v) {
    asBA(ba).atomicWriteWord(elem(i, 8), v);
  }

  public static long casWord(Object ba, long i, long expected, long desired) {
    return asBA(ba).casWord(elem(i, 8), expected, desired);
  }

  /**
   * 32-bit CAS: low 32 bits of {@code expected}/{@code desired} select the
   * lane value; the witness returns sign-extended to {@code long}.
   */
  public static long casInt32(Object ba, long i, long expected, long desired) {
    return asBA(ba).casInt32(elem(i, 4), (int) expected, (int) desired);
  }

  public static long casInt64(Object ba, long i, long expected, long desired) {
    return asBA(ba).casInt64(elem(i, 8), expected, desired);
  }

  public static long fetchAddWord(Object ba, long i, long v) {
    return asBA(ba).fetchAddWord(elem(i, 8), v);
  }

  public static long fetchSubWord(Object ba, long i, long v) {
    return asBA(ba).fetchSubWord(elem(i, 8), v);
  }

  public static long fetchAndWord(Object ba, long i, long v) {
    return asBA(ba).fetchAndWord(elem(i, 8), v);
  }

  public static long fetchOrWord(Object ba, long i, long v) {
    return asBA(ba).fetchOrWord(elem(i, 8), v);
  }

  public static long fetchXorWord(Object ba, long i, long v) {
    return asBA(ba).fetchXorWord(elem(i, 8), v);
  }

  private static int elem(long i, int width) {
    // Refuse silent wrap of index×width (BA-8 / AR-7 sibling).
    long off;
    try {
      off = Math.multiplyExact(i, (long) width);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("index*width overflow: " + i + "*" + width);
    }
    return checkSize(off);
  }
}
