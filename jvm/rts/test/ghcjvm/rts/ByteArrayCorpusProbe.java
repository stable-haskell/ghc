// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Unit-test mirror of conformance/bytearray LEWidths/Compare/Char fingerprints.
 * Not a mutant-evidence channel (BC-2: kills go through conformance-mutation-check).
 */
public final class ByteArrayCorpusProbe {
  private ByteArrayCorpusProbe() {}

  /** Matches ByteArrayLEWidths expected (BC-3/BC-4 dumps; same packed slots). */
  public static final long LE_WIDTHS_EXPECTED = 105799952348839391L;

  /** Matches ByteArrayCompare expected (extra uneqOff/len2 signums are 0). */
  public static final long COMPARE_EXPECTED = 12L;

  /** Matches ByteArrayChar expected (1-byte Char). */
  public static final long CHAR_EXPECTED = 131596551L;

  public static long leWidths() {
    ByteArray ba = ByteArrayOps.newByteArray(128);
    ByteArrayOps.writeWord16(ba, 1, 0xBEEF);
    ByteArrayOps.writeInt16(ba, 4, -32768);
    ByteArrayOps.writeFloatBits(ba, 4, Float.floatToRawIntBits(1.0f) & 0xffffffffL);
    ByteArrayOps.writeDoubleBits(ba, 3, Double.doubleToRawLongBits(1.0));
    ByteArrayOps.writeAsWord16(ba, 5, 0xAABB);
    ByteArrayOps.writeAsWord32(ba, 11, 0x01020304L);
    ByteArrayOps.writeInt32(ba, 8, -2147483648);
    ByteArrayOps.writeWord64(ba, 6, 0x0102030405060708L);
    ByteArrayOps.writeInt64(ba, 7, -1L);
    ByteArrayOps.writeInt(ba, 8, 0x1122334455667788L);
    ByteArrayOps.writeWord(ba, 9, 0x99AABBCCDDEEFF00L);
    ByteArrayOps.writeInt8(ba, 80, -128);

    long w16lo = ByteArrayOps.indexWord8(ba, 2);
    long w16hi = ByteArrayOps.indexWord8(ba, 3);
    long i16hi = ByteArrayOps.indexWord8(ba, 9);
    long i16 = ByteArrayOps.indexInt16(ba, 4);
    long f80 = ByteArrayOps.indexWord8(ba, 18);
    long f3f = ByteArrayOps.indexWord8(ba, 19);
    long fBits = ByteArrayOps.indexFloatBits(ba, 4);
    long df0 = ByteArrayOps.indexWord8(ba, 30);
    long d3f = ByteArrayOps.indexWord8(ba, 31);
    long dBits = ByteArrayOps.indexDoubleBits(ba, 3);
    long asLo = ByteArrayOps.indexWord8(ba, 5);
    long asHi = ByteArrayOps.indexWord8(ba, 6);
    long as16 = ByteArrayOps.asWord16(ba, 5);
    long as32_0 = ByteArrayOps.indexWord8(ba, 11);
    long as32_1 = ByteArrayOps.indexWord8(ba, 12);
    long as32_2 = ByteArrayOps.indexWord8(ba, 13);
    long as32_3 = ByteArrayOps.indexWord8(ba, 14);
    long as32 = ByteArrayOps.asWord32(ba, 11);
    long i32_0 = ByteArrayOps.indexWord8(ba, 32);
    long i32_3 = ByteArrayOps.indexWord8(ba, 35);
    long i32 = ByteArrayOps.indexInt32(ba, 8);
    long w64lo = ByteArrayOps.indexWord8(ba, 48);
    long w64hi = ByteArrayOps.indexWord8(ba, 55);
    long w64 = ByteArrayOps.indexWord64(ba, 6);
    long i64 = ByteArrayOps.indexInt64(ba, 7);
    long ivlo = ByteArrayOps.indexWord8(ba, 64);
    long ivhi = ByteArrayOps.indexWord8(ba, 71);
    long iv = ByteArrayOps.indexInt(ba, 8);
    long wvlo = ByteArrayOps.indexWord8(ba, 72);
    long wvhi = ByteArrayOps.indexWord8(ba, 79);
    long wv = ByteArrayOps.indexWord(ba, 9);
    long i8 = ByteArrayOps.indexInt8(ba, 80);

    boolean ok1 = w16lo == 0xEF && w16hi == 0xBE;
    boolean ok2 = i16hi == 0x80 && i16 == -32768;
    boolean ok3 = f80 == 0x80 && f3f == 0x3F;
    boolean ok4 = fBits == (Float.floatToRawIntBits(1.0f) & 0xffffffffL) && df0 == 0xF0;
    boolean ok5 = d3f == 0x3F && dBits == Double.doubleToRawLongBits(1.0);
    boolean ok6 = asLo == 0xBB && asHi == 0xAA;
    boolean ok7 = as16 == 0xAABB;
    boolean okAs32 =
        as32_0 == 0x04
            && as32_1 == 0x03
            && as32_2 == 0x02
            && as32_3 == 0x01
            && as32 == 0x01020304L;
    boolean okI32 = i32_0 == 0x00 && i32_3 == 0x80 && i32 == -2147483648;
    boolean okW64b = w64lo == 0x08 && w64hi == 0x01;
    boolean ok8 = w64 == 0x0102030405060708L && i64 == -1L;
    boolean okIVb = ivlo == 0x88 && ivhi == 0x11;
    boolean okWVb = wvlo == 0x00 && wvhi == 0x99;
    boolean ok9 = iv == 0x1122334455667788L && wv == 0x99AABBCCDDEEFF00L;
    boolean ok10 = i8 == -128;
    long ok =
        (ok1
                && ok2
                && ok3
                && ok4
                && ok5
                && ok6
                && ok7
                && okAs32
                && okI32
                && okW64b
                && ok8
                && okIVb
                && okWVb
                && ok9
                && ok10)
            ? 1L
            : 0L;
    return ok
        + (w16lo << 1)
        + (w16hi << 9)
        + (i16hi << 17)
        + (f80 << 25)
        + (f3f << 33)
        + (df0 << 41)
        + (asLo << 49);
  }

  private static long signum(long x) {
    if (x < 0) {
      return -1;
    }
    if (x > 0) {
      return 1;
    }
    return 0;
  }

  public static long compareFp() {
    ByteArray a = ByteArrayOps.newByteArray(8);
    ByteArray b = ByteArrayOps.newByteArray(8);
    ByteArray c = ByteArrayOps.newByteArray(8);
    ByteArray d = ByteArrayOps.newByteArray(8);
    ByteArray e = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(a, 0, 8, 5);
    ByteArrayOps.set(b, 0, 8, 5);
    ByteArrayOps.set(c, 0, 8, 5);
    ByteArrayOps.set(d, 0, 8, 5);
    ByteArrayOps.set(e, 0, 8, 5);
    ByteArrayOps.writeWord8(b, 3, 0x80);
    ByteArrayOps.writeWord8(c, 0, 1);
    ByteArrayOps.writeWord8(c, 3, 0x80);
    ByteArrayOps.writeWord8(d, 0, 2);
    ByteArrayOps.writeWord8(d, 3, 0x80);
    ByteArrayOps.writeWord8(e, 4, 0x80);
    ByteArrayOps.writeWord8(e, 2, 9);
    ByteArray fa = ByteArrayOps.freeze(a);
    ByteArray fb = ByteArrayOps.freeze(b);
    ByteArray fc = ByteArrayOps.freeze(c);
    ByteArray fd = ByteArrayOps.freeze(d);
    ByteArray fe = ByteArrayOps.freeze(e);
    long eq = ByteArrayOps.compare(fa, 0, fa, 0, 4);
    long lessHi = ByteArrayOps.compare(fa, 3, fb, 3, 1);
    long greaterHi = ByteArrayOps.compare(fb, 3, fa, 3, 1);
    long eqOff = ByteArrayOps.compare(fc, 3, fd, 3, 1);
    long uneqOff = ByteArrayOps.compare(fc, 3, fe, 4, 1);
    long len2 = ByteArrayOps.compare(fe, 0, fa, 0, 2);
    return signum(eq)
        + (signum(lessHi) << 2)
        + (signum(greaterHi) << 4)
        + (signum(eqOff) << 6)
        + (signum(uneqOff) << 8)
        + (signum(len2) << 10);
  }

  public static long charFp() {
    ByteArray ba = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeChar(ba, 1, 'A');
    ByteArrayOps.writeWideChar(ba, 1, 0x1F600L);
    long b0 = ByteArrayOps.indexWord8(ba, 0);
    long b1 = ByteArrayOps.indexWord8(ba, 1);
    ByteArray fr = ByteArrayOps.freeze(ba);
    long ch = ByteArrayOps.indexChar(fr, 1);
    long asCh = ByteArrayOps.asChar(fr, 1);
    long wc = ByteArrayOps.indexWideChar(fr, 1);
    long okChar = (b0 == 0 && b1 == 65 && ch == 'A' && asCh == 'A') ? 1L : 0L;
    long okWide = (wc == 0x1F600L) ? 1L : 0L;
    return okChar + (okWide << 1) + (ch << 2) + (wc << 10);
  }

  public static void main(String[] args) {
    long lew = leWidths();
    long cmp = compareFp();
    long ch = charFp();
    System.out.println(
        "leWidths="
            + lew
            + " expected="
            + LE_WIDTHS_EXPECTED
            + (lew == LE_WIDTHS_EXPECTED ? " OK" : " DIFFERENT"));
    System.out.println(
        "compare="
            + cmp
            + " expected="
            + COMPARE_EXPECTED
            + (cmp == COMPARE_EXPECTED ? " OK" : " DIFFERENT"));
    System.out.println(
        "char="
            + ch
            + " expected="
            + CHAR_EXPECTED
            + (ch == CHAR_EXPECTED ? " OK" : " DIFFERENT"));
    boolean green =
        lew == LE_WIDTHS_EXPECTED && cmp == COMPARE_EXPECTED && ch == CHAR_EXPECTED;
    if (!green) {
      System.out.println("BYTEARRAY-CORPUS-PROBE: RED");
      System.exit(1);
    }
    System.out.println("BYTEARRAY-CORPUS-PROBE: GREEN");
  }
}
