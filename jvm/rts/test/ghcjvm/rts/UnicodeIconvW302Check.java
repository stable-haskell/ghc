// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;

/**
 * W302 check: unicode001 predicate table, GHC 9.14 Unicode-17.0
 * corrections over JDK Character data, CP936/CP1251 + //ROUNDTRIP
 * transcoding (encoding004), UTF-8 locale/process arguments (T4006).
 * Exits nonzero (throws) on the first failure count > 0 via main return.
 */
public final class UnicodeIconvW302Check {
  static int fails;

  static void ck(String n, boolean ok) {
    if (!ok) {
      fails++;
      System.out.println("FAIL " + n);
    }
  }

  static void rf(String n, Runnable r) {
    try {
      r.run();
      ck(n, false);
    } catch (IllegalStateException e) {
      ck(n, e.getMessage() != null && e.getMessage().startsWith("REFUSED:"));
    }
  }

  // unicode001 oracle rows: {cp, upper, upperCase, lower, lowerCase,
  // alpha, alnum, digit(ASCII), print, space, control}
  static final boolean[][] U001 = {
    {false,false,false,false,false,false,false,false,true},   // 0x08
    {false,false,false,false,false,false,false,false,true},   // tab
    {false,false,false,false,false,false,false,true,false},   // space (print below)
    {false,false,false,false,false,true,true,true,false},     // '0'
    {false,false,true,true,true,true,false,true,false},       // 'a'
    {true,true,false,false,true,true,false,true,false},       // 'A'
    {false,false,false,false,false,false,false,false,true},   // 0x7f
    {false,false,false,false,false,false,false,true,false},   // 0xBB
    {true,false,false,false,true,true,false,true,false},      // 0x1C8 Lt
    {false,false,true,true,true,true,false,true,false},       // 0x1D0
    {false,false,false,false,false,false,false,true,false},   // 0x301
    {true,true,false,false,true,true,false,true,false},       // 0x391
    {false,false,false,false,false,true,false,true,false},    // 0x9E6
    {false,false,false,false,false,false,false,true,false},   // 0x2002 space-set below
    {false,true,false,false,false,true,false,true,false},     // 0x2160 Nl
    {false,false,false,true,false,true,false,true,false},     // 0x2170 Nl
    {false,true,false,false,false,false,false,true,false},    // 0x24B6 So
    {false,false,false,true,false,false,false,true,false},    // 0x24D6 So
    {false,false,false,false,true,true,false,true,false},     // 0x10330 Lo
    {false,false,false,false,false,true,false,true,false},    // 0x1D7F6 Nd
    {false,true,false,false,false,false,false,true,false},    // 0x1F130 So
  };
  static final int[] U001_CP = {
    0x08, 0x09, 0x20, 0x30, 0x61, 0x41, 0x7F, 0xBB, 0x1C8, 0x1D0, 0x301,
    0x391, 0x9E6, 0x2002, 0x2160, 0x2170, 0x24B6, 0x24D6, 0x10330, 0x1D7F6, 0x1F130
  };

  public static void main(String[] args) {
    for (int i = 0; i < U001_CP.length; i++) {
      int cp = U001_CP[i];
      boolean[] w = U001[i];
      boolean space = cp == 0x20 || cp == 0x09 || cp == 0x2002;
      boolean print = w[7];
      ck("u001-" + Integer.toHexString(cp),
          CharPredTables.isUpper(cp) == w[0]
              && CharPredTables.isUpperCase(cp) == w[1]
              && CharPredTables.isLower(cp) == w[2]
              && CharPredTables.isLowerCase(cp) == w[3]
              && CharPredTables.isAlpha(cp) == w[4]
              && CharPredTables.isAlphaNum(cp) == w[5]
              && CharPredTables.isDigit(cp) == w[6]
              && CharPredTables.isPrint(cp) == print
              && CharPredTables.isSpace(cp) == space
              && CharPredTables.isControl(cp) == w[8]);
    }
    // Unicode 17.0 corrections (JDK Character data is older).
    ck("u17-0295", CharPredTables.generalCategory(0x295) == 4
        && !CharPredTables.isLower(0x295) && !CharPredTables.isLowerCase(0x295)
        && CharPredTables.isAlpha(0x295) && CharPredTables.isPrint(0x295));
    ck("u17-A7CE", CharPredTables.isUpper(0xA7CE) && CharPredTables.isUpperCase(0xA7CE));
    ck("u17-A7CF", CharPredTables.isLower(0xA7CF) && CharPredTables.isLowerCase(0xA7CF));
    ck("u17-A7F1", CharPredTables.generalCategory(0xA7F1) == 3
        && CharPredTables.isLowerCase(0xA7F1) && !CharPredTables.isLower(0xA7F1)
        && CharPredTables.isAlpha(0xA7F1));
    ck("u17-16EA0", CharPredTables.isUpperCase(0x16EA0) && CharPredTables.isAlpha(0x16EA0));
    ck("u17-323B0", CharPredTables.isAlpha(0x323B0) && CharPredTables.isPrint(0x323B0)
        && CharPredTables.generalCategory(0x323B0) == 4);
    ck("u17-11DE0", CharPredTables.isAlphaNum(0x11DE0) && !CharPredTables.isAlpha(0x11DE0)
        && !CharPredTables.isDigit(0x11DE0));
    ck("u17-20C1", CharPredTables.isSymbol(0x20C1) && CharPredTables.isPrint(0x20C1));
    ck("u17-1ACF", CharPredTables.isPrint(0x1ACF) && !CharPredTables.isAlpha(0x1ACF));
    ck("u17-10ED0", CharPredTables.isPunctuation(0x10ED0) && CharPredTables.isPrint(0x10ED0));
    ck("u17-1CEF0", CharPredTables.isSymbol(0x1CEF0));
    ck("scalar-guards", CharPredTables.generalCategory(0xD800) == 27
        && !CharPredTables.isPrint(0xD800) && !CharPredTables.isUpperCase(-1)
        && !CharPredTables.isPrint(0x110000) && !CharPredTables.isControl(-1)
        && CharPredTables.isLatin1(0xFF) && !CharPredTables.isLatin1(0x100)
        && !CharPredTables.isLatin1(-1) && CharPredTables.isControl(0x85));
    ck("gc-symbols", CharPredTables.isSymbol('+') && !CharPredTables.isSymbol('a')
        && CharPredTables.isPunctuation('?') && !CharPredTables.isPunctuation('a'));

    // encoding004: CP1251/CP936 canonicalisation + modes.
    ck("canon-cp", IconvOps.canonicalCodeset("cp936").equals("CP936")
        && IconvOps.canonicalCodeset("GBK").equals("CP936")
        && IconvOps.canonicalCodeset("windows-1251").equals("CP1251")
        && IconvOps.canonicalCodeset("MSCP1251").equals("CP1251"));
    ck("mode-roundtrip", IconvOps.parseEncoding("CP936//ROUNDTRIP").mode()
            == IconvOps.ErrorMode.ROUNDTRIP
        && IconvOps.iconvCodeset("CP936", IconvOps.ErrorMode.ROUNDTRIP)
            .equals("CP936//ROUNDTRIP"));
    byte[] cp1251Word = {(byte) 0xC2, 0x20, (byte) 0xED, (byte) 0xE0, (byte) 0xF7, (byte) 0xE0, (byte) 0xEB, (byte) 0xE5};
    byte[] utf8Word = "В начале".getBytes(StandardCharsets.UTF_8);
    ck("cp1251-decode", Arrays.equals(
        IconvOps.transcode(cp1251Word, "CP1251", "UTF-8"), utf8Word));
    ck("cp1251-encode", Arrays.equals(
        IconvOps.transcode(utf8Word, "UTF-8", "CP1251"), cp1251Word));
    byte[] gbkPair = {(byte) 0xA1, (byte) 0xB6}; // 《
    ck("cp936-decode", Arrays.equals(
        IconvOps.transcode(gbkPair, "CP936", "UTF-8"),
        "《".getBytes(StandardCharsets.UTF_8)));
    ck("cp936-encode", Arrays.equals(
        IconvOps.transcode("《".getBytes(StandardCharsets.UTF_8), "UTF-8", "CP936"), gbkPair));
    // //ROUNDTRIP identity over arbitrary mutant bytes (encoding004 shape).
    byte[] mutant = {(byte) 0xA1, (byte) 0xB6, (byte) 0xFF, 0x41, (byte) 0x81, 0x30, (byte) 0xC3, 0x28};
    ck("cp936-roundtrip-mutant", Arrays.equals(
        IconvOps.transcode(mutant, "CP936//ROUNDTRIP", "CP936//ROUNDTRIP"), mutant));
    // Genuine 257/65536 pair mismatches (pre-fix): AAA1 -> 00 through the
    // U+E000..U+E0FF escape hijack in roundtripByte (256 pairs), and
    // A2E3 -> 80 through the canonical U+20AC single-byte override.
    ck("cp936-roundtrip-aaa1", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0xAA, (byte) 0xA1},
            "CP936//ROUNDTRIP", "CP936//ROUNDTRIP"),
        new byte[] {(byte) 0xAA, (byte) 0xA1}));
    ck("cp936-roundtrip-a2e3", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0xA2, (byte) 0xE3},
            "CP936//ROUNDTRIP", "CP936//ROUNDTRIP"),
        new byte[] {(byte) 0xA2, (byte) 0xE3}));
    // Whole two-byte pair space roundtrips byte-identically.
    int pairMismatches = 0;
    for (int x = 0; x < 65536; x++) {
      byte[] pair = {(byte) (x >>> 8), (byte) x};
      if (!Arrays.equals(
          IconvOps.transcode(pair, "CP936//ROUNDTRIP", "CP936//ROUNDTRIP"), pair)) {
        pairMismatches++;
      }
    }
    ck("cp936-roundtrip-allpairs-" + pairMismatches, pairMismatches == 0);
    // Positive: genuine U+E000 is preserved, not escaped to byte 0x00.
    byte[] e000Utf8 = "\uE000".getBytes(StandardCharsets.UTF_8);
    byte[] aaa1 = {(byte) 0xAA, (byte) 0xA1};
    ck("cp936-e000-encode", Arrays.equals(
        IconvOps.transcode(e000Utf8, "UTF-8", "CP936//ROUNDTRIP"), aaa1));
    ck("cp936-e000-decode", Arrays.equals(
        IconvOps.transcode(aaa1, "CP936", "UTF-8"), e000Utf8));
    // Positive: canonical Euro forms unchanged (single byte 0x80).
    ck("cp936-roundtrip-euro80", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0x80},
            "CP936//ROUNDTRIP", "CP936//ROUNDTRIP"),
        new byte[] {(byte) 0x80}));
    ck("cp936-euro-encode", Arrays.equals(
        IconvOps.transcode("\u20AC".getBytes(StandardCharsets.UTF_8), "UTF-8", "CP936"),
        new byte[] {(byte) 0x80}));
    ck("cp936-euro-decode-strict", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0xA2, (byte) 0xE3}, "CP936", "UTF-8"),
        "\u20AC".getBytes(StandardCharsets.UTF_8)));
    // Negative: genuine U+E000 refuses (lossless-or-refuse) where the
    // target cannot hold it, instead of emitting raw byte 0x00.
    rf("e000-cp1251-roundtrip-refuse", () -> IconvOps.transcode(
        e000Utf8, "UTF-8", "CP1251//ROUNDTRIP"));
    rf("e000-ascii-roundtrip-refuse", () -> IconvOps.transcode(
        e000Utf8, "UTF-8", "US-ASCII//ROUNDTRIP"));
    ck("cp1251-roundtrip-undef", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0x98, 0x41}, "CP1251//ROUNDTRIP", "CP1251//ROUNDTRIP"),
        new byte[] {(byte) 0x98, 0x41}));
    rf("cp1251-strict-undef", () -> IconvOps.transcode(
        new byte[] {(byte) 0x98}, "CP1251", "UTF-8"));
    rf("cp936-strict-bad", () -> IconvOps.transcode(
        new byte[] {(byte) 0xFF}, "CP936", "UTF-8"));
    rf("cp936-truncated", () -> IconvOps.transcode(
        new byte[] {(byte) 0xC3}, "CP936", "UTF-8"));
    rf("roundtrip-unmappable-encode", () -> IconvOps.transcode(
        "😀".getBytes(StandardCharsets.UTF_8), "UTF-8", "CP1251//ROUNDTRIP"));
    ck("utf8-roundtrip-bad", Arrays.equals(
        IconvOps.transcode(new byte[] {(byte) 0xFF, 0x41}, "UTF-8//ROUNDTRIP", "CP1251//ROUNDTRIP"),
        new byte[] {(byte) 0xFF, 0x41}));

    // T4006: locale UTF-8 process argument bytes.
    String cyr = "А здесь сломалось";
    ck("t4006-utf8", Arrays.equals(
        IconvOps.transcode(cyr.getBytes(StandardCharsets.UTF_16LE), "UTF-16LE", "UTF-8"),
        cyr.getBytes(StandardCharsets.UTF_8)));
    ck("locale-utf8", new String(DeviceLocale.encodingBytes(), StandardCharsets.US_ASCII)
            .equals("UTF-8\u0000")
        && DeviceLocale.decodeHandleEncoding(
                new byte[] {'C', 'P', '1', '2', '5', '1', 0}).equals("CP1251"));
    Addr loc = LocaleIconvOwner.localeEncodingAddr();
    ck("locale-addr", loc.readInt8Off(0) == 'U' && loc.readInt8Off(5) == 0);
    rf("locale-strict-utf8-only", () -> DeviceLocale.decodeCodeset(
        new byte[] {'C', 'P', '1', '2', '5', '1', 0}));
    ck("utf8-valid", Utf8Primitives.isValidUtf8(
            Addr.staticBytes(cyr.getBytes(StandardCharsets.UTF_8)),
            cyr.getBytes(StandardCharsets.UTF_8).length) == 1
        && Utf8Primitives.isValidUtf8(
            Addr.staticBytes(new byte[] {(byte) 0xED, (byte) 0xA0, (byte) 0x80}), 3) == 0
        && Utf8Primitives.isValidUtf8(
            Addr.staticBytes(new byte[] {(byte) 0xC3}), 1) == 0);
    if (fails > 0) {
      throw new AssertionError(fails + " failures");
    }
    System.out.println("PASS UnicodeIconvW302Check");
  }
}
