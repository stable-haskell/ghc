// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.security.MessageDigest;
import java.util.Arrays;

/**
 * W304 triad for ByteString/Text/MD5 primitives: SWAR false-positive lanes
 * (diff-0x01 byte after equal prefix), exact nullAddr# zero-length reads,
 * TextPrimitives scalar-boundary UTF-8 validation (stray/overlong/surrogate/
 * beyond-U+10FFFF), MD5 zero-length null input, and pack Word8 range refusal.
 * Run: java -cp <rts>:<bc>:<test> ghcjvm.rts.ByteStringTextW304Check
 */
public final class ByteStringTextW304Check {
  private ByteStringTextW304Check() {}

  private static int checks;
  private static int failures;

  private static void eq(String name, long want, long got) {
    checks++;
    if (want != got) {
      failures++;
      System.out.println("FAIL " + name + ": want " + want + ", got " + got);
    } else {
      System.out.println("ok " + name);
    }
  }

  private static void ok(String name, boolean cond) {
    eq(name, 1, cond ? 1 : 0);
  }

  private interface Run {
    void run() throws Throwable;
  }

  private static void refuses(String name, Class<? extends Throwable> type, Run r) {
    checks++;
    try {
      r.run();
      failures++;
      System.out.println("FAIL " + name + ": no refusal");
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        System.out.println("ok " + name);
      } else {
        failures++;
        System.out.println("FAIL " + name + ": wrong refusal " + t);
      }
    }
  }

  private static ByteArray arr(int... bytes) {
    ByteArray a = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      a.writeInt8(i, (byte) bytes[i]);
    }
    return a;
  }

  private static byte[] segBytes(NativeSegment seg, long at, int len) {
    byte[] out = new byte[len];
    for (int i = 0; i < len; i++) {
      out[i] = seg.getByte(at + i);
    }
    return out;
  }

  public static void main(String[] args) throws Exception {
    swarCases();
    textCases();
    primCases();
    md5Cases();
    packCases();
    System.out.println("ByteStringTextW304Check: " + (checks - failures) + "/" + checks);
    if (failures > 0) {
      System.exit(1);
    }
  }

  private static void swarCases() {
    // Regression: 7 spaces then '!' (0x20^0x01) must stop at 7, not skip 8.
    byte[] ws = {' ', ' ', ' ', ' ', ' ', ' ', ' ', '!', ' ', ' '};
    eq("swar-skipws-diff01", 7, MemchrIntrinsic.skipWhitespace(ws, 0, ws.length));
    // Regression: 7x'a' then '`' (0x61^0x01) must stop leadingEq at 7.
    byte[] lead = {'a', 'a', 'a', 'a', 'a', 'a', 'a', '`', 'a'};
    eq("swar-leadingEq-diff01", 7, MemchrIntrinsic.leadingEq(lead, 0, lead.length, (byte) 'a'));
    byte[] leadAny = {'"', '"', '"', '"', '"', '"', '"', '#', '"'};
    eq("swar-leadingAny-diff01", 7,
        MemchrIntrinsic.leadingAny(leadAny, 0, leadAny.length, new byte[] {'"'}));
    // Positive: unsigned needle 0xFF, all-equal words, zero-length at end.
    byte[] hi = {1, 2, 3, 4, 5, 6, 7, 8, (byte) 0xFF};
    eq("swar-indexOf-ff", 8, MemchrIntrinsic.indexOf(hi, 0, hi.length, (byte) 0xFF));
    eq("swar-indexOf-empty-at-end", -1, MemchrIntrinsic.indexOf(hi, hi.length, 0, (byte) 0xFF));
    eq("swar-spanNotEq-empty", 0, MemchrIntrinsic.spanNotEq(hi, hi.length, 0, (byte) 0xFF));
    byte[] allA = new byte[16];
    Arrays.fill(allA, (byte) 'a');
    eq("swar-leadingEq-all", 16, MemchrIntrinsic.leadingEq(allA, 0, 16, (byte) 'a'));
    eq("swar-compare-ff", 1,
        MemchrIntrinsic.compare(new byte[] {(byte) 0xFF}, 0, 1, new byte[] {1}, 0, 1));
    // Negative: negative length / past-end offset (even at len 0) refuse.
    refuses("swar-negative-len", IllegalArgumentException.class,
        () -> MemchrIntrinsic.indexOf(hi, 0, -1, (byte) 1));
    refuses("swar-off-past-end-len0", IllegalArgumentException.class,
        () -> MemchrIntrinsic.indexOf(hi, hi.length + 1, 0, (byte) 1));
    refuses("swar-negative-off", IllegalArgumentException.class,
        () -> MemchrIntrinsic.skipWhitespace(hi, -1, 0));
  }

  private static void textCases() {
    // Positive: scalar boundaries U+0080, U+07FF, U+0800, U+D7FF, U+E000,
    // U+FFFF, U+10000, U+10FFFF each measure as one code point.
    int[][] seqs = {
      {0xC2, 0x80}, {0xDF, 0xBF}, {0xE0, 0xA0, 0x80}, {0xED, 0x9F, 0xBF},
      {0xEE, 0x80, 0x80}, {0xEF, 0xBF, 0xBF}, {0xF0, 0x90, 0x80, 0x80},
      {0xF4, 0x8F, 0xBF, 0xBF},
    };
    for (int i = 0; i < seqs.length; i++) {
      ByteArray a = arr(seqs[i]);
      eq("text-boundary-" + i, seqs[i].length,
          TextPrimitives.measureOff(a, 0, seqs[i].length, 1));
    }
    // Negative: stray continuation pair, overlongs, surrogates, >U+10FFFF.
    int[][] bad = {
      {0x80, 0x80}, {0xC0, 0x80}, {0xC1, 0xBF}, {0xE0, 0x80, 0x80},
      {0xED, 0xA0, 0x80}, {0xED, 0xBF, 0xBF}, {0xF0, 0x80, 0x80, 0x80},
      {0xF4, 0x90, 0x80, 0x80}, {0xF5, 0x80, 0x80, 0x80}, {0xFF, 0x80, 0x80, 0x80},
    };
    for (int i = 0; i < bad.length; i++) {
      final int[] b = bad[i];
      refuses("text-badseq-" + i, IllegalStateException.class,
          () -> TextPrimitives.measureOff(arr(b), 0, b.length, 1));
    }
    // Regression: bad sequence in reverse refuses with dst untouched.
    ByteArray dst = arr(0x11, 0x22, 0x33);
    refuses("text-reverse-surrogate", IllegalStateException.class,
        () -> TextPrimitives.reverse(dst, arr(0xED, 0xA0, 0x80), 0, 3));
    ok("text-reverse-surrogate-untouched",
        dst.readInt8(0) == 0x11 && dst.readInt8(1) == 0x22 && dst.readInt8(2) == 0x33);
    // Positive reverse across a surrogate boundary pair (U+D7FF, U+E000).
    ByteArray src = arr(0xED, 0x9F, 0xBF, 0xEE, 0x80, 0x80);
    ByteArray rev = new ByteArray(6);
    TextPrimitives.reverse(rev, src, 0, 6);
    ok("text-reverse-boundaries", rev.readInt8(0) == (byte) 0xEE
        && rev.readInt8(3) == (byte) 0xED && rev.readInt8(5) == (byte) 0xBF);
  }

  private static void primCases() {
    // Regression: exact nullAddr# zero-length reads are no-ops / empty verdicts.
    eq("prim-count-nulladdr0", 0, ByteStringPrimitives.count(Addr.nullAddr(), 0, 0xFF));
    refuses("prim-maximum-nulladdr0", IllegalArgumentException.class,
        () -> ByteStringPrimitives.maximum(Addr.nullAddr(), 0));
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr dst = seg.addr(0);
      dst.writeInt8Off(0, (byte) 0x77);
      ByteStringPrimitives.reverse(dst, Addr.nullAddr(), 0);
      eq("prim-reverse-nulladdr0-noop", 0x77, dst.readInt8Off(0) & 0xFF);
      ByteStringPrimitives.intersperse(dst, Addr.nullAddr(), 0, 0xFF);
      eq("prim-intersperse-nulladdr0-noop", 0x77, dst.readInt8Off(0) & 0xFF);
      // Negative: nonzero length from nullAddr, and nullAddr as WRITE dest.
      refuses("prim-reverse-nulladdr1", IllegalStateException.class,
          () -> ByteStringPrimitives.reverse(dst, Addr.nullAddr(), 1));
      refuses("prim-count-nulladdr1", IllegalStateException.class,
          () -> ByteStringPrimitives.count(Addr.nullAddr(), 1, 1));
      refuses("prim-reverse-to-nulladdr0", IllegalStateException.class,
          () -> ByteStringPrimitives.reverse(Addr.nullAddr(), dst, 0));
      refuses("prim-count-negative-len", IndexOutOfBoundsException.class,
          () -> ByteStringPrimitives.count(dst, -1, 1));
      refuses("prim-reverse-negative-len", IndexOutOfBoundsException.class,
          () -> ByteStringPrimitives.reverse(dst, dst, -1));
    }
  }

  private static void md5Cases() throws Exception {
    // Positive/regression: zero-length update from exact nullAddr# is a no-op
    // after the (unchanged) count publish; digest stays the "abc" digest.
    try (NativeSegment seg = new NativeSegment(512)) {
      Addr ctx = seg.addr(0);
      FingerprintMd5.init(ctx);
      seg.setByte(200, (byte) 'a');
      seg.setByte(201, (byte) 'b');
      seg.setByte(202, (byte) 'c');
      FingerprintMd5.update(ctx, seg.addr(200), 3);
      FingerprintMd5.update(ctx, Addr.nullAddr(), 0);
      FingerprintMd5.update(ctx, Addr.nullAddr(), 0);
      FingerprintMd5.finish(seg.addr(128), ctx);
      byte[] want = MessageDigest.getInstance("MD5").digest(new byte[] {'a', 'b', 'c'});
      ok("md5-nulladdr0-digest", Arrays.equals(segBytes(seg, 128, 16), want));
      // Negative: nullAddr with len 1, and shifted pure token at len 0 refuse.
      FingerprintMd5.init(ctx);
      refuses("md5-nulladdr1", IllegalStateException.class,
          () -> FingerprintMd5.update(ctx, Addr.nullAddr(), 1));
      refuses("md5-pure1-len0", IllegalStateException.class,
          () -> FingerprintMd5.update(ctx, Addr.pure(1), 0));
    }
  }

  private static Info info(String name, int words, byte[] reps) {
    return Info.constructor(name, words, reps);
  }

  private static void packCases() {
    Info cons = info("GHC.Internal.Types.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info nilI = info("GHC.Internal.Types.[]", 1, new byte[0]);
    Info w8 = info("GHC.Word.W8#", 1, new byte[] {Abi.REP_WORD});
    Info bs = info("Data.ByteString.Internal.Type.BS", 1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
    Info fp = info("GHC.ForeignPtr.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Info pl = info("GHC.ForeignPtr.PlainPtr", 1, new byte[] {Abi.REP_REF});
    Object nil = new Con.C0(nilI);
    Scheduler s = new Scheduler(1);
    // Positive: 0xFF packs verbatim.
    Fiber f1 = s.newFiber(0);
    f1.fuel = 1000;
    Object good = new Con.R2(cons, new Con.W1(w8, 0xFFL), nil);
    int st = ByteStringPackOps.tryPackShort(f1, good, null, cons, nilI, nil, w8, bs, fp, pl, false);
    eq("pack-ff-done", ByteStringPackOps.DONE, st);
    // Regression/negative: out-of-range Word8 box contents decline (no masking).
    for (long bad : new long[] {256L, -1L, 0x1FFL}) {
      Fiber f = s.newFiber(0);
      f.fuel = 1000;
      Object spine = new Con.R2(cons, new Con.W1(w8, bad), nil);
      int got = ByteStringPackOps.tryPackShort(
          f, spine, null, cons, nilI, nil, w8, bs, fp, pl, false);
      eq("pack-badword-" + bad, ByteStringPackOps.NO_PROGRESS, got);
    }
  }

  /**
   * Standalone fpsCountAddr SWAR regression entry point, with its own
   * tally so the 48/48 tally above is preserved exactly. The classic
   * subtract mask borrow-propagates from a zero lane: for
   * {@code [0x41, 0x40 x7]} counting {@code 0x41} it reported 8, exact 1.
   * Run: java -cp <rts>:<bc>:<test>
   * ghcjvm.rts.ByteStringTextW304Check$FpsCountW304Check
   */
  public static final class FpsCountW304Check {
    private static int checks;
    private static int failures;

    private static void eq(String name, long want, long got) {
      checks++;
      if (want != got) {
        failures++;
        System.out.println("FAIL " + name + ": want " + want + ", got " + got);
      } else {
        System.out.println("ok " + name);
      }
    }

    private static long scalarCount(byte[] p, int needle) {
      long n = 0;
      for (byte b : p) {
        if ((b & 0xFF) == needle) {
          n++;
        }
      }
      return n;
    }

    public static void main(String[] args) {
      // Regression: diff-0x01 lanes after an equal lane must not count.
      byte[] reg = {0x41, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40};
      eq("fpscount-regression-diff01", 1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), 8, 0x41));
      eq("fpscount-regression-diff01-needle40", 7,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), 8, 0x40));
      byte[] allA = new byte[8];
      Arrays.fill(allA, (byte) 0x41);
      eq("fpscount-all-equal", 8, AddrCopyOps.fpsCountAddr(Addr.staticBytes(allA), 8, 0x41));
      byte[] all40 = new byte[8];
      Arrays.fill(all40, (byte) 0x40);
      eq("fpscount-absent", 0, AddrCopyOps.fpsCountAddr(Addr.staticBytes(all40), 8, 0x41));
      // Positive: multichunk diff-0x01 pattern, unaligned base, boundaries.
      byte[] multi = new byte[40];
      for (int i = 0; i < multi.length; i++) {
        multi[i] = (byte) (i % 8 == 0 ? 0x41 : 0x40);
      }
      eq("fpscount-multichunk-diff01", 5,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(multi), multi.length, 0x41));
      byte[] unal = {9, 9, 9, 0x41, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40, 0x41};
      eq("fpscount-unaligned-prefix3", 2,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(unal).plus(3), 9, 0x41));
      // Positive differential vs the scalar oracle: every needle, lengths
      // 0..70 (SWAR chunks plus the scalar tail), needles 0x00/0x41/0xFF.
      byte[] mixed = new byte[32];
      for (int i = 0; i < mixed.length; i++) {
        mixed[i] = (byte) (i * 37 + 11);
      }
      mixed[0] = 0x41;
      mixed[1] = 0x40;
      long mism256 = 0;
      for (int needle = 0; needle <= 0xFF; needle++) {
        if (AddrCopyOps.fpsCountAddr(Addr.staticBytes(mixed), mixed.length, needle)
            != scalarCount(mixed, needle)) {
          mism256++;
        }
      }
      eq("fpscount-differential-all256", 0, mism256);
      long mismLen = 0;
      int state = 12345;
      for (int len = 0; len <= 70; len++) {
        byte[] p = new byte[len];
        for (int i = 0; i < len; i++) {
          state = state * 1103515245 + 12345;
          p[i] = (byte) (state >>> 16);
        }
        for (int needle : new int[] {0x41, 0x00, 0xFF}) {
          if (AddrCopyOps.fpsCountAddr(Addr.staticBytes(p), len, needle)
              != scalarCount(p, needle)) {
            mismLen++;
          }
        }
      }
      eq("fpscount-differential-lengths", 0, mismLen);
      // Positive: scalar tail crosses the virtual STATIC terminator as 0.
      byte[] tail = {0x41, 0x40, 0x40, 0x40, 0x40, 0x40, 0x40};
      eq("fpscount-tail-terminator-needle", 1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(tail), 8, 0x41));
      eq("fpscount-tail-terminator-zero", 1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(tail), 8, 0));
      eq("fpscount-empty", 0,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(new byte[0]), 0, 0x41));
      byte[] allFf = new byte[8];
      Arrays.fill(allFf, (byte) 0xFF);
      eq("fpscount-boundary-ff", 8,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(allFf), 8, 0xFF));
      // Positive end-to-end: ByteStringOps.tryCountByte publishes 1.
      Info bsI = ByteStringTextW304Check.info("BS", 1, new byte[0]);
      Info fpI = ByteStringTextW304Check.info("ForeignPtr", 0, new byte[0]);
      Info idxI = ByteStringTextW304Check.info("I#", 0, new byte[0]);
      Info w8I = ByteStringTextW304Check.info("W8#", 0, new byte[0]);
      Scheduler sch = new Scheduler(1);
      Fiber f = sch.newFiber(0);
      f.fuel = 1000;
      Object bs = Con.make(bsI, new long[] {reg.length},
          new Object[] {Addr.staticBytes(reg)});
      int rc = ByteStringOps.tryCountByte(
          f, bs, new Con.W1(w8I, 0x41), bsI, fpI, idxI, true);
      long published = f.r[0] instanceof Con.W1 w ? w.w0 : -1;
      eq("fpscount-trycountbyte-diff01", 1, published);
      eq("fpscount-trycountbyte-done", ByteStringOps.DONE, rc);
      // Negative: invalid span/needle/length/carrier refuse with -1.
      eq("fpscount-negative-needle256", -1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), 8, 256));
      eq("fpscount-negative-needle-neg", -1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), 8, -1));
      eq("fpscount-negative-len-overrun", -1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), 10, 0x41));
      eq("fpscount-negative-len-negative", -1,
          AddrCopyOps.fpsCountAddr(Addr.staticBytes(reg), -1, 0x41));
      eq("fpscount-negative-pure", -1,
          AddrCopyOps.fpsCountAddr(Addr.pure(1), 0, 0x41));
      eq("fpscount-negative-null", -1, AddrCopyOps.fpsCountAddr(null, 0, 0x41));
      System.out.println("FpsCountW304Check: " + (checks - failures) + "/" + checks);
      if (failures > 0) {
        System.exit(1);
      }
    }
  }
}
