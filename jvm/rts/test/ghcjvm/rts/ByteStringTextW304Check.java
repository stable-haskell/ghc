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
}
