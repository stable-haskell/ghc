// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Goal 0024 MD5 provider-bridge checks: frozen-alias regressions plus
 * digest vectors against the independent JDK {@code MessageDigest} oracle
 * (never Bouncy Castle, so the provider path stays genuinely tested).
 */
public final class FingerprintMd5Check {
  private FingerprintMd5Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final int[] IV = {0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476};

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static byte pattern(int i) {
    return (byte) (i * 31 + 11);
  }

  private static byte[] stream(int from, int len) {
    byte[] b = new byte[len];
    for (int i = 0; i < len; i++) {
      b[i] = pattern(from + i);
    }
    return b;
  }

  private static byte[] jdkMd5(byte[]... parts) {
    try {
      MessageDigest md = MessageDigest.getInstance("MD5");
      for (byte[] p : parts) {
        md.update(p);
      }
      return md.digest();
    } catch (Exception e) {
      throw new IllegalStateException("JDK MD5 oracle unavailable", e);
    }
  }

  private static String hex(byte[] b) {
    StringBuilder sb = new StringBuilder(b.length * 2);
    for (byte x : b) {
      sb.append(String.format("%02x", x));
    }
    return sb.toString();
  }

  private static void writeAll(NativeSegment seg, long at, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(at + i, bytes[i]);
    }
  }

  private static byte[] readAll(NativeSegment seg, long at, int len) {
    byte[] bytes = new byte[len];
    for (int i = 0; i < len; i++) {
      bytes[i] = seg.getByte(at + i);
    }
    return bytes;
  }

  public static void main(String[] args) {
    initFirst24Only();
    emptyDigest();
    abcDigest();
    paddingEdges();
    splitEquivalence();
    staleBufferAcrossCalls();
    updateNoBlockBufUntouched();
    zeroLenNoop();
    aliasUpdateSelfCount();
    aliasUpdateTailSeesChain();
    aliasFinalOverlapBytes();
    aliasFinalOverlapTail();
    independentCtx();
    errnoUnchanged();
    negativeLenRefused();
    oobInputRefused();
    oobFinishRefused();
    countCarryWraps();
    closedAndPureRefused();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("fingerprint-md5-cases " + passed);
  }

  /** Init writes the first 24 bytes only; staged buffer + neighbours kept. */
  private static void initFirst24Only() {
    NativeSegment seg = new NativeSegment(128);
    try {
      for (int i = 0; i < 128; i++) {
        seg.setByte(i, pattern(i));
      }
      Addr ctx = seg.addr(40);
      FingerprintMd5.init(ctx);
      boolean words = true;
      for (int w = 0; w < 4; w++) {
        words &= seg.getInt(40 + 4L * w) == IV[w];
      }
      words &= seg.getInt(56) == 0 && seg.getInt(60) == 0;
      check("init24.words", words, "IV/count mismatch");
      boolean tail = true;
      for (int i = 64; i < 128; i++) {
        tail &= seg.getByte(i) == pattern(i);
      }
      check("init24.staged-kept", tail, "bytes [24,88) of ctx modified");
      boolean head = true;
      for (int i = 0; i < 40; i++) {
        head &= seg.getByte(i) == pattern(i);
      }
      check("init24.neighbours-kept", head, "bytes before ctx modified");
    } finally {
      seg.close();
    }
  }

  /** Empty stream digest + full 88-byte zeroing by Final. */
  private static void emptyDigest() {
    NativeSegment seg = new NativeSegment(256);
    try {
      Addr ctx = seg.addr(0);
      Addr out = seg.addr(128);
      FingerprintMd5.init(ctx);
      FingerprintMd5.finish(out, ctx);
      byte[] got = readAll(seg, 128, 16);
      check("empty.digest", Arrays.equals(got, jdkMd5(new byte[0])), hex(got));
      boolean zero = true;
      for (int i = 0; i < 88; i++) {
        zero &= seg.getByte(i) == 0;
      }
      check("empty.ctx-zeroed", zero, "ctx not fully zeroed after Final");
    } finally {
      seg.close();
    }
  }

  private static void abcDigest() {
    NativeSegment seg = new NativeSegment(256);
    try {
      byte[] abc = new byte[] {'a', 'b', 'c'};
      writeAll(seg, 200, abc);
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 3);
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      byte[] got = readAll(seg, 128, 16);
      check("abc.digest", Arrays.equals(got, jdkMd5(abc)), hex(got));
    } finally {
      seg.close();
    }
  }

  /** Padding paths: single pad block, forced extra block, block edges. */
  private static void paddingEdges() {
    int[] lens = {55, 56, 57, 63, 64, 65, 119, 120, 128};
    for (int len : lens) {
      NativeSegment seg = new NativeSegment(512);
      try {
        byte[] data = stream(0, len);
        writeAll(seg, 256, data);
        FingerprintMd5.init(seg.addr(0));
        FingerprintMd5.update(seg.addr(0), seg.addr(256), len);
        FingerprintMd5.finish(seg.addr(128), seg.addr(0));
        byte[] got = readAll(seg, 128, 16);
        check("pad.len" + len, Arrays.equals(got, jdkMd5(data)), hex(got));
      } finally {
        seg.close();
      }
    }
  }

  /** One-shot, byte-at-a-time, and odd splits agree with the JDK oracle. */
  private static void splitEquivalence() {
    byte[] data = stream(5, 200);
    byte[] expect = jdkMd5(data);
    check("split.oneshot", runSplits(data, new int[] {200}), hex(expect));
    check("split.bytes", runSplitsBytes(data), hex(expect));
    check("split.odd", runSplits(data, new int[] {1, 63, 64, 65, 7}), hex(expect));
  }

  private static boolean runSplits(byte[] data, int[] lens) {
    NativeSegment seg = new NativeSegment(1024);
    try {
      writeAll(seg, 512, data);
      FingerprintMd5.init(seg.addr(0));
      int at = 0;
      for (int len : lens) {
        FingerprintMd5.update(seg.addr(0), seg.addr(512 + at), len);
        at += len;
      }
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      return Arrays.equals(readAll(seg, 128, 16), jdkMd5(data));
    } finally {
      seg.close();
    }
  }

  private static boolean runSplitsBytes(byte[] data) {
    NativeSegment seg = new NativeSegment(1024);
    try {
      writeAll(seg, 512, data);
      FingerprintMd5.init(seg.addr(0));
      for (int i = 0; i < data.length; i++) {
        FingerprintMd5.update(seg.addr(0), seg.addr(512 + i), 1);
      }
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      return Arrays.equals(readAll(seg, 128, 16), jdkMd5(data));
    } finally {
      seg.close();
    }
  }

  /** Staged bytes survive across stateless calls (block split 10/60/3). */
  private static void staleBufferAcrossCalls() {
    NativeSegment seg = new NativeSegment(512);
    try {
      byte[] data = stream(9, 73);
      writeAll(seg, 256, data);
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(256), 10);
      FingerprintMd5.update(seg.addr(0), seg.addr(266), 60);
      FingerprintMd5.update(seg.addr(0), seg.addr(326), 3);
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      byte[] got = readAll(seg, 128, 16);
      check("stale.digest", Arrays.equals(got, jdkMd5(data)), hex(got));
    } finally {
      seg.close();
    }
  }

  /** Short update with no completed block leaves the chain untouched. */
  private static void updateNoBlockBufUntouched() {
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 200, stream(0, 8));
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 8);
      boolean chain = true;
      for (int w = 0; w < 4; w++) {
        chain &= seg.getInt(4L * w) == IV[w];
      }
      check("noblock.chain-iv", chain, "chain exported without a completed block");
      check("noblock.count8", seg.getInt(16) == 8 && seg.getInt(20) == 0, "count wrong");
      check("noblock.staged", Arrays.equals(readAll(seg, 24, 8), stream(0, 8)), "staged input wrong");
    } finally {
      seg.close();
    }
  }

  /** Zero-length update only republishes the unchanged count. */
  private static void zeroLenNoop() {
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 200, stream(0, 40));
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 40);
      byte[] before = readAll(seg, 0, 88);
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 0);
      check("zerolen.state", Arrays.equals(readAll(seg, 0, 88), before), "state moved");
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      byte[] got = readAll(seg, 128, 16);
      check("zerolen.digest", Arrays.equals(got, jdkMd5(stream(0, 40))), hex(got));
    } finally {
      seg.close();
    }
  }

  /**
   * REQUIRED alias: Update(ctx, ctx+16, 8) stages the NEW published count.
   */
  private static void aliasUpdateSelfCount() {
    NativeSegment seg = new NativeSegment(256);
    try {
      Addr ctx = seg.addr(64);
      FingerprintMd5.init(ctx);
      FingerprintMd5.update(ctx, ctx.plus(16), 8);
      byte[] staged = readAll(seg, 64 + 24, 8);
      byte[] newCount = new byte[] {8, 0, 0, 0, 0, 0, 0, 0};
      check("alias.selfcount.staged-new", Arrays.equals(staged, newCount), hex(staged));
      check("alias.selfcount.not-old", !Arrays.equals(staged, new byte[8]), "vacuous: old==new");
      FingerprintMd5.finish(seg.addr(0), ctx);
      byte[] got = readAll(seg, 0, 16);
      check("alias.selfcount.digest", Arrays.equals(got, jdkMd5(newCount)), hex(got));
    } finally {
      seg.close();
    }
  }

  /**
   * REQUIRED alias: 152-byte arena, ctx at 64, 88 input bytes at 0. The
   * 24-byte tail (input [64,88) over ctx buf/count) is read after the
   * first block's chain export, so it hashes the NEW chain and count.
   */
  private static void aliasUpdateTailSeesChain() {
    NativeSegment seg = new NativeSegment(152);
    try {
      for (int i = 0; i < 152; i++) {
        seg.setByte(i, pattern(i));
      }
      Addr ctx = seg.addr(64);
      Addr input = seg.addr(0);
      FingerprintMd5.init(ctx);
      FingerprintMd5.update(ctx, input, 88);
      // Post-update buf/count still hold exactly what the tail read: one
      // block completed, no later transform (88 = 64 + 24).
      byte[] head = stream(0, 64);
      byte[] tailSeen = readAll(seg, 64, 24);
      check(
          "alias.tail.staged-matches",
          Arrays.equals(readAll(seg, 64 + 24, 24), tailSeen),
          "staged tail differs from buf/count snapshot");
      byte[] patternTail = stream(64, 24);
      check(
          "alias.tail.not-pattern",
          !Arrays.equals(tailSeen, patternTail),
          "vacuous: NEW chain/count equal pattern bytes");
      check("alias.tail.count88", seg.getInt(80) == 88 && seg.getInt(84) == 0, "count wrong");
      FingerprintMd5.finish(seg.addr(8), ctx);
      byte[] got = readAll(seg, 8, 16);
      check("alias.tail.digest", Arrays.equals(got, jdkMd5(head, tailSeen)), hex(got));
    } finally {
      seg.close();
    }
  }

  /**
   * REQUIRED alias: Final(ctx+16, ctx) writes the digest then zeros the
   * context, so the fully-overlapped output reads all zeros.
   */
  private static void aliasFinalOverlapBytes() {
    byte[] data = stream(3, 100);
    byte[] twin = digestSeparate(data);
    check("alias.fin16.twin-sane", !Arrays.equals(twin, new byte[16]), "vacuous: digest is zero");
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 128, data);
      Addr ctx = seg.addr(32);
      FingerprintMd5.init(ctx);
      FingerprintMd5.update(ctx, seg.addr(128), 100);
      FingerprintMd5.finish(ctx.plus(16), ctx);
      check("alias.fin16.output-zero", Arrays.equals(readAll(seg, 48, 16), new byte[16]), "output survived");
      boolean ctxZero = true;
      for (int i = 0; i < 88; i++) {
        ctxZero &= seg.getByte(32 + i) == 0;
      }
      check("alias.fin16.ctx-zero", ctxZero, "ctx not zeroed");
    } finally {
      seg.close();
    }
  }

  /**
   * REQUIRED alias: Final(ctx+80, ctx) — first 8 output bytes (inside the
   * context) are zeroed, last 8 (past the context end) keep the digest.
   */
  private static void aliasFinalOverlapTail() {
    byte[] data = stream(7, 150);
    byte[] twin = digestSeparate(data);
    check(
        "alias.fin80.twin-sane",
        !Arrays.equals(Arrays.copyOfRange(twin, 8, 16), new byte[8]),
        "vacuous: digest tail is zero");
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 96, data);
      Addr ctx = seg.addr(0);
      FingerprintMd5.init(ctx);
      FingerprintMd5.update(ctx, seg.addr(96), 100);
      FingerprintMd5.update(ctx, seg.addr(196), 50);
      FingerprintMd5.finish(ctx.plus(80), ctx);
      // Output [80,96): first 8 inside ctx -> zero; last 8 past ctx -> digest.
      check(
          "alias.fin80.head-zero", Arrays.equals(readAll(seg, 80, 8), new byte[8]), "head survived");
      byte[] tail = readAll(seg, 88, 8);
      check(
          "alias.fin80.tail-digest",
          Arrays.equals(tail, Arrays.copyOfRange(twin, 8, 16)),
          hex(tail) + " vs " + hex(twin));
    } finally {
      seg.close();
    }
  }

  /** Non-aliased twin digest of a stream (separate output). */
  private static byte[] digestSeparate(byte[] data) {
    NativeSegment seg = new NativeSegment(512);
    try {
      writeAll(seg, 256, data);
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(256), data.length);
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      return readAll(seg, 128, 16);
    } finally {
      seg.close();
    }
  }

  /** Interleaved updates on two contexts stay independent. */
  private static void independentCtx() {
    byte[] a = stream(0, 140);
    byte[] b = stream(1000, 140);
    NativeSegment seg = new NativeSegment(1024);
    try {
      writeAll(seg, 512, a);
      writeAll(seg, 768, b);
      Addr ca = seg.addr(0);
      Addr cb = seg.addr(256);
      FingerprintMd5.init(ca);
      FingerprintMd5.init(cb);
      for (int at = 0; at < 140; at += 7) {
        FingerprintMd5.update(ca, seg.addr(512 + at), 7);
        FingerprintMd5.update(cb, seg.addr(768 + at), 7);
      }
      FingerprintMd5.finish(seg.addr(128), ca);
      FingerprintMd5.finish(seg.addr(384), cb);
      check("indep.a", Arrays.equals(readAll(seg, 128, 16), jdkMd5(a)), "ctx A wrong");
      check("indep.b", Arrays.equals(readAll(seg, 384, 16), jdkMd5(b)), "ctx B wrong");
    } finally {
      seg.close();
    }
  }

  /** The device errno cell is untouched by all three calls. */
  private static void errnoUnchanged() {
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 200, stream(0, 10));
      DeviceErrno.set(DeviceErrno.EIO);
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 10);
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      check("errno.kept", DeviceErrno.get() == DeviceErrno.EIO, "errno moved");
      DeviceErrno.set(0);
    } finally {
      seg.close();
    }
  }

  /**
   * TARGET-DEFINED refusal: a negative length (C-UB unsigned-huge) is
   * REFUSED with zero mutation — no count publish, no staged-byte writes.
   *
   * <p>RECLASSIFICATION RATIONALE for the old count-publication
   * expectation: C-memcpy-fault-as-compatibility is not a compatibility
   * claim. The old posture published the wrapped count and then looped
   * over a ~4GiB unsigned length until a mid-copy span fault, leaving a
   * partially mutated context; no differential oracle pins that
   * fault-then-partial-state, and no caller can portably observe it, so
   * the new posture refuses up front (existing REFUSED
   * IllegalStateException shape, consistent with closed/pure) with the
   * full 88-byte context bit-identical afterwards.
   */
  private static void negativeLenRefused() {
    NativeSegment seg = new NativeSegment(256);
    try {
      FingerprintMd5.init(seg.addr(0));
      writeAll(seg, 128, stream(0, 64));
      FingerprintMd5.update(seg.addr(0), seg.addr(128), 1);
      byte[] before = readAll(seg, 0, 88);
      check(
          "neglen.refused",
          refuses(() -> FingerprintMd5.update(seg.addr(0), seg.addr(192), -1)),
          "len -1 accepted, or refused with the wrong fault");
      check(
          "neglen.no-mutation",
          Arrays.equals(readAll(seg, 0, 88), before),
          "ctx mutated on the refused path");
    } finally {
      seg.close();
    }
  }

  /**
   * TARGET-DEFINED refusal: a positive length whose declared input span
   * leaves the segment is REFUSED with zero mutation (no count publish).
   */
  private static void oobInputRefused() {
    NativeSegment seg = new NativeSegment(256);
    try {
      FingerprintMd5.init(seg.addr(0));
      writeAll(seg, 128, stream(0, 64));
      FingerprintMd5.update(seg.addr(0), seg.addr(128), 1);
      byte[] before = readAll(seg, 0, 88);
      check(
          "ooblen.refused",
          refuses(() -> FingerprintMd5.update(seg.addr(0), seg.addr(200), 100)),
          "OOB input accepted, or refused with the wrong fault");
      check(
          "ooblen.no-mutation",
          Arrays.equals(readAll(seg, 0, 88), before),
          "ctx mutated on the refused path");
    } finally {
      seg.close();
    }
  }

  /**
   * TARGET-DEFINED refusal: a Final output span leaving the segment is
   * REFUSED with zero mutation (no padding writes, no digest, no zeroing).
   */
  private static void oobFinishRefused() {
    NativeSegment seg = new NativeSegment(256);
    try {
      writeAll(seg, 200, stream(0, 40));
      FingerprintMd5.init(seg.addr(0));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 40);
      byte[] before = readAll(seg, 0, 88);
      check(
          "oobfin.refused",
          refuses(() -> FingerprintMd5.finish(seg.addr(248), seg.addr(0))),
          "OOB output accepted, or refused with the wrong fault");
      check(
          "oobfin.no-mutation",
          Arrays.equals(readAll(seg, 0, 88), before),
          "ctx mutated on the refused path");
    } finally {
      seg.close();
    }
  }

  /**
   * Count-carry positive coverage: bytes[0] near u32 wrap carries into
   * bytes[1] on a small update, with normal staging/block behavior for
   * the low-6 residue (staged 48 + 32 bytes = one completed block, 16
   * bytes restaged).
   */
  private static void countCarryWraps() {
    NativeSegment seg = new NativeSegment(256);
    try {
      FingerprintMd5.init(seg.addr(0));
      seg.setInt(16, 0xFFFFFFF0);
      seg.setInt(20, 5);
      writeAll(seg, 200, stream(0, 32));
      FingerprintMd5.update(seg.addr(0), seg.addr(200), 32);
      check("carry.low", seg.getInt(16) == 0x10, "low word did not wrap");
      check("carry.high", seg.getInt(20) == 6, "carry into bytes[1] missing");
      check(
          "carry.restaged",
          Arrays.equals(readAll(seg, 24, 16), stream(16, 16)),
          "tail bytes not restaged");
      // Final still completes over the carried total (no oracle: the
      // 4GiB+ prefix is imaginary, but the call must not fault).
      FingerprintMd5.finish(seg.addr(128), seg.addr(0));
      check("carry.finish-ok", true, "");
    } finally {
      seg.close();
    }
  }

  /** Closed owners and wrong profiles refuse loudly. */
  private static void closedAndPureRefused() {
    NativeSegment seg = new NativeSegment(128);
    Addr ctx = seg.addr(0);
    Addr other = seg.addr(96);
    seg.close();
    check("refuse.init-closed", refuses(() -> FingerprintMd5.init(ctx)), "init accepted");
    check(
        "refuse.update-closed",
        refuses(() -> FingerprintMd5.update(ctx, other, 1)),
        "update accepted");
    check(
        "refuse.finish-closed",
        refuses(() -> FingerprintMd5.finish(other, ctx)),
        "finish accepted");
    Addr pure = Addr.pure(0);
    check("refuse.init-pure", refuses(() -> FingerprintMd5.init(pure)), "pure init accepted");
    NativeSegment live = new NativeSegment(128);
    try {
      Addr liveCtx = live.addr(0);
      check(
          "refuse.update-pure-input",
          refuses(() -> FingerprintMd5.update(liveCtx, pure, 1)),
          "pure input accepted");
    } finally {
      live.close();
    }
  }

  private interface Throwing {
    void run();
  }

  private static boolean refuses(Throwing t) {
    try {
      t.run();
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    return false;
  }
}
