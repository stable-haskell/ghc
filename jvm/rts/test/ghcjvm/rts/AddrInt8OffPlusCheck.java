// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.util.Arrays;
import java.util.function.Supplier;

/**
 * Differential regression/+/- triad for the fused byte lanes
 * {@code Addr.readInt8OffPlus}/{@code writeInt8OffPlus} (the entries the
 * production lowerer emits) against the exact unfused
 * composition {@code this.plus(delta).readInt8Off(offset)} /
 * {@code this.plus(delta).writeInt8Off(offset, v)}.
 *
 * <p>Every case runs both forms on <em>separate, identically filled
 * allocations</em> and compares the full outcome: returned byte, or the
 * exact exception class <em>and</em> message; writes additionally compare
 * post-write storage snapshots and require refused writes to leave storage
 * unchanged. One wrinkle: JDK FFM span diagnostics embed the segment
 * address, so the exact-message comparison for NATIVE cases runs both
 * forms sequentially on one allocation (storage reset between sides),
 * while storage equality is still proven across separate allocations.
 * Contract under test (from {@link Addr#plus} and the fused
 * bodies): the plus half wraps ({@code token + delta} unchecked), the
 * offset half is checked ({@code addExact}), owner/profile refusals run
 * first, STATIC reads admit the NUL terminator at {@code len}, NATIVE
 * reads admit zero-filled envelope-pad bytes, and closed owners refuse
 * before any arithmetic.
 *
 * <ul>
 *   <li>Regression (would fail on a fuse that checked {@code token+delta},
 *       skipped the pad/terminator arms, or reordered refusals):
 *       wrap-then-land-in-span pairs such as {@code (MAX, MIN+k)}, the
 *       {@code (MIN, MIN)} overflow that wraps to 0 unchecked, pad reads at
 *       a 10-of-12 envelope, and closed-beats-overflow ordering.</li>
 *   <li>Positive (+): the variable-delta zero-index loop over all 256
 *       signed byte values (read and write), terminator/pad reads, and
 *       in-span negative offsets.</li>
 *   <li>Negative (-): span, overflow, STATIC-write, PURE/inert/MANAGED, and
 *       closed-owner refusals — exact class+message on both forms.</li>
 * </ul>
 */
public final class AddrInt8OffPlusCheck {
  private AddrInt8OffPlusCheck() {}

  private static int checks;

  private static final byte[] SENTINEL8 = {
      0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, (byte) 0x80};
  private static final byte[] STATIC4 = {0, 0x7f, (byte) 0x80, (byte) 0xff};
  private static final long MAX = Long.MAX_VALUE;
  private static final long MIN = Long.MIN_VALUE;

  public static void main(String[] args) {
    nativeMatrix("native8", 8, SENTINEL8, 0, nativeMatrixCases());
    nativeMatrix("native8-base5", 8, SENTINEL8, 5, base5Cases());
    nativePadCases();
    staticCases();
    profileCases();
    closedCases();
    loops();
    System.out.println("addr-int8-offplus-checks " + checks);
  }

  // ---------- case tables: {plusDelta, offset} ----------

  private static long[][] nativeMatrixCases() {
    return new long[][] {
      {0, 0}, {0, 7}, {7, 0}, {3, 4}, {3, -3}, {-1, 1}, {1, -1}, {0, -1},
      {0, 8}, {8, 0}, {7, 1}, {-1, 0}, {-8, 8}, {5, -8},
      // regression: overflow of the checked add, incl. (MIN,MIN) wrapping to 0 unchecked
      {MAX, 1}, {MIN, MIN}, {MIN + 1, MIN}, {1, MAX}, {0, MAX}, {0, MIN},
      // regression: wrapping plus half, then checked add lands back in span / at -1
      {MAX, MIN + 5}, {MAX, MIN}, {MIN, 1}, {MIN, MAX},
    };
  }

  private static long[][] base5Cases() {
    return new long[][] {
      {0, 2}, {-5, 0}, {0, 3}, {2, 1}, {1, -6},
      // regression with a nonzero token: effToken wraps, checked add re-lands in span
      {MAX, MAX}, {MIN, MAX}, {MAX, MIN}, {MIN, MIN}, {MAX, 1},
    };
  }

  private static long[][] padCases() {
    return new long[][] {
      {9, 0}, {0, 9}, {10, 0}, {0, 10}, {0, 11}, {9, 2}, {10, 1},
      {12, 0}, {0, 12}, {0, -1}, {-1, 11},
      // regression: pad reads stay zero only via the checked effective offset
      {MAX, MIN + 10}, {MAX, MIN + 12}, {MIN, MIN}, {MAX, 1},
    };
  }

  private static long[][] staticCasesTable() {
    return new long[][] {
      {0, 0}, {0, 3}, {2, -1}, {1, -1},
      // positive: NUL terminator at len, plain and shifted
      {0, 4}, {4, 0}, {3, 1}, {1, 3},
      // negative: before/past span
      {0, -1}, {0, 5}, {5, 0}, {-1, 0}, {1, -2},
      // regression: checked-add overflow (wraps to a valid index unchecked)
      {MAX, 1}, {MIN, MIN}, {MIN + 1, MIN}, {1, MAX},
      // regression: wrapping plus half re-lands in span / on the terminator
      {MAX, MIN + 4}, {MAX, MIN + 5},
    };
  }

  private static long[][] smallCases() {
    return new long[][] {{0, 0}, {3, 0}, {0, 3}, {MIN, MIN}, {MAX, 1}, {-1, 2}};
  }

  // ---------- drivers ----------

  /**
   * NATIVE read+write differential. Exact outcomes (FFM messages embed the
   * segment address) run sequentially on one allocation with storage reset
   * between sides; write storage is then compared across separate
   * allocations, one per form.
   */
  private static void nativeMatrix(String tag, int size, byte[] payload, long baseToken,
                                   long[][] cases) {
    for (long[] c : cases) {
      long delta = c[0], offset = c[1];
      String name = tag + "-d" + delta + "-o" + offset;
      try (NativeSegment seg = freshNative(size, payload)) {
        Addr base = seg.addr(baseToken);
        eq(name + "-read", readOutcome(false, base, delta, offset),
            readOutcome(true, base, delta, offset));
        byte[] pre = snapshot(seg);
        String fusedWrite = writeOutcome(true, base, delta, offset, (byte) 0x5a);
        byte[] fusedPost = snapshot(seg);
        fill(seg, payload);
        String unfusedWrite = writeOutcome(false, base, delta, offset, (byte) 0x5a);
        byte[] unfusedPost = snapshot(seg);
        eq(name + "-write", unfusedWrite, fusedWrite);
        eqBytes(name + "-write-storage-shared", unfusedPost, fusedPost);
        if (!fusedWrite.equals("ok")) {
          eqBytes(name + "-fused-refused-unchanged", pre, fusedPost);
          eqBytes(name + "-unfused-refused-unchanged", pre, unfusedPost);
        }
      }
      byte[][] separatePost = new byte[2][];
      for (int side = 0; side < 2; side++) {
        try (NativeSegment seg = freshNative(size, payload)) {
          writeOutcome(side == 0, seg.addr(baseToken), delta, offset, (byte) 0x5a);
          separatePost[side] = snapshot(seg);
        }
      }
      eqBytes(name + "-write-storage-separate", separatePost[1], separatePost[0]);
    }
  }

  private static void fill(NativeSegment seg, byte[] payload) {
    for (int i = 0; i < payload.length; i++) {
      seg.setByte(i, payload[i]);
    }
  }

  /** NATIVE envelope pad: size 10 rounds up to a 12-byte envelope (pad 10..11). */
  private static void nativePadCases() {
    byte[] payload = new byte[10];
    for (int i = 0; i < payload.length; i++) {
      payload[i] = (byte) (0x30 + i);
    }
    nativeMatrix("native-pad10", 10, payload, 0, padCases());
  }

  private static void staticCases() {
    for (long[] c : staticCasesTable()) {
      long delta = c[0], offset = c[1];
      String name = "static-d" + delta + "-o" + offset;
      Addr fusedBase = Addr.staticBytes(STATIC4);
      Addr unfusedBase = Addr.staticBytes(STATIC4);
      eq(name + "-read", readOutcome(false, unfusedBase, delta, offset),
          readOutcome(true, fusedBase, delta, offset));
      eq(name + "-write", writeOutcome(false, unfusedBase, delta, offset, (byte) 99),
          writeOutcome(true, fusedBase, delta, offset, (byte) 99));
      // STATIC writes always refuse and never mutate the literal.
      check(name + "-write-refused-static",
          writeOutcome(true, Addr.staticBytes(STATIC4), delta, offset, (byte) 99)
              .startsWith("java.lang.IllegalStateException|REFUSED:"));
      eqBytes(name + "-write-unchanged", STATIC4, fusedBase.staticPayload());
    }
    // Empty literal: only the terminator at 0 is readable.
    long[][] empty = {{0, 0}, {1, -1}, {0, 1}, {1, 0}, {MIN, MIN}};
    for (long[] c : empty) {
      String name = "static-empty-d" + c[0] + "-o" + c[1];
      eq(name + "-read", readOutcome(false, Addr.staticBytes(new byte[0]), c[0], c[1]),
          readOutcome(true, Addr.staticBytes(new byte[0]), c[0], c[1]));
      eq(name + "-write", writeOutcome(false, Addr.staticBytes(new byte[0]), c[0], c[1], (byte) 1),
          writeOutcome(true, Addr.staticBytes(new byte[0]), c[0], c[1], (byte) 1));
    }
  }

  /** PURE, inert-word, and MANAGED owners: every fused/unfused pair refuses alike. */
  private static void profileCases() {
    profile("pure0", () -> Addr.pure(0));
    profile("pure7", () -> Addr.pure(7));
    profile("inert42", () -> Addr.inertWord(42));
    profile("inert-neg1", () -> Addr.inertWord(-1));
    profile("inert-min", () -> Addr.inertWord(MIN));
    profile("managed", () -> Addr.managedAddr(new Object()));
  }

  private static void profile(String tag, Supplier<Addr> fresh) {
    for (long[] c : smallCases()) {
      String name = tag + "-d" + c[0] + "-o" + c[1];
      String fusedRead = readOutcome(true, fresh.get(), c[0], c[1]);
      eq(name + "-read", readOutcome(false, fresh.get(), c[0], c[1]), fusedRead);
      String fusedWrite = writeOutcome(true, fresh.get(), c[0], c[1], (byte) 1);
      eq(name + "-write", writeOutcome(false, fresh.get(), c[0], c[1], (byte) 1), fusedWrite);
      check(name + "-refused", fusedRead.startsWith("java.lang.IllegalStateException|REFUSED:")
          && fusedWrite.startsWith("java.lang.IllegalStateException|REFUSED:"));
    }
  }

  /** Closed owner refuses before arithmetic on both forms (incl. overflow pairs). */
  private static void closedCases() {
    for (long[] c : smallCases()) {
      String name = "closed-d" + c[0] + "-o" + c[1];
      Addr[] fused = closedPair();
      Addr[] unfused = closedPair();
      String fusedRead = readOutcome(true, fused[0], c[0], c[1]);
      eq(name + "-read", readOutcome(false, unfused[0], c[0], c[1]), fusedRead);
      String fusedWrite = writeOutcome(true, fused[0], c[0], c[1], (byte) 1);
      eq(name + "-write", writeOutcome(false, unfused[0], c[0], c[1], (byte) 1), fusedWrite);
      check(name + "-refused-closed", fusedRead.contains("owner closed")
          && fusedWrite.contains("owner closed"));
      // Token at MIN over a closed owner: closed refusal still beats overflow.
      String fusedMin = readOutcome(true, fused[1], c[0], c[1]);
      eq(name + "-read-min-token", readOutcome(false, unfused[1], c[0], c[1]), fusedMin);
      check(name + "-min-token-closed",
          fusedMin.startsWith("java.lang.IllegalStateException|REFUSED:"));
    }
  }

  /** {token0Addr, tokenMINAddr} over a just-closed segment. */
  private static Addr[] closedPair() {
    NativeSegment seg = new NativeSegment(8);
    Addr token0 = seg.addr(0);
    Addr tokenMin = Addr.nativeAddr(seg, MIN);
    seg.close();
    return new Addr[] {token0, tokenMin};
  }

  /** Positive loops: variable delta at offset 0 over all 256 byte values. */
  private static void loops() {
    byte[] all = new byte[256];
    for (int i = 0; i < 256; i++) {
      all[i] = (byte) i;
    }
    // Read loop: delta = i (loop variable, never a compile-time constant).
    try (NativeSegment fusedSeg = freshNative(256, all);
         NativeSegment unfusedSeg = freshNative(256, all)) {
      Addr fusedBase = fusedSeg.addr(0);
      Addr unfusedBase = unfusedSeg.addr(0);
      for (int i = 0; i < 256; i++) {
        long delta = i;
        byte fused = fusedBase.readInt8OffPlus(delta, 0);
        byte unfused = unfusedBase.plus(delta).readInt8Off(0);
        check("pos-loop-read-" + i, fused == (byte) i && unfused == (byte) i);
      }
    }
    // Write loop: delta = i at offset 0; storage must agree byte for byte.
    try (NativeSegment fusedSeg = freshNative(256, new byte[256]);
         NativeSegment unfusedSeg = freshNative(256, new byte[256])) {
      Addr fusedBase = fusedSeg.addr(0);
      Addr unfusedBase = unfusedSeg.addr(0);
      for (int i = 0; i < 256; i++) {
        long delta = i;
        byte v = (byte) (i ^ 0xa5);
        fusedBase.writeInt8OffPlus(delta, 0, v);
        unfusedBase.plus(delta).writeInt8Off(0, v);
      }
      eqBytes("pos-loop-write-storage", snapshot(unfusedSeg), snapshot(fusedSeg));
      check("pos-loop-write-signs",
          fusedBase.readInt8Off(0) == (byte) 0xa5
              && fusedBase.readInt8Off(255) == (byte) (255 ^ 0xa5));
    }
    // All-bits store to one cell (delta 3, offset 2) on a reset paired segment.
    try (NativeSegment fusedSeg = freshNative(8, new byte[8]);
         NativeSegment unfusedSeg = freshNative(8, new byte[8])) {
      Addr fusedBase = fusedSeg.addr(0);
      Addr unfusedBase = unfusedSeg.addr(0);
      for (int v = -128; v <= 127; v++) {
        fusedSeg.setByte(5, (byte) 0);
        unfusedSeg.setByte(5, (byte) 0);
        fusedBase.writeInt8OffPlus(3, 2, (byte) v);
        unfusedBase.plus(3).writeInt8Off(2, (byte) v);
        check("pos-allbits-" + (v & 0xff),
            fusedBase.readInt8Off(5) == (byte) v && unfusedBase.readInt8Off(5) == (byte) v);
      }
      eqBytes("pos-allbits-storage", snapshot(unfusedSeg), snapshot(fusedSeg));
    }
  }

  // ---------- outcome capture: exact class + message ----------

  private static String readOutcome(boolean fused, Addr base, long delta, long offset) {
    try {
      byte b = fused ? base.readInt8OffPlus(delta, offset) : base.plus(delta).readInt8Off(offset);
      return "ok:" + b;
    } catch (Throwable t) {
      return t.getClass().getName() + "|" + t.getMessage();
    }
  }

  private static String writeOutcome(boolean fused, Addr base, long delta, long offset, byte v) {
    try {
      if (fused) {
        base.writeInt8OffPlus(delta, offset, v);
      } else {
        base.plus(delta).writeInt8Off(offset, v);
      }
      return "ok";
    } catch (Throwable t) {
      return t.getClass().getName() + "|" + t.getMessage();
    }
  }

  private static NativeSegment freshNative(int size, byte[] payload) {
    NativeSegment seg = new NativeSegment(size);
    fill(seg, payload);
    return seg;
  }

  private static byte[] snapshot(NativeSegment seg) {
    MemorySegment segment = seg.segment();
    byte[] bytes = new byte[(int) segment.byteSize()];
    for (int i = 0; i < bytes.length; i++) {
      bytes[i] = segment.get(ValueLayout.JAVA_BYTE, i);
    }
    return bytes;
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void eq(String name, String expectedUnfused, String actualFused) {
    if (!expectedUnfused.equals(actualFused)) {
      throw new AssertionError(
          name + ": fused=" + actualFused + " unfused=" + expectedUnfused);
    }
    checks++;
    System.out.println("ok " + name + " [" + actualFused + "]");
  }

  private static void eqBytes(String name, byte[] expected, byte[] actual) {
    if (!Arrays.equals(expected, actual)) {
      throw new AssertionError(
          name + ": fused=" + Arrays.toString(actual) + " unfused=" + Arrays.toString(expected));
    }
    checks++;
    System.out.println("ok " + name);
  }
}
