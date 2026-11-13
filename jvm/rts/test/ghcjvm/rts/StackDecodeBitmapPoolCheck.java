// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * First-slice checks for {@link StackDecodeBitmapPool} (Goal 0024, D-STACK
 * native-images slice).
 *
 * <p>Covers, against real {@link StackClone} captures: the 58/59 small/large
 * boundary (59 is the first large size) with wrong-lane faults at 58 and
 * below; sizes 64/65/128 with the {@code floor(n/64)+1} readable span and
 * zero padding (including the extra word at 64 and 128); multi-word images;
 * the high bit (slot 63) with logical-shift reads; all-non-pointer and
 * all-pointer payloads; wrong-lane faults for every non-bitmap frame kind;
 * fresh-per-call images with content equality; Fiber discipline (only
 * {@code r[0]}/{@code w[0]}); and a forced-spill capture proving lower-chunk
 * large frames resolve through per-chunk carriers.
 *
 * <p>Expected bitmap words are hand-computed literals (LSB-first, 0 is a
 * pointer, 1 a non-pointer, words-then-refs order); the independent oracles
 * are the pinned native readers ({@code Decode.hs bitmapWordPointerness} /
 * {@code usedBitmapWords}) and the real F-N2 cell reads. Out of scope: the
 * small-bitmap lane (walker-owned) and wiring.
 */
public final class StackDecodeBitmapPoolCheck {
  private StackDecodeBitmapPoolCheck() {}

  private static int checks;
  private static int failures;

  public static void main(String[] args) {
    boundaries();
    wrongLane();
    faults();
    spill();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackDecodeBitmapPoolCheck: " + checks + " checks passed");
  }

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.err.println("FAIL " + name);
      return;
    }
    System.out.println("PASS " + name);
  }

  private static final class NopCode extends Code {
    NopCode() {}

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("nop");
    }
  }

  private static Info generic(String name, int words, int refs) {
    return Info.block(new NopCode(), 0, Abi.RETURN_POINT, name, 0, 0, words, refs);
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void pushFrame(Fiber f, Info info, long[] words, Object[] refs) {
    if (!f.reserve(words.length, refs.length + 1)) {
      throw new AssertionError("reserve failed for " + info.name);
    }
    for (long w : words) {
      f.pushW(w);
    }
    for (Object r : refs) {
      f.pushR(r);
    }
    f.pushInfo(info);
  }

  private static long[] words(int n) {
    return new long[n];
  }

  private static Object[] refs(int n) {
    Object[] out = new Object[n];
    for (int i = 0; i < n; i++) {
      out[i] = new Object();
    }
    return out;
  }

  private static StackClone.Snapshot needSnapshot(String name, Fiber f) {
    try {
      StackClone.Snapshot s = StackClone.snapshot(f);
      check(name, true);
      return s;
    } catch (StackClone.CloneFailedException e) {
      check(name + " (unexpected " + e.reason() + ": " + e.getMessage() + ")", false);
      return null;
    }
  }

  private static String fingerprint(Fiber f) {
    return f.fuel
        + "/"
        + f.stackDepthWords()
        + "w/"
        + f.stackDepthRefs()
        + "r/m"
        + f.mask
        + "/raised"
        + (f.raised != null)
        + "/"
        + f.stackSummary();
  }

  private static Fiber resultFiber() {
    Fiber f = fiber(1 << 20);
    f.w[0] = 0xA11CE0L;
    f.w[1] = 0xB22CE1L;
    f.w[2] = 0xC33CE2L;
    f.r[0] = "sentinel-r0";
    f.r[1] = "sentinel-r1";
    f.r[2] = "sentinel-r2";
    return f;
  }

  /** Frame start offsets, top-first, from the snapshot oracle. */
  private static List<Long> startsTopFirst(StackClone.Snapshot s, int seg) {
    List<StackClone.Frame> frames = new ArrayList<>(s.framesTopFirst());
    frames.removeIf(frame -> frame.segmentIndex() != seg);
    List<Long> starts = new ArrayList<>();
    long start = 0;
    for (StackClone.Frame frame : frames) {
      starts.add(start);
      start += 1L + frame.info().wordSlots + frame.info().refSlots;
    }
    return starts;
  }

  private static String nameAt(StackClone.Snapshot s, int seg, int topIndex) {
    List<StackClone.Frame> frames = new ArrayList<>(s.framesTopFirst());
    frames.removeIf(frame -> frame.segmentIndex() != seg);
    return frames.get(topIndex).info().name;
  }

  // -------------------------------------------------------------- boundaries

  private static void boundaries() {
    System.out.println("## boundaries: 58/59/64/65/128, high bit, padding");
    Fiber f = fiber(1 << 20);
    // Bottom-first push order; top-first below is the reverse.
    pushFrame(f, generic("s58", 58, 0), words(58), new Object[0]);
    pushFrame(f, generic("s59", 59, 0), words(59), new Object[0]);
    pushFrame(f, generic("s64", 64, 0), words(64), new Object[0]);
    pushFrame(f, generic("s65", 64, 1), words(64), refs(1));
    pushFrame(f, generic("s128", 128, 0), words(128), new Object[0]);
    pushFrame(f, generic("ptrs59", 0, 59), new long[0], refs(59));
    pushFrame(f, generic("w63r2", 63, 2), words(63), refs(2));
    pushFrame(f, generic("w1r64", 1, 64), words(1), refs(64));
    StackClone.Snapshot s = needSnapshot("bound snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("bound single segment", s.segmentCount() == 1);
    StackClone.Segment seg = s.segment(0);
    List<Long> starts = startsTopFirst(s, 0);
    check("bound frame count", starts.size() == 9);

    // Top-first: w1r64, w63r2, ptrs59, s128, s65, s64, s59, s58, stop.
    verifyLarge("s59", seg, offsetOf(s, starts, "s59"), 59, new long[] {0x07FF_FFFF_FFFF_FFFFL});
    verifyLarge("s64", seg, offsetOf(s, starts, "s64"), 64, new long[] {-1L, 0L});
    verifyLarge("s65", seg, offsetOf(s, starts, "s65"), 65, new long[] {-1L, 0L});
    verifyLarge(
        "s128", seg, offsetOf(s, starts, "s128"), 128, new long[] {-1L, -1L, 0L});
    verifyLarge("ptrs59", seg, offsetOf(s, starts, "ptrs59"), 59, new long[] {0L});
    verifyLarge(
        "w63r2", seg, offsetOf(s, starts, "w63r2"), 65, new long[] {0x7FFF_FFFF_FFFF_FFFFL, 0L});
    verifyLarge("w1r64", seg, offsetOf(s, starts, "w1r64"), 65, new long[] {1L, 0L});

    // High-bit pins: slot 63 set reads back through logical shifts only.
    Fiber rf = resultFiber();
    try {
      StackDecodeBitmapPool.getLargeBitmap(rf, seg, offsetOf(s, starts, "s64"));
      long word0 = ((Addr) rf.r[0]).readInt64OffAt(0);
      check("high word negative", word0 == -1L);
      check("high logical shift", (word0 >>> 63) == 1L);
      check("high arithmetic differs", (word0 >> 63) == -1L);
      check("high mask", ((word0 >>> 63) & 1L) == 1L);
    } catch (StackClone.CloneFailedException e) {
      check("high-bit reads (unexpected)", false);
    }
    try {
      StackDecodeBitmapPool.getLargeBitmap(rf, seg, offsetOf(s, starts, "w63r2"));
      long word0 = ((Addr) rf.r[0]).readInt64OffAt(0);
      check("bit63 clear stays positive", word0 == Long.MAX_VALUE && word0 > 0);
      check("bit63 clear shifts", (word0 >>> 63) == 0L && (word0 >> 63) == 0L);
    } catch (StackClone.CloneFailedException e) {
      check("bit63-clear reads (unexpected)", false);
    }
    // Fresh-per-call images: distinct owners, equal content.
    try {
      long at = offsetOf(s, starts, "s65");
      Fiber a = resultFiber();
      Fiber b = resultFiber();
      StackDecodeBitmapPool.getLargeBitmap(a, seg, at);
      StackDecodeBitmapPool.getLargeBitmap(b, seg, at);
      Addr addrA = (Addr) a.r[0];
      Addr addrB = (Addr) b.r[0];
      check("fresh owners", addrA.owner != addrB.owner);
      check(
          "fresh content equal",
          addrA.readInt64OffAt(0) == addrB.readInt64OffAt(0)
              && addrA.readInt64OffAt(8) == addrB.readInt64OffAt(8));
    } catch (StackClone.CloneFailedException e) {
      check("fresh images (unexpected)", false);
    }
  }

  private static long offsetOf(StackClone.Snapshot s, List<Long> starts, String name) {
    List<StackClone.Frame> frames = new ArrayList<>(s.framesTopFirst());
    frames.removeIf(frame -> frame.segmentIndex() != 0);
    for (int i = 0; i < frames.size(); i++) {
      if (name.equals(frames.get(i).info().name)) {
        return starts.get(i);
      }
    }
    throw new AssertionError("frame not found: " + name);
  }

  /** Verifies one large frame's size, span, and exact words. */
  private static void verifyLarge(
      String name, StackClone.Segment seg, long at, long size, long[] expectWords) {
    Fiber rf = resultFiber();
    String before = fingerprint(rf);
    try {
      StackDecodeBitmapPool.getLargeBitmap(rf, seg, at);
      check(name + " succeeds", true);
    } catch (StackClone.CloneFailedException e) {
      check(name + " succeeds (unexpected " + e.reason() + ")", false);
      return;
    }
    check(name + " fiber otherwise untouched", before.equals(fingerprint(rf)));
    check(
        name + " banks",
        rf.w[1] == 0xB22CE1L
            && rf.w[2] == 0xC33CE2L
            && "sentinel-r1".equals(rf.r[1])
            && "sentinel-r2".equals(rf.r[2]));
    check(name + " payload size", rf.w[0] == size);
    Addr wordsAddr = (Addr) rf.r[0];
    check(
        name + " addr shape",
        wordsAddr != null
            && wordsAddr.profile() == Addr.Profile.NATIVE
            && wordsAddr.token == 0
            && ((NativeSegment) wordsAddr.owner).byteSize() == (long) expectWords.length * 8);
    boolean wordsOk = true;
    for (int k = 0; k < expectWords.length; k++) {
      if (wordsAddr.readInt64OffAt((long) k * 8) != expectWords[k]) {
        wordsOk = false;
      }
    }
    check(name + " words", wordsOk);
    try {
      wordsAddr.readInt64OffAt((long) expectWords.length * 8);
      check(name + " span exact", false);
    } catch (IndexOutOfBoundsException expected) {
      check(name + " span exact", true);
    }
  }

  // ------------------------------------------------------------- wrong lane

  private static void wrongLane() {
    System.out.println("## wrong lane: small and non-bitmap frames fault");
    Fiber f = fiber(1 << 20);
    Info handler = Info.block(new NopCode(), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);
    // 58 is the largest small size: the large lane must refuse it.
    pushFrame(f, generic("s58", 58, 0), words(58), new Object[0]);
    pushFrame(f, generic("s30r28", 30, 28), words(30), refs(28));
    pushFrame(f, ApplyFrame.word(), new long[] {1L}, new Object[0]);
    pushFrame(f, ApplyFrame.ref(), new long[0], refs(1));
    pushFrame(f, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new AssertionError("mask reserve");
    }
    if (!CatchFrame.push(f, handler, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve");
    }
    if (!ProfileFrame.push(f, "label")) {
      throw new AssertionError("profile reserve");
    }
    pushFrame(f, ThunkUpdate.frame(), new long[0], refs(1));
    pushFrame(f, CatchRetryFrame.frame(), new long[] {1L}, refs(3));
    pushFrame(f, AtomicallyFrame.frame(), new long[0], refs(2));
    StackClone.Snapshot s = needSnapshot("lane snapshot succeeds", f);
    if (s == null) {
      return;
    }
    StackClone.Segment seg = s.segment(0);
    List<Long> starts = startsTopFirst(s, 0);
    for (int i = 0; i < starts.size(); i++) {
      String name = nameAt(s, 0, i);
      Fiber rf = resultFiber();
      try {
        StackDecodeBitmapPool.getLargeBitmap(rf, seg, starts.get(i));
        check("lane faults " + name, false);
      } catch (StackClone.CloneFailedException e) {
        check(
            "lane faults " + name,
            "sentinel-r0".equals(rf.r[0])
                && rf.w[0] == 0xA11CE0L
                && rf.w[1] == 0xB22CE1L
                && "sentinel-r1".equals(rf.r[1]));
      }
    }
  }

  // ----------------------------------------------------------------- faults

  private static void faults() {
    System.out.println("## faults: carriers, offsets, fiber");
    Fiber f = fiber(1 << 20);
    pushFrame(f, generic("s59", 59, 0), words(59), new Object[0]);
    StackClone.Snapshot s = needSnapshot("faults snapshot succeeds", f);
    if (s == null) {
      return;
    }
    StackClone.Segment seg = s.segment(0);
    Object[] badCarriers =
        new Object[] {null, new Object(), "carrier", s, s.framesTopFirst().get(0)};
    for (Object carrier : badCarriers) {
      Fiber rf = resultFiber();
      try {
        StackDecodeBitmapPool.getLargeBitmap(rf, carrier, 0);
        check("carrier faults", false);
      } catch (StackClone.CloneFailedException e) {
        check(
            "carrier faults",
            "sentinel-r0".equals(rf.r[0]) && rf.w[0] == 0xA11CE0L);
      }
    }
    // Layout: s59@0 size 60, stop@60 size 1; 1 mid-frame, 61 end.
    for (long off : new long[] {-1L, Long.MAX_VALUE, 1L, 59L, 61L}) {
      Fiber rf = resultFiber();
      try {
        StackDecodeBitmapPool.getLargeBitmap(rf, seg, off);
        check("offset " + off + " faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("offset " + off + " faults", true);
      }
    }
    try {
      StackDecodeBitmapPool.getLargeBitmap(null, seg, 0);
      check("null fiber faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("null fiber faults", true);
    }
  }

  // ------------------------------------------------------------------ spill

  private static void spill() {
    System.out.println("## spill: lower-chunk large frame");
    Fiber f = fiber(1 << 20);
    pushFrame(f, generic("big1000", 1000, 0), words(1000), new Object[0]);
    pushFrame(f, generic("top100", 100, 0), words(100), new Object[0]);
    StackClone.Snapshot s = needSnapshot("spill snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("spill two segments", s.segmentCount() == 2);
    // Lower chunk top-first: big1000@0 size 1001, stop@1001.
    long[] lower = new long[16];
    for (int k = 0; k < 15; k++) {
      lower[k] = -1L;
    }
    lower[15] = 0xFF_FFFF_FFFFL;
    verifyLarge("big1000", s.segment(0), 0L, 1000L, lower);
    // Upper chunk top-first: top100@0 size 101, underflow@101.
    verifyLarge("top100", s.segment(1), 0L, 100L, new long[] {-1L, 0xF_FFFF_FFFFL});
    Fiber rf = resultFiber();
    try {
      StackDecodeBitmapPool.getLargeBitmap(rf, s.segment(1), 101L);
      check("underflow lane faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("underflow lane faults", true);
    }
  }
}
