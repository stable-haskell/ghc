// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * First-slice checks for {@link StackDecodeItbl} (Goal 0024, D-STACK
 * native-images slice).
 *
 * <p>Covers, against real {@link StackClone} captures: carrier/offset
 * resolution cross-checked frame by frame against the snapshot's own
 * independent walk (exact Info identity plus extents, order, and segment
 * grouping); the frozen {@code (struct, struct+16)} pair shape with one
 * shared owner; struct-base reads of layout halves, type, and srt through
 * the real F-N2 helpers; end-exact keys (no fabricated code bytes);
 * canonical-image stability across calls and fibers; registry round-trips
 * and misses; the STACK chunk image; all wrong-carrier, offset, mid-frame,
 * wrong-kind, and unmapped-Info faults with unsullied result banks; Fiber
 * discipline (result banks only, never scheduling/poll/capture); the
 * RET_BCO/RET_FUN never-emit invariant; standard UTF-8+NUL C strings; and
 * a forced-spill two-chunk capture with underflow links.
 *
 * <p>Ground truth is the pinned GHC 9.14 rev
 * {@code 2c2ebfa8a18a017f023d3681efc98e6731281abd} ({@code Stack.cmm},
 * {@code InfoTables.h}, {@code ClosureTypes.hs}, {@code InfoTable.hsc},
 * {@code IPE.h}/{@code InfoProv/Types.hsc}) plus the adopted report
 * 6270377b. Out of scope: walker entries, IPE content, and wiring.
 */
public final class StackDecodeItblCheck {
  private StackDecodeItblCheck() {}

  private static int checks;
  private static int failures;

  public static void main(String[] args) {
    kitchenSink();
    faults();
    stackImage();
    unmappedKinds();
    emptyChunk();
    registry();
    cstrings();
    spill();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("StackDecodeItblCheck: " + checks + " checks passed");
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

  private static long[] words(int n, long fill) {
    long[] out = new long[n];
    java.util.Arrays.fill(out, fill);
    return out;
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

  /** Result-fiber fingerprint: everything the entries must leave alone. */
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
    f.r[3] = "sentinel-r3";
    return f;
  }

  private static void checkBanksOnlyR01(String name, Fiber f) {
    check(
        name,
        f.w[0] == 0xA11CE0L
            && f.w[1] == 0xB22CE1L
            && f.w[2] == 0xC33CE2L
            && "sentinel-r2".equals(f.r[2])
            && "sentinel-r3".equals(f.r[3]));
  }

  // ------------------------------------------------------- kitchen sink

  private static void kitchenSink() {
    System.out.println("## kitchen sink: resolution + pairs + struct reads");
    Fiber f = fiber(1 << 20);
    Info gen22 = generic("gen22", 2, 2);
    Info f58 = generic("f58", 58, 0);
    Info f59 = generic("f59", 59, 0);
    Info handler = Info.block(new NopCode(), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);
    pushFrame(f, gen22, words(2, 7L), refs(2));
    pushFrame(f, f58, words(58, 0x5EL), new Object[0]);
    pushFrame(f, ApplyFrame.word(), new long[] {0x1111L}, new Object[0]);
    pushFrame(f, ApplyFrame.ref(), new long[0], new Object[] {new Object()});
    pushFrame(f, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    if (!MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE)) {
      throw new AssertionError("mask reserve");
    }
    if (!CatchFrame.push(f, handler, Abi.UNMASKED)) {
      throw new AssertionError("catch reserve");
    }
    if (!ProfileFrame.push(f, "prof-label")) {
      throw new AssertionError("profile reserve");
    }
    pushFrame(f, ThunkUpdate.frame(), new long[0], new Object[] {new Object()});
    pushFrame(f, CatchRetryFrame.frame(), new long[] {3L}, refs(3));
    pushFrame(f, AtomicallyFrame.frame(), new long[0], refs(2));
    pushFrame(f, f59, words(59, 0x59L), new Object[0]);

    Map<Info, Integer> expectedTag = new HashMap<>();
    expectedTag.put(gen22, StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(f58, StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(f59, StackDecodeItbl.TAG_RET_BIG);
    expectedTag.put(ApplyFrame.word(), StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(ApplyFrame.ref(), StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(ApplyFrame.voidFrame(), StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(MaskFrame.frame(), StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(CatchFrame.frame(), StackDecodeItbl.TAG_CATCH_FRAME);
    expectedTag.put(ProfileFrame.frame(), StackDecodeItbl.TAG_RET_SMALL);
    expectedTag.put(ThunkUpdate.frame(), StackDecodeItbl.TAG_UPDATE_FRAME);
    expectedTag.put(CatchRetryFrame.frame(), StackDecodeItbl.TAG_CATCH_RETRY_FRAME);
    expectedTag.put(AtomicallyFrame.frame(), StackDecodeItbl.TAG_ATOMICALLY_FRAME);

    StackClone.Snapshot s = needSnapshot("sink snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("sink single segment", s.segmentCount() == 1);
    List<String> names = new ArrayList<>();
    for (StackClone.Frame frame : s.framesBottomFirst()) {
      names.add(frame.info().name);
    }
    check(
        "sink frame order",
        names.equals(
            List.of(
                "<stop>",
                "gen22",
                "f58",
                "<apply/w>",
                "<apply/r>",
                "<apply/v>",
                "<mask>",
                "<catch>",
                "<profile>",
                "<update>",
                "<catchRetry>",
                "<atomically>",
                "f59")));
    verifySegment("sink", s.segment(0), segmentTopFirst(s, 0), expectedTag);
  }

  /** Snapshot frames of one segment, top-first (independent walk oracle). */
  private static List<StackClone.Frame> segmentTopFirst(StackClone.Snapshot s, int seg) {
    List<StackClone.Frame> topFirst = new ArrayList<>(s.framesTopFirst());
    topFirst.removeIf(frame -> frame.segmentIndex() != seg);
    return topFirst;
  }

  /**
   * Verifies every frame of one chunk: resolution against the snapshot
   * oracle, pair shape, struct words, key exactness, registry round-trip,
   * and canonical stability.
   */
  private static void verifySegment(
      String tag,
      StackClone.Segment seg,
      List<StackClone.Frame> oracleTopFirst,
      Map<Info, Integer> expectedTag) {
    long start = 0;
    for (StackClone.Frame oracle : oracleTopFirst) {
      Info info = oracle.info();
      int w = info.wordSlots;
      int r = info.refSlots;
      String at = tag + " @" + start + " " + info.name;
      StackDecodeItbl.ResolvedFrame resolved = null;
      try {
        resolved = StackDecodeItbl.resolveFrame(seg, start);
        check(at + " resolves", true);
      } catch (StackClone.CloneFailedException e) {
        check(at + " resolves (unexpected " + e.reason() + ")", false);
        return;
      }
      check(at + " info identity", resolved.info == info);
      check(at + " extents", resolved.words == w && resolved.refs == r);
      // Mid-frame offsets fault: every interior word of a multi-word frame.
      long size = 1L + w + r;
      if (size > 1) {
        try {
          StackDecodeItbl.resolveFrame(seg, start + 1);
          check(at + " mid-frame faults", false);
        } catch (StackClone.CloneFailedException e) {
          check(at + " mid-frame faults", true);
        }
      }

      Fiber rf = resultFiber();
      String before = fingerprint(rf);
      int expect = expectedTag.getOrDefault(info, info.kind == Abi.STOP
          ? StackDecodeItbl.TAG_STOP_FRAME
          : -1);
      check(at + " has expected tag", expect != -1);
      try {
        StackDecodeItbl.getInfoTableAddrs(rf, seg, start);
        check(at + " itable call succeeds", true);
      } catch (StackClone.CloneFailedException e) {
        check(at + " itable call succeeds (unexpected " + e.reason() + ")", false);
        return;
      }
      check(at + " fiber otherwise untouched", before.equals(fingerprint(rf)));
      checkBanksOnlyR01(at + " banks", rf);
      Addr structAddr = (Addr) rf.r[0];
      Addr keyAddr = (Addr) rf.r[1];
      check(
          at + " pair shape",
          structAddr != null
              && keyAddr != null
              && structAddr.profile() == Addr.Profile.NATIVE
              && keyAddr.profile() == Addr.Profile.NATIVE
              && structAddr.token == 0
              && keyAddr.token == StackDecodeItbl.KEY_OFFSET_BYTES
              && structAddr.owner == keyAddr.owner
              && !structAddr.eq(keyAddr)
              && keyAddr.eq(structAddr.plus(StackDecodeItbl.KEY_OFFSET_BYTES)));
      long sizeBits = (long) w + r;
      long bits =
          expect == StackDecodeItbl.TAG_RET_SMALL && w > 0 ? (1L << w) - 1 : 0L;
      long packed = expect == StackDecodeItbl.TAG_RET_SMALL ? (bits << 6) | sizeBits : 0L;
      // Literal pins for the fixed shapes (independent of the formula).
      long pinLo = (int) packed;
      long pinHi = (int) (packed >>> 32);
      if (info == MaskFrame.frame() || info == ApplyFrame.word()) {
        check(at + " packed literal", packed == 0x41L);
      } else if (info == ApplyFrame.ref() || info == ProfileFrame.frame()) {
        check(at + " packed literal", packed == 0x1L);
      } else if (info == ApplyFrame.voidFrame()) {
        check(at + " packed literal", packed == 0x0L);
      } else if ("gen22".equals(info.name)) {
        check(at + " packed literal", packed == 0xC4L);
      } else if ("f58".equals(info.name)) {
        check(at + " packed halves literal", pinLo == -6L && pinHi == -1L);
      }
      long lo = structAddr.readInt32OffAt(0);
      long hi = structAddr.readInt32OffAt(4);
      long type = structAddr.readInt32OffAt(8);
      long srt = structAddr.readInt32OffAt(12);
      check(at + " layout halves", lo == pinLo && hi == pinHi);
      check(at + " type tag", type == expect);
      check(at + " srt zero", srt == 0L);
      try {
        keyAddr.readInt32OffAt(0);
        check(at + " key has no code bytes", false);
      } catch (IndexOutOfBoundsException expected) {
        check(at + " key has no code bytes", true);
      }
      StackDecodeItbl.ImagePair roundTrip = StackDecodeItbl.lookupImageByKey(keyAddr);
      check(
          at + " registry round-trip",
          roundTrip != null && roundTrip.structAddr == structAddr && roundTrip.nativeTag == expect);
      Fiber again = resultFiber();
      try {
        StackDecodeItbl.getInfoTableAddrs(again, seg, start);
      } catch (StackClone.CloneFailedException e) {
        check(at + " second call succeeds (unexpected)", false);
        return;
      }
      check(
          at + " canonical across calls",
          again.r[0] == structAddr && again.r[1] == keyAddr);
      start += size;
    }
    // The end offset faults (advance owns chunk ends, not this entry).
    try {
      StackDecodeItbl.resolveFrame(seg, start);
      check(tag + " end offset faults", false);
    } catch (StackClone.CloneFailedException e) {
      check(tag + " end offset faults", true);
    }
  }

  // ---------------------------------------------------------------- faults

  private static void faults() {
    System.out.println("## faults: carriers, offsets, kinds, bank discipline");
    Fiber f = fiber(1 << 20);
    Info gen = generic("gen", 2, 1);
    pushFrame(f, gen, words(2, 1L), refs(1));
    StackClone.Snapshot s = needSnapshot("faults snapshot succeeds", f);
    if (s == null) {
      return;
    }
    StackClone.Segment seg = s.segment(0);
    Object[] badCarriers =
        new Object[] {null, new Object(), "carrier", s, s.framesTopFirst().get(0)};
    for (Object carrier : badCarriers) {
      try {
        StackDecodeItbl.resolveFrame(carrier, 0);
        check("resolve wrong carrier faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("resolve wrong carrier faults", true);
      }
      Fiber rf = resultFiber();
      try {
        StackDecodeItbl.getInfoTableAddrs(rf, carrier, 0);
        check("itable wrong carrier faults", false);
      } catch (StackClone.CloneFailedException e) {
        check(
            "itable wrong carrier faults",
            "sentinel-r0".equals(rf.r[0]) && "sentinel-r1".equals(rf.r[1]));
      }
    }
    // Layout: gen@0 size 4 (1+2+1), stop@4 size 1; 1..3 mid-frame, 5 end.
    long[] badOffsets =
        new long[] {-1L, -0x7FFFFFFFFFFFFFFFL, Long.MAX_VALUE, 5L, 1L, 2L, 3L};
    for (long off : badOffsets) {
      try {
        StackDecodeItbl.resolveFrame(seg, off);
        check("resolve offset " + off + " faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("resolve offset " + off + " faults", true);
      }
    }
    try {
      StackDecodeItbl.ResolvedFrame stop = StackDecodeItbl.resolveFrame(seg, 4L);
      check("stop frame resolves", stop.info.kind == Abi.STOP);
    } catch (StackClone.CloneFailedException e) {
      check("stop frame resolves (unexpected)", false);
    }
    try {
      StackDecodeItbl.getInfoTableAddrs(null, seg, 0);
      check("null fiber faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("null fiber faults", true);
    }
    // Faults leave every bank and the fiber alone.
    Fiber rf = resultFiber();
    String before = fingerprint(rf);
    try {
      StackDecodeItbl.getInfoTableAddrs(rf, seg, 1L);
      check("mid-frame entry faults", false);
    } catch (StackClone.CloneFailedException e) {
      check(
          "mid-frame entry faults",
          before.equals(fingerprint(rf))
              && "sentinel-r0".equals(rf.r[0])
              && "sentinel-r1".equals(rf.r[1]));
    }
    // Never-emit: no mapped frame may carry the BCO or FUN tags.
    try {
      Fiber scan = resultFiber();
      boolean clean = true;
      for (long start : new long[] {0L, 4L}) {
        StackDecodeItbl.getInfoTableAddrs(scan, seg, start);
        long t = ((Addr) scan.r[0]).readInt32OffAt(8);
        if (t == StackDecodeItbl.TAG_RET_BCO || t == StackDecodeItbl.TAG_RET_FUN) {
          clean = false;
        }
      }
      check("never-emit scan clean", clean);
    } catch (StackClone.CloneFailedException e) {
      check("never-emit scan clean (unexpected)", false);
    }
  }

  // ------------------------------------------------------------- STACK img

  private static void stackImage() {
    System.out.println("## STACK chunk image");
    Fiber f = fiber(1 << 20);
    pushFrame(f, generic("g", 1, 0), new long[] {9L}, new Object[0]);
    StackClone.Snapshot s = needSnapshot("stack snapshot succeeds", f);
    if (s == null) {
      return;
    }
    StackClone.Segment seg = s.segment(0);
    Addr structAddr = null;
    try {
      structAddr = StackDecodeItbl.getStackInfoTableAddr(seg);
      check("stack image succeeds", true);
    } catch (StackClone.CloneFailedException e) {
      check("stack image succeeds (unexpected)", false);
      return;
    }
    check(
        "stack struct shape",
        structAddr.profile() == Addr.Profile.NATIVE
            && structAddr.token == 0
            && ((NativeSegment) structAddr.owner).byteSize() == StackDecodeItbl.STD_ITBL_BYTES);
    check(
        "stack struct words",
        structAddr.readInt32OffAt(0) == 0L
            && structAddr.readInt32OffAt(4) == 0L
            && structAddr.readInt32OffAt(8) == StackDecodeItbl.TAG_STACK
            && structAddr.readInt32OffAt(12) == 0L);
    Addr key = structAddr.plus(StackDecodeItbl.KEY_OFFSET_BYTES);
    try {
      key.readInt32OffAt(0);
      check("stack key end-exact", false);
    } catch (IndexOutOfBoundsException expected) {
      check("stack key end-exact", true);
    }
    StackDecodeItbl.ImagePair roundTrip = StackDecodeItbl.lookupImageByKey(key);
    check(
        "stack registry round-trip",
        roundTrip != null
            && roundTrip.structAddr == structAddr
            && roundTrip.nativeTag == StackDecodeItbl.TAG_STACK);
    try {
      Addr again = StackDecodeItbl.getStackInfoTableAddr(seg);
      check("stack canonical", again == structAddr);
    } catch (StackClone.CloneFailedException e) {
      check("stack canonical (unexpected)", false);
    }
    Object[] badCarriers =
        new Object[] {null, new Object(), "x", s, s.framesTopFirst().get(0)};
    for (Object carrier : badCarriers) {
      try {
        StackDecodeItbl.getStackInfoTableAddr(carrier);
        check("stack wrong carrier faults", false);
      } catch (StackClone.CloneFailedException e) {
        check("stack wrong carrier faults", true);
      }
    }
  }

  // ---------------------------------------------------------- unmapped kinds

  private static void unmappedKinds() {
    System.out.println("## unmapped Info kinds fault closed");
    Fiber f = fiber(1 << 20);
    Info thunky = Info.block(new NopCode(), 0, Abi.THUNK, "thunky", 0, 0, 1, 1);
    Info funcy = Info.block(new NopCode(), 0, Abi.FUNCTION, "funcy", 0, 0, 1, 0);
    pushFrame(f, thunky, new long[] {1L}, refs(1));
    pushFrame(f, funcy, new long[] {2L}, new Object[0]);
    StackClone.Snapshot s = needSnapshot("unmapped snapshot succeeds", f);
    if (s == null) {
      return;
    }
    // Top-first: funcy@0 size 2, thunky@2 size 3, stop@5.
    StackClone.Segment seg = s.segment(0);
    for (long start : new long[] {0L, 2L}) {
      try {
        StackDecodeItbl.ResolvedFrame resolved = StackDecodeItbl.resolveFrame(seg, start);
        check("unmapped resolves @" + start, true);
        try {
          StackDecodeItbl.nativeTypeFor(resolved.info, resolved.words, resolved.refs);
          check("unmapped mapping faults @" + start, false);
        } catch (StackClone.CloneFailedException e) {
          check("unmapped mapping faults @" + start, true);
        }
      } catch (StackClone.CloneFailedException e) {
        check("unmapped resolves @" + start + " (unexpected)", false);
      }
      Fiber rf = resultFiber();
      try {
        StackDecodeItbl.getInfoTableAddrs(rf, seg, start);
        check("unmapped entry faults @" + start, false);
      } catch (StackClone.CloneFailedException e) {
        check(
            "unmapped entry faults @" + start,
            "sentinel-r0".equals(rf.r[0]) && "sentinel-r1".equals(rf.r[1]));
      }
    }
    try {
      StackDecodeItbl.nativeTypeFor(null, 0, 0);
      check("null info faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("null info faults", true);
    }
    try {
      StackDecodeItbl.nativeTypeFor(funcy, 9, 9);
      check("shape mismatch faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("shape mismatch faults", true);
    }
  }

  // ------------------------------------------------------------- empty chunk

  private static void emptyChunk() {
    System.out.println("## empty chunk");
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    StackClone.Snapshot s = needSnapshot("empty snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("empty single segment", s.segmentCount() == 1);
    StackClone.Segment seg = s.segment(0);
    try {
      StackDecodeItbl.resolveFrame(seg, 0);
      check("empty chunk faults", false);
    } catch (StackClone.CloneFailedException e) {
      check("empty chunk faults", true);
    }
    try {
      Addr structAddr = StackDecodeItbl.getStackInfoTableAddr(seg);
      check(
          "empty chunk STACK works",
          structAddr.readInt32OffAt(8) == StackDecodeItbl.TAG_STACK);
    } catch (StackClone.CloneFailedException e) {
      check("empty chunk STACK works (unexpected)", false);
    }
  }

  // --------------------------------------------------------------- registry

  private static void registry() {
    System.out.println("## registry misses");
    Fiber f = fiber(1 << 20);
    pushFrame(f, generic("g", 1, 0), new long[] {1L}, new Object[0]);
    StackClone.Snapshot s = needSnapshot("registry snapshot succeeds", f);
    if (s == null) {
      return;
    }
    Fiber rf = resultFiber();
    try {
      StackDecodeItbl.getInfoTableAddrs(rf, s.segment(0), 0);
    } catch (StackClone.CloneFailedException e) {
      check("registry setup (unexpected)", false);
      return;
    }
    Addr structAddr = (Addr) rf.r[0];
    Addr keyAddr = (Addr) rf.r[1];
    check("struct token misses", StackDecodeItbl.lookupImageByKey(structAddr) == null);
    check("pure misses", StackDecodeItbl.lookupImageByKey(Addr.pure(16)) == null);
    check(
        "static misses",
        StackDecodeItbl.lookupImageByKey(Addr.staticBytes(new byte[32]).plus(16)) == null);
    try (NativeSegment foreign = new NativeSegment(32)) {
      check("foreign owner misses", StackDecodeItbl.lookupImageByKey(foreign.addr(16)) == null);
      check("foreign token misses", StackDecodeItbl.lookupImageByKey(foreign.addr(0)) == null);
    }
    try {
      StackDecodeItbl.lookupImageByKey(null);
      check("null key refused", false);
    } catch (NullPointerException expected) {
      check("null key refused", true);
    }
    StackDecodeItbl.ImagePair hit = StackDecodeItbl.lookupImageByKey(keyAddr);
    check("registered key hits", hit != null && hit.structAddr == structAddr);
  }

  // --------------------------------------------------------------- C strings

  private static void cstrings() {
    System.out.println("## C strings: standard UTF-8 plus NUL");
    checkBytes("empty", "", new byte[] {0x00});
    checkBytes("ascii", "A", new byte[] {0x41, 0x00});
    checkBytes("hello", "hello", new byte[] {0x68, 0x65, 0x6C, 0x6C, 0x6F, 0x00});
    checkBytes("latin", "\u00E9", new byte[] {(byte) 0xC3, (byte) 0xA9, 0x00});
    checkBytes("bmp3", "\u20AC", new byte[] {(byte) 0xE2, (byte) 0x82, (byte) 0xAC, 0x00});
    checkBytes(
        "supplementary",
        "\uD834\uDD1E",
        new byte[] {(byte) 0xF0, (byte) 0x9D, (byte) 0x84, (byte) 0x9E, 0x00});
    checkBytes("nul", "\0", new byte[] {0x00, 0x00});
    checkBytes("embedded", "a\0b", new byte[] {0x61, 0x00, 0x62, 0x00});
    expectRefused("lone high surrogate", "\uD800");
    expectRefused("lone low surrogate", "\uDC00");
    StringBuilder big = new StringBuilder();
    for (int i = 0; i < 1000; i++) {
      big.append('x');
    }
    byte[] out = StackDecodeItbl.encodeCString(big.toString());
    check("long length", out.length == 1001 && out[1000] == 0 && out[999] == 0x78);
    try {
      StackDecodeItbl.encodeCString(null);
      check("null refused", false);
    } catch (NullPointerException expected) {
      check("null refused", true);
    }
  }

  private static void checkBytes(String name, String value, byte[] expect) {
    byte[] actual = StackDecodeItbl.encodeCString(value);
    check("cstr " + name, java.util.Arrays.equals(actual, expect));
  }

  private static void expectRefused(String name, String value) {
    try {
      StackDecodeItbl.encodeCString(value);
      check("cstr " + name, false);
    } catch (IllegalArgumentException expected) {
      check("cstr " + name, true);
    }
  }

  // ------------------------------------------------------------------ spill

  private static void spill() {
    System.out.println("## forced spill: two chunks plus underflow link");
    Fiber f = fiber(1 << 20);
    Info big = generic("big1000", 1000, 0);
    Info top = generic("top100", 100, 0);
    pushFrame(f, big, words(1000, 0xB1000L), new Object[0]);
    pushFrame(f, top, words(100, 0x700L), new Object[0]);
    StackClone.Snapshot s = needSnapshot("spill snapshot succeeds", f);
    if (s == null) {
      return;
    }
    check("spill two segments", s.segmentCount() == 2);
    check("spill child rewired", s.segment(1).child() == s.segment(0));
    List<String> names = new ArrayList<>();
    List<Integer> segs = new ArrayList<>();
    for (StackClone.Frame frame : s.framesBottomFirst()) {
      names.add(frame.info().name);
      segs.add(frame.segmentIndex());
    }
    check(
        "spill frame order",
        names.equals(List.of("<stop>", "big1000", "<underflow>", "top100")));
    check("spill grouping", segs.equals(List.of(0, 0, 1, 1)));
    Map<Info, Integer> expectedTag = new HashMap<>();
    expectedTag.put(big, StackDecodeItbl.TAG_RET_BIG);
    expectedTag.put(top, StackDecodeItbl.TAG_RET_BIG);
    expectedTag.put(UnderflowFrame.frame(), StackDecodeItbl.TAG_UNDERFLOW_FRAME);
    verifySegment("spill-lo", s.segment(0), segmentTopFirst(s, 0), expectedTag);
    verifySegment("spill-hi", s.segment(1), segmentTopFirst(s, 1), expectedTag);
    try {
      Addr lo = StackDecodeItbl.getStackInfoTableAddr(s.segment(0));
      Addr hi = StackDecodeItbl.getStackInfoTableAddr(s.segment(1));
      check("STACK canonical across chunks", lo == hi);
    } catch (StackClone.CloneFailedException e) {
      check("STACK canonical across chunks (unexpected)", false);
    }
  }
}
