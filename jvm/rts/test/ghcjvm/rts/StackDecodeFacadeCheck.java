// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * End-to-end check for {@link StackDecodeFacade} over real {@link StackClone} captures.
 *
 * <p>Covers, through the facade only: a forced-spill two-chunk capture walked top to
 * bottom; in-chunk advance keeping the input token on both the {@code Snapshot} and the
 * lower {@code Cursor}; terminal-underflow reset to a cloned-target cursor at 0/1 and the
 * bottom at null/0/0; the 58/59 small/large boundary with exact bits; the wrong-lane
 * matrix for both bitmap lanes across every frame kind; exact word bits and reference
 * identities; mid-frame, header, wrong-lane, overflow, and wrong-carrier faults with
 * unsullied result banks; facade/helper equivalence; and Fiber discipline (specified
 * banks only, no scheduling, poll, capture, or global state).
 */
public final class StackDecodeFacadeCheck {
  private StackDecodeFacadeCheck() {}

  private static int checks;

  public static void main(String[] args) throws Exception {
    Object payloadRef = new Object();
    Object updatee = new Object();
    Info handler = Info.block(code(), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);

    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic58", 0, 0, 58, 0),
        longs(58), new Object[0]);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic59", 0, 0, 59, 0),
        longs(59), new Object[0]);
    push(fiber, ApplyFrame.word(), new long[] {0xFEDC_BA98_7654_3210L}, new Object[0]);
    push(fiber, ApplyFrame.ref(), new long[0], new Object[] {payloadRef});
    push(fiber, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    require(MaskFrame.push(fiber, Abi.MASKED_INTERRUPTIBLE), "mask frame push");
    require(CatchFrame.push(fiber, handler, Abi.UNMASKED), "catch frame push");
    push(fiber, ThunkUpdate.frame(), new long[0], new Object[] {updatee});
    Object[] many = new Object[600];
    Arrays.fill(many, payloadRef);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-base", 0, 0, 0, many.length),
        new long[0], many);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-top", 0, 0, 0, many.length),
        new long[0], many);

    StackClone.Snapshot snapshot = StackClone.snapshot(fiber);
    require(snapshot.segmentCount() == 2, "capture spills into exactly two chunks");
    Object poppedTop = fiber.popR();
    require(poppedTop instanceof Info info && info.name.equals("spill-top"),
        "live owner mutated after capture");

    walkAllChunks(snapshot, payloadRef, updatee, handler);
    bankDiscipline(snapshot);
    carrierAndOffsetFaults(snapshot);
    facadeEquivalence(snapshot);

    System.out.println("StackDecodeFacadeCheck: " + checks + " checks passed");
  }

  // ------------------------------------------------------------ full chunk walk

  private static void walkAllChunks(
      StackClone.Snapshot snapshot, Object payloadRef, Object updatee, Info handler)
      throws Exception {
    List<String> expectedOrder = new ArrayList<>();
    for (StackClone.Frame frame : snapshot.framesTopFirst()) {
      expectedOrder.add(frame.info().name);
    }
    List<String> walkedOrder = new ArrayList<>();
    boolean sawSnapshotAdvance = false;
    boolean sawCursorAdvance = false;
    boolean sawUnderflowReset = false;
    Addr stackImage = null;

    Object carrier = snapshot;
    long offset = 0;
    int bounded = 0;
    while (carrier != null && bounded++ < 100) {
      final Object chunk = carrier;
      StackDecodeCursor cursor = StackDecodeCursor.resolve(chunk);
      long chunkWords = StackDecodeFacade.getStackFields(chunk);
      require(chunkWords == StackDecodeLayout.chunkWords(cursor), "facade chunk size matches layout");
      require(chunkWords > 0 && chunkWords <= 0xffff_ffffL, "chunk size is zero-extended Word32");
      Addr chunkImage = StackDecodeFacade.getStackInfoTableAddr(chunk);
      require(chunkImage.profile() == Addr.Profile.NATIVE && chunkImage.token == 0,
          "STACK image is a native struct base");
      require(chunkImage.readInt32OffAt(0) == 0 && chunkImage.readInt32OffAt(4) == 0
          && chunkImage.readInt32OffAt(8) == StackDecodeItbl.TAG_STACK
          && chunkImage.readInt32OffAt(12) == 0, "STACK struct words");
      stackImage = stackImage == null ? chunkImage : stackImage;
      require(chunkImage == stackImage, "STACK image canonical across chunks");

      offset = 0;
      while (offset < chunkWords) {
        StackDecodeLayout.FrameView view = StackDecodeLayout.frame(cursor, offset);
        final long start = offset;
        String name = view.info().name;
        walkedOrder.add(name);
        verifyFrameValues(chunk, cursor, view, start, name, payloadRef, updatee, handler);
        verifyBitmapLanes(chunk, view, start, name);
        verifyInfoTable(chunk, view, start, name);

        Fiber result = sentinelFiber();
        StackDecodeFacade.advanceStackFrameLocation(result, chunk, start);
        if (result.r[0] == chunk) {
          require(result.w[0] == start + view.size() && result.w[1] == 1,
              "in-chunk advance keeps input token");
          sawSnapshotAdvance |= chunk instanceof StackClone.Snapshot;
          sawCursorAdvance |= chunk instanceof StackDecodeCursor;
          checkPublishedBanks(result, true, false, true, true, "advance banks");
          offset = result.w[0];
        } else if (view.info() == UnderflowFrame.frame()) {
          require(result.r[0] instanceof StackDecodeCursor next
              && next.snapshot() == snapshot && next.segmentIndex() < cursor.segmentIndex()
              && result.w[0] == 0 && result.w[1] == 1, "terminal underflow resets lower cursor");
          sawUnderflowReset = true;
          carrier = result.r[0];
          break;
        } else {
          require(result.r[0] == null && result.w[0] == 0 && result.w[1] == 0,
              "bottom advance is null zero zero");
          carrier = null;
          break;
        }
      }
    }
    require(bounded < 100, "facade walk terminates");
    require(walkedOrder.equals(expectedOrder), "facade walk visits every frame top-first");
    require(sawSnapshotAdvance && sawCursorAdvance, "both tokens advance in-chunk");
    require(sawUnderflowReset, "walk crosses the underflow link");
  }

  private static void verifyFrameValues(
      Object chunk, StackDecodeCursor cursor, StackDecodeLayout.FrameView view,
      long start, String name, Object payloadRef, Object updatee, Info handler)
      throws Exception {
    int words = view.wordCount();
    int refs = view.refCount();
    switch (name) {
      case "generic58" -> {
        for (int i = 0; i < 58; i++) {
          require(StackDecodeFacade.getWord(chunk, start + 1 + i) == 0x1000L + i,
              "generic58 exact word " + i);
        }
        final long wordSlot = start + 1;
        final long header = start;
        expectFault(() -> StackDecodeFacade.getStackClosure(chunk, wordSlot));
        expectFault(() -> StackDecodeFacade.getWord(chunk, header));
        expectFault(() -> StackDecodeFacade.getStackClosure(chunk, header));
      }
      case "generic59" -> {
        require(StackDecodeFacade.getWord(chunk, start + 1) == 0x1000L, "generic59 first word");
        require(StackDecodeFacade.getWord(chunk, start + 59) == 0x1000L + 58, "generic59 last word");
      }
      case "<apply/w>" ->
        require(StackDecodeFacade.getWord(chunk, start + 1) == 0xFEDC_BA98_7654_3210L,
            "APPLY word preserves high bits");
      case "<apply/r>" -> {
        require(StackDecodeFacade.getStackClosure(chunk, start + 1) == payloadRef,
            "APPLY ref identity");
        final long refSlot = start + 1;
        expectFault(() -> StackDecodeFacade.getWord(chunk, refSlot));
      }
      case "<mask>" ->
        require(StackDecodeFacade.getWord(chunk, start + 1) == Abi.MASKED_INTERRUPTIBLE,
            "MASK saved word");
      case "<catch>" -> {
        require(StackDecodeFacade.getWord(chunk, start + 1) == Abi.UNMASKED, "CATCH saved mask");
        require(StackDecodeFacade.getStackClosure(chunk, start + 2) == handler, "CATCH handler");
      }
      case "<update>" ->
        require(StackDecodeFacade.getStackClosure(chunk, start + 1) == updatee, "UPDATE updatee");
      case "spill-base", "spill-top" ->
        require(StackDecodeFacade.getStackClosure(chunk, start + 1) == payloadRef,
            "spill ref identity");
      default -> { }
    }
    if (view.info() == UnderflowFrame.frame()) {
      Object lower = StackDecodeFacade.getUnderflowFrameNextChunk(chunk, start);
      require(lower instanceof StackDecodeCursor next && next.snapshot() == cursor.snapshot()
          && next.segmentIndex() < cursor.segmentIndex(), "underflow getter returns lower cursor");
    } else {
      final long frameStart = start;
      expectFault(() -> StackDecodeFacade.getUnderflowFrameNextChunk(chunk, frameStart));
    }
    require(words == view.info().wordSlots || view.info() == UnderflowFrame.frame(),
        "oracle word extents");
    require(refs == view.info().refSlots || view.info() == UnderflowFrame.frame(),
        "oracle ref extents");
    if (view.size() > 1) {
      Fiber probe = sentinelFiber();
      final long mid = start + 1;
      expectFault(() -> StackDecodeFacade.advanceStackFrameLocation(probe, chunk, mid));
      require(untouched(probe), "mid-frame advance leaves banks unsullied");
      expectFault(() -> StackDecodeFacade.getSmallBitmap(probe, chunk, mid));
      require(untouched(probe), "mid-frame small leaves banks unsullied");
      expectFault(() -> StackDecodeFacade.getInfoTableAddrs(probe, chunk, mid));
      require(untouched(probe), "mid-frame itable leaves banks unsullied");
      expectFault(() -> StackDecodeFacade.getLargeBitmap(probe, chunk, mid));
      require(untouched(probe), "mid-frame large leaves banks unsullied");
      expectFault(() -> StackDecodeFacade.getUnderflowFrameNextChunk(chunk, mid));
    }
  }

  private static void verifyBitmapLanes(
      Object chunk, StackDecodeLayout.FrameView view, long start, String name)
      throws Exception {
    long payload = (long) view.wordCount() + view.refCount();
    int tag = StackDecodeItbl.nativeTypeFor(view.info(), view.info().wordSlots, view.info().refSlots);
    boolean bitmapKind = tag == StackDecodeItbl.TAG_RET_SMALL || tag == StackDecodeItbl.TAG_RET_BIG;
    Fiber smallProbe = sentinelFiber();
    final long frameStart = start;
    if (payload <= StackDecodeItbl.SMALL_BITMAP_MAX) {
      long bits = view.wordCount() == 0 ? 0 : (1L << view.wordCount()) - 1;
      StackDecodeFacade.getSmallBitmap(smallProbe, chunk, start);
      require(smallProbe.w[0] == bits && smallProbe.w[1] == payload, "small lane exact " + name);
      if (name.equals("generic58")) {
        require(smallProbe.w[0] == 0x03FF_FFFF_FFFF_FFFFL, "58-slot high-bit bitmap");
      }
      checkPublishedBanks(smallProbe, false, false, true, true, "small banks " + name);
    } else {
      expectFault(() -> StackDecodeFacade.getSmallBitmap(smallProbe, chunk, frameStart));
      require(untouched(smallProbe), "large frame refuses small lane " + name);
    }
    Fiber largeProbe = sentinelFiber();
    if (bitmapKind && payload > StackDecodeItbl.SMALL_BITMAP_MAX) {
      StackDecodeFacade.getLargeBitmap(largeProbe, chunk, start);
      require(largeProbe.w[0] == payload, "large lane size " + name);
      Addr wordsAddr = (Addr) largeProbe.r[0];
      long spanWords = payload / 64 + 1;
      require(wordsAddr.profile() == Addr.Profile.NATIVE && wordsAddr.token == 0,
          "large addr shape " + name);
      for (long k = 0; k < spanWords; k++) {
        long expect = bitmapWord(view.wordCount(), k);
        require(wordsAddr.readInt64OffAt(k * 8) == expect, "large word " + k + " " + name);
      }
      final long pastEnd = spanWords * 8;
      try {
        wordsAddr.readInt64OffAt(pastEnd);
        throw new AssertionError("large span exact " + name);
      } catch (IndexOutOfBoundsException expected) {
        checks++;
      }
      if (name.equals("generic59")) {
        require(wordsAddr.readInt64OffAt(0) == 0x07FF_FFFF_FFFF_FFFFL, "59-bit first large word");
      }
      checkPublishedBanks(largeProbe, true, false, true, false, "large banks " + name);
    } else {
      expectFault(() -> StackDecodeFacade.getLargeBitmap(largeProbe, chunk, frameStart));
      require(untouched(largeProbe), "wrong lane refuses large " + name);
    }
  }

  private static void verifyInfoTable(
      Object chunk, StackDecodeLayout.FrameView view, long start, String name)
      throws Exception {
    int tag = StackDecodeItbl.nativeTypeFor(view.info(), view.info().wordSlots, view.info().refSlots);
    Fiber probe = sentinelFiber();
    String before = fingerprint(probe);
    StackDecodeFacade.getInfoTableAddrs(probe, chunk, start);
    require(before.equals(fingerprint(probe)), "itable leaves fiber otherwise untouched " + name);
    checkPublishedBanks(probe, true, true, false, false, "itable banks " + name);
    Addr structAddr = (Addr) probe.r[0];
    Addr keyAddr = (Addr) probe.r[1];
    require(structAddr.profile() == Addr.Profile.NATIVE && keyAddr.profile() == Addr.Profile.NATIVE
        && structAddr.token == 0 && keyAddr.token == StackDecodeItbl.KEY_OFFSET_BYTES
        && structAddr.owner == keyAddr.owner && !structAddr.eq(keyAddr)
        && keyAddr.eq(structAddr.plus(StackDecodeItbl.KEY_OFFSET_BYTES)),
        "itable pair shape " + name);
    long payload = (long) view.wordCount() + view.refCount();
    long bits = view.wordCount() == 0 ? 0 : (1L << view.wordCount()) - 1;
    long packed = tag == StackDecodeItbl.TAG_RET_SMALL ? (bits << 6) | payload : 0L;
    long lo = structAddr.readInt32OffAt(0);
    long hi = structAddr.readInt32OffAt(4);
    require((lo & 0xffff_ffffL) == (packed & 0xffff_ffffL)
        && (hi & 0xffff_ffffL) == ((packed >>> 32) & 0xffff_ffffL), "itable layout halves " + name);
    require(structAddr.readInt32OffAt(8) == tag, "itable tag " + name);
    require(structAddr.readInt32OffAt(12) == 0, "itable srt zero " + name);
    if (name.equals("generic58")) {
      require(lo == -6 && hi == -1, "generic58 packed literal");
    }
    try {
      keyAddr.readInt32OffAt(0);
      throw new AssertionError("key end-exact " + name);
    } catch (IndexOutOfBoundsException expected) {
      checks++;
    }
    StackDecodeItbl.ImagePair hit = StackDecodeItbl.lookupImageByKey(keyAddr);
    require(hit != null && hit.structAddr == structAddr && hit.nativeTag == tag,
        "itable registry round-trip " + name);
  }

  // ------------------------------------------------------------- bank discipline

  private static void bankDiscipline(StackClone.Snapshot snapshot) throws Exception {
    Object chunk = snapshot;
    long chunkWords = StackDecodeFacade.getStackFields(chunk);
    require(chunkWords == 603, "upper chunk virtual size");
    // Upper chunk top-first: spill-top@0 size 601, underflow@601 size 2.
    // Lower chunk top-first: spill-base@0 size 601, update@601, catch@603, ... stop@732.
    Fiber ok = sentinelFiber();
    String before = fingerprint(ok);
    long yields = ok.yields;
    long pushed = ok.framesPushed;
    StackDecodeFacade.advanceStackFrameLocation(ok, chunk, 0);
    require(ok.r[0] == chunk && ok.w[0] == 601 && ok.w[1] == 1, "advance success values");
    require(before.equals(fingerprint(ok)), "advance leaves fiber otherwise untouched");
    require(ok.yields == yields && ok.framesPushed == pushed, "no scheduling observables");
    checkPublishedBanks(ok, true, false, true, true, "advance success banks");

    Fiber faulted = sentinelFiber();
    String faultBefore = fingerprint(faulted);
    expectFault(() -> StackDecodeFacade.advanceStackFrameLocation(faulted, chunk, 1));
    require(untouched(faulted) && faultBefore.equals(fingerprint(faulted)),
        "advance fault unsullied");

    Fiber small = sentinelFiber();
    StackDecodeFacade.getSmallBitmap(small, cursorOf(snapshot, 0), 601);
    require(small.w[0] == 0 && small.w[1] == 1, "small success values");
    checkPublishedBanks(small, false, false, true, true, "small success banks");

    Fiber itable = sentinelFiber();
    StackDecodeFacade.getInfoTableAddrs(itable, chunk, 0);
    require(itable.r[0] instanceof Addr && itable.r[1] instanceof Addr, "itable success values");
    checkPublishedBanks(itable, true, true, false, false, "itable success banks");

    Fiber large = sentinelFiber();
    StackDecodeFacade.getLargeBitmap(large, chunk, 0);
    require(large.r[0] instanceof Addr && large.w[0] == 600, "large success values");
    checkPublishedBanks(large, true, false, true, false, "large success banks");

    Fiber smallFault = sentinelFiber();
    expectFault(() -> StackDecodeFacade.getSmallBitmap(smallFault, chunk, 0));
    require(untouched(smallFault), "small fault unsullied");
    Fiber largeFault = sentinelFiber();
    expectFault(() -> StackDecodeFacade.getLargeBitmap(largeFault, chunk, 601));
    require(untouched(largeFault), "large fault unsullied");
    Fiber itableFault = sentinelFiber();
    expectFault(() -> StackDecodeFacade.getInfoTableAddrs(itableFault, chunk, 602));
    require(untouched(itableFault), "itable fault unsullied");
  }

  // ------------------------------------------------------- carriers and offsets

  private static void carrierAndOffsetFaults(StackClone.Snapshot snapshot) throws Exception {
    StackDecodeCursor top = StackDecodeCursor.top(snapshot);
    StackDecodeCursor lower = cursorOf(snapshot, 0);
    require(StackDecodeFacade.getStackFields(top) == StackDecodeFacade.getStackFields(snapshot),
        "explicit top cursor equals snapshot carrier");
    Object[] badCarriers = new Object[] {
      null, new Object(), "carrier", snapshot.framesTopFirst().get(0),
      snapshot.segment(0), snapshot.segment(1),
      StackDecodeCursor.at(snapshot, 99), StackDecodeCursor.at(snapshot, -1)};
    for (Object bad : badCarriers) {
      final Object carrier = bad;
      expectFault(() -> StackDecodeFacade.getStackFields(carrier));
      expectFault(() -> StackDecodeFacade.getWord(carrier, 0));
      expectFault(() -> StackDecodeFacade.getStackClosure(carrier, 0));
      expectFault(() -> StackDecodeFacade.getUnderflowFrameNextChunk(carrier, 0));
      expectFault(() -> StackDecodeFacade.getStackInfoTableAddr(carrier));
      Fiber probe = sentinelFiber();
      expectFault(() -> StackDecodeFacade.advanceStackFrameLocation(probe, carrier, 0));
      require(untouched(probe), "bad carrier advance unsullied");
      expectFault(() -> StackDecodeFacade.getSmallBitmap(probe, carrier, 0));
      require(untouched(probe), "bad carrier small unsullied");
      expectFault(() -> StackDecodeFacade.getInfoTableAddrs(probe, carrier, 0));
      require(untouched(probe), "bad carrier itable unsullied");
      expectFault(() -> StackDecodeFacade.getLargeBitmap(probe, carrier, 0));
      require(untouched(probe), "bad carrier large unsullied");
    }
    try {
      StackDecodeFacade.getInfoTableAddrs(null, snapshot, 0);
      throw new AssertionError("null result fiber faults");
    } catch (StackClone.CloneFailedException expected) {
      checks++;
    }
    long topSize = StackDecodeFacade.getStackFields(snapshot);
    long lowerSize = StackDecodeFacade.getStackFields(lower);
    long[] badOffsets =
        new long[] {-1L, -256L, Long.MIN_VALUE, Long.MAX_VALUE, topSize, topSize + 1};
    long[] badLower =
        new long[] {-1L, Long.MIN_VALUE, Long.MAX_VALUE, lowerSize, lowerSize + 1};
    for (long off : badOffsets) {
      final long offset = off;
      expectFault(() -> StackDecodeFacade.getWord(snapshot, offset));
      expectFault(() -> StackDecodeFacade.getStackClosure(snapshot, offset));
      expectFault(() -> StackDecodeFacade.getUnderflowFrameNextChunk(snapshot, offset));
      Fiber probe = sentinelFiber();
      expectFault(() -> StackDecodeFacade.advanceStackFrameLocation(probe, snapshot, offset));
      require(untouched(probe), "bad offset advance unsullied");
      expectFault(() -> StackDecodeFacade.getSmallBitmap(probe, snapshot, offset));
      require(untouched(probe), "bad offset small unsullied");
      expectFault(() -> StackDecodeFacade.getInfoTableAddrs(probe, snapshot, offset));
      require(untouched(probe), "bad offset itable unsullied");
      expectFault(() -> StackDecodeFacade.getLargeBitmap(probe, snapshot, offset));
      require(untouched(probe), "bad offset large unsullied");
    }
    for (long off : badLower) {
      final long offset = off;
      expectFault(() -> StackDecodeFacade.getWord(lower, offset));
      expectFault(() -> StackDecodeFacade.getStackClosure(lower, offset));
      Fiber probe = sentinelFiber();
      expectFault(() -> StackDecodeFacade.advanceStackFrameLocation(probe, lower, offset));
      require(untouched(probe), "bad lower offset advance unsullied");
      expectFault(() -> StackDecodeFacade.getLargeBitmap(probe, lower, offset));
      require(untouched(probe), "bad lower offset large unsullied");
    }
  }

  // -------------------------------------------------------- facade == helpers

  private static void facadeEquivalence(StackClone.Snapshot snapshot) throws Exception {
    StackDecodeCursor lower = cursorOf(snapshot, 0);
    StackClone.Segment upperSeg = snapshot.segment(1);
    StackClone.Segment lowerSeg = snapshot.segment(0);
    require(StackDecodeFacade.getStackFields(snapshot)
        == StackDecodeWalk.getStackFields(snapshot), "fields equivalence");
    require(StackDecodeFacade.getStackFields(lower) == StackDecodeWalk.getStackFields(lower),
        "lower fields equivalence");
    require(StackDecodeFacade.getWord(lower, 674) == StackDecodeWalk.getWord(lower, 674)
        && StackDecodeFacade.getWord(lower, 674) == 0x1000L, "word equivalence");
    Object ref = new Object();
    Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    owner.pushInfo(Stop.frame(0, 1));
    push(owner, ApplyFrame.ref(), new long[0], new Object[] {ref});
    StackClone.Snapshot single = StackClone.snapshot(owner);
    require(StackDecodeFacade.getStackClosure(single, 1) == ref
        && StackDecodeWalk.getStackClosure(single, 1) == ref, "closure equivalence");

    Fiber viaFacade = sentinelFiber();
    Fiber viaHelper = sentinelFiber();
    StackDecodeFacade.advanceStackFrameLocation(viaFacade, snapshot, 0);
    StackDecodeWalk.advanceStackFrameLocation(viaHelper, snapshot, 0);
    require(viaFacade.r[0] == viaHelper.r[0] && viaFacade.w[0] == viaHelper.w[0]
        && viaFacade.w[1] == viaHelper.w[1], "advance equivalence");
    StackDecodeFacade.getSmallBitmap(viaFacade, lower, 601);
    StackDecodeSmallBitmap.getSmallBitmap(viaHelper, lower, 601);
    require(viaFacade.w[0] == viaHelper.w[0] && viaFacade.w[1] == viaHelper.w[1],
        "small equivalence");

    Fiber facadeBanks = sentinelFiber();
    Fiber helperBanks = sentinelFiber();
    StackDecodeFacade.getInfoTableAddrs(facadeBanks, snapshot, 0);
    StackDecodeItbl.getInfoTableAddrs(helperBanks, upperSeg, 0);
    require(facadeBanks.r[0] == helperBanks.r[0] && facadeBanks.r[1] == helperBanks.r[1],
        "itable upper equivalence");
    StackDecodeFacade.getInfoTableAddrs(facadeBanks, lower, 601);
    StackDecodeItbl.getInfoTableAddrs(helperBanks, lowerSeg, 601);
    require(facadeBanks.r[0] == helperBanks.r[0] && facadeBanks.r[1] == helperBanks.r[1],
        "itable lower equivalence");
    require(StackDecodeFacade.getStackInfoTableAddr(snapshot)
        == StackDecodeItbl.getStackInfoTableAddr(upperSeg), "STACK equivalence");

    StackDecodeFacade.getLargeBitmap(facadeBanks, snapshot, 0);
    StackDecodeBitmapPool.getLargeBitmap(helperBanks, upperSeg, 0);
    require(facadeBanks.w[0] == helperBanks.w[0], "large size equivalence");
    Addr facadeWords = (Addr) facadeBanks.r[0];
    Addr helperWords = (Addr) helperBanks.r[0];
    require(facadeWords.readInt64OffAt(0) == helperWords.readInt64OffAt(0)
        && facadeWords.readInt64OffAt(8) == helperWords.readInt64OffAt(8),
        "large content equivalence");

    Object facadeNext = StackDecodeFacade.getUnderflowFrameNextChunk(snapshot, 601);
    Object helperNext = StackDecodeWalk.getUnderflowFrameNextChunk(snapshot, 601);
    require(facadeNext instanceof StackDecodeCursor fc && helperNext instanceof StackDecodeCursor hc
        && fc.snapshot() == hc.snapshot() && fc.segmentIndex() == hc.segmentIndex(),
        "underflow equivalence");
  }

  // ------------------------------------------------------------------ helpers

  private static StackDecodeCursor cursorOf(StackClone.Snapshot snapshot, int index) {
    return StackDecodeCursor.at(snapshot, index);
  }

  private static long bitmapWord(int wordSlots, long k) {
    long base = k * 64;
    if (base + 64 <= wordSlots) {
      return -1L;
    }
    if (base >= wordSlots) {
      return 0L;
    }
    return (1L << (wordSlots - base)) - 1;
  }

  private static long[] longs(int count) {
    long[] out = new long[count];
    for (int i = 0; i < count; i++) {
      out[i] = 0x1000L + i;
    }
    return out;
  }

  private static Code code() {
    return new Code() {
      @Override public int run(int label, Fiber fiber) {
        return Abi.RETURN;
      }

      @Override public Info info(int label) {
        throw new UnsupportedOperationException();
      }
    };
  }

  private static void push(Fiber fiber, Info info, long[] words, Object[] refs) {
    require(fiber.reserve(words.length, refs.length + 1), "reserve " + info.name);
    for (long word : words) {
      fiber.pushW(word);
    }
    for (Object ref : refs) {
      fiber.pushR(ref);
    }
    fiber.pushInfo(info);
  }

  private static String fingerprint(Fiber fiber) {
    return fiber.fuel + "/" + fiber.stackDepthWords() + "w/" + fiber.stackDepthRefs() + "r/m"
        + fiber.mask + "/raised" + (fiber.raised != null) + "/" + fiber.stackSummary();
  }

  private static Fiber sentinelFiber() {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    fiber.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      fiber.w[i] = 0x5EED0000L + i;
      fiber.r[i] = "sentinel-r" + i;
    }
    return fiber;
  }

  private static boolean untouched(Fiber fiber) {
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      if (fiber.w[i] != 0x5EED0000L + i || !("sentinel-r" + i).equals(fiber.r[i])) {
        return false;
      }
    }
    return true;
  }

  /**
   * Asserts every bank except the named published ones still holds its sentinel.
   * The flags select which of {@code r[0]}, {@code r[1]}, {@code w[0]}, {@code w[1]}
   * the entry under test may have published.
   */
  private static void checkPublishedBanks(
      Fiber fiber, boolean r0, boolean r1, boolean w0, boolean w1, String label) {
    for (int i = 0; i < Abi.REGISTER_CAPACITY; i++) {
      boolean wPublished = (i == 0 && w0) || (i == 1 && w1);
      boolean rPublished = (i == 0 && r0) || (i == 1 && r1);
      if (!wPublished) {
        require(fiber.w[i] == 0x5EED0000L + i, label + " w" + i);
      }
      if (!rPublished) {
        require(("sentinel-r" + i).equals(fiber.r[i]), label + " r" + i);
      }
    }
  }

  private static void require(boolean condition, String label) {
    checks++;
    if (!condition) {
      throw new AssertionError(label);
    }
  }

  private static void expectFault(Throwing action) throws Exception {
    try {
      action.run();
    } catch (StackClone.CloneFailedException expected) {
      require(expected.getClass() == StackClone.CloneFailedException.class, "exact fault type");
      require(expected.reason() != null, "fault reason present");
      checks++;
      return;
    }
    throw new AssertionError("expected CloneFailedException");
  }

  @FunctionalInterface
  private interface Throwing {
    void run() throws Exception;
  }
}
