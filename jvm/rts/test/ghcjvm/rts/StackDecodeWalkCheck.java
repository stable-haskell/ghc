// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/** Focused behavior check for the immutable virtual stack walker. */
public final class StackDecodeWalkCheck {
  private StackDecodeWalkCheck() {}

  private static int checks;

  public static void main(String[] args) throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    Object payloadRef = new Object();
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic58", 0, 0, 58, 0),
        longs(58), new Object[0]);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic59", 0, 0, 59, 0),
        longs(59), new Object[0]);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic64", 0, 0, 63, 1),
        longs(63), new Object[] {payloadRef});
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "generic65", 0, 0, 64, 1),
        longs(64), new Object[] {payloadRef});
    push(fiber, ApplyFrame.word(), new long[] {0xFEDC_BA98_7654_3210L}, new Object[0]);
    push(fiber, ApplyFrame.ref(), new long[0], new Object[] {payloadRef});
    push(fiber, ApplyFrame.voidFrame(), new long[0], new Object[0]);
    require(MaskFrame.push(fiber, Abi.MASKED_INTERRUPTIBLE), "mask frame push");

    // Force multiple chunks after installing the exact payload descriptors above.
    Object[] many = new Object[600];
    Arrays.fill(many, payloadRef);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-base", 0, 0,
        0, many.length), new long[0], many);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-top", 0, 0,
        0, many.length), new long[0], many);
    StackClone.Snapshot snapshot = StackClone.snapshot(fiber);
    require(snapshot.segmentCount() > 1, "capture contains spilled chunks");
    StackDecodeCursor topCursor = StackDecodeCursor.top(snapshot);
    StackClone.Snapshot foreignSnapshot = simpleSnapshot();
    expectFault(() -> StackDecodeLayout.cursorForChild(topCursor, foreignSnapshot.segment(0)));
    expectFault(() -> StackDecodeLayout.cursorForChild(topCursor, snapshot.segment(topCursor.segmentIndex())));
    expectFault(() -> StackDecodeLayout.cursorForChild(
        StackDecodeCursor.at(snapshot, 0), snapshot.segment(topCursor.segmentIndex())));
    Object poppedTop = fiber.popR();
    require(poppedTop instanceof Info info && info.name.equals("spill-top"), "mutate live owner after capture");

    StackDecodeCursor top = StackDecodeCursor.top(snapshot);
    require(StackDecodeWalk.getStackFields(top) == StackDecodeLayout.chunkWords(top), "Word32 chunk size");
    long topSize = StackDecodeWalk.getStackFields(snapshot);
    require(topSize > 0 && topSize <= 0xffff_ffffL, "top carrier size is zero extended");

    int seen58 = 0;
    int seen59 = 0;
    int seen64 = 0;
    int seen65 = 0;
    int seenApplyWord = 0;
    int seenApplyRef = 0;
    int seenApplyVoid = 0;
    int seenMask = 0;
    boolean sawLowerCursorAdvance = false;
    long midFrameOffset = -1;
    long offset = 0;
    Object carrier = snapshot;
    int bounded = 0;
    while (carrier != null && bounded++ < 100) {
      StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
      long chunkWords = StackDecodeLayout.chunkWords(cursor);
      offset = 0;
      while (offset < chunkWords) {
        StackDecodeLayout.FrameView frame = StackDecodeLayout.frame(cursor, offset);
        final long frameOffset = offset;
        String name = frame.info().name;
        if (name.equals("generic58")) {
          seen58++;
          require(frame.wordCount() + frame.refCount() == 58, "58 payload size");
          StackDecodeSmallBitmap.getSmallBitmap(fiber, cursor, offset);
          require(fiber.w[1] == 58 && fiber.w[0] == ((1L << 58) - 1), "58-slot high-bit bitmap");
          require(StackDecodeWalk.getWord(cursor, offset + 1) == 0x1000L, "exact copied word");
          expectFault(() -> StackDecodeWalk.getStackClosure(cursor, frameOffset + 1));
          expectFault(() -> StackDecodeWalk.getWord(cursor, frameOffset + 1 + frame.wordCount()));
          midFrameOffset = frameOffset + 1;
        } else if (name.equals("generic59")) {
          seen59++;
          require(frame.wordCount() + frame.refCount() == 59, "59 payload size");
          expectFault(() -> StackDecodeSmallBitmap.getSmallBitmap(fiber, cursor, frameOffset));
        } else if (name.equals("generic64")) {
          seen64++;
          long[] bits = frame.bitmapWords();
          require(frame.wordCount() + frame.refCount() == 64 && bits.length == 1
              && bits[0] == Long.MAX_VALUE, "64-slot mixed bitmap boundary");
        } else if (name.equals("generic65")) {
          seen65++;
          long[] bits = frame.bitmapWords();
          require(frame.wordCount() + frame.refCount() == 65 && bits.length == 2
              && bits[0] == -1L && bits[1] == 0L, "65-slot mixed bitmap boundary");
        } else if (name.equals("<underflow>")) {
          require(frame.size() == 2, "underflow size includes cloned-target slot");
          Object lower = StackDecodeWalk.getUnderflowFrameNextChunk(cursor, frameOffset);
          require(lower instanceof StackDecodeCursor, "underflow getter returns cloned cursor");
          require(((StackDecodeCursor) lower).segmentIndex() < cursor.segmentIndex(),
              "underflow target is a lower cloned chunk");
        } else if (frame.info().kind == Abi.STOP) {
          require(frame.size() == 1, "STOP virtual size is one header word");
        } else if (name.equals("<apply/w>")) {
          seenApplyWord++;
          require(StackDecodeWalk.getWord(cursor, offset + 1) == 0xFEDC_BA98_7654_3210L,
              "APPLY word preserves bits");
        } else if (name.equals("<apply/r>")) {
          seenApplyRef++;
          require(StackDecodeWalk.getStackClosure(cursor, offset + 1) == payloadRef,
              "APPLY ref identity");
        } else if (name.equals("<apply/v>")) {
          seenApplyVoid++;
          require(frame.wordCount() == 0 && frame.refCount() == 0, "APPLY VOID has empty payload");
          StackDecodeSmallBitmap.getSmallBitmap(fiber, cursor, offset);
          require(fiber.w[0] == 0 && fiber.w[1] == 0, "empty bitmap");
        } else if (name.equals("<mask>")) {
          seenMask++;
          require(StackDecodeWalk.getWord(cursor, offset + 1) == Abi.MASKED_INTERRUPTIBLE,
              "MASK retains saved word");
        }
        long oldOffset = offset;
        Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
        StackDecodeWalk.advanceStackFrameLocation(result, carrier, offset);
        if (result.r[0] == carrier) {
          require(result.w[0] == oldOffset + frame.size() && result.w[1] == 1,
              "in-chunk advance preserves input token");
          offset = result.w[0];
        } else {
          sawLowerCursorAdvance |= carrier instanceof StackDecodeCursor;
          carrier = result.r[0];
          if (carrier != null) {
            require(result.w[0] == 0 && result.w[1] == 1, "underflow resets lower cursor");
          } else {
            require(result.w[0] == 0 && result.w[1] == 0, "bottom is null zero zero");
          }
          break;
        }
      }
    }
    require(bounded < 100, "walk terminates");
    require(seen58 == 1 && seen59 == 1, "generic small/large boundary frames visited");
    require(seen64 == 1 && seen65 == 1, "generic bitmap 64/65 frames visited");
    require(seenApplyWord == 1 && seenApplyRef == 1 && seenApplyVoid == 1 && seenMask == 1,
        "APPLY and MASK frames visited");
    require(sawLowerCursorAdvance, "lower cursor in-chunk advance preserves input token");
    Fiber result = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    result.r[0] = payloadRef;
    result.w[0] = 0x1234;
    result.w[1] = 0x5678;
    final long invalidOffset = midFrameOffset;
    expectFault(() -> StackDecodeWalk.advanceStackFrameLocation(result, snapshot, invalidOffset));
    require(result.r[0] == payloadRef && result.w[0] == 0x1234 && result.w[1] == 0x5678,
        "failed advance preserves existing result banks");
    expectFault(() -> StackDecodeWalk.advanceStackFrameLocation(result, snapshot, 1));
    expectFault(() -> StackDecodeWalk.getWord(snapshot, -1));
    expectFault(() -> StackDecodeWalk.getWord(snapshot, Long.MAX_VALUE));
    expectFault(() -> StackDecodeWalk.getStackClosure(snapshot, 0));
    expectFault(() -> StackDecodeWalk.getWord(new Object(), 0));
    System.out.println("StackDecodeWalkCheck: " + checks + " checks passed");
  }

  private static long[] longs(int count) {
    long[] out = new long[count];
    for (int i = 0; i < count; i++) out[i] = 0x1000L + i;
    return out;
  }

  private static Code code() {
    return new Code() {
      @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
      @Override public Info info(int label) { throw new UnsupportedOperationException(); }
    };
  }

  private static StackClone.Snapshot simpleSnapshot() throws Exception {
    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 32, true);
    fiber.pushInfo(Stop.frame(0, 1));
    return StackClone.snapshot(fiber);
  }

  private static Object[] refs(int count, Object value) {
    Object[] out = new Object[count];
    Arrays.fill(out, value);
    return out;
  }

  private static void push(Fiber fiber, Info info, long[] words, Object[] refs) {
    require(fiber.reserve(words.length, refs.length + 1), "reserve " + info.name);
    for (long word : words) fiber.pushW(word);
    for (Object ref : refs) fiber.pushR(ref);
    fiber.pushInfo(info);
  }

  private static void expectFault(Throwing action) throws Exception {
    try {
      action.run();
      throw new AssertionError("expected CloneFailedException");
    } catch (StackClone.CloneFailedException expected) {
      checks++;
    }
  }

  private static void require(boolean condition, String label) {
    checks++;
    if (!condition) throw new AssertionError(label);
  }

  @FunctionalInterface
  private interface Throwing {
    void run() throws Exception;
  }
}
