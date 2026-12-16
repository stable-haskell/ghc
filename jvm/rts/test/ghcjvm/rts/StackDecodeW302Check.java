// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Wave 302 regression check: native fixed-offset field reads through the
 * stack-decode facade (Haskell {@code GHC.Internal.Stack.Decode} passes
 * DerivedConstants offsets untranslated), plus snapshot-ring period carry.
 *
 * <p>Native payload offsets from frame start (header word 0, pinned
 * DerivedConstants.h): CATCH handler at 1, CATCH_STM code at 1 / handler
 * at 2, ATOMICALLY code at 1, UPDATE updatee at 1, ANN ann at 1. Before
 * this fix the words-then-refs virtual lane made the catch handler read
 * fault ("word lane requested as closure") because the saved-mask word
 * occupies virtual offset 1, and the STM code reads returned the parent
 * transaction slot.
 */
public final class StackDecodeW302Check {
  private StackDecodeW302Check() {}

  private static int checks;

  public static void main(String[] args) throws Exception {
    Object ann = new Object();
    Object updatee = new Object();
    Object parent = new Object();
    Object action = new Object();
    Object stmHandler = new Object();
    Object compiledHandler = new Object();
    Info handlerInfo = Info.block(code(), 0, Abi.FUNCTION, "<handler>", 0, 1, 0, 0);
    Info trampoline = Info.block(code(), 0, Abi.FUNCTION, "<trampoline>", 0, 2, 0, 0);

    Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    fiber.pushInfo(Stop.frame(0, 1));
    push(fiber, ThunkUpdate.frame(), new long[0], new Object[] {updatee});
    require(CatchFrame.push(fiber, handlerInfo, Abi.UNMASKED), "catch direct push");
    require(CatchFrame.pushCompiled(fiber, trampoline, compiledHandler, Abi.UNMASKED),
        "catch compiled push");
    push(fiber, CatchStmFrame.frame(), new long[0],
        new Object[] {parent, action, stmHandler});
    push(fiber, AtomicallyFrame.frame(), new long[0], new Object[] {parent, action});
    require(AnnotateStackFrame.push(fiber, ann, 1, 1), "ann site push");
    require(MaskFrame.push(fiber, Abi.MASKED_INTERRUPTIBLE), "mask push");
    Object[] many = new Object[600];
    Arrays.fill(many, ann);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-base", 0, 0, 0, 600),
        new long[0], many);
    push(fiber, Info.block(code(), 0, Abi.RETURN_POINT, "spill-top", 0, 0, 0, 600),
        new long[0], many);
    StackClone.Snapshot snapshot = StackClone.snapshot(fiber);
    require(snapshot.segmentCount() > 1, "multi-chunk capture");

    Fiber result = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    Object carrier = snapshot;
    boolean sawCatch = false;
    boolean sawCompiled = false;
    boolean sawStm = false;
    boolean sawAtomically = false;
    boolean sawAnn = false;
    int guard = 0;
    while (carrier != null && guard++ < 50) {
      StackDecodeCursor cursor = StackDecodeCursor.resolve(carrier);
      long chunkWords = StackDecodeFacade.getStackFields(carrier);
      long offset = 0;
      while (offset < chunkWords) {
        long start = offset;
        StackDecodeFacade.getInfoTableAddrs(result, carrier, start);
        int tag = (int) ((Addr) result.r[0]).readInt32OffAt(8);
        switch (tag) {
          case StackDecodeItbl.TAG_ANN_FRAME -> {
            sawAnn = true;
            require(StackDecodeFacade.getStackClosure(carrier, start + 1) == ann,
                "ANN annotation at native offset 1");
          }
          case StackDecodeItbl.TAG_CATCH_FRAME -> {
            StackClone.Frame fr = StackDecodeLayout.frameRefAt(cursor, start);
            boolean compiled = fr.info() == CatchFrame.compiledFrame();
            Object expectNative = compiled ? compiledHandler : handlerInfo;
            require(StackDecodeFacade.getStackClosure(carrier, start + 1) == expectNative,
                "CATCH handler at native offset 1");
            if (compiled) {
              sawCompiled = true;
            } else {
              sawCatch = true;
              require(StackDecodeFacade.getWord(carrier, start + 1) == Abi.UNMASKED,
                  "CATCH saved-mask word at virtual offset 1");
              require(StackDecodeFacade.getStackClosure(carrier, start + 2) == handlerInfo,
                  "CATCH handler at virtual offset 2");
            }
          }
          case StackDecodeItbl.TAG_CATCH_STM_FRAME -> {
            sawStm = true;
            require(StackDecodeFacade.getStackClosure(carrier, start + 1) == action,
                "CATCH_STM code at native offset 1");
            require(StackDecodeFacade.getStackClosure(carrier, start + 2) == stmHandler,
                "CATCH_STM handler at native offset 2");
          }
          case StackDecodeItbl.TAG_ATOMICALLY_FRAME -> {
            sawAtomically = true;
            require(StackDecodeFacade.getStackClosure(carrier, start + 1) == action,
                "ATOMICALLY code at native offset 1");
          }
          case StackDecodeItbl.TAG_UPDATE_FRAME ->
            require(StackDecodeFacade.getStackClosure(carrier, start + 1) == updatee,
                "UPDATE updatee at native offset 1");
          default -> { }
        }
        Fiber adv = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        StackDecodeFacade.advanceStackFrameLocation(adv, carrier, start);
        if (adv.r[0] == carrier) {
          require(adv.w[0] > start && adv.w[1] == 1, "in-chunk advance");
          offset = adv.w[0];
        } else {
          carrier = adv.r[0];
          if (carrier == null) {
            require(adv.w[0] == 0 && adv.w[1] == 0, "bottom is null zero zero");
          } else {
            require(adv.w[0] == 0 && adv.w[1] == 1, "underflow resets to lower chunk");
          }
          break;
        }
      }
    }
    require(guard < 50, "walk terminates");
    require(sawCatch && sawCompiled && sawStm && sawAtomically && sawAnn,
        "all special frames visited");

    // Negative legs: wrong lane / out of range / bad carrier fail closed.
    expectFault(() -> StackDecodeFacade.getStackClosure(snapshot, -1));
    expectFault(() -> StackDecodeFacade.getStackClosure(new Object(), 0));
    expectFault(() -> StackDecodeFacade.getWord(snapshot, Long.MAX_VALUE));
    expectFault(() -> StackDecodeFacade.getUnderflowFrameNextChunk(
        StackDecodeCursor.top(snapshot), 0));

    // Snapshot ring: period remainder must carry across a capture.
    Fiber dbg = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    dbg.pushInfo(Stop.frame(0, 1));
    DebugStackSnapshot.Ring ring = new DebugStackSnapshot.Ring(4, 64);
    require(ring.maybeCapture(dbg, 1L, 63) == null, "ring below period");
    require(ring.maybeCapture(dbg, 2L, 2) != null, "ring crosses period");
    require(ring.maybeCapture(dbg, 3L, 63) != null, "ring remainder carried");
    require(ring.size() == 2, "ring holds both checkpoints");

    System.out.println("StackDecodeW302Check: " + checks + " checks passed");
  }

  private static Code code() {
    return new Code() {
      @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
      @Override public Info info(int label) { throw new UnsupportedOperationException(); }
    };
  }

  private static void push(Fiber fiber, Info info, long[] words, Object[] refs) {
    require(fiber.reserve(words.length, refs.length + 1), "reserve " + info.name);
    for (long w : words) {
      fiber.pushW(w);
    }
    for (Object r : refs) {
      fiber.pushR(r);
    }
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
    if (!condition) {
      throw new AssertionError(label);
    }
  }

  @FunctionalInterface
  private interface Throwing {
    void run() throws Exception;
  }
}
