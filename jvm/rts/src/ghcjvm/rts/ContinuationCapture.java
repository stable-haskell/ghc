// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.Objects;
import java.util.function.Consumer;

/**
 * Immutable reusable continuation payload, not an ApStack or a live stack view.
 *
 * <p>Private arrays own copies of only the frames above a matching prompt.
 * Descriptor and guest payload identities are shared; structural segment links
 * are flattened. No owner Fiber, scheduler, live segment, matching prompt or
 * unrelated outer frame is stored. Main must adopt exact saved-reference
 * tracing before this unregistered preparation can become a production value.
 */
public final class ContinuationCapture {
  /** A target guard, not a portable native result for an invalid capture. */
  static final class Rejected extends Exception {
    private static final long serialVersionUID = 1L;

    Rejected(String reason) {
      super(reason);
    }
  }

  /** Arrays are freshly allocated by prepare and never exposed or mutated. */
  private static final class Frame {
    private final Info info;
    private final long[] words;
    private final Object[] refs;

    Frame(Info info, long[] words, Object[] refs) {
      this.info = info;
      this.words = words;
      this.refs = refs;
    }
  }

  private final Frame[] frames; // top first, excluding structural underflows
  private final int words;
  private final int refs; // includes one Info per frame
  private final int outerMask; // top-first frame index; -1 means no mask change
  private final int capturedMask;
  private final int abortMask;

  private ContinuationCapture(Frame[] frames, int words, int refs, int outerMask,
      int capturedMask, int abortMask) {
    this.frames = frames;
    this.words = words;
    this.refs = refs;
    this.outerMask = outerMask;
    this.capturedMask = capturedMask;
    this.abortMask = abortMask;
  }

  static boolean validMask(long mask) {
    return mask == Abi.UNMASKED || mask == Abi.MASKED_INTERRUPTIBLE
        || mask == Abi.MASKED_UNINTERRUPTIBLE;
  }

  /** Owner-local read/copy phase; every rejection leaves the live stack alone. */
  static ContinuationCapture prepare(Fiber f, PromptTag tag) throws Rejected {
    Objects.requireNonNull(f, "capture fiber");
    if (tag == null || !validMask(f.mask)) {
      throw new Rejected("invalid tag or masking state");
    }
    Fiber.StackView view = f.exportForClone();
    long[] ws = view.ws;
    Object[] rs = view.rs;
    int w = view.wsp;
    int r = view.rsp;
    ArrayList<Frame> found = new ArrayList<>();
    IdentityHashMap<Object[], Boolean> seen = new IdentityHashMap<>();
    long totalW = 0;
    long totalR = 0;
    int outer = -1;
    int outerSavedMask = -1;
    for (;;) {
      if (ws == null || rs == null || w < 0 || w > ws.length || r < 0 || r > rs.length
          || seen.put(rs, Boolean.TRUE) != null) {
        throw new Rejected("corrupt or cyclic stack segment");
      }
      while (r > 0) {
        if (!(rs[r - 1] instanceof Info info) || info.code == null
            || info.wordSlots < 0 || info.refSlots < 0
            || info.wordSlots > w || info.refSlots >= r
            || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
            || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
          throw new Rejected("corrupt frame geometry");
        }
        if (info == UnderflowFrame.frame()) {
          if (r != 2 || w != 0 || !(rs[0] instanceof Fiber.SavedSegment saved)) {
            throw new Rejected("malformed structural underflow");
          }
          // Read the next live segment only during this call. Neither its
          // arrays nor the SavedSegment become part of the captured payload.
          ws = saved.ws;
          rs = saved.rs;
          w = saved.wsp;
          r = saved.rsp;
          break;
        }
        if (info == PromptFrame.frame()) {
          if (!(rs[r - 2] instanceof PromptTag)) {
            throw new Rejected("malformed prompt tag payload");
          }
          if (rs[r - 2] == tag) {
            return new ContinuationCapture(found.toArray(Frame[]::new), (int) totalW,
                (int) totalR, outer, outer < 0 ? -1 : f.mask, outerSavedMask);
          }
        }
        if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
            || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
            || info == CatchStmFrame.frame()) {
          throw new Rejected("capture barrier before matching prompt");
        }
        // CatchStmFrame is a RETURN_POINT with 3REF; its exact identity above
        // is the CATCH_STM barrier (pinned Continuation.c:95-102). Names are
        // not semantic frame identities. Unknown non-return kinds fail closed.
        if (info.kind != Abi.RETURN_POINT) {
          throw new Rejected("non-return frame in continuation");
        }
        int firstR = r - 1 - info.refSlots;
        int firstW = w - info.wordSlots;
        long[] frameW = Arrays.copyOfRange(ws, firstW, w);
        Object[] frameR = Arrays.copyOfRange(rs, firstR, r - 1);
        for (Object ref : frameR) {
          if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
            throw new Rejected("administrative owner/link in frame payload");
          }
        }
        if (info == MaskFrame.frame()) {
          if (frameW.length != 1 || frameR.length != 0 || !validMask(frameW[0])) {
            throw new Rejected("malformed mask restore frame");
          }
          outer = found.size(); // the last seen mask is the outermost one
          outerSavedMask = (int) frameW[0];
        }
        if (CatchFrame.isFrame(info)) {
          // Exact catch geometry only: direct is 1W1REF with an Info
          // handler, compiled is 1W2REF with a closure under a trampoline
          // Info. The saved word is capture-time storage (retry propagation
          // reads it) — it is NEVER rebased as a MaskFrame: the outer mask
          // bookkeeping above is untouched, so a captured catch keeps
          // adjustsMask() false and restore preserves the word verbatim.
          boolean direct = info == CatchFrame.frame();
          boolean compiled = info == CatchFrame.compiledFrame();
          boolean shapeOk = frameW.length == 1 && validMask(frameW[0])
              && ((direct && frameR.length == 1 && frameR[0] instanceof Info)
                  || (compiled && frameR.length == 2 && frameR[0] != null
                      && frameR[1] instanceof Info));
          if (!shapeOk) {
            throw new Rejected("malformed catch frame payload");
          }
        }
        totalW += frameW.length;
        totalR += 1L + frameR.length;
        if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
          throw new Rejected("captured stack geometry exceeds int range");
        }
        found.add(new Frame(info, frameW, frameR));
        w = firstW;
        r = firstR;
      }
      if (r == 0) {
        throw new Rejected(w == 0 ? "no matching prompt" : "dangling stack word payload");
      }
    }
  }

  /**
   * Commit only after the capture and its Pap wrapper are fully allocated.
   * No unwind callbacks, mask changes, allocations or dispatcher entries occur.
   * The executing owner must not mutate/yield between prepare and this commit.
   */
  void detach(Fiber f) {
    for (Frame frame : frames) {
      skipLinks(f);
      discard(f, frame.info);
    }
    skipLinks(f);
    discard(f, PromptFrame.frame()); // matching prompt is removed, not copied
  }

  private static void skipLinks(Fiber f) {
    while (f.topInfo() == UnderflowFrame.frame()) {
      f.popR();
      Fiber.SavedSegment previous = (Fiber.SavedSegment) f.popR();
      f.restoreSegment(previous);
    }
  }

  private static void discard(Fiber f, Info expected) {
    if (f.topInfo() != expected) {
      throw new IllegalStateException("continuation owner changed stack after prepare");
    }
    f.popR();
    for (int i = 0; i < expected.wordSlots; i++) {
      f.popW();
    }
    for (int i = 0; i < expected.refSlots; i++) {
      f.popR();
    }
  }

  /** Reserve the entire geometry once; no captured frame is installed on failure. */
  int restore(Fiber f) {
    if ((long) f.stackDepthWords() + words > Integer.MAX_VALUE
        || (long) f.stackDepthRefs() + refs > Integer.MAX_VALUE) {
      return f.fault("continuation restore geometry exceeds int range");
    }
    int invokerMask = f.mask;
    if (!validMask(invokerMask)) {
      return f.fault("continuation invoker has invalid masking state");
    }
    if (!f.reserve(words, refs)) {
      return f.reserveFailed();
    }
    for (int i = frames.length - 1; i >= 0; i--) {
      Frame frame = frames[i];
      for (int j = 0; j < frame.words.length; j++) {
        f.pushW(i == outerMask && j == 0 ? invokerMask : frame.words[j]);
      }
      for (Object ref : frame.refs) {
        f.pushR(ref);
      }
      f.pushInfo(frame.info);
    }
    return Abi.CONTINUE;
  }

  int frameCount() { return frames.length; }
  int wordSlots() { return words; }
  int refSlots() { return refs; }
  boolean adjustsMask() { return outerMask >= 0; }
  int maskOnAbort() { return abortMask; }
  int maskOnResume() { return capturedMask; }

  /**
   * Exact saved payload edges for future Main-owned WeakTrace adoption.
   * Providing this walker does not register this class with the semantic heap.
   * Descriptor/code administration follows the existing stack Info contract.
   */
  void forEachSavedReference(Consumer<Object> visit) {
    Objects.requireNonNull(visit, "saved-reference visitor");
    for (Frame frame : frames) {
      for (Object ref : frame.refs) {
        visit.accept(ref);
      }
    }
  }
}
