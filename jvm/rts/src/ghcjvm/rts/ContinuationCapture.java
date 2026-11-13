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
 *
 * <p>W11-4: when the matching prompt sits in the active top segment, the
 * capture uses a contiguous flat-slice representation ({@code wsSlice} plus
 * {@code rsSlice}, exactly two allocations) with no per-frame objects. The
 * multi-segment {@code Frame[]} path is retained as the underflow fallback.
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

  private static final long[] EMPTY_WORDS = new long[0];
  private static final Object[] EMPTY_REFS = new Object[0];

  private final Frame[] frames; // null when the flat slice is active; top first otherwise
  private final long[] flatWs; // null unless the flat slice is active; never mutated
  private final Object[] flatRs; // null unless the flat slice is active; never mutated
  private final int words;
  private final int refs; // includes one Info per frame
  private final int outer; // top-first frame index; -1 means no mask change (legacy path)
  private final int flatOuterOff; // word offset inside flatWs; -1 means no mask change (flat path)
  private final int flatCount; // captured frame count when flat
  private final int expectedWsp; // live depths at prepare when flat; -1 otherwise
  private final int expectedRsp; // live depths at prepare when flat; -1 otherwise
  private final int capturedMask;
  private final int abortMask;

  private ContinuationCapture(Frame[] frames, int words, int refs, int outer,
      int capturedMask, int abortMask) {
    this.frames = frames;
    this.flatWs = null;
    this.flatRs = null;
    this.words = words;
    this.refs = refs;
    this.outer = outer;
    this.flatOuterOff = -1;
    this.flatCount = frames.length;
    this.expectedWsp = -1;
    this.expectedRsp = -1;
    this.capturedMask = capturedMask;
    this.abortMask = abortMask;
  }

  private ContinuationCapture(long[] flatWs, Object[] flatRs, int words, int refs,
      int flatCount, int flatOuterOff, int expectedWsp, int expectedRsp,
      int capturedMask, int abortMask) {
    this.frames = null;
    this.flatWs = flatWs;
    this.flatRs = flatRs;
    this.words = words;
    this.refs = refs;
    this.outer = -1;
    this.flatOuterOff = flatOuterOff;
    this.flatCount = flatCount;
    this.expectedWsp = expectedWsp;
    this.expectedRsp = expectedRsp;
    this.capturedMask = capturedMask;
    this.abortMask = abortMask;
  }

  /** True when this capture uses the contiguous flat-slice representation. */
  boolean isFlatSlice() {
    return frames == null;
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
    // W13-0: attempting the first continuation capture ends no-prompts
    // speculation at a global safepoint (idempotent; conservative on
    // later Rejected outcomes, which are rare and never revalidate).
    RtsSwitchPoints.invalidateNoPrompts();
    Fiber.StackView view = f.exportForClone();
    ContinuationCapture flat = tryFlatTopSlice(view, f.mask, tag);
    if (flat != null) {
      return flat;
    }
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
   * Zero-allocation backward validation over the initial top segment. On a
   * match, copies exactly two slices and returns the flat capture. On a
   * well-formed {@link UnderflowFrame} before any match, returns null so the
   * caller falls back to the multi-segment path. Every other invalid shape
   * throws the same {@link Rejected} the slow path would throw.
   */
  private static ContinuationCapture tryFlatTopSlice(
      Fiber.StackView view, int currentMask, PromptTag tag) throws Rejected {
    long[] ws = view.ws;
    Object[] rs = view.rs;
    int w = view.wsp;
    int r = view.rsp;
    if (ws == null || rs == null || w < 0 || w > ws.length || r < 0 || r > rs.length) {
      throw new Rejected("corrupt or cyclic stack segment");
    }
    long totalW = 0;
    long totalR = 0;
    int frameCount = 0;
    int absOuterW = -1;
    int outerSavedMask = -1;
    while (r > 0) {
      if (!(rs[r - 1] instanceof Info info) || info.code == null
          || info.wordSlots < 0 || info.refSlots < 0
          || info.wordSlots > w || info.refSlots >= r
          || info.wordArgs < 0 || info.wordArgs > Abi.REGISTER_CAPACITY
          || info.refArgs < 0 || info.refArgs > Abi.REGISTER_CAPACITY) {
        throw new Rejected("corrupt frame geometry");
      }
      if (info == UnderflowFrame.frame()) {
        if (r != 2 || w != 0 || !(rs[0] instanceof Fiber.SavedSegment)) {
          throw new Rejected("malformed structural underflow");
        }
        return null;
      }
      if (info == PromptFrame.frame()) {
        if (r < 2 || !(rs[r - 2] instanceof PromptTag)) {
          throw new Rejected("malformed prompt tag payload");
        }
        if (rs[r - 2] == tag) {
          int wStart = w;
          int rStart = r;
          int outerOff = absOuterW < 0 ? -1 : absOuterW - wStart;
          long[] wsSlice =
              totalW == 0 ? EMPTY_WORDS : Arrays.copyOfRange(ws, wStart, view.wsp);
          Object[] rsSlice =
              totalR == 0 ? EMPTY_REFS : Arrays.copyOfRange(rs, rStart, view.rsp);
          return new ContinuationCapture(wsSlice, rsSlice, (int) totalW, (int) totalR,
              frameCount, outerOff, view.wsp, view.rsp,
              outerOff < 0 ? -1 : currentMask, outerSavedMask);
        }
      }
      if (info.kind == Abi.STOP || info == ThunkUpdate.frame()
          || info == AtomicallyFrame.frame() || info == CatchRetryFrame.frame()
          || info == CatchStmFrame.frame()) {
        throw new Rejected("capture barrier before matching prompt");
      }
      if (info.kind != Abi.RETURN_POINT) {
        throw new Rejected("non-return frame in continuation");
      }
      int firstR = r - 1 - info.refSlots;
      int firstW = w - info.wordSlots;
      for (int i = firstR; i < r - 1; i++) {
        Object ref = rs[i];
        if (ref instanceof Fiber.SavedSegment || ref instanceof Fiber || ref instanceof Scheduler) {
          throw new Rejected("administrative owner/link in frame payload");
        }
      }
      if (info == MaskFrame.frame()) {
        if (info.wordSlots != 1 || info.refSlots != 0 || !validMask(ws[firstW])) {
          throw new Rejected("malformed mask restore frame");
        }
        absOuterW = firstW; // the last seen mask is the outermost one
        outerSavedMask = (int) ws[firstW];
      }
      if (CatchFrame.isFrame(info)) {
        boolean direct = info == CatchFrame.frame();
        boolean compiled = info == CatchFrame.compiledFrame();
        boolean shapeOk = info.wordSlots == 1 && validMask(ws[firstW])
            && ((direct && info.refSlots == 1 && rs[firstR] instanceof Info)
                || (compiled && info.refSlots == 2 && rs[firstR] != null
                    && rs[firstR + 1] instanceof Info));
        if (!shapeOk) {
          throw new Rejected("malformed catch frame payload");
        }
      }
      totalW += info.wordSlots;
      totalR += 1L + info.refSlots;
      if (totalW > Integer.MAX_VALUE || totalR > Integer.MAX_VALUE) {
        throw new Rejected("captured stack geometry exceeds int range");
      }
      frameCount++;
      w = firstW;
      r = firstR;
    }
    throw new Rejected(w == 0 ? "no matching prompt" : "dangling stack word payload");
  }

  /**
   * Commit only after the capture and its Pap wrapper are fully allocated.
   * No unwind callbacks, mask changes, allocations or dispatcher entries occur.
   * The executing owner must not mutate/yield between prepare and this commit.
   */
  void detach(Fiber f) {
    if (frames == null) {
      detachFlat(f);
      return;
    }
    for (Frame frame : frames) {
      skipLinks(f);
      discard(f, frame.info);
    }
    skipLinks(f);
    discard(f, PromptFrame.frame()); // matching prompt is removed, not copied
  }

  /** Flat-slice detach: zero-allocation header validation, then one bulk drop. */
  private void detachFlat(Fiber f) {
    Fiber.StackView live = f.exportForClone();
    if (live.wsp != expectedWsp || live.rsp != expectedRsp) {
      throw new IllegalStateException("continuation owner changed stack after prepare");
    }
    int liveR = live.rsp;
    int liveW = live.wsp;
    int idx = flatRs.length;
    while (idx > 0) {
      Object headerSlot = flatRs[idx - 1];
      if (!(headerSlot instanceof Info header)) {
        throw new IllegalStateException("continuation owner changed stack after prepare");
      }
      if (liveR <= 0 || live.rs[liveR - 1] != header
          || header.refSlots < 0 || header.wordSlots < 0
          || header.refSlots >= liveR || header.wordSlots > liveW) {
        throw new IllegalStateException("continuation owner changed stack after prepare");
      }
      liveR = liveR - 1 - header.refSlots;
      liveW = liveW - header.wordSlots;
      idx = idx - 1 - header.refSlots;
    }
    if (liveR != expectedRsp - refs || liveW != expectedWsp - words
        || liveR < 2 || live.rs[liveR - 1] != PromptFrame.frame()) {
      throw new IllegalStateException("continuation owner changed stack after prepare");
    }
    // PromptFrame.frame() is 0W, and refSlots + 1 == 2: the matching prompt
    // occupies exactly the two ref slots below the flat slice.
    f.detachTopSlice(expectedWsp, expectedRsp, words, refs + 2);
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
    if (frames == null) {
      if ((long) f.stackDepthWords() + words > Integer.MAX_VALUE
          || (long) f.stackDepthRefs() + refs > Integer.MAX_VALUE) {
        return f.fault("continuation restore geometry exceeds int range");
      }
      int invokerMask = f.mask;
      if (!validMask(invokerMask)) {
        return f.fault("continuation invoker has invalid masking state");
      }
      if (!f.restoreTopSlice(flatWs, flatRs, flatCount, flatOuterOff, invokerMask)) {
        return f.reserveFailed();
      }
      return Abi.CONTINUE;
    }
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
        f.pushW(i == outer && j == 0 ? invokerMask : frame.words[j]);
      }
      for (Object ref : frame.refs) {
        f.pushR(ref);
      }
      f.pushInfo(frame.info);
    }
    return Abi.CONTINUE;
  }

  int frameCount() { return frames == null ? flatCount : frames.length; }
  int wordSlots() { return words; }
  int refSlots() { return refs; }
  boolean adjustsMask() { return frames == null ? flatOuterOff >= 0 : outer >= 0; }
  int maskOnAbort() { return abortMask; }
  int maskOnResume() { return capturedMask; }

  /**
   * Exact saved payload edges for future Main-owned WeakTrace adoption.
   * Providing this walker does not register this class with the semantic heap.
   * Descriptor/code administration follows the existing stack Info contract.
   */
  void forEachSavedReference(Consumer<Object> visit) {
    Objects.requireNonNull(visit, "saved-reference visitor");
    if (frames == null) {
      int r = flatRs.length;
      while (r > 0) {
        Info header = (Info) flatRs[r - 1];
        int firstR = r - 1 - header.refSlots;
        for (int i = firstR; i < r - 1; i++) {
          visit.accept(flatRs[i]);
        }
        r = firstR;
      }
      return;
    }
    for (Frame frame : frames) {
      for (Object ref : frame.refs) {
        visit.accept(ref);
      }
    }
  }
}
