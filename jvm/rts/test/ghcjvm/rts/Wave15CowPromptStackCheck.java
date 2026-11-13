// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 15-3: copy-on-write prompt-segmented stacks over the Wave 11-4 flat
 * slice {@link ContinuationCapture}.
 *
 * <p>Covers the linear one-shot {@code prompt#}/{@code control0#} fast path
 * ({@code eff/FS} and {@code eff/VS} state-passing structure), multi-shot
 * {@code eff/Nondet}-style reuse with pristine-copy semantics, nested
 * prompts in both capture directions, {@code CatchFrame}/{@code MaskFrame}
 * payloads plus the {@code ThunkUpdate} capture barrier under
 * {@link WeakTrace}, the carrier-local slice pool lifecycle (including loud
 * use-after-recycle), the legacy multi-segment fallback, the O(1)
 * {@link StackCapture} sub-segment view, and a warm {@code eff/VS}-style
 * benchmark reporting ns/op and bytes/op.
 */
public final class Wave15CowPromptStackCheck {
  private Wave15CowPromptStackCheck() {}

  private static int checks;

  private static void check(String why, boolean ok) {
    if (!ok) {
      throw new AssertionError(why);
    }
    checks++;
  }

  private record Box(long value) {}

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(10_000, limit, true);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    check("test frame geometry " + info.name, info.wordSlots == words.length
        && info.refSlots == refs.length);
    check("test reserve " + info.name, f.reserve(words.length, refs.length + 1));
    for (long word : words) {
      f.pushW(word);
    }
    for (Object ref : refs) {
      f.pushR(ref);
    }
    f.pushInfo(info);
  }

  private static void prompt(Fiber f, PromptTag tag) {
    push(f, PromptFrame.frame(), new long[0], (Object) tag);
  }

  private static ContinuationCapture capture(Fiber f, PromptTag tag) {
    try {
      ContinuationCapture cap = ContinuationCapture.prepare(f, tag);
      cap.detach(f);
      return cap;
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("capture rejected: " + rejected.getMessage(), rejected);
    }
  }

  private static List<StackClone.Frame> stack(Fiber f) {
    try {
      return StackClone.snapshot(f, 20_000).framesTopFirst();
    } catch (StackClone.CloneFailedException failed) {
      throw new AssertionError(failed);
    }
  }

  /** Probe-only raw frame; copying/removing it must not run any callbacks. */
  private static final class Canary extends Code {
    private final Info frame;

    Canary(int wordArgs, int refArgs, int wordSlots, int refSlots) {
      frame = Info.block(this, 0, Abi.RETURN_POINT, "w15-cow-canary",
          wordArgs, refArgs, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("canary entered");
    }

    @Override public Info info(int label) {
      return frame;
    }
  }

  // ------------------------------------------------------------------
  // Linear one-shot eff/FS + eff/VS state loop through control0/resume.
  // ------------------------------------------------------------------

  /** Suffix below the prompt: threads the incoming word state forward by one. */
  private static final class Succ extends Code {
    private final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "w15-succ", 1, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      long state = f.w[0];
      f.r[0] = new Box(state + 1);
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return frame;
    }
  }

  private static final class Store extends Code {
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "w15-store", 0, 1, 2, 0, 0);
    private Pap continuation;
    private int calls;

    @Override public int run(int label, Fiber f) {
      check("handler gets a two-formal captured function", f.r[0] instanceof Pap pap
          && pap.arityLeft == 2 && pap.refCount() == 1
          && pap.refAt(0) instanceof ContinuationCapture);
      continuation = (Pap) f.r[0];
      calls++;
      f.r[0] = new Box(-1);
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class Abort extends Code {
    private final PromptTag tag;
    private final Info handler;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "w15-abort", 0, 0, 0, 0);

    Abort(PromptTag tag, Info handler) {
      this.tag = tag;
      this.handler = handler;
    }

    @Override public int run(int label, Fiber f) {
      return ContinuationOps.control0(f, tag, handler);
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static final class StateAction extends Code {
    private final long state;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "w15-state-action", 0, 0, 1, 0, 0);

    StateAction(long state) {
      this.state = state;
    }

    @Override public int run(int label, Fiber f) {
      f.clearResultBank();
      f.w[0] = state;
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  /** Invoke through the existing generic REF-then-VOID Pap application path. */
  private static final class Invoke extends Code {
    private final Pap continuation;
    private final Object action;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "w15-invoke", 0, 0, 0, 0);

    Invoke(Pap continuation, Object action) {
      this.continuation = continuation;
      this.action = action;
    }

    @Override public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(ApplyFrame.voidFrame());
      return Apply.applyRef(f, continuation, action);
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static void linearOneShotStateLoop() {
    PromptTag tag = PromptTag.fresh();
    Succ suffix = new Succ();
    Store handler = new Store();
    Abort abort = new Abort(tag, handler.entry);
    long state = 0;
    int transitions = 1_000;
    for (int i = 0; i < transitions; i++) {
      Fiber f = new Fiber(10_000, 128, true);
      f.pushInfo(Stop.frame(0, 1));
      f.next = abort.entry;
      prompt(f, tag);
      push(f, suffix.frame, new long[0]);
      int captureStatus = Dispatcher.run(f);
      check("transition " + i + " captures to handler status=" + captureStatus
          + " fault=" + f.faultMessage(), captureStatus == Abi.DONE
          && handler.calls == i + 1);
      Pap k = handler.continuation;
      check("transition " + i + " continuation wraps a capture",
          k != null && k.refAt(0) instanceof ContinuationCapture cap
              && cap.isFlatSlice() && cap.isPureFramesOnly() && cap.isLinearUnconsumed());
      ContinuationCapture cap = (ContinuationCapture) k.refAt(0);
      Fiber g = new Fiber(10_000, 128, true);
      g.pushInfo(Stop.frame(0, 1));
      g.next = new Invoke(k, new StateAction(state).entry).entry;
      check("transition " + i + " resumes to DONE", Dispatcher.run(g) == Abi.DONE
          && g.r[0] instanceof Box);
      state = ((Box) g.r[0]).value();
      check("transition " + i + " threads state", state == i + 1);
      check("transition " + i + " consumed linearly", !cap.isLinearUnconsumed());
    }
    check("state loop threads 1000 transitions", state == transitions);
  }

  // ------------------------------------------------------------------
  // Multi-shot nondeterminism: branch 1 mutates, branch 2 sees pristine.
  // ------------------------------------------------------------------

  private static void multiShotNondet() {
    PromptTag tag = PromptTag.fresh();
    Object payload = new Box(11);
    Canary frame = new Canary(0, 0, 1, 1);
    Fiber f = fiber(128);
    prompt(f, tag);
    push(f, frame.frame, new long[] {41}, payload);
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("nondet capture is flat and pure", cap.isFlatSlice() && cap.isPureFramesOnly());
    cap.detach(f);

    // Branch 1 (linear winner): restore, then mutate the resumed stack by
    // pushing and popping a scratch frame with a sentinel payload.
    Fiber first = fiber(128);
    check("branch 1 linear restore", cap.restore(first) == Abi.CONTINUE);
    check("branch 1 claimed linear", !cap.isLinearUnconsumed());
    Canary scratch = new Canary(0, 0, 1, 1);
    Object sentinel = new Box(999);
    push(first, scratch.frame, new long[] {7}, sentinel);
    check("branch 1 scratch on top", first.topInfo() == scratch.frame);
    first.popR();
    first.popR();
    first.popW();
    check("branch 1 scratch popped", first.topInfo() == frame.frame);

    // Branch 2 (copy-on-write loser): must see the pristine captured state.
    Fiber second = fiber(128);
    check("branch 2 multi-shot restore", cap.restore(second) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(second);
    check("branch 2 pristine frame count", frames.size() == 2
        && frames.get(0).info() == frame.frame);
    check("branch 2 pristine words", frames.get(0).words()[0] == 41);
    check("branch 2 pristine refs", frames.get(0).refs()[0] == payload);

    // Branch 3: the retained backing is bit-identical after both resumptions.
    Fiber third = fiber(128);
    check("branch 3 multi-shot restore", cap.restore(third) == Abi.CONTINUE);
    List<StackClone.Frame> again = stack(third);
    check("branch 3 backing intact", again.size() == 2
        && again.get(0).info() == frame.frame
        && again.get(0).words()[0] == 41 && again.get(0).refs()[0] == payload);

    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    check("multi-shot capture still traces its payload",
        edges.size() == 1 && edges.get(0) == payload);
  }

  // ------------------------------------------------------------------
  // Nested prompts in both capture directions.
  // ------------------------------------------------------------------

  private static void nestedPrompts() {
    PromptTag outer = PromptTag.fresh();
    PromptTag inner = PromptTag.fresh();
    Canary a = new Canary(0, 0, 1, 1);
    Canary b = new Canary(0, 0, 2, 2);
    Object pa = new Box(1);
    Object pb1 = new Box(2);
    Object pb2 = new Box(3);

    // Inner-only capture, then outer capture after the inner detach.
    Fiber f = fiber(256);
    prompt(f, outer);
    push(f, a.frame, new long[] {10}, pa);
    prompt(f, inner);
    push(f, b.frame, new long[] {20, 21}, pb1, pb2);
    ContinuationCapture across;
    try {
      across = ContinuationCapture.prepare(f, inner);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("inner capture is flat and pure", across.isFlatSlice() && across.isPureFramesOnly());
    check("inner frame count", across.frameCount() == 1
        && across.wordSlots() == 2 && across.refSlots() == 3);
    across.detach(f);
    check("inner detach removes slice plus inner prompt",
        f.stackDepthWords() == 1 && f.stackDepthRefs() == 5);
    ContinuationCapture rest;
    try {
      rest = ContinuationCapture.prepare(f, outer);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("outer remainder is one frame", rest.frameCount() == 1
        && rest.wordSlots() == 1 && rest.refSlots() == 2);
    rest.detach(f);
    check("outer detach leaves stop", f.stackDepthWords() == 0 && f.stackDepthRefs() == 1);

    // Wide capture across the inner prompt without detaching first.
    Fiber wide = fiber(256);
    prompt(wide, outer);
    push(wide, a.frame, new long[] {10}, pa);
    prompt(wide, inner);
    push(wide, b.frame, new long[] {20, 21}, pb1, pb2);
    ContinuationCapture wideCap = capture(wide, outer);
    check("wide capture is flat and pure", wideCap.isFlatSlice() && wideCap.isPureFramesOnly());
    check("wide frame count", wideCap.frameCount() == 3);
    check("wide word extent", wideCap.wordSlots() == 3);
    check("wide ref extent", wideCap.refSlots() == 7);
    ArrayList<Object> edges = new ArrayList<>();
    wideCap.forEachSavedReference(edges::add);
    check("wide visit keeps inner tag exactly once",
        edges.size() == 4 && edges.get(0) == pb1 && edges.get(1) == pb2
            && edges.get(2) == inner && edges.get(3) == pa);
    Fiber g = fiber(256);
    check("wide restore", wideCap.restore(g) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(g);
    check("wide restore order", frames.size() == 4
        && frames.get(0).info() == b.frame
        && frames.get(1).info() == PromptFrame.frame()
        && frames.get(2).info() == a.frame);
    check("wide restore keeps inner tag", frames.get(1).refs()[0] == inner);
  }

  // ------------------------------------------------------------------
  // Catch/Mask payloads, the ThunkUpdate barrier, and WeakTrace liveness.
  // ------------------------------------------------------------------

  private static void thunkUpdateIsBarrier() {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(64);
    prompt(f, tag);
    check("update fixture reserve", f.reserve(0, 2));
    f.pushR(new Object());
    f.pushInfo(ThunkUpdate.frame());
    try {
      ContinuationCapture.prepare(f, tag);
      throw new AssertionError("ThunkUpdate inside the slice must be rejected");
    } catch (ContinuationCapture.Rejected rejected) {
      check("thunkupdate barrier", rejected.getMessage() != null
          && rejected.getMessage().contains("barrier"));
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("Wave15CowPromptStackCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  /**
   * Field-free frames for the traced slice: {@link WeakTrace} fail-closes on
   * a {@code Code} capture holding a live guest reference, so traced fixtures
   * must not use the instance-field {@link Canary} probes (which stay valid
   * everywhere a trace never walks).
   */
  private static final class TraceTop extends Code {
    private static final TraceTop CODE = new TraceTop();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT,
        "w15-trace-top", 0, 0, 1, 1);

    @Override public int run(int label, Fiber f) {
      return f.fault("trace top entered");
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static final class TraceHandler extends Code {
    private static final TraceHandler CODE = new TraceHandler();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT,
        "w15-trace-handler", 0, 0, 0, 0);

    @Override public int run(int label, Fiber f) {
      return f.fault("trace handler entered");
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static void catchMaskSliceAndWeakTrace() throws Exception {
    PromptTag tag = PromptTag.fresh();
    String kept = "w15-cow-kept";
    Con topPayload = box(kept);
    Fiber f = fiber(128);
    prompt(f, tag);
    check("catch push", CatchFrame.push(f, TraceHandler.FRAME, Abi.UNMASKED));
    check("mask push", MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE));
    push(f, TraceTop.FRAME, new long[] {5}, topPayload);
    ContinuationCapture cap = capture(f, tag);
    check("catch/mask capture is flat and pure",
        cap.isFlatSlice() && cap.isPureFramesOnly());
    check("catch/mask extents", cap.frameCount() == 3
        && cap.wordSlots() == 3 && cap.refSlots() == 5);
    check("catch/mask adjusts via outer mask",
        cap.adjustsMask() && cap.maskOnAbort() == Abi.MASKED_INTERRUPTIBLE
            && cap.maskOnResume() == Abi.UNMASKED);
    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    check("catch/mask visit keeps payload then handler Info",
        edges.size() == 2 && edges.get(0) == topPayload
            && edges.get(1) == TraceHandler.FRAME);

    Fiber parked = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    parked.pushInfo(Stop.frame(0, 1));
    parked.next = ReEnter.frame();
    MVar gate = new MVar();
    int st = gate.take(parked);
    check("weak-trace park setup", st == Abi.BLOCK && parked.state == FiberState.BLOCKED);
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked)
        .statics(List.of(cap, kept))
        .build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("weak trace passes over a pure slice with catch/mask",
        !pass.aborted && pass.markedCount > 0);

    // The restored slice still runs through the real catch/mask frames.
    Fiber g = fiber(128);
    g.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("catch/mask restore", cap.restore(g) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(g);
    check("catch/mask restore order", frames.size() == 4
        && frames.get(0).info() == TraceTop.FRAME
        && frames.get(1).info() == MaskFrame.frame()
        && frames.get(2).info() == CatchFrame.frame());
    check("catch/mask outsider mask patched",
        frames.get(1).words()[0] == Abi.MASKED_UNINTERRUPTIBLE);
  }

  // ------------------------------------------------------------------
  // O(1) StackCapture sub-segment extents.
  // ------------------------------------------------------------------

  private static void promptSubSegments() {
    PromptTag outer = PromptTag.fresh();
    PromptTag inner = PromptTag.fresh();
    Canary a = new Canary(0, 0, 1, 1);
    Canary b = new Canary(0, 0, 2, 2);
    Object pa = new Box(1);
    Object pb1 = new Box(2);
    Object pb2 = new Box(3);
    Fiber f = fiber(256);
    prompt(f, outer);
    push(f, a.frame, new long[] {10}, pa);
    prompt(f, inner);
    push(f, b.frame, new long[] {20, 21}, pb1, pb2);

    StackCapture.Segment aboveInner = StackCapture.topSegmentAbove(f, inner);
    check("inner sub-segment extents",
        aboveInner.words() == 2 && aboveInner.refs() == 3 && aboveInner.frames() == 1);
    StackCapture.Segment aboveOuter = StackCapture.topSegmentAbove(f, outer);
    check("outer sub-segment extents",
        aboveOuter.words() == 3 && aboveOuter.refs() == 7 && aboveOuter.frames() == 3);
    ContinuationCapture innerCap;
    ContinuationCapture outerCap;
    try {
      innerCap = ContinuationCapture.prepare(f, inner);
      outerCap = ContinuationCapture.prepare(f, outer);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("sub-segment predicts inner capture",
        innerCap.wordSlots() == aboveInner.words() && innerCap.refSlots() == aboveInner.refs()
            && innerCap.frameCount() == aboveInner.frames());
    check("sub-segment predicts outer capture",
        outerCap.wordSlots() == aboveOuter.words() && outerCap.refSlots() == aboveOuter.refs()
            && outerCap.frameCount() == aboveOuter.frames());
    String summary = StackCapture.formatSegment(f, inner);
    check("sub-segment summary", summary.equals("Segment(words=2, refs=3, frames=1)"));

    try {
      StackCapture.topSegmentAbove(f, PromptTag.fresh());
      throw new AssertionError("missing prompt must be refused");
    } catch (IllegalArgumentException expected) {
      check("missing prompt refused", true);
    }
    Fiber barriered = fiber(64);
    prompt(barriered, outer);
    check("barrier fixture reserve", barriered.reserve(0, 2));
    barriered.pushR(new Object());
    barriered.pushInfo(ThunkUpdate.frame());
    try {
      StackCapture.topSegmentAbove(barriered, outer);
      throw new AssertionError("barrier must be refused");
    } catch (IllegalArgumentException expected) {
      check("barrier refused", true);
    }
  }

  // ------------------------------------------------------------------
  // Slice pool lifecycle: linear recycle, reuse, loud use-after-recycle.
  // ------------------------------------------------------------------

  private static void slicePoolLifecycle() {
    ContinuationCapture.clearSlicePoolForTest();
    PromptTag tag = PromptTag.fresh();
    Canary frame = new Canary(0, 0, 1, 2);
    Object a = new Box(1);
    Object b = new Box(2);

    Fiber f = fiber(128);
    prompt(f, tag);
    push(f, frame.frame, new long[] {7}, a, b);
    ContinuationCapture cap = capture(f, tag);
    check("pool fixture is flat and pure", cap.isFlatSlice() && cap.isPureFramesOnly());
    check("unconsumed capture is not recyclable", !cap.tryRecycle() && !cap.isRecycled());

    Fiber g = fiber(128);
    check("linear restore", cap.restore(g) == Abi.CONTINUE);
    check("recycle after linear resume", cap.tryRecycle() && cap.isRecycled());
    check("recycle is one-shot", !cap.tryRecycle());
    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    check("recycled capture visits nothing", edges.isEmpty());
    Fiber h = fiber(128);
    check("restore after recycle faults",
        cap.restore(h) == Abi.FAULT && h.faultMessage() != null);

    long hitsBefore = ContinuationCapture.slicePoolHits();
    long missesBefore = ContinuationCapture.slicePoolMisses();
    Fiber f2 = fiber(128);
    prompt(f2, tag);
    push(f2, frame.frame, new long[] {8}, a, b);
    ContinuationCapture cap2 = capture(f2, tag);
    check("pooled buffers reused on exact-size hit",
        ContinuationCapture.slicePoolHits() - hitsBefore == 2
            && ContinuationCapture.slicePoolMisses() == missesBefore);
    check("reused capture starts unconsumed",
        cap2.isLinearUnconsumed() && cap2.isPureFramesOnly() && !cap2.isRecycled());
    Fiber g2 = fiber(128);
    check("reused capture restores linearly", cap2.restore(g2) == Abi.CONTINUE
        && !cap2.isLinearUnconsumed());
    List<StackClone.Frame> frames = stack(g2);
    check("reused capture payload intact", frames.size() == 2
        && frames.get(0).words()[0] == 8
        && frames.get(0).refs()[0] == a && frames.get(0).refs()[1] == b);

    // Empty slices recycle trivially (nothing pooled) and still fault after.
    Fiber e = fiber(64);
    prompt(e, tag);
    ContinuationCapture empty = capture(e, tag);
    check("empty capture is flat", empty.isFlatSlice() && empty.frameCount() == 0);
    Fiber eg = fiber(64);
    check("empty linear restore", empty.restore(eg) == Abi.CONTINUE);
    check("empty recycle", empty.tryRecycle() && empty.isRecycled());
    Fiber eh = fiber(64);
    check("empty restore after recycle faults", empty.restore(eh) == Abi.FAULT);
  }

  private static final class WordPass extends Code {
    private static final WordPass CODE = new WordPass();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "w15-word-pass", 0, 0, 1, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      f.popW();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static final class ValueBlock extends Code {
    private final Info entry = Info.blockWithFormal(
        this, 0, Abi.FUNCTION, "w15-value", 0, 0, 1, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.clearResultBank();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static void legacyFallbackStillCopies() {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(10_000);
    prompt(f, tag);
    int count = Abi.INITIAL_STACK + 17;
    for (int i = 0; i < count; i++) {
      check("segmented reserve " + i, f.reserve(1, 1));
      f.pushW(i);
      f.pushInfo(WordPass.FRAME);
    }
    check("setup crosses a real segment link",
        stack(f).stream().anyMatch(StackClone.Frame::isUnderflowLink));
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("multi-segment capture stays conservative",
        !cap.isFlatSlice() && !cap.isPureFramesOnly() && cap.isLinearUnconsumed());
    cap.detach(f);
    Fiber restored = fiber(10_000);
    check("segmented restore stages",
        ContinuationOps.resume(restored, cap, new ValueBlock().entry) == Abi.CONTINUE);
    check("segmented restore completes", Dispatcher.run(restored) == Abi.DONE
        && restored.stackDepthWords() == 0 && restored.stackDepthRefs() == 0);
    check("legacy restore recorded consumption", !cap.isLinearUnconsumed());
    check("legacy recycle", cap.tryRecycle() && cap.isRecycled());
    Fiber again = fiber(10_000);
    check("legacy restore after recycle faults",
        ContinuationOps.resume(again, cap, new ValueBlock().entry) == Abi.FAULT);
  }

  // ------------------------------------------------------------------
  // Warm eff/VS-style benchmark: alternating capture/resume/recycle.
  // ------------------------------------------------------------------

  private static final class StateFrame extends Code {
    private static final StateFrame CODE = new StateFrame();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT,
        "w15-state", 0, 0, 2, 1);

    @Override public int run(int label, Fiber f) {
      f.popR();
      f.popR();
      f.popW();
      f.popW();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static long currentThreadAllocatedBytes() {
    java.lang.management.ThreadMXBean bean =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (bean instanceof com.sun.management.ThreadMXBean sun
        && sun.isThreadAllocatedMemorySupported()) {
      return sun.getCurrentThreadAllocatedBytes();
    }
    return -1L;
  }

  private static void effVsStyleBenchmark() {
    ContinuationCapture.clearSlicePoolForTest();
    PromptTag tag = PromptTag.fresh();
    Object payload = new Box(31337);
    Fiber f = fiber(256);
    int warmup = 10_000;
    int transitions = 100_000;
    long state = 0;
    for (int i = -warmup; i < transitions; i++) {
      if (i == 0) {
        ContinuationCapture.clearSlicePoolForTest();
      }
      check("bench reserve", f.reserve(0, 2));
      f.pushR(tag);
      f.pushInfo(PromptFrame.frame());
      check("bench state reserve", f.reserve(2, 2));
      f.pushW(state);
      f.pushW(i);
      f.pushR(payload);
      f.pushInfo(StateFrame.FRAME);
      ContinuationCapture cap;
      try {
        cap = ContinuationCapture.prepare(f, tag);
      } catch (ContinuationCapture.Rejected rejected) {
        throw new AssertionError("bench capture rejected", rejected);
      }
      boolean benchPure = cap.isPureFramesOnly();
      boolean benchUnconsumed = cap.isLinearUnconsumed();
      cap.detach(f);
      int status = cap.restore(f);
      boolean benchConsumed = !cap.isLinearUnconsumed();
      long gotIter = f.popW();
      long gotState = f.popW();
      Object gotInfo = f.popR();
      Object gotPayload = f.popR();
      boolean benchRecycled = cap.tryRecycle();
      if (i >= 0) {
        if (!(benchPure && benchUnconsumed && status == Abi.CONTINUE && benchConsumed
            && benchRecycled && gotState == state && gotIter == i && gotPayload == payload
            && gotInfo == StateFrame.FRAME && f.stackDepthWords() == 0
            && f.stackDepthRefs() == 1)) {
          throw new AssertionError("bench transition " + i + " mismatch");
        }
        state = state + 1;
      }
      if (i < 0 && !(benchPure && benchUnconsumed && status == Abi.CONTINUE && benchConsumed
          && benchRecycled)) {
        throw new AssertionError("bench warmup " + i + " mismatch");
      }
    }
    checks++;

    // Timed section: identical loop, allocation-measured.
    ContinuationCapture.clearSlicePoolForTest();
    long bytesBefore = currentThreadAllocatedBytes();
    long hitsBefore = ContinuationCapture.slicePoolHits();
    long missesBefore = ContinuationCapture.slicePoolMisses();
    long start = System.nanoTime();
    for (int i = 0; i < transitions; i++) {
      f.reserve(0, 2);
      f.pushR(tag);
      f.pushInfo(PromptFrame.frame());
      f.reserve(2, 2);
      f.pushW(state);
      f.pushW(i);
      f.pushR(payload);
      f.pushInfo(StateFrame.FRAME);
      ContinuationCapture cap;
      try {
        cap = ContinuationCapture.prepare(f, tag);
      } catch (ContinuationCapture.Rejected rejected) {
        throw new AssertionError("timed capture rejected", rejected);
      }
      cap.detach(f);
      if (cap.restore(f) != Abi.CONTINUE) {
        throw new AssertionError("timed restore failed at " + i);
      }
      f.popW();
      f.popW();
      f.popR();
      f.popR();
      if (!cap.tryRecycle()) {
        throw new AssertionError("timed recycle failed at " + i);
      }
      state += 1;
    }
    long nanos = System.nanoTime() - start;
    long bytesAfter = currentThreadAllocatedBytes();
    long hits = ContinuationCapture.slicePoolHits() - hitsBefore;
    long misses = ContinuationCapture.slicePoolMisses() - missesBefore;
    double nsPerOp = (double) nanos / transitions;
    check("pool serves every steady-state transition",
        hits == 2L * (transitions - 1) && misses == 2L);
    if (bytesBefore >= 0 && bytesAfter >= 0) {
      double bytesPerOp = (double) (bytesAfter - bytesBefore) / transitions;
      System.out.println(String.format(
          "ok w15cow-perf transitions=%d warmNsPerOp=%.2f allocBytesPerOp=%.4f poolHits=%d poolMisses=%d",
          transitions, nsPerOp, bytesPerOp, hits, misses));
      // The pooled word/ref lanes allocate exactly twice (first iteration,
      // asserted above via misses == 2); the remaining bytes/op are the
      // per-transition capture descriptor plus read-only stack views, all
      // short-lived nursery objects. This bound guards the descriptor path.
      check("steady-state descriptor cost stays small", bytesPerOp <= 256.0);
    } else {
      System.out.println(String.format(
          "ok w15cow-perf transitions=%d warmNsPerOp=%.2f allocBytesPerOp=unsupported poolHits=%d poolMisses=%d",
          transitions, nsPerOp, hits, misses));
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave15CowPromptStackCheck");
    }
    try {
      linearOneShotStateLoop();
      multiShotNondet();
      nestedPrompts();
      thunkUpdateIsBarrier();
      catchMaskSliceAndWeakTrace();
      promptSubSegments();
      slicePoolLifecycle();
      legacyFallbackStillCopies();
      effVsStyleBenchmark();
    } catch (Exception e) {
      throw new AssertionError("Wave15CowPromptStackCheck failed", e);
    }
    System.out.println("Wave15CowPromptStackCheck PASS " + checks);
  }
}
