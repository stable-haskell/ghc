// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Wave 11-4: contiguous flat-slice {@link ContinuationCapture} checks.
 * Covers the top-segment fast path (two-copy, zero per-frame allocation),
 * multi-shot mask rebasing without mutating the slice, nested prompts,
 * direct and compiled catch payloads, exact visit order, tamper detection,
 * reserve-limit atomicity, the underflow fallback, and a {@link WeakTrace}
 * pass over a flat capture.
 */
public final class Wave11ContinuationSliceCheck {
  private Wave11ContinuationSliceCheck() {}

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

  private static ContinuationCapture prepareOnly(Fiber f, PromptTag tag) {
    try {
      return ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError("prepare rejected: " + rejected.getMessage(), rejected);
    }
  }

  /** Probe-only raw frame; copying/removing it must not run any callbacks. */
  private static final class Canary extends Code {
    private final Info frame;

    Canary(int wordArgs, int refArgs, int wordSlots, int refSlots) {
      frame = Info.block(this, 0, Abi.RETURN_POINT, "w11-4-canary",
          wordArgs, refArgs, wordSlots, refSlots);
    }

    @Override public int run(int label, Fiber f) {
      return f.fault("canary entered");
    }

    @Override public Info info(int label) {
      return frame;
    }
  }

  private static final class WordPass extends Code {
    private static final WordPass CODE = new WordPass();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "w11-4-word-pass", 0, 0, 1, 0);

    @Override public int run(int label, Fiber f) {
      f.popR();
      f.popW();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static boolean isFlat(ContinuationCapture cap) {
    try {
      Field f = ContinuationCapture.class.getDeclaredField("frames");
      f.setAccessible(true);
      return f.get(cap) == null;
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static long[] flatWsCopy(ContinuationCapture cap) {
    try {
      Field f = ContinuationCapture.class.getDeclaredField("flatWs");
      f.setAccessible(true);
      long[] ws = (long[]) f.get(cap);
      return ws == null ? null : ws.clone();
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static List<StackClone.Frame> stack(Fiber f) {
    try {
      return StackClone.snapshot(f, 20_000).framesTopFirst();
    } catch (StackClone.CloneFailedException failed) {
      throw new AssertionError(failed);
    }
  }

  private static void flatBasicCaptureDetachRestore() {
    PromptTag tag = PromptTag.fresh();
    Object o1 = new Box(1);
    Object o2 = new Box(2);
    Object o3 = new Box(3);
    Canary lower = new Canary(0, 0, 1, 1);
    Canary upper = new Canary(0, 0, 1, 2);
    Fiber f = fiber(128);
    prompt(f, tag);
    push(f, lower.frame, new long[] {41}, o1);
    push(f, upper.frame, new long[] {123}, o2, o3);
    ContinuationCapture prepared;
    try {
      prepared = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("top-segment capture uses the flat slice", isFlat(prepared));
    check("flat capture counts", prepared.frameCount() == 2
        && prepared.wordSlots() == 2 && prepared.refSlots() == 5);
    check("flat capture without mask never adjusts", !prepared.adjustsMask());
    prepared.detach(f);
    check("flat detach removes slice plus prompt",
        f.stackDepthWords() == 0 && f.stackDepthRefs() == 1
            && f.topInfo().kind == Abi.STOP);

    Fiber g = fiber(128);
    check("flat restore installs", prepared.restore(g) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(g);
    check("restored flat order", frames.size() == 3
        && frames.get(0).info() == upper.frame && frames.get(1).info() == lower.frame);
    check("restored flat words", frames.get(0).words()[0] == 123
        && frames.get(1).words()[0] == 41);
    check("restored flat refs", frames.get(0).refs()[0] == o2
        && frames.get(0).refs()[1] == o3 && frames.get(1).refs()[0] == o1);

    ArrayList<Object> edges = new ArrayList<>();
    prepared.forEachSavedReference(edges::add);
    check("flat visit order is top-to-bottom, in-frame bottom-to-top",
        edges.size() == 3 && edges.get(0) == o2 && edges.get(1) == o3
            && edges.get(2) == o1);
  }

  private static void emptyCaptureIsFlat() {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(64);
    prompt(f, tag);
    ContinuationCapture cap = capture(f, tag);
    check("empty top-segment capture is flat", isFlat(cap));
    check("empty capture extents", cap.frameCount() == 0
        && cap.wordSlots() == 0 && cap.refSlots() == 0 && !cap.adjustsMask());
    check("empty detach leaves stop", f.stackDepthWords() == 0
        && f.stackDepthRefs() == 1);
    Fiber g = fiber(64);
    check("empty restore installs nothing", cap.restore(g) == Abi.CONTINUE
        && g.stackDepthWords() == 0 && g.stackDepthRefs() == 1);
    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    check("empty visit is empty", edges.isEmpty());
  }

  private static void multiShotDistinctMasks() {
    PromptTag tag = PromptTag.fresh();
    Object o = new Box(9);
    Canary top = new Canary(0, 0, 0, 1);
    Fiber f = fiber(128);
    prompt(f, tag);
    check("outer mask push", MaskFrame.push(f, Abi.UNMASKED));
    check("inner mask push", MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE));
    push(f, top.frame, new long[0], o);
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("nested-mask capture is flat", isFlat(cap));
    check("nested-mask capture adjusts", cap.adjustsMask()
        && cap.maskOnAbort() == Abi.UNMASKED
        && cap.maskOnResume() == Abi.MASKED_UNINTERRUPTIBLE);
    cap.detach(f);
    long[] before = flatWsCopy(cap);
    check("flat words retained", before != null && before.length == 2);

    int[] invokers = {Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE};
    for (int invoker : invokers) {
      Fiber g = fiber(128);
      g.mask = invoker;
      check("multi-shot restore invoker=" + invoker, cap.restore(g) == Abi.CONTINUE);
      List<StackClone.Frame> frames = stack(g);
      check("multi-shot frame count invoker=" + invoker, frames.size() == 4
          && frames.get(0).info() == top.frame
          && frames.get(1).info() == MaskFrame.frame()
          && frames.get(2).info() == MaskFrame.frame());
      check("only outermost mask patched invoker=" + invoker,
          frames.get(1).words()[0] == Abi.MASKED_INTERRUPTIBLE
              && frames.get(2).words()[0] == invoker);
      check("multi-shot payload stable invoker=" + invoker,
          frames.get(0).refs()[0] == o);
    }
    check("wsSlice never mutated by multi-shot restores",
        Arrays.equals(before, flatWsCopy(cap)));
  }

  private static void nestedPromptMaskCatch() {
    PromptTag outer = PromptTag.fresh();
    PromptTag inner = PromptTag.fresh();
    Object catchPayload = new Box(77);
    Object topPayload = new Box(78);
    Canary handlerCode = new Canary(0, 0, 0, 0);
    Canary top = new Canary(0, 0, 1, 1);
    Fiber f = fiber(256);
    prompt(f, outer);
    check("outer mask push", MaskFrame.push(f, Abi.MASKED_UNINTERRUPTIBLE));
    check("direct catch push", CatchFrame.push(f, handlerCode.frame, Abi.UNMASKED));
    prompt(f, inner);
    check("inner mask push", MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE));
    push(f, top.frame, new long[] {5}, topPayload);
    ContinuationCapture cap = capture(f, outer);
    check("nested capture is flat", isFlat(cap));
    // Above outer: outerMask, directCatch, innerPrompt, innerMask, top = 5 frames.
    check("nested frame count", cap.frameCount() == 5);
    check("nested word extent", cap.wordSlots() == 4);
    // refs: mask 1 + catch 2 + prompt 2 + mask 1 + top 2 = 8.
    check("nested ref extent", cap.refSlots() == 8);
    check("nested adjusts via outer mask", cap.adjustsMask()
        && cap.maskOnAbort() == Abi.MASKED_UNINTERRUPTIBLE);

    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    // Top-to-bottom: top payload; inner prompt tag; direct handler Info;
    // outer prompt is excluded, so the inner tag must be present exactly once.
    check("nested visit count", edges.size() == 3
        && edges.get(0) == topPayload && edges.get(1) == inner
        && edges.get(2) == handlerCode.frame);
    check("nested visit keeps Info handler payload",
        edges.get(2) instanceof Info);

    Fiber g = fiber(256);
    check("nested restore", cap.restore(g) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(g);
    check("nested restore order", frames.size() == 6
        && frames.get(0).info() == top.frame
        && frames.get(1).info() == MaskFrame.frame()
        && frames.get(2).info() == PromptFrame.frame()
        && frames.get(3).info() == CatchFrame.frame()
        && frames.get(4).info() == MaskFrame.frame());
    check("nested restore keeps inner tag", frames.get(2).refs()[0] == inner);
    check("nested restore keeps catch handler",
        frames.get(3).refs()[0] == handlerCode.frame);
  }

  private static void compiledCatchIsFlat() {
    PromptTag tag = PromptTag.fresh();
    Object closure = new Box(101);
    Canary trampoline = new Canary(0, 0, 0, 0);
    Canary pop = new Canary(0, 0, 0, 0);
    Fiber f = fiber(128);
    prompt(f, tag);
    check("compiled catch push",
        CatchFrame.pushCompiled(f, trampoline.frame, closure, Abi.MASKED_INTERRUPTIBLE));
    push(f, pop.frame, new long[0]);
    ContinuationCapture cap = capture(f, tag);
    check("compiled capture is flat", isFlat(cap));
    check("compiled capture never adjusts the mask", !cap.adjustsMask());
    check("compiled extents", cap.frameCount() == 2
        && cap.wordSlots() == 1 && cap.refSlots() == 4);
    ArrayList<Object> edges = new ArrayList<>();
    cap.forEachSavedReference(edges::add);
    check("compiled visit keeps closure then trampoline Info in order",
        edges.size() == 2 && edges.get(0) == closure
            && edges.get(1) == trampoline.frame);
    Fiber g = fiber(128);
    check("compiled restore", cap.restore(g) == Abi.CONTINUE);
    List<StackClone.Frame> frames = stack(g);
    check("compiled restore order", frames.size() == 3
        && frames.get(0).info() == pop.frame
        && frames.get(1).info() == CatchFrame.compiledFrame());
  }

  /** Field-free carrier so the trace sees only classified leaves. */
  private static final class RefCarrier extends Code {
    static final RefCarrier CODE = new RefCarrier();
    static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT,
        "w11-4-ref-carrier", 0, 0, 0, 1);

    @Override public int run(int label, Fiber f) {
      f.popR();
      f.popR();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return FRAME;
    }
  }

  private static void weakTraceOverFlatCapture() throws Exception {
    PromptTag tag = PromptTag.fresh();
    String kept = "w11-4-kept";
    Fiber f = fiber(64);
    prompt(f, tag);
    push(f, RefCarrier.FRAME, new long[0], (Object) kept);
    ContinuationCapture cap = capture(f, tag);
    check("weak-trace fixture is flat", isFlat(cap));

    Fiber parked = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    parked.pushInfo(Stop.frame(0, 1));
    parked.next = ReEnter.frame();
    MVar gate = new MVar();
    int st = gate.take(parked);
    check("weak-trace park setup", st == Abi.BLOCK
        && parked.state == FiberState.BLOCKED);
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked)
        .statics(List.of(cap, kept))
        .build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("weak trace passes over a flat capture", !pass.aborted);
  }

  private static void tamperDetectionOnDetach() {
    PromptTag tag = PromptTag.fresh();
    Object o = new Box(303);
    Canary lower = new Canary(0, 0, 1, 1);
    Canary top = new Canary(0, 0, 1, 1);
    Canary other = new Canary(0, 0, 1, 1);

    Fiber pushed = fiber(128);
    prompt(pushed, tag);
    push(pushed, lower.frame, new long[] {1}, o);
    push(pushed, top.frame, new long[] {2}, o);
    ContinuationCapture extra = prepareOnly(pushed, tag);
    check("tamper fixture is flat", isFlat(extra));
    push(pushed, other.frame, new long[] {3}, o);
    try {
      extra.detach(pushed);
      throw new AssertionError("detach after extra push succeeded");
    } catch (IllegalStateException expected) {
      check("extra push detected", true);
    }

    Fiber swapped = fiber(128);
    prompt(swapped, tag);
    push(swapped, lower.frame, new long[] {1}, o);
    push(swapped, top.frame, new long[] {2}, o);
    ContinuationCapture replaced = prepareOnly(swapped, tag);
    swapped.popR(); // top Info
    swapped.popR(); // top payload
    swapped.popW(); // top word
    push(swapped, other.frame, new long[] {2}, o);
    check("swap keeps depths", swapped.stackDepthWords() == 2
        && swapped.stackDepthRefs() == 7);
    try {
      replaced.detach(swapped);
      throw new AssertionError("detach after same-depth swap succeeded");
    } catch (IllegalStateException expected) {
      check("same-depth header swap detected", true);
    }
  }

  private static void restoreReserveAtomicity() {
    Canary large = new Canary(0, 0, 8, 2);
    Object v1 = new Box(404);
    Object v2 = new Box(405);
    PromptTag tag = PromptTag.fresh();
    Fiber src = fiber(10_000);
    prompt(src, tag);
    push(src, large.frame, new long[8], v1, v2);
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(src, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("atomicity fixture is flat", isFlat(cap));
    src = null;

    Fiber small = fiber(4);
    Canary old = new Canary(0, 0, 1, 1);
    push(small, old.frame, new long[] {123}, v1);
    List<StackClone.Frame> before = stack(small);
    int beforeW = small.stackDepthWords();
    int beforeR = small.stackDepthRefs();
    int status = ContinuationOps.resume(small, cap,
        new ValueBlock().entry);
    check("reserve-limited flat restore raises",
        status == Abi.RAISE && small.raised != null
            && HsException.STACK_OVERFLOW.equals(small.raised.tag()));
    List<StackClone.Frame> after = stack(small);
    check("failed flat restore installs nothing",
        after.size() == before.size()
            && after.getFirst().info() == old.frame
            && after.getFirst().words()[0] == 123
            && after.getFirst().refs()[0] == v1
            && small.stackDepthWords() == beforeW
            && small.stackDepthRefs() == beforeR
            && small.mask == Abi.UNMASKED);
  }

  private static final class ValueBlock extends Code {
    private final Info entry = Info.blockWithFormal(
        this, 0, Abi.FUNCTION, "w11-4-value", 0, 0, 1, 0, 0);

    @Override public int run(int label, Fiber f) {
      f.clearResultBank();
      return Abi.RETURN;
    }

    @Override public Info info(int label) {
      return entry;
    }
  }

  private static void segmentedFallback() {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(10_000);
    prompt(f, tag);
    int count = Abi.INITIAL_STACK + 17;
    for (int i = 0; i < count; i++) {
      check("segmented reserve " + i, f.reserve(1, 1));
      f.pushW(i);
      f.pushInfo(WordPass.FRAME);
    }
    check("setup crossed a real segment link",
        stack(f).stream().anyMatch(StackClone.Frame::isUnderflowLink));
    ContinuationCapture cap;
    try {
      cap = ContinuationCapture.prepare(f, tag);
    } catch (ContinuationCapture.Rejected rejected) {
      throw new AssertionError(rejected);
    }
    check("multi-segment capture falls back from the flat slice", !isFlat(cap));
    check("segmented capture flattens links", cap.frameCount() == count
        && cap.wordSlots() == count && cap.refSlots() == count
        && !cap.adjustsMask());
    cap.detach(f);
    check("segmented detach", f.stackDepthRefs() == 1
        && f.stackDepthWords() == 0);
    Fiber restored = fiber(10_000);
    check("segmented restore stages",
        ContinuationOps.resume(restored, cap, new ValueBlock().entry) == Abi.CONTINUE);
    check("segmented restore completes", Dispatcher.run(restored) == Abi.DONE
        && restored.stackDepthWords() == 0 && restored.stackDepthRefs() == 0);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave11ContinuationSliceCheck");
    }
    try {
      flatBasicCaptureDetachRestore();
      emptyCaptureIsFlat();
      multiShotDistinctMasks();
      nestedPromptMaskCatch();
      compiledCatchIsFlat();
      weakTraceOverFlatCapture();
      tamperDetectionOnDetach();
      restoreReserveAtomicity();
      segmentedFallback();
    } catch (Exception e) {
      throw new AssertionError("Wave11ContinuationSliceCheck failed", e);
    }
    System.out.println("Wave11ContinuationSliceCheck PASS " + checks);
  }
}
