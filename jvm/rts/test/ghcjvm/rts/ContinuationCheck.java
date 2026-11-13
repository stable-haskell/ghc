// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Source-prepared continuation probes. No execution/qualification recorded.
 * Invalid captures are target guards, not native positive differential cases.
 */
public final class ContinuationCheck {
  private ContinuationCheck() {}

  private static int checks;

  private static void check(String why, boolean ok) {
    if (!ok) {
      throw new AssertionError(why);
    }
    checks++;
  }

  private record Box(long value) {}

  private static Fiber fiber(int limit, int wordResults, int refResults) {
    Fiber f = new Fiber(10_000, limit, true);
    f.pushInfo(Stop.frame(wordResults, refResults));
    return f;
  }

  private static void push(Fiber f, Info info, long[] words, Object... refs) {
    check("test frame geometry", info.wordSlots == words.length && info.refSlots == refs.length);
    check("test reserve", f.reserve(words.length, refs.length + 1));
    for (long word : words) { f.pushW(word); }
    for (Object ref : refs) { f.pushR(ref); }
    f.pushInfo(info);
  }

  private static void prompt(Fiber f, PromptTag tag) {
    push(f, PromptFrame.frame(), new long[0], tag);
  }

  private static List<StackClone.Frame> stack(Fiber f) {
    try {
      return StackClone.snapshot(f, 20_000).framesTopFirst();
    } catch (StackClone.CloneFailedException failed) {
      throw new AssertionError(failed);
    }
  }

  private static ContinuationCapture capture(Fiber f, PromptTag tag)
      throws ContinuationCapture.Rejected {
    ContinuationCapture capture = ContinuationCapture.prepare(f, tag);
    capture.detach(f);
    return capture;
  }

  /** Probe-only raw frame; copying/removing it must not run any callbacks. */
  private static final class Canary extends Code {
    private final Info frame;
    private int runs;
    private int unwinds;

    Canary(int wordArgs, int refArgs, int wordSlots, int refSlots) {
      frame = Info.block(this, 0, Abi.RETURN_POINT, "continuation-canary",
          wordArgs, refArgs, wordSlots, refSlots);
    }
    @Override public int run(int label, Fiber f) { runs++; return f.fault("canary entered"); }
    @Override public int unwind(Fiber f) { unwinds++; return super.unwind(f); }
    @Override public Info info(int label) { return frame; }
  }

  private static final class StoreHandler extends Code {
    private final Object result;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "store-continuation", 0, 1, 2, 0, 0);
    private Pap continuation;
    private int calls;
    private int mask;

    StoreHandler(Object result) { this.result = result; }
    @Override public int run(int label, Fiber f) {
      check("handler gets a two-formal captured function", f.r[0] instanceof Pap pap
          && pap.arityLeft == 2 && pap.refCount() == 1
          && pap.refAt(0) instanceof ContinuationCapture);
      continuation = (Pap) f.r[0];
      calls++;
      mask = f.mask;
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class Abort extends Code {
    private final PromptTag tag;
    private final Info handler;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "abort-call", 0, 0, 0, 0);
    Abort(PromptTag tag, Info handler) { this.tag = tag; this.handler = handler; }
    @Override public int run(int label, Fiber f) { return ContinuationOps.control0(f, tag, handler); }
    @Override public Info info(int label) { return entry; }
  }

  private static class ValueAction extends Code {
    final long[] words;
    final Object[] refs;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "continuation-supplied-action", 0, 0, 1, 0, 0);
    int calls;
    ValueAction(long[] words, Object... refs) { this.words = words.clone(); this.refs = refs.clone(); }
    @Override public int run(int label, Fiber f) {
      calls++;
      Arrays.fill(f.w, 0L);
      f.clearResultBank();
      System.arraycopy(words, 0, f.w, 0, words.length);
      System.arraycopy(refs, 0, f.r, 0, refs.length);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  /** Invoke through the existing generic REF-then-VOID Pap application path. */
  private static final class Invoke extends Code {
    private final Pap continuation;
    private final Object action;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "invoke-continuation", 0, 0, 0, 0);
    Invoke(Pap continuation, Object action) { this.continuation = continuation; this.action = action; }
    @Override public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) { return f.reserveFailed(); }
      f.pushInfo(ApplyFrame.voidFrame());
      return Apply.applyRef(f, continuation, action);
    }
    @Override public Info info(int label) { return entry; }
  }

  private static Fiber invoke(Pap continuation, Object action, int words, int refs) {
    Fiber f = fiber(10_000, words, refs);
    f.next = new Invoke(continuation, action).entry;
    int status = Dispatcher.run(f);
    check("invocation completes status=" + status + " fault=" + f.faultMessage(), status == Abi.DONE);
    check("invocation removes copied stack", f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    return f;
  }

  private static void nearestAndPayloadCopies() throws ContinuationCapture.Rejected {
    PromptTag a = PromptTag.fresh();
    PromptTag b = PromptTag.fresh();
    Object outer = new Object();
    int[] shared = {7};
    VecCarrier vector = VecCarrier.of(VecCarrier.Kind.F64x2,
        new long[] {0x8000000000000000L, 0x7ff8000000000001L});
    Canary marker = new Canary(0, 0, 1, 1);
    Canary top = new Canary(0, 0, 1, 2);
    Fiber f = fiber(128, 0, 0);
    prompt(f, a);
    push(f, marker.frame, new long[] {41}, outer);
    prompt(f, a);
    push(f, top.frame, new long[] {123}, shared, vector);
    ContinuationCapture nearest = capture(f, a);
    check("nearest same tag excludes delimiter and outer suffix", nearest.frameCount() == 1
        && nearest.wordSlots() == 1 && nearest.refSlots() == 3
        && stack(f).getFirst().info() == marker.frame && stack(f).size() == 3);
    ArrayList<Object> edges = new ArrayList<>();
    nearest.forEachSavedReference(edges::add);
    check("exact saved edges contain only captured payload identities", edges.size() == 2
        && edges.get(0) == shared && edges.get(1) == vector && !edges.contains(outer)
        && !edges.contains(a) && !edges.contains(f));

    Fiber first = fiber(128, 0, 0);
    Fiber second = fiber(128, 0, 0);
    check("first independent restore", nearest.restore(first) == Abi.CONTINUE);
    check("second independent restore", nearest.restore(second) == Abi.CONTINUE);
    first.popR(); first.popR(); first.popR(); first.popW();
    push(first, top.frame, new long[] {999}, shared, vector);
    shared[0] = 8;
    StackClone.Frame original = stack(second).getFirst();
    check("stack copies independent, guest payload shared", original.words()[0] == 123
        && original.refs()[0] == shared && ((int[]) original.refs()[0])[0] == 8
        && original.refs()[1] == vector && stack(first).getFirst().words()[0] == 999);
    Fiber third = fiber(128, 0, 0);
    check("capture payload was not changed by invocation", nearest.restore(third) == Abi.CONTINUE
        && stack(third).getFirst().words()[0] == 123);

    Fiber different = fiber(128, 0, 0);
    prompt(different, a);
    push(different, marker.frame, new long[] {41}, outer);
    prompt(different, b);
    push(different, top.frame, new long[] {123}, shared, vector);
    ContinuationCapture cross = capture(different, a);
    check("different tag is retained inside captured prefix", cross.frameCount() == 3
        && different.stackDepthRefs() == 1 && different.stackDepthWords() == 0);
    Fiber restored = fiber(128, 0, 0);
    check("cross-tag restore", cross.restore(restored) == Abi.CONTINUE);
    List<StackClone.Frame> restoredFrames = stack(restored);
    check("other prompt retains exact tag", restoredFrames.get(1).info() == PromptFrame.frame()
        && restoredFrames.get(1).refs()[0] == b);
    check("capture/detach never invokes frame code or unwind", marker.runs == 0 && marker.unwinds == 0
        && top.runs == 0 && top.unwinds == 0);
  }

  private static final class TimesTen extends Code {
    private final int[] effects;
    private final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "suffix-times-ten", 1, 0, 0, 0);
    TimesTen(int[] effects) { this.effects = effects; }
    @Override public int run(int label, Fiber f) {
      f.popR();
      effects[0]++;
      f.r[0] = new Box(f.w[0] * 10);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return frame; }
  }

  private static void multiShotAndAbandonment() {
    PromptTag tag = PromptTag.fresh();
    int[] suffixEffects = {0};
    TimesTen suffix = new TimesTen(suffixEffects);
    StoreHandler handler = new StoreHandler(new Box(0));
    Fiber f = fiber(128, 0, 1);
    prompt(f, tag);
    push(f, suffix.frame, new long[0]);
    f.next = new Abort(tag, handler.entry).entry;
    check("capture aborts to handler without executing suffix", Dispatcher.run(f) == Abi.DONE
        && handler.calls == 1 && suffixEffects[0] == 0 && f.stackDepthRefs() == 0);
    int[] actionEffects = {0};
    ArrayList<Long> sequence = new ArrayList<>();
    long sum = 0;
    for (long n : new long[] {3, 7}) {
      ValueAction action = new ValueAction(new long[] {n}) {
        @Override public int run(int label, Fiber g) {
          actionEffects[0]++;
          sequence.add(n);
          return super.run(label, g);
        }
      };
      Fiber result = invoke(handler.continuation, action.entry, 0, 1);
      check("one action invocation", action.calls == 1 && result.r[0] instanceof Box);
      sum += ((Box) result.r[0]).value();
    }
    check("multi-shot suffix 3*10 + 7*10 = 100", sum == 100);
    check("effects observed independently from value aggregate", actionEffects[0] == 2
        && suffixEffects[0] == 2 && sequence.equals(List.of(3L, 7L)));
    ValueAction yielding = new ValueAction(new long[] {9}) {
      private final Info point = Info.block(this, 1, Abi.RETURN_POINT,
          "yielding-continuation-action", 0, 0, 0, 0);
      @Override public int run(int label, Fiber g) {
        if (label == 0) { g.next = point; return Abi.YIELD; }
        return super.run(label, g);
      }
      @Override public Info info(int label) { return label == 0 ? super.info(0) : point; }
    };
    Fiber suspended = fiber(128, 0, 1);
    suspended.yieldToScheduler = true;
    suspended.next = new Invoke(handler.continuation, yielding.info(0)).entry;
    check("resumed action yields with copied suffix explicit", Dispatcher.run(suspended) == Abi.YIELD
        && suspended.topInfo() == suffix.frame && suspended.yields == 1 && yielding.calls == 0);
    check("yielded invocation resumes once", Dispatcher.run(suspended) == Abi.DONE
        && suspended.r[0] instanceof Box yielded && yielded.value() == 90 && yielding.calls == 1);

    int[] sameFiberEffects = {0};
    TimesTen sameFiberSuffix = new TimesTen(sameFiberEffects);
    Code twice = new Code() {
      private final Info start = Info.blockWithFormal(this, 0, Abi.FUNCTION,
          "invoke-twice-handler", 0, 1, 2, 0, 0);
      private final Info first = Info.block(this, 1, Abi.RETURN_POINT,
          "after-first-invocation", 0, 1, 0, 1);
      private final Info second = Info.block(this, 2, Abi.RETURN_POINT,
          "after-second-invocation", 0, 1, 1, 0);
      private final ValueAction three = new ValueAction(new long[] {3});
      private final ValueAction seven = new ValueAction(new long[] {7});

      @Override public int run(int label, Fiber g) {
        if (label == 0) {
          Pap k = (Pap) g.r[0];
          if (!g.reserve(0, 3)) { return g.reserveFailed(); }
          g.pushR(k); g.pushInfo(first); g.pushInfo(ApplyFrame.voidFrame());
          g.clearResultBank();
          return Apply.applyRef(g, k, three.entry);
        }
        if (label == 1) {
          long actualFirst = ((Box) g.r[0]).value();
          g.popR();
          Pap k = (Pap) g.popR();
          if (!g.reserve(1, 2)) { return g.reserveFailed(); }
          g.pushW(actualFirst); g.pushInfo(second); g.pushInfo(ApplyFrame.voidFrame());
          g.clearResultBank();
          return Apply.applyRef(g, k, seven.entry);
        }
        check("two calls resume exact post-call frame", label == 2);
        long actualSecond = ((Box) g.r[0]).value();
        g.popR();
        long actualFirst = g.popW();
        check("two same-fiber calls each execute action once", three.calls == 1 && seven.calls == 1);
        g.r[0] = new Box(actualFirst + actualSecond);
        return Abi.RETURN;
      }
      @Override public Info info(int label) {
        return switch (label) { case 0 -> start; case 1 -> first; case 2 -> second;
          default -> throw new IllegalArgumentException("twice label"); };
      }
    };
    Fiber same = fiber(128, 0, 1);
    prompt(same, tag);
    push(same, sameFiberSuffix.frame, new long[0]);
    same.next = new Abort(tag, twice.info(0)).entry;
    check("multi-shot returns to same handler twice", Dispatcher.run(same) == Abi.DONE
        && same.r[0] instanceof Box box && box.value() == 100
        && sameFiberEffects[0] == 2 && same.stackDepthRefs() == 0 && same.stackDepthWords() == 0);

    Canary abandoned = new Canary(0, 1, 0, 0);
    StoreHandler drop = new StoreHandler(new Box(55));
    Fiber unused = fiber(128, 0, 1);
    prompt(unused, tag);
    push(unused, abandoned.frame, new long[0]);
    unused.next = new Abort(tag, drop.entry).entry;
    check("abandonment returns handler value", Dispatcher.run(unused) == Abi.DONE
        && unused.r[0] instanceof Box box && box.value() == 55);
    check("abandonment is neither return nor exceptional cleanup", abandoned.runs == 0
        && abandoned.unwinds == 0 && unused.stackDepthRefs() == 0);
  }

  private static final class CatchPop extends Code {
    private final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "test-catch-pop", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) {
      f.popR();
      check("copied catch frame below pop", f.topInfo() == CatchFrame.frame());
      f.popR(); f.popR(); f.popW();
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return frame; }
  }

  private static final class CatchHandler extends Code {
    private final Object expected;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "continuation-catch", 0, 1, 0, 0);
    private int calls;
    CatchHandler(Object expected) { this.expected = expected; }
    @Override public int run(int label, Fiber f) {
      check("retained catch gets actual original exception", f.r[0] == expected);
      calls++;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static void retainedCatch() {
    PromptTag tag = PromptTag.fresh();
    Object normal = new Box(19);
    Object exception = new Box(23);
    CatchHandler catcher = new CatchHandler(exception);
    StoreHandler store = new StoreHandler(new Box(0));
    Fiber f = fiber(128, 0, 1);
    prompt(f, tag);
    check("catch install", CatchFrame.push(f, catcher.entry, Abi.UNMASKED));
    push(f, new CatchPop().frame, new long[0]);
    f.next = new Abort(tag, store.entry).entry;
    check("capture keeps catch dormant", Dispatcher.run(f) == Abi.DONE && catcher.calls == 0);
    Fiber a = invoke(store.continuation, new ValueAction(new long[0], normal).entry, 0, 1);
    ValueAction throwing = new ValueAction(new long[0]) {
      @Override public int run(int label, Fiber g) {
        calls++;
        return g.raise(new HsException(HsException.USER, exception));
      }
    };
    Fiber b = invoke(store.continuation, throwing.entry, 0, 1);
    check("same captured catch handles normal/throwing resumes independently",
        a.r[0] == normal && b.r[0] == exception && catcher.calls == 1 && throwing.calls == 1);
  }

  private record CatchMaskCase(int context, int action, int handler, int after) {}
  private record CatchMaskResult(CatchMaskCase expected, int status, int action,
      int handler, int after, String fault) {}

  /**
   * T23513: capture a catch while interruptibly masked, without capturing a
   * MaskFrame; invoke in each current masking context. A catch handler masks
   * according to the current raise context, not a stale captured saved word,
   * and restores the invoker after return. Never rebase captured catch words
   * here: the shared CatchFrame protocol must supply the intended semantics.
   */
  private static void retainedCatchMaskContexts() {
    List<CatchMaskCase> cases = List.of(
        new CatchMaskCase(Abi.UNMASKED, Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.UNMASKED),
        new CatchMaskCase(Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE,
            Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_INTERRUPTIBLE),
        new CatchMaskCase(Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE,
            Abi.MASKED_UNINTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE));
    int[] observed = {-1, -1, -1};
    Object exception = new Box(23513);
    Code catcher = new Code() {
      private final Info entry = Info.block(this, 0, Abi.FUNCTION, "T23513-handler", 0, 1, 0, 0);
      @Override public int run(int label, Fiber f) {
        check("T23513 handler receives actual exception", f.r[0] == exception && observed[1] == -1);
        observed[1] = f.mask;
        return Abi.RETURN;
      }
      @Override public Info info(int label) { return entry; }
    };
    PromptTag tag = PromptTag.fresh();
    StoreHandler store = new StoreHandler(new Box(0));
    Fiber capturing = fiber(128, 0, 1);
    capturing.mask = Abi.MASKED_INTERRUPTIBLE;
    prompt(capturing, tag);
    check("T23513 catch install", CatchFrame.push(capturing, catcher.info(0), capturing.mask));
    push(capturing, new CatchPop().frame, new long[0]);
    capturing.next = new Abort(tag, store.entry).entry;
    check("T23513 capture stores reusable function", Dispatcher.run(capturing) == Abi.DONE
        && store.calls == 1 && store.mask == Abi.MASKED_INTERRUPTIBLE
        && store.continuation.refAt(0) instanceof ContinuationCapture cap && !cap.adjustsMask());

    ArrayList<CatchMaskResult> results = new ArrayList<>();
    for (CatchMaskCase c : cases) {
      Arrays.fill(observed, -1);
      ValueAction action = new ValueAction(new long[0]) {
        @Override public int run(int label, Fiber f) {
          check("T23513 supplied action runs once", observed[0] == -1);
          calls++;
          observed[0] = f.mask;
          return f.raise(new HsException(HsException.USER, exception));
        }
      };
      Code after = new Code() {
        private final Info frame = Info.block(this, 0, Abi.RETURN_POINT, "T23513-after-k", 0, 1, 0, 0);
        @Override public int run(int label, Fiber f) {
          check("T23513 returns through real caller frame", observed[2] == -1 && f.r[0] == exception);
          observed[2] = f.mask;
          f.popR();
          return Abi.RETURN;
        }
        @Override public Info info(int label) { return frame; }
      };
      Fiber invoker = fiber(128, 0, 1);
      invoker.mask = c.context();
      push(invoker, after.info(0), new long[0]);
      invoker.next = new Invoke(store.continuation, action.entry).entry;
      int status = Dispatcher.run(invoker);
      results.add(new CatchMaskResult(c, status, observed[0], observed[1], observed[2], invoker.faultMessage()));
      check("T23513 action observed once per invocation", action.calls == 1);
    }
    // Run all three contexts before asserting the table, retaining every
    // discriminator even when inherited CatchFrame semantics fail a row.
    for (CatchMaskResult result : results) {
      CatchMaskCase c = result.expected();
      check("T23513 context=" + c.context() + " expected action/handler/after="
          + c.action() + "/" + c.handler() + "/" + c.after() + " actual="
          + result.action() + "/" + result.handler() + "/" + result.after()
          + " status=" + result.status() + " fault=" + result.fault(),
          result.status() == Abi.DONE && result.action() == c.action()
              && result.handler() == c.handler() && result.after() == c.after());
    }
  }

  private static ContinuationCapture withFrame(Info info, long[] words, Object... refs)
      throws ContinuationCapture.Rejected {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(10_000, 0, 0);
    prompt(f, tag);
    push(f, info, words, refs);
    return capture(f, tag);
  }

  /** Validate raw incoming geometry, then supply the prompt's lifted result. */
  private static final class Geometry extends Code {
    private final long[] words;
    private final Object[] refs;
    private final Object result = new Box(91);
    private final Info frame;
    private int calls;
    Geometry(long[] words, Object... refs) {
      this.words = words.clone(); this.refs = refs.clone();
      frame = Info.block(this, 0, Abi.RETURN_POINT, "geometry-observer", words.length, refs.length, 0, 0);
    }
    @Override public int run(int label, Fiber f) {
      for (int i = 0; i < words.length; i++) {
        check("raw incoming word " + i, f.w[i] == words[i]);
      }
      for (int i = 0; i < refs.length; i++) {
        check("incoming reference identity " + i, f.r[i] == refs[i]);
      }
      calls++;
      f.popR();
      f.clearResultBank();
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return frame; }
  }

  private static void resultGeometryAndOverflow() throws ContinuationCapture.Rejected {
    VecCarrier vector = VecCarrier.of(VecCarrier.Kind.F32x4,
        new long[] {0x80000000L, 0x7fc12345L, 1, 0x7f800000L});
    Object value = new Box(17);
    for (Geometry observer : List.of(new Geometry(new long[0]),
        new Geometry(new long[] {0x8000000000000000L, 0x7ff8000000004321L}, vector, value))) {
      ContinuationCapture capture = withFrame(observer.frame, new long[0]);
      Fiber f = fiber(128, 0, 1);
      ValueAction action = new ValueAction(observer.words, observer.refs);
      check("stage arbitrary result geometry", ContinuationOps.resume(f, capture, action.entry) == Abi.CONTINUE);
      check("VOID/mixed incoming geometry survives", Dispatcher.run(f) == Abi.DONE
          && observer.calls == 1 && action.calls == 1 && f.r[0] == observer.result);
    }
    Canary large = new Canary(0, 0, 8, 2);
    ContinuationCapture largeCapture = withFrame(large.frame, new long[8], value, vector);
    Fiber small = fiber(4, 0, 0);
    Canary old = new Canary(0, 0, 1, 1);
    push(small, old.frame, new long[] {123}, value);
    List<StackClone.Frame> before = stack(small);
    ValueAction noResult = new ValueAction(new long[0]);
    check("restore overflow raised before first copied frame",
        ContinuationOps.resume(small, largeCapture, noResult.entry) == Abi.RAISE
            && small.raised != null && HsException.STACK_OVERFLOW.equals(small.raised.tag()));
    List<StackClone.Frame> after = stack(small);
    check("overflow preserves old explicit stack and mask", after.size() == before.size()
        && after.getFirst().info() == old.frame && after.getFirst().words()[0] == 123
        && after.getFirst().refs()[0] == value && small.mask == Abi.UNMASKED
        && small.next == null && noResult.calls == 0);
  }

  private static void barrierGuards() {
    PromptTag tag = PromptTag.fresh();
    for (Info barrier : List.of(Stop.frame(0, 0), ThunkUpdate.frame(),
        AtomicallyFrame.frame(), CatchRetryFrame.frame())) {
      Fiber f = fiber(128, 0, 0);
      prompt(f, tag);
      Object[] refs = new Object[barrier.refSlots];
      push(f, barrier, new long[barrier.wordSlots], refs);
      int words = f.stackDepthWords();
      int references = f.stackDepthRefs();
      try {
        ContinuationCapture.prepare(f, tag);
        throw new AssertionError("capture crossed barrier " + barrier.name);
      } catch (ContinuationCapture.Rejected expected) {
        check("barrier rejection preserves stack", f.topInfo() == barrier
            && f.stackDepthWords() == words && f.stackDepthRefs() == references);
      }
    }
    Fiber missing = fiber(128, 0, 0);
    try {
      ContinuationCapture.prepare(missing, tag);
      throw new AssertionError("capture with no delimiter succeeded");
    } catch (ContinuationCapture.Rejected expected) {
      check("missing-tag guard preserves stack", missing.stackDepthRefs() == 1);
    }
    // No fabricated CATCH_STM Info/name: this runtime has no such frame and
    // catchSTM# is refused. Exact barrier identity is a future Main obligation.
  }

  private static final class WordPass extends Code {
    private static final WordPass CODE = new WordPass();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "continuation-word-pass", 0, 0, 1, 0);
    @Override public int run(int label, Fiber f) { f.popR(); f.popW(); return Abi.RETURN; }
    @Override public Info info(int label) { return FRAME; }
  }

  private static void segmented() throws ContinuationCapture.Rejected {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(10_000, 0, 0);
    prompt(f, tag);
    int count = Abi.INITIAL_STACK + 17;
    for (int i = 0; i < count; i++) {
      push(f, WordPass.FRAME, new long[] {i});
    }
    check("setup crossed a real segment link", stack(f).stream().anyMatch(StackClone.Frame::isUnderflowLink));
    ContinuationCapture capture = capture(f, tag);
    check("capture flattens structural links", capture.frameCount() == count
        && capture.wordSlots() == count && capture.refSlots() == count
        && f.stackDepthRefs() == 1 && f.stackDepthWords() == 0);
    Fiber restored = fiber(10_000, 0, 0);
    check("segmented restoration stages", ContinuationOps.resume(restored, capture,
        new ValueAction(new long[0]).entry) == Abi.CONTINUE);
    check("flat copied frames return across old owner boundary", Dispatcher.run(restored) == Abi.DONE
        && restored.stackDepthWords() == 0 && restored.stackDepthRefs() == 0);
  }

  /** Includes any structural underflow pair in the real configured hard cap. */
  private static void restoreSegmentBoundary() throws ContinuationCapture.Rejected {
    Canary captured = new Canary(0, 0, 0, 0);
    ContinuationCapture capture = withFrame(captured.frame, new long[0]);
    for (int limit : new int[] {Abi.INITIAL_STACK + 1, Abi.INITIAL_STACK + 3}) {
      Fiber f = fiber(limit, 0, 0);
      for (int i = 0; i < Abi.INITIAL_STACK - 1; i++) {
        push(f, WordPass.FRAME, new long[] {i});
      }
      int beforeW = f.stackDepthWords();
      int beforeR = f.stackDepthRefs();
      int status = ContinuationOps.resume(f, capture, new ValueAction(new long[0]).entry);
      check("restore accounts for structural link hard cap: status=" + status
          + " words=" + f.stackDepthWords() + " refs=" + f.stackDepthRefs() + " limit=" + limit,
          status == Abi.CONTINUE
              ? f.stackDepthWords() <= limit && f.stackDepthRefs() <= limit
                  && f.topInfo() == captured.frame && f.stackDepthRefs() >= beforeR + 1
              : status == Abi.RAISE && f.stackDepthWords() == beforeW
                  && f.stackDepthRefs() == beforeR && f.topInfo() == WordPass.FRAME);
      if (limit == Abi.INITIAL_STACK + 3) {
        check("exact link-inclusive success counterpart", status == Abi.CONTINUE);
      }
    }
  }

  private static ContinuationCapture masks(int current, int outer, int inner)
      throws ContinuationCapture.Rejected {
    PromptTag tag = PromptTag.fresh();
    Fiber f = fiber(128, 0, 0);
    prompt(f, tag);
    check("outer mask push", MaskFrame.push(f, outer));
    check("inner mask push", MaskFrame.push(f, inner));
    f.mask = current;
    return capture(f, tag);
  }

  private static void maskingAndPoll() throws ContinuationCapture.Rejected {
    int[] states = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int captured : states) {
      PromptTag abortTag = PromptTag.fresh();
      StoreHandler abortHandler = new StoreHandler(new Box(0));
      Fiber aborting = fiber(128, 0, 1);
      prompt(aborting, abortTag);
      check("abort outer saved mask push", MaskFrame.push(aborting, Abi.MASKED_UNINTERRUPTIBLE));
      check("abort inner saved mask push", MaskFrame.push(aborting, Abi.MASKED_INTERRUPTIBLE));
      aborting.mask = captured;
      aborting.next = new Abort(abortTag, abortHandler.entry).entry;
      check("abort handler enters outermost captured saved mask", Dispatcher.run(aborting) == Abi.DONE
          && abortHandler.calls == 1 && abortHandler.mask == Abi.MASKED_UNINTERRUPTIBLE);
      ContinuationCapture cap = masks(captured, Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
      for (int invoker : states) {
        Fiber f = fiber(128, 0, 0);
        f.mask = invoker;
        ValueAction action = new ValueAction(new long[0]) {
          @Override public int run(int label, Fiber g) {
            check("resume enters captured mask", g.mask == captured);
            List<StackClone.Frame> frames = stack(g);
            check("only outermost saved mask is patched", frames.get(0).info() == MaskFrame.frame()
                && frames.get(0).words()[0] == Abi.MASKED_INTERRUPTIBLE
                && frames.get(1).words()[0] == invoker);
            return super.run(label, g);
          }
        };
        check("mask resume staged", ContinuationOps.resume(f, cap, action.entry) == Abi.CONTINUE);
        check("mask return restores invoker", Dispatcher.run(f) == Abi.DONE
            && f.mask == invoker && action.calls == 1);
      }
    }
    Canary empty = new Canary(0, 0, 0, 0);
    ContinuationCapture plain = withFrame(empty.frame, new long[0]);
    Fiber invoker = fiber(128, 0, 0);
    invoker.mask = Abi.MASKED_UNINTERRUPTIBLE;
    check("no mask frame leaves invoker unchanged", ContinuationOps.resume(invoker, plain,
        new ValueAction(new long[0]).entry) == Abi.CONTINUE
        && invoker.mask == Abi.MASKED_UNINTERRUPTIBLE);

    PromptTag tag = PromptTag.fresh();
    Object exception = new Box(64);
    CatchHandler outerCatch = new CatchHandler(exception);
    StoreHandler handler = new StoreHandler(new Box(0));
    Fiber abort = fiber(128, 0, 1);
    check("abort catch push", CatchFrame.push(abort, outerCatch.entry, Abi.UNMASKED));
    prompt(abort, tag);
    check("abort mask push", MaskFrame.push(abort, Abi.UNMASKED));
    abort.mask = Abi.MASKED_UNINTERRUPTIBLE;
    AsyncReq request = new AsyncReq(1, new HsException(HsException.USER, exception), "abort-poll");
    abort.enqueueAsync(request);
    check("abort publishes rooted work then unmasks", ContinuationOps.control0(abort, tag, handler.entry) == Abi.CONTINUE
        && abort.mask == Abi.UNMASKED && abort.r[0] instanceof Pap work
        && work.refCount() == 2 && work.refAt(0) == handler.entry && work.refAt(1) instanceof Pap
        && abort.r[1] == null);
    check("abort polls before handler", Dispatcher.run(abort) == Abi.DONE
        && request.delivered() && handler.calls == 0 && outerCatch.calls == 1);

    ContinuationCapture unmask = masks(Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE,
        Abi.MASKED_INTERRUPTIBLE);
    CatchHandler resumeCatch = new CatchHandler(exception);
    Fiber resume = fiber(128, 0, 1);
    check("resume catch push", CatchFrame.push(resume, resumeCatch.entry, Abi.MASKED_UNINTERRUPTIBLE));
    resume.mask = Abi.MASKED_UNINTERRUPTIBLE;
    ValueAction never = new ValueAction(new long[0]);
    AsyncReq pending = new AsyncReq(2, new HsException(HsException.USER, exception), "resume-poll");
    resume.enqueueAsync(pending);
    check("resume publishes action before unmask bounce", ContinuationOps.resume(resume, unmask,
        never.entry) == Abi.CONTINUE && resume.mask == Abi.UNMASKED && resume.r[0] == never.entry);
    check("resume polls before supplied action", Dispatcher.run(resume) == Abi.DONE
        && pending.delivered() && never.calls == 0 && resumeCatch.calls == 1);
  }

  /**
   * Intended passing regressions, deliberately not downgraded to expected
   * faults. Existing MaskFrame incoming0R currently conflicts with a live
   * lifted/mixed result. Main owns that shared descriptor/receiver correction.
   */
  private static void liftedAndMixedUnderMask() throws ContinuationCapture.Rejected {
    Object value = new Box(81);
    ContinuationCapture mask = masks(Abi.MASKED_INTERRUPTIBLE, Abi.UNMASKED, Abi.UNMASKED);
    Fiber lifted = fiber(128, 0, 1);
    ValueAction liftedAction = new ValueAction(new long[0], value);
    check("lifted masked resume stages", ContinuationOps.resume(lifted, mask, liftedAction.entry) == Abi.CONTINUE);
    int liftedStatus = Dispatcher.run(lifted);

    VecCarrier vector = VecCarrier.broadcast(VecCarrier.Kind.F64x2, 0x8000000000000000L);
    Fiber mixed = fiber(128, 2, 2);
    ValueAction mixedAction = new ValueAction(new long[] {0x7ff8000000004321L, 0x8000000000000000L}, value, vector);
    check("mixed masked resume stages", ContinuationOps.resume(mixed, mask, mixedAction.entry) == Abi.CONTINUE);
    int mixedStatus = Dispatcher.run(mixed);
    check("lifted and mixed mask transport must complete: lifted=" + liftedStatus + " fault="
        + lifted.faultMessage() + "; mixed=" + mixedStatus + " fault=" + mixed.faultMessage(),
        liftedStatus == Abi.DONE && mixedStatus == Abi.DONE);
    check("masks preserve all result geometry", lifted.r[0] == value && mixed.r[0] == value
        && mixed.r[1] == vector && mixed.w[0] == 0x7ff8000000004321L
        && mixed.w[1] == 0x8000000000000000L);
  }

  public static void main(String[] args) throws ContinuationCapture.Rejected {
    if (args.length != 0) { throw new IllegalArgumentException("usage: ContinuationCheck"); }
    nearestAndPayloadCopies();
    multiShotAndAbandonment();
    retainedCatch();
    retainedCatchMaskContexts();
    resultGeometryAndOverflow();
    barrierGuards();
    segmented();
    maskingAndPoll();
    restoreSegmentBoundary();
    liftedAndMixedUnderMask();
    System.out.println("ContinuationCheck PASS " + checks);
  }
}
