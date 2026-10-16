// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/** Prepared explicit-stack prompt checks; no execution/qualification recorded. */
public final class PromptCheck {
  private PromptCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static List<StackClone.Frame> frames(Fiber f) {
    try {
      return StackClone.snapshot(f, 4096).framesTopFirst();
    } catch (StackClone.CloneFailedException failed) {
      throw new AssertionError("cannot inspect materialized test stack", failed);
    }
  }

  private static boolean hasTag(Fiber f, PromptTag tag) {
    return frames(f).stream().anyMatch(frame -> frame.info() == PromptFrame.frame()
        && frame.refs().length == 1 && frame.refs()[0] == tag);
  }

  private static void normalApplications() {
    for (String kind : List.of("Info", "PAP", "Thunk", "Function0")) {
      for (int mask : new int[] {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE}) {
        PromptTag tag = PromptTag.fresh();
        Object value = new Object();
        Action action = new Action(tag, value);
        Object target = action.entry;
        ThunkBody body = null;
        if (kind.equals("PAP")) {
          target = Pap.ofFunction(action.entry);
        } else if (kind.equals("Thunk")) {
          body = new ThunkBody(action.entry);
          target = new Thunk(Info.thunk(body, 0, "prompt-action-thunk"));
        } else if (kind.equals("Function0")) {
          body = new ThunkBody(action.entry);
          target = Info.block(body, 0, Abi.FUNCTION, "prompt-formal-zero", 0, 0, 0, 0);
        }
        Fiber f = fiber(128);
        f.mask = mask;
        f.next = new Invoke(tag, target).entry;
        check(kind + " normal result", Dispatcher.run(f) == Abi.DONE && f.r[0] == value);
        check(kind + " applied one State formal once", action.calls == 1);
        check(kind + " restores empty stack and mask",
            f.stackDepthWords() == 0 && f.stackDepthRefs() == 0 && f.mask == mask);
        if (body != null) {
          check("action-producing body entered once", body.calls == 1);
        }
      }
    }
  }

  private static void metadataAndUnwind() throws StackClone.CloneFailedException {
    Info frame = PromptFrame.frame();
    check("exact frame brand and shape", frame.code instanceof PromptFrame
        && frame.kind == Abi.RETURN_POINT && frame.wordArgs == 0 && frame.refArgs == 1
        && frame.wordSlots == 0 && frame.refSlots == 1 && frame.code.info(0) == frame);
    check("generic decoder sees a pointer RET_SMALL",
        StackDecodeItbl.nativeTypeFor(frame, 0, 1) == StackDecodeItbl.TAG_RET_SMALL);
    PromptTag tag = PromptTag.fresh();
    Action action = new Action(tag, new Object());
    Fiber f = fiber(128);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    check("prepare prompt", PromptTagOps.prompt(f, tag, action.entry) == Abi.CONTINUE);
    check("tag is the sole cloned payload", frames(f).getFirst().info() == frame
        && frames(f).getFirst().refs()[0] == tag && frames(f).getFirst().words().length == 0);
    f.r[0] = action.result;
    f.w[0] = 0x123456789abcdef0L;
    Object[] refs = f.r.clone();
    long[] words = f.w.clone();
    check("normal delimiter pop", frame.code.run(0, f) == Abi.RETURN);
    check("normal delimiter preserves banks and mask", Arrays.equals(refs, f.r)
        && Arrays.equals(words, f.w) && f.mask == Abi.MASKED_INTERRUPTIBLE && !hasTag(f, tag));

    check("prepare exceptional prompt", PromptTagOps.prompt(f, tag, action.entry) == Abi.CONTINUE);
    // Saturating the action deliberately resets the register banks. Observe
    // unwind preservation from this new boundary, not from the prior call.
    f.r[0] = action.result;
    f.w[0] = words[0];
    HsException raised = new HsException(HsException.USER, new Object());
    f.raised = raised;
    check("generic unwind propagates RAISE", frame.code.unwind(f) == Abi.RAISE);
    check("exceptional delimiter preserves exception/banks/mask", f.raised == raised
        && Arrays.equals(refs, f.r) && Arrays.equals(words, f.w)
        && f.mask == Abi.MASKED_INTERRUPTIBLE && !hasTag(f, tag) && f.stackDepthRefs() == 1);
  }

  private static void validationAndReserve() {
    PromptTag tag = PromptTag.fresh();
    Action action = new Action(tag, new Object());
    Fiber nullTag = fiber(8);
    check("null tag refused before mutation", PromptTagOps.prompt(nullTag, null, action.entry) == Abi.FAULT
        && nullTag.stackDepthRefs() == 1 && nullTag.next == null && action.calls == 0);
    for (Object target : new Object[] {null, new Object(), Stop.frame(0, 1)}) {
      Fiber bad = fiber(8);
      check("invalid action refused before mutation", PromptTagOps.prompt(bad, tag, target) == Abi.FAULT
          && bad.stackDepthRefs() == 1 && bad.next == null && !hasTag(bad, tag));
    }
    Fiber shortStack = fiber(2);
    check("reserve failure propagated", PromptTagOps.prompt(shortStack, tag, action.entry) == Abi.RAISE
        && shortStack.raised != null && HsException.STACK_OVERFLOW.equals(shortStack.raised.tag()));
    check("reserve installs no partial delimiter", shortStack.stackDepthRefs() == 1
        && !hasTag(shortStack, tag) && action.calls == 0);
    ThunkBody body = new ThunkBody(action.entry);
    Thunk thunk = new Thunk(Info.thunk(body, 0, "prompt-later-reserve"));
    Fiber later = fiber(3);
    check("void-apply reserve failure propagated", PromptTagOps.prompt(later, tag, thunk) == Abi.RAISE
        && later.topInfo() == PromptFrame.frame() && hasTag(later, tag) && body.calls == 0);
    check("later failure has complete unwindable delimiter",
        later.topInfo().code.unwind(later) == Abi.RAISE && !hasTag(later, tag)
            && later.stackDepthRefs() == 1 && action.calls == 0);
    Fiber stale = fiber(128);
    stale.r[3] = new Object();
    check("thunk apply clears stale caller bank before bounce",
        PromptTagOps.prompt(stale, tag, thunk) == Abi.ENTER && stale.r[0] == thunk
            && Arrays.stream(stale.r).skip(1).allMatch(value -> value == null)
            && hasTag(stale, tag) && stale.topInfo() == ApplyFrame.voidFrame());
    Fiber exact = fiber(3);
    exact.next = new Invoke(tag, action.entry).entry;
    check("exact stop-plus-delimiter limit", Dispatcher.run(exact) == Abi.DONE && action.calls == 1);
  }

  private static void caughtException() {
    PromptTag tag = PromptTag.fresh();
    Object exception = new Object();
    Fiber f = fiber(128);
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler handler = new Handler(tag, exception, f.mask);
    check("catch setup", CatchFrame.push(f, handler.entry, f.mask));
    Action raising = new Action(tag, null) {
      @Override public int run(int label, Fiber g) {
        calls++;
        check("raising action sees tag", hasTag(g, expectedTag));
        return g.raise(new HsException(HsException.USER, exception));
      }
    };
    f.next = new Invoke(tag, raising.entry).entry;
    check("ordinary catch receives raised payload", Dispatcher.run(f) == Abi.DONE
        && handler.calls == 1 && raising.calls == 1 && f.r[0] == exception);
    check("catch empties explicit stack", f.stackDepthRefs() == 0 && f.raised == null);
  }

  private static void yieldAndNested() {
    PromptTag tag = PromptTag.fresh();
    Object result = new Object();
    Action yielding = new Action(tag, result) {
      private final Info resume = Info.block(this, 1, Abi.RETURN_POINT, "prompt-yield-resume", 0, 0, 0, 0);
      @Override public int run(int label, Fiber f) {
        check("yield and resume see the real delimiter/tag", hasTag(f, expectedTag));
        if (label == 0) {
          calls++;
          f.next = resume;
          return Abi.YIELD;
        }
        check("yield resume label", label == 1 && calls == 1);
        f.r[0] = result;
        return Abi.RETURN;
      }
      @Override public Info info(int label) { return label == 0 ? entry : resume; }
    };
    Fiber f = fiber(128);
    f.yieldToScheduler = true;
    f.next = new Invoke(tag, yielding.entry).entry;
    check("real YIELD boundary", Dispatcher.run(f) == Abi.YIELD && f.yields == 1
        && f.topInfo() == PromptFrame.frame() && hasTag(f, tag) && f.r[0] == null);
    check("yield resumes and preserves lifted identity", Dispatcher.run(f) == Abi.DONE
        && f.r[0] == result && yielding.calls == 1 && f.stackDepthRefs() == 0);

    PromptTag inner = PromptTag.fresh();
    Action inside = new Action(inner, result) {
      @Override public int run(int label, Fiber g) {
        List<StackClone.Frame> stack = frames(g);
        check("nested frames retain separate tag identities", stack.get(0).info() == PromptFrame.frame()
            && stack.get(0).refs()[0] == inner && stack.get(1).info() == PromptFrame.frame()
            && stack.get(1).refs()[0] == tag);
        return super.run(label, g);
      }
    };
    Action outside = new Action(tag, result) {
      @Override public int run(int label, Fiber g) {
        calls++;
        check("outer delimiter exists before inner push", hasTag(g, tag));
        return PromptTagOps.prompt(g, inner, inside.entry);
      }
    };
    Fiber nested = fiber(128);
    nested.next = new Invoke(tag, outside.entry).entry;
    check("nested prompts return unchanged once", Dispatcher.run(nested) == Abi.DONE
        && nested.r[0] == result && outside.calls == 1 && inside.calls == 1
        && nested.stackDepthRefs() == 0);
  }

  private static void segmented() throws StackClone.CloneFailedException {
    PromptTag tag = PromptTag.fresh();
    Object result = new Object();
    Action action = new Action(tag, result);
    Fiber f = fiber(4096);
    for (int i = 0; i < Abi.INITIAL_STACK - 2; i++) {
      check("filler reserve", f.reserve(0, 1));
      f.pushInfo(Pass.FRAME);
    }
    check("segmented prompt setup", PromptTagOps.prompt(f, tag, action.entry) == Abi.CONTINUE);
    StackClone.Snapshot copy = StackClone.snapshot(f, 4096);
    check("delimiter spills and clones across segment link", copy.segmentCount() == 2
        && copy.framesTopFirst().getFirst().info() == PromptFrame.frame()
        && copy.framesTopFirst().getFirst().refs()[0] == tag
        && copy.framesTopFirst().stream().anyMatch(StackClone.Frame::isUnderflowLink));
    StackDecodeItbl.ResolvedFrame decoded =
        StackDecodeItbl.resolveFrame(copy.segment(copy.segmentCount() - 1), 0);
    check("cloned delimiter decodes exact payload", decoded.info == PromptFrame.frame()
        && decoded.words == 0 && decoded.refs == 1);
    check("segment return traverses ordinary underflow", Dispatcher.run(f) == Abi.DONE
        && f.r[0] == result && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
  }

  private static void blockAndWake() {
    PromptTag tag = PromptTag.fresh();
    Object result = new Object();
    MVar mvar = new MVar(new ArrayList<>());
    Action taking = new Action(tag, result) {
      private final Info resume =
          Info.block(this, 1, Abi.RETURN_POINT, "prompt-mvar-resume", 0, 1, 0, 0);
      @Override public int run(int label, Fiber f) {
        check("park/resume sees exact prompt tag", hasTag(f, expectedTag));
        if (label == 0) {
          calls++;
          f.next = resume;
          return mvar.take(f);
        }
        check("resume receives actual MVar handoff once", label == 1 && calls == 1
            && f.r[0] == result && f.blockedOn == null && f.waitToken == null);
        return Abi.RETURN;
      }
      @Override public Info info(int label) { return label == 0 ? entry : resume; }
    };
    Fiber blocked = fiber(128);
    blocked.next = new Invoke(tag, taking.entry).entry;
    check("real MVar park returns BLOCK", Dispatcher.run(blocked) == Abi.BLOCK
        && blocked.state == FiberState.BLOCKED && blocked.blockedOn == mvar
        && blocked.waitToken instanceof WaitEdge && mvar.waiters() == 1);
    check("park keeps delimiter and tag explicit", blocked.topInfo() == PromptFrame.frame()
        && hasTag(blocked, tag) && taking.calls == 1 && blocked.r[0] == null);
    Fiber producer = fiber(128);
    producer.r[1] = result;
    check("ordinary MVar put wins and wakes waiter", mvar.tryPut(producer) == Abi.CONTINUE
        && producer.w[0] == 1 && mvar.waiters() == 0);
    check("woken prompt returns original lifted identity", Dispatcher.run(blocked) == Abi.DONE
        && blocked.r[0] == result && taking.calls == 1 && blocked.mask == Abi.UNMASKED
        && blocked.stackDepthWords() == 0 && blocked.stackDepthRefs() == 0);
  }

  private static final class Invoke extends Code {
    private final PromptTag tag;
    private final Object action;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "prompt-caller", 0, 0, 0, 0);
    Invoke(PromptTag tag, Object action) { this.tag = tag; this.action = action; }
    @Override public int run(int label, Fiber f) { return PromptTagOps.prompt(f, tag, action); }
    @Override public Info info(int label) { return entry; }
  }

  private static class Action extends Code {
    final PromptTag expectedTag;
    final Object result;
    int calls;
    final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "prompt-state-action", 0, 0, 1, 0, 0);
    Action(PromptTag tag, Object result) { this.expectedTag = tag; this.result = result; }
    @Override public int run(int label, Fiber f) {
      calls++;
      check("action sees explicit tag", hasTag(f, expectedTag));
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class ThunkBody extends Code {
    private final Info action;
    int calls;
    ThunkBody(Info action) { this.action = action; }
    @Override public int run(int label, Fiber f) { calls++; f.r[0] = action; return Abi.RETURN; }
    @Override public Info info(int label) { return null; }
  }

  private static final class Handler extends Code {
    private final PromptTag tag;
    private final Object exception;
    private final int mask;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "prompt-test-handler", 0, 1, 0, 0);
    int calls;
    Handler(PromptTag tag, Object exception, int mask) {
      this.tag = tag; this.exception = exception; this.mask = mask;
    }
    @Override public int run(int label, Fiber f) {
      calls++;
      check("catch sees original exception without prompt or mask change",
          f.r[0] == exception && f.mask == mask && !hasTag(f, tag));
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  private static final class Pass extends Code {
    private static final Pass CODE = new Pass();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "prompt-test-pass", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) { f.popR(); return Abi.RETURN; }
    @Override public Info info(int label) { return FRAME; }
  }

  public static void main(String[] args) throws StackClone.CloneFailedException {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: PromptCheck");
    }
    normalApplications();
    metadataAndUnwind();
    validationAndReserve();
    caughtException();
    yieldAndNested();
    blockAndWake();
    segmented();
    System.out.println("PromptCheck PASS " + checks);
  }
}
