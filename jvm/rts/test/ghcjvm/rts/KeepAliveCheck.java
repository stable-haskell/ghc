// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/** Explicit-root and control-flow checks; no GC-timing or HRP qualification. */
public final class KeepAliveCheck {
  private KeepAliveCheck() {}

  private static int checks;
  private static int failures;

  public static void main(String[] args) throws ReflectiveOperationException {
    normalApplications();
    registersAndMetadata();
    reserveAndFault();
    synchronousRaise();
    asynchronousUpdate();
    asynchronousAbandon();
    yieldAndBlock();
    segmentedAndBoundary();
    if (failures != 0) {
      throw new AssertionError(failures + " failed checks of " + checks);
    }
    System.out.println("KeepAliveCheck: " + checks + " checks passed");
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

  private static Fiber fiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void normalApplications() {
    for (String kind : List.of("Info", "PAP", "Thunk")) {
      Object kept = new Object();
      Object result = new Object();
      Action action = new Action(kept, result);
      Object target = action.self;
      FunctionThunk body = null;
      if (kind.equals("PAP")) {
        target = Pap.ofFunction(action.self);
      } else if (kind.equals("Thunk")) {
        body = new FunctionThunk(action.self);
        target = new Thunk(Info.thunk(body, 0, "action-thunk"));
      }
      Fiber f = fiber(128);
      f.next = new Invoke(kept, target).self;
      check(kind + " completes under checked live extents", Dispatcher.run(f) == Abi.DONE);
      check(kind + " returns lifted identity", f.r[0] == result);
      check(kind + " applies exactly one State formal", action.calls == 1);
      check(kind + " removes keeper on return", !stackHas(f, kept) && f.stackDepthRefs() == 0);
      if (body != null) {
        check("action thunk entered exactly once", body.calls == 1);
      }
    }
    Code forbidden = new Code() {
      @Override public int run(int label, Fiber f) {
        throw new AssertionError("kept thunk was forced");
      }
      @Override public Info info(int label) { return null; }
    };
    Thunk kept = new Thunk(Info.thunk(forbidden, 0, "never-force"));
    Action action = new Action(kept, new Object());
    Fiber f = fiber(128);
    f.next = new Invoke(kept, action.self).self;
    check("kept thunk completes without forcing", Dispatcher.run(f) == Abi.DONE);
    check("kept thunk stays unevaluated", kept.stateAcquire() == Thunk.UNEVALUATED);
  }

  private static void registersAndMetadata() throws ReflectiveOperationException {
    Object kept = new Object();
    Object result = new Object();
    Fiber f = fiber(128);
    Action action = new Action(kept, result);
    check("ordinary action status propagated", KeepAlive.apply(f, kept, action.self) == Abi.CONTINUE);
    Info frame = f.topInfo();
    check("lifted return admitted by live extent", frame.refArgs == 1 && frame.wordArgs == 0);
    check("root recorded in semantic frame payload", frame.refSlots == 1 && frame.wordSlots == 0 && stackHas(f, kept));
    f.r[0] = result;
    f.w[0] = 0x123456789abcdef0L;
    Object[] refs = f.r.clone();
    long[] words = f.w.clone();
    check("normal keeper returns", frame.code.run(frame.label, f) == Abi.RETURN);
    check("keeper preserves both register lanes", Arrays.equals(refs, f.r) && Arrays.equals(words, f.w));
    check("normal pop clears root slots", !stackHas(f, kept) && f.liveExtentViolation(Stop.frame(0, 1)) == null);
    for (Field field : KeepAlive.class.getDeclaredFields()) {
      check("metadata field " + field.getName() + " is static final",
          Modifier.isStatic(field.getModifiers()) && Modifier.isFinal(field.getModifiers()));
      field.setAccessible(true);
      Object value = field.get(null);
      check("metadata field " + field.getName() + " has no operand identity", value != kept);
    }
    check("keeper Code has no instance guest state", KeepAlive.class.getDeclaredFields().length == 2);
  }

  private static void reserveAndFault() {
    Object kept = new Object();
    Action action = new Action(kept, new Object());
    Fiber f = fiber(2);
    check("initial reserve reports RAISE", KeepAlive.apply(f, kept, action.self) == Abi.RAISE);
    check("reserve failure reports stack overflow", f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag()));
    check("reserve failure installs no partial frame", f.stackDepthRefs() == 1 && !stackHas(f, kept));
    check("reserve failure does not run action", action.calls == 0);

    Fiber bad = fiber(8);
    check("application FAULT propagated", KeepAlive.apply(bad, kept, new Object()) == Abi.FAULT);
    check("FAULT retains stack for existing owner cleanup", stackHas(bad, kept));
    check("retained FAULT frame can use generic unwind", bad.topInfo().code.unwind(bad) == Abi.RAISE && !stackHas(bad, kept));

    Fiber later = fiber(3);
    FunctionThunk body = new FunctionThunk(action.self);
    Thunk target = new Thunk(Info.thunk(body, 0, "reserve-after-keeper"));
    check("later apply reserve failure propagates", KeepAlive.apply(later, kept, target) == Abi.RAISE);
    check("later reserve keeps operand until unwind", stackHas(later, kept) && body.calls == 0);
    check("later failure unwind clears operand", later.topInfo().code.unwind(later) == Abi.RAISE && !stackHas(later, kept));
  }

  private static void synchronousRaise() {
    Object kept = new Object();
    Object exception = new Object();
    Fiber f = fiber(128);
    Handler handler = new Handler(exception);
    check("sync catch reserves", CatchFrame.push(f, handler.self, Abi.UNMASKED));
    Action action = new Action(kept, null) {
      @Override public int run(int label, Fiber g) {
        check("sync raising action sees explicit root", stackHas(g, expectedKept));
        calls++;
        return g.raise(new HsException(HsException.USER, exception));
      }
    };
    f.next = new Invoke(kept, action.self).self;
    check("sync exception reaches handler", Dispatcher.run(f) == Abi.DONE && handler.calls == 1);
    check("sync unwind clears operand", !stackHas(f, kept));
    check("sync action entered once", action.calls == 1);
  }

  private static void asynchronousUpdate() throws ReflectiveOperationException {
    Object kept = new Object();
    Object result = new Object();
    Object exception = new Object();
    Action resumed = new Action(kept, result);
    FunctionThunk body = new FunctionThunk(resumed.self);
    Thunk updatee = new Thunk(Info.thunk(body, 0, "suspended-updatee"));
    Fiber f = fiber(512);
    Handler handler = new Handler(exception);
    check("async catch reserves", CatchFrame.push(f, handler.self, Abi.UNMASKED));
    check("async updatee claim", updatee.tryClaimForTest());
    updatee.installUpdateFrameForTest(f);
    check("async keeper action prepares", KeepAlive.apply(f, kept, resumed.self) == Abi.CONTINUE);
    f.raised = new HsException(HsException.USER, exception);
    f.deliveringAsync = true;
    check("async UPDATE reaches handler", Dispatcher.run(f) == Abi.DONE && handler.calls == 1);
    check("async UPDATE publishes suspended computation",
        updatee.stateAcquire() == Thunk.INDIRECTION && updatee.payload() instanceof ApStack);
    ApStack suspended = (ApStack) updatee.payload();
    check("async snapshot has keeper and resume frame", suspended.frameCount() == 2 && snapshotHas(suspended, kept));
    check("original fiber no longer contains kept operand", !stackHas(f, kept));
    check("async suspension did not run action/body", resumed.calls == 0 && body.calls == 0);
    Fiber restored = fiber(512);
    check("ApStack restoration returns into resume", suspended.entry().code.run(0, restored) == Abi.RETURN);
    check("restored explicit stack owns operand", stackHas(restored, kept));
    restored.next = restored.topInfo();
    check("restored action completes", Dispatcher.run(restored) == Abi.DONE);
    check("restored result identity", restored.r[0] == result && resumed.calls == 1);
    check("restoration does not replay thunk body", body.calls == 0);
    check("restored normal return clears operand", !stackHas(restored, kept));
  }

  private static void asynchronousAbandon() {
    Object kept = new Object();
    Object exception = new Object();
    Fiber f = fiber(128);
    Handler handler = new Handler(exception);
    check("abandon catch reserves", CatchFrame.push(f, handler.self, Abi.UNMASKED));
    Action action = new Action(kept, new Object());
    check("abandon action prepares", KeepAlive.apply(f, kept, action.self) == Abi.CONTINUE);
    f.raised = new HsException(HsException.USER, exception);
    f.deliveringAsync = true;
    check("async exception without UPDATE reaches handler", Dispatcher.run(f) == Abi.DONE && handler.calls == 1);
    check("abandoned stack clears retained operand", !stackHas(f, kept) && action.calls == 0);
  }

  private static void yieldAndBlock() {
    Object kept = new Object();
    Object result = new Object();
    Action resume = new Action(kept, result);
    Info resumePoint = Info.block(resume, 0, Abi.RETURN_POINT, "yield-resume", 0, 0, 0, 0);
    Action yielding = new Action(kept, result) {
      @Override public int run(int label, Fiber f) {
        calls++;
        check("yield action sees explicit root", stackHas(f, expectedKept));
        f.next = resumePoint;
        return Abi.YIELD;
      }
    };
    Fiber f = fiber(128);
    f.yieldToScheduler = true;
    f.next = new Invoke(kept, yielding.self).self;
    check("YIELD propagated to dispatcher caller", Dispatcher.run(f) == Abi.YIELD);
    check("yield boundary retains operand", stackHas(f, kept) && f.yields == 1 && resume.calls == 0);
    check("yield resume completes", Dispatcher.run(f) == Abi.DONE && f.r[0] == result);
    check("yield does not duplicate action", yielding.calls == 1 && resume.calls == 1 && !stackHas(f, kept));

    MVar mvar = new MVar(new ArrayList<>());
    Action handoff = new Action(kept, result) {
      @Override public int run(int label, Fiber g) {
        check("BLOCK resume sees handoff and explicit root", g.r[0] == result && stackHas(g, expectedKept));
        return super.run(label, g);
      }
    };
    Info blockResume = Info.block(handoff, 0, Abi.RETURN_POINT, "block-resume", 0, 1, 0, 0);
    Action blocking = new Action(kept, result) {
      @Override public int run(int label, Fiber g) {
        calls++;
        check("blocking action sees explicit root", stackHas(g, expectedKept));
        g.next = blockResume;
        return mvar.take(g);
      }
    };
    Fiber blocked = fiber(128);
    blocked.next = new Invoke(kept, blocking.self).self;
    check("MVar BLOCK propagated", Dispatcher.run(blocked) == Abi.BLOCK);
    check("park boundary retains operand and valid wait", stackHas(blocked, kept)
        && blocked.state == FiberState.BLOCKED && blocked.waitToken instanceof WaitEdge && mvar.waiters() == 1);
    Fiber producer = fiber(128);
    producer.r[1] = result;
    check("same-carrier MVar handoff succeeds", mvar.tryPut(producer) == Abi.CONTINUE && producer.w[0] == 1);
    check("block resume completes", Dispatcher.run(blocked) == Abi.DONE && blocked.r[0] == result);
    check("block resume does not duplicate application", blocking.calls == 1 && handoff.calls == 1 && !stackHas(blocked, kept));
  }

  private static void segmentedAndBoundary() {
    Object kept = new Object();
    Object result = new Object();
    Action action = new Action(kept, result);
    Fiber f = fiber(4096);
    for (int i = 0; i < Abi.INITIAL_STACK - 2; i++) {
      checkReserve(f.reserve(0, 1));
      f.pushInfo(Pass.FRAME);
    }
    int depth = f.stackDepthRefs();
    check("segment boundary invocation prepares", KeepAlive.apply(f, kept, action.self) == Abi.CONTINUE);
    check("keeper reserve spills bounded segment", f.stackDepthRefs() > depth && f.stackSummary().contains("<underflow>"));
    int status = Dispatcher.run(f);
    check("segmented action completes status=" + status + " fault=" + f.faultMessage(),
        status == Abi.DONE && f.r[0] == result);
    check("segmented return empties root stack", f.stackDepthRefs() == 0 && !stackHas(f, kept));

    Fiber exact = fiber(3);
    Action exactAction = new Action(kept, result);
    exact.next = new Invoke(kept, exactAction.self).self;
    check("exact root-plus-keeper limit succeeds", Dispatcher.run(exact) == Abi.DONE && exactAction.calls == 1);
    Fiber overflow = fiber(2);
    overflow.next = new Invoke(kept, exactAction.self).self;
    check("one-slot-short limit unwinds as uncaught exception", Dispatcher.run(overflow) == Abi.FAULT
        && overflow.raised != null && HsException.STACK_OVERFLOW.equals(overflow.raised.tag()));
    check("overflow never reruns action or retains operand", exactAction.calls == 1 && !stackHas(overflow, kept));
  }

  private static void checkReserve(boolean ok) {
    if (!ok) { throw new AssertionError("test setup reserve"); }
  }

  /** Read only existing semantic stack storage; assertions do not use GC timing. */
  private static boolean stackHas(Fiber f, Object value) {
    try {
      Field refs = Fiber.class.getDeclaredField("rs");
      refs.setAccessible(true);
      return refsHave((Object[]) refs.get(f), value);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static boolean refsHave(Object[] refs, Object value) throws ReflectiveOperationException {
    for (Object ref : refs) {
      if (ref == value) { return true; }
      if (ref instanceof Fiber.SavedSegment) {
        Field nested = Fiber.SavedSegment.class.getDeclaredField("rs");
        nested.setAccessible(true);
        if (refsHave((Object[]) nested.get(ref), value)) { return true; }
      }
    }
    return false;
  }

  private static boolean snapshotHas(ApStack stack, Object value) throws ReflectiveOperationException {
    Field field = ApStack.class.getDeclaredField("frames");
    field.setAccessible(true);
    Object raw = field.get(stack);
    if (!(raw instanceof List<?> frames)) { throw new AssertionError("snapshot storage"); }
    for (Object frame : frames) {
      if (frame instanceof ApStack.FrameSnap snap && refsHave(snap.refs, value)) { return true; }
    }
    return false;
  }

  private static final class Invoke extends Code {
    private final Object kept;
    private final Object action;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "keepalive-caller", 0, 0, 0, 0);
    Invoke(Object kept, Object action) { this.kept = kept; this.action = action; }
    @Override public int run(int label, Fiber f) { return KeepAlive.apply(f, kept, action); }
    @Override public Info info(int label) { return self; }
  }

  private static class Action extends Code {
    final Object expectedKept;
    final Object result;
    int calls;
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "state-action", 0, 0, 1, 0, 0);
    Action(Object expectedKept, Object result) { this.expectedKept = expectedKept; this.result = result; }
    @Override public int run(int label, Fiber f) {
      calls++;
      check("action has retained stack operand", stackHas(f, expectedKept));
      f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class FunctionThunk extends Code {
    private final Info result;
    int calls;
    FunctionThunk(Info result) { this.result = result; }
    @Override public int run(int label, Fiber f) { calls++; f.r[0] = result; return Abi.RETURN; }
    @Override public Info info(int label) { return null; }
  }

  private static final class Handler extends Code {
    private final Object expected;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "exception-handler", 0, 1, 0, 0);
    int calls;
    Handler(Object expected) { this.expected = expected; }
    @Override public int run(int label, Fiber f) {
      calls++;
      check("handler receives original exception payload", f.r[0] == expected);
      return Abi.DONE;
    }
    @Override public Info info(int label) { return self; }
  }

  private static final class Pass extends Code {
    private static final Pass CODE = new Pass();
    private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "test-pass", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) { f.popR(); return Abi.RETURN; }
    @Override public Info info(int label) { return FRAME; }
  }
}
