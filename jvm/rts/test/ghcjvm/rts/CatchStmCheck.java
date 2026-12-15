// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Focused {@code catchSTM#} checks (Goal 0028 R5): nested-commit
 * validate-and-merge, validation-failure rerun with a fresh child,
 * synchronous-exception abort (reads retained, writes discarded, parent
 * restored, handler without the normal-catch mask transition), retry/async
 * handler bypass, 0W/1R forwarding including UNLIFTED results, the owned
 * {@link AtomicallyFrame} unwind validation, the HIGH1 stale-parent
 * discriminator plus outer-restart path, and HIGH2 large-log
 * validate/commit probes (run the whole suite under bounded {@code -Xss}).
 * R5FIX2 adds the stale-grandparent/empty-intermediate discriminator, the
 * condemned-grandparent pin, the three-level fresh-merge positive, and the
 * semantic-unwind outer-restart integration (mask/catch/update frames).
 * R5R0SEED repairs the masking suffix (assert/forward incoming {@code r[0]},
 * no Java-field overwrite) and adds the r0-seed contract plus direct-update
 * and suffix-forward transport probes with resumer clobber.
 */
public final class CatchStmCheck {
  private static int passed;

  private CatchStmCheck() {}

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static Info pushStop(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("stop reserve: " + f.faultMessage());
    }
    Info stop = Stop.frame(0, 1);
    f.pushInfo(stop);
    return stop;
  }

  private static void externalWrite(TVar tv, Object value, List<String> trace) {
    TVar.Snapshot expected = tv.snapshot();
    List<TVar.Watch> deferred = new ArrayList<>();
    tv.commitLock.lock();
    try {
      check("external write applied", tv.applyWriteLocked(expected.version, value, deferred), tv);
    } finally {
      tv.commitLock.unlock();
    }
    TVar.wakeDeferred(deferred, trace);
  }

  /** STM action: reads tvR, writes tvW per run, returns result. Formal 1 (void only). */
  private static final class TestAction extends Code {
    final Info self;
    final TVar tvR;
    final TVar tvW;
    final Object[] writes;
    final Object result;
    int runs;

    TestAction(String name, TVar tvR, TVar tvW, Object[] writes, Object result) {
      this.tvR = tvR;
      this.tvW = tvW;
      this.writes = writes;
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (tvR != null) {
        Stm.readTVar(f, tvR);
      }
      if (tvW != null) {
        Stm.writeTVar(f, tvW, writes[Math.min(runs, writes.length - 1)]);
      }
      runs++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** catchSTM# handler: records the exception, optionally writes, returns result. Formal 2. */
  private static final class TestHandler extends Code {
    final Info self;
    final TVar tvW;
    final Object writeValue;
    final Object result;
    Object sawEx;
    int runs;
    // Range probes: snapshot the parent log inside the handler (after
    // abort read-retention, before the enclosing atomically commits and
    // hands out an empty-log root whose snapshots read empty).
    boolean captureSnapshot;
    Map<TVar, TVar.Snapshot> readsAtHandler;
    Map<TVar, Object> writesAtHandler;

    TestHandler(String name, TVar tvW, Object writeValue, Object result) {
      this.tvW = tvW;
      this.writeValue = writeValue;
      this.result = result;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 1, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      sawEx = f.r[0];
      if (tvW != null) {
        Stm.writeTVar(f, tvW, writeValue);
      }
      if (captureSnapshot && f.currentTxn != null) {
        readsAtHandler = f.currentTxn.readsSnapshot();
        writesAtHandler = f.currentTxn.writesSnapshot();
      }
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * STM action that records a read/write then raises synchronously (real
   * range-unwind probes below: entered through {@link Dispatcher#run}, so
   * {@code f.raise} runs the range pre-pass, never a direct
   * {@code frame.code.unwind} call). Formal 1 (void only).
   */
  private static final class RaisingAction extends Code {
    final Info self;
    final TVar tvR;
    final TVar tvW;
    final Object writeValue;
    final String tag;
    final Object payload;
    int runs;

    RaisingAction(String name, TVar tvR, TVar tvW, Object writeValue, String tag, Object payload) {
      this.tvR = tvR;
      this.tvW = tvW;
      this.writeValue = writeValue;
      this.tag = tag;
      this.payload = payload;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      if (tvR != null) {
        Stm.readTVar(f, tvR);
      }
      if (tvW != null) {
        Stm.writeTVar(f, tvW, writeValue);
      }
      return f.raise(new HsException(tag, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Rerun-boundary action: attempt 1 reads {@code tvX}, writes a stale value
   * and bumps {@code tvX} externally (a concurrent commit before the child
   * validates, so the frame commit takes {@link StmCatchOps#rerun}); attempt
   * 2 re-reads, writes an abortable value and raises USER.
   */
  private static final class FlakyAction extends Code {
    final Info self;
    final TVar tvX;
    final TVar tvY;
    final List<String> trace;
    final Object payload;
    int runs;

    FlakyAction(String name, TVar tvX, TVar tvY, List<String> trace, Object payload) {
      this.tvX = tvX;
      this.tvY = tvY;
      this.trace = trace;
      this.payload = payload;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      Stm.readTVar(f, tvX);
      if (runs == 1) {
        Stm.writeTVar(f, tvY, "stale-write");
        externalWrite(tvX, "x1", trace);
        f.r[0] = "attempt1-result";
        return Abi.RETURN;
      }
      Stm.writeTVar(f, tvY, "aborted-attempt2");
      return f.raise(new HsException(HsException.USER, payload));
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Closed thunk body returning a constant (R5FIX2 semantic-unwind probe). */
  private static final class ConstThunkBody extends Code {
    final Info self;
    final Object value;

    ConstThunkBody(Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "restartThunkBody");
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Counting thunk body (R5APSTACK prefix-once discriminator). The prefix
   * runs once before the STM restart interrupts the updatee; a revert +
   * re-force would run it again (count 2), while an AP_STACK suspension
   * resumes the suffix without re-running it (count stays 1).
   */
  private static final class CountingBody extends Code {
    final Info self;
    final Object value;
    int runs;

    CountingBody(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Suffix continuation saved above an {@code <update>} (R5APSTACK, repaired
   * R5R0SEED). Pops itself, records the mask and the incoming {@code r[0]}
   * observed at resumption, and FORWARDS that incoming value untouched
   * WITHOUT touching any prefix counter. It never overwrites {@code r[0]}
   * from a Java field: the old constant-overwrite masked the r0-transport
   * loss (the suspended suffix must observe the completed value carried by
   * the {@code <catch-stm-r0-seed>}, not a captured constant).
   */
  private static final class SuffixK extends Code {
    final Info self;
    final Object expectIncoming;
    int sawMask = -1;
    Object sawR0;
    int runs;

    SuffixK(String name, Object expectIncoming) {
      this.expectIncoming = expectIncoming;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      sawMask = f.mask;
      sawR0 = f.r[0];
      f.popR(); // this Info
      // Forward incoming r[0] untouched (R5R0SEED transport proof).
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Outer suffix for the nested-update probe: expects the inner value in
   * {@code r[0]} (proving the inner updatee was re-entered through the
   * seeded {@code <enter-updatee>} frame), then returns the outer value.
   */
  private static final class OuterSuffixK extends Code {
    final Info self;
    final Object expectInner;
    final Object outerValue;
    boolean sawInner;
    int runs;

    OuterSuffixK(Object expectInner, Object outerValue) {
      this.expectInner = expectInner;
      this.outerValue = outerValue;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "outerSuffixK", 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      sawInner = f.r[0] == expectInner;
      f.popR(); // this Info
      f.r[0] = outerValue;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Enter a thunk from a fresh fiber (ApStack resumption driver). */
  private static final class EnterThunk extends Code {
    final Info self;
    final Thunk thunk;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "enter-thunk", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Bare catch# handler for the async-bypass delivery below the STM frames. */
  private static final class CatchAll extends Code {
    final Info self;
    Object sawEx;

    CatchAll() {
      this.self = Info.block(this, 0, Abi.FUNCTION, "asyncCatch", 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      sawEx = f.r[0];
      f.r[0] = "caught";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Normal-completion pop for the legacy {@code <catch>} frame: a RETURN
   * landing on {@code <catch>} itself faults ({@code CatchFrame.run}), so
   * real codegen returns into this pop point first, which drops the catch
   * slots and its special-stack entry and only then returns. Default
   * unwind (declared 1R) bulk-clears it on raise paths.
   */
  private static final class PopCatch extends Code {
    final Info self = Info.block(this, 0, Abi.RETURN_POINT, "<catch-pop>", 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // pop Info
      f.popR(); // <catch> Info
      f.popR(); // handler
      f.popW(); // saved mask word
      f.dropTopSpecialIf(CatchFrame.frame());
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void pushPopCatch(Fiber f, String name) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError(name + " reserve: " + f.faultMessage());
    }
    f.pushInfo(new PopCatch().self);
    check(name, true, null);
  }

  private static void frameContract() {
    Info frame = CatchStmFrame.frame();
    check("frame kind", frame.kind == Abi.RETURN_POINT, frame.kind);
    check("frame name", "<catchStm>".equals(frame.name), frame.name);
    check("frame forwards 0W", frame.wordArgs == 0, frame.wordArgs);
    check("frame forwards 1R", frame.refArgs == 1, frame.refArgs);
    check("frame word slots", frame.wordSlots == 0, frame.wordSlots);
    check("frame ref slots", frame.refSlots == 3, frame.refSlots);
  }

  private static void pushOutsideAtomically() {
    Fiber f = fiber();
    pushStop(f);
    f.currentTxn = null;
    check("push refused outside atomically",
        !CatchStmFrame.push(f, new Object(), new Object()), "accepted");
    check("push fault names catchSTM#",
        f.faultMessage() != null && f.faultMessage().contains("catchSTM#"), f.faultMessage());
  }

  private static void pushReserveFailure() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1, false);
    pushStop(f);
    f.currentTxn = new StmTxn(new ArrayList<>());
    check("push fails without room", !CatchStmFrame.push(f, new Object(), new Object()), "accepted");
    check("reserve fault set",
        f.faultMessage() != null && f.faultMessage().contains("stack limit"), f.faultMessage());
  }

  private static void nestedCommitSuccess() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tv = new TVar("base", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    Con result = Con.make(Info.constructor("CatchStmCon", 1, new byte[0]), new long[0], new Object[0]);
    TestAction action = new TestAction("successAction", tv, tv, new Object[] {"child-write"}, result);
    TestHandler handler = new TestHandler("successHandler", null, null, null);
    Pap actionPap = Pap.ofFunction(action.self);
    check("push installs frame",
        CatchStmFrame.push(f, actionPap, Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    check("child installed under parent",
        child != null && child != parent && child.parent() == parent, child);
    int st = Stm.enterNullaryAction(f, actionPap);
    check("enter action continues", st == Abi.CONTINUE && f.next == action.self, st);
    st = action.self.code.run(0, f);
    check("action returns result", st == Abi.RETURN && f.r[0] == result, f.r[0]);
    check("frame on top", f.topInfo() == CatchStmFrame.frame(), f.topInfo());
    f.w[0] = 777L;
    st = CatchStmFrame.frame().code.run(0, f);
    check("nested commit returns", st == Abi.RETURN, st);
    check("parent restored", f.currentTxn == parent, f.currentTxn);
    check("child write merged", "child-write".equals(parent.read(tv)), parent.writesSnapshot());
    check("lifted result forwarded", f.r[0] == result, f.r[0]);
    check("no words forwarded", f.w[0] == 777L, f.w[0]);
    check("handler not run", handler.runs == 0, handler.runs);
    check("merged commit publishes", parent.finish(f, false) == StmTxn.Outcome.COMMITTED, trace);
    check("tvar published", "child-write".equals(tv.readRaw()), tv.readRaw());
  }

  private static void nestedCommitUnliftedResult() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tv = new TVar("base", trace);
    TVar unlifted = new TVar("unlifted-result", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action =
        new TestAction("unliftedAction", tv, tv, new Object[] {"child-write"}, unlifted);
    TestHandler handler = new TestHandler("unliftedHandler", null, null, null);
    Pap actionPap = Pap.ofFunction(action.self);
    check("push installs frame",
        CatchStmFrame.push(f, actionPap, Pap.ofFunction(handler.self)), f.faultMessage());
    Stm.enterNullaryAction(f, actionPap);
    action.self.code.run(0, f);
    int st = CatchStmFrame.frame().code.run(0, f);
    check("nested commit returns", st == Abi.RETURN, st);
    check("unlifted ref forwarded by identity", f.r[0] == unlifted, f.r[0]);
    check("child write merged", "child-write".equals(parent.read(tv)), parent.writesSnapshot());
  }

  private static void validationFailureRerunsFresh() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action = new TestAction(
        "rerunAction", tvX, tvY, new Object[] {"stale-write", "fresh-write"}, "done");
    TestHandler handler = new TestHandler("rerunHandler", null, null, null);
    Pap actionPap = Pap.ofFunction(action.self);
    check("push installs frame",
        CatchStmFrame.push(f, actionPap, Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child1 = f.currentTxn;
    Stm.enterNullaryAction(f, actionPap);
    action.self.code.run(0, f);
    check("attempt 1 ran", action.runs == 1, action.runs);
    externalWrite(tvX, "x1", trace);
    f.r[0] = "attempt1-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    StmTxn child2 = f.currentTxn;
    check("validation failure installs a fresh child",
        child2 != null && child2 != child1 && child2.parent() == parent, child2);
    check("rerun re-enters the action", st == Abi.CONTINUE && f.next == action.self, st);
    check("frame re-pushed", f.topInfo() == CatchStmFrame.frame(), f.topInfo());
    check("failed child kept its stale snapshot",
        child1.readsSnapshot().get(tvX).version == 1L, child1.readsSnapshot().get(tvX).version);
    check("parent has no failed entries",
        !parent.readsSnapshot().containsKey(tvX) && parent.writesSnapshot().isEmpty(),
        parent.writesSnapshot());
    action.self.code.run(0, f);
    check("attempt 2 ran", action.runs == 2, action.runs);
    st = CatchStmFrame.frame().code.run(0, f);
    check("second commit returns", st == Abi.RETURN && f.currentTxn == parent, st);
    check("fresh write merged", "fresh-write".equals(parent.read(tvY)), parent.writesSnapshot());
    check("fresh read merged", "x1".equals(parent.read(tvX)), parent.readsSnapshot());
    check("action result delivered", "done".equals(f.r[0]), f.r[0]);
    check("merged commit publishes", parent.finish(f, false) == StmTxn.Outcome.COMMITTED, trace);
  }

  private static void condemnedChildRerunsFresh() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action =
        new TestAction("condemnedRerun", tvX, tvY, new Object[] {"fresh-write"}, "done");
    TestHandler handler = new TestHandler("condemnedHandler", null, null, null);
    Pap actionPap = Pap.ofFunction(action.self);
    check("push installs frame",
        CatchStmFrame.push(f, actionPap, Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn condemned = f.currentTxn;
    StmTxn g1 = condemned.beginOrElse();
    StmTxn g2 = condemned.beginOrElse();
    g1.read(tvX);
    externalWrite(tvX, "x1", trace);
    g2.read(tvX);
    g2.write(tvX, "poison");
    condemned.mergeReads(g1);
    condemned.mergeChild(g2);
    f.r[0] = "stale-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    StmTxn fresh = f.currentTxn;
    check("condemned child reruns fresh",
        fresh != null && fresh != condemned && fresh.parent() == parent, fresh);
    check("rerun re-enters the action", st == Abi.CONTINUE && f.next == action.self, st);
    action.self.code.run(0, f);
    check("rerun ran the action once", action.runs == 1, action.runs);
    st = CatchStmFrame.frame().code.run(0, f);
    check("fresh commit returns", st == Abi.RETURN && f.currentTxn == parent, st);
    check("poison never merged", !parent.writesSnapshot().containsKey(tvX), parent.writesSnapshot());
    check("fresh write merged", "fresh-write".equals(parent.read(tvY)), parent.writesSnapshot());
  }

  private static void syncExceptionAbortsToHandler() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    TVar tvA = new TVar("a0", trace);
    TVar tvB = new TVar("b0", trace);
    TVar tvC = new TVar("c0", trace);
    TVar tvD = new TVar("d0", trace);
    StmTxn parent = new StmTxn(trace);
    parent.read(tvA);
    f.currentTxn = parent;
    TestAction action = new TestAction("raiseAction", null, null, new Object[0], null);
    TestHandler handler = new TestHandler("raiseHandler", tvD, "handler-write", "handler-result");
    check("push installs frame", CatchStmFrame.push(
        f, Pap.ofFunction(action.self), Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    child.read(tvB);
    child.write(tvB, "aborted-write");
    child.write(tvC, "aborted-fresh");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Object payload = new Object();
    f.raise(new HsException(HsException.USER, payload));
    int st = CatchStmFrame.frame().code.unwind(f);
    check("handler path applies", st == Abi.RETURN, st);
    check("parent restored", f.currentTxn == parent, f.currentTxn);
    check("child reads retained",
        parent.readsSnapshot().containsKey(tvB) && parent.readsSnapshot().containsKey(tvC),
        parent.readsSnapshot());
    check("retained snapshot is the child's",
        parent.readsSnapshot().get(tvB) == child.readsSnapshot().get(tvB), "copied");
    check("parent pre-read intact", "a0".equals(parent.read(tvA)), parent.readsSnapshot());
    check("child writes discarded",
        !parent.writesSnapshot().containsKey(tvB) && !parent.writesSnapshot().containsKey(tvC),
        parent.writesSnapshot());
    check("no mask transition", f.mask == Abi.MASKED_INTERRUPTIBLE, f.mask);
    check("raised cleared", f.raised == null, f.raised);
    check("async poll skipped once", f.skipAsyncPoll, f.skipAsyncPoll);
    check("not delivering async", !f.deliveringAsync, f.deliveringAsync);
    check("void frame pushed", f.topInfo() == ApplyFrame.voidFrame(), f.topInfo());
    check("partial handler pap", f.r[0] instanceof Pap, f.r[0]);
    st = f.topInfo().code.run(0, f);
    check("handler entered", st == Abi.CONTINUE && f.next == handler.self, st);
    check("payload delivered", f.r[0] == payload, f.r[0]);
    st = handler.self.code.run(0, f);
    check("handler returns", st == Abi.RETURN && "handler-result".equals(f.r[0]), f.r[0]);
    check("handler saw payload", handler.sawEx == payload, handler.sawEx);
    check("handler writes land in parent", "handler-write".equals(parent.read(tvD)),
        parent.writesSnapshot());
    check("stop reached", f.topInfo() == stop, f.topInfo());
    check("run completes", stop.code.run(0, f) == Abi.DONE, "not done");
  }

  private static void retryBypass() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    TVar tvR = new TVar("r0", trace);
    TVar tvW = new TVar("w0", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action = new TestAction("retryAction", null, null, new Object[0], null);
    TestHandler handler = new TestHandler("retryHandler", null, null, null);
    check("push installs frame", CatchStmFrame.push(
        f, Pap.ofFunction(action.self), Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    child.read(tvR);
    child.write(tvW, "aborted-write");
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    f.raise(new HsException(HsException.STM_RETRY, null));
    int st = CatchStmFrame.frame().code.unwind(f);
    check("retry propagates", st == Abi.RAISE, st);
    check("retry stays armed",
        f.raised != null && HsException.STM_RETRY.equals(f.raised.tag()), f.raised);
    check("parent restored", f.currentTxn == parent, f.currentTxn);
    check("retry retains reads", parent.readsSnapshot().containsKey(tvR), parent.readsSnapshot());
    check("retry discards writes",
        !parent.writesSnapshot().containsKey(tvW), parent.writesSnapshot());
    check("frame popped", f.topInfo() == stop, f.topInfo());
    check("handler bypassed", handler.runs == 0, handler.runs);
    check("mask untouched", f.mask == Abi.MASKED_INTERRUPTIBLE, f.mask);
  }

  private static void asyncBypass() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    CatchAll catchAll = new CatchAll();
    check("catch installed", CatchFrame.push(f, catchAll.self, Abi.UNMASKED), f.faultMessage());
    TVar tvR = new TVar("r0", trace);
    TVar tvW = new TVar("w0", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    TestAction action = new TestAction("asyncAction", null, null, new Object[0], null);
    TestHandler stmHandler = new TestHandler("asyncStmHandler", null, null, null);
    check("push installs frame", CatchStmFrame.push(
        f, Pap.ofFunction(action.self), Pap.ofFunction(stmHandler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    child.read(tvR);
    child.write(tvW, "async-aborted");
    Object payload = new Object();
    f.raised = new HsException(HsException.USER, payload);
    f.deliveringAsync = true;
    int st = AsyncUnwind.run(f);
    check("delivery continues to catch", st == Abi.CONTINUE && f.next == catchAll.self, st);
    check("catchStm handler bypassed", stmHandler.runs == 0, stmHandler.runs);
    check("parent restored", f.currentTxn == parent, f.currentTxn);
    check("async retains reads", parent.readsSnapshot().containsKey(tvR), parent.readsSnapshot());
    check("async discards writes",
        !parent.writesSnapshot().containsKey(tvW), parent.writesSnapshot());
    check("payload to catch", f.r[0] == payload, f.r[0]);
    check("delivery cleared", !f.deliveringAsync, f.deliveringAsync);
  }

  private static void atomicallyUnwindValid() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TestAction action = new TestAction("validAction", tvX, null, new Object[0], "ok");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(action.self)), f.faultMessage());
    StmTxn txn = f.currentTxn;
    txn.read(tvX);
    Object payload = new Object();
    f.raise(new HsException(HsException.USER, payload));
    int st = AtomicallyFrame.frame().code.unwind(f);
    check("valid txn propagates", st == Abi.RAISE, st);
    check("parent restored", f.currentTxn == null, f.currentTxn);
    check("exception intact",
        f.raised != null && HsException.USER.equals(f.raised.tag()) && f.raised.payload() == payload,
        f.raised);
    check("action not re-entered", action.runs == 0, action.runs);
  }

  private static void atomicallyUnwindInvalid() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction action =
        new TestAction("atomRerun", tvX, tvY, new Object[] {"committed"}, "ok");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(action.self)), f.faultMessage());
    StmTxn stale = f.currentTxn;
    stale.read(tvX);
    externalWrite(tvX, "x1", trace);
    f.raise(new HsException(HsException.USER, new Object()));
    int st = AtomicallyFrame.frame().code.unwind(f);
    StmTxn fresh = f.currentTxn;
    check("spurious exception discarded", f.raised == null, f.raised);
    check("fresh transaction installed", fresh != null && fresh != stale, fresh);
    check("action re-entered", st == Abi.CONTINUE && f.next == action.self, st);
    check("frame re-pushed", f.topInfo() == AtomicallyFrame.frame(), f.topInfo());
    action.self.code.run(0, f);
    check("action ran once", action.runs == 1, action.runs);
    st = AtomicallyFrame.frame().code.run(0, f);
    check("re-run commits", st == Abi.RETURN, st);
    check("top parent restored", f.currentTxn == null, f.currentTxn);
    check("result delivered", "ok".equals(f.r[0]), f.r[0]);
    check("write published", "committed".equals(tvY.readRaw()), tvY.readRaw());
    check("raised still clear", f.raised == null, f.raised);
    check("run completes", stop.code.run(0, f) == Abi.DONE, "not done");
  }

  private static void atomicallyUnwindCondemned() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TestAction action = new TestAction("condemnedAction", tvX, null, new Object[0], "ok");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(action.self)), f.faultMessage());
    StmTxn txn = f.currentTxn;
    StmTxn g1 = txn.beginOrElse();
    StmTxn g2 = txn.beginOrElse();
    g1.read(tvX);
    externalWrite(tvX, "x1", trace);
    g2.read(tvX);
    g2.write(tvX, "poison");
    txn.mergeReads(g1);
    txn.mergeChild(g2);
    f.raise(new HsException(HsException.USER, new Object()));
    int st = AtomicallyFrame.frame().code.unwind(f);
    check("condemned txn re-runs", st == Abi.CONTINUE && f.next == action.self, st);
    check("spurious exception discarded", f.raised == null, f.raised);
    check("fresh transaction installed", f.currentTxn != null && f.currentTxn != txn, f.currentTxn);
    action.self.code.run(0, f);
    st = AtomicallyFrame.frame().code.run(0, f);
    check("re-run commits", st == Abi.RETURN && f.currentTxn == null, st);
  }

  private static void atomicallyUnwindNullRaised() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TestAction action = new TestAction("nullAction", tvX, null, new Object[0], "ok");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(action.self)), f.faultMessage());
    f.currentTxn.read(tvX);
    int st = AtomicallyFrame.frame().code.unwind(f);
    check("null raise propagates", st == Abi.RAISE, st);
    check("parent restored", f.currentTxn == null, f.currentTxn);
    check("action not re-entered", action.runs == 0, action.runs);
  }

  private static void atomicallyRetryUnchanged() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TestAction action = new TestAction("retryAction", tvX, null, new Object[0], "ok");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(action.self)), f.faultMessage());
    f.currentTxn.read(tvX);
    f.raise(new HsException(HsException.STM_RETRY, null));
    int st = AtomicallyFrame.frame().code.unwind(f);
    check("retry parks", st == Abi.BLOCK, st);
    check("frame kept", f.topInfo() == AtomicallyFrame.frame(), f.topInfo());
    check("txn kept aside", f.currentTxn == null, f.currentTxn);
    check("resume armed", f.next == AtomicallyResume.frame(), f.next);
    check("watch registered", f.stmWatchTokens != null && !f.stmWatchTokens.isEmpty(),
        f.stmWatchTokens);
    check("raised cleared", f.raised == null, f.raised);
  }

  private static void commitChildParentUntouchedOnFailure() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    TVar tvP = new TVar("p0", trace);
    TVar tvX = new TVar("x0", trace);
    StmTxn parent = new StmTxn(trace);
    parent.read(tvP);
    parent.write(tvP, "p-pending");
    TVar.Snapshot kept = parent.readsSnapshot().get(tvP);
    StmTxn child = parent.beginOrElse();
    child.read(tvX);
    externalWrite(tvX, "x1", trace);
    child.write(tvX, "lost");
    check("stale child fails to commit", !parent.commitChild(child), "merged");
    check("parent reads untouched",
        parent.readsSnapshot().size() == 1 && parent.readsSnapshot().get(tvP) == kept,
        parent.readsSnapshot());
    check("failed entries absent",
        !parent.readsSnapshot().containsKey(tvX) && !parent.writesSnapshot().containsKey(tvX),
        parent.writesSnapshot());
    check("parent write kept", "p-pending".equals(parent.writesSnapshot().get(tvP)),
        parent.writesSnapshot());
    check("parent still commits", parent.finish(f, false) == StmTxn.Outcome.COMMITTED, trace);
  }

  /**
   * HIGH1 discriminator: parent reads x=v1, a concurrent commit moves x to
   * v2, the child inherits the stale v1 — a fresh child would inherit the
   * same stale snapshot and fail forever, so the commit must report
   * RESTART_OUTER (never RETRY_CHILD), leave the parent snapshot untouched,
   * and refuse the stale child entries.
   */
  private static void staleParentDiscriminatesOuterRestart() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    TVar tvX = new TVar("x0", trace);
    StmTxn parent = new StmTxn(trace);
    parent.read(tvX);
    TVar.Snapshot kept = parent.readsSnapshot().get(tvX);
    StmTxn child = parent.beginOrElse();
    child.read(tvX);
    externalWrite(tvX, "x1", trace);
    child.write(tvX, "stale-child-write");
    StmTxn.ChildCommit res = parent.commitChildEx(child);
    check("stale parent discriminates RESTART_OUTER",
        res == StmTxn.ChildCommit.RESTART_OUTER, res);
    check("boolean commit reports unmerged", !parent.commitChild(child), "merged");
    check("parent snapshot not overwritten",
        parent.readsSnapshot().get(tvX) == kept && kept.version == 1L, kept.version);
    check("stale child entries absent",
        !parent.writesSnapshot().containsKey(tvX), parent.writesSnapshot());
    StmTxn fresh = parent.beginOrElse();
    fresh.read(tvX);
    check("fresh child under stale parent also outer-restarts",
        parent.commitChildEx(fresh) == StmTxn.ChildCommit.RESTART_OUTER, "retry-child loop");
    check("stale parent cannot commit",
        parent.finish(f, false) == StmTxn.Outcome.ABORTED, trace);
  }

  /**
   * HIGH1 outer-restart integration: the stale nest above is unwound through
   * the real frames — the catchSTM commit takes the outer-restart path,
   * re-enters the atomically action under a fresh transaction, and commits.
   * An intermediate marker frame between atomically and catchSTM proves the
   * unwind skips non-atomically frames by declared slot counts.
   */
  private static void staleParentOuterRestartReentersAtomically() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    if (!f.reserve(0, 1)) {
      throw new AssertionError("marker reserve: " + f.faultMessage());
    }
    f.pushInfo(ApplyFrame.voidFrame());
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, "stale-result");
    TestHandler handler = new TestHandler("outerHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    check("protected ran once", prot.runs == 1, prot.runs);
    externalWrite(tvX, "x1", trace);
    f.r[0] = "stale-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    StmTxn fresh = f.currentTxn;
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("fresh top-level txn installed",
        fresh != null && fresh != outerTxn && fresh != child && fresh.parent() == null, fresh);
    check("atomically frame on top", f.topInfo() == AtomicallyFrame.frame(), f.topInfo());
    check("stale parent snapshot preserved, child entries refused",
        outerTxn.readsSnapshot().get(tvX).version == 1L
            && !outerTxn.writesSnapshot().containsKey(tvY),
        outerTxn.writesSnapshot());
    check("handler bypassed on outer restart", handler.runs == 0, handler.runs);
    st = outer.self.code.run(0, f);
    check("outer action returns", st == Abi.RETURN && "outer-done".equals(f.r[0]), f.r[0]);
    check("outer ran once after restart", outer.runs == 1, outer.runs);
    st = AtomicallyFrame.frame().code.run(0, f);
    check("outer restart commits", st == Abi.RETURN && f.currentTxn == null, st);
    check("fresh write published", "outer-write".equals(tvY.readRaw()), tvY.readRaw());
    check("result delivered", "outer-done".equals(f.r[0]), f.r[0]);
    check("run completes", stop.code.run(0, f) == Abi.DONE, "not done");
  }

  /**
   * HIGH1 negative: a condemned ancestor (inconsistent orElse merge) also
   * outer-restarts instead of merging into — or re-running under — the
   * unfixable parent.
   */
  private static void condemnedParentOuterRestarts() {
    List<String> trace = new ArrayList<>();
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    StmTxn parent = new StmTxn(trace);
    StmTxn g1 = parent.beginOrElse();
    StmTxn g2 = parent.beginOrElse();
    g1.read(tvX);
    externalWrite(tvX, "x1", trace);
    g2.read(tvX);
    g2.write(tvX, "poison");
    parent.mergeReads(g1);
    parent.mergeChild(g2);
    StmTxn child = parent.beginOrElse();
    child.read(tvY);
    child.write(tvY, "child-write");
    check("condemned parent outer-restarts",
        parent.commitChildEx(child) == StmTxn.ChildCommit.RESTART_OUTER, "merged/retried");
    check("poisoned parent keeps no child entries",
        !parent.writesSnapshot().containsKey(tvY), parent.writesSnapshot());
  }

  /**
   * R5FIX2 discriminator: root reads x=v1, the intermediate child log is
   * EMPTY, a concurrent commit moves x to v2, and the innermost child
   * inherits root's stale v1. The DIRECT parent validates (empty log), but a
   * fresh innermost child would inherit the same stale v1 forever — so the
   * commit must report RESTART_OUTER, never RETRY_CHILD (which would loop).
   */
  private static void staleGrandparentEmptyMidOuterRestarts() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    TVar tvX = new TVar("x0", trace);
    StmTxn root = new StmTxn(trace);
    root.read(tvX);
    StmTxn mid = root.beginOrElse();
    externalWrite(tvX, "x1", trace);
    StmTxn inner = mid.beginOrElse();
    inner.read(tvX);
    check("inner inherited the stale root snapshot",
        inner.readsSnapshot().get(tvX).version == 1L, inner.readsSnapshot());
    check("intermediate log is empty",
        mid.readsSnapshot().isEmpty() && mid.writesSnapshot().isEmpty(), mid.writesSnapshot());
    StmTxn.ChildCommit res = mid.commitChildEx(inner);
    check("stale grandparent discriminates RESTART_OUTER",
        res == StmTxn.ChildCommit.RESTART_OUTER, res);
    StmTxn fresh = mid.beginOrElse();
    fresh.read(tvX);
    check("fresh inner under stale grandparent also outer-restarts",
        mid.commitChildEx(fresh) == StmTxn.ChildCommit.RESTART_OUTER, "retry-child loop");
    check("stale root cannot commit", root.finish(f, false) == StmTxn.Outcome.ABORTED, trace);
  }

  /** R5FIX2 pin: a condemned GRANDPARENT outer-restarts through an empty mid. */
  private static void condemnedGrandparentOuterRestarts() {
    List<String> trace = new ArrayList<>();
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    StmTxn root = new StmTxn(trace);
    StmTxn g1 = root.beginOrElse();
    StmTxn g2 = root.beginOrElse();
    g1.read(tvX);
    externalWrite(tvX, "x1", trace);
    g2.read(tvX);
    g2.write(tvX, "poison");
    root.mergeReads(g1);
    root.mergeChild(g2);
    StmTxn mid = root.beginOrElse();
    StmTxn inner = mid.beginOrElse();
    inner.read(tvY);
    inner.write(tvY, "inner-write");
    check("condemned grandparent outer-restarts",
        mid.commitChildEx(inner) == StmTxn.ChildCommit.RESTART_OUTER, "merged/retried");
    check("doomed mid keeps no inner entries",
        !mid.writesSnapshot().containsKey(tvY), mid.writesSnapshot());
  }

  /**
   * R5FIX2 positive: a three-level nest that is fresh at EVERY level merges
   * level by level and the root commits — full-chain validation must not
   * over-reject.
   */
  private static void threeLevelFreshMergeCommits() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    StmTxn root = new StmTxn(trace);
    root.read(tvX);
    StmTxn mid = root.beginOrElse();
    mid.read(tvY);
    StmTxn inner = mid.beginOrElse();
    inner.read(tvX);
    inner.write(tvY, "inner-write");
    check("inner merges into mid",
        mid.commitChildEx(inner) == StmTxn.ChildCommit.MERGED, mid.writesSnapshot());
    check("mid merges into root",
        root.commitChildEx(mid) == StmTxn.ChildCommit.MERGED, root.writesSnapshot());
    check("root commits", root.finish(f, false) == StmTxn.Outcome.COMMITTED, trace);
    check("write published", "inner-write".equals(tvY.readRaw()), tvY.readRaw());
  }

  /**
   * R5FIX2 semantic-unwind integration, repaired for R5APSTACK pinned
   * behavior ({@code rts/Schedule.c} validation-failure walk +
   * {@code rts/RaiseAsync.c} AP_STACK save/publish/seed): like
   * {@link #staleParentOuterRestartReentersAtomically} but the frames between
   * {@code atomically#} and {@code catchSTM#} carry rollback state — a
   * {@code catch#} frame, two mask frames, and an UPDATE frame for a claimed
   * thunk with a parked waiter and a suffix continuation above the update.
   * The outer restart must restore the ambient mask through every
   * mask-carrying frame, drop the catch handler WITHOUT installing it,
   * publish the suspended suffix as an {@link ApStack} (NEVER revert the
   * blackhole — the body never re-runs) and wake the waiter, then re-enter
   * the atomically action under a fresh transaction and commit. Re-forcing
   * the updatee resumes the suffix with the prefix count still one.
   */
  private static void staleParentOuterRestartUnwindsSemantically() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    // Ambient mask UNMASKED; catch# saves it; two mask# transitions follow.
    f.mask = Abi.UNMASKED;
    CatchAll catchAll = new CatchAll();
    check("catch installed",
        CatchFrame.push(f, catchAll.self, Abi.UNMASKED), f.faultMessage());
    check("mask pushed (unmasked -> interruptible)",
        MaskFrame.push(f, Abi.UNMASKED), f.faultMessage());
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    check("mask pushed (interruptible -> uninterruptible)",
        MaskFrame.push(f, Abi.MASKED_INTERRUPTIBLE), f.faultMessage());
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    // Claim a thunk on this fiber (UPDATE frame, owner set); a second fiber
    // parks on the blackhole. Registers around enter are saved/restored.
    // The prefix (counting body) runs once BEFORE the interruption; the
    // suffix K above the update preserves its value for resumption.
    CountingBody prefix = new CountingBody("restartPrefix", "thunk-value");
    Thunk thunk = new Thunk(prefix.self);
    Object savedR0 = f.r[0];
    Info savedNext = f.next;
    f.r[0] = thunk;
    int est = thunk.enter(f);
    f.r[0] = savedR0;
    f.next = savedNext;
    check("thunk claimed with update frame",
        est == Abi.CONTINUE && f.topInfo() == ThunkUpdate.frame()
            && thunk.stateAcquire() == Thunk.BLACKHOLE && thunk.blackholeOwner() == f,
        est);
    int pest = prefix.run(0, f);
    check("prefix executed once before interruption",
        pest == Abi.RETURN && prefix.runs == 1 && "thunk-value".equals(f.r[0]), prefix.runs);
    f.r[0] = savedR0;
    Fiber waiter = fiber();
    waiter.r[0] = thunk;
    int wst = thunk.enter(waiter);
    check("waiter parks on the blackhole",
        wst == Abi.BLOCK && waiter.blockedOn == thunk && waiter.state == FiberState.BLOCKED, wst);
    SuffixK suffix = new SuffixK("restartSuffixK", "stale-result");
    if (!f.reserve(0, 1)) {
      throw new AssertionError("suffix reserve: " + f.faultMessage());
    }
    f.pushInfo(suffix.self);
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, "stale-result");
    TestHandler handler = new TestHandler("outerHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    StmTxn child = f.currentTxn;
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    check("protected ran once", prot.runs == 1, prot.runs);
    externalWrite(tvX, "x1", trace);
    f.r[0] = "stale-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    StmTxn fresh = f.currentTxn;
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("mask restored through mask/catch frames", f.mask == Abi.UNMASKED, f.mask);
    check("catch handler never installed", catchAll.sawEx == null, catchAll.sawEx);
    Object payload = thunk.payload();
    check("suspended suffix published as ApStack (never reverted)",
        thunk.stateAcquire() == Thunk.INDIRECTION && payload instanceof ApStack,
        thunk.stateAcquire() + "/" + payload);
    ApStack ap = (ApStack) payload;
    check("ApStack holds the suffix plus the r0 seed bottom-first",
        ap.frameCount() == 2
            && ap.frames().get(0).info == suffix.self
            && ap.frames().get(1).info == StmCatchOps.R0Seed.frame()
            && ap.frames().get(1).refs.length == 1
            && "stale-result".equals(ap.frames().get(1).refs[0]),
        ap.frameCount());
    check("no stale catch frame captured below the update",
        ap.frames().stream().noneMatch(s -> s.info == CatchStmFrame.frame()), ap.frameCount());
    check("waiter woken by the publish",
        waiter.state == FiberState.READY && waiter.blockedOn == null && waiter.waitToken == null,
        waiter.state);
    check("fresh top-level txn installed",
        fresh != null && fresh != outerTxn && fresh != child && fresh.parent() == null, fresh);
    check("atomically frame on top", f.topInfo() == AtomicallyFrame.frame(), f.topInfo());
    check("handler bypassed on outer restart", handler.runs == 0, handler.runs);
    st = outer.self.code.run(0, f);
    check("outer action returns", st == Abi.RETURN && "outer-done".equals(f.r[0]), f.r[0]);
    st = AtomicallyFrame.frame().code.run(0, f);
    check("outer restart commits", st == Abi.RETURN && f.currentTxn == null, st);
    check("fresh write published", "outer-write".equals(tvY.readRaw()), tvY.readRaw());
    check("run completes", stop.code.run(0, f) == Abi.DONE, "not done");
    // Re-forcing the updatee resumes the suffix WITHOUT re-running the
    // prefix: the woken waiter shares the resumed value, count still one.
    // The resumer's r0 is clobbered first: only the seed may supply the value.
    waiter.pushInfo(Stop.frame(0, 1));
    waiter.next = new EnterThunk(thunk).self;
    waiter.mask = Abi.UNMASKED;
    Object clobberB = new Object();
    waiter.r[0] = clobberB;
    int rst = Dispatcher.run(waiter);
    check("re-forcing resumes the suffix with the transported r0",
        rst == Abi.DONE && "stale-result".equals(waiter.r[0]) && suffix.runs == 1
            && waiter.r[0] != clobberB,
        rst + "/" + waiter.r[0] + "/" + waiter.faultMessage());
    check("suffix observed the transported value, not resumer state",
        "stale-result".equals(suffix.sawR0) && suffix.sawR0 != clobberB, suffix.sawR0);
    check("transported value is the completed result, not the prefix value",
        suffix.sawR0 != "thunk-value", suffix.sawR0);
    check("prefix still once after resumption", prefix.runs == 1, prefix.runs);
    check("updatee now indirects to the transported value",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() == "stale-result",
        thunk.payload());
  }

  /**
   * R5APSTACK nested-update discriminator: two updatees above the
   * atomically frame, each with its own prefix (once) and suffix. The
   * outer restart must publish one {@link ApStack} per updatee with the
   * pinned enter-updatee seed linking them (inner chunk first, outer
   * chunk seeded), and re-forcing the outer must re-enter the inner and
   * return the correct result with both prefix counts still one.
   */
  private static void outerRestartNestedUpdatesSeeded() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    f.mask = Abi.UNMASKED;
    CountingBody outerPrefix = new CountingBody("outerPrefix", "outer-value");
    Thunk outerThunk = new Thunk(outerPrefix.self);
    Object savedR0 = f.r[0];
    Info savedNext = f.next;
    f.r[0] = outerThunk;
    check("outer claimed", outerThunk.enter(f) == Abi.CONTINUE, f.faultMessage());
    f.r[0] = savedR0;
    f.next = savedNext;
    check("outer prefix once", outerPrefix.run(0, f) == Abi.RETURN && outerPrefix.runs == 1,
        outerPrefix.runs);
    f.r[0] = savedR0;
    OuterSuffixK outerSuffix = new OuterSuffixK("stale-result", "outer-value");
    if (!f.reserve(0, 1)) {
      throw new AssertionError("outer suffix reserve: " + f.faultMessage());
    }
    f.pushInfo(outerSuffix.self);
    CountingBody innerPrefix = new CountingBody("innerPrefix", "inner-value");
    Thunk innerThunk = new Thunk(innerPrefix.self);
    f.r[0] = innerThunk;
    check("inner claimed", innerThunk.enter(f) == Abi.CONTINUE, f.faultMessage());
    f.r[0] = savedR0;
    f.next = savedNext;
    check("inner prefix once", innerPrefix.run(0, f) == Abi.RETURN && innerPrefix.runs == 1,
        innerPrefix.runs);
    f.r[0] = savedR0;
    SuffixK innerSuffix = new SuffixK("innerSuffixK", "stale-result");
    if (!f.reserve(0, 1)) {
      throw new AssertionError("inner suffix reserve: " + f.faultMessage());
    }
    f.pushInfo(innerSuffix.self);
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, "stale-result");
    TestHandler handler = new TestHandler("nestedHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    externalWrite(tvX, "x1", trace);
    f.r[0] = "stale-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("inner published as ApStack",
        innerThunk.stateAcquire() == Thunk.INDIRECTION
            && innerThunk.payload() instanceof ApStack,
        innerThunk.stateAcquire() + "/" + innerThunk.payload());
    check("outer published as ApStack",
        outerThunk.stateAcquire() == Thunk.INDIRECTION
            && outerThunk.payload() instanceof ApStack,
        outerThunk.stateAcquire() + "/" + outerThunk.payload());
    ApStack innerAp = (ApStack) innerThunk.payload();
    ApStack outerAp = (ApStack) outerThunk.payload();
    check("inner chunk holds its suffix plus the r0 seed",
        innerAp.frameCount() == 2
            && innerAp.frames().get(0).info == innerSuffix.self
            && innerAp.frames().get(1).info == StmCatchOps.R0Seed.frame()
            && innerAp.frames().get(1).refs.length == 1
            && "stale-result".equals(innerAp.frames().get(1).refs[0]),
        innerAp.frameCount());
    check("outer chunk holds suffix plus the enter-updatee seed",
        outerAp.frameCount() == 2
            && outerAp.frames().get(0).info == outerSuffix.self
            && outerAp.frames().get(1).info == Thunk.enterUpdateeFrame()
            && outerAp.frames().get(1).refs.length == 1
            && outerAp.frames().get(1).refs[0] == innerThunk,
        outerAp.frameCount());
    check("outer chunk carries no r0 seed of its own",
        outerAp.frames().stream().noneMatch(s -> s.info == StmCatchOps.R0Seed.frame()),
        outerAp.frameCount());
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(outerThunk).self;
    g.mask = Abi.UNMASKED;
    Object clobberB = new Object();
    g.r[0] = clobberB;
    int rst = Dispatcher.run(g);
    check("re-forcing outer re-enters inner to the correct result",
        rst == Abi.DONE && "outer-value".equals(g.r[0])
            && outerSuffix.runs == 1 && outerSuffix.sawInner && innerSuffix.runs == 1
            && g.r[0] != clobberB,
        rst + "/" + g.r[0] + "/" + g.faultMessage());
    check("inner suffix observed the transported value, not resumer state",
        "stale-result".equals(innerSuffix.sawR0) && innerSuffix.sawR0 != clobberB,
        innerSuffix.sawR0);
    check("both prefixes still once",
        outerPrefix.runs == 1 && innerPrefix.runs == 1,
        outerPrefix.runs + "/" + innerPrefix.runs);
    check("both updatees indirect to their values",
        outerThunk.payload() == "outer-value" && innerThunk.payload() == "stale-result",
        outerThunk.payload() + "/" + innerThunk.payload());
  }

  /**
   * R5APSTACK mask discriminator: a mask frame above the update is copied
   * into the suspended chunk AND applied to the restarting continuation.
   * The restart rolls back to the ambient mask; the resumed suffix runs
   * under the resuming mask and restores the saved mask through its
   * captured frame, with the prefix count still one.
   */
  private static void outerRestartMaskSuspendedAndRestarting() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    f.mask = Abi.UNMASKED;
    CountingBody prefix = new CountingBody("maskPrefix", "mask-value");
    Thunk thunk = new Thunk(prefix.self);
    Object savedR0 = f.r[0];
    Info savedNext = f.next;
    f.r[0] = thunk;
    check("thunk claimed", thunk.enter(f) == Abi.CONTINUE, f.faultMessage());
    f.r[0] = savedR0;
    f.next = savedNext;
    check("prefix once", prefix.run(0, f) == Abi.RETURN && prefix.runs == 1, prefix.runs);
    f.r[0] = savedR0;
    check("suffix mask pushed", MaskFrame.push(f, Abi.UNMASKED), f.faultMessage());
    f.mask = Abi.MASKED_UNINTERRUPTIBLE;
    SuffixK suffix = new SuffixK("maskSuffixK", "stale-result");
    if (!f.reserve(0, 1)) {
      throw new AssertionError("suffix reserve: " + f.faultMessage());
    }
    f.pushInfo(suffix.self);
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, "stale-result");
    TestHandler handler = new TestHandler("maskHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    externalWrite(tvX, "x1", trace);
    f.r[0] = "stale-result";
    int st = CatchStmFrame.frame().code.run(0, f);
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("restarting mask rolled back to ambient", f.mask == Abi.UNMASKED, f.mask);
    check("suspended as ApStack",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() instanceof ApStack,
        thunk.stateAcquire() + "/" + thunk.payload());
    ApStack ap = (ApStack) thunk.payload();
    check("suspended chunk holds mask plus suffix plus r0 seed bottom-first",
        ap.frameCount() == 3
            && ap.frames().get(0).info == MaskFrame.frame()
            && ap.frames().get(0).words.length == 1
            && ap.frames().get(0).words[0] == Abi.UNMASKED
            && ap.frames().get(1).info == suffix.self
            && ap.frames().get(2).info == StmCatchOps.R0Seed.frame()
            && ap.frames().get(2).refs.length == 1
            && "stale-result".equals(ap.frames().get(2).refs[0]),
        ap.frameCount());
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(thunk).self;
    g.mask = Abi.MASKED_INTERRUPTIBLE;
    Object clobberB = new Object();
    g.r[0] = clobberB;
    int rst = Dispatcher.run(g);
    check("resumed suffix returns the transported result",
        rst == Abi.DONE && "stale-result".equals(g.r[0]) && suffix.runs == 1
            && g.r[0] != clobberB,
        rst + "/" + g.r[0] + "/" + g.faultMessage());
    check("suffix observed the transported value, not resumer state",
        "stale-result".equals(suffix.sawR0) && suffix.sawR0 != clobberB, suffix.sawR0);
    check("suffix ran under the resuming mask",
        suffix.sawMask == Abi.MASKED_INTERRUPTIBLE, suffix.sawMask);
    check("captured mask restored on the suspended path", g.mask == Abi.UNMASKED, g.mask);
    check("prefix still once", prefix.runs == 1, prefix.runs);
  }

  /** R5R0SEED: the r0-transport seed frame contract (static, capture-free). */
  private static void r0SeedContract() {
    Info seed = StmCatchOps.R0Seed.frame();
    check("seed kind", seed.kind == Abi.RETURN_POINT, seed.kind);
    check("seed name", "<catch-stm-r0-seed>".equals(seed.name), seed.name);
    check("seed takes no register args", seed.wordArgs == 0 && seed.refArgs == 0,
        seed.wordArgs + "/" + seed.refArgs);
    check("seed carries one ref payload", seed.wordSlots == 0 && seed.refSlots == 1,
        seed.wordSlots + "/" + seed.refSlots);
    check("seed frame is a static singleton", seed == StmCatchOps.R0Seed.frame(), seed);
  }

  /**
   * R5R0SEED direct-update discriminator: no suffix above the {@code <update>},
   * so the inner chunk publishes just the r0 seed. A unique result {@code A}
   * (identity-compared) must reach the fresh {@code <update>} even though the
   * resumer's {@code r[0]} is clobbered with a distinct {@code B} before the
   * force; the prefix still runs exactly once.
   */
  private static void outerRestartR0SeedDirectUpdate() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    f.mask = Abi.UNMASKED;
    CountingBody prefix = new CountingBody("directPrefix", "prefix-value");
    Thunk thunk = new Thunk(prefix.self);
    Object savedR0 = f.r[0];
    Info savedNext = f.next;
    f.r[0] = thunk;
    check("thunk claimed", thunk.enter(f) == Abi.CONTINUE, f.faultMessage());
    f.r[0] = savedR0;
    f.next = savedNext;
    check("prefix once", prefix.run(0, f) == Abi.RETURN && prefix.runs == 1, prefix.runs);
    f.r[0] = savedR0;
    // No suffix above the update: the inner chunk will hold only the r0 seed.
    Object resultA = new Object();
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, resultA);
    TestHandler handler = new TestHandler("directHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    check("protected installed A in r0", f.r[0] == resultA, f.r[0]);
    externalWrite(tvX, "x1", trace);
    int st = CatchStmFrame.frame().code.run(0, f);
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("suffix-free chunk publishes an ApStack",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() instanceof ApStack,
        thunk.stateAcquire() + "/" + thunk.payload());
    ApStack ap = (ApStack) thunk.payload();
    check("seed-only chunk carries A by identity",
        ap.frameCount() == 1
            && ap.frames().get(0).info == StmCatchOps.R0Seed.frame()
            && ap.frames().get(0).refs.length == 1
            && ap.frames().get(0).refs[0] == resultA,
        ap.frameCount());
    st = outer.self.code.run(0, f);
    check("outer action returns", st == Abi.RETURN && "outer-done".equals(f.r[0]), f.r[0]);
    st = AtomicallyFrame.frame().code.run(0, f);
    check("outer restart commits", st == Abi.RETURN && f.currentTxn == null, st);
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(thunk).self;
    g.mask = Abi.UNMASKED;
    Object clobberB = new Object();
    g.r[0] = clobberB;
    int rst = Dispatcher.run(g);
    check("direct update resumption returns A, not resumer state",
        rst == Abi.DONE && g.r[0] == resultA && g.r[0] != clobberB,
        rst + "/" + g.r[0] + "/" + g.faultMessage());
    check("prefix still once after resumption", prefix.runs == 1, prefix.runs);
    check("updatee now indirects to A",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() == resultA,
        thunk.payload());
  }

  /**
   * R5R0SEED suffix-forward discriminator with identity-strength values: the
   * suspended suffix asserts the incoming {@code r[0]} is the unique result
   * {@code A} and forwards it untouched (no Java-field overwrite); the
   * resumer's {@code r[0]} is clobbered with a distinct {@code B} before the
   * force; the prefix still runs exactly once.
   */
  private static void outerRestartR0SeedSuffixForwardsUnique() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TestAction outer =
        new TestAction("outerAction", tvX, tvY, new Object[] {"outer-write"}, "outer-done");
    check("atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outer.self)), f.faultMessage());
    StmTxn outerTxn = f.currentTxn;
    outerTxn.read(tvX);
    f.mask = Abi.UNMASKED;
    CountingBody prefix = new CountingBody("uniquePrefix", "prefix-value");
    Thunk thunk = new Thunk(prefix.self);
    Object savedR0 = f.r[0];
    Info savedNext = f.next;
    f.r[0] = thunk;
    check("thunk claimed", thunk.enter(f) == Abi.CONTINUE, f.faultMessage());
    f.r[0] = savedR0;
    f.next = savedNext;
    check("prefix once", prefix.run(0, f) == Abi.RETURN && prefix.runs == 1, prefix.runs);
    f.r[0] = savedR0;
    Object resultA = new Object();
    SuffixK suffix = new SuffixK("uniqueSuffixK", resultA);
    if (!f.reserve(0, 1)) {
      throw new AssertionError("suffix reserve: " + f.faultMessage());
    }
    f.pushInfo(suffix.self);
    TestAction prot = new TestAction(
        "protAction", tvX, tvY, new Object[] {"stale-write"}, resultA);
    TestHandler handler = new TestHandler("uniqueHandler", null, null, null);
    check("catchSTM pushed", CatchStmFrame.push(
        f, Pap.ofFunction(prot.self), Pap.ofFunction(handler.self)), f.faultMessage());
    Stm.enterNullaryAction(f, Pap.ofFunction(prot.self));
    prot.self.code.run(0, f);
    check("protected installed A in r0", f.r[0] == resultA, f.r[0]);
    externalWrite(tvX, "x1", trace);
    int st = CatchStmFrame.frame().code.run(0, f);
    check("outer restart re-enters atomically action",
        st == Abi.CONTINUE && f.next == outer.self, st);
    check("suspended as ApStack",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() instanceof ApStack,
        thunk.stateAcquire() + "/" + thunk.payload());
    ApStack ap = (ApStack) thunk.payload();
    check("chunk holds suffix plus seed with A by identity",
        ap.frameCount() == 2
            && ap.frames().get(0).info == suffix.self
            && ap.frames().get(1).info == StmCatchOps.R0Seed.frame()
            && ap.frames().get(1).refs.length == 1
            && ap.frames().get(1).refs[0] == resultA,
        ap.frameCount());
    Fiber g = fiber();
    g.pushInfo(Stop.frame(0, 1));
    g.next = new EnterThunk(thunk).self;
    g.mask = Abi.UNMASKED;
    Object clobberB = new Object();
    g.r[0] = clobberB;
    int rst = Dispatcher.run(g);
    check("resumed suffix forwards A by identity",
        rst == Abi.DONE && g.r[0] == resultA && suffix.runs == 1 && suffix.sawR0 == resultA
            && g.r[0] != clobberB && suffix.sawR0 != clobberB,
        rst + "/" + g.r[0] + "/" + g.faultMessage());
    check("prefix still once after resumption", prefix.runs == 1, prefix.runs);
    check("updatee now indirects to A",
        thunk.stateAcquire() == Thunk.INDIRECTION && thunk.payload() == resultA,
        thunk.payload());
  }

  /**
   * Range-unwind regression (T2411): a USER raise from inside
   * {@code atomically (catchSTM action handler)} must enter the STM handler
   * through the real {@code Fiber.raise} range pre-pass (non-checking) or
   * the dispatcher frame-by-frame loop (checking), never reach the outer
   * {@code catch#} below the atomically frame. The fused
   * {@code pushRefFrame} installs wrote the slots without recording the
   * SPECIAL frame on the range-unwind side stack, so the pre-pass
   * bulk-cleared the catchSTM frame (and refused the push outright in
   * checking mode); the direct-{@code unwind} probes above cannot see it.
   */
  private static void rangeUnwindSync(boolean checking) {
    String tag = checking ? "range-checking" : "range-normal";
    List<String> trace = new ArrayList<>();
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, checking);
    pushStop(f);
    CatchAll outer = new CatchAll();
    check(tag + " outer catch installed",
        CatchFrame.push(f, outer.self, Abi.UNMASKED), f.faultMessage());
    pushPopCatch(f, tag + " catch pop installed");
    TVar tvA = new TVar("a0", trace);
    TVar tvR = new TVar("r0", trace);
    TVar tvW = new TVar("w0", trace);
    TVar tvH = new TVar("h0", trace);
    TestAction outerAction = new TestAction(tag + "Outer", null, null, new Object[0], "outer-done");
    check(tag + " atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outerAction.self)), f.faultMessage());
    StmTxn parent = f.currentTxn;
    parent.read(tvA);
    TestHandler handler = new TestHandler(tag + "Handler", tvH, "handler-write", "handler-result");
    handler.captureSnapshot = true;
    Object payload = new Object();
    RaisingAction action =
        new RaisingAction(tag + "Action", tvR, tvW, "aborted-write", HsException.USER, payload);
    check(tag + " catchSTM pushed",
        CatchStmFrame.push(f, Pap.ofFunction(action.self), Pap.ofFunction(handler.self)),
        f.faultMessage());
    f.next = action.self;
    int st = Dispatcher.run(f);
    check(tag + " run completes", st == Abi.DONE, st + "/" + f.faultMessage());
    check(tag + " stm handler entered once", handler.runs == 1, handler.runs);
    check(tag + " handler saw payload", handler.sawEx == payload, handler.sawEx);
    check(tag + " outer catch not installed", outer.sawEx == null, outer.sawEx);
    check(tag + " result is handler result", "handler-result".equals(f.r[0]), f.r[0]);
    check(tag + " parent committed away", f.currentTxn == null, f.currentTxn);
    check(tag + " child reads retained in parent",
        handler.readsAtHandler != null && handler.readsAtHandler.containsKey(tvR),
        handler.readsAtHandler);
    check(tag + " child writes discarded, handler write kept",
        handler.writesAtHandler != null && !handler.writesAtHandler.containsKey(tvW)
            && "handler-write".equals(handler.writesAtHandler.get(tvH)),
        handler.writesAtHandler);
    check(tag + " handler write published", "handler-write".equals(tvH.readRaw()), tvH.readRaw());
    check(tag + " aborted write never published", "w0".equals(tvW.readRaw()), tvW.readRaw());
  }

  /**
   * Rerun-boundary success: attempt 1 fails child validation, so the commit
   * takes {@link StmCatchOps#rerun} (the second fused-push site) and attempt
   * 2 raises USER. The rerun-pushed frame must be recorded exactly like the
   * initial push, or the range pre-pass bulk-clears it on attempt 2.
   */
  private static void rangeUnwindRerunBoundary() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    CatchAll outer = new CatchAll();
    check("rerun-range outer catch installed",
        CatchFrame.push(f, outer.self, Abi.UNMASKED), f.faultMessage());
    pushPopCatch(f, "rerun-range catch pop installed");
    TVar tvX = new TVar("x0", trace);
    TVar tvY = new TVar("y0", trace);
    TVar tvH = new TVar("h0", trace);
    TestAction outerAction = new TestAction("rerunRangeOuter", null, null, new Object[0], "outer-done");
    check("rerun-range atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outerAction.self)), f.faultMessage());
    StmTxn parent = f.currentTxn;
    TestHandler handler = new TestHandler("rerunRangeHandler", tvH, "handler-write", "handler-result");
    handler.captureSnapshot = true;
    Object payload = new Object();
    FlakyAction flaky = new FlakyAction("rerunRangeAction", tvX, tvY, trace, payload);
    Pap actionPap = Pap.ofFunction(flaky.self);
    check("rerun-range catchSTM pushed",
        CatchStmFrame.push(f, actionPap, Pap.ofFunction(handler.self)), f.faultMessage());
    check("rerun-range action entered",
        Stm.enterNullaryAction(f, actionPap) == Abi.CONTINUE && f.next == flaky.self, f.next);
    int st = Dispatcher.run(f);
    check("rerun-range run completes", st == Abi.DONE, st + "/" + f.faultMessage());
    check("rerun-range action ran twice", flaky.runs == 2, flaky.runs);
    check("rerun-range stm handler entered once", handler.runs == 1, handler.runs);
    check("rerun-range handler saw payload", handler.sawEx == payload, handler.sawEx);
    check("rerun-range outer catch not installed", outer.sawEx == null, outer.sawEx);
    check("rerun-range child reads retained",
        handler.readsAtHandler != null && handler.readsAtHandler.containsKey(tvX),
        handler.readsAtHandler);
    check("rerun-range attempt writes discarded, handler write kept",
        handler.writesAtHandler != null && !handler.writesAtHandler.containsKey(tvY)
            && "handler-write".equals(handler.writesAtHandler.get(tvH)),
        handler.writesAtHandler);
    check("rerun-range handler write published", "handler-write".equals(tvH.readRaw()), tvH.readRaw());
    check("rerun-range aborted writes never published", "y0".equals(tvY.readRaw()), tvY.readRaw());
  }

  /**
   * Retry bypass through the range pre-pass: {@code retry#} must skip the
   * STM handler (abort/read-retention still apply: parent restored, child
   * reads retained, child writes discarded) and propagate past the outer
   * {@code catch#} without installing it. Fixture mirrors
   * {@link #retryBypass} but drives {@code f.raise} itself (range walk to
   * the recorded catch below), not a direct frame {@code unwind} call.
   */
  private static void rangeUnwindRetryBypasses() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    Info stop = pushStop(f);
    CatchAll outer = new CatchAll();
    check("retry-range outer catch installed",
        CatchFrame.push(f, outer.self, Abi.UNMASKED), f.faultMessage());
    TVar tvR = new TVar("r0", trace);
    TVar tvW = new TVar("w0", trace);
    StmTxn parent = new StmTxn(trace);
    f.currentTxn = parent;
    RaisingAction action =
        new RaisingAction("retryRangeAction", tvR, tvW, "aborted-write", HsException.STM_RETRY, null);
    TestHandler handler = new TestHandler("retryRangeHandler", null, null, null);
    check("retry-range catchSTM pushed",
        CatchStmFrame.push(f, Pap.ofFunction(action.self), Pap.ofFunction(handler.self)),
        f.faultMessage());
    f.next = action.self;
    int st = action.self.code.run(0, f);
    check("retry-range raise armed", st == Abi.RAISE && f.topInfo() == CatchFrame.frame(), st);
    check("retry-range handler bypassed", handler.runs == 0, handler.runs);
    check("retry-range parent restored", f.currentTxn == parent, f.currentTxn);
    check("retry-range reads retained", parent.readsSnapshot().containsKey(tvR),
        parent.readsSnapshot());
    check("retry-range writes discarded", !parent.writesSnapshot().containsKey(tvW),
        parent.writesSnapshot());
    check("retry-range still armed",
        f.raised != null && HsException.STM_RETRY.equals(f.raised.tag()), f.raised);
    int ost = CatchFrame.frame().code.unwind(f);
    check("retry-range propagates past outer catch", ost == Abi.RAISE, ost);
    check("retry-range outer handler not installed", outer.sawEx == null, outer.sawEx);
    check("retry-range tag preserved past outer catch",
        f.raised != null && HsException.STM_RETRY.equals(f.raised.tag()), f.raised);
    check("retry-range stop reached", f.topInfo() == stop, f.topInfo());
  }

  /**
   * Async/outer bypass through the real async walk: asynchronous delivery
   * inside a catchSTM child must bypass the STM handler (reads retained in
   * the parent, writes discarded), abort the enclosing atomically
   * transaction, and deliver the payload to the outer {@code catch#} below
   * it. Mirrors {@link #asyncBypass} with an atomically frame present.
   */
  private static void rangeUnwindAsyncBypassesToOuter() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    pushStop(f);
    CatchAll outer = new CatchAll();
    check("async-range outer catch installed",
        CatchFrame.push(f, outer.self, Abi.UNMASKED), f.faultMessage());
    TVar tvR = new TVar("r0", trace);
    TVar tvW = new TVar("w0", trace);
    TestAction outerAction = new TestAction("asyncRangeOuter", null, null, new Object[0], "outer-done");
    check("async-range atomically pushed",
        AtomicallyFrame.push(f, Pap.ofFunction(outerAction.self)), f.faultMessage());
    StmTxn parent = f.currentTxn;
    RaisingAction action =
        new RaisingAction("asyncRangeAction", tvR, tvW, "async-aborted", HsException.USER, null);
    TestHandler stmHandler = new TestHandler("asyncRangeHandler", null, null, null);
    check("async-range catchSTM pushed",
        CatchStmFrame.push(f, Pap.ofFunction(action.self), Pap.ofFunction(stmHandler.self)),
        f.faultMessage());
    // Record the child's reads/writes without raising (the raise below is
    // the async delivery itself, armed directly like asyncBypass).
    Stm.readTVar(f, tvR);
    Stm.writeTVar(f, tvW, "async-aborted");
    Object payload = new Object();
    f.raised = new HsException(HsException.USER, payload);
    f.deliveringAsync = true;
    int st = AsyncUnwind.run(f);
    check("async-range delivery reaches outer catch", st == Abi.CONTINUE && f.next == outer.self, st);
    check("async-range stm handler bypassed", stmHandler.runs == 0, stmHandler.runs);
    check("async-range payload to outer catch", f.r[0] == payload, f.r[0]);
    check("async-range outer catch saw payload pending install", outer.sawEx == null, outer.sawEx);
    check("async-range atomically aborted", f.currentTxn == null, f.currentTxn);
    check("async-range reads retained in parent", parent.readsSnapshot().containsKey(tvR),
        parent.readsSnapshot());
    check("async-range writes discarded", !parent.writesSnapshot().containsKey(tvW),
        parent.writesSnapshot());
    check("async-range delivery cleared", !f.deliveringAsync, f.deliveringAsync);
  }

  /** HIGH2: large-log validation holds the ordered set with bounded host stack. */
  private static void largeLogValidateBounded() {
    List<String> trace = new ArrayList<>();
    int n = 20000;
    List<TVar> tvs = new ArrayList<>(n);
    StmTxn txn = new StmTxn(trace);
    for (int i = 0; i < n; i++) {
      TVar tv = new TVar("v" + i, trace);
      tvs.add(tv);
      txn.read(tv);
    }
    check("large validate passes", txn.validate(), n);
    TVar far = tvs.get(n - 1);
    TVar.Snapshot expected = far.snapshot();
    List<TVar.Watch> deferred = new ArrayList<>();
    far.commitLock.lock();
    boolean bumped;
    try {
      bumped = far.applyWriteLocked(expected.version, "bump", deferred);
    } finally {
      far.commitLock.unlock();
    }
    TVar.wakeDeferred(deferred, trace);
    check("far-end bump applied", bumped, far);
    check("large validate detects far-end conflict", !txn.validate(), n);
  }

  /** HIGH2: large-log nested commit merges and the merged log commits bounded. */
  private static void largeLogCommitChildBounded() {
    List<String> trace = new ArrayList<>();
    Fiber f = fiber();
    int n = 20000;
    StmTxn parent = new StmTxn(trace);
    List<TVar> tvs = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      tvs.add(new TVar("w" + i, trace));
    }
    StmTxn child = parent.beginOrElse();
    for (TVar tv : tvs) {
      child.read(tv);
    }
    for (int i = 0; i < n; i += 2) {
      child.write(tvs.get(i), "c" + i);
    }
    check("large commitChild merges",
        parent.commitChildEx(child) == StmTxn.ChildCommit.MERGED, n);
    check("large merged parent commits",
        parent.finish(f, false) == StmTxn.Outcome.COMMITTED, trace);
    check("large write published", "c0".equals(tvs.get(0).readRaw()), tvs.get(0).readRaw());
  }

  public static void main(String[] args) {
    frameContract();
    pushOutsideAtomically();
    pushReserveFailure();
    nestedCommitSuccess();
    nestedCommitUnliftedResult();
    validationFailureRerunsFresh();
    condemnedChildRerunsFresh();
    syncExceptionAbortsToHandler();
    // Range-unwind reproducers first: on the pre-fix RTS these fail here
    // (handler skipped by the range pre-pass) instead of being masked by
    // the older retry/async bypass probes below.
    rangeUnwindSync(false);
    rangeUnwindSync(true);
    rangeUnwindRerunBoundary();
    rangeUnwindRetryBypasses();
    rangeUnwindAsyncBypassesToOuter();
    retryBypass();
    asyncBypass();
    atomicallyUnwindValid();
    atomicallyUnwindInvalid();
    atomicallyUnwindCondemned();
    atomicallyUnwindNullRaised();
    atomicallyRetryUnchanged();
    commitChildParentUntouchedOnFailure();
    staleParentDiscriminatesOuterRestart();
    staleParentOuterRestartReentersAtomically();
    condemnedParentOuterRestarts();
    staleGrandparentEmptyMidOuterRestarts();
    condemnedGrandparentOuterRestarts();
    threeLevelFreshMergeCommits();
    staleParentOuterRestartUnwindsSemantically();
    outerRestartNestedUpdatesSeeded();
    outerRestartMaskSuspendedAndRestarting();
    r0SeedContract();
    outerRestartR0SeedDirectUpdate();
    outerRestartR0SeedSuffixForwardsUnique();
    largeLogValidateBounded();
    largeLogCommitChildBounded();
    System.out.println("catch-stm-cases " + passed);
  }
}
