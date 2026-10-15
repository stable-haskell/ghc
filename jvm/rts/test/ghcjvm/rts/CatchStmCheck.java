// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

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
      f.r[0] = result;
      return Abi.RETURN;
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
   * R5FIX2 semantic-unwind integration: like
   * {@link #staleParentOuterRestartReentersAtomically} but the frames between
   * {@code atomically#} and {@code catchSTM#} carry rollback state — a
   * {@code catch#} frame, two mask frames, and an UPDATE frame for a claimed
   * thunk with a parked waiter. The outer restart must restore the ambient
   * mask through every mask-carrying frame, drop the catch handler WITHOUT
   * installing it, revert the blackhole (owner cleared) and wake the waiter,
   * then re-enter the atomically action under a fresh transaction and commit.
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
    Thunk thunk = new Thunk(new ConstThunkBody("thunk-value").self);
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
    Fiber waiter = fiber();
    waiter.r[0] = thunk;
    int wst = thunk.enter(waiter);
    check("waiter parks on the blackhole",
        wst == Abi.BLOCK && waiter.blockedOn == thunk && waiter.state == FiberState.BLOCKED, wst);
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
    check("mask restored through mask/catch frames", f.mask == Abi.UNMASKED, f.mask);
    check("catch handler never installed", catchAll.sawEx == null, catchAll.sawEx);
    check("blackhole reverted with owner cleared",
        thunk.stateAcquire() == Thunk.UNEVALUATED && thunk.blackholeOwner() == null,
        thunk.stateAcquire());
    check("waiter woken to retry enter",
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
    // Ownership handoff completed: the woken waiter can claim the reverted thunk.
    waiter.r[0] = thunk;
    int wst2 = thunk.enter(waiter);
    check("woken waiter takes over the reverted thunk",
        wst2 == Abi.CONTINUE && thunk.blackholeOwner() == waiter, wst2);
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
    largeLogValidateBounded();
    largeLogCommitChildBounded();
    System.out.println("catch-stm-cases " + passed);
  }
}
