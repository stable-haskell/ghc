// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/** D-041 actual MVar/Thunk/Dispatcher checks; execution remains separately admitted. */
public final class MVarPutRegisterCheck {
  private MVarPutRegisterCheck() {}
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++;
  }

  private static Fiber fiber(boolean checking, int refs) {
    Fiber f = new Fiber(1000, 1000, checking);
    f.pushInfo(Stop.frame(0, refs));
    return f;
  }

  private static boolean empty(Fiber f) {
    return Arrays.stream(f.r).allMatch(value -> value == null);
  }

  private static void stage(Fiber f, MVar m, Object value) {
    f.clearResultBank();
    f.r[0] = m;
    f.r[1] = value;
    f.next = MVarPutResume.frame();
  }

  private static RootSnapshot.FiberRoots roots(Fiber f) throws Exception {
    return new RootSnapshot.Builder().addFiber(f).build().fibers().getFirst();
  }

  private static void immediateAndTry() throws Exception {
    MVar m = new MVar();
    Object first = new Object();
    Object rejected = new Object();
    Fiber f = fiber(true, 0);
    stage(f, m, first);
    check("immediate put", m.put(f) == Abi.CONTINUE && m.peekTrace() == first);
    check("immediate consumes VOID staging", empty(f));
    check("completed resume does not repeat put", Dispatcher.run(f) == Abi.DONE && m.peekTrace() == first);
    stage(f, m, rejected);
    check("failed tryPut flag", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 0);
    check("failed tryPut consumes rejected payload", empty(f) && m.peekTrace() == first);
    RootSnapshot.FiberRoots completed = roots(f);
    check("completed snapshot has no staging roots", completed.resume.refs[0] == null
        && completed.resume.refs[1] == null);
    Fiber reader = fiber(true, 1);
    reader.next = ContinueResume.frame();
    check("read preserves cell", m.read(reader) == Abi.CONTINUE && reader.r[0] == first && m.isFull());
    check("take returns exact first value", m.take(reader) == Abi.CONTINUE && reader.r[0] == first && m.isEmpty());
    stage(f, m, rejected);
    check("successful tryPut flag", m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1);
    check("successful tryPut consumes staging", empty(f) && m.peekTrace() == rejected);
    Fiber invalid = fiber(true, 0);
    invalid.r[0] = first;
    check("invalid pending marker faults", MVarPutResume.frame().code.run(0, invalid) == Abi.FAULT);
  }

  private static void queuedAndWakeFirst() throws Exception {
    MVar m = new MVar();
    Object first = new Object();
    Object second = new Object();
    Fiber filler = fiber(true, 0);
    stage(filler, m, first);
    check("fill", m.put(filler) == Abi.CONTINUE);
    Fiber putter = fiber(true, 0);
    stage(putter, m, second);
    check("full put parks", Dispatcher.run(putter) == Abi.BLOCK && m.waiters() == 1);
    Object token = putter.waitToken;
    check("pending extent and payload", putter.r[0] == m && putter.r[1] == second
        && putter.liveExtentViolation(MVarPutResume.frame()) == null);
    RootSnapshot.FiberRoots pending = roots(putter);
    check("pending snapshot roots both inputs", pending.liveRefArgs == 2
        && pending.rRegs[0] == m && pending.rRegs[1] == second
        && pending.resume.refs[0] == m && pending.resume.refs[1] == second);
    Fiber taker = fiber(true, 1);
    taker.next = ContinueResume.frame();
    check("take consumes first and publishes second", m.take(taker) == Abi.CONTINUE
        && taker.r[0] == first && m.peekTrace() == second);
    check("wake consumes staging before runnable", empty(putter) && putter.state == FiberState.READY);
    check("wake-first cancellation LOST", m.cancel(putter, token) == CancelResult.LOST);
    RootSnapshot.FiberRoots completed = roots(putter);
    check("wake-first completed snapshot", completed.resume.refs[0] == null && completed.resume.refs[1] == null);
    check("put resumes into zero-ref continuation", Dispatcher.run(putter) == Abi.DONE && empty(putter));
    check("put not repeated", m.take(taker) == Abi.CONTINUE && taker.r[0] == second && m.isEmpty());
  }

  private static final class Handler extends Code {
    final Info entry = Info.block(this, 0, Abi.FUNCTION, "put-catch", 0, 1, 0, 0);
    boolean caught;
    @Override public Info info(int label) { return entry; }
    @Override public int run(int label, Fiber f) {
      caught = true;
      f.clearResultBank();
      return Abi.DONE;
    }
  }

  private static final class PutBody extends Code {
    final MVar m;
    final Object payload;
    final Object result = new Object();
    final Info entry = Info.thunk(this, 0, "pending-put-thunk");
    final Info suffix = Info.block(this, 1, Abi.RETURN_POINT, "after-put", 0, 0, 0, 0);
    int prefixes;
    int suffixes;
    PutBody(MVar m, Object payload) { this.m = m; this.payload = payload; }
    @Override public Info info(int label) { return label == 0 ? entry : suffix; }
    @Override public int run(int label, Fiber f) {
      if (label == 1) {
        f.popR();
        suffixes++;
        f.r[0] = result;
        return Abi.RETURN;
      }
      prefixes++;
      if (!f.reserve(0, 1)) { return f.reserveFailed(); }
      f.pushInfo(suffix);
      stage(f, m, payload);
      int status = m.put(f);
      return status == Abi.CONTINUE ? Abi.RETURN : status;
    }
  }

  private static void cancellationApStack(boolean wakeFirst) throws Exception {
    MVar m = new MVar();
    Object first = new Object();
    Object second = new Object();
    Fiber filler = fiber(true, 0);
    stage(filler, m, first);
    check("async fill", m.put(filler) == Abi.CONTINUE);
    PutBody body = new PutBody(m, second);
    Thunk thunk = new Thunk(body.entry);
    // Direct catch cleanup is outside this seam; check extent explicitly at
    // the put boundary, and use checked dispatch for the AP_STACK resumer.
    Scheduler scheduler = new Scheduler(1);
    Fiber owner = scheduler.newFiber(0);
    owner.yieldToScheduler = false;
    owner.pushInfo(Stop.frame(0, 1));
    Handler handler = new Handler();
    check("catch reserve", CatchFrame.push(owner, handler.entry, Abi.UNMASKED));
    owner.r[0] = thunk;
    check("real thunk entry", thunk.enter(owner) == Abi.CONTINUE);
    check("real thunk parks in put", Dispatcher.run(owner) == Abi.BLOCK && body.prefixes == 1
        && owner.liveExtentViolation(MVarPutResume.frame()) == null);
    Object token = owner.waitToken;
    Fiber taker = fiber(true, 1);
    taker.next = ContinueResume.frame();
    if (wakeFirst) {
      check("async wake first", m.take(taker) == Abi.CONTINUE && taker.r[0] == first);
      check("async wake consumes pending operation", empty(owner) && m.peekTrace() == second);
    }
    CancelResult cancelled = owner.clearBlockForAsync();
    check("exact cancellation winner", cancelled == (wakeFirst ? CancelResult.LOST : CancelResult.REMOVED));
    check("cancel does not put", wakeFirst || (owner.r[0] == m && owner.r[1] == second && m.peekTrace() == first));
    owner.deliveringAsync = true;
    owner.raised = new HsException(HsException.USER, new Object());
    check("actual async UPDATE unwind", Dispatcher.run(owner) == Abi.DONE && handler.caught
        && thunk.payload() instanceof ApStack && body.suffixes == 0);
    ApStack suspension = (ApStack) thunk.payload();
    ApStack.FrameSnap captured = suspension.frames().getLast();
    check("AP_STACK preserves pending versus completed operation", captured.info == AsyncResume.frame()
        && captured.refs[0] == (wakeFirst ? null : m)
        && captured.refs[1] == (wakeFirst ? null : second)
        && captured.refs[Abi.REGISTER_CAPACITY] == MVarPutResume.frame());
    Fiber resume = fiber(true, 1);
    resume.r[0] = thunk;
    check("real AP_STACK entry", thunk.enter(resume) == Abi.CONTINUE);
    int status = Dispatcher.run(resume);
    if (!wakeFirst) {
      check("cancelled put requeues on reforce", status == Abi.BLOCK && m.waiters() == 1
          && resume.r[0] == m && resume.r[1] == second && body.prefixes == 1);
      check("requeue preserves first value", m.take(taker) == Abi.CONTINUE
          && taker.r[0] == first && m.peekTrace() == second);
      status = Dispatcher.run(resume);
    }
    check("reforce completes exactly once", status == Abi.DONE && resume.r[0] == body.result
        && body.prefixes == 1 && body.suffixes == 1 && thunk.payload() == body.result);
    check("one payload conserved", m.take(taker) == Abi.CONTINUE && taker.r[0] == second && m.isEmpty());
    Fiber shared = fiber(true, 1);
    shared.r[0] = thunk;
    int entered = thunk.enter(shared);
    shared.next = shared.topInfo();
    check("shared result no replay", entered == Abi.RETURN
        && Dispatcher.run(shared) == Abi.DONE && shared.r[0] == body.result
        && body.prefixes == 1 && body.suffixes == 1);
    check("original waiter token retired", m.cancel(owner, token) == CancelResult.LOST);
  }

  public static void main(String[] args) throws Exception {
    immediateAndTry();
    queuedAndWakeFirst();
    cancellationApStack(false);
    cancellationApStack(true);
    System.out.println("MVarPutRegisterCheck PASS " + checks);
  }
}
