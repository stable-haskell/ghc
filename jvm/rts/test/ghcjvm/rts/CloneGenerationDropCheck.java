// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Triad for generation-bound clone failure delivery, clone forward-drop
 * terminal handling, and stale TopHandler main keys (retained-author fixes
 * for the c0266bd15 review findings P1/P2/P3):
 *
 * <ul>
 *   <li>P1 regression: a clone delivery failure posted to the requester is
 *       bound to the requesting generation captured at send time; if the
 *       requester shell is recycled before the owner applies the post, the
 *       replacement occupant is never raised. Positive: the same failure
 *       on the live generation still raises the parked requester with the
 *       legacy blockedIndefinitelyOnMVar payload. Negative: recycling
 *       before the failure is even posted delivers nothing at all.
 *   <li>P2 regression: a bad-capability forward-drop of a pinned clone
 *       request releases the send-leg pin and fails the captured
 *       requester instead of stranding it. Positive: an owner-applied
 *       clone still delivers and releases its pin. Negative: repeated
 *       drops of one request release exactly one pin and post exactly
 *       one failure.
 *   <li>P3 regression: a TopHandler weak whose ThreadId key generation
 *       was authentic-retired (and whose shell was recycled) reads null,
 *       never the replacement fiber. Positive/negative: live keys still
 *       resolve to their fiber before and after stale-key reads.
 * </ul>
 *
 * Recycles here are synthetic shell reuses (retire the authentic holder,
 * install a fresh holder object on the same fiber): the generation
 * identity under test is holder-object identity, which the real
 * scheduler checkout path in ThreadIdLifetimeCheck already covers.
 * Uses only pre-fix APIs, so the regression legs fail on the unfixed tree.
 */
public final class CloneGenerationDropCheck {
  private CloneGenerationDropCheck() {}

  private static int failures;
  private static final Info SNAPSHOT_INFO =
      Info.constructor("ghc-internal:GHC.Internal.Stack.CloneStack.StackSnapshot", 1,
          new byte[] {Abi.REP_REF});

  private interface Case { void run() throws Throwable; }

  private static void run(String name, Case c) {
    try {
      c.run();
    } catch (Throwable t) {
      failures++;
      System.out.println("FAIL " + name + ": threw " + t);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber(Scheduler sched, int id) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 1));
    f.scheduler = sched;
    f.capId = sched == null ? -1 : 0;
    f.id = id;
    return f;
  }

  private static void corrupt(Fiber f) {
    if (!f.reserve(0, 1)) {
      throw new AssertionError("reserve");
    }
    f.pushR(new Object());
  }

  private static ThreadId freshHolder(Fiber f) throws Exception {
    var ctor = ThreadId.class.getDeclaredConstructor(Fiber.class);
    ctor.setAccessible(true);
    return ctor.newInstance(f);
  }

  private static void retire(ThreadId h) {
    synchronized (RtsLock.LOCK) {
      h.retire(0, 0, false, null, 0L, 0L);
    }
  }

  /** Synthetic recycle: retire the current holder, install a replacement generation. */
  private static ThreadId recycleShell(Fiber f) throws Exception {
    ThreadId old = f.threadId;
    if (old != null) {
      retire(old);
    }
    ThreadId neu = freshHolder(f);
    f.threadId = neu;
    f.blockedOn = null;
    f.waitToken = null;
    f.raised = null;
    f.state = FiberState.READY;
    return neu;
  }

  private static boolean raisedOn(Message msg, Fiber r) {
    return msg instanceof MessageThrowTo th && th.target() == r && th.sender() == r
        && th.maskAware() && th.exception() != null
        && th.exception().payload() == RtsExceptions.blockedIndefinitelyOnMVar();
  }

  private static long countThrowTos(Scheduler s) {
    long n = 0;
    for (Message m : s.caps.get(0).inbox) {
      if (m instanceof MessageThrowTo) {
        n++;
      }
    }
    return n;
  }

  private static Object takeBack(MVar mv) {
    Fiber reader = new Fiber(50_000, 1024, false);
    reader.r[0] = null;
    return mv.take(reader) == Abi.CONTINUE ? reader.r[0] : null;
  }

  private static boolean isBoxed(Object v) {
    return v instanceof Con.R1 r1 && r1.info == SNAPSHOT_INFO
        && r1.r0 instanceof StackClone.Snapshot s && s.framesBottomFirst().size() == 1;
  }

  private static void parkOn(Fiber f, MVar mv) {
    f.next = ContinueResume.frame();
    if (mv.take(f) != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup failed");
    }
  }

  private static StackClone.CloneRequest sendAndPoll(
      Scheduler s, Fiber requester, Fiber target, MVar mv) {
    Object stable = StablePtrOps.make(mv);
    int st;
    try {
      st = StackClone.sendCloneStackMessageOrFault(
          requester, ThreadId.forFiber(target), stable, SNAPSHOT_INFO);
    } finally {
      StablePtrOps.free(stable);
    }
    if (st != Abi.RETURN) {
      throw new AssertionError("send st=" + st + " fault=" + requester.faultMessage());
    }
    Message m = s.caps.get(0).inbox.pollFirst();
    if (!(m instanceof MessageWakeup w)
        || !(w.token() instanceof StackClone.CloneRequest req)) {
      throw new AssertionError("expected clone wakeup, got " + m);
    }
    return req;
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    run("p1-regression", CloneGenerationDropCheck::p1DelayedPostAfterRecycle);
    run("p1-positive", CloneGenerationDropCheck::p1SameGenerationDelivers);
    run("p1-negative", CloneGenerationDropCheck::p1RecycleBeforeFailure);
    run("p2-regression", CloneGenerationDropCheck::p2BadCapDropTerminal);
    run("p2-positive", CloneGenerationDropCheck::p2OwnerDeliverReleasesPin);
    run("p2-negative", CloneGenerationDropCheck::p2RepeatedDropSpendsOnce);
    run("duplicate-delivery", CloneGenerationDropCheck::cannotDeliverDroppedClone);
    run("forged-holder", CloneGenerationDropCheck::forgedHolderRefused);
    run("lazy-memo", CloneGenerationDropCheck::directRequestKeepsOriginalHolder);
    run("p3-regression", CloneGenerationDropCheck::p3RetiredMainKeyReadsNull);
    if (failures != 0) {
      System.out.println("clone-generation-drop-check FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("clone-generation-drop-check ok");
  }

  // ---------------------------------------------------------- P1: StackClone

  private static void p1DelayedPostAfterRecycle() throws Throwable {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = fiber(s, 1);
      Fiber requester = fiber(s, 2);
      ThreadId.forFiber(requester);
      MVar reply = new MVar();
      parkOn(requester, reply);
      StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
      check("p1reg: send pins target", target.holderPins == 1, "pins=" + target.holderPins);
      corrupt(target);
      boolean ok = StackClone.deliverClone(target, req);
      check("p1reg: corrupt deliver false, pin spent, target unfaulted",
          !ok && target.holderPins == 0 && target.faultMessage() == null,
          "ok=" + ok + " pins=" + target.holderPins);
      check("p1reg: failure post queued for requester",
          raisedOn(s.caps.get(0).inbox.peekFirst(), requester),
          "inbox=" + s.caps.get(0).inbox);
      // The shell is recycled into a replacement generation before the
      // owner applies the delayed failure post.
      recycleShell(requester);
      s.caps.get(0).drainInbox();
      check("p1reg: replacement occupant never raised",
          requester.raised == null && requester.pendingAsyncCount() == 0
              && requester.faultMessage() == null,
          "raised=" + requester.raised + " pending=" + requester.pendingAsyncCount());
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void p1SameGenerationDelivers() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = fiber(s, 1);
      Fiber requester = fiber(s, 2);
      MVar reply = new MVar();
      parkOn(requester, reply);
      StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
      corrupt(target);
      boolean ok = StackClone.deliverClone(target, req);
      check("p1pos: corrupt deliver false, pin spent", !ok && target.holderPins == 0, "ok=" + ok);
      check("p1pos: legacy failure message contract kept",
          raisedOn(s.caps.get(0).inbox.peekFirst(), requester),
          "msg=" + s.caps.get(0).inbox.peekFirst());
      s.caps.get(0).drainInbox();
      check("p1pos: same-generation requester raised, block cancelled",
          reply.waiters() == 0 && requester.blockedOn == null
              && requester.state == FiberState.READY && requester.raised != null
              && requester.raised.payload() == RtsExceptions.blockedIndefinitelyOnMVar(),
          "state=" + requester.state + " raised=" + requester.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void p1RecycleBeforeFailure() throws Throwable {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    Fiber requester = fiber(s, 2);
    ThreadId.forFiber(requester);
    MVar reply = new MVar();
    StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
    recycleShell(requester);
    corrupt(target);
    boolean ok = StackClone.deliverClone(target, req);
    check("p1neg: stale-generation failure posts nothing",
        !ok && target.holderPins == 0 && s.caps.get(0).inbox.isEmpty(),
        "ok=" + ok + " inbox=" + s.caps.get(0).inbox);
    s.caps.get(0).drainInbox();
    check("p1neg: replacement occupant pristine after drain",
        requester.raised == null && requester.pendingAsyncCount() == 0
            && requester.faultMessage() == null && reply.isEmpty(),
        "raised=" + requester.raised + " pending=" + requester.pendingAsyncCount());
  }

  // ---------------------------------------------------------- P2: forward-drop

  private static void p2BadCapDropTerminal() {
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = fiber(s, 1);
      Fiber requester = fiber(s, 2);
      MVar reply = new MVar();
      parkOn(requester, reply);
      StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
      Message msg = new MessageWakeup(target, req);
      target.capId = 999;
      s.applyInboxMessage(s.caps.get(0), msg);
      check("p2reg: bad-cap drop releases pin", target.holderPins == 0,
          "pins=" + target.holderPins);
      check("p2reg: drop fails captured requester (legacy contract)",
          raisedOn(s.caps.get(0).inbox.peekFirst(), requester),
          "inbox=" + s.caps.get(0).inbox);
      s.caps.get(0).drainInbox();
      check("p2reg: requester raised, not stranded on reply MVar",
          reply.waiters() == 0 && requester.raised != null
              && requester.raised.payload() == RtsExceptions.blockedIndefinitelyOnMVar(),
          "waiters=" + reply.waiters() + " raised=" + requester.raised);
    } finally {
      s.unbindCarrier(0);
    }
  }

  private static void p2OwnerDeliverReleasesPin() {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    Fiber requester = fiber(s, 2);
    MVar reply = new MVar();
    StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
    s.applyInboxMessage(s.caps.get(0), new MessageWakeup(target, req));
    check("p2pos: owner deliver publishes + releases pin",
        target.holderPins == 0 && isBoxed(takeBack(reply)),
        "pins=" + target.holderPins);
    check("p2pos: successful deliver posts no failure",
        s.caps.get(0).inbox.isEmpty() && requester.faultMessage() == null,
        "inbox=" + s.caps.get(0).inbox);
  }

  private static void cannotDeliverDroppedClone() {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    Fiber requester = fiber(s, 2);
    MVar reply = new MVar();
    StackClone.CloneRequest req = sendAndPoll(s, requester, target, reply);
    target.capId = 999;
    s.applyInboxMessage(s.caps.get(0), new MessageWakeup(target, req));
    target.capId = 0;
    check("drop claims all terminal effects",
        !StackClone.deliverClone(target, req) && reply.isEmpty()
            && target.holderPins == 0 && countThrowTos(s) == 1,
        "a terminal clone still delivered a snapshot");
  }

  private static void forgedHolderRefused() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    ThreadId.forFiber(target);
    Object stable = StablePtrOps.make(new MVar());
    try {
      boolean refused = false;
      try {
        StackClone.sendCloneStackMessage(freshHolder(target), stable, SNAPSHOT_INFO);
      } catch (IllegalStateException expected) {
        refused = true;
      }
      check("non-canonical target rejected before publication",
          refused && target.holderPins == 0 && s.caps.get(0).inbox.isEmpty(),
          "forged target reached scheduler");
    } finally {
      StablePtrOps.free(stable);
    }
  }

  private static void directRequestKeepsOriginalHolder() throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    Fiber requester = fiber(s, 2);
    StackClone.CloneRequest req = new StackClone.CloneRequest(new MVar(), null, requester);
    recycleShell(requester);
    check("no lazy binding to a later occupant", !StackClone.deliverClone(target, req)
        && countThrowTos(s) == 0 && requester.faultMessage() == null,
        "clone failure targeted a replacement shell");
  }

  private static void p2RepeatedDropSpendsOnce() {
    Scheduler s = new Scheduler(1);
    Fiber target = fiber(s, 1);
    Fiber requester = fiber(s, 2);
    StackClone.CloneRequest req1 = sendAndPoll(s, requester, target, new MVar());
    StackClone.CloneRequest req2 = sendAndPoll(s, requester, target, new MVar());
    check("p2neg: two sends pin twice", target.holderPins == 2, "pins=" + target.holderPins);
    target.capId = 999;
    Message m1 = new MessageWakeup(target, req1);
    s.applyInboxMessage(s.caps.get(0), m1);
    s.applyInboxMessage(s.caps.get(0), m1);
    check("p2neg: repeated drop releases exactly one pin",
        target.holderPins == 1 && countThrowTos(s) == 1,
        "pins=" + target.holderPins + " throwTos=" + countThrowTos(s));
    s.applyInboxMessage(s.caps.get(0), new MessageWakeup(target, req2));
    check("p2neg: second request drop releases last pin, posts once more",
        target.holderPins == 0 && countThrowTos(s) == 2,
        "pins=" + target.holderPins + " throwTos=" + countThrowTos(s));
  }

  // ---------------------------------------------------------- P3: TopHandlerOps

  private static Weak weakOf(Scheduler s, Fiber owner, Fiber keyFiber) {
    ThreadId tid = ThreadId.forFiber(keyFiber);
    int st = Weak.mkNoFinalizer(owner, tid, tid);
    if (st == Abi.FAULT || owner.r[0] == null) {
      throw new AssertionError("mkNoFinalizer st=" + st);
    }
    return (Weak) owner.r[0];
  }

  private static void p3RetiredMainKeyReadsNull() throws Throwable {
    TopHandlerOps.resetForTest();
    try {
      Scheduler s = new Scheduler(1);
      Fiber owner = s.newFiber(0);
      Fiber main = s.newFiber(0);
      ThreadId mainHolder = ThreadId.forFiber(main);
      Weak staleWeak = weakOf(s, owner, main);
      TopHandlerOps.installMainThread(staleWeak);
      check("p3pos: live main key resolves to its fiber",
          TopHandlerOps.readMainThread() == main,
          "read=" + TopHandlerOps.readMainThread());
      retire(mainHolder);
      main.threadId = freshHolder(main);
      main.state = FiberState.READY;
      check("p3reg: retired main key reads null, never replacement fiber",
          TopHandlerOps.readMainThread() == null,
          "read=" + TopHandlerOps.readMainThread());
      Fiber live = s.newFiber(0);
      TopHandlerOps.installMainThread(weakOf(s, owner, live));
      check("p3neg: live key unaffected by stale generation",
          TopHandlerOps.readMainThread() == live,
          "read=" + TopHandlerOps.readMainThread());
      TopHandlerOps.installMainThread(staleWeak);
      check("p3neg: re-installed stale key still reads null",
          TopHandlerOps.readMainThread() == null,
          "read=" + TopHandlerOps.readMainThread());
      TopHandlerOps.installMainThread(weakOf(s, owner, live));
      check("p3neg: live key resolves again after stale install",
          TopHandlerOps.readMainThread() == live,
          "read=" + TopHandlerOps.readMainThread());
    } finally {
      TopHandlerOps.resetForTest();
    }
  }
}
