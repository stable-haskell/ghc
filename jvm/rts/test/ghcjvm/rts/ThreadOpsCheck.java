// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * {@link ThreadOps#status} mapping units (Goal 0024 fork slice): pinned
 * status/cap/locked numbers over scheduler-owned fibers posed directly
 * (the mapping reads fields only) plus one real MVar park proving the
 * production token wiring the mapper reads.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes>
 * ghcjvm.rts.ThreadOpsCheck}.
 */
public final class ThreadOpsCheck {
  private ThreadOpsCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void checkTriple(String name, int[] got, int s, int c, int l) {
    check(name, got != null && got.length == 3 && got[0] == s && got[1] == c && got[2] == l);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during threadops check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final NeverCode NEVER = new NeverCode();
  private static final Info DUMMY =
      Info.blockWithFormal(NEVER, 0, Abi.FUNCTION, "threadops-dummy", 0, 0, 0, 0, 0);

  private static Fiber root(Scheduler s) {
    return s.newRoot(0, 1000, 64, false, DUMMY, false);
  }

  private static WaitEdge edge(WaitEdge.Kind kind, Fiber f, long token) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, token);
  }

  private static Object resourceFor(WaitEdge.Kind kind, Scheduler s, Fiber f, WaitEdge e) {
    return switch (kind) {
      case MVAR -> new MVar();
      case BLACK_HOLE -> new Thunk(Info.thunk(NEVER, 0, "threadops"));
      case NIO -> new NioWait.Registration(7, f, e);
      case TIMER -> new TimerService.Handle(7, 0, f, e);
      case STM_RETRY -> new TVar(null, new ArrayList<>());
      case THROWTO_SENDER -> new ThrowToBlocker(s,
          new MessageThrowTo(f, f, new HsException(HsException.USER, "x"), true), null, false);
      case SAFE_STRERROR -> StrerrorOps.LANE;
      case PROCESS_WAIT -> ProcessWaitOps.LANE;
      case SEMAPHORE_WAIT -> SemaphoreWaitOps.SAFE_LANE;
      case SIGNAL_WAIT -> SignalWaitOps.LANE;
      case BOUND_ENTRY -> new BoundEntryOps.Lane();
      case SAFE_ADJUSTOR -> MallocOps.ADJUSTOR_LANE;
      case OFD_LOCK -> OfdWaitOps.LANE;
      case SAFE_OPEN -> OpenRequestOps.SAFE_LANE;
      case FD_READ, FD_WRITE -> FdWaitOps.LANE;
      case BOUND_PARK, STABLE_PTR -> new Object();
    };
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static void liveStates(Scheduler s) {
    Fiber run = root(s);
    checkTriple("running", ThreadOps.status(ThreadId.forFiber(run)), 0, 0, 0);
    run.capabilityLocked = true;
    checkTriple("running-locked", ThreadOps.status(ThreadId.forFiber(run)), 0, 0, 1);
    Fiber ready = root(s);
    ready.state = FiberState.READY;
    checkTriple("ready", ThreadOps.status(ThreadId.forFiber(ready)), 0, 0, 0);
  }

  private static void doneStates(Scheduler s) {
    Fiber clean = root(s);
    clean.state = FiberState.DONE;
    checkTriple("done-clean", ThreadOps.status(ThreadId.forFiber(clean)), 16, 0, 0);
    Fiber faulted = root(s);
    faulted.fault("boom");
    faulted.state = FiberState.DONE;
    checkTriple("done-fault", ThreadOps.status(ThreadId.forFiber(faulted)), 17, 0, 0);
    Fiber stale = root(s);
    stale.state = FiberState.DONE;
    stale.waitToken = edge(WaitEdge.Kind.MVAR, stale, 1);
    stale.blockedOn = new MVar();
    checkTriple("done-beats-stale-edge", ThreadOps.status(ThreadId.forFiber(stale)), 16, 0, 0);
  }

  private static void edgeKinds(Scheduler s) {
    Object[][] rows = {
      {WaitEdge.Kind.MVAR, 1},
      {WaitEdge.Kind.BLACK_HOLE, 2},
      {WaitEdge.Kind.NIO, 3},
      {WaitEdge.Kind.TIMER, 5},
      {WaitEdge.Kind.STM_RETRY, 6},
      {WaitEdge.Kind.THROWTO_SENDER, 12},
      {WaitEdge.Kind.SAFE_STRERROR, 10},
      {WaitEdge.Kind.PROCESS_WAIT, 10},
      {WaitEdge.Kind.SEMAPHORE_WAIT, 10},
      {WaitEdge.Kind.SIGNAL_WAIT, 10},
      {WaitEdge.Kind.BOUND_ENTRY, 10},
      {WaitEdge.Kind.SAFE_ADJUSTOR, 10},
      {WaitEdge.Kind.FD_READ, 3},
      {WaitEdge.Kind.FD_WRITE, 4},
      {WaitEdge.Kind.SAFE_OPEN, 10},
      {WaitEdge.Kind.OFD_LOCK, 10},
    };
    for (Object[] row : rows) {
      WaitEdge.Kind kind = (WaitEdge.Kind) row[0];
      int want = (int) row[1];
      Fiber f = root(s);
      f.state = FiberState.BLOCKED;
      WaitEdge e = edge(kind, f, 11);
      f.waitToken = e;
      f.blockedOn = resourceFor(kind, s, f, e);
      checkTriple("edge-" + kind, ThreadOps.status(ThreadId.forFiber(f)), want, 0, 0);
    }
  }

  private static void fallbackKinds(Scheduler s) {
    Object[][] rows = {
      {WaitEdge.Kind.MVAR, 1},
      {WaitEdge.Kind.BLACK_HOLE, 2},
      {WaitEdge.Kind.NIO, 3},
      {WaitEdge.Kind.TIMER, 5},
      {WaitEdge.Kind.STM_RETRY, 6},
      {WaitEdge.Kind.THROWTO_SENDER, 12},
      {WaitEdge.Kind.SAFE_STRERROR, 10},
      {WaitEdge.Kind.PROCESS_WAIT, 10},
      {WaitEdge.Kind.SEMAPHORE_WAIT, 10},
      {WaitEdge.Kind.SIGNAL_WAIT, 10},
      {WaitEdge.Kind.BOUND_ENTRY, 10},
      {WaitEdge.Kind.SAFE_ADJUSTOR, 10},
      // Unlinked fiber on the fd lane: wake in flight, settled
      // direction reads NOT_BLOCKED (detached convention).
      {WaitEdge.Kind.FD_READ, 0},
      {WaitEdge.Kind.FD_WRITE, 0},
    };
    for (Object[] row : rows) {
      WaitEdge.Kind kind = (WaitEdge.Kind) row[0];
      int want = (int) row[1];
      Fiber f = root(s);
      f.state = FiberState.BLOCKED;
      f.waitToken = null;
      f.blockedOn = resourceFor(kind, s, f, edge(kind, f, 13));
      checkTriple("fallback-" + kind, ThreadOps.status(ThreadId.forFiber(f)), want, 0, 0);
    }
    Fiber detached = root(s);
    detached.state = FiberState.BLOCKED;
    detached.waitToken = null;
    detached.blockedOn = null;
    checkTriple("detached-wake-in-flight", ThreadOps.status(ThreadId.forFiber(detached)), 0, 0, 0);
  }

  private static void tripwires(Scheduler s) {
    Fiber park = root(s);
    park.state = FiberState.BLOCKED;
    park.waitToken = edge(WaitEdge.Kind.BOUND_PARK, park, 21);
    ThreadId parkHolder = ThreadId.forFiber(park);
    expectThrow("tripwire-bound-park", IllegalStateException.class,
        () -> ThreadOps.status(parkHolder));
    Fiber stable = root(s);
    stable.state = FiberState.BLOCKED;
    stable.waitToken = edge(WaitEdge.Kind.STABLE_PTR, stable, 22);
    ThreadId stableHolder = ThreadId.forFiber(stable);
    expectThrow("tripwire-stable-ptr", IllegalStateException.class,
        () -> ThreadOps.status(stableHolder));
    Fiber junk = root(s);
    junk.state = FiberState.BLOCKED;
    junk.waitToken = "not-an-edge";
    ThreadId junkHolder = ThreadId.forFiber(junk);
    expectThrow("tripwire-non-edge-token", IllegalStateException.class,
        () -> ThreadOps.status(junkHolder));
    // An adjustor resource cannot legitimize a malformed wait token.
    Fiber adjustor = root(s);
    adjustor.state = FiberState.BLOCKED;
    adjustor.blockedOn = MallocOps.ADJUSTOR_LANE;
    adjustor.waitToken = new Object();
    ThreadId badAdjustor = ThreadId.forFiber(adjustor);
    expectThrow("tripwire-adjustor-non-edge-token", IllegalStateException.class,
        () -> ThreadOps.status(badAdjustor));
    Fiber unknown = root(s);
    unknown.state = FiberState.BLOCKED;
    unknown.waitToken = null;
    unknown.blockedOn = new Object();
    ThreadId unknownHolder = ThreadId.forFiber(unknown);
    expectThrow("tripwire-unknown-resource", IllegalStateException.class,
        () -> ThreadOps.status(unknownHolder));
    expectThrow("tripwire-null-holder", NullPointerException.class,
        () -> ThreadOps.status(null));
  }

  private static void realMVarPark(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.next = ReEnter.frame();
    MVar m = new MVar();
    int st = m.take(f);
    check("mvar-park-blocks", st == Abi.BLOCK && f.state == FiberState.BLOCKED);
    check("mvar-park-token-kind",
        f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.MVAR);
    checkTriple("mvar-park-status", ThreadOps.status(ThreadId.forFiber(f)), 1, 0, 0);
  }

  private static void freshArray(Scheduler s) {
    ThreadId h = ThreadId.forFiber(root(s));
    check("fresh-array", ThreadOps.status(h) != ThreadOps.status(h));
  }

  private static void memoTwice(Scheduler s) {
    Fiber f = root(s);
    check("memo-twice-same-holder", ThreadId.forFiber(f) == ThreadId.forFiber(f));
  }

  private static void noMutation(Scheduler s) {
    Fiber f = root(s);
    f.state = FiberState.BLOCKED;
    WaitEdge e = edge(WaitEdge.Kind.MVAR, f, 31);
    f.waitToken = e;
    MVar m = new MVar();
    f.blockedOn = m;
    f.capabilityLocked = true;
    ThreadOps.status(ThreadId.forFiber(f));
    check("no-mutation", f.state == FiberState.BLOCKED && f.waitToken == e
        && e.state() == WaitEdge.State.BLOCKED && f.blockedOn == m
        && f.capId == 0 && f.capabilityLocked && f.faultMessage() == null);
  }

  private static void run() {
    Scheduler s = new Scheduler(1);
    liveStates(s);
    doneStates(s);
    edgeKinds(s);
    fallbackKinds(s);
    tripwires(s);
    realMVarPark(s);
    freshArray(s);
    memoTwice(s);
    noMutation(s);
    System.out.println("threadops-checks " + checks);
  }

  public static void main(String[] args) {
    run();
  }
}
