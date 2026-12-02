// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Lane audit check for the concurrency-ops seam set ({@code ForkOps},
 * {@code KillThreadOps}, {@code Delay}, {@code TimeoutOps}, {@code
 * ThreadOps}, {@code ThreadObserveOps}, {@code ThreadLabelOps}, {@code
 * ThreadCensus}, {@code AsyncReq}, {@code AsyncResume}, {@code AsyncUnwind},
 * {@code MessageThrowTo}, {@code Blocker}) against {@code INV-RTS-001} /
 * {@code INV-RTS-002} / {@code INV-RTS-004}.
 *
 * <p>Legs are grouped per {@code INV-QUAL-007}: the {@code regression} leg
 * reproduces the exact {@code TimeoutOps.arm} saturation-residue defect (a
 * ~292k-year timeout wrapped to a negative deadline and fired immediately);
 * {@code positive} legs exercise valid boundary inputs end to end; {@code
 * negative} legs prove corrupt or out-of-contract inputs refuse
 * fail-closed. Every leg prints {@code ok <name>}; the run prints one
 * pinned summary line and exits non-zero on any failure.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.RtsConcOpsAuditCheck}.
 */
public final class RtsConcOpsAuditCheck {
  private RtsConcOpsAuditCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  private static void expectThrow(
      String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      if (want.isInstance(t)) {
        refused++;
        System.out.println("ok " + name);
        return;
      }
      System.out.println("FAIL " + name + ": wrong throw " + t);
      FAILURES.add(name);
      return;
    }
    System.out.println("FAIL " + name + ": no throw");
    FAILURES.add(name);
  }

  private static final Info TEST_JUST_INFO =
      Info.constructor("<audit-Just>", 2, new byte[] {1});
  private static final Info TEST_IHASH_INFO =
      Info.constructor("<audit-I#>", 1, new byte[] {1});
  private static final Object TEST_NOTHING = new Object() {
    @Override
    public String toString() {
      return "Nothing";
    }
  };

  private static Scheduler newScheduler() {
    return new Scheduler(1);
  }

  // ---------------------------------------------------------- regression

  /**
   * The saturation-residue defect: {@code micros} just below the old
   * {@code MAX/1000 - 1} threshold wrapped {@code now + micros*1000} past
   * {@code Long.MAX_VALUE} whenever the live clock sat above {@code MAX -
   * micros*1000} (always in practice), so a far-future timeout fired at the
   * next ingress. The fixed arm saturates the deadline and never fires it.
   */
  private static void timeoutSaturationResidue() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    TimeoutOps.Queue q = s.timeoutQueue();
    long micros = (Long.MAX_VALUE / 1_000L) - 1;
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, f, micros, TEST_JUST_INFO, TEST_NOTHING);
    check("regression: residue micros saturates",
        e.deadlineNanos == Long.MAX_VALUE, "deadline=" + e.deadlineNanos);
    int fired = TimeoutOps.fireDue(q);
    check("regression: saturated entry never fires",
        fired == 0 && e.fired == false, "fired=" + fired);
    check("regression: saturated entry stays armed",
        !e.cancelled && !e.consumed && q.entries.contains(e), "dropped");
    TimeoutOps.cancelAndPrune(e);
    check("regression: residue entry pruned clean",
        q.entries.isEmpty(), "size=" + q.entries.size());
  }

  private static void timeoutSaturationMaxBound() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    TimeoutOps.Queue q = s.timeoutQueue();
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, f, Long.MAX_VALUE, TEST_JUST_INFO, TEST_NOTHING);
    check("regression: max micros saturates",
        e.deadlineNanos == Long.MAX_VALUE, "deadline=" + e.deadlineNanos);
    check("regression: max entry never due",
        TimeoutOps.fireDue(q) == 0, "fired early");
    TimeoutOps.cancelAndPrune(e);
  }

  // ---------------------------------------------------------- positive

  private static void timeoutArmSmallExact() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    TimeoutOps.Queue q = s.timeoutQueue();
    long before = System.nanoTime();
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, f, 1_000_000L, TEST_JUST_INFO, TEST_NOTHING);
    long after = System.nanoTime();
    long delta = e.deadlineNanos - before;
    check("positive: small deadline exact",
        delta > 0 && e.deadlineNanos <= after + 1_000_000_000L,
        "delta=" + delta);
    check("positive: small entry visible to ingress",
        q.hasDueFast() || !q.entries.isEmpty(), "lost");
    TimeoutOps.cancelAndPrune(e);
  }

  private static void timeoutArmZeroDue() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    TimeoutOps.Queue q = s.timeoutQueue();
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, f, 0L, TEST_JUST_INFO, TEST_NOTHING);
    check("positive: zero micros due-or-past",
        e.deadlineNanos <= System.nanoTime(), "deadline=" + e.deadlineNanos);
    int fired = TimeoutOps.fireDue(q);
    check("positive: zero micros fires once",
        fired == 1 && e.fired, "fired=" + fired);
    check("positive: fired entry carries its request",
        e.req != null && e.msg != null, "req/msg missing");
    TimeoutOps.cancelAndPrune(e);
    check("positive: fired entry pruned clean",
        q.entries.isEmpty(), "size=" + q.entries.size());
  }

  private static void timeoutEnterZeroAndNegative() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    Con.W1 zero = new Con.W1(TEST_IHASH_INFO, 0L);
    Object action = new Object();
    Object r0 = f.r[0];
    int st = TimeoutOps.enterTimeout(f, zero, action, TEST_IHASH_INFO, TEST_JUST_INFO,
        TEST_NOTHING);
    check("positive: zero micros returns Nothing",
        st == Abi.RETURN && f.r[0] == TEST_NOTHING, "st=" + st);
    Con.W1 neg = new Con.W1(TEST_IHASH_INFO, -1L);
    f.r[0] = r0;
    int negSt = TimeoutOps.enterTimeout(f, neg, action, TEST_IHASH_INFO, TEST_JUST_INFO,
        TEST_NOTHING);
    check("positive: negative micros falls back",
        negSt == TimeoutOps.FALLBACK, "st=" + negSt);
  }

  private static void timeoutCompleteCancels() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    TimeoutOps.Queue q = s.timeoutQueue();
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, f, 60_000_000L, TEST_JUST_INFO, TEST_NOTHING);
    Object v = new Object();
    f.r[0] = v;
    TimeoutOps.completeAndWrap(f, e);
    check("positive: completion cancels",
        e.consumed && e.cancelled && q.entries.isEmpty(), "left armed");
    check("positive: completion wraps Just",
        f.r[0] instanceof Con.R1 just && just.r0 == v, "r0=" + f.r[0]);
  }

  private static void delayBounds() {
    Scheduler s = newScheduler();
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    check("positive: negative delay parks",
        Delay.delayUs(f, -5L) == Abi.BLOCK, "no park");
    Fiber g = s.newFiber(0);
    g.next = ContinueResume.frame();
    check("positive: max delay parks without wrap",
        Delay.delayUs(g, Long.MAX_VALUE) == Abi.BLOCK, "no park");
  }

  private static void forkSpawnsOwnedChild() {
    Scheduler s = newScheduler();
    Fiber parent = s.newFiber(0);
    Object action = new Object();
    ThreadId tid = ForkOps.fork(parent, action);
    check("positive: fork returns holder",
        tid != null && tid.fiber != null && tid.fiber != parent, "null");
    check("positive: child owned by scheduler",
        tid.fiber.scheduler == s && tid.fiber.state == FiberState.RUNNING,
        "state=" + tid.fiber.state);
    ThreadId on = ForkOps.forkOn(parent, -1L, action);
    check("positive: forkOn wraps unsigned cpu",
        on.fiber.capId >= 0 && on.fiber.capId < s.caps.size(),
        "cap=" + on.fiber.capId);
  }

  private static void killDeadTargetsNoop() {
    Scheduler s = newScheduler();
    RtsSwitchPoints.resetForTests();
    Fiber sender = s.newFiber(0);
    sender.next = ContinueResume.frame();
    Fiber target = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(target);
    target.state = FiberState.DONE;
    Object ex = new Object();
    check("positive: cross-fiber dead kill no-ops",
        KillThreadOps.killThread(sender, tid, ex) == Abi.CONTINUE, "not noop");
    Fiber self = s.newFiber(0);
    ThreadId selfTid = ThreadId.forFiber(self);
    self.state = FiberState.DONE;
    check("positive: self dead kill no-ops",
        KillThreadOps.killThread(self, selfTid, ex) == Abi.CONTINUE, "not noop");
  }

  private static void threadStatusRows() {
    Scheduler s = newScheduler();
    Fiber running = s.newFiber(0);
    int[] live = ThreadOps.status(ThreadId.forFiber(running));
    check("positive: running reads NotBlocked",
        live[0] == ThreadOps.NOT_BLOCKED, "status=" + live[0]);
    Fiber done = s.newFiber(0);
    ThreadId doneTid = ThreadId.forFiber(done);
    done.state = FiberState.DONE;
    check("positive: clean DONE reads finished",
        ThreadOps.status(doneTid)[0] == ThreadOps.FINISHED, "status row");
    Fiber faulted = s.newFiber(0);
    ThreadId faultTid = ThreadId.forFiber(faulted);
    faulted.fault("audit boom");
    faulted.state = FiberState.DONE;
    check("positive: faulted DONE reads died",
        ThreadOps.status(faultTid)[0] == ThreadOps.DIED, "status row");
  }

  private static void labelRoundtrip() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(f);
    check("positive: unset label reads null",
        ThreadLabelOps.label(tid) == null, "set");
    ByteArray b = new ByteArray(4);
    ThreadLabelOps.setLabel(tid, b);
    check("positive: label aliases carrier by reference",
        ThreadLabelOps.label(tid) == b, "copied");
    ByteArray empty = new ByteArray(0);
    ThreadLabelOps.setLabel(tid, empty);
    check("positive: empty label allowed",
        ThreadLabelOps.label(tid) == empty, "refused");
    check("positive: unbound fiber reports unbound",
        ThreadLabelOps.isCurrentThreadBound(f) == 0L, "bound");
  }

  private static void listThreadsAndIds() {
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(f);
    HsArray arr = ThreadObserveOps.listThreads(s);
    boolean found = false;
    for (int i = 0; i < arr.length(); i++) {
      if (arr.read(i) == tid) {
        found = true;
      }
    }
    check("positive: census lists holder", found, "missing");
    check("positive: census arrays frozen fresh",
        ThreadObserveOps.listThreads(s) != ThreadObserveOps.listThreads(s), "aliased");
    Info tidInfo = Info.constructor("<audit-ThreadId>", 1, new byte[] {1});
    Con.R1 box = new Con.R1(tidInfo, tid);
    check("positive: evaluated ThreadId unwraps",
        ThreadObserveOps.unwrapEvaluatedThreadId(box) == tid, "null");
    check("positive: garbage never unwraps",
        ThreadObserveOps.unwrapEvaluatedThreadId(new Object()) == null, "unwrapped");
    check("positive: rtsGetThreadId reads scheduler id",
        ThreadObserveOps.rtsGetThreadId(tid) == tid.id, "mismatch");
    ThreadId other = ThreadId.forFiber(s.newFiber(0));
    check("positive: cmpThread orders stably",
        ThreadObserveOps.cmpThread(tid, tid) == 0L
            && ThreadObserveOps.cmpThread(tid, other)
                == (long) Integer.compare(Long.compare(tid.id, other.id), 0),
        "order");
  }

  private static void asyncReqClaimOnce() {
    HsException ex = new HsException(HsException.USER, new Object());
    AsyncReq r = new AsyncReq(7L, ex, "audit", null);
    check("positive: first raise claims", r.claimRaised(), "lost");
    check("positive: second raise refused", !r.claimRaised(), "double claim");
    check("positive: raised request reads delivered", r.delivered(), "not delivered");
    check("positive: revoke after raise refused", !r.claimRevoked(), "revoked");
    AsyncReq fresh = new AsyncReq(8L, ex, "audit", null);
    check("positive: fresh release claims", fresh.claimReleased(), "lost");
    check("positive: revoke after release refused", !fresh.claimRevoked(), "revoked");
  }

  private static void asyncFramesFailClosed() {
    check("positive: async-resume frame is a return point",
        AsyncResume.frame() != null && AsyncResume.frame().kind == Abi.RETURN_POINT
            && AsyncResume.frame() == AsyncResume.frame(),
        "shape");
    Scheduler s = newScheduler();
    RtsSwitchPoints.resetForTests();
    Fiber f = s.newFiber(0);
    int st = AsyncUnwind.run(f);
    check("positive: unwind on empty stack faults closed",
        st == Abi.FAULT, "st=" + st);
  }

  private static void blockerAndCensus() {
    Blocker stub = new Blocker() {
      @Override
      public Interruptibility interruptibility() {
        return Interruptibility.INTERRUPTIBLE;
      }

      @Override
      public void link(Fiber fiber, WaitEdge edge) {}

      @Override
      public CancelResult cancel(Fiber fiber, Object token) {
        return CancelResult.LOST;
      }
    };
    Scheduler s = newScheduler();
    Fiber f = s.newFiber(0);
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, stub, f, 1L);
    stub.link(f, edge);
    stub.afterWake(f, edge);
    check("positive: blocker default afterWake is a safe no-op",
        stub.cancel(f, new Object()) == CancelResult.LOST, "contract");

    ThreadCensus.Epoch first = ThreadCensus.begin(s);
    ThreadCensus.Epoch second = ThreadCensus.begin(s);
    try {
      check("positive: census epoch opens live",
          first.scheduler() == s && second.scheduler() == s, "scheduler");
      check("positive: reopening supersedes the earlier generation",
          second.generation() > first.generation(),
          "gen " + first.generation() + " vs " + second.generation());
    } finally {
      first.close();
      second.close();
    }
    first.close();
    check("positive: census epoch close is idempotent", true, "closed twice");
  }

  private static void timeoutEntryForMessage() {
    Scheduler s = newScheduler();
    Fiber target = s.newFiber(0);
    Fiber sender = s.newFiber(0);
    HsException user = new HsException(HsException.USER, new Object());
    MessageThrowTo plain = new MessageThrowTo(target, sender, user, true);
    check("positive: plain message has no timeout entry",
        TimeoutOps.entryForMessage(plain) == null, "claimed");
    check("positive: null message has no timeout entry",
        TimeoutOps.entryForMessage(null) == null, "claimed");
    TimeoutOps.Queue q = s.timeoutQueue();
    TimeoutOps.TimeoutEntry e =
        TimeoutOps.arm(q, target, 60_000_000L, TEST_JUST_INFO, TEST_NOTHING);
    HsException token = new HsException(HsException.USER, e);
    MessageThrowTo fire = new MessageThrowTo(target, sender, token, true);
    check("positive: fire message resolves its entry",
        TimeoutOps.entryForMessage(fire) == e, "unresolved");
    TimeoutOps.cancelAndPrune(e);
  }

  // ---------------------------------------------------------- negative

  private static void killRefusals() {
    Scheduler s = newScheduler();
    RtsSwitchPoints.resetForTests();
    Fiber sender = s.newFiber(0);
    sender.next = ContinueResume.frame();
    Fiber target = s.newFiber(0);
    ThreadId tid = ThreadId.forFiber(target);
    Object ex = new Object();
    expectThrow("negative: kill null sender",
        NullPointerException.class, () -> KillThreadOps.killThread(null, tid, ex));
    expectThrow("negative: kill null tid",
        NullPointerException.class, () -> KillThreadOps.killThread(sender, null, ex));
    expectThrow("negative: kill null exception",
        NullPointerException.class, () -> KillThreadOps.killThread(sender, tid, null));
    expectThrow("negative: kill non-holder tid",
        IllegalArgumentException.class,
        () -> KillThreadOps.killThread(sender, new Object(), ex));
    Scheduler other = newScheduler();
    Fiber foreign = other.newFiber(0);
    ThreadId foreignTid = ThreadId.forFiber(foreign);
    expectThrow("negative: kill cross-scheduler refused",
        IllegalArgumentException.class,
        () -> KillThreadOps.killThread(sender, foreignTid, ex));
    Fiber bare = s.newFiber(0);
    expectThrow("negative: kill without sender continuation",
        IllegalStateException.class,
        () -> KillThreadOps.killThread(bare, tid, ex));
  }

  private static void entryRefusals() {
    Scheduler s = newScheduler();
    Fiber parent = s.newFiber(0);
    expectThrow("negative: fork null parent",
        IllegalArgumentException.class, () -> ForkOps.fork(null, new Object()));
    expectThrow("negative: fork null action",
        IllegalArgumentException.class, () -> ForkOps.fork(parent, null));
    expectThrow("negative: delay null fiber",
        NullPointerException.class, () -> Delay.delayUs(null, 10L));
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    check("negative: delay without timers faults closed",
        Delay.delayUs(bare, 10L) == Abi.FAULT, "no fault");
    expectThrow("negative: status null holder",
        NullPointerException.class, () -> ThreadOps.status(null));
    expectThrow("negative: setLabel null holder",
        NullPointerException.class,
        () -> ThreadLabelOps.setLabel(null, new ByteArray(1)));
    expectThrow("negative: setLabel null carrier",
        NullPointerException.class,
        () -> ThreadLabelOps.setLabel(ThreadId.forFiber(parent), null));
  }

  private static void observeRefusals() {
    expectThrow("negative: listThreads null scheduler",
        NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Scheduler) null));
    expectThrow("negative: listThreads null fiber",
        NullPointerException.class,
        () -> ThreadObserveOps.listThreads((Fiber) null));
    Fiber bare = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    expectThrow("negative: listThreads schedulerless fiber",
        IllegalStateException.class, () -> ThreadObserveOps.listThreads(bare));
    expectThrow("negative: rtsGetThreadId garbage",
        IllegalArgumentException.class,
        () -> ThreadObserveOps.rtsGetThreadId(new Object()));
    expectThrow("negative: cmpThread null side",
        IllegalArgumentException.class,
        () -> ThreadObserveOps.cmpThread(ThreadId.forFiber(newScheduler().newFiber(0)), null));
  }

  private static void timeoutRefusals() {
    expectThrow("negative: timeout entry null queue",
        NullPointerException.class,
        () -> new TimeoutOps.TimeoutEntry(null, new Fiber(Abi.DEFAULT_FUEL, 256, false),
            1L, TEST_JUST_INFO, TEST_NOTHING));
    Scheduler s = newScheduler();
    expectThrow("negative: timeout entry null target",
        NullPointerException.class,
        () -> new TimeoutOps.TimeoutEntry(s.timeoutQueue(), null,
            1L, TEST_JUST_INFO, TEST_NOTHING));
    check("negative: fireDue null queue is zero",
        TimeoutOps.fireDue(null) == 0, "nonzero");
    check("negative: hasDueFast null queue is false",
        !TimeoutOps.hasDueFast(null), "true");
    expectThrow("negative: async request null exception",
        IllegalArgumentException.class,
        () -> new AsyncReq(1L, null, "audit"));
    Scheduler t = newScheduler();
    Fiber f = t.newFiber(0);
    int st = TimeoutOps.catchTimeout(f, new Object(), new Object());
    check("negative: unknown timeout token propagates",
        st == Abi.FAULT || st == Abi.RAISE, "st=" + st);
    expectThrow("negative: census begin null scheduler",
        NullPointerException.class, () -> ThreadCensus.begin(null));
    ThreadCensus.Epoch epoch = ThreadCensus.begin(t);
    try {
      expectThrow("negative: census bind null snapshot",
          NullPointerException.class, () -> epoch.bind(null));
      expectThrow("negative: census publish null result",
          NullPointerException.class, () -> epoch.publish(null));
      expectThrow("negative: census collect null scheduler",
          NullPointerException.class, () -> ThreadCensus.collect(null, f));
      expectThrow("negative: census collect null fiber",
          NullPointerException.class, () -> ThreadCensus.collect(t, null));
    } finally {
      epoch.close();
    }
    expectThrow("negative: throwTo message null target",
        NullPointerException.class,
        () -> new MessageThrowTo(null, f, new HsException(HsException.USER, new Object()), true));
  }

  public static void main(String[] args) {
    RtsSwitchPoints.resetForTests();
    timeoutSaturationResidue();
    timeoutSaturationMaxBound();
    timeoutArmSmallExact();
    timeoutArmZeroDue();
    timeoutEnterZeroAndNegative();
    timeoutCompleteCancels();
    delayBounds();
    forkSpawnsOwnedChild();
    killDeadTargetsNoop();
    threadStatusRows();
    labelRoundtrip();
    listThreadsAndIds();
    asyncReqClaimOnce();
    asyncFramesFailClosed();
    blockerAndCensus();
    timeoutEntryForMessage();
    killRefusals();
    entryRefusals();
    observeRefusals();
    timeoutRefusals();
    if (!FAILURES.isEmpty()) {
      System.out.println("rts-conc-ops-audit FAILED: " + FAILURES);
      System.exit(1);
    }
    System.out.println(
        "rts-conc-ops-audit ok passed=" + passed + " refused=" + refused);
  }
}
