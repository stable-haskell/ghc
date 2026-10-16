// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Focused legs for the TimerService Blocker slice (Goal 0024
 * TIMERSERVICE-BLOCKER-ADOPTED): {@link TimerService.Handle} link/cancel/
 * afterWake exact {@code (fiber, token)} semantics, arm validation refusal,
 * selection-before-post retention in traced service state, shutdown
 * skip-settled/exact-once close, owner-apply detach exactness, and
 * shutdown/late-async/owner-close interplay.
 *
 * <p><b>RED-UNVERIFIED.</b> Source-only slice: the coordinator builds and
 * runs this check in the integration batch; no run result is claimed here.
 *
 * <p>Deterministic harness only: VIRTUAL timers, {@code advanceVirtual},
 * direct owner drain via {@link Capability#drainInbox}; no wall-clock
 * sleeps, no REAL timers. Style mirrors {@code DelayCheck} ({@code ok}/
 * {@code FAIL} lines, deterministic summary line, exit 1 on failure).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.TimerBlockerCheck}.
 */
public final class TimerBlockerCheck {
  private TimerBlockerCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      System.out.println("FAIL " + name + ": " + detail);
      FAILURES.add(name);
    }
  }

  private static long countTrace(Scheduler s, String line) {
    long n = 0;
    for (String t : s.trace) {
      if (line.equals(t)) {
        n++;
      }
    }
    return n;
  }

  private static long countTracePrefix(Scheduler s, String prefix) {
    long n = 0;
    for (String t : s.trace) {
      if (t.startsWith(prefix)) {
        n++;
      }
    }
    return n;
  }

  /**
   * Service trace list that mirrors every line into the scheduler trace and
   * snapshots service-state retention at the {@code timer-fire} append —
   * which {@link TimerService#fireDue} emits under {@link RtsLock#LOCK}
   * before any wake post of that batch leaves the service. The snapshot
   * therefore observes retention with zero inbox delivery so far. No
   * production hook; single-threaded leg use only.
   */
  private static final class FireWatchTrace extends ArrayList<String> {
    private static final long serialVersionUID = 1L;
    private final transient Scheduler sched;
    private transient TimerService svc;
    private transient WaitEdge watched;
    private boolean fireObserved;
    private boolean retainedAtFire;
    private boolean inboxEmptyAtFire;

    private FireWatchTrace(Scheduler sched) {
      this.sched = sched;
    }

    @Override
    public boolean add(String line) {
      boolean ok = super.add(line);
      sched.trace.add(line);
      if ("timer-fire".equals(line) && svc != null && watched != null) {
        fireObserved = true;
        retainedAtFire = svc.waitEdges().contains(watched);
        inboxEmptyAtFire = sched.caps.get(0).inbox.isEmpty();
      }
      return ok;
    }
  }

  /** Link binds the wait: Blocker identity, token, BLOCKED, dequeue, trace. */
  private static void armLinksExact() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 10L);
      WaitEdge edge = h.edge;
      check("t1: blockedOn is the armed Handle-Blocker",
          f.blockedOn == h && h instanceof Blocker, "blockedOn=" + f.blockedOn);
      check("t1: token is the edge identity", f.waitToken == edge, "token=" + f.waitToken);
      check("t1: BLOCKED and dequeued",
          f.state == FiberState.BLOCKED && !s.caps.get(0).runq.contains(f),
          "state=" + f.state);
      check("t1: edge traced BLOCKED",
          ts.waitEdges().contains(edge) && edge.state() == WaitEdge.State.BLOCKED,
          "edges=" + ts.waitEdges());
      check("t1: timer is interruptible",
          h.interruptibility() == Interruptibility.INTERRUPTIBLE, "" + h.interruptibility());
    } finally {
      s.shutdown();
    }
  }

  /** Cancel exactness: foreign (fiber, token) reports LOST without effect. */
  private static void cancelExactIdentity() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle hA = ts.arm(a, 10L);
      WaitEdge edgeA = hA.edge;
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      TimerService.Handle hB = ts.arm(b, 20L);
      WaitEdge edgeB = hB.edge;
      check("t2: foreign fiber LOST", hA.cancel(b, edgeA) == CancelResult.LOST, "");
      check("t2: foreign token LOST", hA.cancel(a, edgeB) == CancelResult.LOST, "");
      check("t2: null token LOST", hA.cancel(a, null) == CancelResult.LOST, "");
      check("t2: foreign cancels disturb nothing",
          a.state == FiberState.BLOCKED && a.blockedOn == hA && a.waitToken == edgeA
              && b.state == FiberState.BLOCKED && b.blockedOn == hB && b.waitToken == edgeB
              && ts.waitEdges().contains(edgeA) && ts.waitEdges().contains(edgeB),
          "a=" + a.state + " b=" + b.state);
      check("t2: exact cancel REMOVED",
          hA.cancel(a, edgeA) == CancelResult.REMOVED, "");
      check("t2: exact cancel unlinks service state",
          !ts.waitEdges().contains(edgeA) && edgeA.state() == WaitEdge.State.CANCELLED
              && ts.waitEdges().contains(edgeB),
          "edges=" + ts.waitEdges());
      check("t2: repeat exact cancel LOST (already settled)",
          hA.cancel(a, edgeA) == CancelResult.LOST, "");
    } finally {
      s.shutdown();
    }
  }

  /** Owner cancel of a live wait: REMOVED, then no completion, ever. */
  private static void liveCancelNoCompletion() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      ts.arm(a, 5L);
      CancelResult r;
      synchronized (RtsLock.LOCK) {
        r = a.clearBlockForAsync();
      }
      check("t3: live owner cancel REMOVED", r == CancelResult.REMOVED, "got=" + r);
      check("t3: waiter detached",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null,
          "state=" + a.state);
      long postsBefore = countTracePrefix(s, "post ");
      ts.advanceVirtual(10L);
      check("t3: fire injects nothing",
          countTracePrefix(s, "post ") == postsBefore && !s.trace.contains("timer-fire"),
          "trace=" + s.trace);
      ts.shutdown();
      s.caps.get(0).drainInbox();
      check("t3: no close for the removed wait",
          a.pendingAsyncCount() == 0 && countTrace(s, "blocked-indef " + a.id) == 0,
          "pending=" + a.pendingAsyncSnapshot());
      check("t3: never requeued", !s.caps.get(0).runq.contains(a), "runq holds a stale fiber");
    } finally {
      s.shutdown();
    }
  }

  /** Fired-but-unapplied completion: cancel LOST, owner applies exactly once. */
  private static void fireThenCancelLoses() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      WaitEdge edgeA = ts.arm(a, 5L).edge;
      ts.advanceVirtual(5L);
      check("t4: fired", edgeA.state() == WaitEdge.State.AWAKE, "edgeA=" + edgeA.state());
      CancelResult r;
      synchronized (RtsLock.LOCK) {
        r = a.clearBlockForAsync();
      }
      check("t4: cancel-after-complete LOST", r == CancelResult.LOST, "got=" + r);
      check("t4: completion stays traced after LOST",
          a.state == FiberState.BLOCKED && a.waitToken == edgeA
              && ts.waitEdges().contains(edgeA),
          "state=" + a.state + " edges=" + ts.waitEdges());
      s.caps.get(0).drainInbox();
      check("t4: applied exactly once",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && countTrace(s, "wakeup " + a.id) == 1,
          "state=" + a.state + " trace=" + s.trace);
      check("t4: applied completion pruned", !ts.waitEdges().contains(edgeA),
          "edges=" + ts.waitEdges());
      check("t4: no stale refusal", s.staleWakeRefused == 0,
          "stale=" + s.staleWakeRefused);
    } finally {
      s.shutdown();
    }
  }

  /** Arm without a ResumePoint is refused with zero mutation. */
  private static void armRefusedNoResume() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber v = s.newFiber(0);
      v.next = ContinueResume.frame();
      ts.arm(v, 50L);
      WaitEdge edgeV = (WaitEdge) v.waitToken;
      int edgesBefore = ts.waitEdges().size();
      Fiber f = s.newFiber(0);
      boolean threw = false;
      try {
        ts.arm(f, 5L);
      } catch (IllegalStateException expected) {
        threw = true;
      }
      check("t5: refused", threw, "arm parked an invalid fiber");
      check("t5: runq unchanged", s.caps.get(0).runq.contains(f), "dequeued by refused park");
      check("t5: service queue unchanged",
          ts.waitEdges().size() == edgesBefore, "edges=" + ts.waitEdges());
      check("t5: fiber fields unchanged",
          f.blockedOn == null && f.waitToken == null && f.state == FiberState.RUNNING,
          "state=" + f.state);
      check("t5: bystander intact",
          v.state == FiberState.BLOCKED && v.waitToken == edgeV
              && ts.waitEdges().contains(edgeV),
          "state=" + v.state);
    } finally {
      s.shutdown();
    }
  }

  /** Arm while not RUNNING is refused with zero mutation. */
  private static void armRefusedNotRunning() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.READY;
      }
      int edgesBefore = ts.waitEdges().size();
      boolean threw = false;
      try {
        ts.arm(f, 5L);
      } catch (IllegalStateException expected) {
        threw = true;
      }
      check("t6: refused", threw, "arm parked a non-RUNNING fiber");
      check("t6: runq unchanged", s.caps.get(0).runq.contains(f), "dequeued by refused park");
      check("t6: service queue unchanged",
          ts.waitEdges().size() == edgesBefore, "edges=" + ts.waitEdges());
      check("t6: fiber fields unchanged",
          f.blockedOn == null && f.waitToken == null && f.state == FiberState.READY,
          "state=" + f.state);
    } finally {
      s.shutdown();
    }
  }

  /**
   * Selection-before-post retention: the {@code timer-fire} trace append in
   * {@link TimerService#fireDue} runs under {@link RtsLock#LOCK} BEFORE the
   * wake post leaves the service, so the {@link FireWatchTrace} callback
   * observing that append proves the selected completion is already in
   * traced service state with zero inbox delivery so far (inbox observed
   * empty at the callback). Honest scope: after {@code advanceVirtual}
   * returns the wake IS posted; this leg proves before-post rooting, not an
   * unposted steady state. The owner apply then prunes exactly F.
   */
  private static void selectedRootedBeforePost() {
    Scheduler s = new Scheduler(1);
    try {
      FireWatchTrace serviceTrace = new FireWatchTrace(s);
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, serviceTrace);
      serviceTrace.svc = ts;
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      WaitEdge edgeF = ts.arm(f, 5L).edge;
      serviceTrace.watched = edgeF;
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      ts.arm(g, 100L);
      WaitEdge edgeG = (WaitEdge) g.waitToken;
      ts.advanceVirtual(5L);
      check("t7: selected", edgeF.state() == WaitEdge.State.AWAKE, "edgeF=" + edgeF.state());
      check("t7: fire callback ran", serviceTrace.fireObserved, "no timer-fire observed");
      check("t7: retained at selection with inbox still empty",
          serviceTrace.retainedAtFire && serviceTrace.inboxEmptyAtFire,
          "retained=" + serviceTrace.retainedAtFire
              + " inboxEmpty=" + serviceTrace.inboxEmptyAtFire);
      check("t7: wake posted after return (honest scope)",
          countTracePrefix(s, "post MessageWakeup") == 1, "trace=" + s.trace);
      check("t7: retained in traced service state",
          ts.waitEdges().contains(edgeF) && ts.waitEdges().contains(edgeG),
          "edges=" + ts.waitEdges());
      s.caps.get(0).drainInbox();
      check("t7: owner apply prunes exactly F",
          f.state == FiberState.READY && !ts.waitEdges().contains(edgeF)
              && g.state == FiberState.BLOCKED && g.waitToken == edgeG
              && ts.waitEdges().contains(edgeG),
          "f=" + f.state + " g=" + g.state + " edges=" + ts.waitEdges());
    } finally {
      s.shutdown();
    }
  }

  /** Public cancel retains the unapplied wake until the owner applies it. */
  private static void publicCancelRetainsUntilApply() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 50L);
      WaitEdge edge = h.edge;
      check("t8: public cancel succeeds", ts.cancel(h), "returned false");
      check("t8: unapplied wake stays traced", ts.waitEdges().contains(edge),
          "edges=" + ts.waitEdges());
      check("t8: second cancel reports false", !ts.cancel(h), "double cancel posted");
      s.caps.get(0).drainInbox();
      check("t8: wake applied once and pruned",
          f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null
              && countTrace(s, "wakeup " + f.id) == 1 && !ts.waitEdges().contains(edge),
          "state=" + f.state + " trace=" + s.trace);
    } finally {
      s.shutdown();
    }
  }

  /** Shutdown posts exactly one close per live wait and skips settled ones. */
  private static void shutdownSkipSettledExactOnce() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      WaitEdge edgeA = ts.arm(a, 100L).edge;
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      ts.arm(b, 100L);
      synchronized (RtsLock.LOCK) {
        b.clearBlockForAsync();
      }
      Fiber c = s.newFiber(0);
      c.next = ContinueResume.frame();
      ts.arm(c, 5L);
      ts.advanceVirtual(5L);
      ts.shutdown();
      check("t9: exactly one close posted",
          countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
      check("t9: live close stays traced until owner apply",
          ts.waitEdges().contains(edgeA), "edges=" + ts.waitEdges());
      ts.shutdown();
      check("t9: second shutdown posts nothing more",
          countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
      s.caps.get(0).drainInbox();
      List<AsyncReq> pendingA = a.pendingAsyncSnapshot();
      check("t9: A settled exactly once",
          pendingA.size() == 1
              && HsException.RESOURCE_CLOSED.equals(pendingA.get(0).exception.tag())
              && countTrace(s, "blocked-indef " + a.id) == 1,
          "pending=" + pendingA + " trace=" + s.trace);
      check("t9: A detached and pruned",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && !ts.waitEdges().contains(edgeA),
          "state=" + a.state + " edges=" + ts.waitEdges());
      check("t9: fired C woken without a close",
          c.state == FiberState.READY && c.pendingAsyncCount() == 0
              && countTrace(s, "wakeup " + c.id) == 1,
          "state=" + c.state + " pending=" + c.pendingAsyncSnapshot());
      check("t9: removed B untouched",
          b.state == FiberState.READY && b.pendingAsyncCount() == 0
              && !s.caps.get(0).runq.contains(b),
          "state=" + b.state);
      check("t9: no stale refusal", s.staleWakeRefused == 0,
          "stale=" + s.staleWakeRefused);
    } finally {
      s.shutdown();
    }
  }

  /**
   * afterWake prunes exactly (fiber, token); foreign identities no-op — all
   * driven through genuine owner application ({@code postToOwner} plus
   * {@code drainInbox}), never by calling the hook by hand on a BLOCKED
   * fiber. The owner apply resolves the waiter-owned blocker and checks
   * token identity: mismatched (fiber, token) deliveries refuse stale with
   * no prune, the exact fire applies once (detach, requeue, prune), and a
   * replayed exact wake after detach is a non-stale no-op. The old
   * hand-called cross-handle case is subsumed: delivery always reaches the
   * waiter's own blocker, so both cross-identity deliveries refuse.
   */
  private static void afterWakeExact() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      WaitEdge edgeA = ts.arm(a, 5L).edge;
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      WaitEdge edgeB = ts.arm(b, 100L).edge;
      s.postToOwner(a, new MessageWakeup(a, edgeB));
      s.postToOwner(b, new MessageWakeup(b, edgeA));
      s.caps.get(0).drainInbox();
      check("t10: foreign deliveries refused stale",
          countTrace(s, "wakeup-stale " + a.id) == 1
              && countTrace(s, "wakeup-stale " + b.id) == 1
              && s.staleWakeRefused == 2,
          "trace=" + s.trace + " stale=" + s.staleWakeRefused);
      check("t10: foreign afterWake prunes nothing",
          ts.waitEdges().contains(edgeA) && ts.waitEdges().contains(edgeB)
              && a.state == FiberState.BLOCKED && a.waitToken == edgeA
              && b.state == FiberState.BLOCKED && b.waitToken == edgeB
              && edgeA.state() == WaitEdge.State.BLOCKED
              && edgeB.state() == WaitEdge.State.BLOCKED,
          "edges=" + ts.waitEdges());
      ts.advanceVirtual(5L);
      s.caps.get(0).drainInbox();
      check("t10: exact fire applies once and prunes exactly A",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && s.caps.get(0).runq.contains(a)
              && countTrace(s, "wakeup " + a.id) == 1
              && !ts.waitEdges().contains(edgeA)
              && b.state == FiberState.BLOCKED && b.waitToken == edgeB
              && ts.waitEdges().contains(edgeB)
              && s.staleWakeRefused == 2,
          "a=" + a.state + " b=" + b.state + " trace=" + s.trace);
      s.postToOwner(a, new MessageWakeup(a, edgeA));
      s.caps.get(0).drainInbox();
      check("t10: replayed exact wake no-ops without a second apply",
          countTrace(s, "wakeup " + a.id) == 1
              && countTrace(s, "wakeup-noop " + a.id + " state=READY") == 1
              && s.staleWakeRefused == 2
              && a.state == FiberState.READY,
          "trace=" + s.trace);
    } finally {
      s.shutdown();
    }
  }

  /** Owner close-apply detaches exactly; a stray re-close no-ops. */
  private static void closeApplyDetachesExact() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle hA = ts.arm(a, 100L);
      WaitEdge edgeA = hA.edge;
      ts.shutdown();
      s.caps.get(0).drainInbox();
      check("t11: close detached exactly",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && a.pendingAsyncCount() == 1 && !ts.waitEdges().contains(edgeA),
          "state=" + a.state + " edges=" + ts.waitEdges());
      check("t11: post-apply cancel LOST", hA.cancel(a, edgeA) == CancelResult.LOST, "");
      s.postToOwner(a,
          new MessageBlockedIndefinitely(
              a, new HsException(HsException.RESOURCE_CLOSED, null), edgeA));
      s.caps.get(0).drainInbox();
      check("t11: stray re-close no-ops without a second settlement",
          a.pendingAsyncCount() == 1 && countTrace(s, "blocked-indef " + a.id) == 1
              && s.staleWakeRefused == 0,
          "pending=" + a.pendingAsyncSnapshot() + " trace=" + s.trace);
    } finally {
      s.shutdown();
    }
  }

  /**
   * Shutdown/late-async/owner-close interplay: a shutdown-selected close
   * survives a before-owner late-async cancel (LOST, wait plus service root
   * retained), the owner close then clears both with exactly-once injection,
   * and a replayed close is inert.
   */
  private static void shutdownLateAsyncOwnerClose() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle hA = ts.arm(a, 100L);
      WaitEdge edgeA = hA.edge;
      ts.shutdown();
      check("t13: one close posted",
          countTracePrefix(s, "post MessageBlockedIndefinitely") == 1, "trace=" + s.trace);
      check("t13: selected close settles the edge",
          edgeA.state() == WaitEdge.State.CANCELLED, "edgeA=" + edgeA.state());
      CancelResult r;
      synchronized (RtsLock.LOCK) {
        r = a.clearBlockForAsync();
      }
      check("t13: late-async cancel LOST", r == CancelResult.LOST, "got=" + r);
      check("t13: wait retained for the owner",
          a.state == FiberState.BLOCKED && a.blockedOn == hA && a.waitToken == edgeA,
          "state=" + a.state + " blockedOn=" + a.blockedOn);
      check("t13: service root retained",
          ts.waitEdges().contains(edgeA), "edges=" + ts.waitEdges());
      s.caps.get(0).drainInbox();
      List<AsyncReq> pendingA = a.pendingAsyncSnapshot();
      check("t13: owner close injects exactly once",
          pendingA.size() == 1
              && HsException.RESOURCE_CLOSED.equals(pendingA.get(0).exception.tag())
              && countTrace(s, "blocked-indef " + a.id) == 1,
          "pending=" + pendingA + " trace=" + s.trace);
      check("t13: owner close clears wait and root",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && !ts.waitEdges().contains(edgeA),
          "state=" + a.state + " edges=" + ts.waitEdges());
      s.postToOwner(a,
          new MessageBlockedIndefinitely(
              a, new HsException(HsException.RESOURCE_CLOSED, null), edgeA));
      s.caps.get(0).drainInbox();
      check("t13: replayed close inert",
          a.pendingAsyncCount() == 1 && countTrace(s, "blocked-indef " + a.id) == 1
              && a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && !ts.waitEdges().contains(edgeA) && s.staleWakeRefused == 0,
          "pending=" + a.pendingAsyncSnapshot() + " trace=" + s.trace
              + " stale=" + s.staleWakeRefused);
    } finally {
      s.shutdown();
    }
  }

  /** Direct-constructed (orphan) handles degrade without throwing. */
  private static void orphanHandleDegrades() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      WaitEdge e = new WaitEdge(
          WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, f, 7L);
      TimerService.Handle orphan = new TimerService.Handle(7L, 0L, f, e);
      check("t12: orphan cancel LOST",
          orphan.cancel(f, e) == CancelResult.LOST, "");
      orphan.afterWake(f, e);
      check("t12: orphan afterWake no-ops", true, "");
      check("t12: orphan declares interruptible",
          orphan.interruptibility() == Interruptibility.INTERRUPTIBLE, "");
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    armLinksExact();
    cancelExactIdentity();
    liveCancelNoCompletion();
    fireThenCancelLoses();
    armRefusedNoResume();
    armRefusedNotRunning();
    selectedRootedBeforePost();
    publicCancelRetainsUntilApply();
    shutdownSkipSettledExactOnce();
    afterWakeExact();
    closeApplyDetachesExact();
    shutdownLateAsyncOwnerClose();
    orphanHandleDegrades();
    System.out.println("timerblocker-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
