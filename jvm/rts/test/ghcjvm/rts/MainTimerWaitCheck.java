// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.concurrent.locks.LockSupport;

/**
 * Production-timer wait repair checks for {@link Main#waitForeignRoot}.
 *
 * <p>The wait holds a nonterminal root for its scheduler's real pending
 * timers via owned-handle persistence ({@code blockedOn}/{@code waitToken}
 * still naming the live {@link TimerService.Handle}), never via edge
 * {@code BLOCKED} state: {@code fireDue} and {@code cancel} settle the
 * edge before {@code postWake}, leaving an in-flight completion gap
 * where an edge-list predicate misreads. Ownership persists until
 * owner {@code applyWake} clears it; async cancel clears ownership.
 *
 * <p>Coverage: REAL happy delay through the park/drain/re-step loop;
 * settle-before-post and cancel-settle-prune gaps (edge list empty
 * yet the wait holds, then releases after the inbox drain applies
 * the wake); child-timer-wakes-parent handoff; DONE root release;
 * unrelated-service exclusion; async-cancel and stale-token release;
 * no invented product timeout (repeated holds, no dispatch); the
 * wait's own drain applying an in-flight fire; and null-service
 * release. Step-cap and external-timeout semantics are preserved
 * by construction (the wait counts no steps and invents no bound).
 */
public final class MainTimerWaitCheck {
  private MainTimerWaitCheck() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  private interface FibState {
    boolean done();
  }

  /** Bounded owner drain until {@code done} (wake already posted). */
  private static boolean drainUntil(Scheduler s, FibState done) {
    for (int i = 0; i < 3000; i++) {
      s.caps.get(0).drainInbox();
      if (done.done()) {
        return true;
      }
      LockSupport.parkNanos(1_000_000L);
    }
    s.caps.get(0).drainInbox();
    return done.done();
  }

  /** Mirror emission: the resume point precedes any parking wait call. */
  private static Fiber parkable(Fiber f) {
    f.next = ContinueResume.frame();
    return f;
  }

  private static TimerService virtualTimers(Scheduler s) {
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    return ts;
  }

  /** REAL happy delay through the production wait + re-step loop. */
  private static void happyDelayReal() {
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.REAL, s.trace);
    s.attachTimers(ts);
    Fiber root = parkable(s.newFiber(0));
    long start = System.nanoTime();
    try {
      int st = Delay.delayUs(root, 20000L);
      check("happy.block", st == Abi.BLOCK, "st=" + st);
      long deadline = System.nanoTime() + 5_000_000_000L;
      int waits = 0;
      while (root.state != FiberState.DONE && System.nanoTime() < deadline) {
        if (s.stepCapability(0)) {
          continue;
        }
        if (!Main.waitForeignRoot(s, root)) {
          break;
        }
        waits++;
      }
      long elapsedMs = (System.nanoTime() - start) / 1_000_000L;
      check("happy.held", waits > 0, "waits=" + waits);
      check("happy.done", root.state == FiberState.DONE,
          "state=" + root.state + " trace=" + s.trace);
      check("happy.waited", elapsedMs >= 5, "elapsedMs=" + elapsedMs);
      check("happy.releases", !Main.waitForeignRoot(s, root), "stuck pending");
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
      s.shutdown();
    }
  }

  /**
   * Settle-before-post gap: the edge is settled with no wake posted
   * (deterministic mimic of fireDue's settle-then-post window). The
   * settled edge stays in traced service state (retained, not pruned),
   * and owned-handle persistence must hold the root until the posted
   * wake is applied; the owner apply unlinks it after.
   */
  private static void settleBeforePostHolds() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      TimerService.Handle h = ts.arm(root, 60000L);
      check("settle.armed",
          root.state == FiberState.BLOCKED && root.blockedOn == h
              && root.waitToken == h.edge,
          "state=" + root.state);
      check("settle.settled", h.edge.tryAwake(), "edge already settled");
      check("settle.edge-retained-exact",
          ts.waitEdges().size() == 1 && ts.waitEdges().get(0) == h.edge,
          "edges=" + ts.waitEdges());
      check("settle.holds", Main.waitForeignRoot(s, root), "released early");
      s.postToOwner(root, new MessageWakeup(root, h.edge));
      boolean ready = drainUntil(s, () -> root.state == FiberState.READY);
      check("settle.wake-applies",
          ready && root.blockedOn == null && root.waitToken == null,
          "state=" + root.state);
      check("settle.unlinked-after-apply", ts.waitEdges().isEmpty(),
          "edges=" + ts.waitEdges());
      check("settle.releases", !Main.waitForeignRoot(s, root), "stuck pending");
    } finally {
      s.shutdown();
    }
  }

  /**
   * Cancel-settle-retain gap: {@code cancel} settles under the guard
   * and posts outside, leaving ownership intact until owner apply.
   * The settled edge stays traced (retained, not pruned), yet the
   * wait must hold for the one beat that applies the cancel wake,
   * then release and unlink.
   */
  private static void cancelSettlePruneHoldsUntilApply() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      TimerService.Handle h = ts.arm(root, 60000L);
      check("cancel.cancelled", ts.cancel(h), "cancel refused");
      check("cancel.edge-retained-exact",
          ts.waitEdges().size() == 1 && ts.waitEdges().get(0) == h.edge,
          "edges=" + ts.waitEdges());
      check("cancel.holds-for-apply", Main.waitForeignRoot(s, root),
          "released before the cancel wake applied");
      boolean ready = drainUntil(s, () -> root.state == FiberState.READY);
      check("cancel.wake-applies", ready, "state=" + root.state);
      check("cancel.unlinked-after-apply", ts.waitEdges().isEmpty(),
          "edges=" + ts.waitEdges());
      check("cancel.releases", !Main.waitForeignRoot(s, root), "stuck pending");
    } finally {
      s.shutdown();
    }
  }

  /** Child timer wakes an MVar-blocked parent; unrelated releases. */
  private static void childTimerWakesParent() {
    Scheduler s = new Scheduler(1);
    Scheduler other = new Scheduler(1);
    try {
      TimerService ts = virtualTimers(s);
      MVar done = new MVar(new ArrayList<>());
      Fiber root = parkable(s.newFiber(0));
      Fiber child = parkable(s.newFiber(0));
      int took = done.take(root);
      check("child.root-mvar-blocks", took == Abi.BLOCK, "rc=" + took);
      ts.arm(child, 50L);
      check("child.child-timer-blocks", child.state == FiberState.BLOCKED,
          "state=" + child.state);
      check("child.pending-holds-root", Main.waitForeignRoot(s, root),
          "released early");
      check("child.excludes-unrelated",
          !Main.waitForeignRoot(other, s.newFiber(0)), "other scheduler held");
      ts.advanceVirtual(60L);
      boolean childReady = drainUntil(s, () -> child.state == FiberState.READY);
      check("child.wakes", childReady, "state=" + child.state);
      child.r[1] = "token-t";
      int put = done.put(child);
      check("child.handoff", put == Abi.CONTINUE, "rc=" + put);
      boolean rootReady = drainUntil(s, () -> root.state == FiberState.READY);
      check("child.root-completes", rootReady && "token-t".equals(root.r[0]),
          "state=" + root.state);
      check("child.releases", !Main.waitForeignRoot(s, root), "stuck pending");
    } finally {
      s.shutdown();
      other.shutdown();
    }
  }

  /** DONE root never waits for a live leftover child timer. */
  private static void doneRootReleases() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = virtualTimers(s);
      Fiber root = s.newFiber(0);
      Fiber child = parkable(s.newFiber(0));
      ts.arm(child, 60000L);
      check("doneroot.child-blocks", child.state == FiberState.BLOCKED,
          "state=" + child.state);
      synchronized (RtsLock.LOCK) {
        root.state = FiberState.DONE;
      }
      check("doneroot.releases", !Main.waitForeignRoot(s, root),
          "waits past completion");
      check("doneroot.child-still-pending",
          child.state == FiberState.BLOCKED, "state=" + child.state);
    } finally {
      s.shutdown();
    }
  }

  /** Another scheduler's live timer never holds this root. */
  private static void unrelatedReleases() {
    Scheduler s = new Scheduler(1);
    Scheduler other = new Scheduler(1);
    try {
      virtualTimers(s);
      TimerService otherTs = virtualTimers(other);
      Fiber root = s.newFiber(0);
      Fiber otherChild = parkable(other.newFiber(0));
      otherTs.arm(otherChild, 60000L);
      check("unrelated.other-live", otherChild.state == FiberState.BLOCKED,
          "state=" + otherChild.state);
      check("unrelated.releases", !Main.waitForeignRoot(s, root),
          "unrelated timer held");
      check("unrelated.control-holds",
          Main.waitForeignRoot(other, otherChild), "control released");
    } finally {
      s.shutdown();
      other.shutdown();
    }
  }

  /** Async cancel clears ownership, so the wait releases. */
  private static void asyncCancelReleases() {
    Scheduler s = new Scheduler(1);
    try {
      virtualTimers(s);
      MVar done = new MVar(new ArrayList<>());
      Fiber root = parkable(s.newFiber(0));
      Fiber child = parkable(s.newFiber(0));
      check("asynccancel.root-blocks", done.take(root) == Abi.BLOCK, "no park");
      s.timers().arm(child, 60000L);
      check("asynccancel.holds", Main.waitForeignRoot(s, root), "released early");
      CancelResult r = child.clearBlockForAsync();
      check("asynccancel.removed", r == CancelResult.REMOVED, "r=" + r);
      check("asynccancel.cleared",
          child.state == FiberState.READY && child.blockedOn == null
              && child.waitToken == null,
          "state=" + child.state);
      check("asynccancel.releases", !Main.waitForeignRoot(s, root),
          "cancelled timer held");
    } finally {
      s.shutdown();
    }
  }

  /** Stale token breaks ownership, so the wait releases. */
  private static void staleTokenReleases() {
    Scheduler s = new Scheduler(1);
    try {
      virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      s.timers().arm(root, 60000L);
      check("stale.holds", Main.waitForeignRoot(s, root), "released early");
      synchronized (RtsLock.LOCK) {
        root.waitToken = new Object();
      }
      check("stale.releases", !Main.waitForeignRoot(s, root),
          "stale token held");
    } finally {
      s.shutdown();
    }
  }

  /**
   * No invented product timeout: a far-future timer holds every
   * beat, and the wait dispatches nothing (run queue untouched,
   * no steps consumed).
   */
  private static void noTimeoutHolds() {
    Scheduler s = new Scheduler(1);
    try {
      virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      s.timers().arm(root, 3600000L);
      int runqBefore;
      synchronized (RtsLock.LOCK) {
        runqBefore = s.caps.get(0).runq.size();
      }
      boolean held = true;
      for (int i = 0; i < 5; i++) {
        held &= Main.waitForeignRoot(s, root);
      }
      check("notimeout.holds", held, "invented bound released");
      int runqAfter;
      synchronized (RtsLock.LOCK) {
        runqAfter = s.caps.get(0).runq.size();
      }
      check("notimeout.no-dispatch", runqBefore == runqAfter,
          "runq " + runqBefore + " -> " + runqAfter);
    } finally {
      s.shutdown();
    }
  }

  /** The wait's own owner-inbox drain applies an in-flight fire. */
  private static void waitDrainsInbox() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      ts.arm(root, 50L);
      ts.advanceVirtual(60L);
      check("drain.still-blocked-pre-wait",
          root.state == FiberState.BLOCKED, "state=" + root.state);
      // A completion is already in the owner inbox. The old wait slept
      // for one poll interval before looking there. Count parks directly
      // instead of asserting a wall time on a busy host.
      java.lang.management.ThreadMXBean threads =
          java.lang.management.ManagementFactory.getThreadMXBean();
      long tid = Thread.currentThread().threadId();
      long before = threads.getThreadInfo(tid).getWaitedCount();
      boolean held = Main.waitForeignRoot(s, root);
      long after = threads.getThreadInfo(tid).getWaitedCount();
      check("drain.holds", held, "released early");
      check("drain.queued-before-park", after == before, "wait count " + before + " -> " + after);
      check("drain.applied-by-wait",
          root.state == FiberState.READY && root.blockedOn == null,
          "state=" + root.state);
      check("drain.releases", !Main.waitForeignRoot(s, root), "stuck pending");
    } finally {
      s.shutdown();
    }
  }

  // Exercise the same registration as the main loop with a long timeout,
  // so a missed wake cannot pass by waiting for the usual millisecond poll.
  private static void postDuringPark() throws InterruptedException {
    Scheduler s = new Scheduler(2);
    Thread owner = Thread.ofPlatform().daemon().unstarted(
        () -> s.parkForRootMessage(30_000_000_000L));
    try {
      TimerService ts = virtualTimers(s);
      Fiber root = parkable(s.newFiber(0));
      ts.arm(root, 50L);
      // The timeout must release its registration before the next carrier.
      s.parkForRootMessage(1L);
      Fiber other = s.newFiber(1);
      s.postToOwner(other, new MessageWakeup(other, new Object()));
      owner.start();
      long start = System.nanoTime();
      while (owner.isAlive() && LockSupport.getBlocker(owner) != s
          && System.nanoTime() - start < 5_000_000_000L) {
        Thread.sleep(1);
      }
      check("notify.only-root-inbox", LockSupport.getBlocker(owner) == s,
          "unrelated owner message prevented park");
      ts.advanceVirtual(60L);
      owner.join(5000);
      check("notify.post-wakes", !owner.isAlive(), "posted wake did not release carrier");
      check("notify.owner-only",
          root.state == FiberState.BLOCKED && root.blockedOn != null,
          "poster applied the completion");
      s.caps.get(0).drainInbox();
      check("notify.apply", root.state == FiberState.READY && root.blockedOn == null,
          "owner failed to apply timer wake");
      check("notify.nonzero-undrained", !s.caps.get(1).inbox.isEmpty(),
          "root stole another capability's message");
    } finally {
      LockSupport.unpark(owner);
      owner.join(5000);
      s.shutdown();
    }
  }

  /** No attached timer service: no timer pending, no fault. */
  private static void noTimerServiceReleases() {
    Scheduler s = new Scheduler(1);
    try {
      MVar done = new MVar(new ArrayList<>());
      Fiber root = parkable(s.newFiber(0));
      check("nosvc.root-blocks", done.take(root) == Abi.BLOCK, "no park");
      check("nosvc.releases", !Main.waitForeignRoot(s, root), "held");
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) throws InterruptedException {
    happyDelayReal();
    settleBeforePostHolds();
    cancelSettlePruneHoldsUntilApply();
    childTimerWakesParent();
    doneRootReleases();
    unrelatedReleases();
    asyncCancelReleases();
    staleTokenReleases();
    noTimeoutHolds();
    waitDrainsInbox();
    postDuringPark();
    noTimerServiceReleases();
    if (failed != 0) {
      System.out.println("maintimerwait-checks FAILED " + failed + "/" + total);
      System.exit(1);
    }
    System.out.println("maintimerwait-checks " + total);
  }
}
