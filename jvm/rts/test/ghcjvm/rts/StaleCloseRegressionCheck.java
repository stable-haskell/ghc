// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Failing-first regression for exact-token old-resource-close (Goal 0024
 * OLD-RESOURCE-CLOSE-EXACT-TOKEN-ADOPTED).
 *
 * <p><b>FAILING-FIRST / RED-UNVERIFIED.</b> The coordinator runs this check
 * against pre-fix code (must FAIL) and post-seam-fix code (must PASS). Every
 * group below was written TO the frozen adopted contract and has a predicted
 * RED reason citing current behavior; none has been executed in this
 * source-only slice, and no run result is claimed here.
 *
 * <p>Adopted contract under test: exact-token owner-apply {@code
 * RESOURCE_CLOSED} completion with exact {@code (fiber, WaitEdge identity)}
 * detach/check; {@link Fiber#park} dequeues only after all validation;
 * timer queue/terminal/cancel selection happens under {@link RtsLock} with
 * the post outside; owner {@link Blocker#cancel} {@code REMOVED}/{@code LOST}
 * is distinct from public {@code cancel(handle)} wake; selected-but-unposted
 * completions stay in explicitly traced service state (never only in a
 * Java-local batch). Preserved and NOT pinned to changed behavior here:
 * resource-close acceptance meaning and general blocked-indefinitely
 * behavior.
 *
 * <p>Deterministic harness only: VIRTUAL timers plus injected completions
 * ({@code advanceVirtual}, {@code shutdown}, direct owner drain via {@link
 * Capability#drainInbox}); no wall-clock sleeps, no REAL timers, no selector
 * traffic. Style mirrors {@code DelayCheck} ({@code ok}/{@code FAIL} lines,
 * deterministic summary line, exit 1 on failure) and the {@code StrerrorCheck}
 * settled-until-{@code afterWake} precedent.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes>
 * ghcjvm.rts.StaleCloseRegressionCheck}.
 */
public final class StaleCloseRegressionCheck {
  private StaleCloseRegressionCheck() {}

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
   * Group 1a: complete-then-cancel. A completion that already settled must
   * apply exactly once; an owner cancel racing it observes {@code LOST} and
   * leaves the wait state untouched (never undoes the hand-off).
   *
   * <p>Predicted RED: {@link Fiber#clearBlockForAsync} takes the legacy
   * non-{@code Blocker} branch for {@code TimerService.Handle} ({@code
   * Fiber.java:650-664}), which unconditionally clears and returns {@code
   * REMOVED} even though the edge is already {@code AWAKE}; the later owner
   * wake then no-ops on the cleared token instead of applying once.
   */
  private static void completeThenCancelLoses() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      WaitEdge edgeA = ts.arm(a, 5L).edge;
      Object parkedA = a.blockedOn;
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      ts.arm(b, 100L);
      WaitEdge edgeB = (WaitEdge) b.waitToken;
      Object parkedB = b.blockedOn;
      // Complete A's wait: fire selects + posts; the owner has not applied.
      ts.advanceVirtual(5L);
      check("g1a: fire posts A's completion",
          s.trace.contains("timer-fire") && edgeA.state() == WaitEdge.State.AWAKE,
          "trace=" + s.trace + " edgeA=" + edgeA.state());
      // Owner async-cancel racing the posted completion must LOSE.
      CancelResult r;
      synchronized (RtsLock.LOCK) {
        r = a.clearBlockForAsync();
      }
      check("g1a: cancel-after-complete observes LOST", r == CancelResult.LOST, "got=" + r);
      check("g1a: wait state intact after LOST",
          a.state == FiberState.BLOCKED && a.blockedOn == parkedA && a.waitToken == edgeA,
          "state=" + a.state + " blockedOn=" + a.blockedOn + " token=" + a.waitToken);
      // Exact token: A's completion and cancel never touch (B, edgeB).
      check("g1a: B still parked on edgeB",
          b.state == FiberState.BLOCKED && b.blockedOn == parkedB && b.waitToken == edgeB,
          "state=" + b.state + " blockedOn=" + b.blockedOn);
      check("g1a: traced state still roots edgeB",
          ts.waitEdges().contains(edgeB), "edges=" + ts.waitEdges());
      // The settled-but-unapplied completion stays traced (group 4 rule).
      check("g1a: settled A completion stays traced until owner apply",
          ts.waitEdges().contains(edgeA), "edges=" + ts.waitEdges());
      // Owner applies the completion exactly once.
      s.caps.get(0).drainInbox();
      check("g1a: completion applied once",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null
              && countTrace(s, "wakeup " + a.id) == 1
              && countTrace(s, "wakeup-noop " + a.id + " state=" + FiberState.READY) == 0,
          "state=" + a.state + " trace=" + s.trace);
      check("g1a: no stale refusal", s.staleWakeRefused == 0,
          "staleWakeRefused=" + s.staleWakeRefused);
      check("g1a: B still blocked after A's wake applied",
          b.state == FiberState.BLOCKED && b.waitToken == edgeB, "state=" + b.state);
    } finally {
      s.shutdown();
    }
  }

  /**
   * Group 1b: cancel-then-complete. A live cancel observes {@code REMOVED};
   * the removed wait then receives no completion — neither a fire wake nor
   * a later close may clear anything or inject anything.
   *
   * <p>Predicted RED (shutdown leg): {@code TimerService.shutdown} ({@code
   * TimerService.java:199-214}) posts a tokenless {@link
   * MessageBlockedIndefinitely} for every handle still in the queue,
   * including already-cancelled ones, and {@code
   * Scheduler.applyBlockedIndefinitely} ({@code Scheduler.java:863-884})
   * enqueues + requeues unconditionally — so the removed wait is resurrected
   * into a {@code RESOURCE_CLOSED} settlement.
   */
  private static void cancelThenCompleteRemoved() {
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
      check("g1b: live cancel observes REMOVED", r == CancelResult.REMOVED, "got=" + r);
      check("g1b: waiter detached",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null,
          "state=" + a.state + " blockedOn=" + a.blockedOn);
      // The removed wait's deadline passes: no completion may be injected.
      long postsBefore = countTracePrefix(s, "post ");
      ts.advanceVirtual(10L);
      check("g1b: fire injects no wake for the removed wait",
          countTracePrefix(s, "post ") == postsBefore && !s.trace.contains("timer-fire"),
          "trace=" + s.trace);
      check("g1b: fiber stays READY, never requeued",
          a.state == FiberState.READY && !s.caps.get(0).runq.contains(a),
          "state=" + a.state);
      // A removed wait receives no later close either.
      ts.shutdown();
      s.caps.get(0).drainInbox();
      check("g1b: no close enqueued for the removed wait",
          a.pendingAsyncCount() == 0, "pending=" + a.pendingAsyncSnapshot());
      check("g1b: no blocked-indef applied for the removed wait",
          countTrace(s, "blocked-indef " + a.id) == 0, "trace=" + s.trace);
      check("g1b: shutdown does not requeue the removed waiter",
          !s.caps.get(0).runq.contains(a), "runq holds a stale fiber");
    } finally {
      s.shutdown();
    }
  }

  /**
   * Group 2: cancel old handle, park a new wait on the same resource, then
   * shut down. The stale cancel/close for the old edge must not disturb the
   * new wait; shutdown applies an exact-token close to the live wait only,
   * exactly once.
   *
   * <p>Predicted RED: same root cause as group 1b ({@code
   * TimerService.java:199-214} sweeps cancelled handles; {@code
   * Scheduler.java:863-884} applies tokenless closes unconditionally), so the
   * stale close for the old edge detaches the new wait and the fiber ends
   * with two {@code RESOURCE_CLOSED} settlements instead of one. The primary
   * gate is behavioral ({@code pendingAsyncCount == 1}); the single {@code
   * blocked-indef} line assumes the fix refuses a stale close before the
   * existing apply trace, mirroring the {@code applyWake} {@code
   * <kind>-stale} convention.
   */
  private static void staleCancelNewWaitShutdown() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      // Bystander on a separate service: closes for A's edges never touch B.
      TimerService tsB = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      Fiber b = s.newFiber(0);
      b.next = ContinueResume.frame();
      tsB.arm(b, 1000L);
      WaitEdge edgeB = (WaitEdge) b.waitToken;
      Object parkedB = b.blockedOn;

      Fiber a = s.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle h1 = ts.arm(a, 1000L);
      WaitEdge edge1 = h1.edge;
      // Cancel the old handle (public cancel posts a wake; preserved).
      check("g2: public cancel succeeds", ts.cancel(h1), "cancel returned false");
      s.caps.get(0).drainInbox();
      check("g2: cancel wake applied",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null,
          "state=" + a.state);
      check("g2: applied cancel unlinks the old edge",
          !ts.waitEdges().contains(edge1), "edges=" + ts.waitEdges());
      // New wait on the same resource (simulated redispatch: the owner runs
      // the fiber again before it parks).
      synchronized (RtsLock.LOCK) {
        a.state = FiberState.RUNNING;
      }
      ts.arm(a, 1000L);
      WaitEdge edge2 = (WaitEdge) a.waitToken;
      Object parked2 = a.blockedOn;
      check("g2: re-parked on the new edge",
          a.state == FiberState.BLOCKED && edge2 != edge1 && edge2.state() == WaitEdge.State.BLOCKED,
          "state=" + a.state + " token=" + a.waitToken);
      // Shutdown selects closes under the lock and posts outside; the live
      // wait stays traced until the owner applies its close.
      ts.shutdown();
      check("g2: live close stays traced until owner apply",
          ts.waitEdges().contains(edge2), "edges=" + ts.waitEdges());
      s.caps.get(0).drainInbox();
      List<AsyncReq> pending = a.pendingAsyncSnapshot();
      check("g2: exactly one RESOURCE_CLOSED settlement",
          pending.size() == 1 && HsException.RESOURCE_CLOSED.equals(pending.get(0).exception.tag()),
          "pending=" + pending);
      check("g2: close applied exactly once",
          countTrace(s, "blocked-indef " + a.id) == 1, "trace=" + s.trace);
      check("g2: waiter detached exactly once",
          a.state == FiberState.READY && a.blockedOn == null && a.waitToken == null,
          "state=" + a.state + " blockedOn=" + a.blockedOn);
      check("g2: applied close unlinks from traced state",
          !ts.waitEdges().contains(edge2) && parked2 != null, "edges=" + ts.waitEdges());
      check("g2: bystander B undisturbed",
          b.state == FiberState.BLOCKED && b.blockedOn == parkedB && b.waitToken == edgeB
              && b.pendingAsyncCount() == 0,
          "state=" + b.state + " pending=" + b.pendingAsyncSnapshot());
    } finally {
      s.shutdown();
    }
  }

  /** Recording {@link Blocker} for the {@link Fiber#park} order legs. */
  static final class RecordingBlocker implements Blocker {
    int links;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      links++;
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.LOST;
    }
  }

  /**
   * Group 3a: a park without a {@code ResumePoint} in {@code f.next} is
   * refused and leaves every queue unchanged (runq, service queue, fiber
   * fields, plus a bystander wait).
   *
   * <p>Predicted RED: {@code TimerService.arm} ({@code
   * TimerService.java:108-137}) performs no {@code ResumePoint}/{@code
   * RUNNING} validation — it enqueues, binds, and dequeues via {@code
   * Scheduler.block} unconditionally.
   */
  private static void invalidParkNoResume() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      // Valid bystander wait first: the refused park must not disturb it.
      Fiber v = s.newFiber(0);
      v.next = ContinueResume.frame();
      ts.arm(v, 50L);
      WaitEdge edgeV = (WaitEdge) v.waitToken;
      Object parkedV = v.blockedOn;
      int edgesBefore = ts.waitEdges().size();
      Fiber f = s.newFiber(0); // RUNNING, queued, next == null: no ResumePoint.
      boolean threw = false;
      try {
        ts.arm(f, 5L);
      } catch (IllegalStateException expected) {
        threw = true;
      }
      check("g3a: park without ResumePoint refused", threw, "arm parked an invalid fiber");
      check("g3a: runq unchanged", s.caps.get(0).runq.contains(f), "fiber dequeued by refused park");
      check("g3a: service queue unchanged",
          ts.waitEdges().size() == edgesBefore, "edges=" + ts.waitEdges());
      check("g3a: fiber fields unchanged",
          f.blockedOn == null && f.waitToken == null && f.state == FiberState.RUNNING,
          "blockedOn=" + f.blockedOn + " token=" + f.waitToken + " state=" + f.state);
      check("g3a: bystander wait intact",
          v.state == FiberState.BLOCKED && v.blockedOn == parkedV && v.waitToken == edgeV
              && ts.waitEdges().contains(edgeV),
          "state=" + v.state);
    } finally {
      s.shutdown();
    }
  }

  /**
   * Group 3b: a park while not {@code RUNNING} is refused and leaves every
   * queue unchanged.
   *
   * <p>Predicted RED: same missing validation as group 3a — {@code
   * TimerService.arm} binds {@code blockedOn}/{@code waitToken} and dequeues
   * even when the fiber is not {@code RUNNING} (leaving a {@code READY} fiber
   * with wait fields set).
   */
  private static void invalidParkNotRunning() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.READY; // Queued but not dispatch-running.
      }
      int edgesBefore = ts.waitEdges().size();
      boolean threw = false;
      try {
        ts.arm(f, 5L);
      } catch (IllegalStateException expected) {
        threw = true;
      }
      check("g3b: park while not RUNNING refused", threw, "arm parked an invalid fiber");
      check("g3b: runq unchanged", s.caps.get(0).runq.contains(f), "fiber dequeued by refused park");
      check("g3b: service queue unchanged",
          ts.waitEdges().size() == edgesBefore, "edges=" + ts.waitEdges());
      check("g3b: fiber fields unchanged",
          f.blockedOn == null && f.waitToken == null && f.state == FiberState.READY,
          "blockedOn=" + f.blockedOn + " token=" + f.waitToken + " state=" + f.state);
    } finally {
      s.shutdown();
    }
  }

  /**
   * Group 3c: {@link Fiber#park} validation order — every precondition is
   * checked before {@link Blocker#link}, and a valid park dequeues only
   * after all validation.
   *
   * <p>Predicted RED (valid-park leg only): {@code Fiber.park} ({@code
   * Fiber.java:507-530}) validates before linking but never dequeues, so a
   * valid direct park leaves the fiber queued. The invalid legs pin the
   * already-correct validation-before-link order.
   */
  private static void parkValidationOrder() {
    Scheduler s = new Scheduler(1);
    try {
      RecordingBlocker rec = new RecordingBlocker();
      // Invalid: the edge names a different waiter (exact-token identity).
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Fiber other = s.newFiber(0);
      WaitEdge foreign =
          new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, rec, other, 1L);
      boolean threw = false;
      synchronized (RtsLock.LOCK) {
        try {
          Fiber.park(f, rec, foreign);
        } catch (IllegalArgumentException expected) {
          threw = true;
        }
      }
      check("g3c: foreign-waiter edge refused", threw, "park accepted another fiber's token");
      check("g3c: refused park links nothing", rec.links == 0, "links=" + rec.links);
      check("g3c: refused park dequeues nothing",
          s.caps.get(0).runq.contains(f), "fiber dequeued by refused park");
      check("g3c: refused park binds nothing",
          f.blockedOn == null && f.waitToken == null && f.state == FiberState.RUNNING,
          "state=" + f.state);
      // Invalid: no ResumePoint in f.next.
      Fiber g = s.newFiber(0); // next == null.
      WaitEdge edgeG =
          new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, rec, g, 2L);
      threw = false;
      synchronized (RtsLock.LOCK) {
        try {
          Fiber.park(g, rec, edgeG);
        } catch (IllegalStateException expected) {
          threw = true;
        }
      }
      check("g3c: missing ResumePoint refused", threw, "park accepted a fiber without ResumePoint");
      check("g3c: refused park links nothing (2)", rec.links == 0, "links=" + rec.links);
      // Valid: parks AND dequeues (dequeue after all validation).
      Fiber h = s.newFiber(0);
      h.next = ContinueResume.frame();
      WaitEdge edgeH =
          new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, rec, h, 3L);
      Object token;
      synchronized (RtsLock.LOCK) {
        token = Fiber.park(h, rec, edgeH);
      }
      check("g3c: valid park returns the edge token", token == edgeH, "token=" + token);
      check("g3c: valid park binds the wait",
          h.state == FiberState.BLOCKED && h.blockedOn == rec && h.waitToken == edgeH
              && rec.links == 1,
          "state=" + h.state + " links=" + rec.links);
      check("g3c: valid park dequeues after validation",
          !s.caps.get(0).runq.contains(h), "park left the fiber queued");
    } finally {
      s.shutdown();
    }
  }

  /**
   * Group 4: a selected-but-unapplied completion stays rooted in the
   * service's explicitly traced state — observed here only through {@link
   * TimerService#waitEdges}, the service's own traced-state accessor, never
   * by capturing the selector's Java-local batch. The owner unlinks it at
   * apply time ({@code afterWake}).
   *
   * <p>Predicted RED: {@code TimerService.fireDue} ({@code
   * TimerService.java:158-184}) polls the handle out of the queue into the
   * Java-local {@code due} list, settles the edge, and prunes it — so after
   * selection the completion is reachable only through the local batch and
   * the posted inbox message, and {@code waitEdges()} no longer contains the
   * edge until the owner applies. Single-threaded, the select-then-post
   * window inside {@code fireDue} is atomic; the observable proxy (matching
   * the {@code StrerrorCheck.snapshotInflight} precedent) is
   * posted-but-unapplied retention until owner apply.
   */
  private static void selectedUnpostedRooted() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      WaitEdge edgeF = ts.arm(f, 5L).edge;
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      ts.arm(g, 100L);
      WaitEdge edgeG = (WaitEdge) g.waitToken;
      // Select + post F's completion; the owner has not applied it.
      ts.advanceVirtual(5L);
      check("g4: completion selected", edgeF.state() == WaitEdge.State.AWAKE,
          "edgeF=" + edgeF.state());
      check("g4: selected-but-unapplied completion stays traced",
          ts.waitEdges().contains(edgeF), "edges=" + ts.waitEdges());
      check("g4: live wait stays traced BLOCKED",
          ts.waitEdges().contains(edgeG) && edgeG.state() == WaitEdge.State.BLOCKED,
          "edges=" + ts.waitEdges() + " edgeG=" + edgeG.state());
      // Exact token: F's completion never disturbs (G, edgeG).
      check("g4: G undisturbed by F's completion",
          g.state == FiberState.BLOCKED && g.waitToken == edgeG,
          "state=" + g.state + " token=" + g.waitToken);
      // Owner applies: exactly F detaches, and the applied completion
      // unlinks from traced state at owner apply.
      s.caps.get(0).drainInbox();
      check("g4: owner apply detaches exactly F",
          f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null
              && g.state == FiberState.BLOCKED && g.waitToken == edgeG,
          "f=" + f.state + " g=" + g.state);
      check("g4: applied completion unlinks from traced state",
          !ts.waitEdges().contains(edgeF) && ts.waitEdges().contains(edgeG),
          "edges=" + ts.waitEdges());
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    completeThenCancelLoses();
    cancelThenCompleteRemoved();
    staleCancelNewWaitShutdown();
    invalidParkNoResume();
    invalidParkNotRunning();
    parkValidationOrder();
    selectedUnpostedRooted();
    System.out.println("staleclose-checks " + passed + " passed, " + FAILURES.size() + " failed");
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
