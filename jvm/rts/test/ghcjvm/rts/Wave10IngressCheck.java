// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Perf Wave 10 worktree 1: scheduler ingress + NIO poll elimination.
 *
 * <p>Regression cover for the Wave 9 JFR finding (31.6% of {@code
 * mvar-pingpong:default} samples and 31.9% of {@code
 * exception-catch-unwind:async} samples in {@code KQueue.poll}):
 *
 * <ul>
 *   <li>{@link Scheduler#stepCapability} (and {@link Scheduler#step}) drain
 *       the capability owner's already-posted inbox wakes BEFORE deciding the
 *       run queue is empty, so queued wakes become runnable without an
 *       unconditional {@code pollIngress()} {@code selectNow()} syscall.
 *   <li>{@link NioWait#poll} takes a zero-registration fast path: with no
 *       signal credits pending and no live waiters it skips the {@code
 *       selectNow()} kernel call. Blocking idle semantics are intact: a live
 *       waiter or a pending credit still runs the full transport step.
 *   <li>Runnable loops service timers/NIO on a bounded per-capability tick
 *       ({@link Capability#ingressTick}, never a shared static counter) and
 *       always service ingress before genuine idle, so continuous CPU/MVar
 *       work never starves timers, NIO readiness, signals, or async
 *       exceptions.
 * </ul>
 *
 * <p>State-based assertions only — except one default-mode trace-order pin
 * (fast modes discard the trace for allocation-free dispatch) — so every
 * leg runs green in default mode and under {@code
 * -Dghcjvm.fastRuntime=true} / {@code -Dghcjvm.allowUserFfi=true}. Run:
 * {@code java -cp <classes> ghcjvm.rts.Wave10IngressCheck}.
 */
public final class Wave10IngressCheck {
  private Wave10IngressCheck() {}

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

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static int runqSize(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(cap).runq.size();
    }
  }

  private static int inboxSize(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(cap).inbox.size();
    }
  }

  private static void unbindQuiet(Scheduler s, int cap) {
    try {
      s.unbindCarrier(cap);
    } catch (RuntimeException ignored) {
      // already unbound
    }
  }

  /** A fiber parked on ContinueResume: dispatch runs it to DONE. */
  private static Fiber parkedFiber(Scheduler s, int cap) {
    Fiber f = s.newFiber(cap);
    f.next = ContinueResume.frame();
    return f;
  }

  /** A fiber body that yields {@code n} times, then returns DONE. */
  private static final class YieldLoop extends Code {
    int remaining;
    final Info frame;

    YieldLoop(int n) {
      remaining = n;
      frame = Info.block(this, 0, Abi.FUNCTION, "w10-yield", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      if (remaining > 0) {
        remaining--;
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return frame;
    }
  }

  public static void main(String[] args) throws Exception {
    System.out.println(
        "wave10-ingress mode fastRuntime=" + Scheduler.isFastRuntime());
    inboxWakeBeforeIngress();
    inboxWakeViaStep();
    multiCapMVarPingPong();
    asyncThrowToAcrossCaps();
    runnableLoopWithTimerAndNio();
    trueIdleWakeCancelClose();
    threadedSignalCancelCloseRace();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave10-ingress-cases " + passed);
  }

  /**
   * Queued capability inbox wakes when the local run queue is empty: the wake
   * becomes runnable without a spurious {@code selectNow()} on a non-poll
   * cadence tick.
   *
   * <p>Wave 10-1 strengthening: one unrelated idle NIO waiter stays
   * registered (so the {@link NioWait} zero-registration fast path cannot
   * hide a spurious ingress poll) and the per-capability {@code ingressTick}
   * is moved past {@code 0} to a non-poll boundary tick. Only the early
   * owner-inbox drain keeps this empty-{@code runq} step off the transport:
   * without it the step takes the genuine-idle branch and its unconditional
   * {@code pollIngress()} runs {@code selectNow()} against the live waiter.
   * Pure (non-fast) mode polls every runnable step by design, so the
   * zero-increment assertion applies under the fast runtime; pure mode pins
   * the exact single ingress poll instead.
   */
  private static void inboxWakeBeforeIngress() throws Exception {
    Scheduler s = new Scheduler(1);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      MVar m = new MVar(s.trace);
      Fiber a = parkedFiber(s, 0);
      int tr = m.take(a);
      check("w10-inbox: take parks", tr == Abi.BLOCK && a.state == FiberState.BLOCKED,
          "take=" + tr + " state=" + a.state);
      // The take installed its protocol resume frame (re-parks on an empty
      // cell); this leg targets scheduler ingress rather than the take
      // protocol (covered with real puts in the ping-pong leg), so install
      // plain ContinueResume for the wake dispatch.
      a.next = ContinueResume.frame();
      check("w10-inbox: runq empty with pending block", runqSize(s, 0) == 0,
          "runq=" + runqSize(s, 0));
      // Unrelated idle waiter: stays parked for the whole leg, forcing the
      // transport step on any pollIngress (no zero-registration fast path).
      Fiber idle = parkedFiber(s, 0);
      NioWait.Registration idleReg = nio.waitReadable(idle);
      check("w10-inbox: idle waiter live", !idleReg.settled
          && nio.liveWaiterCount() == 1 && idle.state == FiberState.BLOCKED,
          "settled=" + idleReg.settled + " live=" + nio.liveWaiterCount()
              + " state=" + idle.state);
      // Past the ingressTick == 0 poll boundary: a non-poll cadence tick, so
      // the runnable path must skip pollIngress (fast runtime).
      s.caps.get(0).ingressTick = 1;
      // Simulate the cross-capability hand-off publish: value published,
      // wake queued on the owner's inbox while the run queue stays empty.
      a.r[0] = "w10-handoff";
      s.postToOwner(a, new MessageHandOffComplete(a, a.waitToken, Integer.valueOf(0)));
      check("w10-inbox: wake queued with empty runq",
          inboxSize(s, 0) == 1 && runqSize(s, 0) == 0,
          "inbox=" + inboxSize(s, 0) + " runq=" + runqSize(s, 0));
      long selectsBefore = nio.selectNowCalls();
      boolean stepped = s.stepCapability(0);
      check("w10-inbox: queued wake dispatched without idle return", stepped
          && a.state == FiberState.DONE && runqSize(s, 0) == 0 && inboxSize(s, 0) == 0,
          "stepped=" + stepped + " state=" + a.state + " runq=" + runqSize(s, 0)
              + " inbox=" + inboxSize(s, 0));
      if (Scheduler.isFastRuntime()) {
        check("w10-inbox: non-poll tick skips selectNow despite live waiter",
            nio.selectNowCalls() == selectsBefore,
            "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
      } else {
        // Pure mode polls every runnable step by design (no cadence skip):
        // pin the exact single ingress poll.
        check("w10-inbox: pure mode runs exactly one ingress poll",
            nio.selectNowCalls() == selectsBefore + 1,
            "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
      }
      check("w10-inbox: idle waiter still parked", idle.state == FiberState.BLOCKED
          && nio.liveWaiterCount() == 1,
          "state=" + idle.state + " live=" + nio.liveWaiterCount());
      // Retire the idle waiter: cancel, then dispatch its wake to DONE.
      check("w10-inbox: idle cancel applies", nio.cancel(idleReg), "cancel refused");
      boolean idleStep = s.stepCapability(0);
      check("w10-inbox: idle waiter drains to DONE", idleStep
          && idle.state == FiberState.DONE && nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty(),
          "step=" + idleStep + " state=" + idle.state
              + " live=" + nio.liveWaiterCount()
              + " edges=" + nio.waitEdges().size());
      check("w10-inbox: no waiter leaked", nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty() && m.waiters() == 0,
          "live=" + nio.liveWaiterCount() + " edges=" + nio.waitEdges().size()
              + " mvarWaiters=" + m.waiters());
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // best-effort; shutdown repeats it idempotently
      }
      unbindQuiet(s, 0);
      s.shutdown();
    }
  }

  /**
   * {@link Scheduler#step} analog of the inbox-order leg: the queued wake on
   * an empty run queue is dispatched by a direct {@code step()} while the
   * unrelated idle waiter stays parked.
   *
   * <p>The carrier is bound for the whole leg ({@code bindCarrier(0)} in
   * {@code try}/{@code finally}), which is the exact valid state for the
   * Wave 10 pre-poll drain in {@link Scheduler#step}: {@code c.carrier ==
   * self} holds while this thread records no live dispatch (so {@code
   * carrierDispatchesOnAnyCap} stays false and the step proceeds — binding
   * is not dispatching). The pre-poll drain then applies the queued inbox
   * wake (a {@code handoff} trace) BEFORE the unconditional {@code
   * pollIngress()} transport step (a {@code nio-ready} trace for the
   * signalled idle waiter): in default mode the trace order pins
   * inbox-before-poll. Without the binding the drain would run only after
   * the poll, flipping that order; a mutation that skipped ingress whenever
   * the inbox is non-empty would show zero new selects instead of exactly
   * one.
   */
  private static void inboxWakeViaStep() throws Exception {
    Scheduler s = new Scheduler(1);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      MVar m = new MVar(s.trace);
      Fiber a = parkedFiber(s, 0);
      int tr = m.take(a);
      check("w10-inbox-step: take parks", tr == Abi.BLOCK && a.state == FiberState.BLOCKED,
          "take=" + tr + " state=" + a.state);
      a.next = ContinueResume.frame();
      check("w10-inbox-step: runq empty with pending block", runqSize(s, 0) == 0,
          "runq=" + runqSize(s, 0));
      Fiber idle = parkedFiber(s, 0);
      NioWait.Registration idleReg = nio.waitReadable(idle);
      check("w10-inbox-step: idle waiter live", !idleReg.settled
          && nio.liveWaiterCount() == 1 && idle.state == FiberState.BLOCKED,
          "settled=" + idleReg.settled + " live=" + nio.liveWaiterCount()
              + " state=" + idle.state);
      a.r[0] = "w10-handoff-step";
      s.postToOwner(a, new MessageHandOffComplete(a, a.waitToken, Integer.valueOf(0)));
      check("w10-inbox-step: wake queued with empty runq",
          inboxSize(s, 0) == 1 && runqSize(s, 0) == 0,
          "inbox=" + inboxSize(s, 0) + " runq=" + runqSize(s, 0));
      // Bind the carrier: the step() pre-poll drain requires c.carrier ==
      // self, while the recursive-carrier guard only refuses when this thread
      // also holds a live dispatch record — which it does not here, so the
      // step proceeds with the inbox drained before the transport poll.
      s.bindCarrier(0);
      try {
        // One pending credit so the transport poll selects the idle waiter
        // and leaves a "nio-ready" trace marker after the "handoff" apply.
        nio.signal();
        long selectsBefore = nio.selectNowCalls();
        int traceMark = s.trace.size();
        boolean stepped = s.step();
        check("w10-inbox-step: queued wake dispatched via step", stepped
            && a.state == FiberState.DONE && inboxSize(s, 0) == 0,
            "stepped=" + stepped + " state=" + a.state
                + " inbox=" + inboxSize(s, 0));
        check("w10-inbox-step: step polls live waiter exactly once",
            nio.selectNowCalls() == selectsBefore + 1,
            "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
        // Inbox-before-poll order: the handoff apply must precede the
        // transport poll's readiness selection in the trace suffix. Fast
        // modes discard the trace (allocation-free dispatch), so the order
        // pin runs in default mode while every mode pins the bound path via
        // the dispatched-plus-exactly-one-poll checks above.
        if (!Scheduler.isFastRuntime()) {
          int handoffIdx = -1;
          int readyIdx = -1;
          List<String> trace = s.trace;
          for (int i = traceMark; i < trace.size(); i++) {
            String e = trace.get(i);
            if (e.equals("handoff " + a.id)) {
              handoffIdx = i;
            } else if (e.equals("nio-ready")) {
              readyIdx = i;
            }
          }
          check("w10-inbox-step: inbox applied before transport poll",
              handoffIdx >= 0 && readyIdx >= 0 && handoffIdx < readyIdx,
              "handoffIdx=" + handoffIdx + " readyIdx=" + readyIdx
                  + " mark=" + traceMark);
        }
        // The signalled idle waiter was selected by that same poll: its wake
        // is applied by the step's per-capability drain, leaving it READY on
        // the run queue while a already ran to DONE.
        check("w10-inbox-step: idle waiter woken onto runq",
            idle.state == FiberState.READY
                && runqSize(s, 0) == 1 && nio.liveWaiterCount() == 0,
            "state=" + idle.state + " runq=" + runqSize(s, 0)
                + " live=" + nio.liveWaiterCount());
        boolean idleStep = s.step();
        check("w10-inbox-step: idle waiter drains to DONE", idleStep
            && idle.state == FiberState.DONE && nio.liveWaiterCount() == 0
            && nio.waitEdges().isEmpty(),
            "step=" + idleStep + " state=" + idle.state
                + " live=" + nio.liveWaiterCount()
                + " edges=" + nio.waitEdges().size());
      } finally {
        s.unbindCarrier(0);
      }
      check("w10-inbox-step: no waiter leaked", nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty() && m.waiters() == 0,
          "live=" + nio.liveWaiterCount() + " edges=" + nio.waitEdges().size()
              + " mvarWaiters=" + m.waiters());
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // best-effort; shutdown repeats it idempotently
      }
      unbindQuiet(s, 0);
      s.shutdown();
    }
  }

  /**
   * Multi-capability {@code mvar-pingpong} pattern: alternating take/put
   * across caps, every wake applied from the inbox with zero {@code
   * selectNow()} calls on the idle NIO service.
   */
  private static void multiCapMVarPingPong() throws Exception {
    Scheduler s = new Scheduler(2);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      MVar m = new MVar(s.trace);
      final int rounds = 20;
      for (int i = 0; i < rounds; i++) {
        int takerCap = i % 2;
        int putterCap = 1 - takerCap;
        Object v = Integer.valueOf(1000 + i);
        Fiber taker = parkedFiber(s, takerCap);
        int tr = m.take(taker);
        if (!(tr == Abi.BLOCK && taker.state == FiberState.BLOCKED)) {
          check("w10-pingpong: round " + i + " take parks", false,
              "take=" + tr + " state=" + taker.state);
          return;
        }
        Fiber putter = parkedFiber(s, putterCap);
        putter.r[1] = v;
        int pr = m.put(putter);
        if (pr != Abi.CONTINUE) {
          check("w10-pingpong: round " + i + " put continues", false, "put=" + pr);
          return;
        }
        long selectsBefore = nio.selectNowCalls();
        // The putter's own cap has no inbox work: dispatch to DONE.
        boolean putterStep = s.stepCapability(putterCap);
        // The taker's cap drains the hand-off from its inbox, then runs it.
        boolean takerRan = taker.r[0] != null && taker.r[0].equals(v);
        boolean takerStep = s.stepCapability(takerCap);
        boolean quiet = nio.selectNowCalls() == selectsBefore;
        if (!(putterStep && putter.state == FiberState.DONE)) {
          check("w10-pingpong: round " + i + " putter done", false,
              "step=" + putterStep + " state=" + putter.state);
          return;
        }
        if (!(takerRan && takerStep && taker.state == FiberState.DONE)) {
          check("w10-pingpong: round " + i + " taker woken and done", false,
              "value=" + taker.r[0] + " step=" + takerStep + " state=" + taker.state);
          return;
        }
        if (!quiet) {
          check("w10-pingpong: round " + i + " zero selectNow", false,
              "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
          return;
        }
      }
      check("w10-pingpong: 20 alternating rounds with zero selectNow", true, "");
      // The cell is EMPTY after direct hand-offs; an immediate take blocks.
      Fiber probe = parkedFiber(s, 0);
      int pr = m.take(probe);
      check("w10-pingpong: cell empty after hand-offs",
          pr == Abi.BLOCK && probe.state == FiberState.BLOCKED,
          "take=" + pr + " state=" + probe.state);
      check("w10-pingpong: no waiter leaked",
          nio.liveWaiterCount() == 0 && nio.waitEdges().isEmpty() && m.waiters() == 1,
          "live=" + nio.liveWaiterCount() + " edges=" + nio.waitEdges().size()
              + " mvarWaiters=" + m.waiters());
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // best-effort; shutdown repeats it idempotently
      }
      unbindQuiet(s, 0);
      unbindQuiet(s, 1);
      s.shutdown();
    }
  }

  /**
   * Async {@code throwTo} ({@code exception-catch-unwind:async} pattern)
   * across capabilities: delivery without NIO polling.
   */
  private static void asyncThrowToAcrossCaps() throws Exception {
    Scheduler s = new Scheduler(2);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      MVar m = new MVar(s.trace);
      Fiber target = parkedFiber(s, 1);
      int tr = m.take(target);
      check("w10-throwto: target parks", tr == Abi.BLOCK
          && target.state == FiberState.BLOCKED, "take=" + tr + " state=" + target.state);
      Fiber sender = parkedFiber(s, 0);
      HsException ex = new HsException(HsException.USER, "w10-async");
      long selectsBefore = nio.selectNowCalls();
      String res = s.throwTo(sender, target, ex);
      check("w10-throwto: foreign throwTo parks sender", "blocked".equals(res)
          && sender.state == FiberState.BLOCKED,
          "res=" + res + " sender=" + sender.state);
      boolean stepped = s.stepCapability(1);
      boolean delivered = target.raised != null || target.hasPendingAsync()
          || target.deliveringAsync;
      check("w10-throwto: async delivered across caps", stepped && delivered,
          "stepped=" + stepped + " raised=" + target.raised
              + " pending=" + target.hasPendingAsync()
              + " delivering=" + target.deliveringAsync + " state=" + target.state);
      check("w10-throwto: zero selectNow on idle NIO",
          nio.selectNowCalls() == selectsBefore,
          "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
      // No handler: the delivered async terminates the target, and the
      // death ack releases the parked sender onto its own cap's inbox.
      check("w10-throwto: uncaught async terminates target",
          target.state == FiberState.DONE && delivered
              && s.exitStatus() == Abi.EXIT_OK,
          "state=" + target.state + " raised=" + target.raised
              + " exit=" + s.exitStatus());
      boolean senderStep = s.stepCapability(0);
      check("w10-throwto: death ack releases the sender",
          senderStep && sender.state == FiberState.DONE
              && nio.selectNowCalls() == selectsBefore,
          "step=" + senderStep + " sender=" + sender.state
              + " selects=" + nio.selectNowCalls());
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // best-effort; shutdown repeats it idempotently
      }
      unbindQuiet(s, 0);
      unbindQuiet(s, 1);
      s.shutdown();
    }
  }

  /**
   * A continuously runnable fiber loop alongside a concurrent timer wake
   * (via {@link Delay}, the {@code registerDelay} entry) and real NIO
   * readiness: proves timers and NIO are never starved by runnable work,
   * on the bounded per-capability cadence.
   *
   * <p>Wave 10-1 strengthening: the runner steps at least once FIRST, moving
   * past {@code ingressTick == 0}, and only then are the timer armed and the
   * NIO pipe signaled while the loop keeps yielding. Both must complete
   * within bounded steps after arming (never on the initial tick-0 poll),
   * and no step may go idle while the runner is outstanding.
   */
  private static void runnableLoopWithTimerAndNio() throws Exception {
    Scheduler s = new Scheduler(1);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      final int yields = 300;
      Fiber runner = parkedFiber(s, 0);
      YieldLoop loop = new YieldLoop(yields);
      runner.next = loop.frame;
      // Warmup FIRST: past ingressTick == 0 before anything is armed, so a
      // later completion cannot be attributed to the initial poll.
      final int warmup = 5;
      for (int i = 0; i < warmup; i++) {
        boolean ok = s.stepCapability(0);
        if (!ok) {
          check("w10-starve: warmup step " + i + " dispatches runnable work", false,
              "idle with runner outstanding");
          return;
        }
      }
      check("w10-starve: runner still yielding after warmup",
          runner.state != FiberState.DONE && loop.remaining == yields - warmup,
          "state=" + runner.state + " remaining=" + loop.remaining);
      if (Scheduler.isFastRuntime()) {
        check("w10-starve: warmup moved past ingressTick 0",
            s.caps.get(0).ingressTick != 0,
            "tick=" + s.caps.get(0).ingressTick);
      }
      // THEN arm the timer and signal NIO while the runner keeps yielding.
      Fiber timerFiber = parkedFiber(s, 0);
      int dr = Delay.delayUs(timerFiber, 0);
      check("w10-starve: timer fiber parks", dr == Abi.BLOCK
          && timerFiber.state == FiberState.BLOCKED,
          "delay=" + dr + " state=" + timerFiber.state);
      Fiber nioFiber = parkedFiber(s, 0);
      NioWait.Registration reg = nio.waitReadable(nioFiber);
      check("w10-starve: nio fiber parks", nioFiber.state == FiberState.BLOCKED
          && nio.liveWaiterCount() == 1,
          "state=" + nioFiber.state + " live=" + nio.liveWaiterCount());
      nio.signal();
      long selectsBefore = nio.selectNowCalls();
      int timerDoneAt = -1;
      int nioDoneAt = -1;
      int runnerDoneAt = -1;
      int steps = warmup;
      final int bound = 2000;
      while (steps < bound
          && (timerDoneAt < 0 || nioDoneAt < 0 || runnerDoneAt < 0)) {
        boolean ok = s.stepCapability(0);
        steps++;
        if (!ok) {
          check("w10-starve: step " + steps + " dispatches while work outstanding", false,
              "idle with timerDone=" + timerDoneAt + " nioDone=" + nioDoneAt
                  + " runnerDone=" + runnerDoneAt);
          return;
        }
        if (timerDoneAt < 0 && timerFiber.state == FiberState.DONE) {
          timerDoneAt = steps;
        }
        if (nioDoneAt < 0 && nioFiber.state == FiberState.DONE) {
          nioDoneAt = steps;
        }
        if (runnerDoneAt < 0 && runner.state == FiberState.DONE) {
          runnerDoneAt = steps;
        }
      }
      check("w10-starve: timer fires under runnable load after arming",
          timerDoneAt >= 0 && timerDoneAt - warmup <= 10,
          "timerDoneAt=" + timerDoneAt + " armedAt=" + warmup + " steps=" + steps);
      check("w10-starve: nio readiness applied under runnable load after arming",
          nioDoneAt >= 0 && nioDoneAt - warmup <= 80,
          "nioDoneAt=" + nioDoneAt + " armedAt=" + warmup + " steps=" + steps);
      check("w10-starve: runner completes", runnerDoneAt >= 0
          && runnerDoneAt <= yields + 80,
          "runnerDoneAt=" + runnerDoneAt + " steps=" + steps);
      check("w10-starve: genuine NIO wait polled transport",
          nio.selectNowCalls() > selectsBefore,
          "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
      check("w10-starve: no waiter leaked", nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty(),
          "live=" + nio.liveWaiterCount() + " edges=" + nio.waitEdges().size());
      check("w10-starve: registration settled at apply",
          reg.settled || nioFiber.state == FiberState.DONE,
          "settled=" + reg.settled + " state=" + nioFiber.state);
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // best-effort; shutdown repeats it idempotently
      }
      unbindQuiet(s, 0);
      s.shutdown();
    }
  }

  /**
   * True idle (no waiters, no signals: no {@code selectNow()} at all),
   * wakeup (a live waiter still polls), cancellation, and close races.
   */
  private static void trueIdleWakeCancelClose() throws Exception {
    Scheduler s = new Scheduler(1);
    NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    try {
      // (a) Genuine idle: empty runq, empty inbox, idle NIO service.
      boolean idle = s.stepCapability(0);
      long selectsIdle = nio.selectNowCalls();
      s.pollIngress();
      check("w10-idle: empty step idles with zero selectNow", !idle
          && selectsIdle == 0 && nio.selectNowCalls() == 0,
          "idle=" + idle + " selects=" + nio.selectNowCalls());
      // (b) A live waiter still runs the transport step, then wakes.
      Fiber v = parkedFiber(s, 0);
      nio.waitReadable(v);
      boolean idleWait = s.stepCapability(0);
      check("w10-idle: live waiter polls transport while waiting", !idleWait
          && v.state == FiberState.BLOCKED && nio.selectNowCalls() == 1,
          "idleWait=" + idleWait + " state=" + v.state
              + " selects=" + nio.selectNowCalls());
      nio.signal();
      boolean woke = s.stepCapability(0);
      check("w10-idle: signalled waiter wakes", woke && v.state == FiberState.DONE
          && nio.selectNowCalls() == 2 && nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty(),
          "woke=" + woke + " state=" + v.state
              + " selects=" + nio.selectNowCalls()
              + " live=" + nio.liveWaiterCount());
      // (c) Owner cancel of a live wait: no completion, no strand.
      Fiber w = parkedFiber(s, 0);
      NioWait.Registration regW = nio.waitReadable(w);
      check("w10-cancel: live waiter tracked", nio.liveWaiterCount() == 1,
          "live=" + nio.liveWaiterCount());
      boolean cancelled = nio.cancel(regW);
      boolean cancelStep = s.stepCapability(0);
      int wokeAfterCancel = nio.poll();
      check("w10-cancel: cancel applies without stranding", cancelled && cancelStep
          && w.state == FiberState.DONE && wokeAfterCancel == 0
          && nio.liveWaiterCount() == 0 && nio.waitEdges().isEmpty(),
          "cancelled=" + cancelled + " step=" + cancelStep + " state=" + w.state
              + " woke=" + wokeAfterCancel);
      // A signal for the removed wait selects nothing and retains nothing.
      nio.signal();
      int wokeSurplus = nio.poll();
      check("w10-cancel: surplus signal selects nothing", wokeSurplus == 0
          && nio.liveWaiterCount() == 0 && nio.waitEdges().isEmpty(),
          "woke=" + wokeSurplus);
      // (d) Close while parked: exact-token RESOURCE_CLOSED, then idle.
      Fiber x = parkedFiber(s, 0);
      nio.waitReadable(x);
      nio.close();
      s.drainOwnerInbox(s.caps.get(0));
      boolean closedDelivered = x.state == FiberState.READY && hasResourceClosed(x);
      check("w10-close: close posts exact-token RESOURCE_CLOSED",
          closedDelivered && nio.liveWaiterCount() == 0,
          "state=" + x.state + " live=" + nio.liveWaiterCount());
      boolean closeStep = s.stepCapability(0);
      check("w10-close: closed fiber drains to DONE", closeStep
          && x.state == FiberState.DONE && nio.waitEdges().isEmpty(),
          "step=" + closeStep + " state=" + x.state);
      check("w10-close: poll after close is a silent zero", nio.poll() == 0,
          "poll=" + nio.poll());
      try {
        nio.close();
        check("w10-close: double close idempotent", true, "");
      } catch (Exception e) {
        check("w10-close: double close idempotent", false, String.valueOf(e));
      }
      try {
        nio.signal();
        check("w10-close: signal after close silent", true, "");
      } catch (Exception e) {
        check("w10-close: signal after close silent", false, String.valueOf(e));
      }
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // already closed above; idempotent
      }
      unbindQuiet(s, 0);
      s.shutdown();
    }
  }

  private static boolean hasResourceClosed(Fiber f) {
    for (AsyncReq req : f.pendingAsyncSnapshot()) {
      if (req != null && req.exception != null
          && HsException.RESOURCE_CLOSED.equals(req.exception.tag())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Concurrent signals racing cancel: no exception escapes, no fiber
   * strands, the survivor stays accounted on the same service throughout,
   * and the service ends closed with empty traced state.
   *
   * <p>Wave 10-1 strengthening: the surviving waiter lives on the SAME
   * {@link NioWait} service as the victims. Enough victims (210) are parked
   * ahead of the survivor that the bounded race budget (200 signals) can
   * never select past them onto the survivor: every race poll's budget is at
   * most the landed signals, and cumulative selections never exceed total
   * signals, so while victims wake, cancel, and settle around it the
   * survivor stays parked. Afterwards the survivor must still be accounted
   * on that same service ({@code liveWaiters == 1}), its {@code poll()} must
   * still run the {@code selectNow()} transport step with zero wakes, and a
   * signal must still wake it cleanly — proving the per-service waiter
   * accounting is not corrupted by concurrent activity on the same service.
   * A final service-wide close settles a remaining waiter with the
   * exact-token {@code RESOURCE_CLOSED} delivery.
   */
  private static void threadedSignalCancelCloseRace() throws Exception {
    Scheduler s = new Scheduler(1);
    final NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    final int victims = 210;
    final int signals = 200;
    final AtomicReference<Throwable> threadFailure = new AtomicReference<>();
    try {
      final List<Fiber> victimFibers = new ArrayList<>(victims);
      final List<NioWait.Registration> victimRegs = new ArrayList<>(victims);
      for (int i = 0; i < victims; i++) {
        Fiber v = parkedFiber(s, 0);
        victimRegs.add(nio.waitReadable(v));
        victimFibers.add(v);
      }
      // Survivor registered LAST on the same service, after every victim, so
      // race polls (budget <= landed signals <= 200 < 210 victims ahead of
      // it) can never select it while victims absorb the whole budget.
      final Fiber g = parkedFiber(s, 0);
      final NioWait.Registration regG = nio.waitReadable(g);
      check("w10-race: victims plus survivor live on one service", !regG.settled
          && nio.liveWaiterCount() == victims + 1 && g.state == FiberState.BLOCKED,
          "settled=" + regG.settled + " live=" + nio.liveWaiterCount()
              + " state=" + g.state);
      final CountDownLatch started = new CountDownLatch(1);
      Thread signaller = new Thread(() -> {
        try {
          started.countDown();
          for (int i = 0; i < signals; i++) {
            nio.signal();
          }
        } catch (Throwable t) {
          threadFailure.compareAndSet(null, t);
        }
      }, "w10-signaller");
      signaller.setDaemon(true);
      signaller.start();
      if (!started.await(30, TimeUnit.SECONDS)) {
        check("w10-race: signaller started", false, "latch timeout");
        return;
      }
      // Concurrent registration while signals land: a transient waiter is
      // registered and immediately cancelled with no poll between (same
      // thread), so the cancel is deterministic and proves registration
      // accounting holds up under inbound signals on the same service.
      final Fiber h = parkedFiber(s, 0);
      final NioWait.Registration regH = nio.waitReadable(h);
      check("w10-race: transient waiter registered under signals",
          nio.liveWaiterCount() == victims + 2,
          "live=" + nio.liveWaiterCount());
      check("w10-race: transient cancel applies", nio.cancel(regH), "cancel refused");
      // Step while signals land. Race polls select victims only: no victim
      // settles by cancel during the race, so at every poll the unsettled
      // victims ahead of the survivor outnumber the landed-signal budget.
      for (int i = 0; i < 20; i++) {
        s.stepCapability(0);
      }
      check("w10-race: survivor never selected by race polls",
          g.state == FiberState.BLOCKED && !regG.settled,
          "state=" + g.state + " settled=" + regG.settled);
      signaller.join(30000L);
      check("w10-race: signaller thread clean", threadFailure.get() == null
          && !signaller.isAlive(),
          "failure=" + threadFailure.get() + " alive=" + signaller.isAlive());
      // Consume straggler credits while victims are still live to absorb the
      // whole budget (no dispatch, no prune): the survivor stays parked.
      s.pollIngress();
      check("w10-race: survivor parked after credit settle",
          g.state == FiberState.BLOCKED && !regG.settled,
          "state=" + g.state + " settled=" + regG.settled);
      // Cancel every still-live victim, then drain every completion (victim
      // readiness wakes plus cancel wakes, plus the transient cancel wake).
      for (NioWait.Registration r : victimRegs) {
        if (!r.settled) {
          nio.cancel(r);
        }
      }
      s.drainOwnerInbox(s.caps.get(0));
      boolean allDone = false;
      for (int i = 0; i < 2000 && !allDone; i++) {
        s.stepCapability(0);
        allDone = h.state == FiberState.DONE;
        if (allDone) {
          for (Fiber v : victimFibers) {
            if (v.state != FiberState.DONE) {
              allDone = false;
              break;
            }
          }
        }
      }
      check("w10-race: every victim drained to DONE", allDone
          && h.state == FiberState.DONE,
          "h=" + h.state);
      // The survivor was live through all of the above on this same service:
      // its accounting must still reflect exactly it, its poll must still run
      // the transport step, and a signal must still wake it cleanly.
      check("w10-race: survivor still accounted", nio.liveWaiterCount() == 1
          && g.state == FiberState.BLOCKED && nio.waitEdges().size() == 1,
          "live=" + nio.liveWaiterCount() + " state=" + g.state
              + " edges=" + nio.waitEdges().size());
      long survivorSelectsBefore = nio.selectNowCalls();
      int survivorIdleWoke = nio.poll();
      check("w10-race: survivor poll still runs selectNow",
          survivorIdleWoke == 0
              && nio.selectNowCalls() > survivorSelectsBefore
              && g.state == FiberState.BLOCKED,
          "woke=" + survivorIdleWoke
              + " selects=" + nio.selectNowCalls()
              + " before=" + survivorSelectsBefore + " state=" + g.state);
      nio.signal();
      int survivorWoke = nio.poll();
      s.drainOwnerInbox(s.caps.get(0));
      boolean survivorStep = s.stepCapability(0);
      check("w10-race: survivor signal wakes fiber cleanly", survivorWoke == 1
          && survivorStep && g.state == FiberState.DONE
          && nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty(),
          "woke=" + survivorWoke + " step=" + survivorStep + " state=" + g.state
              + " live=" + nio.liveWaiterCount()
              + " edges=" + nio.waitEdges().size());
      // Service-wide close settles a remaining waiter with the exact-token
      // RESOURCE_CLOSED delivery, then idles to empty.
      Fiber z = parkedFiber(s, 0);
      nio.waitReadable(z);
      nio.close();
      s.drainOwnerInbox(s.caps.get(0));
      check("w10-race: close posts exact-token RESOURCE_CLOSED",
          z.state == FiberState.READY && hasResourceClosed(z)
              && nio.liveWaiterCount() == 0,
          "state=" + z.state + " live=" + nio.liveWaiterCount());
      boolean closeStep = s.stepCapability(0);
      check("w10-race: closed fiber drains to DONE", closeStep
          && z.state == FiberState.DONE && nio.waitEdges().isEmpty(),
          "step=" + closeStep + " state=" + z.state);
      check("w10-race: service ends closed and empty", nio.poll() == 0
          && nio.liveWaiterCount() == 0 && nio.waitEdges().isEmpty(),
          "poll=" + nio.poll() + " live=" + nio.liveWaiterCount()
              + " edges=" + nio.waitEdges().size());
      try {
        nio.close();
        check("w10-race: double close idempotent", true, "");
      } catch (Exception e) {
        check("w10-race: double close idempotent", false, String.valueOf(e));
      }
      try {
        nio.signal();
        check("w10-race: signal after close silent", true, "");
      } catch (Exception e) {
        check("w10-race: signal after close silent", false, String.valueOf(e));
      }
    } finally {
      try {
        nio.close();
      } catch (Exception ignored) {
        // already closed above; idempotent
      }
      unbindQuiet(s, 0);
      s.shutdown();
    }
  }
}
