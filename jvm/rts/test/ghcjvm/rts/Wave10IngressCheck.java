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
 * <p>State-based assertions only (no trace dependence), so every leg runs
 * identically in default mode and under {@code -Dghcjvm.fastRuntime=true} /
 * {@code -Dghcjvm.allowUserFfi=true}. Run: {@code java -cp <classes>
 * ghcjvm.rts.Wave10IngressCheck}.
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
   * becomes runnable with zero {@code selectNow()} calls on an idle NIO
   * service.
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
      // Simulate the cross-capability hand-off publish: value published,
      // wake queued on the owner's inbox while the run queue stays empty.
      a.r[0] = "w10-handoff";
      s.postToOwner(a, new MessageHandOffComplete(a, a.waitToken, Integer.valueOf(0)));
      check("w10-inbox: wake queued with empty runq",
          inboxSize(s, 0) == 1 && runqSize(s, 0) == 0,
          "inbox=" + inboxSize(s, 0) + " runq=" + runqSize(s, 0));
      long selectsBefore = nio.selectNowCalls();
      check("w10-inbox: no live NIO waiters", nio.liveWaiterCount() == 0,
          "live=" + nio.liveWaiterCount());
      boolean stepped = s.stepCapability(0);
      check("w10-inbox: queued wake dispatched without idle return", stepped
          && a.state == FiberState.DONE && runqSize(s, 0) == 0 && inboxSize(s, 0) == 0,
          "stepped=" + stepped + " state=" + a.state + " runq=" + runqSize(s, 0)
              + " inbox=" + inboxSize(s, 0));
      check("w10-inbox: zero selectNow on idle NIO", nio.selectNowCalls() == selectsBefore,
          "selects=" + nio.selectNowCalls() + " before=" + selectsBefore);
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
      int steps = 0;
      final int bound = 2000;
      while (steps < bound
          && (timerDoneAt < 0 || nioDoneAt < 0 || runnerDoneAt < 0)) {
        s.stepCapability(0);
        steps++;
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
      check("w10-starve: timer fires under runnable load", timerDoneAt >= 0
          && timerDoneAt <= 10, "timerDoneAt=" + timerDoneAt + " steps=" + steps);
      check("w10-starve: nio readiness applied under runnable load", nioDoneAt >= 0
          && nioDoneAt <= 80, "nioDoneAt=" + nioDoneAt + " steps=" + steps);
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
   * Concurrent signals racing cancel/close: no exception escapes, no fiber
   * strands, the service ends closed with empty traced state.
   */
  private static void threadedSignalCancelCloseRace() throws Exception {
    Scheduler s = new Scheduler(1);
    final NioWait nio = new NioWait(s.trace);
    s.attachNio(nio);
    s.attachTimers(new TimerService(TimerService.Mode.VIRTUAL, s.trace));
    final AtomicReference<Throwable> threadFailure = new AtomicReference<>();
    try {
      final Fiber f = parkedFiber(s, 0);
      final NioWait.Registration reg = nio.waitReadable(f);
      final CountDownLatch started = new CountDownLatch(1);
      Thread signaller = new Thread(() -> {
        try {
          started.countDown();
          for (int i = 0; i < 200; i++) {
            try {
              nio.signal();
            } catch (java.io.IOException ignored) {
              // close won the race: credit rolled back, stop signalling
              return;
            }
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
      // Step while signals land: the waiter may wake, or stay parked.
      for (int i = 0; i < 20; i++) {
        s.stepCapability(0);
        if (f.state == FiberState.DONE) {
          break;
        }
      }
      // Cancel-then-close, then drain every completion the race posted.
      nio.cancel(reg);
      nio.close();
      signaller.join(30000L);
      s.drainOwnerInbox(s.caps.get(0));
      if (f.state != FiberState.DONE) {
        s.stepCapability(0);
      }
      check("w10-race: signaller thread clean", threadFailure.get() == null
          && !signaller.isAlive(),
          "failure=" + threadFailure.get() + " alive=" + signaller.isAlive());
      check("w10-race: fiber never stranded",
          f.state == FiberState.READY || f.state == FiberState.DONE
              || f.state == FiberState.RUNNING,
          "state=" + f.state);
      check("w10-race: service ends closed and empty", nio.liveWaiterCount() == 0
          && nio.waitEdges().isEmpty() && nio.poll() == 0,
          "live=" + nio.liveWaiterCount() + " edges=" + nio.waitEdges().size());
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
