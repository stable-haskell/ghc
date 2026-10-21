// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * D-014 repro (failing-first, deterministic, source-only, EXECUTION UNRUN).
 *
 * <p>Defect: an inbox {@link MessageThrowTo} applied while its target is the
 * currently-dispatching fiber re-queues that fiber via {@code ready()}, and the
 * DONE path leaves the stale run-queue entry behind — so the target is
 * dispatched a second time after it is already DONE.
 *
 * <p>Gap vs the existing {@link ThrowToDeliveryCheck} coverage: DO-2 commits
 * {@code deliveringAsync} directly (no inbox, no {@code ready}); TT-2
 * "running" posts while the target sits on the run queue <em>before</em>
 * dispatch (queued-before-dispatch). Neither drains an inbox message for the
 * fiber that is <em>currently dispatching</em> (RUNNING, off the run queue,
 * inside {@link Dispatcher#run}).
 *
 * <p>Nothing here is executed: no compile, no Java, no Nix, no probes, no
 * tests were run. Frozen and untouched: the {@code applyWake} token contract
 * (D-028 review), migrate (D-015, not in this batch), and all production files
 * ({@code Scheduler}, {@code Capability}, {@code Dispatcher} are read-only
 * reference).
 */
public final class ActiveInboxThrowToCheck {
  private ActiveInboxThrowToCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  public static void main(String[] args) {
    activeInboxSelfThrow();
    queuedBeforeDispatch();
    yieldRequeuesRunning();
    blockedTargetDelivery();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("active-inbox-throwto-cases " + passed);
  }

  /**
   * D-014 repro: real code posts a {@link MessageThrowTo} to the SELF executing
   * fiber (sender is a distinct harness fiber) via {@code postToOwner}; the
   * body returns CONTINUE; the mid-dispatch inbox drain delivers; the delivery
   * is caught; then Stop ends the fiber. Expected: run queue empty afterwards,
   * no second dispatch of the target, no EXIT_FAULT. Fails while
   * {@code applyThrowToMessage} readies the currently-dispatching fiber.
   */
  private static void activeInboxSelfThrow() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      target.mask = Abi.UNMASKED;
      AtomicBoolean handlerRan = new AtomicBoolean();
      AtomicInteger bodyRuns = new AtomicInteger();
      AtomicInteger handlerRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(handlerRan, handlerRuns);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14-h", 0, 0, 0, 0);
      if (!CatchFrame.push(target, handler.self, Abi.UNMASKED)) {
        check("D-014: catch push", false, "reserve failed");
        return;
      }
      HsException ex = new HsException(HsException.USER, "d14");
      PostToSelf body = new PostToSelf(s, sender, ex, bodyRuns);
      target.next = Info.block(body, 0, Abi.FUNCTION, "d14-body", 0, 0, 0, 0);
      addRunq(s, target);
      boolean first = s.stepCapability(0);
      int runqAfterFirst = runqSize(s, 0);
      boolean second = s.stepCapability(0);
      check(
          "D-014: delivery caught by handler",
          first && handlerRan.get() && target.raised != null,
          "first=" + first + " saw=" + handlerRan.get() + " raised=" + target.raised);
      check(
          "D-014: run queue empty after dispatch",
          runqAfterFirst == 0,
          "runq=" + runqAfterFirst + " bodyRuns=" + bodyRuns.get());
      check(
          "D-014: no second dispatch of the target",
          !second && bodyRuns.get() == 1 && handlerRuns.get() == 1,
          "second=" + second + " bodyRuns=" + bodyRuns.get()
              + " handlerRuns=" + handlerRuns.get());
      check(
          "D-014: target DONE with no fault",
          target.state == FiberState.DONE
              && target.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "state=" + target.state + " fault=" + target.faultMessage()
              + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: the same inbox message posted while the target sits on the run
   * queue before dispatch (the TT-2 "running" shape). The pre-dispatch drain
   * delivers before the body runs; {@code ready()} is a no-op duplicate. Passes
   * with and without the D-014 fix.
   */
  private static void queuedBeforeDispatch() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      target.mask = Abi.UNMASKED;
      AtomicBoolean handlerRan = new AtomicBoolean();
      AtomicInteger bodyRuns = new AtomicInteger();
      AtomicInteger handlerRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(handlerRan, handlerRuns);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14q-h", 0, 0, 0, 0);
      if (!CatchFrame.push(target, handler.self, Abi.UNMASKED)) {
        check("D-014q: catch push", false, "reserve failed");
        return;
      }
      HsException ex = new HsException(HsException.USER, "d14q");
      DoneIfRun body = new DoneIfRun(bodyRuns);
      target.next = Info.block(body, 0, Abi.FUNCTION, "d14q-body", 0, 0, 0, 0);
      addRunq(s, target);
      s.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
      boolean first = s.stepCapability(0);
      int runqAfterFirst = runqSize(s, 0);
      boolean second = s.stepCapability(0);
      check(
          "D-014q: pre-dispatch delivery caught, body never ran",
          first && handlerRan.get() && bodyRuns.get() == 0,
          "first=" + first + " saw=" + handlerRan.get() + " bodyRuns=" + bodyRuns.get());
      check(
          "D-014q: run queue empty, no second dispatch",
          runqAfterFirst == 0 && !second && handlerRuns.get() == 1,
          "runq=" + runqAfterFirst + " second=" + second + " handlerRuns=" + handlerRuns.get());
      check(
          "D-014q: target DONE with no fault",
          target.state == FiberState.DONE
              && target.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "state=" + target.state + " fault=" + target.faultMessage()
              + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: a fiber that yields must be re-dispatched. The YIELD arm readies a
   * RUNNING, off-run-queue fiber <em>after</em> {@link Dispatcher#run} returns —
   * so a D-014 fix must not reject-all-RUNNING in {@code ready()}; new queued
   * fibers and YIELD legitimately need that state. Passes with and without the
   * fix.
   */
  private static void yieldRequeuesRunning() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      clearRunq(s);
      AtomicInteger runs = new AtomicInteger();
      YieldOnce body = new YieldOnce(runs);
      f.next = Info.block(body, 0, Abi.FUNCTION, "d14y-body", 0, 0, 0, 0);
      addRunq(s, f);
      boolean first = s.stepCapability(0);
      boolean second = s.stepCapability(0);
      int runqAfter = runqSize(s, 0);
      boolean third = s.stepCapability(0);
      check(
          "D-014y: YIELD requeued the RUNNING fiber",
          first && second && runs.get() == 2,
          "first=" + first + " second=" + second + " runs=" + runs.get());
      check(
          "D-014y: settled with empty run queue and no fault",
          runqAfter == 0 && !third
              && f.state == FiberState.DONE
              && f.faultMessage() == null
              && s.exitStatus() != Abi.EXIT_FAULT,
          "runq=" + runqAfter + " third=" + third + " state=" + f.state);
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  /**
   * Control: an inbox throwTo for a <em>different</em> blocked target (MVar
   * park) posted mid-dispatch of the running fiber still delivers and readies
   * that blocked target. Passes with and without the D-014 fix; pins that the
   * fix seam only skips the currently-dispatching fiber.
   */
  private static void blockedTargetDelivery() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber main = s.newFiber(0);
      Fiber blocked = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      clearRunq(s);
      blocked.mask = Abi.UNMASKED;
      AtomicBoolean blockedSaw = new AtomicBoolean();
      AtomicInteger blockedRuns = new AtomicInteger();
      CountingHandler handler = new CountingHandler(blockedSaw, blockedRuns);
      handler.self = Info.block(handler, 0, Abi.FUNCTION, "d14b-h", 0, 0, 0, 0);
      if (!CatchFrame.push(blocked, handler.self, Abi.UNMASKED)) {
        check("D-014b: catch push", false, "reserve failed");
        return;
      }
      new MVar(s.trace).take(blocked);
      HsException ex = new HsException(HsException.USER, "d14b");
      PostToOther body = new PostToOther(s, blocked, sender, ex);
      main.next = Info.block(body, 0, Abi.FUNCTION, "d14b-body", 0, 0, 0, 0);
      addRunq(s, main);
      boolean first = s.stepCapability(0);
      boolean second = s.stepCapability(0);
      int runqAfter = runqSize(s, 0);
      boolean third = s.stepCapability(0);
      check(
          "D-014b: blocked target delivered and ran",
          first && second && blockedSaw.get() && blockedRuns.get() == 1,
          "first=" + first + " second=" + second + " saw=" + blockedSaw.get()
              + " runs=" + blockedRuns.get());
      check(
          "D-014b: both fibers settled, queue empty, no fault",
          main.state == FiberState.DONE
              && blocked.state == FiberState.DONE
              && runqAfter == 0 && !third
              && s.exitStatus() != Abi.EXIT_FAULT,
          "main=" + main.state + " blocked=" + blocked.state
              + " runq=" + runqAfter + " third=" + third + " exit=" + s.exitStatus());
    } finally {
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // already unbound
      }
    }
  }

  private static void clearRunq(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Capability c : s.caps) {
        c.runq.clear();
      }
    }
  }

  private static void addRunq(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(f.capId).runq.addLast(f);
    }
  }

  private static int runqSize(Scheduler s, int cap) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(cap).runq.size();
    }
  }

  /** Body for the D-014 repro: posts a real inbox throwTo to SELF, CONTINUEs. */
  private static final class PostToSelf extends Code {
    private final Scheduler s;
    private final Fiber sender;
    private final HsException ex;
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14-body", 0, 0, 0, 0);

    PostToSelf(Scheduler s, Fiber sender, HsException ex, AtomicInteger runs) {
      this.s = s;
      this.sender = sender;
      this.ex = ex;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      s.postToOwner(f, new MessageThrowTo(f, sender, ex, true));
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the queued-before-dispatch control: must never run. */
  private static final class DoneIfRun extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14q-body", 0, 0, 0, 0);

    DoneIfRun(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      runs.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the YIELD control: yields once, then DONEs. */
  private static final class YieldOnce extends Code {
    private final AtomicInteger runs;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14y-body", 0, 0, 0, 0);

    YieldOnce(AtomicInteger runs) {
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      int n = runs.incrementAndGet();
      if (n == 1) {
        f.next = self;
        return Abi.YIELD;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body for the blocked-target control: throwTo another fiber, then DONE. */
  private static final class PostToOther extends Code {
    private final Scheduler s;
    private final Fiber target;
    private final Fiber sender;
    private final HsException ex;
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "d14b-body", 0, 0, 0, 0);
    private final Info done = Info.block(new Done(), 0, Abi.FUNCTION, "d14b-d", 0, 0, 0, 0);
    private boolean posted;

    PostToOther(Scheduler s, Fiber target, Fiber sender, HsException ex) {
      this.s = s;
      this.target = target;
      this.sender = sender;
      this.ex = ex;
    }

    @Override
    public int run(int label, Fiber f) {
      if (!posted) {
        posted = true;
        s.postToOwner(target, new MessageThrowTo(target, sender, ex, true));
        f.next = done;
        return Abi.CONTINUE;
      }
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class CountingHandler extends Code {
    final AtomicBoolean saw;
    final AtomicInteger runs;
    Info self;

    CountingHandler(AtomicBoolean saw, AtomicInteger runs) {
      this.saw = saw;
      this.runs = runs;
    }

    @Override
    public int run(int label, Fiber f) {
      // USER catch# delivers payload(), not the HsException wrapper.
      saw.set(!(f.r[0] instanceof HsException));
      runs.incrementAndGet();
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "done", 0, 0, 0, 0);
    }
  }
}
