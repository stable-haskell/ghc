// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * First-throw fast path in {@link Apply#directGateOpen}: while the raw
 * volatile {@code noAsyncThrow} speculation still holds, the gate must
 * answer without taking {@code RtsLock.LOCK} for the pending-async probe
 * (Graal JFR residual in {@code Fiber.hasPendingAsync}). Production queue
 * mutations all invalidate first ({@code Fiber.enqueueAsync} before
 * {@code addFirst}; masked-slot install only inside
 * {@code Scheduler.throwTo} after its entry invalidation), so a true flag
 * read linearizes against an empty queue.
 *
 * <p>Every leg observes the behavior only through the pre-existing
 * {@link Apply#directGateOpen} and {@link Fiber#hasPendingAsync} surface,
 * so this check compiles and runs against the unmodified control gate
 * (the held-lock regression leg is its red discriminator). The masked
 * leg prepares its pending request with a real {@link Scheduler#throwTo}
 * on a masked target (the Wave8 shape), whose entry invalidation is the
 * first invalidation of the leg; in the default slow regime the request
 * waits in the target queue, in the fast regime in its masked slot, and
 * {@code hasPendingAsync} plus the closed gate hold in both.
 */
public final class ApplyDirectGateFirstThrowCheck {
  private ApplyDirectGateFirstThrowCheck() {}

  private static int failures;

  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) {
      failures++;
    }
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static AsyncReq req(String source) {
    return new AsyncReq(0L, new HsException(HsException.USER, source), source, null);
  }

  /** Regression: pre-fix the probe blocks on RtsLock.LOCK inside hasPendingAsync. */
  private static void heldLockLeg() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    Fiber f = fiber();
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      synchronized (RtsLock.LOCK) {
        held.countDown();
        try {
          release.await(10, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
      }
    });
    AtomicBoolean done = new AtomicBoolean();
    AtomicBoolean gate = new AtomicBoolean();
    Thread probe = new Thread(() -> {
      gate.set(Apply.directGateOpen(f));
      done.set(true);
    });
    holder.start();
    boolean acquired = held.await(10, TimeUnit.SECONDS);
    probe.start();
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(2);
    while (!done.get() && System.nanoTime() < deadline) {
      Thread.sleep(5);
    }
    boolean finishedWhileHeld = done.get();
    release.countDown();
    holder.join(TimeUnit.SECONDS.toMillis(10));
    probe.join(TimeUnit.SECONDS.toMillis(10));
    check("reg-held-lock-gate-open", acquired && finishedWhileHeld && gate.get()
        && !holder.isAlive() && !probe.isAlive());
  }

  private static void postInvalidateClearLeg() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateNoAsyncThrow();
    Fiber f = fiber();
    check("pos-post-invalidate-clear-gate-open",
        Apply.directGateOpen(f) && !f.hasPendingAsync());
  }

  private static void slowPathLegs() {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateNoAsyncThrow();
    Fiber queued = fiber();
    queued.enqueueAsync(req("gate-queued"));
    check("neg-true-queue-closes-gate",
        queued.hasPendingAsync() && !Apply.directGateOpen(queued));

    // Hand-installed slot occupant, post-invalidation only (production
    // masked-slot installs happen only inside Scheduler.throwTo after
    // its entry invalidation); the genuine Scheduler-prepared masked
    // leg below does not rely on this shape alone.
    Fiber masked = fiber();
    masked.maskedSlot = req("gate-masked");
    check("neg-masked-slot-closes-gate",
        masked.hasPendingAsync() && !Apply.directGateOpen(masked));

    Fiber deferred = fiber();
    deferred.deferredAsync = req("gate-deferred");
    check("neg-deferred-closes-gate", !Apply.directGateOpen(deferred));

    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    check("neg-checking-closes-gate", !Apply.directGateOpen(checking));

    Fiber delivering = fiber();
    delivering.deliveringAsync = true;
    check("neg-delivering-closes-gate", !Apply.directGateOpen(delivering));
  }

  /**
   * Genuine masked preparation (Wave8 shape): a real
   * {@link Scheduler#throwTo} against a {@code MASKED_UNINTERRUPTIBLE}
   * target is this leg's first throw, so the scheduler's own entry
   * invalidation arms the slow path and the request is pending (masked
   * slot in the fast regime, target queue on the slow path) when the
   * gate is probed. The sender parks as {@code blocked} in both regimes.
   */
  private static void realMaskedFirstThrowLeg() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    s.bindCarrier(0);
    try {
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        s.caps.get(0).runq.clear();
      }
      target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      String ack =
          s.throwTo(sender, target, new HsException(HsException.USER, "gate-real-masked"));
      check("neg-real-masked-first-throw-pending-closes-gate",
          "blocked".equals(ack) && target.hasPendingAsync()
              && !Apply.directGateOpen(target));
    } finally {
      s.unbindCarrier(0);
    }
  }

  /**
   * Slow path after invalidation, deterministically: once speculation is
   * invalidated the gate must take the lock-backed probe, so while a
   * holder thread owns {@code RtsLock.LOCK} (latch-held, never waited on
   * via the monitor itself) the probe thread blocks entering the monitor
   * and only answers after the holder releases. The clear fiber then
   * opens the gate, exactly as the control gate does.
   */
  private static void postInvalidateLockWaitLeg() throws InterruptedException {
    RtsSwitchPoints.resetForTests();
    RtsSwitchPoints.invalidateNoAsyncThrow();
    Fiber f = fiber();
    CountDownLatch held = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    CountDownLatch started = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      synchronized (RtsLock.LOCK) {
        held.countDown();
        try {
          release.await(10, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
      }
    });
    AtomicBoolean done = new AtomicBoolean();
    AtomicBoolean gate = new AtomicBoolean();
    Thread probe = new Thread(() -> {
      started.countDown();
      gate.set(Apply.directGateOpen(f));
      done.set(true);
    });
    holder.start();
    boolean acquired = held.await(10, TimeUnit.SECONDS);
    probe.start();
    boolean probeStarted = started.await(10, TimeUnit.SECONDS);
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
    while (probe.getState() != Thread.State.BLOCKED
        && System.nanoTime() < deadline) {
      Thread.sleep(5);
    }
    boolean blockedWhileHeld = probe.getState() == Thread.State.BLOCKED && !done.get();
    release.countDown();
    holder.join(TimeUnit.SECONDS.toMillis(10));
    probe.join(TimeUnit.SECONDS.toMillis(10));
    check("neg-post-invalidate-held-lock-waits-then-open",
        acquired && probeStarted && blockedWhileHeld && gate.get()
            && !f.hasPendingAsync() && !holder.isAlive() && !probe.isAlive());
  }

  private static void raceLeg() throws Exception {
    RtsSwitchPoints.resetForTests();
    Fiber f = fiber();
    CyclicBarrier barrier = new CyclicBarrier(4);
    CountDownLatch enqueued = new CountDownLatch(1);
    AtomicReference<Throwable> error = new AtomicReference<>();
    Runnable awaitBarrier = () -> {
      try {
        barrier.await(10, TimeUnit.SECONDS);
      } catch (Exception e) {
        error.compareAndSet(null, e);
      }
    };
    Thread enqueuer = new Thread(() -> {
      awaitBarrier.run();
      try {
        RtsSwitchPoints.invalidateNoAsyncThrow();
        f.enqueueAsync(req("gate-race"));
      } catch (Throwable t) {
        error.compareAndSet(null, t);
      } finally {
        enqueued.countDown();
      }
    });
    Thread invalidator1 = new Thread(() -> {
      awaitBarrier.run();
      RtsSwitchPoints.invalidateNoAsyncThrow();
    });
    Thread invalidator2 = new Thread(() -> {
      awaitBarrier.run();
      RtsSwitchPoints.invalidateNoAsyncThrow();
    });
    enqueuer.start();
    invalidator1.start();
    invalidator2.start();
    barrier.await(10, TimeUnit.SECONDS);
    long spins = 0;
    while (enqueued.getCount() != 0 && spins < 10_000_000L) {
      Apply.directGateOpen(f);
      spins++;
    }
    boolean settled = enqueued.await(10, TimeUnit.SECONDS);
    enqueuer.join(TimeUnit.SECONDS.toMillis(10));
    invalidator1.join(TimeUnit.SECONDS.toMillis(10));
    invalidator2.join(TimeUnit.SECONDS.toMillis(10));
    check("race-monotone-after-invalidate-enqueue", settled && error.get() == null
        && f.hasPendingAsync() && !Apply.directGateOpen(f)
        && !enqueuer.isAlive() && !invalidator1.isAlive() && !invalidator2.isAlive());
  }

  public static void main(String[] args) throws Throwable {
    heldLockLeg();
    postInvalidateClearLeg();
    slowPathLegs();
    realMaskedFirstThrowLeg();
    postInvalidateLockWaitLeg();
    raceLeg();
    if (failures != 0) {
      System.out.println("apply-direct-gate-first-throw FAIL " + failures);
      System.exit(1);
    }
    System.out.println("apply-direct-gate-first-throw PASS");
  }
}
