// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.LockInfo;
import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.FutureTask;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

/** Two-owner regression for atomic throwTo raise-versus-revoke arbitration. */
public final class ThrowToAtomicArbitrationCheck {
  private static final long WAIT_MILLIS = 5_000;
  private static final List<String> failures = new ArrayList<>();
  private static int passed;

  private ThrowToAtomicArbitrationCheck() {}

  public static void main(String[] args) {
    runCase(true);  // T has entered delivery; U -> S must wait behind its claim.
    runCase(false); // U revokes first; T must leave its real wait intact.
    if (!failures.isEmpty()) {
      System.out.println("failed: " + failures);
      System.exit(1);
    }
    System.out.println("throwto-atomic-arbitration-checks " + passed);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) passed++;
    else failures.add(name);
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new AssertionError(message);
  }

  private static final class ReturnResume extends Code implements ResumePoint {
    private static final ReturnResume CODE = new ReturnResume();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "throwto-arbitration-return", 0, 0, 0, 0);

    @Override public Info info() { return FRAME; }
    @Override public Info info(int label) { return FRAME; }
    @Override public int run(int label, Fiber fiber) { return Abi.RETURN; }
  }

  /** A real interruptible wait whose cancellation can be held at the race boundary. */
  private static final class GateWait implements Blocker {
    final CountDownLatch cancelEntered = new CountDownLatch(1);
    final CountDownLatch releaseCancel = new CountDownLatch(1);
    Fiber waiter;
    WaitEdge edge;
    boolean linked;
    int unlinkCount;
    volatile boolean cancelHeldRtsLock;

    @Override public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override public void link(Fiber fiber, WaitEdge token) {
      require(Thread.holdsLock(RtsLock.LOCK), "wait link was outside RtsLock");
      require(!linked && token.resource == this && token.waiter == fiber,
          "wait linked twice or with wrong edge");
      waiter = fiber;
      edge = token;
      linked = true;
    }

    @Override public CancelResult cancel(Fiber fiber, Object token) {
      cancelHeldRtsLock = Thread.holdsLock(RtsLock.LOCK);
      cancelEntered.countDown();
      await(releaseCancel, "release gated target cancellation");
      synchronized (RtsLock.LOCK) {
        if (!linked || waiter != fiber || edge != token) return CancelResult.LOST;
        require(edge.tryCancel(), "target wait edge was already settled");
        linked = false;
        unlinkCount++;
        return CancelResult.REMOVED;
      }
    }
  }

  private static final class CaseState {
    final String label;
    final Scheduler scheduler = new Scheduler(2);
    final Fiber sender;
    final Fiber interrupter;
    final Fiber target;
    final GateWait wait = new GateWait();
    final HsException e1;
    final HsException e2;
    final CountDownLatch targetParked = new CountDownLatch(1);
    final CountDownLatch e1Posted = new CountDownLatch(1);
    final CountDownLatch e2Attempting = new CountDownLatch(1);
    Owner targetOwner;
    Owner senderOwner;
    ThrowToBlocker e1Blocker;
    WaitEdge senderEdge;
    AsyncReq e1Request;
    volatile String e1Result;
    volatile String e2Result;

    CaseState(boolean raiseFirst) {
      label = raiseFirst ? "raise-first" : "revoke-first";
      sender = fiber(0);
      interrupter = fiber(0);
      target = fiber(1);
      e1 = new HsException(HsException.USER, label + "-E1");
      e2 = new HsException(HsException.USER, label + "-E2");
    }

    private Fiber fiber(int cap) {
      Fiber f = scheduler.newFiber(cap);
      synchronized (RtsLock.LOCK) {
        scheduler.caps.get(cap).runq.remove(f);
      }
      f.next = ReturnResume.FRAME;
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      if (cap == 1) f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      return f;
    }

    void start() throws Exception {
      targetOwner = Owner.start(scheduler, 1, label + "-target-owner");
      senderOwner = Owner.start(scheduler, 0, label + "-sender-owner");
      check(label + ": distinct bound owners",
          targetOwner.thread != senderOwner.thread
              && scheduler.caps.get(1).carrier == targetOwner.thread
              && scheduler.caps.get(0).carrier == senderOwner.thread,
          "target=" + scheduler.caps.get(1).carrier + " sender=" + scheduler.caps.get(0).carrier);

      targetOwner.call(() -> {
        synchronized (RtsLock.LOCK) {
          require(target.state == FiberState.RUNNING, "target was not running before park");
          WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER, wait, target, target.id);
          Object token = Fiber.park(target, wait, edge);
          require(token == edge, "target park returned a different wait token");
        }
        targetParked.countDown();
        return null;
      });
      await(targetParked, "target parked");

      e1Result = senderOwner.call(() -> scheduler.throwTo(sender, target, e1));
      check(label + ": real cross-owner E1 parks sender", "blocked".equals(e1Result),
          "result=" + e1Result);
      synchronized (RtsLock.LOCK) {
        require(sender.blockedOn instanceof ThrowToBlocker, "sender lacks production blocker");
        e1Blocker = (ThrowToBlocker) sender.blockedOn;
        require(sender.waitToken instanceof WaitEdge, "sender lacks exact wait edge");
        senderEdge = (WaitEdge) sender.waitToken;
        e1Request = e1Blocker.request();
        require(e1Request != null && e1Request.sender == sender
            && e1Request.exception == e1 && e1Request.state() == AsyncReq.State.PENDING,
            "E1 request setup was not pending and sender-owned");
      }

      targetOwner.call(() -> {
        scheduler.caps.get(1).drainInbox();
        require(target.pendingAsyncCount() == 1, "target inbox did not install E1");
        e1Posted.countDown();
        return null;
      });
      await(e1Posted, "E1 posted");
    }

    void runRaiseFirst() throws Exception {
      FutureTask<Integer> delivery = targetOwner.submit(() -> {
        target.mask = Abi.MASKED_INTERRUPTIBLE;
        return target.asyncHarness.tryDeliver(target, "arbitration-target-E1");
      });
      await(wait.cancelEntered, "target entered the interruptible blocker cancellation");
      check("raise-first: target cancellation entered while delivery is active",
          wait.cancelHeldRtsLock, "GateWait.cancel did not observe the arbitration lock");

      FutureTask<String> competing = senderOwner.submit(() -> {
        e2Attempting.countDown();
        return scheduler.throwTo(interrupter, sender, e2);
      });
      await(e2Attempting, "U began the real U -> S throwTo");
      LockDecision decision = awaitEitherOwnerBlockedOrRevoke(
          competing, senderOwner.thread.threadId(), targetOwner.thread.threadId());
      wait.releaseCancel.countDown();

      if (decision == LockDecision.NO_DECISION) {
        // A schedule timeout is setup/liveness evidence only, never a semantic
        // failure verdict. Release both owners, then report this bounded miss.
        try {
          get(delivery, "target E1 delivery after schedule timeout");
          get(competing, "competing operation after schedule timeout");
        } finally {
          check("raise-first: arbitration schedule was observed", false,
              "neither target-owned lock nor completed revoke was observed");
        }
        return;
      }

      int targetStatus;
      try {
        targetStatus = get(delivery, "target E1 delivery");
      } catch (ExecutionException failure) {
        targetStatus = Abi.FAULT;
      } catch (TimeoutException timeout) {
        throw new AssertionError("target delivery did not finish after releasing its gate", timeout);
      }
      e2Result = get(competing, "competing U -> S throwTo");
      check("raise-first: race reached a bounded arbitration outcome",
          decision == LockDecision.TARGET_OWNS_LOCK || decision == LockDecision.REVOKE_COMPLETED,
          "decision=" + decision);
      if (decision == LockDecision.REVOKE_COMPLETED) {
        // An unlocked implementation may let E2 revoke first. In that outcome
        // E1 must be skipped without faulting T or unlinking its independent wait.
        check("raise-first: completed revoke leaves T's wait intact and fault-free",
            e1Request.state() == AsyncReq.State.REVOKED && targetStatus == -1
                && target.faultMessage() == null && target.raised == null
                && target.state == FiberState.BLOCKED && target.blockedOn == wait
                && target.waitToken == wait.edge && wait.linked && wait.unlinkCount == 0
                && wait.edge.state() == WaitEdge.State.BLOCKED
                && ackCount(scheduler, sender.id, "delivered") == 0,
            "status=" + targetStatus + " request=" + e1Request.state()
                + " fault=" + target.faultMessage() + " target=" + target.state
                + "/" + target.blockedOn + " wait=" + wait.edge.state()
                + " trace=" + scheduler.trace);
        return;
      }

      check("raise-first: target claims E1 while it owns the arbitration lock",
          targetStatus == Abi.RAISE && e1Request.state() == AsyncReq.State.RAISED
              && target.raised == e1 && target.deliveringAsync && target.faultMessage() == null
              && target.state == FiberState.READY && target.blockedOn == null
              && target.waitToken == null && !wait.linked && wait.unlinkCount == 1
              && wait.edge.state() == WaitEdge.State.CANCELLED,
          "status=" + targetStatus + " req=" + e1Request.state() + " raised=" + target.raised
              + " fault=" + target.faultMessage() + " wait=" + wait.edge.state());
      check("raise-first: sender operation preserves deferred E2 after E1 wins",
          "blocked".equals(e2Result) && sender.blockedOn == e1Blocker
              && sender.waitToken == senderEdge && sender.pendingAsyncCount() == 1
              && sender.pendingAsyncSnapshot().get(0).exception == e2
              && sender.pendingAsyncSnapshot().get(0).sender == interrupter
              && sender.deferredLostToken == senderEdge,
          "result=" + e2Result + " block=" + sender.blockedOn
              + " pending=" + sender.pendingAsyncSnapshot()
              + " lostToken=" + sender.deferredLostToken);

      senderOwner.call(() -> {
        scheduler.caps.get(0).drainInbox();
        return null;
      });
      check("raise-first: E1 wake settles the exact sender edge",
          sender.state == FiberState.READY && sender.blockedOn == null
              && sender.waitToken == null && senderEdge.state() == WaitEdge.State.AWAKE,
          "state=" + sender.state + " blocked=" + sender.blockedOn
              + " token=" + sender.waitToken + " edge=" + senderEdge.state());

      senderOwner.call(() -> {
        sender.mask = Abi.UNMASKED;
        int status = sender.asyncHarness.tryDeliver(sender, "arbitration-deferred-E2");
        require(status == Abi.RAISE, "deferred E2 did not raise after the E1 wake");
        return null;
      });
      check("raise-first: deferred E2 is delivered exactly after the E1 acknowledgement",
          sender.raised == e2 && sender.asyncHarness.lastRaised() != null
              && sender.asyncHarness.lastRaised().exception == e2
              && interrupter.state == FiberState.READY && interrupter.blockedOn == null
              && ackCount(scheduler, sender.id, "delivered") == 1
              && ackCount(scheduler, interrupter.id, "delivered") == 1,
          "S.raised=" + sender.raised + " U.state=" + interrupter.state
              + " trace=" + scheduler.trace);
    }

    void runRevokeFirst() throws Exception {
      e2Result = senderOwner.call(() -> scheduler.throwTo(interrupter, sender, e2));
      check("revoke-first: U -> S revokes the actual pending E1",
          "delivered".equals(e2Result) && e1Request.state() == AsyncReq.State.REVOKED
              && sender.raised == e2 && senderEdge.state() == WaitEdge.State.CANCELLED,
          "result=" + e2Result + " E1=" + e1Request.state()
              + " raised=" + sender.raised + " edge=" + senderEdge.state());

      int targetStatus = targetOwner.call(() -> {
        target.mask = Abi.MASKED_INTERRUPTIBLE;
        return target.asyncHarness.tryDeliver(target, "arbitration-skip-revoked-E1");
      });
      check("revoke-first: target skips revoked E1 and keeps its real wait intact",
          targetStatus == -1 && e1Request.state() == AsyncReq.State.REVOKED
              && target.raised == null && target.pendingAsyncCount() == 0
              && target.state == FiberState.BLOCKED && target.blockedOn == wait
              && target.waitToken == wait.edge && wait.linked && wait.unlinkCount == 0
              && wait.edge.state() == WaitEdge.State.BLOCKED
              && ackCount(scheduler, sender.id, "delivered") == 0,
          "status=" + targetStatus + " target=" + target.state + "/" + target.blockedOn
              + " wait=" + wait.edge.state() + " trace=" + scheduler.trace);
      check("revoke-first: revoked E1 receives no delivery acknowledgement",
          ackCount(scheduler, sender.id, "delivered") == 0,
          "trace=" + scheduler.trace);
    }

    void close() {
      wait.releaseCancel.countDown();
      closeOwner(senderOwner, label);
      closeOwner(targetOwner, label);
    }
  }

  private enum LockDecision { TARGET_OWNS_LOCK, REVOKE_COMPLETED, NO_DECISION }

  /** Observe only the schedule; semantic verdicts come from request/fiber state. */
  private static LockDecision awaitEitherOwnerBlockedOrRevoke(
      FutureTask<?> revoke, long senderOwnerId, long targetOwnerId) {
    long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(WAIT_MILLIS);
    while (System.nanoTime() < deadline) {
      ThreadInfo info = ManagementFactory.getThreadMXBean().getThreadInfo(senderOwnerId, 0);
      if (info != null && info.getThreadState() == Thread.State.BLOCKED) {
        LockInfo lock = info.getLockInfo();
        if (lock != null && lock.getIdentityHashCode() == System.identityHashCode(RtsLock.LOCK)
            && info.getLockOwnerId() == targetOwnerId) {
          return LockDecision.TARGET_OWNS_LOCK;
        }
      }
      if (revoke.isDone()) return LockDecision.REVOKE_COMPLETED;
      try {
        TimeUnit.MILLISECONDS.sleep(1);
      } catch (InterruptedException problem) {
        Thread.currentThread().interrupt();
        return LockDecision.NO_DECISION;
      }
    }
    return LockDecision.NO_DECISION;
  }

  private static void runCase(boolean raiseFirst) {
    CaseState test = new CaseState(raiseFirst);
    try {
      test.start();
      if (raiseFirst) test.runRaiseFirst();
      else test.runRevokeFirst();
    } catch (Throwable problem) {
      check(test.label + ": scenario completes", false, problem.toString());
    } finally {
      test.close();
    }
  }

  private static long ackCount(Scheduler scheduler, long senderId, String result) {
    String expected = "throwto-ack " + senderId + " " + result;
    synchronized (scheduler.trace) {
      return scheduler.trace.stream().filter(expected::equals).count();
    }
  }

  private static void await(CountDownLatch latch, String label) {
    try {
      require(latch.await(WAIT_MILLIS, TimeUnit.MILLISECONDS), "timeout waiting for " + label);
    } catch (InterruptedException problem) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted waiting for " + label, problem);
    }
  }

  private static <T> T get(FutureTask<T> task, String label) throws Exception {
    try {
      return task.get(WAIT_MILLIS, TimeUnit.MILLISECONDS);
    } catch (ExecutionException problem) {
      Throwable cause = problem.getCause();
      if (cause instanceof Exception exception) throw exception;
      if (cause instanceof Error error) throw error;
      throw new AssertionError(label + " failed", cause);
    }
  }

  private static void closeOwner(Owner owner, String label) {
    if (owner == null) return;
    try {
      owner.close();
      check(label + ": owner exits", true, "");
    } catch (Throwable problem) {
      check(label + ": owner exits", false, problem.toString());
    }
  }

  private static final class Owner implements AutoCloseable {
    private final BlockingQueue<FutureTask<?>> jobs = new LinkedBlockingQueue<>();
    private final CountDownLatch ready = new CountDownLatch(1);
    private final FutureTask<Void> stop = new FutureTask<>(() -> null);
    private final Thread thread;
    private volatile Throwable startupFailure;

    private Owner(Scheduler scheduler, int cap, String name) {
      thread = new Thread(() -> {
        boolean bound = false;
        try {
          scheduler.bindCarrier(cap);
          bound = true;
          ready.countDown();
          for (;;) {
            FutureTask<?> job = jobs.take();
            job.run();
            if (job == stop) return;
          }
        } catch (InterruptedException problem) {
          Thread.currentThread().interrupt();
        } catch (Throwable problem) {
          startupFailure = problem;
          ready.countDown();
        } finally {
          if (bound) scheduler.unbindCarrier(cap);
        }
      }, name);
      thread.setDaemon(true);
    }

    static Owner start(Scheduler scheduler, int cap, String name) throws Exception {
      Owner owner = new Owner(scheduler, cap, name);
      owner.thread.start();
      boolean started;
      try {
        started = owner.ready.await(WAIT_MILLIS, TimeUnit.MILLISECONDS);
      } catch (InterruptedException interrupted) {
        owner.stopOwnedThread();
        throw interrupted;
      }
      if (!started) {
        owner.stopOwnedThread();
        throw new IllegalStateException("owner failed to bind: " + name);
      }
      if (owner.startupFailure != null) {
        owner.stopOwnedThread();
        throw new IllegalStateException("owner startup failed: " + name, owner.startupFailure);
      }
      return owner;
    }

    <T> FutureTask<T> submit(Callable<T> action) throws InterruptedException {
      FutureTask<T> task = new FutureTask<>(action);
      jobs.put(task);
      return task;
    }

    <T> T call(Callable<T> action) throws Exception {
      return get(submit(action), "owner command");
    }

    private void stopOwnedThread() throws InterruptedException {
      boolean interrupted = Thread.interrupted();
      boolean timedOut = false;
      long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(WAIT_MILLIS);
      try {
        // The queue is unbounded, so add is nonblocking even if cleanup began
        // with the caller's interrupt flag set.
        jobs.add(stop);
        while (thread.isAlive()) {
          long remaining = deadline - System.nanoTime();
          if (remaining <= 0) {
            if (timedOut) {
              throw new IllegalStateException("owner survived bounded cleanup");
            }
            timedOut = true;
            thread.interrupt();
            deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(250);
            continue;
          }
          try {
            thread.join(Math.max(1, TimeUnit.NANOSECONDS.toMillis(remaining)));
          } catch (InterruptedException problem) {
            interrupted = true;
          }
        }
      } finally {
        if (interrupted) Thread.currentThread().interrupt();
      }
    }

    @Override public void close() throws InterruptedException {
      stopOwnedThread();
    }
  }
}
