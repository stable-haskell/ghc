// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.management.LockInfo;
import java.lang.management.ManagementFactory;
import java.lang.management.ThreadInfo;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.FutureTask;
import java.util.concurrent.TimeUnit;

/**
 * Exact D-028 claim/cleanup schedule; no timing-only race verdict.
 *
 * <p>Discriminating mutant: keep the successful group claim/canonical settlement
 * locked, but move its callback and clearWatchesOnWake immediately outside that
 * section. The paused collector then permits the owner's fresh retry to finish,
 * and its late cleanup removes the fresh roots. Compile/RED/GREEN are UNRUN.
 * This checks owner cancellation/retry through the existing helper and dispatcher,
 * not the complete asynchronous exception/catch pipeline.
 */
public final class StmWakeGenerationCheck {
  private static final long WAIT_SECONDS = 5;

  private StmWakeGenerationCheck() {}

  private static void require(boolean condition, String detail) {
    if (!condition) throw new AssertionError(detail);
  }

  private static void await(CountDownLatch latch, String detail) {
    try {
      require(latch.await(WAIT_SECONDS, TimeUnit.SECONDS), "schedule timeout: " + detail);
    } catch (InterruptedException problem) {
      Thread.currentThread().interrupt();
      throw new AssertionError("interrupted: " + detail, problem);
    }
  }

  private static void park(Fiber fiber, TVar a, TVar b, List<String> trace) {
    StmTxn txn = new StmTxn(trace);
    txn.read(a);
    txn.read(b);
    require(txn.finish(fiber, true) == StmTxn.Outcome.RETRY, "retry did not park");
    require(fiber.state == FiberState.BLOCKED && fiber.waitToken != null,
        "retry lacks a real blocked token");
  }

  private static List<TVar.Watch> drain(TVar tv) {
    List<TVar.Watch> deferred = new ArrayList<>();
    tv.commitLock.lock();
    try {
      require(tv.applyWriteLocked(tv.version(), 1, deferred), "drain write failed");
    } finally {
      tv.commitLock.unlock();
    }
    return deferred;
  }

  private static Code repark(Fiber wanted, TVar a, TVar b, List<String> trace, int[] entries) {
    return new Code() {
      private final Info entry = Info.block(
          this, 0, Abi.RETURN_POINT, "<stm-generation-repark>", 0, 0, 0, 0);

      @Override public Info info(int label) { return entry; }

      @Override public int run(int label, Fiber fiber) {
        require(label == 0 && fiber == wanted && ++entries[0] == 1, "bad retry entry");
        require(fiber.state == FiberState.RUNNING, "retry body did not enter through dispatcher");
        fiber.next = ContinueResume.frame();
        park(fiber, a, b, trace);
        return Abi.BLOCK;
      }
    };
  }

  /** Observe a real monitor owner, or a completed owner action in the gap mutant. */
  private static void observeSchedule(Thread collector, Thread owner, FutureTask<?> ownerTask) {
    long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(WAIT_SECONDS);
    while (System.nanoTime() < deadline) {
      ThreadInfo info = ManagementFactory.getThreadMXBean().getThreadInfo(owner.threadId());
      if (info != null && info.getThreadState() == Thread.State.BLOCKED) {
        LockInfo lock = info.getLockInfo();
        if (lock != null && lock.getIdentityHashCode() == System.identityHashCode(RtsLock.LOCK)
            && info.getLockOwnerId() == collector.threadId()) return;
      }
      if (ownerTask.isDone()) return;
      Thread.yield();
    }
    throw new AssertionError("schedule unavailable: no matching monitor contention or owner completion");
  }

  /** Retry interrupted joins against one shared deadline; restore only after both. */
  private static void joinOwned(Thread thread, long deadline, boolean[] interrupted) {
    while (thread.isAlive()) {
      long remaining = deadline - System.nanoTime();
      if (remaining <= 0) {
        thread.interrupt();
        throw new AssertionError("owned thread did not exit: " + thread.getName());
      }
      // Reserve the final half of the fixed cleanup window for interrupt/reap.
      if (remaining <= TimeUnit.SECONDS.toNanos(WAIT_SECONDS)) thread.interrupt();
      try {
        long slice = Math.min(remaining, TimeUnit.MILLISECONDS.toNanos(100));
        thread.join(slice / 1_000_000, (int) (slice % 1_000_000));
      } catch (InterruptedException problem) {
        interrupted[0] = true;
        thread.interrupt();
        // InterruptedException cleared the caller flag. Keep joining within
        // the original deadline instead of immediately abandoning cleanup.
      }
    }
    require(!thread.isAlive(), "owned thread did not exit: " + thread.getName());
  }

  private static void generationSurvives() throws Exception {
    List<String> trace = Collections.synchronizedList(new ArrayList<>());
    Scheduler scheduler = new Scheduler(2);
    TVar oldA = Stm.newTVar(0, trace);
    TVar oldB = Stm.newTVar(0, trace);
    TVar freshA = Stm.newTVar(0, trace);
    TVar freshB = Stm.newTVar(0, trace);
    Fiber waiter = scheduler.newFiber(0);
    Fiber writer = scheduler.newFiber(1);
    waiter.next = ContinueResume.frame();
    park(waiter, oldA, oldB, trace);
    Object oldToken = waiter.waitToken;
    CountDownLatch claimed = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    CountDownLatch attemptingCancel = new CountDownLatch(1);
    List<MessageWakeup> pending = new ArrayList<>();
    int[] entries = {0};
    FutureTask<Void> collect = new FutureTask<>(() -> {
      scheduler.bindCarrier(1);
      try {
        oldA.commitLock.lock();
        try {
          List<TVar.Watch> deferred = drain(oldA);
          require(deferred.size() == 1, "old generation was not drained exactly once");
          TVar.collectRetryWakesSeam(deferred, pending, () -> {
            claimed.countDown();
            await(release, "release claimed generation");
          });
        } finally {
          oldA.commitLock.unlock();
        }
      } finally {
        scheduler.unbindCarrier(1);
      }
      return null;
    });
    FutureTask<Void> retry = new FutureTask<>(() -> {
      await(claimed, "old claim");
      scheduler.bindCarrier(0);
      try {
        attemptingCancel.countDown();
        // Same owner-side cleanup used by async cancellation. No manual state
        // transition: cancellation makes READY, Dispatcher enters RUNNING.
        Stm.cancel(waiter);
        waiter.next = repark(waiter, freshA, freshB, trace, entries).info(0);
        require(Dispatcher.run(waiter) == Abi.BLOCK, "fresh owner retry did not block");
      } finally {
        scheduler.unbindCarrier(0);
      }
      return null;
    });
    Thread collector = new Thread(collect, "stm-old-generation-collector");
    Thread owner = new Thread(retry, "stm-fresh-generation-owner");
    collector.setDaemon(true);
    owner.setDaemon(true);
    Throwable failure = null;
    try {
      collector.start();
      owner.start();
      await(claimed, "collector claim");
      await(attemptingCancel, "owner cancellation attempt");
      observeSchedule(collector, owner, retry);
    } catch (Throwable problem) {
      failure = problem;
    } finally {
      release.countDown();
      boolean[] interrupted = {Thread.interrupted()};
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(2 * WAIT_SECONDS);
      try {
        if (interrupted[0]) {
          collector.interrupt();
          owner.interrupt();
        }
        try { joinOwned(collector, deadline, interrupted); } catch (Throwable problem) {
          if (failure == null) failure = problem; else failure.addSuppressed(problem);
        }
        try { joinOwned(owner, deadline, interrupted); } catch (Throwable problem) {
          if (failure == null) failure = problem; else failure.addSuppressed(problem);
        }
      } finally {
        if (interrupted[0]) {
          if (failure == null) failure = new AssertionError("interrupted during owned-thread cleanup");
          Thread.currentThread().interrupt();
        }
      }
    }
    if (failure != null) throw new AssertionError("claim schedule failed", failure);
    collect.get(WAIT_SECONDS, TimeUnit.SECONDS);
    retry.get(WAIT_SECONDS, TimeUnit.SECONDS);
    require(entries[0] == 1 && waiter.state == FiberState.BLOCKED, "fresh retry body/state lost");
    Object freshToken = waiter.waitToken;
    require(freshToken != oldToken && freshToken instanceof WaitEdge, "fresh token not installed");
    require(waiter.stmWatchTokens.size() == 2 && freshA.waitEdges().size() == 1
        && freshB.waitEdges().size() == 1, "old cleanup removed fresh generation roots");
    require(pending.size() == 1 && pending.get(0).token() == oldToken,
        "old generation must publish exactly its captured token");
    scheduler.bindCarrier(0);
    try {
      TVar.postRetryWakes(pending, trace);
      scheduler.caps.get(0).drainInbox();
      require(waiter.state == FiberState.BLOCKED && waiter.waitToken == freshToken,
          "stale wake consumed the current generation");
    } finally {
      scheduler.unbindCarrier(0);
    }
    scheduler.bindCarrier(1);
    try {
      StmTxn txn = new StmTxn(trace);
      txn.write(freshB, 2);
      require(txn.finish(writer, false) == StmTxn.Outcome.COMMITTED, "fresh write failed");
    } finally {
      scheduler.unbindCarrier(1);
    }
    scheduler.bindCarrier(0);
    try {
      scheduler.caps.get(0).drainInbox();
      require(waiter.state == FiberState.READY && waiter.waitToken == null
          && waiter.blockedOn == null && waiter.stmWatchTokens.isEmpty(),
          "current generation was not cleaned and woken");
    } finally {
      scheduler.unbindCarrier(0);
    }
  }

  private static void cancellationWins() {
    List<String> trace = new ArrayList<>();
    Scheduler scheduler = new Scheduler(1);
    TVar a = Stm.newTVar(0, trace);
    TVar b = Stm.newTVar(0, trace);
    Fiber waiter = scheduler.newFiber(0);
    waiter.next = ContinueResume.frame();
    park(waiter, a, b, trace);
    List<TVar.Watch> deferred = drain(a);
    scheduler.bindCarrier(0);
    try { Stm.cancel(waiter); } finally { scheduler.unbindCarrier(0); }
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakesSeam(deferred, pending, () -> {
      throw new AssertionError("cancelled generation claimed a wake");
    });
    require(pending.isEmpty() && waiter.stmWatchTokens.isEmpty()
        && a.waitEdges().isEmpty() && b.waitEdges().isEmpty(), "cancelled generation leaked");
  }

  public static void main(String[] args) throws Exception {
    generationSurvives();
    cancellationWins();
    System.out.println("STM wake generation: 2 scenarios passed");
  }
}
