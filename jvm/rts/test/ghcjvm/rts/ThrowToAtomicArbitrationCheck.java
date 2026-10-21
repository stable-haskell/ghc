// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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

/** Two-owner checks for the throwTo request's raise-versus-revoke arbitration. */
public final class ThrowToAtomicArbitrationCheck {
  private static final List<String> failures = new ArrayList<>();
  private static int passed;

  private ThrowToAtomicArbitrationCheck() {}

  public static void main(String[] args) {
    runScenario(false);
    runScenario(true);
    if (!failures.isEmpty()) {
      System.out.println("failed: " + failures);
      System.exit(1);
    }
    System.out.println("throwto-atomic-arbitration-cases " + passed);
  }

  /**
   * First stage a real cross-owner throwTo request. Then commit either the
   * sender's revoke or the target's raise first, and run the competing owner
   * operation. The owner threads stay bound throughout each scenario.
   */
  private static void runScenario(boolean raiseFirst) {
    String prefix = raiseFirst ? "raise-first" : "revoke-first";
    Scheduler scheduler = new Scheduler(2);
    Fiber target = scheduler.newFiber(0);
    Fiber sender = scheduler.newFiber(1);
    Fiber senderOfKill = scheduler.newFiber(1);
    synchronized (RtsLock.LOCK) {
      scheduler.caps.get(0).runq.clear();
      scheduler.caps.get(1).runq.clear();
    }
    target.mask = Abi.MASKED_UNINTERRUPTIBLE;
    sender.mask = Abi.UNMASKED;
    HsException original = new HsException(HsException.USER, prefix + "-original");
    HsException kill = new HsException(HsException.USER, prefix + "-sender-kill");

    Owner targetOwner = null;
    Owner senderOwner = null;
    try {
      targetOwner = new Owner(scheduler, 0, prefix + "-target-owner");
      senderOwner = new Owner(scheduler, 1, prefix + "-sender-owner");
      check(prefix + ": distinct bound owners",
          targetOwner.thread != senderOwner.thread
              && scheduler.caps.get(0).carrier == targetOwner.thread
              && scheduler.caps.get(1).carrier == senderOwner.thread,
          "target=" + scheduler.caps.get(0).carrier + " sender=" + scheduler.caps.get(1).carrier);

      String ack = senderOwner.call(() -> scheduler.throwTo(sender, target, original));
      check(prefix + ": foreign throwTo blocks", "blocked".equals(ack), "ack=" + ack);
      ThrowToBlocker blocker = (ThrowToBlocker) sender.blockedOn;
      AsyncReq originalReq = blocker.request();
      Object originalToken = sender.waitToken;
      check(prefix + ": sender parked on exact blocker",
          originalToken != null && sender.waitToken == originalToken,
          "token=" + originalToken + " current=" + sender.waitToken);

      targetOwner.call(() -> {
        scheduler.caps.get(0).drainInbox();
        return null;
      });
      check(prefix + ": masked target has pending request", target.pendingAsyncCount() == 1,
          "pending=" + target.pendingAsyncCount());

      AsyncReq killReq = senderOwner.call(
          () -> sender.asyncHarness.throwTo(sender, kill, prefix + "-kill", senderOfKill));
      if (raiseFirst) {
        int targetStatus = targetOwner.call(() -> {
          target.mask = Abi.UNMASKED;
          return target.asyncHarness.tryDeliver(target, prefix + "-raise");
        });
        check(prefix + ": target wins original request", targetStatus == Abi.RAISE
                && originalReq.state() == AsyncReq.State.RAISED && target.raised == original,
            "status=" + targetStatus + " state=" + originalReq.state() + " raised=" + target.raised);

        int senderKillStatus = senderOwner.call(
            () -> sender.asyncHarness.tryDeliver(sender, prefix + "-sender-kill"));
        check(prefix + ": sender kill observes raise as LOST", senderKillStatus == -1
                && originalReq.state() == AsyncReq.State.RAISED
                && sender.blockedOn == blocker && sender.waitToken == originalToken
                && sender.deferredLostToken == originalToken && sender.deferredAsync == killReq,
            "status=" + senderKillStatus + " state=" + originalReq.state()
                + " blocked=" + sender.blockedOn + " deferred=" + sender.deferredAsync);

        senderOwner.call(() -> {
          scheduler.caps.get(1).drainInbox();
          return null;
        });
        int deferredStatus = senderOwner.call(
            () -> sender.asyncHarness.tryDeliver(sender, prefix + "-deferred-kill"));
        check(prefix + ": wake preserves and later raises sender kill", deferredStatus == Abi.RAISE
                && sender.raised == kill && killReq.state() == AsyncReq.State.RAISED
                && sender.blockedOn == null && sender.waitToken == null,
            "status=" + deferredStatus + " raised=" + sender.raised
                + " killState=" + killReq.state() + " blocked=" + sender.blockedOn);
        check(prefix + ": original sender receives delivery acknowledgement",
            hasAck(scheduler, sender.id, "delivered"), "trace=" + scheduler.trace);
      } else {
        int senderKillStatus = senderOwner.call(
            () -> sender.asyncHarness.tryDeliver(sender, prefix + "-sender-kill"));
        check(prefix + ": sender kill wins revoke", senderKillStatus == Abi.RAISE
                && originalReq.state() == AsyncReq.State.REVOKED
                && originalToken instanceof WaitEdge edge && edge.state() == WaitEdge.State.CANCELLED
                && sender.raised == kill,
            "status=" + senderKillStatus + " state=" + originalReq.state()
                + " token=" + originalToken + " raised=" + sender.raised);

        int targetStatus = targetOwner.call(() -> {
          target.mask = Abi.UNMASKED;
          return target.asyncHarness.tryDeliver(target, prefix + "-skip-revoked");
        });
        check(prefix + ": target skips revoked request without acknowledgement",
            targetStatus == -1 && originalReq.state() == AsyncReq.State.REVOKED
                && target.raised == null && target.pendingAsyncCount() == 0
                && !hasAck(scheduler, sender.id, "delivered"),
            "status=" + targetStatus + " state=" + originalReq.state()
                + " raised=" + target.raised + " pending=" + target.pendingAsyncCount()
                + " trace=" + scheduler.trace);
      }
    } catch (Throwable error) {
      check(prefix + ": owner schedule completes", false, error.toString());
    } finally {
      close(senderOwner, prefix);
      close(targetOwner, prefix);
    }
  }

  private static boolean hasAck(Scheduler scheduler, long senderId, String outcome) {
    String expected = "throwto-ack " + senderId + " " + outcome;
    return scheduler.trace.contains(expected);
  }

  private static void close(Owner owner, String label) {
    if (owner == null) return;
    try {
      owner.close();
      check(label + ": owner exits cleanly", true, "");
    } catch (Throwable error) {
      check(label + ": owner exits cleanly", false, error.toString());
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) passed++;
    else failures.add(name);
  }

  /** One capability owner with bounded, synchronous test commands. */
  private static final class Owner implements AutoCloseable {
    private final BlockingQueue<FutureTask<?>> jobs = new LinkedBlockingQueue<>();
    private final CountDownLatch ready = new CountDownLatch(1);
    private final FutureTask<Void> stop = new FutureTask<>(() -> null);
    private final Thread thread;

    Owner(Scheduler scheduler, int cap, String name) throws InterruptedException {
      thread = new Thread(() -> {
        scheduler.bindCarrier(cap);
        ready.countDown();
        try {
          for (;;) {
            FutureTask<?> job = jobs.take();
            job.run();
            if (job == stop) return;
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        } finally {
          scheduler.unbindCarrier(cap);
        }
      }, name);
      thread.setDaemon(true);
      thread.start();
      if (!ready.await(2, TimeUnit.SECONDS)) {
        throw new IllegalStateException("owner did not bind: " + name);
      }
    }

    <T> T call(Callable<T> action) throws Exception {
      FutureTask<T> task = new FutureTask<>(action);
      jobs.put(task);
      try {
        return task.get(2, TimeUnit.SECONDS);
      } catch (ExecutionException e) {
        Throwable cause = e.getCause();
        if (cause instanceof Exception exception) throw exception;
        if (cause instanceof Error error) throw error;
        throw new IllegalStateException(cause);
      } catch (TimeoutException e) {
        throw new IllegalStateException("owner command timed out", e);
      }
    }

    @Override
    public void close() throws InterruptedException {
      jobs.put(stop);
      thread.join(2_000);
      if (thread.isAlive()) {
        thread.interrupt();
        thread.join(250);
        throw new IllegalStateException("owner thread did not stop");
      }
    }
  }
}
