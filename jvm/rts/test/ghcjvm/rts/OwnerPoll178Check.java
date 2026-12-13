// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.boom;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.summary;
import static ghcjvm.rts.Owner178Support.await;
import static ghcjvm.rts.Owner178Support.joinOk;
import static ghcjvm.rts.Owner178Support.spawn;

import java.util.concurrent.CountDownLatch;

/**
 * Non-owner safe-point polls while an owner activity is open (own178):
 * a bound carrier's safe-point drain must poll only its own fiber's
 * pending work and never drain the foreign inbox (pre-fix: "owner
 * activity owned by another thread" fault, delivery lost). The queued
 * case serializes dequeue against a locked enqueue. All schedules are
 * latch/RtsLock barriers — no sleeps, no retries. The {@code fast}
 * argument runs the schedule cases under the fast runtime.
 */
public final class OwnerPoll178Check {
  private OwnerPoll178Check() {}

  public static void main(String[] args) {
    boolean fast = args.length > 0 && args[0].equals("fast");
    int passed = 0;
    int failed = 0;
    if (runOne("regression.nonowner-safe-point-owner-open",
        OwnerPoll178Check::nonOwnerWhileOwnerOpen)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("regression.pending-dequeue-vs-enqueue-locked",
        OwnerPoll178Check::dequeueVsEnqueue)) {
      passed++;
    } else {
      failed++;
    }
    summary(fast ? "ownerpoll178fast" : "ownerpoll178", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void nonOwnerWhileOwnerOpen() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Capability cap = sch.caps.get(0);
    Fiber target = sch.newFiber(0);
    target.osBound = true;
    Fiber sender = sch.newFiber(0);
    HsException boom = boom();
    AsyncReq request = sch.harnessOf(target).throwTo(target, boom, "own178", sender);
    sch.postToOwner(target, new MessageWakeup(target, new Object()));
    req(cap.inboxPending, "inbox sentinel not pending");
    CountDownLatch open = new CountDownLatch(1);
    CountDownLatch release = new CountDownLatch(1);
    Throwable[] ownerErr = new Throwable[1];
    Thread owner = new Thread(() -> {
      try {
        OwnerActivity act = OwnerActivity.begin(sch, cap);
        open.countDown();
        if (!release.await(10L, java.util.concurrent.TimeUnit.SECONDS)) {
          throw new AssertionError("owner release latch");
        }
        act.close();
      } catch (Throwable t) {
        ownerErr[0] = t;
      }
    });
    cap.carrier = owner;
    owner.start();
    await(open, "owner activity never opened");
    Throwable[] err = new Throwable[1];
    Thread carrier = spawn(() -> Dispatcher.drainAtSafePoint(target, cap), err);
    joinOk(carrier, err, "non-owner safe point under open owner activity");
    req(target.deliveringAsync && target.raised == boom && request.delivered(),
        "non-owner poll did not deliver own pending");
    req(cap.inboxPending, "non-owner drained the foreign inbox");
    req(!(sender.blockedOn instanceof ThrowToBlocker), "sender parked by non-owner poll");
    release.countDown();
    joinOk(owner, ownerErr, "owner activity close");
    cap.carrier = Thread.currentThread();
    cap.drainInbox();
    req(!cap.inboxPending, "owner drain ignored after non-owner poll");
    sch.shutdown();
  }

  private static void dequeueVsEnqueue() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Fiber target = sch.newFiber(0);
    Fiber sender = sch.newFiber(0);
    AsyncHarness h = sch.harnessOf(target);
    AsyncReq oldReq = h.prepare(boom(), "own178-old", sender);
    AsyncReq[] got = new AsyncReq[1];
    AsyncReq[] fresh = new AsyncReq[1];
    CountDownLatch entered = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(1);
    Thread poller = new Thread(() -> {
      entered.countDown();
      got[0] = target.pollAsync();
      done.countDown();
    });
    synchronized (RtsLock.LOCK) {
      h.enqueuePrepared(target, oldReq);
      poller.start();
      await(entered, "poller never reached dequeue");
      fresh[0] = h.prepare(boom(), "own178-new", sender);
      h.enqueuePrepared(target, fresh[0]);
    }
    await(done, "poller never dequeued");
    poller.join(5000L);
    req(got[0] == fresh[0], "dequeue raced locked enqueue, got " + got[0]);
    req(target.pollAsync() == oldReq, "locked LIFO order lost");
    req(target.pollAsync() == null && !target.hasPendingAsync(), "phantom pending");
    sch.shutdown();
  }
}
