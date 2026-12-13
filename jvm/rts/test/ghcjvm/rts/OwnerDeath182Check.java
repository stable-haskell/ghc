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
import java.util.concurrent.TimeUnit;

/**
 * Death-released throwTo senders: the carrier finishes and
 * ackThrowers claims RELEASED between the probe/enqueue decision and the
 * sender park (paused at the Scheduler park-pause hook). The resumed sender
 * must complete "dead" unparked on both arms — pre-fix it parked BLOCKED after
 * the final ack. Parked-before-death wakes; a live target parks and delivers.
 */
public final class OwnerDeath182Check {

  public static void main(String[] args) {
    boolean fast = Boolean.getBoolean("ghcjvm.fastRuntime");
    int passed = tally("regression.slow-owner-death-before-park", OwnerDeath182Check::slowDeath)
        + tally("positive.parked-then-death-drain-wakes-sender", OwnerDeath182Check::parkedThenDeath)
        + tally("negative.live-target-parks-not-dead", OwnerDeath182Check::liveParks);
    if (fast) {
      passed += tally("regression.masked-death-released-sender", OwnerDeath182Check::maskedDeath);
    }
    int failed = (fast ? 4 : 3) - passed;
    summary(fast ? "ownerdeath182fast" : "ownerdeath182", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static int tally(String name, AdjWake129Support.Case body) {
    return runOne(name, body) ? 1 : 0;
  }

  /** Carrier death exactly as production publishes it: DONE, then ack. */
  private static void die(Scheduler sch, Fiber target) {
    synchronized (RtsLock.LOCK) { target.state = FiberState.DONE; }
    sch.ackThrowers(target, "dead");
  }

  /** One schedule: owner-sender thread bound as carrier before it starts. */
  private static final class Rig {
    final Scheduler sch = new Scheduler(1);
    final Capability cap = sch.caps.get(0);
    final Fiber target = sch.newFiber(0);
    final Fiber sender = sch.newFiber(0);
    final HsException boom = boom();
    final String[] res = new String[1];
    final Throwable[] err = new Throwable[1];
    final CountDownLatch paused = new CountDownLatch(1);
    final CountDownLatch resume = new CountDownLatch(1);
    final Thread thread;
    AsyncReq request;

    Rig(boolean masked) {
      if (masked) {
        target.mask = Abi.MASKED_UNINTERRUPTIBLE;
      } else {
        target.osBound = true;
        synchronized (RtsLock.LOCK) { cap.dispatchingFiber = target; }
      }
      thread = new Thread(() -> {
        try { res[0] = sch.throwTo(sender, target, boom); } catch (Throwable e) { err[0] = e; }
      });
      cap.carrier = thread;
    }

    /** Pause the sender at the park hook, run whilePaused, then resume it. */
    void runPaused(AdjWake129Support.Case whilePaused) throws Throwable {
      sch.throwToParkPauseHookForTest = () -> {
        paused.countDown();
        try { req(resume.await(10L, TimeUnit.SECONDS), "sender resume latch"); }
        catch (InterruptedException e) { throw new AssertionError(e); }
      };
      try {
        thread.start();
        await(paused, "sender never paused before park section");
        whilePaused.run();
        resume.countDown();
        joinOk(thread, err, "paused throwTo");
      } finally {
        resume.countDown();
        sch.throwToParkPauseHookForTest = null;
      }
    }

    void finish() {
      synchronized (RtsLock.LOCK) { cap.dispatchingFiber = null; } sch.shutdown(); }
  }

  private static void slowDeath() throws Throwable {
    Rig rig = new Rig(false);
    rig.runPaused(() -> die(rig.sch, rig.target));
    req("dead".equals(rig.res[0]) && rig.sender.blockedOn == null && !rig.target.hasPendingAsync()
            && rig.sender.state != FiberState.BLOCKED && rig.target.raised == null,
        "slow owner death sender stranded: " + rig.res[0] + " " + rig.sender.state);
    rig.finish();
  }

  private static void maskedDeath() throws Throwable {
    Rig rig = new Rig(true);
    rig.runPaused(() -> {
      req(rig.target.maskedSlot != null, "masked slot not installed at pause");
      rig.request = rig.target.maskedSlot;
      die(rig.sch, rig.target);
      req(rig.request.released(), "death drain did not release masked request");
    });
    req("dead".equals(rig.res[0]) && rig.sender.blockedOn == null && rig.sender.state != FiberState.BLOCKED,
        "masked death-released sender stranded: " + rig.res[0] + " " + rig.sender.state);
    rig.finish();
  }

  private static void parkedThenDeath() throws Throwable {
    Rig rig = new Rig(false);
    rig.thread.start();
    joinOk(rig.thread, rig.err, "parked sender throwTo");
    req("blocked".equals(rig.res[0]) && rig.sender.blockedOn instanceof ThrowToBlocker, "sender never parked: " + rig.res[0]);
    die(rig.sch, rig.target);
    req(rig.cap.inboxPending, "death wake not posted to sender owner");
    rig.cap.carrier = Thread.currentThread();
    rig.cap.drainInbox();
    req(rig.sender.blockedOn == null && rig.sender.state == FiberState.READY, "parked sender not woken: " + rig.sender.state);
    rig.finish();
  }

  private static void liveParks() throws Throwable {
    Rig rig = new Rig(false);
    rig.runPaused(() -> {});
    req("blocked".equals(rig.res[0]) && rig.sender.blockedOn instanceof ThrowToBlocker && rig.target.raised == null
            && rig.target.hasPendingAsync(),
        "live target sender not parked pending: " + rig.res[0]);
    int[] st = new int[1];
    Throwable[] err2 = new Throwable[1];
    Thread carrier = spawn(() -> st[0] = Dispatcher.pollAsync(rig.target, "own182-live"), err2);
    joinOk(carrier, err2, "live carrier poll");
    req(st[0] == Abi.RAISE && rig.target.raised == rig.boom && rig.cap.inboxPending, "carrier did not deliver live pending");
    rig.cap.carrier = Thread.currentThread();
    rig.cap.drainInbox();
    req(rig.sender.blockedOn == null && rig.sender.state == FiberState.READY, "live sender stranded: " + rig.sender.state);
    rig.finish();
  }
}
