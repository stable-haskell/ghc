// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.boom;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.summary;
import static ghcjvm.rts.Owner178Support.joinOk;
import static ghcjvm.rts.Owner178Support.spawn;

/**
 * Dispatch-marker delivery on both throwTo paths (own178): with the
 * bound target's marker claimed, the owner (direct) and inbox
 * (message) paths enqueue without delivering and park the sender
 * inside the delivery lock section; the carrier then delivers at its
 * own safe point and the parked sender is released — never stranded
 * BLOCKED on an already-delivered request. Masked-uninterruptible
 * and revoked requests refuse delivery at a non-owner poll.
 */
public final class OwnerMarker178Check {
  private OwnerMarker178Check() {}

  public static void main(String[] args) {
    int passed = 0;
    int failed = 0;
    if (runOne("positive.marker-direct-park-carrier-deliver",
        OwnerMarker178Check::markerDirect)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("positive.marker-message-defer-carrier-deliver",
        OwnerMarker178Check::markerMessage)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("negative.masked-and-revoked-nonowner-poll",
        OwnerMarker178Check::maskedAndRevoked)) {
      passed++;
    } else {
      failed++;
    }
    summary("ownermarker178", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  /** Carrier delivers at its safe point; the parked sender wakes. */
  private static void carrierDeliverAndWake(
      Scheduler sch, Capability cap, Fiber target, Fiber sender, HsException boom)
      throws Throwable {
    Throwable[] err = new Throwable[1];
    int[] st = new int[1];
    Thread carrier = spawn(() -> {
      st[0] = Dispatcher.pollAsync(target, "own178-marker");
    }, err);
    joinOk(carrier, err, "carrier marker poll");
    req(st[0] == Abi.RAISE && target.raised == boom && target.deliveringAsync,
        "carrier did not deliver at marker safe point");
    req(cap.inboxPending, "sender wake was not posted to its owner");
    cap.drainInbox();
    req(sender.blockedOn == null && sender.state == FiberState.READY,
        "sender stranded after carrier delivery: " + sender.state);
  }

  private static void markerDirect() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Capability cap = sch.caps.get(0);
    cap.carrier = Thread.currentThread();
    Fiber target = sch.newFiber(0);
    target.osBound = true;
    Fiber sender = sch.newFiber(0);
    HsException boom = boom();
    synchronized (RtsLock.LOCK) {
      cap.dispatchingFiber = target;
    }
    String result = sch.throwTo(sender, target, boom);
    req("blocked".equals(result) && sender.blockedOn instanceof ThrowToBlocker,
        "direct marker path did not park sender: " + result);
    req(target.raised == null && target.hasPendingAsync(),
        "owner delivered into dispatching bound target");
    carrierDeliverAndWake(sch, cap, target, sender, boom);
    synchronized (RtsLock.LOCK) {
      cap.dispatchingFiber = null;
    }
    sch.shutdown();
  }

  private static void markerMessage() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Capability cap = sch.caps.get(0);
    cap.carrier = Thread.currentThread();
    Fiber target = sch.newFiber(0);
    target.osBound = true;
    Fiber sender = sch.newFiber(0);
    HsException boom = boom();
    synchronized (RtsLock.LOCK) {
      cap.dispatchingFiber = target;
    }
    Throwable[] err = new Throwable[1];
    Thread foreign = spawn(() -> sch.throwTo(sender, target, boom), err);
    joinOk(foreign, err, "foreign throwTo");
    req(sender.blockedOn instanceof ThrowToBlocker, "foreign sender never parked");
    cap.drainInbox();
    req(target.raised == null && target.hasPendingAsync()
            && sender.blockedOn instanceof ThrowToBlocker,
        "message path delivered into dispatching target");
    carrierDeliverAndWake(sch, cap, target, sender, boom);
    synchronized (RtsLock.LOCK) {
      cap.dispatchingFiber = null;
    }
    sch.shutdown();
  }

  private static void maskedAndRevoked() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Capability cap = sch.caps.get(0);
    cap.carrier = Thread.currentThread();
    Fiber target = sch.newFiber(0);
    Fiber sender = sch.newFiber(0);
    HsException boom = boom();
    AsyncReq request = sch.harnessOf(target).throwTo(target, boom, "own178-masked", sender);
    target.mask = Abi.MASKED_UNINTERRUPTIBLE;
    Throwable[] err = new Throwable[1];
    Thread carrier = spawn(() -> Dispatcher.drainAtSafePoint(target, cap), err);
    joinOk(carrier, err, "masked non-owner poll");
    req(!target.deliveringAsync && target.raised == null && target.hasPendingAsync()
            && !request.delivered(),
        "masked-uninterruptible pending delivered at non-owner poll");
    target.mask = Abi.UNMASKED;
    req(Dispatcher.pollAsync(target, "own178-unmasked") == Abi.RAISE && request.delivered(),
        "unmasked pending never delivered");
    Fiber dead = sch.newFiber(0);
    AsyncReq revoked = sch.harnessOf(dead).prepare(boom(), "own178-revoked", sender);
    revoked.claimRevoked();
    dead.enqueueAsync(revoked);
    Throwable[] err2 = new Throwable[1];
    Thread carrier2 = spawn(() -> Dispatcher.drainAtSafePoint(dead, cap), err2);
    joinOk(carrier2, err2, "revoked non-owner poll");
    req(dead.raised == null && !dead.hasPendingAsync() && !revoked.delivered(),
        "revoked request delivered at non-owner poll");
    sch.shutdown();
  }
}
