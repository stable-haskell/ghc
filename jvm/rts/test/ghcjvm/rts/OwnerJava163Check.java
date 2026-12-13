// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.boom;
import static ghcjvm.rts.AdjWake129Support.freeAll;
import static ghcjvm.rts.AdjWake129Support.pump;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.startChain;
import static ghcjvm.rts.AdjWake129Support.summary;
import static ghcjvm.rts.AdjWake129Support.timed;
import static ghcjvm.rts.Owner178Support.await;
import static ghcjvm.rts.Owner178Support.joinOk;
import static ghcjvm.rts.Owner178Support.spawn;

import ghcjvm.rts.AdjWake129Codes.DelayLeaf;
import ghcjvm.rts.AdjWake129Codes.Sink;
import java.util.concurrent.CountDownLatch;

/**
 * The exact removed-barrier java163.out schedule (own178): the delay
 * leaf carries NO entered/release latches, so the owner thread pumps
 * stepCapability immediately after startChain and races the forkOS
 * carrier's first dispatch for the initial capability-0 owner binding
 * — the schedule that failed pre-fix with "leaf never blocked on
 * timer, calls=0" plus the foreign owner-activity fault. The throwTo
 * is queued only once the leaf is timer-blocked, exactly as in
 * java163.out; delivery at the wake and the terminal exit are pinned.
 */
public final class OwnerJava163Check {
  private OwnerJava163Check() {}

  public static void main(String[] args) {
    int passed = 0;
    int failed = 0;
    if (runOne("regression.java163-removed-barrier-at-wake",
        OwnerJava163Check::pendingAtWakeNoBarrier)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("regression.nonowner-unbound-bound-carrier-excluded",
        OwnerJava163Check::unboundBoundCarrierExcluded)) {
      passed++;
    } else {
      failed++;
    }
    summary("ownerjava163178", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void pendingAtWakeNoBarrier() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(50_000L);
    Addr[] stubs = new Addr[2];
    Thread carrier = startChain(sch, sink, leaf, false, stubs);
    try {
      pump(sch, 10000L, () -> leaf.seen != null
          && leaf.seen.blockedOn instanceof TimerService.Handle
          && leaf.seen.state == FiberState.BLOCKED);
      req(leaf.seen != null
              && leaf.seen.blockedOn instanceof TimerService.Handle
              && leaf.seen.state == FiberState.BLOCKED,
          "leaf never blocked on timer, calls=" + leaf.calls.get());
      Fiber sender = sch.newFiber(0);
      sch.harnessOf(leaf.seen).throwTo(leaf.seen, boom(), "own178-java163", sender);
      pump(sch, 10000L, () -> sch.exitRequest != null && !carrier.isAlive());
      carrier.join(5000L);
      req(sch.exitRequest != null && sch.exitRequest.value() == 1
              && leaf.calls.get() == 1,
          "wake delivery lost, exit=" + sch.exitRequest);
      req(leaf.seen.state == FiberState.DONE && sink.outerW < 0L,
          "leaf/caller state=" + leaf.seen.state + "/" + sink.outerW);
    } finally {
      sch.shutdown();
      carrier.join(5000L);
      freeAll(stubs);
    }
  }

  /** Initially-unbound cap: the fiber's bound carrier still may not drain. */
  private static void unboundBoundCarrierExcluded() throws Throwable {
    Scheduler sch = new Scheduler(1);
    Capability cap = sch.caps.get(0);
    cap.carrier = null;
    Fiber target = sch.newFiber(0);
    target.osBound = true;
    Fiber sender = sch.newFiber(0);
    HsException boom = boom();
    AsyncReq request = sch.harnessOf(target).throwTo(target, boom, "own178-unbound", sender);
    sch.postToOwner(target, new MessageWakeup(target, new Object()));
    CountDownLatch go = new CountDownLatch(1);
    Throwable[] err = new Throwable[1];
    Thread carrier = new Thread(() -> {
      try {
        await(go, "bound carrier never released");
        Dispatcher.drainAtSafePoint(target, cap);
      } catch (Throwable t) {
        err[0] = t;
      }
    });
    BoundTask task = new BoundTask();
    task.attach(target, carrier);
    synchronized (RtsLock.LOCK) {
      sch.registerBoundTaskLocked(target, task);
    }
    carrier.start();
    go.countDown();
    joinOk(carrier, err, "unbound bound-carrier safe point");
    req(target.raised == boom && request.delivered(),
        "unbound bound carrier was not excluded from drain, or poll lost");
    req(cap.inboxPending, "bound carrier drained inbox while cap unbound");
    Throwable[] err2 = new Throwable[1];
    Thread stranger = spawn(() -> Dispatcher.drainAtSafePoint(target, cap), err2);
    joinOk(stranger, err2, "stranger standalone drain");
    req(!cap.inboxPending, "legacy standalone drain lost");
    sch.shutdown();
  }
}
