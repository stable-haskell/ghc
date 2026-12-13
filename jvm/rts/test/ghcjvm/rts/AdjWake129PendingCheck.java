// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import static ghcjvm.rts.AdjWake129Support.awaitBlocked;
import static ghcjvm.rts.AdjWake129Support.boom;
import static ghcjvm.rts.AdjWake129Support.freeAll;
import static ghcjvm.rts.AdjWake129Support.pump;
import static ghcjvm.rts.AdjWake129Support.req;
import static ghcjvm.rts.AdjWake129Support.runOne;
import static ghcjvm.rts.AdjWake129Support.startChain;
import static ghcjvm.rts.AdjWake129Support.summary;
import static ghcjvm.rts.AdjWake129Support.timed;

import ghcjvm.rts.AdjWake129Codes.DelayLeaf;
import ghcjvm.rts.AdjWake129Codes.Sink;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

/**
 * Pending-throwTo triad for adjustor callbacks (fib129): a throwTo queued
 * while the callback is still dispatching delivers at its BLOCK without
 * another wake, one arriving before a timer wake still delivers at the
 * wake, and a revoked request never delivers. The timer cases are
 * barrier-controlled like the regression: the leaf is held inside its
 * dispatch on entered/release latches and released into its timer park
 * before the owner thread ever pumps, so capability ownership is never
 * raced against the carrier's first dispatch.
 */
public final class AdjWake129PendingCheck {
  private AdjWake129PendingCheck() {}

  public static void main(String[] args) {
    int passed = 0;
    int failed = 0;
    if (runOne("regression.pending-throwto-at-block", AdjWake129PendingCheck::pendingAtBlock)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("positive.pending-throwto-delivered-at-wake",
        AdjWake129PendingCheck::pendingAtWake)) {
      passed++;
    } else {
      failed++;
    }
    if (runOne("negative.revoked-throwto-never-delivered",
        AdjWake129PendingCheck::revokedThrow)) {
      passed++;
    } else {
      failed++;
    }
    summary("adjwakepending129", passed, failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void pendingAtBlock() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(60_000_000L);
    Addr[] stubs = new Addr[2];
    leaf.entered = new CountDownLatch(1);
    leaf.release = new CountDownLatch(1);
    Thread carrier = startChain(sch, sink, leaf, false, stubs);
    try {
      req(leaf.entered.await(10L, TimeUnit.SECONDS), "leaf never entered dispatch");
      Fiber sender = sch.newFiber(0);
      sch.harnessOf(leaf.seen).throwTo(leaf.seen, boom(), "adjwake129-test", sender);
      leaf.release.countDown();
      pump(sch, 10000L, () -> sch.exitRequest != null && !carrier.isAlive());
      carrier.join(5000L);
      req(sch.exitRequest != null && sch.exitRequest.value() == 1,
          "pending at BLOCK never delivered, exit=" + sch.exitRequest);
      req(leaf.calls.get() == 1 && leaf.seen.state == FiberState.DONE,
          "leaf calls/state=" + leaf.calls.get() + "/" + leaf.seen.state);
      req(sink.outerW < 0L, "caller settled normally despite pending raise");
    } finally {
      sch.shutdown();
      carrier.join(5000L);
      freeAll(stubs);
    }
  }

  private static void pendingAtWake() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(50_000L);
    Addr[] stubs = new Addr[2];
    leaf.entered = new CountDownLatch(1);
    leaf.release = new CountDownLatch(1);
    Thread carrier = startChain(sch, sink, leaf, false, stubs);
    try {
      req(leaf.entered.await(10L, TimeUnit.SECONDS), "leaf never entered dispatch");
      leaf.release.countDown();
      awaitBlocked(leaf, sch);
      Fiber sender = sch.newFiber(0);
      sch.harnessOf(leaf.seen).throwTo(leaf.seen, boom(), "adjwake129-test", sender);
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

  private static void revokedThrow() throws Throwable {
    Scheduler sch = timed();
    Sink sink = new Sink();
    DelayLeaf leaf = new DelayLeaf(50_000L);
    Addr[] stubs = new Addr[2];
    leaf.entered = new CountDownLatch(1);
    leaf.release = new CountDownLatch(1);
    Thread carrier = startChain(sch, sink, leaf, false, stubs);
    try {
      req(leaf.entered.await(10L, TimeUnit.SECONDS), "leaf never entered dispatch");
      leaf.release.countDown();
      awaitBlocked(leaf, sch);
      Fiber sender = sch.newFiber(0);
      AsyncReq request = sch.harnessOf(leaf.seen).prepare(boom(), "adjwake129-test", sender);
      request.claimRevoked();
      sch.harnessOf(leaf.seen).enqueuePrepared(leaf.seen, request);
      pump(sch, 10000L, () -> sink.outerW >= 0L && !carrier.isAlive());
      carrier.join(5000L);
      req(sink.outerW > 0L && leaf.calls.get() == 2 && sch.exitRequest == null,
          "revoked throwTo delivered or wake lost: exit=" + sch.exitRequest);
    } finally {
      sch.shutdown();
      carrier.join(5000L);
      freeAll(stubs);
    }
  }
}
