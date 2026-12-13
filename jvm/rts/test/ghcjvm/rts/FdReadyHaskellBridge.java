// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Test-only owner that runs the compiled fdReady entry on the production scheduler.
 *
 * <p>The compiled {@code FdReadyEntry.entry :: Int# -> Int#} lowers the
 * frozen fdReady foreign row (fd, write, msecs, isSock -&gt; tri-state
 * 1 ready / 0 timeout / -1 failure) through both legs: arms 0-6 drive the
 * UNSAFE leg synchronously, arms 7-14 drive the SAFE leg (park with
 * capability release, same tri-state), and arm 15 pins the default. Every
 * selector runs on a fresh checking root of one owned single-capability
 * {@link Scheduler}. Each root pops the initial R slot and installs
 * {@code Stop.frame(1, 0)} before the selector is fed, per the consumer
 * contract. Parking is a legal path here: a safe arm that is not instantly
 * ready parks the fiber on the fd service and resumes it on readiness,
 * while the inline msecs-0 fast path may instead return without parking.
 * The stepping loop below therefore tolerates {@code BLOCKED}: each
 * {@code stepCapability} drains timer/NIO ingress and the owner inbox
 * before dispatch, so the loop only requires bounded completion without a
 * fault. Negative-fd, infinite-wait, unpollable-node, and async-cancel
 * (DEFERRED) cells stay in Main-owned lanes, not here.
 *
 * <p>Setup-only warming: under the frozen binding contract the native
 * {@code poll}/{@code select} handle is published off-capability by the
 * shared worker, and a cold {@code fdReadySafe} queues instead of
 * binding inline (no first bind on a capability). Before the selector
 * loop this bridge warms the binding with one scratch {@code
 * fdReadySafe} on a throwaway scheduler: a {@code BLOCK} (cold)
 * drains the queued tri-state completion, a {@code CONTINUE}
 * (already warm) proceeds. Warming asserts completion only, never
 * the tri value — it is setup, not a semantic change — so every
 * safe msecs-0 arm below exercises the warm fastpath
 * deterministically while arms 12-13 still park by construction.
 */
public final class FdReadyHaskellBridge {
  private FdReadyHaskellBridge() {}

  /**
   * Publish the native poll binding before the selector loop (setup
   * only). A cold binding queues the scratch {@code fdReadySafe} to
   * the shared worker, which binds off-capability; draining its
   * queued completion publishes the handle for every warm fastpath
   * below. An already-warm binding answers inline. Only completion
   * is asserted, never the tri value: warming must neither change
   * nor observe any row semantic. Runs on a throwaway scheduler so
   * no scratch state leaks into the selector loop below.
   */
  private static void warmNativeBinding() throws Exception {
    Scheduler warm = new Scheduler(1);
    try {
      Fiber scratch = warm.newFiber(0);
      scratch.next = ContinueResume.frame();
      int rc = FdWaitOps.fdReadySafe(scratch, 1L, 1L, 0L);
      if (rc == Abi.BLOCK) {
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
        warm.caps.get(0).drainInbox();
        while (scratch.state != FiberState.READY
            && scratch.state != FiberState.DONE
            && System.nanoTime() < deadline) {
          Thread.sleep(1);
          warm.caps.get(0).drainInbox();
        }
        if (scratch.state != FiberState.READY) {
          throw new AssertionError("fdready warming did not complete (state "
              + scratch.state + "; the fd service owns readiness delivery)");
        }
      } else if (rc != Abi.CONTINUE) {
        throw new AssertionError(
            "fdready warming refused with rc " + rc + ": " + scratch.faultMessage());
      }
      if (scratch.faultMessage() != null) {
        throw new AssertionError("fdready warming fault: " + scratch.faultMessage());
      }
    } finally {
      warm.shutdown();
    }
  }

  /**
   * Run selectors 0-15 in order and return the {@code "selector result"} rows in
   * the native oracle's exact line format.
   */
  public static List<String> run(Info entry) throws Exception {
    if (entry == null) throw new IllegalArgumentException("entry");
    warmNativeBinding();
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      List<String> rows = new ArrayList<>(16);
      for (int selector = 0; selector <= 15; selector++) {
        Fiber fiber = scheduler.newRoot(0, 100_000, 1024, true, entry, false);
        fiber.popR();
        fiber.pushInfo(Stop.frame(1, 0));
        fiber.writeHandoffWord(0, selector);
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
        int steps = 0;
        while (fiber.state != FiberState.DONE && System.nanoTime() < deadline && steps < 100_000) {
          boolean dispatched = scheduler.stepCapability(0);
          bound = true;
          if (dispatched) {
            steps++;
          }
          if (!dispatched) Thread.sleep(1);
        }
        if (fiber.state != FiberState.DONE) {
          throw new AssertionError("compiled fdready entry did not finish on selector " + selector
              + " (state " + fiber.state + "; the fd service owns readiness delivery)");
        }
        if (fiber.faultMessage() != null) {
          throw new AssertionError("compiled fdready entry fault on selector " + selector + ": "
              + fiber.faultMessage());
        }
        if (fiber.raised != null) {
          throw new AssertionError("compiled fdready entry raised on selector " + selector + ": "
              + fiber.raised);
        }
        rows.add(selector + " " + fiber.readHandoffWord(0));
      }
      return List.copyOf(rows);
    } finally {
      if (bound) scheduler.unbindCarrier(0);
      scheduler.shutdown();
    }
  }
}
