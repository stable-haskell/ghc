// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Test-only owner that runs the compiled fd-wait entry on the production scheduler.
 *
 * <p>The compiled {@code FdWaitEntry.entry :: Int# -> Int#} lowers
 * {@code waitRead#} / {@code waitWrite#} onto the fd-wait service, so every
 * selector runs on a fresh checking root of one owned single-capability
 * {@link Scheduler}. Unlike the spark lane, parking is a legal path here: an
 * fd that is not instantly ready parks the fiber on the fd service and resumes
 * it on readiness, while the inline timeout-0 fast path may instead return
 * without parking. Both paths must complete with the fd echoed, so the loop
 * below tolerates {@code BLOCKED} and only requires bounded completion
 * without a fault. Full pipe-matrix coverage (empty/readable/EOF,
 * masking/cancel/race/shutdown) stays in the Java FdWaitCheck lane.
 */
public final class FdWaitHaskellBridge {
  private FdWaitHaskellBridge() {}

  /**
   * Run selectors 0-2 in order and return the {@code "selector result"} rows in
   * the native oracle's exact line format.
   */
  public static List<String> run(Info entry) throws Exception {
    if (entry == null) throw new IllegalArgumentException("entry");
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      List<String> rows = new ArrayList<>(9);
      for (int selector = 0; selector <= 8; selector++) {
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
          throw new AssertionError("compiled fdwait entry did not finish on selector " + selector
              + " (state " + fiber.state + "; the fd-wait service owns readiness delivery)");
        }
        if (fiber.faultMessage() != null) {
          throw new AssertionError("compiled fdwait entry fault on selector " + selector + ": "
              + fiber.faultMessage());
        }
        if (fiber.raised != null) {
          throw new AssertionError("compiled fdwait entry raised on selector " + selector + ": "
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
