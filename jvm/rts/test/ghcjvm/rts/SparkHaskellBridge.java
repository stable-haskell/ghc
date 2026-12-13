// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;

/**
 * Test-only owner that runs the compiled spark-primop entry on the production scheduler.
 *
 * <p>The compiled {@code SparkPrimopEntry.entry :: Int# -> Int#} lowers
 * {@code par#} / {@code spark#} / {@code getSpark#} / {@code numSparks#} onto
 * the calling fiber's shared scheduler pool, so every selector runs on a fresh
 * checking root of one owned single-capability {@link Scheduler}. The shared
 * pool mirrors the native global pool, and selectors run in fixture order
 * 0-5: selectors 0-2 observe the fresh empty pool ({@code numSparks#} is 0,
 * {@code getSpark#} is {@code (0, False)}) before selectors 3-5 push sparks
 * whose return values ({@code par#} pinned to 1, {@code spark#} identity) are
 * observed without re-reading the pool. That order is load-bearing; see the
 * worker module header.
 */
public final class SparkHaskellBridge {
  private SparkHaskellBridge() {}

  /**
   * Run selectors 0-5 in order and return the {@code "selector result"} rows in
   * the native oracle's exact line format.
   */
  public static List<String> run(Info entry) throws Exception {
    if (entry == null) throw new IllegalArgumentException("entry");
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      List<String> rows = new ArrayList<>(6);
      for (int selector = 0; selector <= 5; selector++) {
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
          if (fiber.state == FiberState.BLOCKED) {
            throw new AssertionError("compiled spark entry parked on selector " + selector
                + ": getSpark# never blocks and no parking primop is in scope");
          }
          if (!dispatched) Thread.sleep(1);
        }
        if (fiber.state != FiberState.DONE) {
          throw new AssertionError("compiled spark entry did not finish on selector " + selector);
        }
        if (fiber.faultMessage() != null) {
          throw new AssertionError("compiled spark entry fault on selector " + selector + ": "
              + fiber.faultMessage());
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
