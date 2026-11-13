// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.TimeUnit;

/**
 * Test-only owner that runs the compiled vec-offaddr {@code Int# -> Int#}
 * entry on the production scheduler with checking enabled.
 *
 * <p>Each call owns a fresh single-capability {@link Scheduler}, spawns the
 * linked entry as a checking startup root ({@code checking=true}), feeds one
 * arm selector through {@code w[0]}, drives capability 0 to {@code DONE},
 * and returns the single {@code Int#} result left in {@code w[0]} by the
 * stop frame (the default {@code (0, 1)} root frame is swapped for {@code
 * (1, 0)} first: checking roots enforce declared result counts).
 * Any fault, raised exception, or non-termination fails loudly; carriers
 * are unbound and the scheduler shut down on every path.
 */
public final class VecOffAddrHaskellBridge {
  private VecOffAddrHaskellBridge() {}

  /** Run one entry arm to completion and return its {@code Int#} result. */
  public static long run(Info entry, long arg) throws Exception {
    if (entry == null) throw new IllegalArgumentException("entry");
    Scheduler scheduler = new Scheduler(1);
    boolean bound = false;
    try {
      Fiber fiber = scheduler.newRoot(0, 100_000, 1024, true, entry, false);
      fiber.popR();
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.writeHandoffWord(0, arg);
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
      int steps = 0;
      while (fiber.state != FiberState.DONE
          && System.nanoTime() < deadline && steps < 100_000) {
        boolean dispatched = scheduler.stepCapability(0);
        bound = true;
        if (dispatched) {
          steps++;
        } else {
          Thread.sleep(1);
        }
      }
      if (fiber.state != FiberState.DONE) {
        throw new AssertionError("compiled vec-offaddr arm " + arg + " did not finish: "
            + fiber.summary());
      }
      if (fiber.faultMessage() != null) {
        throw new AssertionError("compiled vec-offaddr arm " + arg + " fault: "
            + fiber.faultMessage());
      }
      if (fiber.raised != null) {
        throw new AssertionError("compiled vec-offaddr arm " + arg + " raised: "
            + fiber.raised);
      }
      return fiber.readHandoffWord(0);
    } finally {
      if (bound) scheduler.unbindCarrier(0);
      scheduler.shutdown();
    }
  }
}
