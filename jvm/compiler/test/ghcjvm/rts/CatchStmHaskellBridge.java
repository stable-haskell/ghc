// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.TimeUnit;

/**
 * Test-only owned-Scheduler driver for the compiled {@code catchSTM#} entries.
 *
 * <p>Entry ABI (bound from {@code CatchStmEntry.hs}, nothing invented): each
 * entry is {@code Int# -> State# RealWorld -> (# State# RealWorld, Int# #)}.
 * The state token is zero-width, so callers link with arity 2 and rep lists
 * {@code [int] -> [int]} (the EtcTraceCheck IO-entry shape) and drive exactly
 * like the pure {@code Int# -> Int#} bridges: one checking root per entry on
 * the session's sole capability with the dummy in {@code w[0]} under a
 * one-word stop frame.
 *
 * <p>Each {@link #run} spawns one sequential checking root ({@code
 * checking=true}) and drives capability 0 to {@code DONE}. The four entries
 * are deterministic and single-threaded (no parking primop is reachable:
 * the orElse right branch never retries), so a {@code BLOCKED} finish, a
 * fault, a raise, or a missed deadline fails loudly. The scheduler's DONE
 * root preserves the result register, so the row value is read from {@code
 * w[0]} exactly as the ForkOpsCheck/VecIntDivSelectBridge idiom does.
 */
public final class CatchStmHaskellBridge implements AutoCloseable {
  private static final long FUEL = 100_000;
  private static final int STACK_LIMIT = 1024;
  private static final int MAX_STEPS = 100_000;
  private static final long DEADLINE_NANOS = TimeUnit.SECONDS.toNanos(10);

  private final Scheduler scheduler;
  private boolean closed;

  public CatchStmHaskellBridge() {
    scheduler = new Scheduler(1);
  }

  /**
   * Runs one linked {@code CatchStmEntry} binding on the dummy and returns
   * the observed {@code Int#} row value.
   */
  public long run(Info entry, long dummy) throws Exception {
    if (entry == null) {
      throw new IllegalArgumentException("entry");
    }
    if (closed) {
      throw new IllegalStateException("bridge closed");
    }
    Fiber fiber = scheduler.newRoot(0, FUEL, STACK_LIMIT, true, entry, false);
    fiber.popR();
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.writeHandoffWord(0, dummy);
    long deadline = System.nanoTime() + DEADLINE_NANOS;
    int steps = 0;
    while (fiber.state != FiberState.DONE
        && System.nanoTime() < deadline && steps < MAX_STEPS) {
      boolean dispatched = scheduler.stepCapability(0);
      if (dispatched) {
        steps++;
      } else {
        Thread.sleep(1);
      }
    }
    if (fiber.state != FiberState.DONE) {
      throw new AssertionError("FAIL catchstm entry " + entry.name + " did not finish: "
          + fiber.summary());
    }
    if (fiber.faultMessage() != null) {
      throw new AssertionError("FAIL catchstm entry " + entry.name + " fault: "
          + fiber.faultMessage());
    }
    if (fiber.raised != null) {
      throw new AssertionError("FAIL catchstm entry " + entry.name + " raised: "
          + fiber.raised);
    }
    return fiber.readHandoffWord(0);
  }

  @Override public void close() {
    closed = true;
    scheduler.unbindCarrier(0);
    scheduler.shutdown();
  }
}
