// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Test-only Scheduler session driving the pure vecstruct {@code Int# -> Int#} entry.
 *
 * <p>Each {@link #run} spawns one sequential checking root on the session's sole
 * capability with the selector in {@code w[0]} under a one-word stop frame
 * (the {@code VecIntDivSelectBridge} setup for a pure {@code Int# -> Int#}
 * entry: a finished root leaves exactly its own {@code DONE} with the result
 * in {@code w[0]}). The vecstruct entry is pure (fresh carriers per call, no
 * shared mutable state), so the entry selectors cannot observe each other and
 * one session drives a whole sweep (the 248 checksum rows and the 1849
 * per-lane rows alike).
 *
 * <p>Any fault, raised exception, or non-termination fails loudly with the
 * selector. The session owns its scheduler; {@link #close} unbinds the
 * carrier and shuts down. The linked entry itself requires the
 * integrator-owned STRUCT shared wiring (Spec/family registration,
 * CodegenCtx dispatch, carriers, 64-wide result transport); this bridge runs
 * after that intake.
 */
public final class VecStructHaskellBridge implements AutoCloseable {
  private final Scheduler scheduler;
  private boolean closed;

  public VecStructHaskellBridge() {
    scheduler = new Scheduler(1);
  }

  /**
   * Runs the linked vecstruct {@code entry} ({@code VecStructEntry} or
   * {@code VecStructLaneEntry}) on one selector and returns the observed
   * {@code Int#} result.
   */
  public long run(Info entry, long selector) {
    if (entry == null) {
      throw new IllegalArgumentException("entry");
    }
    if (closed) {
      throw new IllegalStateException("bridge closed");
    }
    Fiber root = scheduler.newRoot(0, 100_000, 1000, true, entry, false);
    root.popR();
    root.pushInfo(Stop.frame(1, 0));
    root.writeHandoffWord(0, selector);
    for (int round = 0; round < 500; round++) {
      scheduler.stepCapability(0);
      if (root.state == FiberState.DONE) {
        break;
      }
    }
    if (root.state != FiberState.DONE) {
      throw new AssertionError("FAIL vecstruct entry did not finish: selector=" + selector
          + " state=" + root.state + " " + root.summary());
    }
    if (root.faultMessage() != null) {
      throw new AssertionError("FAIL vecstruct entry fault: selector=" + selector
          + " fault=" + root.faultMessage());
    }
    if (root.raised != null) {
      throw new AssertionError(
          "FAIL vecstruct entry raised: selector=" + selector + " raised=" + root.raised);
    }
    return root.readHandoffWord(0);
  }

  @Override public void close() {
    closed = true;
    scheduler.unbindCarrier(0);
    scheduler.shutdown();
  }
}
