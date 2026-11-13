// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Test-only Scheduler session driving the pure minmax-exact single-case entry.
 *
 * <p>Status: STAGED blocked-on-emitter-wiring. The 60-name shared
 * Spec/PrimopFamily registration is present (verified 60/60 on the overlay
 * tree); the remaining integrator-owned intake (CodegenCtx dispatch/ABI for
 * the min/max emitters including the STRUCT pack/unpack producer route,
 * VecCarrier carriers, general64 result transport, the Selected entry
 * compile) runs in a parallel window. This bridge is authored for review
 * and for capture once that intake lands. Do not claim it runnable.
 *
 * <p>Each {@link #run} spawns one sequential root fiber on the session's sole
 * capability with the selector in {@code w[0]} under a one-word stop frame
 * (the {@code ForkOpsCheck.runCompiledEntry} setup, minus its fork-specific
 * two-fiber expectation: a pure {@code Int# -> Int#} entry leaves exactly its
 * own root {@code DONE}). Sequential roots on one scheduler follow the
 * {@code KillThreadHaskellBridge} shape; the entry is pure (no shared mutable
 * state: the Selected fixture builds lane inputs from the selectors on every
 * call), so selectors cannot observe each other.
 */
public final class VecMinMaxExactHaskellBridge implements AutoCloseable {
  private final Scheduler scheduler;
  private boolean closed;

  public VecMinMaxExactHaskellBridge() {
    scheduler = new Scheduler(1);
  }

  /**
   * Runs the linked {@code entry} on one selector and returns the observed
   * {@code Int#} scalar (a signed long carrying the selected lane bits or the
   * NaN flag; identity transport, no width normalization).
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
      throw new AssertionError("FAIL minmaxexact entry did not finish: selector=" + selector);
    }
    if (root.faultMessage() != null) {
      throw new AssertionError("FAIL minmaxexact entry fault: selector=" + selector
          + " fault=" + root.faultMessage());
    }
    if (root.raised != null) {
      throw new AssertionError("FAIL minmaxexact entry raised: selector=" + selector);
    }
    return root.readHandoffWord(0);
  }

  @Override public void close() {
    closed = true;
    scheduler.unbindCarrier(0);
    scheduler.shutdown();
  }
}
