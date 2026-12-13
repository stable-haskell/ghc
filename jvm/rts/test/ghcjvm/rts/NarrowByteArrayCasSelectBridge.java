// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Test-only Scheduler session driving the narrow ByteArray CAS select entry.
 *
 * <p>Each {@link #run} spawns one sequential root fiber on the session's sole
 * capability with the packed selector in {@code w[0]} under a one-word stop
 * frame (the {@code ForkOpsCheck.runCompiledEntry} setup, minus its
 * fork-specific two-fiber expectation: a pure {@code Int# -> Int#} entry
 * leaves exactly its own root {@code DONE}). Sequential roots on one
 * scheduler follow the {@code KillThreadHaskellBridge} shape; the entry is
 * pure (fresh arrays per call, no shared mutable state), so selectors cannot
 * observe each other.
 */
public final class NarrowByteArrayCasSelectBridge implements AutoCloseable {
  private final Scheduler scheduler;
  private boolean closed;

  public NarrowByteArrayCasSelectBridge() {
    scheduler = new Scheduler(1);
  }

  /**
   * Runs the linked {@code selectedEntry} on one packed selector and returns
   * the observed {@code Int#} scalar (a signed long carrying the lane bits).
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
      throw new AssertionError("FAIL narrowbytearraycas select entry did not finish: selector="
          + selector);
    }
    if (root.faultMessage() != null) {
      throw new AssertionError("FAIL narrowbytearraycas select entry fault: selector=" + selector
          + " fault=" + root.faultMessage());
    }
    if (root.raised != null) {
      throw new AssertionError(
          "FAIL narrowbytearraycas select entry raised: selector=" + selector);
    }
    return root.readHandoffWord(0);
  }

  @Override public void close() {
    closed = true;
    scheduler.unbindCarrier(0);
    scheduler.shutdown();
  }
}
