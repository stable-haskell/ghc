// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;

/** One scheduler capability (Goal 0009/0010). The carrier thread is not semantic. */
public final class Capability {
  public final int id;
  final ArrayDeque<Fiber> runq = new ArrayDeque<>();
  /** Per-capability spark deque owned by the scheduler's {@link SparkPool}. */
  public SparkPool sparks;

  public Capability(int id) {
    this.id = id;
  }

  public int runnable() {
    return runq.size();
  }

  /**
   * Drain this capability's owner inbox (W0.7 / WE-3).
   *
   * <p>Call only at dispatcher semantic safe points, never under
   * {@link RtsLock#LOCK}. When a message's {@link Fiber#capId} no longer names
   * this capability, forward and do not apply locally. No-op until Goal 0023
   * wires the inbox.
   */
  public void drainInbox() {
    // Goal 0023: apply or forward queued Message values for this capability.
  }
}
