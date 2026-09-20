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
}
