// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;

/** One scheduler capability (Goal 0009). The carrier thread is not semantic. */
public final class Capability {
  public final int id;
  final ArrayDeque<Fiber> runq = new ArrayDeque<>();

  public Capability(int id) {
    this.id = id;
  }

  public int runnable() {
    return runq.size();
  }
}
