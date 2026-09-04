// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import java.util.ArrayList;
import java.util.List;

/**
 * Exception delivery onto a retained continuation. The correct protocol is a
 * single slot: a second offer is rejected. The unbounded list is the R7
 * defect for DEAD-007 (double-enqueue).
 */
public final class Delivery {
  public enum Kind {
    BLOCKED_INDEFINITELY,
    ASYNC,
    WAKE
  }

  private Kind slot;
  private final List<Kind> unbounded = new ArrayList<>();
  private final boolean unboundedMode;

  public Delivery() {
    this(false);
  }

  public Delivery(boolean unboundedMode) {
    this.unboundedMode = unboundedMode;
  }

  public synchronized boolean offer(Kind k) {
    if (unboundedMode) {
      unbounded.add(k);
      if (slot == null) {
        slot = k;
      }
      return true;
    }
    if (slot != null) {
      return false;
    }
    slot = k;
    return true;
  }

  public synchronized Kind slot() {
    return slot;
  }

  public synchronized int count() {
    return unboundedMode ? unbounded.size() : (slot == null ? 0 : 1);
  }

  public synchronized boolean received(Kind k) {
    if (unboundedMode) {
      return unbounded.contains(k);
    }
    return slot == k;
  }
}
