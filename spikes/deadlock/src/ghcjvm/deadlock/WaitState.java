// SPDX-License-Identifier: Apache-2.0
package ghcjvm.deadlock;

import java.util.concurrent.atomic.AtomicReference;

/**
 * Wait-queue state attached to a {@link WaitRecord}. A successful CAS from
 * BLOCKED is the single valid transition: {@link DeadlockPass} calls
 * {@link #deadlock()} to deliver blocked-indefinitely; the mutator calls
 * {@link #wake()} to resume the same continuation. They cannot both succeed.
 *
 * {@code naive} is the R7 defect: both calls report success.
 */
public final class WaitState {
  public enum St {
    BLOCKED,
    AWAKE,
    DEADLOCKED
  }

  private final AtomicReference<St> st = new AtomicReference<>(St.BLOCKED);
  private final boolean naive;

  public WaitState() {
    this(false);
  }

  public WaitState(boolean naive) {
    this.naive = naive;
  }

  public boolean naive() {
    return naive;
  }

  public boolean wake() {
    if (naive) {
      st.set(St.AWAKE);
      return true;
    }
    return st.compareAndSet(St.BLOCKED, St.AWAKE);
  }

  public boolean deadlock() {
    if (naive) {
      st.set(St.DEADLOCKED);
      return true;
    }
    return st.compareAndSet(St.BLOCKED, St.DEADLOCKED);
  }

  public St get() {
    return st.get();
  }
}
