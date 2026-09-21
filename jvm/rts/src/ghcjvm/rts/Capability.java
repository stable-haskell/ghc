// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;

/**
 * One scheduler capability (Goal 0009/0010). The carrier thread is not semantic.
 *
 * <p><b>Ownership (W1.2 Addition A):</b> at most one carrier thread may run
 * this capability at a time ({@link Scheduler#stepCapability}). A second
 * concurrent carrier breaks the post-park drain safety argument and requires
 * an ADR. {@link #carrier} records that thread when the capability loop starts.
 */
public final class Capability {
  public final int id;
  final ArrayDeque<Fiber> runq = new ArrayDeque<>();
  /** Per-capability spark deque owned by the scheduler's {@link SparkPool}. */
  public SparkPool sparks;

  /**
   * Owner inbox (W1.2 / WE-3). Append under {@link RtsLock#LOCK}; {@link #drainInbox}
   * polls under that lock then applies without holding it across apply (WD-4).
   */
  final ArrayDeque<Message> inbox = new ArrayDeque<>();

  /**
   * Owning carrier thread for this capability (Addition A / O2T-2). Written when
   * {@link Scheduler#step} / {@link Scheduler#stepCapability} starts work on
   * this capability; null until first bind. A second distinct carrier throws.
   */
  volatile Thread carrier;

  /** Back-reference for apply / forward; set by {@link Scheduler}. */
  Scheduler scheduler;

  public Capability(int id) {
    this.id = id;
  }

  public int runnable() {
    synchronized (RtsLock.LOCK) {
      return runq.size();
    }
  }

  /**
   * Drain this capability's owner inbox (W0.7 / WE-3 / W1.2).
   *
   * <p>Call only on the owning carrier at dispatcher semantic safe points or
   * the stepping capability's step ingress — never while holding
   * {@link RtsLock#LOCK} across an apply (O2-10). When a message's
   * {@link Fiber#capId} no longer names this capability, forward and do not
   * apply locally.
   */
  public void drainInbox() {
    Scheduler s = scheduler;
    if (s == null) {
      return;
    }
    for (;;) {
      Message msg;
      synchronized (RtsLock.LOCK) {
        msg = inbox.pollFirst();
      }
      if (msg == null) {
        return;
      }
      s.applyInboxMessage(this, msg);
    }
  }
}
