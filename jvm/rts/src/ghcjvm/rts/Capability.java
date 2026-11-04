// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.concurrent.atomic.AtomicReferenceFieldUpdater;

/**
 * One scheduler capability (Goal 0009/0010). The carrier thread is not semantic.
 *
 * <p><b>Ownership (W1.2 Addition A / O2T-D2):</b> at most one carrier thread may
 * run this capability at a time. Binding is per capability <em>loop</em>, not per
 * step: {@link Scheduler#bindCarrier} when the carrier starts running this
 * capability, {@link Scheduler#unbindCarrier(int)} when it stops; between steps
 * the binding stays. A second concurrent binder faults loudly (O2T-D1 CAS).
 */
public final class Capability {
  private static final AtomicReferenceFieldUpdater<Capability, Thread> CARRIER =
      AtomicReferenceFieldUpdater.newUpdater(Capability.class, Thread.class, "carrier");

  public final int id;
  final ArrayDeque<Fiber> runq = new ArrayDeque<>();
  /**
   * Per-capability async harness (DN-3 / TD-2). Bookkeeping only ({@code events} /
   * {@code nextSeq} / {@code lastRaised}); pending/deferred live on the Fiber.
   */
  public final AsyncHarness async = new AsyncHarness();
  /** Per-capability spark deque owned by the scheduler's {@link SparkPool}. */
  public SparkPool sparks;

  /**
   * Owner inbox (W1.2 / WE-3). Append under {@link RtsLock#LOCK}; {@link #drainInbox}
   * polls under that lock then applies without holding it across apply (WD-4).
   */
  final ArrayDeque<Message> inbox = new ArrayDeque<>();

  /**
   * Owning carrier thread for this capability (Addition A / O2T-D1/D2). Bound for
   * the capability loop via CAS; null when unbound. A second distinct live
   * carrier throws. Read/written only through {@link #casBind} / {@link #casUnbind}.
   */
  volatile Thread carrier;

  /**
   * D-015 deferred-migration owner-activity registration (administrative,
   * like the D-014 dispatch marker on {@link Scheduler}). The holder thread
   * and nesting depth of the current owner activity on this capability.
   * Guarded by {@link RtsLock#LOCK}; the registration persists while the
   * lock is released across dispatch, apply, and native waits. Managed only
   * through {@link OwnerActivity}. Carries no Haskell state and is not a
   * semantic root. There is no sticky abort field: only the outermost exit
   * outcome settles or aborts.
   */
  Thread ownerActivityThread;
  int ownerActivityDepth;

  /** Back-reference for apply / forward; set by {@link Scheduler}. */
  Scheduler scheduler;

  public Capability(int id) {
    this.id = id;
  }

  /**
   * CAS-bind {@code self} as carrier (O2T-D1). Idempotent when already bound to
   * {@code self}. Replaces a dead prior carrier. Faults if another live thread
   * owns this capability.
   */
  void casBind(Thread self) {
    for (;;) {
      Thread prev = carrier;
      if (prev == self) {
        return;
      }
      if (prev == null) {
        if (CARRIER.compareAndSet(this, null, self)) {
          return;
        }
        continue;
      }
      if (!prev.isAlive()) {
        if (CARRIER.compareAndSet(this, prev, self)) {
          return;
        }
        continue;
      }
      throw new IllegalStateException(
          "second carrier for capability " + id + " (Addition A)");
    }
  }

  /** Clear carrier when {@code self} still owns it (end of capability loop). */
  void casUnbind(Thread self) {
    CARRIER.compareAndSet(this, self, null);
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
  private static final boolean ALLOW_USER_FFI = Boolean.getBoolean("ghcjvm.allowUserFfi");

  public void drainInbox() {
    Scheduler s = scheduler;
    if (s == null) {
      return;
    }
    if (ALLOW_USER_FFI && inbox.isEmpty()) {
      return;
    }
    // D-015: the whole poll-apply loop runs inside an owner activity, also
    // for public/direct callers (nested-share when the caller already holds
    // one). Migration of fibers owned here defers until the outermost exit.
    OwnerActivity act = s.beginOwnerActivity(this);
    boolean normal = false;
    try {
      for (;;) {
        Message msg;
        synchronized (RtsLock.LOCK) {
          msg = inbox.pollFirst();
        }
        if (msg == null) {
          break;
        }
        s.applyInboxMessage(this, msg);
      }
      normal = true;
    } finally {
      if (normal) {
        act.markNormal();
      }
      act.close();
    }
  }
}
