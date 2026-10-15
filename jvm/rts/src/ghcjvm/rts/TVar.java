// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.ReentrantLock;

/**
 * TVar (Goal 0010). Versioned cell published by {@link VarHandle}. Payload is
 * written before the version bump (ADR 0013 L1 / {@link Thunk#publish}). Retry
 * watchers are FIFO; cancel removes exactly once.
 */
public final class TVar {
  private static final VarHandle VERSION;
  private static final VarHandle VALUE;

  static {
    try {
      VERSION = MethodHandles.lookup().findVarHandle(TVar.class, "version", long.class);
      VALUE = MethodHandles.lookup().findVarHandle(TVar.class, "value", Object.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * Commit/park serialization (not the publish VarHandles). An explicit lock
   * (not a monitor) so multi-TVar commits hold the ordered set with bounded
   * host stack: one frame loops {@link ReentrantLock#lock} in
   * {@link #lockOrderId} order instead of one {@code synchronized} frame per
   * TVar (Goal 0028 R5 HIGH2; INV-STACK-001). Nonfair like a monitor.
   * Callers lock/unlock explicitly and release in reverse order.
   */
  final ReentrantLock commitLock = new ReentrantLock();

  /**
   * Unique per-TVar lock-order key (R-4 / CC-15). Never {@link System#identityHashCode},
   * which collides and makes {@link StmTxn} commit lock order insertion-dependent.
   */
  private static final AtomicLong NEXT_LOCK_ORDER_ID = new AtomicLong(1L);

  final long lockOrderId = NEXT_LOCK_ORDER_ID.getAndIncrement();

  private long version = 1L;
  private Object value;
  private final ArrayDeque<Watch> watchers = new ArrayDeque<>();
  private final List<String> trace;
  private final List<WaitEdge> edges = new ArrayList<>();

  void pruneDeadEdges() {
    synchronized (RtsLock.LOCK) {
      pruneEdgesLocked();
    }
  }

  public TVar(Object initial, List<String> trace) {
    this.value = initial;
    this.trace = trace;
  }

  public long version() {
    return (long) VERSION.getAcquire(this);
  }

  public Object readRaw() {
    return VALUE.getAcquire(this);
  }

  /**
   * Snapshot: value then version (acquire), recheck value — no torn new-ver/old-val.
   * Production path has no mutable hooks (R2-9); tests use {@link #snapshotSeam}.
   */
  public Snapshot snapshot() {
    return snapshotSeam(null, null);
  }

  /**
   * Snapshot stable across the value read (R-5). Loops until VALUE is unchanged
   * around the VERSION acquire so two committers cannot publish
   * {@code (newVersion, staleValue)} that still passes version-only validation.
   * Optional seam callbacks are one-shot and null on the production path.
   */
  Snapshot snapshotSeam(Runnable afterFirstValue, Runnable inRetryBeforeVersion) {
    Runnable after = afterFirstValue;
    Runnable inRetry = inRetryBeforeVersion;
    while (true) {
      Object val = VALUE.getAcquire(this);
      if (after != null) {
        Runnable h = after;
        after = null;
        h.run();
      }
      long ver = (long) VERSION.getAcquire(this);
      Object val2 = VALUE.getAcquire(this);
      if (val == val2) {
        return new Snapshot(ver, val);
      }
      // Unstable across the first pair — re-sample (formerly one-shot broken path).
      val = VALUE.getAcquire(this);
      if (inRetry != null) {
        Runnable h = inRetry;
        inRetry = null;
        h.run();
      }
      ver = (long) VERSION.getAcquire(this);
      val2 = VALUE.getAcquire(this);
      if (val == val2) {
        return new Snapshot(ver, val);
      }
      // Still unstable under concurrent commits — loop until a stable pair.
    }
  }

  /**
   * Apply a write under {@link #commitLock}: payload then version, drain watchers
   * into {@code deferred} without readying (caller wakes after all commits).
   * Watcher-queue drain and trace under {@link RtsLock#LOCK} (Decision 3).
   */
  boolean applyWriteLocked(long expectedVersion, Object newValue, List<Watch> deferred) {
    long cur = (long) VERSION.getAcquire(this);
    if (cur != expectedVersion) {
      return false;
    }
    VALUE.setRelease(this, newValue);
    VERSION.setRelease(this, expectedVersion + 1);
    synchronized (RtsLock.LOCK) {
      trace.add("stm-write");
      while (!watchers.isEmpty()) {
        deferred.add(watchers.pollFirst());
      }
    }
    return true;
  }

  /**
   * Register a retry watch under {@link #commitLock}. Sets {@code blockedOn}
   * and mutates the watcher queue under {@link RtsLock#LOCK} (Decision 3 / H11).
   */
  public void watch(Fiber f, WaitEdge edge) {
    synchronized (RtsLock.LOCK) {
      watchers.addLast(new Watch(f, edge));
      edges.add(edge);
      f.blockedOn = this;
      f.waitToken = edge;
      if (f.state == FiberState.RUNNING) {
        f.state = FiberState.BLOCKED;
      }
      trace.add("stm-retry");
      // Same dequeue-under-lock path as MVar.parkLocked (O2T-2).
      if (f.scheduler != null) {
        f.scheduler.block(f);
      }
    }
  }

  public boolean cancelWatch(Fiber f, long token) {
    synchronized (RtsLock.LOCK) {
      for (var it = watchers.iterator(); it.hasNext(); ) {
        Watch w = it.next();
        if (w.fiber == f && w.edge.cancelToken == token) {
          it.remove();
          if (w.edge.tryCancel()) {
            trace.add("stm-cancel-watch");
          }
          pruneEdgesLocked();
          // Do not clear blockedOn here (Addition B.2); owner applyWake or
          // cancelWatches (async cancel) owns that write.
          return true;
        }
      }
    }
    return false;
  }

  private void pruneEdgesLocked() {
    edges.removeIf(e -> e.state() != WaitEdge.State.BLOCKED);
  }

  /** Live BLOCKED edges only (pruned view for Goal 0012). */
  public List<WaitEdge> waitEdges() {
    synchronized (RtsLock.LOCK) {
      List<WaitEdge> live = new ArrayList<>();
      for (WaitEdge e : edges) {
        if (e.state() == WaitEdge.State.BLOCKED) {
          live.add(e);
        }
      }
      return List.copyOf(live);
    }
  }

  static void wakeDeferred(List<Watch> deferred, List<String> trace) {
    for (Watch w : deferred) {
      if (!w.edge.tryAwake()) {
        continue;
      }
      Fiber f = w.fiber;
      // Drop all STM watches for this fiber (H1): a wake settles the retry.
      // clearWatchesOnWake must not clear blockedOn (Addition B.2).
      StmTxn.clearWatchesOnWake(f);
      if (w.edge.resource instanceof TVar tv) {
        tv.pruneDeadEdges();
      }
      synchronized (RtsLock.LOCK) {
        trace.add("stm-wake");
      }
      // Decision 5: token is the link-time edge, not a read of f.waitToken.
      Object token = w.edge;
      if (f.scheduler != null) {
        f.scheduler.postToOwner(f, new MessageWakeup(f, token));
      }
      // No foreign blockedOn clear.
    }
  }

  public static final class Snapshot {
    public final long version;
    public final Object value;

    public Snapshot(long version, Object value) {
      this.version = version;
      this.value = value;
    }
  }

  static final class Watch {
    final Fiber fiber;
    final WaitEdge edge;

    Watch(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }
}
