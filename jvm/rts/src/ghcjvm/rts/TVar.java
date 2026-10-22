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
      link(f, edge, edge, null);
    }
  }

  /**
   * Register one member watch of a grouped multi-TVar retry park (D-028).
   * The per-TVar edge keeps its own resource, but every registration of the
   * park exposes the SAME protocol token ({@code canonical}, the first edge)
   * on {@code f.waitToken}; the linked {@link Watch} captures both the
   * canonical token and the shared group state.
   */
  void watchGrouped(Fiber f, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
    synchronized (RtsLock.LOCK) {
      link(f, edge, canonical, group);
    }
  }

  /** Link one watch; caller holds {@link RtsLock#LOCK}. */
  private void link(Fiber f, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
    watchers.addLast(new Watch(f, edge, canonical, group));
    edges.add(edge);
    f.blockedOn = this;
    f.waitToken = canonical;
    if (f.state == FiberState.RUNNING) {
      f.state = FiberState.BLOCKED;
    }
    trace.add("stm-retry");
    // Same dequeue-under-lock path as MVar.parkLocked (O2T-2).
    if (f.scheduler != null) {
      f.scheduler.block(f);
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
    List<MessageWakeup> pending = new ArrayList<>();
    collectRetryWakes(deferred, pending);
    postRetryWakes(pending, trace);
  }

  /**
   * Claim exactly-once wakes for drained retry watchers (D-028). Runs under
   * the caller's commit locks; takes only {@link RtsLock#LOCK} (the sole
   * group linearization guard). Collects at most one {@link MessageWakeup}
   * per retry group — posted later via {@link #postRetryWakes}, after the
   * commit locks are released. Never posts here.
   */
  static void collectRetryWakes(List<Watch> deferred, List<MessageWakeup> out) {
    collectRetryWakesSeam(deferred, out, null);
  }

  /** Exact claim boundary for bounded concurrency checks; production passes null. */
  static void collectRetryWakesSeam(
      List<Watch> deferred, List<MessageWakeup> out, Runnable afterSuccessfulClaim) {
    for (Watch w : deferred) {
      StmRetryGroup group = w.group;
      if (group == null) {
        // Pre-group producer: legacy per-edge settle.
        synchronized (RtsLock.LOCK) {
          if (!w.edge.tryAwake()) {
            continue;
          }
          if (afterSuccessfulClaim != null) afterSuccessfulClaim.run();
          // Complete this generation before an owner can install a new retry.
          // Cleanup does not clear blockedOn (Addition B.2).
          StmTxn.clearWatchesOnWake(w.fiber);
        }
        Fiber f = w.fiber;
        if (w.edge.resource instanceof TVar tv) {
          tv.pruneDeadEdges();
        }
        // Decision 5: token is the link-time edge, not a read of f.waitToken.
        out.add(new MessageWakeup(f, w.edge));
        // No foreign blockedOn clear.
        continue;
      }
      // Claim, canonical settlement, and fiber watch cleanup share one
      // section. Otherwise owner cancel/retry could install a new generation
      // between claim and fiber-wide cleanup, and lose its fresh watches.
      // commitLocks -> RtsLock -> edge remains the acquisition order;
      // clearWatchesOnWake acquires no commit locks and never posts a wake.
      boolean won;
      synchronized (RtsLock.LOCK) {
        won = group.tryClaimWake() && group.canonical().tryAwake();
        if (won) {
          if (afterSuccessfulClaim != null) afterSuccessfulClaim.run();
          StmTxn.clearWatchesOnWake(w.fiber);
        }
      }
      if (!won) {
        // Lost the group race, already cancelled, or the edge settled
        // first: settle this drained node without posting.
        w.edge.tryCancel();
        if (w.edge.resource instanceof TVar tv) {
          tv.pruneDeadEdges();
        }
        continue;
      }
      // The canonical AWAKE survives cleanup; settle this drained member.
      if (w.edge != group.canonical()) {
        w.edge.tryCancel();
      }
      if (w.edge.resource instanceof TVar tv) {
        tv.pruneDeadEdges();
      }
      // Captured canonical token — never a late Fiber.waitToken read.
      out.add(new MessageWakeup(w.fiber, group.canonical()));
      // No foreign blockedOn clear.
    }
  }

  /**
   * Post claimed retry wakes. Called AFTER the commit locks are released, so
   * owner wake delivery never runs under an object/commit lock.
   */
  static void postRetryWakes(List<MessageWakeup> pending, List<String> trace) {
    for (MessageWakeup m : pending) {
      synchronized (RtsLock.LOCK) {
        trace.add("stm-wake");
      }
      if (m.target().scheduler != null) {
        m.target().scheduler.postToOwner(m.target(), m);
      }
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
    /**
     * D-028: canonical protocol token of the retry park (the watch's own edge
     * for pre-group watches).
     */
    final WaitEdge canonical;
    /** D-028: shared claim state of the retry park (null for pre-group watches). */
    final StmRetryGroup group;

    Watch(Fiber fiber, WaitEdge edge) {
      this(fiber, edge, edge, null);
    }

    Watch(Fiber fiber, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
      this.fiber = fiber;
      this.edge = edge;
      this.canonical = canonical == null ? edge : canonical;
      this.group = group;
    }
  }
}
