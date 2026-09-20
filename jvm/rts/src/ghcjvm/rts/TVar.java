// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * TVar (Goal 0010). Versioned cell published by {@link VarHandle}. Retry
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

  private long version = 1L;
  private Object value;
  private final ArrayDeque<Watch> watchers = new ArrayDeque<>();
  private final List<String> trace;
  private final List<WaitEdge> edges = new ArrayList<>();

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

  /** Snapshot for a transaction read. */
  public Snapshot snapshot() {
    // Order: version, value, version again — detect mid-write races in one-cap
    // mode this is overkill; kept for multi-cap stress.
    long v1 = (long) VERSION.getAcquire(this);
    Object val = VALUE.getAcquire(this);
    long v2 = (long) VERSION.getAcquire(this);
    if (v1 != v2) {
      // Rare torn read under concurrent writers; re-sample.
      v1 = (long) VERSION.getAcquire(this);
      val = VALUE.getAcquire(this);
    }
    return new Snapshot(v1, val);
  }

  /**
   * Commit a write if {@code expectedVersion} still matches. Wakes all current
   * watchers whose edge CAS to AWAKE succeeds.
   */
  public boolean commitWrite(long expectedVersion, Object newValue) {
    if (!VERSION.compareAndSet(this, expectedVersion, expectedVersion + 1)) {
      return false;
    }
    VALUE.setRelease(this, newValue);
    trace.add("stm-write");
    wakeAll();
    return true;
  }

  public void watch(Fiber f, WaitEdge edge) {
    synchronized (watchers) {
      watchers.addLast(new Watch(f, edge));
      edges.add(edge);
    }
    f.blockedOn = this;
    trace.add("stm-retry");
  }

  public boolean cancelWatch(Fiber f, long token) {
    synchronized (watchers) {
      for (var it = watchers.iterator(); it.hasNext(); ) {
        Watch w = it.next();
        if (w.fiber == f && w.edge.cancelToken == token) {
          it.remove();
          if (w.edge.tryCancel()) {
            trace.add("stm-cancel-watch");
          }
          if (f.blockedOn == this) {
            f.blockedOn = null;
          }
          return true;
        }
      }
    }
    return false;
  }

  /** All live wait edges for Goal 0012 / tests. */
  public List<WaitEdge> waitEdges() {
    synchronized (watchers) {
      return List.copyOf(edges);
    }
  }

  private void wakeAll() {
    List<Watch> toWake = new ArrayList<>();
    synchronized (watchers) {
      while (!watchers.isEmpty()) {
        toWake.add(watchers.pollFirst());
      }
    }
    for (Watch w : toWake) {
      if (!w.edge.tryAwake()) {
        continue;
      }
      w.fiber.blockedOn = null;
      trace.add("stm-wake");
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.ready(w.fiber);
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

  private static final class Watch {
    final Fiber fiber;
    final WaitEdge edge;

    Watch(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }
}
