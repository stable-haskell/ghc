// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.PriorityQueue;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Timer service (Goal 0010). Virtual-time mode is deterministic; real-time
 * mode uses {@link System#nanoTime()} with test tolerances declared in the
 * freeze (±50 ms). REAL mode is driven by {@link #fireDue()} from the
 * scheduler ingress or test harness — no private driver thread.
 */
public final class TimerService {
  public enum Mode {
    VIRTUAL,
    REAL
  }

  public static final class Handle {
    final long id;
    final long deadline;
    final Fiber fiber;
    final WaitEdge edge;
    boolean cancelled;

    Handle(long id, long deadline, Fiber fiber, WaitEdge edge) {
      this.id = id;
      this.deadline = deadline;
      this.fiber = fiber;
      this.edge = edge;
    }

    /** Async/delivery cancel: settle edge without requiring the service ref. */
    boolean cancelSelf() {
      if (cancelled) {
        return false;
      }
      cancelled = true;
      if (edge.tryCancel()) {
        if (fiber.blockedOn == this) {
          fiber.blockedOn = null;
        }
        return true;
      }
      return false;
    }
  }

  private final Mode mode;
  private final List<String> trace;
  private final PriorityQueue<Handle> q =
      new PriorityQueue<>((a, b) -> Long.compare(a.deadline, b.deadline));
  private final List<WaitEdge> edges = new ArrayList<>();
  private long virtualNow;
  private final AtomicLong nextId = new AtomicLong(1L);
  private long realEpoch = System.nanoTime();

  public TimerService(Mode mode, List<String> trace) {
    this.mode = mode;
    this.trace = trace;
  }

  public long now() {
    if (mode == Mode.VIRTUAL) {
      return virtualNow;
    }
    return (System.nanoTime() - realEpoch) / 1_000_000L; // ms
  }

  public void advanceVirtual(long deltaMs) {
    if (mode != Mode.VIRTUAL) {
      throw new IllegalStateException("not virtual");
    }
    virtualNow += deltaMs;
    fireDue();
  }

  public Handle arm(Fiber fiber, long delayMs) {
    long deadline = now() + delayMs;
    long id = nextId.getAndIncrement();
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.TIMER,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            fiber,
            id);
    Handle h = new Handle(id, deadline, fiber, edge);
    synchronized (q) {
      q.add(h);
      edges.add(edge);
      fiber.blockedOn = h;
      fiber.waitToken = edge;
      if (fiber.state == FiberState.RUNNING) {
        fiber.state = FiberState.BLOCKED;
      }
    }
    trace.add("timer-arm");
    return h;
  }

  /**
   * Cancel a timer. Settles the edge and posts a wake so cancel cannot strand
   * a fiber (adversarial M4). Owner apply clears {@code blockedOn}.
   */
  public boolean cancel(Handle h) {
    if (!h.cancelSelf()) {
      return false;
    }
    synchronized (q) {
      pruneEdgesLocked();
    }
    trace.add("timer-cancel");
    postWake(h);
    return true;
  }

  /** Fire all due timers; call from virtual advance, scheduler ingress, or real poll. */
  public int fireDue() {
    int n = 0;
    long t = now();
    List<Handle> due = new ArrayList<>();
    synchronized (q) {
      while (!q.isEmpty() && q.peek().deadline <= t) {
        due.add(q.poll());
      }
    }
    for (Handle h : due) {
      if (h.cancelled) {
        continue;
      }
      if (!h.edge.tryAwake()) {
        continue;
      }
      trace.add("timer-fire");
      postWake(h);
      n++;
    }
    synchronized (q) {
      pruneEdgesLocked();
    }
    return n;
  }

  private void postWake(Handle h) {
    Fiber f = h.fiber;
    Object token = f.waitToken != null ? f.waitToken : h.edge;
    if (f.scheduler != null) {
      synchronized (RtsLock.LOCK) {
        f.scheduler.postToOwner(f, new MessageWakeup(f, token));
      }
    } else {
      if (f.blockedOn == h) {
        f.blockedOn = null;
      }
    }
  }

  public void shutdown() {
    synchronized (q) {
      for (Iterator<Handle> it = q.iterator(); it.hasNext(); ) {
        Handle h = it.next();
        h.cancelled = true;
        h.edge.tryCancel();
        if (h.fiber.blockedOn == h) {
          h.fiber.blockedOn = null;
        }
        it.remove();
      }
      pruneEdgesLocked();
    }
  }

  /** Live BLOCKED edges only (M3). */
  public List<WaitEdge> waitEdges() {
    synchronized (q) {
      List<WaitEdge> live = new ArrayList<>();
      for (WaitEdge e : edges) {
        if (e.state() == WaitEdge.State.BLOCKED) {
          live.add(e);
        }
      }
      return List.copyOf(live);
    }
  }

  private void pruneEdgesLocked() {
    edges.removeIf(e -> e.state() != WaitEdge.State.BLOCKED);
  }
}
