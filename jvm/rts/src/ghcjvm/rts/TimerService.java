// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.PriorityQueue;

/**
 * Timer service (Goal 0010). Virtual-time mode is deterministic; real-time
 * mode uses {@link System#nanoTime()} with test tolerances declared in the
 * freeze (±50 ms).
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
  private long nextId = 1;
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
    long id = nextId++;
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
    }
    trace.add("timer-arm");
    return h;
  }

  public boolean cancel(Handle h) {
    if (h.cancelSelf()) {
      trace.add("timer-cancel");
      return true;
    }
    return false;
  }

  /** Fire all due timers; call from virtual advance or real poll. */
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
      h.fiber.blockedOn = null;
      trace.add("timer-fire");
      if (h.fiber.scheduler != null) {
        h.fiber.scheduler.ready(h.fiber);
      }
      n++;
    }
    return n;
  }

  public List<WaitEdge> waitEdges() {
    synchronized (q) {
      return List.copyOf(edges);
    }
  }

  public void shutdown() {
    synchronized (q) {
      for (Iterator<Handle> it = q.iterator(); it.hasNext(); ) {
        Handle h = it.next();
        h.cancelled = true;
        h.edge.tryCancel();
        it.remove();
      }
    }
  }
}
