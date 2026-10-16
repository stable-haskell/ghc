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
 *
 * <p>W1.2 Decision 2: close/shutdown never clears {@code blockedOn} from a
 * foreign thread; unsettled waiters receive {@link MessageBlockedIndefinitely}
 * with {@link HsException#RESOURCE_CLOSED} via {@link Waker#postToOwner}.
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

    /** Async/delivery cancel: settle edge without clearing blockedOn. */
    boolean cancelSelf() {
      if (cancelled) {
        return false;
      }
      cancelled = true;
      return edge.tryCancel();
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

  /**
   * Owner discipline for the park path (P1-4, O2T-2). A bound carrier that
   * does not own the fiber's capability is refused loudly with no mutation.
   * The bound owner and the unbound/schedulerless legacy path park as before;
   * RUNNING/ResumePoint preconditions arrive with the Goal 0023 Blocker
   * migration (O2T-2 pins owner parks without a ResumePoint today).
   */
  private void refuseForeignCarrier(Fiber fiber) {
    if (fiber == null) {
      throw new NullPointerException("fiber");
    }
    Scheduler s = fiber.scheduler;
    if (s == null) {
      return;
    }
    int cap = fiber.capId;
    if (cap < 0 || cap >= s.caps.size()) {
      throw new IllegalStateException("timer: fiber cap " + cap + " names no capability");
    }
    Thread owner = s.caps.get(cap).carrier;
    if (owner == null || owner == Thread.currentThread()) {
      return;
    }
    synchronized (RtsLock.LOCK) {
      trace.add("timer-refuse-foreign " + fiber.id);
    }
    throw new IllegalStateException("timer: foreign carrier parks fiber " + fiber.id);
  }

  public Handle arm(Fiber fiber, long delayMs) {
    refuseForeignCarrier(fiber);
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
    }
    // BLOCKED + dequeue under RtsLock (same path as MVar.parkLocked / O2T-2).
    synchronized (RtsLock.LOCK) {
      fiber.blockedOn = h;
      fiber.waitToken = edge;
      if (fiber.state == FiberState.RUNNING) {
        fiber.state = FiberState.BLOCKED;
      }
      trace.add("timer-arm");
      if (fiber.scheduler != null) {
        fiber.scheduler.block(fiber);
      }
    }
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
    synchronized (RtsLock.LOCK) {
      trace.add("timer-cancel");
    }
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
      synchronized (RtsLock.LOCK) {
        trace.add("timer-fire");
      }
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
    Object token = h.edge;
    if (f.scheduler != null) {
      f.scheduler.postToOwner(f, new MessageWakeup(f, token));
    }
    // No foreign blockedOn clear (Decision 2).
  }

  /**
   * Tear down: post {@link HsException#RESOURCE_CLOSED} for every unsettled
   * waiter via {@link Waker#postToOwner}; never clear {@code blockedOn} here.
   */
  public void shutdown() {
    List<Handle> pending = new ArrayList<>();
    synchronized (q) {
      for (Iterator<Handle> it = q.iterator(); it.hasNext(); ) {
        Handle h = it.next();
        h.cancelled = true;
        h.edge.tryCancel();
        pending.add(h);
        it.remove();
      }
      pruneEdgesLocked();
    }
    for (Handle h : pending) {
      postClosed(h);
    }
  }

  private void postClosed(Handle h) {
    Fiber f = h.fiber;
    if (f.scheduler == null) {
      return;
    }
    f.scheduler.postToOwner(
        f,
        new MessageBlockedIndefinitely(
            f, new HsException(HsException.RESOURCE_CLOSED, null), h.edge));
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
