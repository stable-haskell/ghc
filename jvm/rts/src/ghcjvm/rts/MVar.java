// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * MVar (Goal 0009 / W1.2). Empty/full, FIFO single wakeup for take/put, read does
 * not consume. State moves by {@link VarHandle} CAS. Blocking uses
 * {@link Fiber#park}; wakes go through {@link Waker#postToOwner}. Wait queues
 * store {@link Waiter} records carrying the link-time token (Decision 5).
 *
 * <p>Decision 1: the blocking path holds {@link RtsLock#LOCK} across
 * <em>re-check → link → BLOCKED</em>. A CAS miss outside the lock is only a
 * hint; under the lock the producer re-checks and either CONTINUEs (condition
 * changed) or parks. That closes the lost-wakeup window that wakeCredits tried
 * (and failed) to paper over.
 */
public final class MVar implements Blocker {
  private static final VarHandle STATE;
  private static final int EMPTY = 0;
  private static final int FULL = 1;

  static {
    try {
      STATE = MethodHandles.lookup().findVarHandle(MVar.class, "state", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Queued waiter with the token observed at link time (Decision 5). */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;

    Waiter(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }

  private int state = EMPTY;
  private Object value;
  private final ArrayDeque<Waiter> takeQ = new ArrayDeque<>();
  private final ArrayDeque<Waiter> putQ = new ArrayDeque<>();
  private final ArrayDeque<Waiter> readQ = new ArrayDeque<>();
  private final List<String> trace;
  private final AtomicLong nextEdge = new AtomicLong(1L);
  /** Queue {@link #link} targets under {@link RtsLock#LOCK}. */
  private ArrayDeque<Waiter> linkingInto;

  /**
   * OwnershipCheck mutation pin (Addition C): when true, skip the under-lock
   * re-check so a concurrent put can strand a taker. Always false in production.
   */
  static volatile boolean bypassRecheckForMutationPin;

  public MVar(List<String> trace) {
    this.trace = trace;
  }

  public boolean isFull() {
    return (int) STATE.getAcquire(this) == FULL;
  }

  @Override
  public Interruptibility interruptibility() {
    return Interruptibility.INTERRUPTIBLE;
  }

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    linkingInto.addLast(new Waiter(fiber, edge));
  }

  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    // Caller holds RtsLock (applyWake / park paths). Match token identity.
    if (!unlink(takeQ, fiber, token)
        && !unlink(putQ, fiber, token)
        && !unlink(readQ, fiber, token)) {
      return CancelResult.LOST;
    }
    trace.add("mvar-cancel");
    return CancelResult.REMOVED;
  }

  private static boolean unlink(ArrayDeque<Waiter> q, Fiber fiber, Object token) {
    for (var it = q.iterator(); it.hasNext(); ) {
      Waiter w = it.next();
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        it.remove();
        return true;
      }
    }
    return false;
  }

  /** Put. Blocks the fiber when full. Value to put is {@code f.r[1]}. */
  public int put(Fiber f) {
    Object v = f.r[1];
    // Fast path: uncontended empty.
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = v;
      synchronized (RtsLock.LOCK) {
        trace.add("mvar-put");
        wakeOne(takeQ, v);
        wakeAll(readQ, v);
      }
      return Abi.CONTINUE;
    }
    // Decision 1: re-check under lock; may CONTINUE if emptied since CAS miss.
    return putOrPark(f, v);
  }

  public int take(Fiber f) {
    if (STATE.compareAndSet(this, FULL, EMPTY)) {
      Object v = value;
      value = null;
      f.r[0] = v;
      synchronized (RtsLock.LOCK) {
        trace.add("mvar-take");
        wakePutterLocked();
      }
      return Abi.CONTINUE;
    }
    // Decision 1: re-check under lock; may CONTINUE if filled since CAS miss.
    return takeOrPark(f);
  }

  public int read(Fiber f) {
    if ((int) STATE.getAcquire(this) == FULL) {
      f.r[0] = value;
      synchronized (RtsLock.LOCK) {
        trace.add("mvar-read");
      }
      return Abi.CONTINUE;
    }
    return readOrPark(f);
  }

  /**
   * Under {@link RtsLock}: re-check EMPTY; if still FULL, link→BLOCKED on putQ.
   * If emptied, install value and CONTINUE (no park).
   */
  private int putOrPark(Fiber f, Object v) {
    synchronized (RtsLock.LOCK) {
      if (STATE.compareAndSet(this, EMPTY, FULL)) {
        value = v;
        trace.add("mvar-put");
        wakeOne(takeQ, v);
        wakeAll(readQ, v);
        return Abi.CONTINUE;
      }
      return parkLocked(f, putQ, "mvar-block-put");
    }
  }

  /**
   * Under {@link RtsLock}: re-check FULL; if still EMPTY, link→BLOCKED on takeQ.
   * If filled, consume value and CONTINUE (closes lost-wakeup).
   */
  private int takeOrPark(Fiber f) {
    synchronized (RtsLock.LOCK) {
      // bypassRecheckForMutationPin: skip re-check so put-after-CAS-miss strands
      // (OwnershipCheck Addition C unlock pin).
      if (!bypassRecheckForMutationPin && STATE.compareAndSet(this, FULL, EMPTY)) {
        Object v = value;
        value = null;
        f.r[0] = v;
        trace.add("mvar-take");
        wakePutterLocked();
        return Abi.CONTINUE;
      }
      return parkLocked(f, takeQ, "mvar-block-take");
    }
  }

  /** Under {@link RtsLock}: re-check FULL; else park on readQ. */
  private int readOrPark(Fiber f) {
    synchronized (RtsLock.LOCK) {
      if ((int) STATE.getAcquire(this) == FULL) {
        f.r[0] = value;
        trace.add("mvar-read");
        return Abi.CONTINUE;
      }
      return parkLocked(f, readQ, "mvar-block-read");
    }
  }

  /** Caller holds {@link RtsLock#LOCK}. */
  private void wakePutterLocked() {
    Waiter putter = putQ.pollFirst();
    if (putter == null) {
      return;
    }
    Object pv = putter.fiber.r[1];
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = pv;
      trace.add("mvar-put");
    }
    trace.add("mvar-wake-put");
    postHandOff(putter, pv);
  }

  /**
   * Package mutation pin: enter the locked take path as if the fast-path CAS
   * already missed. With {@link #bypassRecheckForMutationPin}, parks even when
   * FULL (lost-wakeup). Production re-check CONTINUEs.
   */
  int takeAfterCasMiss(Fiber f) {
    return takeOrPark(f);
  }

  public int tryPut(Fiber f) {
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = f.r[1];
      f.w[0] = 1;
      synchronized (RtsLock.LOCK) {
        trace.add("mvar-try-put");
        wakeOne(takeQ, value);
        wakeAll(readQ, value);
      }
      return Abi.CONTINUE;
    }
    f.w[0] = 0;
    synchronized (RtsLock.LOCK) {
      trace.add("mvar-try-put-fail");
    }
    return Abi.CONTINUE;
  }

  public int tryTake(Fiber f) {
    if (STATE.compareAndSet(this, FULL, EMPTY)) {
      f.r[0] = value;
      value = null;
      f.w[0] = 1;
      synchronized (RtsLock.LOCK) {
        trace.add("mvar-try-take");
      }
      return Abi.CONTINUE;
    }
    f.w[0] = 0;
    synchronized (RtsLock.LOCK) {
      trace.add("mvar-try-take-fail");
    }
    return Abi.CONTINUE;
  }

  /** Remove {@code f} from every waiter queue. Returns whether it was waiting. */
  public boolean cancel(Fiber f) {
    synchronized (RtsLock.LOCK) {
      boolean removed =
          unlinkAny(takeQ, f) || unlinkAny(putQ, f) || unlinkAny(readQ, f);
      if (f.blockedOn == this) {
        f.blockedOn = null;
        f.waitToken = null;
        if (f.state == FiberState.BLOCKED) {
          f.state = FiberState.READY;
        }
      }
      if (removed) {
        trace.add("mvar-cancel");
      }
      return removed;
    }
  }

  private static boolean unlinkAny(ArrayDeque<Waiter> q, Fiber fiber) {
    for (var it = q.iterator(); it.hasNext(); ) {
      if (it.next().fiber == fiber) {
        it.remove();
        return true;
      }
    }
    return false;
  }

  public int waiters() {
    synchronized (RtsLock.LOCK) {
      return takeQ.size() + putQ.size() + readQ.size();
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Link → BLOCKED only; condition already
   * re-checked by the caller.
   */
  private int parkLocked(Fiber f, ArrayDeque<Waiter> q, String traceLine) {
    if (f.next == null || !Dispatcher.hasResumeNext(f.next)) {
      f.next = ContinueResume.frame();
    }
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.MVAR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            f,
            nextEdge.getAndIncrement());
    linkingInto = q;
    try {
      Fiber.park(f, this, edge);
    } finally {
      linkingInto = null;
    }
    trace.add(traceLine);
    if (f.state != FiberState.BLOCKED) {
      throw new IllegalStateException("park must BLOCK without wakeCredits");
    }
    if (f.scheduler != null) {
      f.scheduler.block(f);
    }
    return Abi.BLOCK;
  }

  /** Caller holds {@link RtsLock#LOCK}. */
  private void wakeOne(ArrayDeque<Waiter> q, Object v) {
    Waiter w = q.pollFirst();
    if (w == null) {
      return;
    }
    postHandOff(w, v);
    trace.add("mvar-wake");
  }

  /** Caller holds {@link RtsLock#LOCK}. */
  private void wakeAll(ArrayDeque<Waiter> q, Object v) {
    Waiter w;
    while ((w = q.pollFirst()) != null) {
      postHandOff(w, v);
      trace.add("mvar-wake-read");
    }
  }

  /**
   * Foreign wake: write result under lock, post with <em>link-time</em> token
   * (Decision 5). Owner applyWake clears blockedOn and unlinks.
   */
  private void postHandOff(Waiter w, Object v) {
    Fiber fiber = w.fiber;
    Object token = w.edge;
    fiber.r[0] = v;
    if (fiber.scheduler != null) {
      fiber.scheduler.postToOwner(
          fiber, new MessageHandOffComplete(fiber, token, Integer.valueOf(0)));
    } else {
      fiber.blockedOn = null;
      fiber.waitToken = null;
      if (fiber.state == FiberState.BLOCKED) {
        fiber.state = FiberState.READY;
      }
    }
  }
}
