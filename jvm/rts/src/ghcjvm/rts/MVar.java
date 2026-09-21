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
 * {@link Fiber#park}; wakes go through {@link Waker#postToOwner}.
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

  private int state = EMPTY;
  private Object value;
  private final ArrayDeque<Fiber> takeQ = new ArrayDeque<>();
  private final ArrayDeque<Fiber> putQ = new ArrayDeque<>();
  private final ArrayDeque<Fiber> readQ = new ArrayDeque<>();
  private final List<String> trace;
  private final AtomicLong nextEdge = new AtomicLong(1L);
  /** Queue {@link #link} targets under {@link RtsLock#LOCK}. */
  private ArrayDeque<Fiber> linkingInto;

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
    linkingInto.addLast(fiber);
  }

  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    boolean removed = takeQ.remove(fiber) || putQ.remove(fiber) || readQ.remove(fiber);
    if (!removed) {
      return CancelResult.LOST;
    }
    trace.add("mvar-cancel");
    return CancelResult.REMOVED;
  }

  /** Put. Blocks the fiber when full. Value to put is {@code f.r[1]}. */
  public int put(Fiber f) {
    Object v = f.r[1];
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = v;
      trace.add("mvar-put");
      wakeOne(takeQ, v);
      wakeAll(readQ, v);
      return Abi.CONTINUE;
    }
    return parkOn(f, putQ, "mvar-block-put");
  }

  public int take(Fiber f) {
    if (STATE.compareAndSet(this, FULL, EMPTY)) {
      Object v = value;
      value = null;
      f.r[0] = v;
      trace.add("mvar-take");
      Fiber putter = putQ.pollFirst();
      if (putter != null) {
        Object pv = putter.r[1];
        if (STATE.compareAndSet(this, EMPTY, FULL)) {
          value = pv;
          trace.add("mvar-put");
        }
        trace.add("mvar-wake-put");
        postHandOff(putter, pv);
      }
      return Abi.CONTINUE;
    }
    return parkOn(f, takeQ, "mvar-block-take");
  }

  public int read(Fiber f) {
    if ((int) STATE.getAcquire(this) == FULL) {
      f.r[0] = value;
      trace.add("mvar-read");
      return Abi.CONTINUE;
    }
    return parkOn(f, readQ, "mvar-block-read");
  }

  public int tryPut(Fiber f) {
    if (STATE.compareAndSet(this, EMPTY, FULL)) {
      value = f.r[1];
      f.w[0] = 1;
      trace.add("mvar-try-put");
      wakeOne(takeQ, value);
      wakeAll(readQ, value);
      return Abi.CONTINUE;
    }
    f.w[0] = 0;
    trace.add("mvar-try-put-fail");
    return Abi.CONTINUE;
  }

  public int tryTake(Fiber f) {
    if (STATE.compareAndSet(this, FULL, EMPTY)) {
      f.r[0] = value;
      value = null;
      f.w[0] = 1;
      trace.add("mvar-try-take");
      return Abi.CONTINUE;
    }
    f.w[0] = 0;
    trace.add("mvar-try-take-fail");
    return Abi.CONTINUE;
  }

  /** Remove {@code f} from every waiter queue. Returns whether it was waiting. */
  public boolean cancel(Fiber f) {
    boolean removed = takeQ.remove(f) || putQ.remove(f) || readQ.remove(f);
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

  public int waiters() {
    return takeQ.size() + putQ.size() + readQ.size();
  }

  private int parkOn(Fiber f, ArrayDeque<Fiber> q, String traceLine) {
    synchronized (RtsLock.LOCK) {
      if (f.next == null || !Dispatcher.hasResumeNext(f.next)) {
        f.next = ReEnter.frame();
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
        // Wake credit consumed inside park — not blocked.
        return Abi.CONTINUE;
      }
      if (f.scheduler != null) {
        f.scheduler.block(f);
      }
      return Abi.BLOCK;
    }
  }

  private void wakeOne(ArrayDeque<Fiber> q, Object v) {
    Fiber w = q.pollFirst();
    if (w == null) {
      return;
    }
    postHandOff(w, v);
    trace.add("mvar-wake");
  }

  private void wakeAll(ArrayDeque<Fiber> q, Object v) {
    Fiber w;
    while ((w = q.pollFirst()) != null) {
      postHandOff(w, v);
      trace.add("mvar-wake-read");
    }
  }

  /** Foreign wake: write result under lock, post; owner clears blockedOn. */
  private void postHandOff(Fiber w, Object v) {
    Object token = w.waitToken;
    if (token == null) {
      token = this;
    }
    synchronized (RtsLock.LOCK) {
      w.r[0] = v;
      if (w.scheduler != null) {
        w.scheduler.postToOwner(w, new MessageHandOffComplete(w, token, Integer.valueOf(0)));
      } else {
        // No owner: settle locally (harness fiber without scheduler).
        w.blockedOn = null;
        w.waitToken = null;
        if (w.state == FiberState.BLOCKED) {
          w.state = FiberState.READY;
        }
      }
    }
  }
}
