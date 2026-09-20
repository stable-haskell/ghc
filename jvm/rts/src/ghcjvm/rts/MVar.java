// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * MVar (Goal 0009). Empty/full, FIFO single wakeup for take/put, read does not
 * consume. State moves by {@link VarHandle} CAS, not by a Java monitor.
 */
public final class MVar {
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

  public MVar(List<String> trace) {
    this.trace = trace;
  }

  public boolean isFull() {
    return (int) STATE.getAcquire(this) == FULL;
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
    f.blockedOn = this;
    putQ.addLast(f);
    trace.add("mvar-block-put");
    return Abi.BLOCK;
  }

  public int take(Fiber f) {
    if (STATE.compareAndSet(this, FULL, EMPTY)) {
      Object v = value;
      value = null;
      f.r[0] = v;
      trace.add("mvar-take");
      Fiber putter = putQ.pollFirst();
      if (putter != null) {
        putter.blockedOn = null;
        Object pv = putter.r[1];
        if (STATE.compareAndSet(this, EMPTY, FULL)) {
          value = pv;
          trace.add("mvar-put");
        }
        trace.add("mvar-wake-put");
        putter.r[0] = pv;
        if (putter.scheduler != null) {
          putter.scheduler.ready(putter);
        }
      }
      return Abi.CONTINUE;
    }
    f.blockedOn = this;
    takeQ.addLast(f);
    trace.add("mvar-block-take");
    return Abi.BLOCK;
  }

  public int read(Fiber f) {
    if ((int) STATE.getAcquire(this) == FULL) {
      f.r[0] = value;
      trace.add("mvar-read");
      return Abi.CONTINUE;
    }
    f.blockedOn = this;
    readQ.addLast(f);
    trace.add("mvar-block-read");
    return Abi.BLOCK;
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
    }
    if (removed) {
      trace.add("mvar-cancel");
    }
    return removed;
  }

  public int waiters() {
    return takeQ.size() + putQ.size() + readQ.size();
  }

  private void wakeOne(ArrayDeque<Fiber> q, Object v) {
    Fiber w = q.pollFirst();
    if (w == null) {
      return;
    }
    w.blockedOn = null;
    w.r[0] = v;
    trace.add("mvar-wake");
    if (w.scheduler != null) {
      w.scheduler.ready(w);
    }
  }

  private void wakeAll(ArrayDeque<Fiber> q, Object v) {
    Fiber w;
    while ((w = q.pollFirst()) != null) {
      w.blockedOn = null;
      w.r[0] = v;
      trace.add("mvar-wake-read");
      if (w.scheduler != null) {
        w.scheduler.ready(w);
      }
    }
  }
}
