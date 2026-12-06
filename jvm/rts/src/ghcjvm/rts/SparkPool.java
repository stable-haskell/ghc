// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;

/**
 * Spark pool with work-stealing deques (Goal 0010). At-most-once conversion:
 * a spark converts exactly once or fizzles if the thunk is already evaluated.
 */
public final class SparkPool {
  public enum Status {
    CREATED,
    CONVERTED,
    FIZZLED,
    STOLEN
  }

  public static final class Spark {
    public final Object thunk;
    public volatile Status status = Status.CREATED;
    public final int birthCap;

    public Spark(Object thunk, int birthCap) {
      this.thunk = thunk;
      this.birthCap = birthCap;
    }
  }

  private final List<ArrayDeque<Spark>> local;
  private final List<String> trace;
  // Writers use RtsLock.LOCK; volatile exposes each diagnostic counter, not
  // an atomic snapshot across counters.
  public volatile int created;
  public volatile int converted;
  public volatile int fizzled;
  public volatile int stolen;

  public SparkPool(int ncaps, List<String> trace) {
    this.trace = trace;
    this.local = new ArrayList<>(ncaps);
    for (int i = 0; i < ncaps; i++) {
      local.add(new ArrayDeque<>());
    }
  }

  /**
   * Allocation-free capability count for the {@code numSparks#} / {@code
   * getSpark#} hot paths (see Note [B3 RTS Spark/Spec Inline Budget] in
   * {@link UnpackClosureOps}): the deque list is fixed at construction, so
   * this reads its size with no allocation and no locking. {@link
   * #pendingAll} keeps its exact snapshot shape for diagnostics.
   */
  public int capCount() {
    return local.size();
  }

  /**
   * GC-trace accessor (Goal 0024 weak family). Snapshot of spark
   * thunk payloads across all capability deques, each locked briefly.
   * Recorded and explicitly never traced (sparks are weak). Safe at a
   * GC safe point.
   */
  public List<Object> thunksSnapshot() {
    ArrayList<Object> out = new ArrayList<>();
    for (ArrayDeque<Spark> q : local) {
      synchronized (q) {
        for (Spark s : q) {
          out.add(s.thunk);
        }
      }
    }
    return out;
  }

  public Spark create(int cap, Object thunk) {
    Spark s = new Spark(thunk, cap);
    synchronized (RtsLock.LOCK) {
      ArrayDeque<Spark> q = local.get(cap);
      synchronized (q) {
        q.addLast(s);
      }
      created++;
      trace.add("spark-create");
    }
    return s;
  }

  /**
   * Convert the oldest local spark, or steal from {@code victim} if local empty.
   * {@code alreadyEvaluated} true ⇒ fizzle without running.
   */
  public Spark turn(int cap, int victim, boolean alreadyEvaluated) {
    synchronized (RtsLock.LOCK) {
      ArrayDeque<Spark> mine = local.get(cap);
      Spark s;
      synchronized (mine) {
        s = mine.pollFirst();
      }
      if (s == null && victim != cap) {
        ArrayDeque<Spark> theirs = local.get(victim);
        synchronized (theirs) {
          s = theirs.pollLast();
        }
        if (s != null) {
          stolen++;
          trace.add("spark-steal");
          s.status = Status.STOLEN;
        }
      }
      if (s == null) {
        return null;
      }
      if (alreadyEvaluated) {
        s.status = Status.FIZZLED;
        fizzled++;
        trace.add("spark-fizzle");
        return s;
      }
      s.status = Status.CONVERTED;
      converted++;
      trace.add("spark-convert");
      return s;
    }
  }

  public int pending(int cap) {
    synchronized (RtsLock.LOCK) {
      ArrayDeque<Spark> q = local.get(cap);
      synchronized (q) {
        return q.size();
      }
    }
  }

  public List<Integer> pendingAll() {
    synchronized (RtsLock.LOCK) {
      List<Integer> out = new ArrayList<>();
      for (ArrayDeque<Spark> q : local) {
        synchronized (q) {
          out.add(q.size());
        }
      }
      return out;
    }
  }

  /**
   * Reclassify a converted spark after its thunk becomes evaluated. This
   * repair is intentionally trace-silent, preserving the turn-time trace.
   */
  void reclassifyFizzled(Spark spark) {
    synchronized (RtsLock.LOCK) {
      if (spark == null || spark.status != Status.CONVERTED) {
        throw refuseNotConverted();
      }
      spark.status = Status.FIZZLED;
      converted--;
      fizzled++;
    }
  }

  /** Cold refusal builder (see Note [B3 RTS Concurrency Sched Inline Budget] in {@link ForkOps}). */
  private static IllegalStateException refuseNotConverted() {
    return new IllegalStateException("spark is not converted");
  }
}
