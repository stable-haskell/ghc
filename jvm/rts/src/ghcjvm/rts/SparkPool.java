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
    // Fail closed before any state exists: a null trace would otherwise
    // NPE mid-create (after the spark queued and `created` counted), and
    // a non-positive cap count can only refuse every later primop.
    if (trace == null) {
      throw refuseNullTrace();
    }
    if (ncaps < 1) {
      throw refuseBadNcaps();
    }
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
    if (thunk == null) {
      throw refuseNullThunk();
    }
    synchronized (RtsLock.LOCK) {
      // Bounds-checked before allocation/mutation: a bad cap queues
      // nothing and counts nothing (the refusal is the list's own).
      ArrayDeque<Spark> q = local.get(cap);
      Spark s = new Spark(thunk, cap);
      synchronized (q) {
        q.addLast(s);
      }
      created++;
      trace.add("spark-create");
      return s;
    }
  }

  /**
   * Convert the oldest local spark, or steal the oldest spark from
   * {@code victim} if local empty (both ends FIFO: a steal must not
   * deliver the victim's newest spark ahead of its older queued work).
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
          s = theirs.pollFirst();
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

  /** Cold null-trace refusal (constructor fails before any pool state). */
  private static NullPointerException refuseNullTrace() {
    return new NullPointerException("trace");
  }

  /** Cold bad-cap-count refusal (a zero/negative pool can only refuse). */
  private static IllegalArgumentException refuseBadNcaps() {
    return new IllegalArgumentException("ncaps");
  }

  /** Cold null-payload refusal (no spark allocated, queued, or counted). */
  private static NullPointerException refuseNullThunk() {
    return new NullPointerException("spark payload");
  }
}
