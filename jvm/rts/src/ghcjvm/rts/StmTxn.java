// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

/**
 * One STM transaction (Goal 0010). Nested {@code orElse} creates child
 * transactions that share the outer log on success and discard on left-retry.
 */
public final class StmTxn {
  public enum Outcome {
    COMMITTED,
    ABORTED,
    RETRY
  }

  private final StmTxn parent;
  private final List<String> trace;
  private final Map<TVar, TVar.Snapshot> reads = new IdentityHashMap<>();
  private final Map<TVar, Object> writes = new IdentityHashMap<>();
  private final List<TVar> readOrder = new ArrayList<>();
  private boolean retryRequested;
  private static long nextToken = 1L;

  public StmTxn(List<String> trace) {
    this(null, trace);
  }

  private StmTxn(StmTxn parent, List<String> trace) {
    this.parent = parent;
    this.trace = trace;
  }

  public StmTxn beginOrElse() {
    return new StmTxn(this, trace);
  }

  public Object read(TVar tv) {
    if (writes.containsKey(tv)) {
      trace.add("stm-read");
      return writes.get(tv);
    }
    TVar.Snapshot snap = reads.get(tv);
    if (snap == null) {
      snap = tv.snapshot();
      reads.put(tv, snap);
      readOrder.add(tv);
    }
    trace.add("stm-read");
    return snap.value;
  }

  public void write(TVar tv, Object value) {
    if (!reads.containsKey(tv) && !writes.containsKey(tv)) {
      // Ensure a version base for validate even on write-only.
      reads.put(tv, tv.snapshot());
      readOrder.add(tv);
    }
    writes.put(tv, value);
    // write event recorded at commit time on the TVar
  }

  public void requestRetry() {
    retryRequested = true;
  }

  public boolean retryRequested() {
    return retryRequested;
  }

  /** Merge a successful child into this parent (orElse arm committed locally). */
  public void mergeChild(StmTxn child) {
    mergeReads(child);
    writes.putAll(child.writes);
  }

  /** Union read sets only (both arms retried). */
  public void mergeReads(StmTxn child) {
    for (Map.Entry<TVar, TVar.Snapshot> e : child.reads.entrySet()) {
      if (!reads.containsKey(e.getKey())) {
        reads.put(e.getKey(), e.getValue());
        readOrder.add(e.getKey());
      }
    }
  }

  /**
   * Validate read versions. On success apply writes. On retry, register watches
   * for {@code fiber} and return {@link Outcome#RETRY}.
   */
  public Outcome finish(Fiber fiber, boolean asRetry) {
    if (asRetry || retryRequested) {
      return parkRetry(fiber);
    }
    // Validate
    for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
      if (e.getKey().version() != e.getValue().version) {
        trace.add("stm-abort");
        return Outcome.ABORTED;
      }
    }
    // Commit writes — one-capability deterministic order follows readOrder then extras
    List<TVar> order = new ArrayList<>(readOrder);
    for (TVar tv : writes.keySet()) {
      if (!order.contains(tv)) {
        order.add(tv);
      }
    }
    for (TVar tv : order) {
      if (!writes.containsKey(tv)) {
        continue;
      }
      TVar.Snapshot base = reads.get(tv);
      long expect = base == null ? tv.version() : base.version;
      if (!tv.commitWrite(expect, writes.get(tv))) {
        trace.add("stm-abort");
        return Outcome.ABORTED;
      }
    }
    trace.add("stm-commit");
    return Outcome.COMMITTED;
  }

  private Outcome parkRetry(Fiber fiber) {
    long token = nextToken++;
    // Watch every TVar in the read set (GHC watches the read set of the retrying txn).
    for (TVar tv : readOrder) {
      WaitEdge edge =
          new WaitEdge(
              WaitEdge.Kind.STM_RETRY,
              WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              tv,
              fiber,
              token);
      tv.watch(fiber, edge);
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      fiber.stmWatchTokens.add(new StmWatch(tv, token));
    }
    // If read set empty, still mark retry (pathological); tests avoid this.
    if (readOrder.isEmpty()) {
      trace.add("stm-retry");
    }
    return Outcome.RETRY;
  }

  /** Cancel all STM watches for a fiber (async exception / cancel). */
  public static void cancelWatches(Fiber fiber) {
    if (fiber.stmWatchTokens == null) {
      return;
    }
    for (StmWatch w : fiber.stmWatchTokens) {
      w.tvar.cancelWatch(fiber, w.token);
    }
    fiber.stmWatchTokens.clear();
    fiber.blockedOn = null;
  }

  public static final class StmWatch {
    public final TVar tvar;
    public final long token;

    public StmWatch(TVar tvar, long token) {
      this.tvar = tvar;
      this.token = token;
    }
  }
}
