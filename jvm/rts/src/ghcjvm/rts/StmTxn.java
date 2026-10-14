// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;

/**
 * One STM transaction (Goal 0010). Nested {@code orElse} creates child
 * transactions that share the outer log on success and discard on left-retry.
 *
 * <p>Commit locks TVars in unique {@link TVar#lockOrderId} order, revalidates,
 * applies all writes (payload-before-version) with deferred wakeups, then wakes
 * — no partial publish on abort (adversarial C2/C3/H2). Identity-hash order is
 * not used (R-4 / CC-15).
 */
public final class StmTxn {
  public enum Outcome {
    COMMITTED,
    /** Empty-read-set retry (M9) or commit validation failure. */
    ABORTED,
    /**
     * Read-set changed before retry watches were registered (H3). Callers must
     * re-run the transaction body (ST4-3); not a USER exception.
     */
    CONFLICT,
    RETRY
  }

  private final StmTxn parent;
  private final List<String> trace;
  private final Map<TVar, TVar.Snapshot> reads = new IdentityHashMap<>();
  private final Map<TVar, Object> writes = new IdentityHashMap<>();
  private final List<TVar> readOrder = new ArrayList<>();
  private boolean retryRequested;
  /** Inconsistent nested observations condemn this transaction and its ancestors. */
  private boolean condemned;
  private static final AtomicLong NEXT_TOKEN = new AtomicLong(1L);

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

  /**
   * GC-trace accessors (Goal 0024 weak family, U-STM-TXN). Snapshot
   * copies of the transaction log for the trace; valid only at a GC
   * safe point with the owning fiber parked (single-threaded log, no
   * lock). The {@code parent} chain is walked by the caller.
   */
  public StmTxn parent() {
    return parent;
  }

  public Map<TVar, TVar.Snapshot> readsSnapshot() {
    return new IdentityHashMap<>(reads);
  }

  public Map<TVar, Object> writesSnapshot() {
    return new IdentityHashMap<>(writes);
  }

  public Object read(TVar tv) {
    if (!reads.containsKey(tv)) {
      StmTxn owner = findEntryOwner(tv);
      if (owner == null) {
        recordRead(tv, tv.snapshot());
      } else {
        recordRead(tv, owner.reads.get(tv));
        if (owner.writes.containsKey(tv)) {
          writes.put(tv, owner.writes.get(tv));
        }
      }
    }
    if (writes.containsKey(tv)) {
      trace.add("stm-read");
      return writes.get(tv);
    }
    trace.add("stm-read");
    return reads.get(tv).value;
  }

  /**
   * R-5 test seam: install a snapshot taken via {@link TVar#snapshotSeam} into the
   * read set without a second production {@link TVar#snapshot()} call.
   */
  void recordRead(TVar tv, TVar.Snapshot snap) {
    if (!reads.containsKey(tv)) {
      reads.put(tv, snap);
      readOrder.add(tv);
    }
  }

  public void write(TVar tv, Object value) {
    if (!reads.containsKey(tv)) {
      StmTxn owner = findEntryOwner(tv);
      recordRead(tv, owner == null ? tv.snapshot() : owner.reads.get(tv));
    }
    writes.put(tv, value);
  }

  public void requestRetry() {
    retryRequested = true;
  }

  public boolean retryRequested() {
    return retryRequested;
  }

  public void mergeChild(StmTxn child) {
    if (child.hasCondemnedAncestor()) {
      condemned = true;
      return;
    }
    if (!mergeReadsInternal(child)) {
      return;
    }
    for (Map.Entry<TVar, Object> e : child.writes.entrySet()) {
      TVar tv = e.getKey();
      if (!child.reads.containsKey(tv)) {
        condemned = true;
        return;
      }
      TVar.Snapshot expected = child.reads.get(tv);
      StmTxn owner = findSnapshotOwner(tv);
      if (owner != null && !sameSnapshot(owner.reads.get(tv), expected)) {
        owner.condemned = true;
        condemned = true;
        return;
      }
      if (!reads.containsKey(tv)) {
        recordRead(tv, expected);
      }
      writes.put(tv, e.getValue());
    }
  }

  public void mergeReads(StmTxn child) {
    mergeReadsInternal(child);
  }

  private boolean mergeReadsInternal(StmTxn child) {
    if (child.hasCondemnedAncestor()) {
      condemned = true;
      return false;
    }
    boolean consistent = true;
    for (Map.Entry<TVar, TVar.Snapshot> e : child.reads.entrySet()) {
      StmTxn owner = findSnapshotOwner(e.getKey());
      if (owner == null) {
        reads.put(e.getKey(), e.getValue());
        readOrder.add(e.getKey());
      } else if (!sameSnapshot(owner.reads.get(e.getKey()), e.getValue())) {
        owner.condemned = true;
        condemned = true;
        consistent = false;
      }
    }
    return consistent;
  }

  private StmTxn findSnapshotOwner(TVar tv) {
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      if (txn.reads.containsKey(tv)) {
        return txn;
      }
    }
    return null;
  }

  private StmTxn findEntryOwner(TVar tv) {
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      if (txn.reads.containsKey(tv) || txn.writes.containsKey(tv)) {
        return txn;
      }
    }
    return null;
  }

  private boolean hasCondemnedAncestor() {
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      if (txn.condemned) {
        return true;
      }
    }
    return false;
  }

  private static boolean sameSnapshot(TVar.Snapshot left, TVar.Snapshot right) {
    return left.version == right.version && left.value == right.value;
  }

  public Outcome finish(Fiber fiber, boolean asRetry) {
    if (hasCondemnedAncestor()) {
      trace.add("stm-abort");
      return asRetry || retryRequested ? Outcome.CONFLICT : Outcome.ABORTED;
    }
    if (asRetry || retryRequested) {
      return parkRetry(fiber);
    }
    List<TVar> locked = lockOrder();
    List<TVar.Watch> deferred = new ArrayList<>();
    return commitUnderLocks(fiber, locked, deferred);
  }

  private Outcome commitUnderLocks(Fiber fiber, List<TVar> locked, List<TVar.Watch> deferred) {
    return lockRec(locked, 0, deferred);
  }

  private Outcome lockRec(List<TVar> locked, int i, List<TVar.Watch> deferred) {
    if (i == locked.size()) {
      for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
        if (e.getKey().version() != e.getValue().version) {
          trace.add("stm-abort");
          return Outcome.ABORTED;
        }
      }
      for (TVar tv : locked) {
        if (!writes.containsKey(tv)) {
          continue;
        }
        TVar.Snapshot base = reads.get(tv);
        long expect = base == null ? tv.version() : base.version;
        if (!tv.applyWriteLocked(expect, writes.get(tv), deferred)) {
          trace.add("stm-abort");
          return Outcome.ABORTED;
        }
      }
      trace.add("stm-commit");
      TVar.wakeDeferred(deferred, trace);
      return Outcome.COMMITTED;
    }
    synchronized (locked.get(i).commitLock) {
      return lockRec(locked, i + 1, deferred);
    }
  }

  private List<TVar> lockOrder() {
    IdentityHashMap<TVar, Boolean> set = new IdentityHashMap<>();
    for (TVar tv : readOrder) {
      set.put(tv, Boolean.TRUE);
    }
    for (TVar tv : writes.keySet()) {
      set.put(tv, Boolean.TRUE);
    }
    List<TVar> order = new ArrayList<>(set.keySet());
    order.sort(Comparator.comparingLong(tv -> tv.lockOrderId));
    return order;
  }

  private Outcome parkRetry(Fiber fiber) {
    if (readOrder.isEmpty()) {
      // Boundary: empty-read-set retry — abort rather than park forever (M9).
      trace.add("stm-retry");
      trace.add("stm-abort");
      return Outcome.ABORTED;
    }
    List<TVar> locked = lockOrder();
    return parkUnderLocks(fiber, locked, 0);
  }

  private Outcome parkUnderLocks(Fiber fiber, List<TVar> locked, int i) {
    if (i == locked.size()) {
      // H3: revalidate before watch registration (ST4-3 → CONFLICT, not M9).
      for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
        if (e.getKey().version() != e.getValue().version) {
          trace.add("stm-abort");
          return Outcome.CONFLICT;
        }
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      for (TVar tv : readOrder) {
        WaitEdge edge =
            new WaitEdge(
                WaitEdge.Kind.STM_RETRY,
                WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                tv,
                fiber,
                token);
        tv.watch(fiber, edge);
        fiber.stmWatchTokens.add(new StmWatch(tv, token));
      }
      return Outcome.RETRY;
    }
    synchronized (locked.get(i).commitLock) {
      return parkUnderLocks(fiber, locked, i + 1);
    }
  }

  public static void cancelWatches(Fiber fiber) {
    clearWatchesOnWake(fiber);
    // Async cancel path: owner-side clear of the STM park (not a foreign wake).
    if (fiber.blockedOn instanceof TVar) {
      fiber.blockedOn = null;
      fiber.waitToken = null;
      if (fiber.state == FiberState.BLOCKED) {
        fiber.state = FiberState.READY;
      }
    }
  }

  /**
   * Remove all registered STM watches (async cancel or successful wake).
   * Does <em>not</em> clear {@link Fiber#blockedOn} — that is owner
   * {@code applyWake} work (Addition B.2 / O2R-8).
   */
  public static void clearWatchesOnWake(Fiber fiber) {
    if (fiber.stmWatchTokens == null || fiber.stmWatchTokens.isEmpty()) {
      return;
    }
    List<StmWatch> copy = new ArrayList<>(fiber.stmWatchTokens);
    fiber.stmWatchTokens.clear();
    for (StmWatch w : copy) {
      w.tvar.cancelWatch(fiber, w.token);
    }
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
