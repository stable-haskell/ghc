// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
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

  /**
   * Shared discarding trace for production transactions nobody observes
   * (PERF-WAVE W6-3): compiled {@code atomically#} frames ({@link
   * AtomicallyFrame}, {@link AtomicallyResume}) and the production {@link
   * TVar}/{@link MVar} constructors build their logs over this singleton
   * instead of a per-operation {@code ArrayList}, and every trace append
   * below is skipped for it. Identity-compared ({@link #isTracing}), never
   * mutated: {@code add} returns {@code false} and retains nothing, so sharing
   * it across threads needs no lock. Test and helper paths keep passing real
   * lists and observe every event exactly as before.
   */
  static final List<String> NO_TRACE = new java.util.AbstractList<String>() {
    @Override
    public boolean add(String s) {
      return false;
    }

    @Override
    public String get(int index) {
      throw new IndexOutOfBoundsException();
    }

    @Override
    public int size() {
      return 0;
    }
  };

  /** True exactly when {@code trace} is an observed list (never {@link #NO_TRACE}). */
  static boolean isTracing(List<String> trace) {
    return trace != NO_TRACE;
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
      note("stm-read");
      return writes.get(tv);
    }
    note("stm-read");
    return reads.get(tv).value;
  }

  /** Append one trace event unless this transaction runs over {@link #NO_TRACE}. */
  private void note(String event) {
    if (trace != NO_TRACE) {
      trace.add(event);
    }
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

  /**
   * Validated nested commit for {@code catchSTM#} (Goal 0028 R5).
   *
   * <p>Mirrors {@code stmCommitNestedTransaction} ({@code rts/STM.c}): validate
   * the child log against live TVar versions under the ordered commit locks
   * ({@link TVar}-order, the same global {@code lockOrderId} order top-level
   * commit and retry-park use, so no lock-order inversion is introduced), and
   * merge the child into this (parent) transaction only on success.
   *
   * <p>HIGH1 discriminator: a child validation failure is split into a stale
   * CHILD (re-run the protected action under a fresh child,
   * {@code rts/PrimOps.cmm} {@code stg_catch_stm_frame}) and a stale
   * ANCESTOR (the parent snapshot itself no longer validates, so every fresh
   * child would inherit the same stale reads and fail forever — the caller
   * must take the explicit outer-restart path,
   * {@link StmCatchOps#restartOuter}, mirroring the native whole-nest
   * validation in {@code rts/Schedule.c} / {@code rts/STM.c}). On either
   * failure the parent log is untouched — no partial merge, no new
   * condemnation, no snapshot overwrite — and stale reads are never accepted.
   * The merge runs after the locks are released: both logs are fiber-private,
   * and any race lost after validation is re-checked by the outer commit.
   *
   * @param child a transaction begun from this transaction; must be non-null
   * @return true when the child merged (continue with this transaction);
   *     false when the caller must discriminate via {@link #commitChildEx}
   *     (fresh-child re-run vs outer restart)
   */
  public boolean commitChild(StmTxn child) {
    return commitChildEx(child) == ChildCommit.MERGED;
  }

  /** Discriminated nested-commit outcome (HIGH1 stale-parent fix). */
  public enum ChildCommit {
    /** Child merged into this transaction; continue. */
    MERGED,
    /** Only the child is stale; re-run the protected action under a fresh child. */
    RETRY_CHILD,
    /**
     * An ancestor of (or including) this transaction is condemned or no
     * longer validates: fresh children would inherit the same stale reads
     * forever. The caller must discard the whole nest via the outer-restart
     * path ({@link StmCatchOps#restartOuter}), never a fresh-child re-run.
     */
    RESTART_OUTER
  }

  /**
   * Discriminating nested commit. Validates the child, then the ancestor
   * chain (condemned chain plus EVERY level's reads against live versions,
   * R5FIX2), then pre-checks child-vs-ancestor read consistency — all
   * without mutating this transaction — and merges only when every check
   * passes. Locking is sequential, never nested: the child locks are
   * released before the ancestor locks are taken (same global
   * {@code lockOrderId} order in each phase).
   *
   * @param child a transaction begun from this transaction; must be non-null
   * @return the discriminated outcome; {@link ChildCommit#MERGED} merged,
   *     otherwise this transaction is untouched
   */
  public ChildCommit commitChildEx(StmTxn child) {
    Objects.requireNonNull(child, "child");
    if (child.condemned) {
      return ancestorInvalid() ? ChildCommit.RESTART_OUTER : ChildCommit.RETRY_CHILD;
    }
    if (!child.validateReads()) {
      return ancestorInvalid() ? ChildCommit.RESTART_OUTER : ChildCommit.RETRY_CHILD;
    }
    if (ancestorInvalid() || nestedReadsConflict(child)) {
      return ChildCommit.RESTART_OUTER;
    }
    mergeChild(child);
    if (hasCondemnedAncestor()) {
      // Defensive: the pre-checks above exclude every condemnation path.
      return ChildCommit.RESTART_OUTER;
    }
    return ChildCommit.MERGED;
  }

  /**
   * True when this transaction's chain cannot commit (R5FIX2): condemned at
   * any level, or ANY level's read set stale against live versions. The
   * pre-R5FIX2 check validated only this transaction's own reads, so a
   * stale grandparent behind an empty intermediate parent discriminated
   * RETRY_CHILD and looped forever (every fresh child inherits the same
   * stale snapshot).
   */
  private boolean ancestorInvalid() {
    if (hasCondemnedAncestor()) {
      return true;
    }
    return !chainReadsValid();
  }

  /**
   * Full-chain read-set validation: every level from this transaction to
   * the root is checked against live TVar versions under ONE union-lock
   * acquisition in the global {@code lockOrderId} order — atomic across
   * the chain (no inter-level TOCTOU), sequential with (never nested in)
   * the child validation phase, one host frame for any cardinality
   * (INV-STACK-001). Read-only: no merge, no condemnation, no watches.
   */
  private boolean chainReadsValid() {
    List<StmTxn> chain = new ArrayList<>();
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      chain.add(txn);
    }
    IdentityHashMap<TVar, Boolean> set = new IdentityHashMap<>();
    for (StmTxn txn : chain) {
      for (TVar tv : txn.reads.keySet()) {
        set.put(tv, Boolean.TRUE);
      }
    }
    List<TVar> order = new ArrayList<>(set.keySet());
    order.sort(Comparator.comparingLong(tv -> tv.lockOrderId));
    lockAll(order);
    try {
      for (StmTxn txn : chain) {
        for (Map.Entry<TVar, TVar.Snapshot> e : txn.reads.entrySet()) {
          if (e.getKey().version() != e.getValue().version) {
            return false;
          }
        }
      }
      return true;
    } finally {
      unlockAll(order);
    }
  }

  /**
   * Read-only child-vs-ancestor consistency pre-check: a mismatch means the
   * ancestor snapshot is stale relative to the (already validated) child, so
   * merging would condemn. Reports without mutating either log.
   */
  private boolean nestedReadsConflict(StmTxn child) {
    for (Map.Entry<TVar, TVar.Snapshot> e : child.reads.entrySet()) {
      StmTxn owner = findSnapshotOwner(e.getKey());
      if (owner != null && !sameSnapshot(owner.reads.get(e.getKey()), e.getValue())) {
        return true;
      }
    }
    return false;
  }

  /**
   * Full validation for an escaping exception ({@code rts/Exception.cmm}
   * {@code retry_pop_stack} at {@code ATOMICALLY_FRAME}): the condemned chain
   * plus EVERY level's read set against live versions under one union-lock
   * acquisition in the ordered commit order (R5FIX2, shared with
   * {@link #commitChildEx} so the two cannot diverge). Read-only: no writes
   * applied, no watches registered.
   */
  public boolean validate() {
    if (hasCondemnedAncestor()) {
      return false;
    }
    return chainReadsValid();
  }

  /** Read-set validation under the ordered commit locks (no condemned check). */
  boolean validateReads() {
    List<TVar> locked = lockOrder();
    lockAll(locked);
    try {
      for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
        if (e.getKey().version() != e.getValue().version) {
          return false;
        }
      }
      return true;
    } finally {
      unlockAll(locked);
    }
  }

  /**
   * Acquire every commit lock in list order (HIGH2). Callers pass
   * {@link #lockOrder}, the global {@code lockOrderId} order, so no ABBA
   * inversion is introduced however many TVars are held. One host frame for
   * any cardinality — no per-TVar recursion (INV-STACK-001) and no
   * cardinality cap. Partial acquisition is unwound on {@link Throwable} so
   * a failed acquire never leaks a held lock.
   */
  private static void lockAll(List<TVar> order) {
    int n = 0;
    try {
      for (; n < order.size(); n++) {
        order.get(n).commitLock.lock();
      }
    } catch (Throwable t) {
      for (int i = n - 1; i >= 0; i--) {
        order.get(i).commitLock.unlock();
      }
      throw t;
    }
  }

  /** Release in reverse acquisition order (HIGH2). */
  private static void unlockAll(List<TVar> order) {
    for (int i = order.size() - 1; i >= 0; i--) {
      order.get(i).commitLock.unlock();
    }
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
      note("stm-abort");
      return asRetry || retryRequested ? Outcome.CONFLICT : Outcome.ABORTED;
    }
    if (asRetry || retryRequested) {
      return parkRetry(fiber);
    }
    List<TVar> locked = lockOrder();
    List<TVar.Watch> deferred = new ArrayList<>(writes.size());
    return commitUnderLocks(fiber, locked, deferred);
  }

  private Outcome commitUnderLocks(Fiber fiber, List<TVar> locked, List<TVar.Watch> deferred) {
    lockAll(locked);
    List<MessageWakeup> pending = new ArrayList<>();
    try {
      for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
        if (e.getKey().version() != e.getValue().version) {
          note("stm-abort");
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
          note("stm-abort");
          return Outcome.ABORTED;
        }
      }
      note("stm-commit");
      TVar.collectRetryWakes(deferred, pending);
    } finally {
      unlockAll(locked);
    }
    // D-028: owner wake posts only after the commit locks are released.
    TVar.postRetryWakes(pending, trace);
    return Outcome.COMMITTED;
  }

  private List<TVar> lockOrder() {
    IdentityHashMap<TVar, Boolean> set =
        new IdentityHashMap<>(readOrder.size() + writes.size());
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
      note("stm-retry");
      note("stm-abort");
      return Outcome.ABORTED;
    }
    List<TVar> locked = lockOrder();
    return parkUnderLocks(fiber, locked);
  }

  private Outcome parkUnderLocks(Fiber fiber, List<TVar> locked) {
    lockAll(locked);
    try {
      // H3: revalidate before watch registration (ST4-3 → CONFLICT, not M9).
      for (Map.Entry<TVar, TVar.Snapshot> e : reads.entrySet()) {
        if (e.getKey().version() != e.getValue().version) {
          note("stm-abort");
          return Outcome.CONFLICT;
        }
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: DISTINCT per-TVar RESOURCE_TO_WAITER edges (correct
      // edge.resource each), but ONE canonical protocol token — the first
      // edge — shared by every registration of this retry.
      List<WaitEdge> parked = new ArrayList<>(readOrder.size());
      for (TVar tv : readOrder) {
        parked.add(
            new WaitEdge(
                WaitEdge.Kind.STM_RETRY,
                WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
                tv,
                fiber,
                token));
      }
      StmRetryGroup group = new StmRetryGroup(fiber, parked.get(0));
      // D-028 cancel boundary: group link and watchlist appends happen
      // together under RtsLock while the ordered TVar commit locks are
      // held (commitLocks -> RtsLock -> edge; no reverse acquisition —
      // watchGrouped takes RtsLock reentrantly and no commit locks), so
      // both sides of the state machine observe the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < readOrder.size(); i++) {
          readOrder.get(i).watchGrouped(fiber, parked.get(i), parked.get(0), group);
          fiber.stmWatchTokens.add(new StmWatch(readOrder.get(i), token, parked.get(i), group));
        }
        // Grouped-park identity: every link overwrites blockedOn, leaving the
        // last TVar, while the protocol token is the canonical first edge.
        // Pin the canonical (readOrder head) TVar so blockedOn agrees with
        // waitToken and the accepted orElse park oracle; every TVar stays
        // watched and the authoritative wake identity remains waitToken plus
        // the stmWatchTokens roots. Non-empty readOrder is guaranteed by the
        // parkRetry empty-read abort above.
        fiber.blockedOn = readOrder.get(0);
      }
      return Outcome.RETRY;
    } finally {
      unlockAll(locked);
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
    // D-028 cancel boundary: the null/empty guard, watchlist snapshot
    // + clear, group pre-cancel, and edge cleanup ALL run in ONE
    // RtsLock section (cancelWatch/group/edge calls nest reentrantly;
    // edge locks stay leaf-level, preserving RtsLock->edge order), so
    // no check-then-act gap remains between the guard and the snapshot.
    // Group pre-cancel comes BEFORE any grouped edge settlement: a
    // concurrent claim then finds CANCELLED and loses, while a
    // WAKE_CLAIMED group keeps its AWAKE canonical edge (its tryCancel
    // fails; queue removal is harmless). No TVar commitLock is acquired
    // here and nothing is posted in this section. The old per-watch
    // cancelWatch-first order left a group-OPEN + canonical-CANCELLED
    // window; that order was wrong and is replaced, not excused.
    synchronized (RtsLock.LOCK) {
      if (fiber.stmWatchTokens == null || fiber.stmWatchTokens.isEmpty()) {
        return;
      }
      List<StmWatch> copy = new ArrayList<>(fiber.stmWatchTokens);
      fiber.stmWatchTokens.clear();
      for (StmWatch w : copy) {
        StmRetryGroup group = w.group;
        if (group != null) {
          group.tryCancel();
        }
      }
      for (StmWatch w : copy) {
        w.tvar.cancelWatch(fiber, w.token);
        StmRetryGroup group = w.group;
        if (group == null) {
          continue;
        }
        if (w.edge != group.canonical() || group.isCancelled()) {
          w.edge.tryCancel();
        }
      }
    }
  }

  public static final class StmWatch {
    public final TVar tvar;
    public final long token;
    /** D-028: this watch's own per-TVar edge (null for pre-group records). */
    public final WaitEdge edge;
    /** D-028: shared claim state of the retry park (null for pre-group records). */
    public final StmRetryGroup group;

    public StmWatch(TVar tvar, long token) {
      this(tvar, token, null, null);
    }

    StmWatch(TVar tvar, long token, WaitEdge edge, StmRetryGroup group) {
      this.tvar = tvar;
      this.token = token;
      this.edge = edge;
      this.group = group;
    }
  }
}
