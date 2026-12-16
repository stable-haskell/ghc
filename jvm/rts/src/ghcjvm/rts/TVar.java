// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.ReentrantLock;

/**
 * TVar (Goal 0010). Versioned cell published by {@link VarHandle}. Payload is
 * written before the version bump (ADR 0013 L1 / {@link Thunk#publish}). Retry
 * watchers are FIFO; cancel removes exactly once.
 */
public final class TVar {
  /*
   * Note [TVar Commit-to-Wake Lock Order and Watcher Census]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three ordering rules every TVar/STM retry path obeys (INV-RTS-004).
   * Production evidence: all parks hold the ordered commit set across
   * registration ({@link StmTxn} park paths), all drains hold it across the
   * claim, and the cancel boundary pre-cancels the group before any edge
   * settlement ({@link StmTxn#clearWatchesOnWake}).
   *
   * <p>1. Acquisition order is commitLock -> RtsLock -> edge, never reverse.
   * {@code commitLock} (this per-TVar {@link ReentrantLock}, ordered across
   * TVars by {@link #lockOrderId}) serializes validation, publication, and
   * watch registration for this cell. {@link RtsLock#LOCK} nests inside it
   * as the leaf section for watcher-queue, census, and group
   * claim/cancel mutation; it is also taken standalone (leaf) by reads such
   * as {@link #waitEdges} and {@link #cancelWatch}.
   * {@code commitLock} is never acquired while holding {@code RtsLock}.
   * {@link StmRetryGroup} methods take only {@code RtsLock} (reentrantly
   * under an outer section), adding no new lock edge. {@link WaitEdge} is
   * the terminal node: settlement is a lock-free {@code VarHandle} CAS
   * ({@link WaitEdge#tryAwake}, {@link WaitEdge#tryCancel}) or a release
   * store already under {@code RtsLock} ({@link WaitEdge#awakeUnderLock}),
   * so no path blocks on an edge.
   *
   * <p>2. VarHandle barrier table. Publication is payload-before-version:
   * {@code VALUE.setRelease} then {@code VERSION.setRelease} (ADR 0013 L1).
   * Readers use acquire triples (value, version, value with reference
   * comparison) bounded by {@link #SNAPSHOT_OPTIMISTIC_TRIPLES} with a
   * {@code commitLock} fallback, so no torn new-version/old-value pair
   * escapes. {@code watcherCount} is a volatile census: +1 under
   * {@code RtsLock} at link, zeroed under {@code commitLock} + {@code RtsLock}
   * when the queue drains, -1 under {@code RtsLock} only on a successful
   * {@link #cancelWatch} removal (no underflow: the decrement sits strictly
   * inside the removal branch). The lock-free {@code watcherCount == 0} fast
   * path in the commit writers is sound for insertions because every
   * production insertion ({@link #watchGrouped} callers) holds this cell's
   * {@code commitLock}; removals need no such premise since they can only
   * send the fast path down the slow path. {@link WaitEdge} state is
   * volatile with exactly-once CAS transitions; {@link StmRetryGroup} state
   * is plain and guarded solely by {@code RtsLock}.
   *
   * <p>3. Fail-closed bounds. The optimistic snapshot prefix is bounded, the
   * commit locks are explicit nonfair {@code ReentrantLock}s released in
   * reverse order, {@link #cancelWatch} removes at most one watch and
   * reports stale/double cancels as {@code false}, {@link #lockOrderId} is
   * unique per TVar (never {@link System#identityHashCode}, which would make
   * commit lock order insertion-dependent), and {@link RtsCounters} folds
   * its {@code "true"}-only gate once (any other spelling fails closed to
   * disabled). See Note [Single-Carrier Identity for Non-CAS MVar/STM Fast
   * Paths] in {@link RtsSwitchPoints} for the single-carrier lanes, whose
   * post-release census read is ordered by this same publication rule.
   */
  private static final VarHandle VERSION;
  private static final VarHandle VALUE;
  private static final VarHandle SEQ;

  static {
    try {
      VERSION = MethodHandles.lookup().findVarHandle(TVar.class, "version", long.class);
      VALUE = MethodHandles.lookup().findVarHandle(TVar.class, "value", Object.class);
      SEQ = MethodHandles.lookup().findVarHandle(TVar.class, "seq", long.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /**
   * Commit/park serialization (not the publish VarHandles). An explicit lock
   * (not a monitor) so multi-TVar commits hold the ordered set with bounded
   * host stack: one frame loops {@link ReentrantLock#lock} in
   * {@link #lockOrderId} order instead of one {@code synchronized} frame per
   * TVar (Goal 0028 R5 HIGH2; INV-STACK-001). Nonfair like a monitor.
   * Callers lock/unlock explicitly and release in reverse order.
   */
  final ReentrantLock commitLock = new ReentrantLock();

  /**
   * Unique per-TVar lock-order key (R-4 / CC-15). Never {@link System#identityHashCode},
   * which collides and makes {@link StmTxn} commit lock order insertion-dependent.
   */
  private static final AtomicLong NEXT_LOCK_ORDER_ID = new AtomicLong(1L);

  final long lockOrderId = NEXT_LOCK_ORDER_ID.getAndIncrement();

  private long version = 1L;
  private Object value;
  /**
   * Seqlock bracket for optimistic snapshots (See Note [Snapshot Version
   * Stability / ABA]): even when quiescent, odd while a commit's
   * VALUE/VERSION releases are in flight. Writers bump it with {@code
   * SEQ.setRelease} around the unchanged payload-before-version releases;
   * writers are serialized by {@link #commitLock} (locked lanes) or by
   * single-carrier confinement (single-cap lanes), so the plain mirror
   * increments here are race-free among writers. Readers use {@code
   * SEQ.getAcquire} only.
   */
  private long seq;
  private final ArrayDeque<Watch> watchers = new ArrayDeque<>();
  /**
   * W29F lock-free watcher census. Incremented in {@link #link} and zeroed by
   * the {@link #applyWriteLocked} drain (all under {@link RtsLock#LOCK}, which
   * also mutates {@link #watchers}, so the count and the queue agree); read
   * without the lock only by the {@link #applyWriteLocked} unwatched fast
   * path. Every production insertion holds this TVar's {@link #commitLock}
   * ({@code parkInline}/{@code parkUnderLocks} in {@link StmTxn}), which an
   * {@code applyWriteLocked} caller also holds — so a volatile {@code 0} read
   * there proves no watcher can appear for the rest of the method and the
   * {@code RtsLock} drain can be skipped. Removals ({@link #cancelWatch}) only
   * shrink the set and at worst send the fast path down the slow path.
   */
  private volatile int watcherCount;
  private final List<String> trace;

  /*
   * Note [Single-Queue Retry Wait Edges]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * W162: the retry-wait set lives in exactly one queue ({@link #watchers}).
   * The retired parallel {@code edges} list duplicated every registration
   * ({@code edges.add} plus {@code ArrayList} growth under {@link RtsLock})
   * and forced a full backward prune scan on every {@link #cancelWatch} and
   * on every drained watch of every committing transaction (the old {@code
   * pruneDeadEdges} took its own {@code RtsLock} section per watch): O(P)
   * lock-held work per commit/cancel under P-way fan-out (contended
   * multi-fiber commits and async cancels at retry parks), plus old-gen
   * retention of settled {@code WaitEdge}/fiber references between drain and
   * prune (INV-HEAP-002). {@link #waitEdges} now derives the live BLOCKED
   * edges from {@link #watchers} in registration order — identical content
   * and order in every quiescent state (insertion-order registration,
   * head-removal cancel, head-drain commit). The only divergence is the
   * drain-to-claim window (commit locks held, {@code RtsLock} released),
   * where the old view still listed drained-but-BLOCKED edges; no probe
   * reads concurrently there (all checks are deterministic or
   * join-synchronized), and {@link RootSnapshot} builds waits from the
   * fiber's {@code stmWatchTokens}, never this list. Lock hierarchy, JMM
   * pairing, and the cancel contract (at most one removal, stale/double
   * reports {@code false}) are unchanged (INV-RTS-004). Generality is
   * shape-only — any retry park on any workload (INV-QUAL-006). Zero new
   * flags.
   */

  public TVar(Object initial, List<String> trace) {
    // W266-10: a null trace faults far from construction (identity-checked
    // tracing dereferences it on the first note); refuse at the cell entry.
    // A null payload stays admissible here (direct test fixtures use it as
    // a sentinel); the primop entry points in Stm refuse null values.
    Objects.requireNonNull(trace, "TVar trace must not be null");
    this.value = initial;
    this.trace = trace;
  }

  public long version() {
    return (long) VERSION.getAcquire(this);
  }

  public Object readRaw() {
    return VALUE.getAcquire(this);
  }

  /*
   * Note [Snapshot Version Stability / ABA]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Publication is VALUE.setRelease then VERSION.setRelease (version
   * monotonic, +1 per commit), so a reader must prove no commit completed
   * inside its read window before pairing a value with a version.
   * Value-identity equality alone is ABA-unsafe: a writer may republish
   * the <em>same</em> closure object (A->B->A, versions n->n+1->n+2)
   * between the two value reads, and the single version read in between
   * then pairs the intermediate version with the republished value — a
   * (version, value) pair that was never published. Downstream STM
   * validation compares that version against the cell's and aborts
   * spuriously, so under contention (TChan head/tail cells) transactions
   * retry fruitlessly and can starve to the step cap. Version equality
   * alone still admits one torn shape: while commit n+1 is in flight
   * (VALUE released, VERSION not yet), the machine state already is
   * (version n, value n+1), indistinguishable to any reader-only protocol
   * from a legitimately published pair. Writers therefore bracket the
   * unchanged VALUE-then-VERSION releases with the {@link #seq} seqlock
   * counter (odd in flight, even when quiescent; {@code SEQ.setRelease}
   * both bumps), and every optimistic snapshot below reads
   * SEQ/VALUE/VERSION/SEQ (all acquire), accepting only
   * when the bracket is even and unchanged: every writer brackets its
   * VALUE/VERSION releases (odd before, even after), so an unchanged
   * even bracket proves no commit was in flight or completed inside
   * the window, and the bracket's release/acquire pairing orders the
   * VALUE/VERSION acquires after the last completed commit's releases.
   * The former VALUE/VERSION re-reads were redundant given that proof
   * (W284-s5a: four acquires per optimistic attempt, not six).
   * INV-RTS-004 ordering gains
   * only the bracket releases/acquires — payload-before-version order
   * and the bounded-attempt commitLock fallback are unchanged.
   */

  /**
   * Snapshot: SEQ/VALUE/VERSION/SEQ (acquire) with SEQ-bracket
   * stability recheck (See Note [Snapshot Version Stability / ABA]) — no torn pairs.
   * Production path has no mutable hooks (R2-9); tests use {@link #snapshotSeam}.
   */
  public Snapshot snapshot() {
    return snapshotSeam(null, null);
  }

  /**
   * Optimistic snapshot attempts before the {@link #commitLock} fallback
   * (D007). A liveness guard, not a performance claim: the uncontended fast
   * path still completes in a single triple, and the bound only caps how
   * many lock-free triples a persistently contended TVar may burn before
   * the lock is taken. Sized to clear both one-shot seam hooks (R-5 commits
   * under each hook) plus stray contention, with margin.
   */
  private static final int SNAPSHOT_OPTIMISTIC_TRIPLES = 8;

  /**
   * Snapshot stable across the value read (R-5). Attempts a bounded prefix
   * of SEQ/VALUE/VERSION/SEQ acquire quadruples (See Note [Snapshot Version Stability / ABA]), then falls back to a single
   * coherent read under {@link #commitLock} (D007 liveness: a persistently
   * contended TVar cannot spin the optimistic resampling forever).
   * Optional seam callbacks are one-shot, keep exactly their historical
   * timing in the optimistic prefix, and never run under the fallback lock
   * (the fallback path invokes no callbacks; production {@link #snapshot()}
   * stays null-hook).
   */
  Snapshot snapshotSeam(Runnable afterFirstValue, Runnable inRetryBeforeVersion) {
    Runnable after = afterFirstValue;
    Runnable inRetry = inRetryBeforeVersion;
    for (int attempt = 0; ; attempt++) {
      long sq = (long) SEQ.getAcquire(this);
      Object val = VALUE.getAcquire(this);
      if (after != null) {
        Runnable h = after;
        after = null;
        h.run();
      }
      if (attempt > 0 && inRetry != null) {
        Runnable h = inRetry;
        inRetry = null;
        h.run();
      }
      long ver = (long) VERSION.getAcquire(this);
      long sq2 = (long) SEQ.getAcquire(this);
      // See Note [Snapshot Version Stability / ABA]: the unchanged even
      // SEQ bracket alone proves no commit was in flight or completed
      // inside the window, so the former VALUE/VERSION re-reads are gone.
      if ((sq & 1L) == 0L && sq == sq2) {
        return new Snapshot(ver, val);
      }
      if (attempt + 1 >= SNAPSHOT_OPTIMISTIC_TRIPLES) {
        return snapshotUnderCommitLock();
      }
    }
  }

  /**
   * Single coherent snapshot under this TVar's {@link #commitLock} (D007
   * fallback). One triple suffices with no stability recheck:
   * {@link #applyWriteLocked} mutates value and version only while holding
   * this same lock, so no commit can interleave between these reads and the
   * closing read cannot differ from the opening one. Takes only this TVar's
   * lock — never another TVar's, never {@link RtsLock#LOCK} — so the
   * {@code commitLocks -> RtsLock} acquisition order is preserved
   * (production callers {@link StmTxn#read} / {@link StmTxn#write} hold no
   * locks). VarHandle acquire reads only: no trace, no callbacks, no yield.
   * All reads stay {@code getAcquire}; no {@code setRelease}, no stronger
   * ordering, no new lock.
   */
  private Snapshot snapshotUnderCommitLock() {
    commitLock.lock();
    try {
      Object val = VALUE.getAcquire(this);
      long ver = (long) VERSION.getAcquire(this);
      // B4: pair, not triple (See Note [B4 Dead Snapshot Loads]) — under
      // this lock no commit can interleave, so the closing re-read cannot
      // differ from the opening one. The removed acquire was dead: its
      // value never reached the snapshot.
      return new Snapshot(ver, val);
    } finally {
      commitLock.unlock();
    }
  }

  /**
   * W29F zero-allocation snapshot append into {@code txn}'s next inline slot
   * (caller guarantees inline capacity). Executes the exact same
   * SEQ/VALUE/VERSION/SEQ acquire quadruple loop as {@link #snapshotSeam} with null
   * hooks — same {@link #SNAPSHOT_OPTIMISTIC_TRIPLES} bound, same {@link
   * #commitLock} fallback, same JMM ordering — but stores the (version, value)
   * pair into the transaction's primitive inline slots via {@link
   * StmTxn#appendSlotFast} instead of allocating a {@link Snapshot}.
   */
  void appendSnapshotInto(StmTxn txn) {
    for (int attempt = 0; ; attempt++) {
      long sq = (long) SEQ.getAcquire(this);
      // W291: plain pair inside the SEQ bracket (see Note [W291 Contended
      // Snapshot Plain Pair] below): the acquire bracket syncs-with the
      // writer's closing SEQ release, so plain loads observe the whole
      // published pair without two VarHandle acquire calls (and their
      // polymorphic dispatch / boxing on GraalVM) per contended first read.
      Object val = value;
      long ver = version;
      long sq2 = (long) SEQ.getAcquire(this);
      // See Note [Snapshot Version Stability / ABA]: SEQ bracket alone.
      if ((sq & 1L) == 0L && sq == sq2) {
        txn.appendSlotFast(this, ver, val);
        return;
      }
      if (attempt + 1 >= SNAPSHOT_OPTIMISTIC_TRIPLES) {
        commitLock.lock();
        try {
          Object v = VALUE.getAcquire(this);
          long g = (long) VERSION.getAcquire(this);
          // B4: pair, not triple (See Note [B4 Dead Snapshot Loads]) — the
          // closing re-read cannot differ under this lock and never reached
          // the slot.
          txn.appendSlotFast(this, g, v);
        } finally {
          commitLock.unlock();
        }
        return;
      }
    }
  }

  /*
   * Note [W288 Contended Snapshot Fast Logging]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The general (nested/overflow/full-log) transaction tails in
   * {@link StmTxn#readSlow} and {@link StmTxn#write} used to record a
   * first read of a cell no ancestor owned by allocating a fresh
   * {@link Snapshot} ({@link #snapshot()}) and installing it through
   * {@code recordRead}/{@code appendSlot} — one heap object per distinct
   * TVar per such transaction, on exactly the contended {@code orElse}
   * child and full-log shapes that already pay parent walks. The entry
   * below folds the capacity gate into {@link #appendSnapshotInto}: when
   * the inline log has room it stores the SEQ-bracketed (version, value)
   * pair straight into the primitive slots (zero allocation, same
   * acquire quadruple, same {@code SNAPSHOT_OPTIMISTIC_TRIPLES} bound,
   * same {@code commitLock} fallback — only the {@link Snapshot} object
   * and the dual-representation {@code appendSlot} fill are gone, and
   * {@code snapAt} materializes the object lazily exactly as on every
   * other fast path). When the inline log is full it returns {@code
   * false} untouched and the caller runs the allocating overflow record
   * verbatim, so overflow semantics and trace notes are unchanged
   * (INV-RTS-004). The caller guarantees no existing read entry for this
   * cell in the transaction (the same premise as {@link
   * #appendSnapshotInto}); generality is log-cardinality only — no
   * workload identity anywhere (INV-QUAL-006).
   */

  /**
   * W288: zero-allocation snapshot append into {@code txn} when its inline
   * log has room (see Note [W288 Contended Snapshot Fast Logging] above).
   * Returns {@code false} without touching the log when the inline log is
   * full, so the caller falls back to the allocating overflow record
   * exactly as before. Caller guarantees no existing read entry for this
   * TVar in {@code txn}.
   */
  boolean appendSnapshotIntoIfRoom(StmTxn txn) {
    if (txn.inlineLogSize() >= StmTxn.INLINE_CAP) {
      return false;
    }
    appendSnapshotInto(txn);
    return true;
  }

  /**
   * Wave 33I: single-capability zero-allocation snapshot append into
   * {@code txn}'s next inline slot. Caller-verified: the caller must have
   * established {@code singleCapMounted && RtsSwitchPoints
   * .isSingleCarrierCapability()} immediately before the call, with no
   * safepoint poll, lock acquisition, blocking call, or allocation in
   * between (both {@link StmTxn#read} and {@link StmTxn#write} verify the
   * gate in the same thread and call through a single virtual dispatch, so
   * the verified window holds). On the single registered carrier thread,
   * zero concurrent writers can interleave between reading {@code value}
   * and {@code version}, eliminating the acquire-quadruple loop; a
   * racing invalidation cannot complete mid-branch (no safepoint inside),
   * so the plain stores land exactly as under the former re-probe. Any
   * unverified caller must use {@link #appendSnapshotInto} (the exact
   * locked snapshot triple) instead. See Note [Single-Carrier Identity
   * for Non-CAS MVar/STM Fast Paths] in {@link RtsSwitchPoints}.
   */
  void appendSnapshotIntoSingleCap(StmTxn txn) {
    txn.appendSlotFast(this, version, value);
  }

  /*
   * Note [Two-Slot Direct Log Access]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The 1-2 TVar read/write entries ({@link StmTxn#readSmall2}, {@link
   * StmTxn#writeSmall2}) know the destination slot up front (a hit names
   * it by comparison, a miss with room uses {@code inlineSize} itself),
   * so the snapshot append below takes the slot as a parameter and the
   * transaction stores the pair with a two-way branch ({@link
   * StmTxn#appendSlotSmall}) instead of the shared 8-way {@code
   * appendSlotFast} switch. Motivation is purely mechanical: with
   * HotSpot {@code MaxInlineSize=35}, only sites hot enough to clear
   * {@code FreqInlineSize=325B} inline the 149-208B shared accessors
   * ({@code indexOf}, {@code snapValAt}, {@code setWriteAt}, {@code
   * appendSlotFast} — all observed refusing cold/tier-1 callers in
   * {@code -XX:+PrintInlining}), so the per-transfer call tree collapses
   * only late in warmup and re-forms around every deopt; the fused
   * entries keep every hot callee near or under the unconditional
   * budget and the tree stays collapsed.
   *
   * <p>Semantics are identical to {@link #appendSnapshotInto} / {@link
   * #appendSnapshotIntoSingleCap}: the same optimistic
   * SEQ/VALUE/VERSION/SEQ acquire quadruple with the same {@code
   * SNAPSHOT_OPTIMISTIC_TRIPLES} bound and the same {@code commitLock}
   * fallback (outlined, cold), the same primitive (version, value)
   * payload with the object slot left null, the same caller-verified
   * single-carrier gate for the plain-load lane (same safepoint-free
   * window, same JMM ordering — plain loads verified on the single
   * registered carrier exactly as before; See Note [Single-Carrier
   * Identity for Non-CAS MVar/STM Fast Paths] in {@link RtsSwitchPoints}),
   * and the same slot-advances-
   * past-inlineSize discipline. Generality is log-cardinality only
   * (at most 2 TVars on any workload) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006). Callers
   * guarantee {@code slot == txn.inlineSize} with {@code slot} 0 or 1.
   */

  /**
   * See Note [Two-Slot Direct Log Access].
   *
   * <p>Zero-allocation snapshot append into the caller-known slot:
   * {@code 0} or {@code 1} from the 2-slot entries, {@code 2} or {@code 3}
   * from the W286-e05 4-slot entries ({@link StmTxn#appendSlotSmall} now
   * stores all four slots; the 0-1 stores are unchanged): the exact
   * {@link #appendSnapshotInto} SEQ-bracket loop
   * with the same bound and the same {@code commitLock} fallback (now
   * the cold outline {@link #appendSnapshotIntoSmallLocked}), storing
   * through {@link StmTxn#appendSlotSmall} instead of the 8-way {@code
   * appendSlotFast} switch.
   */
  void appendSnapshotIntoSmall(StmTxn txn, int slot) {
    for (int attempt = 0; ; attempt++) {
      long sq = (long) SEQ.getAcquire(this);
      // W291: plain pair inside the SEQ bracket (see Note [W291 Contended
      // Snapshot Plain Pair] below).
      Object val = value;
      long ver = version;
      long sq2 = (long) SEQ.getAcquire(this);
      // See Note [Snapshot Version Stability / ABA]: SEQ bracket alone.
      if ((sq & 1L) == 0L && sq == sq2) {
        txn.appendSlotSmall(slot, this, ver, val);
        return;
      }
      if (attempt + 1 >= SNAPSHOT_OPTIMISTIC_TRIPLES) {
        appendSnapshotIntoSmallLocked(txn, slot);
        return;
      }
    }
  }

  /**
   * See Note [Two-Slot Direct Log Access].
   *
   * <p>Cold outline of {@link #appendSnapshotIntoSmall}: the single
   * coherent snapshot under this TVar's {@code commitLock} (same triple
   * shape, same no-interleave premise as {@link #snapshotUnderCommitLock};
   * takes only this TVar's lock, preserving the {@code commitLocks ->
   * RtsLock} order) stored through {@link StmTxn#appendSlotSmall}.
   * Runs only after the bounded optimistic prefix failed.
   */
  private void appendSnapshotIntoSmallLocked(StmTxn txn, int slot) {
    commitLock.lock();
    try {
      Object v = VALUE.getAcquire(this);
      long g = (long) VERSION.getAcquire(this);
      // B4: pair, not triple (See Note [B4 Dead Snapshot Loads]) — the
      // closing re-read cannot differ under this lock and never reached
      // the slot.
      txn.appendSlotSmall(slot, this, g, v);
    } finally {
      commitLock.unlock();
    }
  }

  /**
   * See Note [Two-Slot Direct Log Access].
   *
   * <p>Single-capability slot-indexed sibling of {@link
   * #appendSnapshotIntoSingleCap}: same caller-verified gate (established
   * by the caller in the same thread with no safepoint, lock, or
   * allocation before the call), same plain-load lane, stored through
   * {@link StmTxn#appendSlotSmall} instead of the 8-way switch.
   */
  void appendSnapshotIntoSingleCapSmall(StmTxn txn, int slot) {
    txn.appendSlotSmall(slot, this, version, value);
  }

  /** Wave 33I: plain version read for the single-capability inline commit fast path. */
  long versionPlain() {
    return version;
  }

  /**
   * Abort sentinel returned by {@link #applyWriteSingleCap} when the version
   * check fails. Never mutated (the caller returns immediately).
   */
  static final List<Watch> COMMIT_ABORTED = List.of();

  /**
   * Wave 33I: single-capability unwatched/watched commit write without
   * acquiring {@link #commitLock}. Valid only while
   * {@link RtsSwitchPoints#isSingleCarrierCapability()} holds on the single
   * registered carrier thread and {@code trace == NO_TRACE} (see Note
   * [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths] in {@link
   * RtsSwitchPoints}). Still publishes via
   * {@code VALUE.setRelease} and {@code VERSION.setRelease} so any future
   * capability started after a {@code SP_SINGLE_CAPABILITY} safepoint
   * invalidation observes every committed write in release order. An
   * unverified caller falls back to the exact locked write under {@link
   * #commitLock} (same version check, same payload-before-version
   * publication, same drain discipline).
   *
   * <p>Wave 29W: returns the drain list instead of a boolean. The watcher
   * census ({@code watcherCount}) is read strictly AFTER
   * {@code VERSION.setRelease}: a pre-release read could miss a watcher
   * registered by an off-carrier callback that invalidates single-capability
   * mid-method, losing the wakeup. When watchers are observed post-release
   * and {@code deferred} is null, a cold list sized by {@code census} (the
   * caller's single write-mask census) is allocated and returned; the hot
   * no-watcher path allocates nothing and returns {@code deferred} as-is.
   * Returns {@link #COMMIT_ABORTED} when the version check fails.
   */
  List<Watch> applyWriteSingleCap(
      long expectedVersion, Object newValue, List<Watch> deferred, int census) {
    if (!RtsSwitchPoints.isSingleCarrierCapability()) {
      List<Watch> d = deferred != null ? deferred : new ArrayList<>(census);
      commitLock.lock();
      try {
        if (!applyWriteLocked(expectedVersion, newValue, d)) {
          return COMMIT_ABORTED;
        }
      } finally {
        commitLock.unlock();
      }
      return d;
    }
    if (version != expectedVersion) {
      return COMMIT_ABORTED;
    }
    // W284-s5a: shared SEQ-bracketed releases (see publishReleases);
    // identical release order, watcher census still strictly after.
    publishReleases(expectedVersion, newValue);
    if (watcherCount == 0) {
      return deferred;
    }
    List<Watch> out = deferred != null ? deferred : new ArrayList<>(census);
    synchronized (RtsLock.LOCK) {
      while (!watchers.isEmpty()) {
        out.add(watchers.pollFirst());
      }
      watcherCount = 0;
    }
    return out;
  }

  /**
   * W29F: true when at least one retry watcher is registered. Lock-free
   * volatile read; callers that hold this TVar's {@link #commitLock} observe a
   * stable answer for insertions (every production insertion holds that same
   * lock), so a {@code false} needs no re-check under {@link RtsLock#LOCK}.
   */
  boolean hasWatchers() {
    return watcherCount != 0;
  }

  /*
   * Note [Slice-B Single-Capability Fused Publish Ordering]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The single-capability commit path ({@link StmTxn#finishInlineSingleCap})
   * publishes without holding this TVar's {@link #commitLock}, so the only
   * ordering between a commit and a concurrent watcher registration is the
   * VarHandle release/acquire pairing below. The publication MUST stay
   * {@code VALUE.setRelease} then {@code VERSION.setRelease} with the
   * {@code watcherCount} census read STRICTLY AFTER both releases
   * (INV-RTS-004): a pre-release census could miss a watcher registered by an
   * off-carrier callback that invalidates single-capability mid-method,
   * losing the wakeup, while a version-before-value publication could expose
   * a new version with a stale value to a concurrent acquire reader. The
   * census itself is a volatile read (acquire-or-stronger via volatility),
   * so a post-release nonzero observation pairs with the registering
   * thread's release and the drain under {@link RtsLock#LOCK} observes the
   * registered watch. The hot no-watcher path allocates nothing and returns
   * {@code deferred} as-is.
   *
   * <p>Callers MUST establish {@link RtsSwitchPoints#isSingleCarrierCapability()}
   * once before the first call of a commit batch (see Note [Single-Carrier
   * Identity for Non-CAS MVar/STM Fast Paths] in {@link RtsSwitchPoints});
   * this method performs no carrier re-check of its own. Any unverified
   * caller must use {@link #applyWriteSingleCap} (same publication with a
   * per-call carrier gate and locked fallback) instead.
   */

  /**
   * Slice B: single-capability fused publish for one already-validated write
   * (the caller validated the whole read set up front and verified the
   * single-carrier gate once for the batch). Release publication with the
   * post-release watcher census per Note [Slice-B Single-Capability Fused
   * Publish Ordering] above; never aborts on its own (a version mismatch is
   * an ordinary STM validation failure reported by identity so the caller
   * re-runs the body — with the up-front validation plus no concurrent
   * mutator on the single carrier, it cannot fire on a verified batch).
   *
   * @return {@link #COMMIT_ABORTED} by identity on version mismatch, else
   *     the (possibly newly allocated) deferred drain list.
   */
  List<Watch> publishWriteSingleCap(
      long expectedVersion, Object newValue, List<Watch> deferred, int census) {
    if (version != expectedVersion) {
      return COMMIT_ABORTED;
    }
    // W284-s5a: shared SEQ-bracketed releases (see publishReleases);
    // identical release order, watcher census still strictly after.
    publishReleases(expectedVersion, newValue);
    if (watcherCount == 0) {
      return deferred;
    }
    List<Watch> out = deferred != null ? deferred : new ArrayList<>(census);
    synchronized (RtsLock.LOCK) {
      while (!watchers.isEmpty()) {
        out.add(watchers.pollFirst());
      }
      watcherCount = 0;
    }
    return out;
  }

  /**
   * Apply a write under {@link #commitLock}: payload then version, drain watchers
   * into {@code deferred} without readying (caller wakes after all commits).
   * Watcher-queue drain and trace under {@link RtsLock#LOCK} (Decision 3).
   *
   * <p>W29F unwatched fast path: when no watcher is registered (volatile
   * census, sound without {@code RtsLock} because every production insertion
   * holds the {@code commitLock} the caller holds here) and the cell runs over
   * {@link StmTxn#NO_TRACE}, the {@code RtsLock} section is skipped entirely —
   * zero monitor traffic and zero {@code ArrayList} growth. {@code deferred}
   * may be {@code null} on exactly this path (nothing is drained into it);
   * whenever watchers are present the caller passes a live list (checked under
   * the same commit locks that exclude new insertions, so the drain cannot
   * observe a {@code null} list). Traced cells still record {@code stm-write}
   * under {@code RtsLock} for event-ordering parity.
   */
  boolean applyWriteLocked(long expectedVersion, Object newValue, List<Watch> deferred) {
    long cur = (long) VERSION.getAcquire(this);
    if (cur != expectedVersion) {
      return false;
    }
    publishWriteLocked(expectedVersion, newValue, deferred);
    return true;
  }

  /**
   * Wave 45: publish an already-validated write while holding this TVar's
   * {@link #commitLock}. Every production commit path ({@link
   * StmTxn#finishInline2Locked}, {@link StmTxn#finishInlineGeneral}, {@link
   * StmTxn#commitUnderLocks}, {@link StmTxn#commitUnderLocksFlat}, and the
   * traced applier) validates the whole read set under the ordered commit
   * locks first, so the version re-check in {@link #applyWriteLocked} is dead
   * on those paths: every writer mutates value and version only while holding
   * this lock (the lock-free {@link #applyWriteSingleCap} lane runs only on
   * the single registered carrier while no other mutator can interleave — see
   * Note [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths] in {@link
   * RtsSwitchPoints}), and the caller holds it from validation through this
   * call, so the version cannot change in between. Publication
   * (payload-before-version release), the watcher census, the {@link
   * RtsLock#LOCK} drain, and the trace notes are exactly {@link
   * #applyWriteLocked}'s; only the redundant acquire re-read and its failure
   * branch are gone. Cannot abort: callers publish only after the read set
   * validated, and every written TVar carries a read entry (see {@link
   * StmTxn}), so the published set is exactly the validated set.
   *
   * <p>Requires: caller holds {@link #commitLock}; {@code version ==
   * expectedVersion}; {@code deferred} is non-null whenever a watcher may be
   * drained (callers allocate it under the same commit locks that exclude new
   * insertions, exactly like {@link #applyWriteLocked}).
   */
  void publishWriteLocked(long expectedVersion, Object newValue, List<Watch> deferred) {
    // Fail closed before publishing: draining live watchers into a null list
    // would bump the version, strand the drained watcher, and lose its wake.
    if (watcherCount != 0 && deferred == null) {
      throw refusePublishWithoutDrainList();
    }
    publishReleases(expectedVersion, newValue);
    if (watcherCount == 0) {
      if (trace != StmTxn.NO_TRACE) {
        noteTracedWriteLocked();
      }
      return;
    }
    drainWatchersLocked(deferred);
  }

  /*
   * Note [B3 Fused Census Publication]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every production commit path used to guard each write with its own
   * volatile census read ({@code hasWatchers()}) to size a lazily allocated
   * drain list, then {@link #publishWriteLocked} re-read the same volatile
   * census to decide the drain — two acquire loads per written TVar per
   * commit, plus a 127-byte callee C2 refuses to inline into the pair
   * commit (observed {@code "failed to inline: callee is too large"}).
   * The fused entry below performs the single authoritative census read
   * itself and allocates the drain list only when this TVar actually
   * drains; the release publication, the post-release census position
   * (see Note [Slice-B Single-Capability Fused Publish Ordering]), the
   * {@code commitLock -> RtsLock} nesting, the trace notes, and the
   * lazily-sized drain list are unchanged. Callers hold this TVar's
   * {@link #commitLock} from validation through the call, which excludes
   * new insertions exactly as the old outer check did, so a {@code false}
   * verdict stays stable; removals only shrink the queue and at worst send
   * a later commit down the slow path. Generality is log-cardinality only
   * (any 1..8-TVar commit on any workload) — no workload identity
   * anywhere on this path (INV-QUAL-006). The cold traced-note and
   * queue-drain arms live in the outlines below so the hot leaf
   * (two releases, one volatile census read, two branches) stays small
   * enough to inline into every commit path on C2 and GraalVM.
   */

  /**
   * B3 fused entry for production commit paths (see Note [B3 Fused Census
   * Publication]): the same contract as {@link #publishWriteLocked} with
   * the drain-list allocation folded in. Returns the (possibly newly
   * allocated) deferred list. Requires: caller holds {@link #commitLock};
   * {@code version == expectedVersion} (validated under these same locks).
   */
  List<Watch> publishWriteFused(
      long expectedVersion, Object newValue, List<Watch> deferred, int census) {
    publishReleases(expectedVersion, newValue);
    if (watcherCount == 0) {
      if (trace != StmTxn.NO_TRACE) {
        noteTracedWriteLocked();
      }
      return deferred;
    }
    if (deferred == null) {
      deferred = new ArrayList<>(census);
    }
    drainWatchersLocked(deferred);
    return deferred;
  }

  /*
   * Note [W291 Contended Snapshot Plain Pair]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The optimistic snapshot appends ({@link #appendSnapshotInto},
   * {@link #appendSnapshotIntoSmall}) read VALUE/VERSION with VarHandle
   * acquires inside the SEQ bracket. On GraalVM each polymorphic acquire
   * call is comparatively expensive (signature-polymorphic dispatch, and a
   * boxed {@code Long} for the version on the interpreter/C1 tiers), and a
   * contended transaction pays the quadruple on every distinct-cell first
   * read — the dominant log-build cost of the stm-contended shapes. The
   * pair loads are now plain field reads between the two SEQ acquires.
   * Soundness: every writer brackets its VALUE/VERSION releases with SEQ
   * releases (odd in flight, even after; see {@link #publishReleases}), and
   * the reader's closing {@code SEQ.getAcquire} that observes the unchanged
   * even value synchronizes-with the writer's closing release, so every
   * write before that release — including the plain field writes of the
   * published pair — happens-before the reader's plain loads. An unchanged
   * even bracket still proves no commit was in flight or completed inside
   * the window, exactly as before (See Note [Snapshot Version Stability /
   * ABA]); a torn or lagging plain load can only be observed together with
   * a changed/odd bracket and retries. The bounded
   * {@link #SNAPSHOT_OPTIMISTIC_TRIPLES} prefix and the {@code commitLock}
   * fallback (acquire pair under the lock, unchanged) are identical, and
   * {@link #snapshotSeam} keeps its acquire quadruple (test-seam timing).
   * Generality is shape-only (any optimistic first read on any workload) —
   * no workload identity anywhere (INV-QUAL-006). INV-RTS-004: ordering
   * gains no new mode; the bracket acquire/release pairing is unchanged.
   */

  /*
   * Note [W291 Single-TVar Fused Commit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The dedicated 1-TVar commit ({@code StmTxn.finishInline1Locked}) used
   * to publish through {@link #publishWriteFused}, which calls
   * {@link #publishReleases}: two nested calls plus a census parameter the
   * single-write caller always passes as {@code bitCount(writeMask) == 1}.
   * On GraalVM the nested chain resisted inlining in the contended loop
   * (the 12.7x -> 15.8x stm-contended regression). The fused single entry
   * below carries the release sequence inline (the identical SEQ-bracketed
   * payload-before-version stores), reads the watcher census once strictly
   * after the releases, and allocates the drain list (presized 1) only when
   * this cell actually drains watchers — the cold drain and traced-note
   * arms reuse the same outlines as {@link #publishWriteFused}. Requires:
   * caller holds {@link #commitLock}; {@code version == expectedVersion}
   * (validated under that same lock). Returns the deferred list or null.
   * Generality is log-cardinality only (exactly one distinct TVar) — no
   * workload identity anywhere (INV-QUAL-006).
   */

  /**
   * W291: fused single-write publication for the dedicated 1-TVar commit
   * (see Note [W291 Single-TVar Fused Commit]). Same contract as {@link
   * #publishWriteFused} with the census presize folded to the single write.
   */
  List<Watch> publishWriteFusedSingle(long expectedVersion, Object newValue, List<Watch> deferred) {
    // Identical SEQ-bracketed releases as publishReleases, inlined so the
    // GraalVM contended loop sees one call for the whole publication.
    long sq = seq + 1L;
    SEQ.setRelease(this, sq);
    seq = sq;
    VALUE.setRelease(this, newValue);
    VERSION.setRelease(this, expectedVersion + 1);
    sq++;
    SEQ.setRelease(this, sq);
    seq = sq;
    if (watcherCount == 0) {
      if (trace != StmTxn.NO_TRACE) {
        noteTracedWriteLocked();
      }
      return deferred;
    }
    if (deferred == null) {
      deferred = new ArrayList<>(1);
    }
    drainWatchersLocked(deferred);
    return deferred;
  }

  /**
   * B3: the SEQ-bracketed release stores of every publication, shared by
   * {@link #publishWriteLocked}, {@link #publishWriteFused}, and (W284-s5a)
   * the single-capability lanes {@link #applyWriteSingleCap} /
   * {@link #publishWriteSingleCap}. Tiny leaf (inlines everywhere);
   * payload-before-version order per ADR 0013 L1.
   */
  private void publishReleases(long expectedVersion, Object newValue) {
    // Seqlock bracket (See Note [Snapshot Version Stability / ABA]): odd
    // while the VALUE/VERSION releases below are in flight, even after.
    long sq = seq + 1L;
    SEQ.setRelease(this, sq);
    seq = sq;
    VALUE.setRelease(this, newValue);
    VERSION.setRelease(this, expectedVersion + 1);
    sq++;
    SEQ.setRelease(this, sq);
    seq = sq;
  }

  /**
   * B3 cold outline of the traced-note arm shared by {@link
   * #publishWriteLocked} and {@link #publishWriteFused}: the exact
   * pre-outline {@code RtsLock} section for traced cells with no watchers.
   * Runs only for traced transactions (production {@code NO_TRACE} cells
   * never reach here).
   */
  private void noteTracedWriteLocked() {
    synchronized (RtsLock.LOCK) {
      note("stm-write");
    }
  }

  /**
   * B3 cold outline of the watcher-drain arm shared by {@link
   * #publishWriteLocked} and {@link #publishWriteFused}: the exact
   * pre-outline {@code RtsLock} section (trace note, queue drain into the
   * caller-owned list, census zeroing). Runs only when a committed TVar
   * actually drains watchers.
   */
  private static IllegalStateException refusePublishWithoutDrainList() {
    return new IllegalStateException(
        "REFUSED: publishWriteLocked with live watchers requires a deferred drain list");
  }

  private void drainWatchersLocked(List<Watch> deferred) {
    if (deferred == null) {
      throw refusePublishWithoutDrainList();
    }
    synchronized (RtsLock.LOCK) {
      note("stm-write");
      while (!watchers.isEmpty()) {
        deferred.add(watchers.pollFirst());
      }
      watcherCount = 0;
    }
  }

  /**
   * Register a retry watch under {@link #commitLock}. Sets {@code blockedOn}
   * and mutates the watcher queue under {@link RtsLock#LOCK} (Decision 3 / H11).
   */
  public void watch(Fiber f, WaitEdge edge) {
    synchronized (RtsLock.LOCK) {
      link(f, edge, edge, null);
    }
  }

  /**
   * Register one member watch of a grouped multi-TVar retry park (D-028).
   * The per-TVar edge keeps its own resource, but every registration of the
   * park exposes the SAME protocol token ({@code canonical}, the first edge)
   * on {@code f.waitToken}; the linked {@link Watch} captures both the
   * canonical token and the shared group state.
   */
  void watchGrouped(Fiber f, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
    synchronized (RtsLock.LOCK) {
      watchGroupedUnderLock(f, edge, canonical, group);
    }
  }

  /*
   * Note [B4 Dead Snapshot Loads]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three {@code commitLock}-fallback snapshot paths ({@link
   * #snapshotUnderCommitLock}, the {@link #appendSnapshotInto} fallback,
   * {@link #appendSnapshotIntoSmallLocked}) ran the optimistic
   * VALUE/VERSION/VALUE acquire triple even though the closing re-read can
   * never differ: {@link #applyWriteLocked} mutates value and version only
   * while holding this TVar's {@code commitLock}, and the fallback holds it
   * across all three reads. The closing acquire was dead besides (its value
   * never reached the snapshot or the slot), so the fallbacks run a pair.
   * The optimistic prefix is not a fallback: without the lock a concurrent
   * commit CAN interleave, so it runs the SEQ/VALUE/VERSION/SEQ
   * quadruple (See Note [Snapshot Version Stability / ABA]) and its bound
   * stays. JMM pairing is
   * unchanged (acquire reads only, same publication), and the outcome set is
   * unchanged (INV-RTS-004). Generality is shape-only (any fallback snapshot
   * on any workload) — no workload, account, or benchmark identity anywhere
   * on this path (INV-QUAL-006). Zero new flags.
   */

  /*
   * Note [B4 Under-Lock Watch Registration]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every production park path in {@link StmTxn} registers its watches
   * inside a {@link RtsLock#LOCK} section while holding the ordered commit
   * locks, so the reentrant monitor re-entry paid per watch by {@link
   * #watchGrouped} is dead: {@link #watchGroupedUnderLock} runs the
   * identical {@code link} with the identical queue/census/edge/pin
   * discipline while the caller holds the guard. Callers MUST hold {@link
   * RtsLock#LOCK}; stray callers (tests, direct producers) keep {@link
   * #watchGrouped}. See Note [B4 Under-Lock Group Endpoints] in {@link
   * StmRetryGroup} for the claim/cancel half. Same lock hierarchy, same
   * JMM pairing, same outcome set (INV-RTS-004). Generality is shape-only
   * (any grouped park on any workload) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006). Zero new
   * flags.
   */

  /**
   * B4: {@link #watchGrouped} core for callers already holding {@link
   * RtsLock#LOCK} (every {@link StmTxn} park section). Same link, same
   * queue/census/edge/pin discipline, no monitor re-entry.
   */
  void watchGroupedUnderLock(Fiber f, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
    link(f, edge, canonical, group);
  }

  /** Append one trace event unless this cell runs over {@link StmTxn#NO_TRACE}. */
  private void note(String event) {
    if (trace != StmTxn.NO_TRACE) {
      trace.add(event);
    }
  }

  /** Link one watch; caller holds {@link RtsLock#LOCK}. */
  private void link(Fiber f, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
    watchers.addLast(new Watch(f, edge, canonical, group));
    // W29F: census stays in step with the queue under the same lock, so the
    // lock-free applyWriteLocked read agrees with the guarded queue.
    watcherCount++;
    f.blockedOn = this;
    f.waitToken = canonical;
    if (f.state == FiberState.RUNNING) {
      f.state = FiberState.BLOCKED;
    }
    note("stm-retry");
    // Same dequeue-under-lock path as MVar.parkLocked (O2T-2).
    if (f.scheduler != null) {
      f.scheduler.block(f);
    }
  }

  public boolean cancelWatch(Fiber f, long token) {
    synchronized (RtsLock.LOCK) {
      return cancelWatchLocked(f, token);
    }
  }

  /*
   * Note [W291 Zero-Alloc Retry Cleanup]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Retry cleanup ({@code StmTxn.clearWatchesOnWake}) already holds
   * {@link RtsLock#LOCK}, yet every watch re-entered the monitor through
   * {@link #cancelWatch} — a reentrant enter/exit plus a call layer per
   * watch on the wake/cancel hot path. The core below runs the identical
   * head-fast-path removal, census step, and edge settlement with the
   * guard already held; {@link #cancelWatch} is now exactly its
   * synchronized shell, so the public contract (at most one removal,
   * stale/double cancels report {@code false}, census never underflows)
   * is unchanged. No allocation either way (the general arm's iterator is
   * over the live queue only on a non-head match, as before).
   * Generality is shape-only (any retry cleanup on any workload) — no
   * workload identity anywhere (INV-QUAL-006).
   */

  /**
   * W291: {@link #cancelWatch} core for callers already holding {@link
   * RtsLock#LOCK} (the sole watcher-queue guard). Same removal, census,
   * settlement, and return contract, with no monitor re-entry.
   */
  boolean cancelWatchLocked(Fiber f, long token) {
      // B3: head fast path. Parks register in slot order and cleanup visits
      // in the same order, so a TVar holding one watch (the common retry
      // shape) always matches at the head: poll it with no Iterator
      // allocation. The removal, census step, edge settlement, and return
      // contract are exactly the general path's (see Note [Single-Queue
      // Retry Wait Edges]: no parallel list remains to prune).
      Watch head = watchers.peekFirst();
      if (head != null && head.fiber == f && head.edge.cancelToken == token) {
        watchers.pollFirst();
        // W29F: keep the lock-free census in step with the guarded queue.
        watcherCount--;
        if (head.edge.tryCancel()) {
          note("stm-cancel-watch");
        }
        // Do not clear blockedOn here (Addition B.2); owner applyWake or
        // cancelWatches (async cancel) owns that write.
        return true;
      }
      for (var it = watchers.iterator(); it.hasNext(); ) {
        Watch w = it.next();
        if (w.fiber == f && w.edge.cancelToken == token) {
          it.remove();
          // W29F: keep the lock-free census in step with the guarded queue.
          watcherCount--;
          if (w.edge.tryCancel()) {
            note("stm-cancel-watch");
          }
          // Do not clear blockedOn here (Addition B.2); owner applyWake or
          // cancelWatches (async cancel) owns that write.
          return true;
        }
      }
    return false;
  }

  /**
   * Live BLOCKED edges only (Goal 0012). Derived from the single watcher
   * queue in registration order (see Note [Single-Queue Retry Wait Edges]):
   * identical content to the retired parallel list in every quiescent state.
   */
  public List<WaitEdge> waitEdges() {
    synchronized (RtsLock.LOCK) {
      List<WaitEdge> live = new ArrayList<>();
      for (Watch w : watchers) {
        if (w.edge.state() == WaitEdge.State.BLOCKED) {
          live.add(w.edge);
        }
      }
      return List.copyOf(live);
    }
  }

  static void wakeDeferred(List<Watch> deferred, List<String> trace) {
    List<MessageWakeup> pending = new ArrayList<>();
    collectRetryWakes(deferred, pending);
    postRetryWakes(pending, trace);
  }

  /**
   * Claim exactly-once wakes for drained retry watchers (D-028). Runs under
   * the caller's commit locks; takes only {@link RtsLock#LOCK} (the sole
   * group linearization guard). Collects at most one {@link MessageWakeup}
   * per retry group — posted later via {@link #postRetryWakes}, after the
   * commit locks are released. Never posts here.
   */
  static void collectRetryWakes(List<Watch> deferred, List<MessageWakeup> out) {
    collectRetryWakesSeam(deferred, out, null);
  }

  /** Exact claim boundary for bounded concurrency checks; production passes null. */
  static void collectRetryWakesSeam(
      List<Watch> deferred, List<MessageWakeup> out, Runnable afterSuccessfulClaim) {
    // Wave 29AS: indexed loop (zero Iterator allocation per committing
    // transaction with watchers); claim order and the commitLocks -> RtsLock
    // -> edge acquisition order are unchanged, and the loop never mutates
    // the drained list itself.
    //
    // P2 stm-contended-bank remediation: the two per-watch claim arms live
    // in the cold outlines below so this hot dispatcher stays under C2
    // FreqInlineSize (325 B). Behavior is identical, only the outline moved.
    for (int i = 0, n = deferred.size(); i < n; i++) {
      Watch w = deferred.get(i);
      if (w.group == null) {
        claimLegacyWatch(w, out, afterSuccessfulClaim);
      } else {
        claimGroupedWatch(w, out, afterSuccessfulClaim);
      }
    }
  }

  /**
   * Cold outline of the pre-group arm of {@link #collectRetryWakesSeam}:
   * legacy per-edge settle. Same RtsLock section, same claim boundary, same
   * post-section prune and wake post. Runs only for pre-group watches.
   */
  private static void claimLegacyWatch(
      Watch w, List<MessageWakeup> out, Runnable afterSuccessfulClaim) {
    // Pre-group producer: legacy per-edge settle.
    synchronized (RtsLock.LOCK) {
      if (!w.edge.tryAwake()) {
        return;
      }
      if (afterSuccessfulClaim != null) afterSuccessfulClaim.run();
      // Complete this generation before an owner can install a new retry.
      // Cleanup does not clear blockedOn (Addition B.2).
      StmTxn.clearWatchesOnWake(w.fiber);
    }
    Fiber f = w.fiber;
    // See Note [Single-Queue Retry Wait Edges]: the drained watch already
    // left the single queue at commit drain; the edge settles above and no
    // parallel list remains to prune.
    // Decision 5: token is the link-time edge, not a read of f.waitToken.
    out.add(new MessageWakeup(f, w.edge));
    // No foreign blockedOn clear.
  }

  /**
   * Cold outline of the grouped arm of {@link #collectRetryWakesSeam}: claim,
   * canonical settlement, and fiber watch cleanup share one section.
   * Otherwise owner cancel/retry could install a new generation between
   * claim and fiber-wide cleanup, and lose its fresh watches.
   * commitLocks -> RtsLock -> edge remains the acquisition order;
   * clearWatchesOnWake acquires no commit locks and never posts a wake.
   */
  private static void claimGroupedWatch(
      Watch w, List<MessageWakeup> out, Runnable afterSuccessfulClaim) {
    StmRetryGroup group = w.group;
    boolean won;
    synchronized (RtsLock.LOCK) {
      // B4: group core, no reentrant re-entry — this section already holds
      // RtsLock, the sole group linearization guard (See Note [B4 Under-Lock Group Endpoints]).
      won = group.tryClaimWakeUnderLock() && group.canonical().tryAwake();
      if (won) {
        if (afterSuccessfulClaim != null) afterSuccessfulClaim.run();
        StmTxn.clearWatchesOnWake(w.fiber);
      }
    }
    if (!won) {
      // Lost the group race, already cancelled, or the edge settled
      // first: settle this drained node without posting (see Note
      // [Single-Queue Retry Wait Edges]: no parallel list remains to prune).
      w.edge.tryCancel();
      return;
    }
    // The canonical AWAKE survives cleanup; settle this drained member.
    if (w.edge != group.canonical()) {
      w.edge.tryCancel();
    }
    // Captured canonical token — never a late Fiber.waitToken read.
    out.add(new MessageWakeup(w.fiber, group.canonical()));
    // No foreign blockedOn clear.
  }

  /*
   * Note [STM Retry Wake Promptness]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A retry wake is a scheduling hint, not an asynchronous delivery: the
   * authoritative signals remain the capability inbox queue and its
   * {@code inboxPending} volatile, drained at the next safe point. Posting
   * through the inbox raises the mounted (running) fiber's
   * {@code POLL_INBOX_BIT} summary bit, and generated backedges poll that
   * word once per iteration — so a committing fiber that wakes a retry
   * watcher on its own capability would preempt itself at the very next
   * backedge, every commit. Upstream {@code UnliftedTVar2} depends on the
   * non-preemptive reading: the forked increment fiber must run past the
   * {@code retry} threshold before the woken reader observes the value
   * (GHC wakes the reader without preempting the committer). The batch
   * post therefore clears only the inbox bit on each touched capability's
   * RUNNING mounted fiber (never the wake target, never the
   * delivering/queued/limit legs that async delivery rides): the wake
   * still drains at the next safe point, other posters re-raise the bit
   * under the same {@code RtsLock} section, and the committer yields at
   * its ordinary fuel/quantum boundary. Lock order unchanged
   * (INV-RTS-001/002/004): the clear runs inside the existing post-batch
   * {@code RtsLock} section; {@code pollFlags} is a hint word, so a racing
   * foreign {@code markInboxPending} store can only re-raise promptly.
   */

  /**
   * Post claimed retry wakes. Called AFTER the commit locks are released, so
   * owner wake delivery never runs under an object/commit lock.
   */
  static void postRetryWakes(List<MessageWakeup> pending, List<String> trace) {
    boolean tracing = StmTxn.isTracing(trace);
    // Slot 1 single-section batch post: the whole pending list publishes
    // under ONE RtsLock acquisition instead of one per wake (plus one per
    // traced wake). Order is unchanged (indexed loop, same append order),
    // the D-028 post-commit-lock discipline is unchanged (callers still
    // invoke this only after releasing the commit locks), and each wake
    // still lands on its own target's scheduler inbox via
    // postToOwnerLocked — the WE-3/D-015 per-message atomicity now spans
    // the batch, which can only make concurrent-migrate interleavings
    // rarer, never more surprising. Skips the lock entirely when there is
    // nothing to post.
    if (pending.isEmpty()) {
      return;
    }
    // Wave 29AS: indexed loop (zero Iterator allocation per woken commit);
    // wake order and the post-commit-lock posting discipline (D-028) are
    // unchanged, and the loop never mutates the pending list itself.
    synchronized (RtsLock.LOCK) {
      for (int i = 0, n = pending.size(); i < n; i++) {
        MessageWakeup m = pending.get(i);
        if (tracing) {
          trace.add("stm-wake");
        }
        if (m.target().scheduler != null) {
          m.target().scheduler.postToOwnerLocked(m.target(), m);
        }
      }
      // See Note [STM Retry Wake Promptness]: defer only the promptness
      // hint for these retry wakes; the queued wakes drain at the next
      // safe point regardless.
      for (int i = 0, n = pending.size(); i < n; i++) {
        Fiber target = pending.get(i).target();
        Scheduler s = target.scheduler;
        if (s == null || target.capId < 0 || target.capId >= s.caps.size()) {
          continue;
        }
        Fiber mounted = s.caps.get(target.capId).mountedFiber;
        if (mounted != null && mounted != target && mounted.state == FiberState.RUNNING) {
          mounted.pollFlags &= ~Fiber.POLL_INBOX_BIT;
        }
      }
    }
  }

  public static final class Snapshot {
    public final long version;
    public final Object value;

    public Snapshot(long version, Object value) {
      this.version = version;
      this.value = value;
    }
  }

  static final class Watch {
    final Fiber fiber;
    final WaitEdge edge;
    /**
     * D-028: canonical protocol token of the retry park (the watch's own edge
     * for pre-group watches).
     */
    final WaitEdge canonical;
    /** D-028: shared claim state of the retry park (null for pre-group watches). */
    final StmRetryGroup group;

    Watch(Fiber fiber, WaitEdge edge) {
      this(fiber, edge, edge, null);
    }

    Watch(Fiber fiber, WaitEdge edge, WaitEdge canonical, StmRetryGroup group) {
      this.fiber = fiber;
      this.edge = edge;
      this.canonical = canonical == null ? edge : canonical;
      this.group = group;
    }
  }
}
