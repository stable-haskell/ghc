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
 *
 * <p>Small-transaction fast path (Wave 7, widened to 8 by Wave 40): root
 * and nested transactions touching at most 8 distinct TVars keep their logs
 * in inline slots ({@code t0..t7}, insertion order) with zero {@code
 * IdentityHashMap} or {@code ArrayList} allocation — no read/write maps, no
 * read-order list, no lock map/list, and no wake-up collection unless a
 * committed TVar actually drains watchers. The 9th distinct TVar spills into
 * lazily allocated overflow maps; every accessor transparently covers inline
 * slots plus overflow, so {@code orElse} / {@code catchStm} merge, retry
 * registration, and validation observe the identical merged set as before.
 *
 * <p>W17-4: parentless inline-only transactions take single-scan
 * {@link #read}/{@link #write} fast paths (one {@code indexOf} scan, no
 * parent walk, no re-scan — transactions touching at most 2 read TVars
 * and at most 1 written TVar stay on this path end to end), {@link
 * #validate} skips the union-set/lock-order allocation for roots, and
 * one reusable resettable root per fiber ({@link #acquire}, stashed by
 * {@link #finish} into {@link Fiber#stmTxnCache}) removes the per-commit
 * transaction object.
 *
 * <p>Wave 40 (WO-P9): transactions with at most 8 distinct TVars keep
 * their whole log in the widened inline slots and validate ({@link
 * #validateReads}), commit ({@link #finishInner}), and retry-park ({@link
 * #parkRetry}) with zero {@code IdentityHashMap}/{@code ArrayList}/{@code
 * TVar.Snapshot} allocation end to end — a single ordered lock acquisition
 * covers the authoritative version validation and the write application
 * together (the two loops stay separate so a late validation failure can
 * never observe an early write: atomicity is preserved exactly). Only the
 * 9th distinct TVar spills to the overflow maps, and only those larger logs
 * keep the general union-set/lock-order paths.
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

  /**
   * Inline capacity: transactions touching at most this many TVars never
   * allocate maps. Wave 40 (WO-P9): widened from 4 to 8, so every {@code
   * <= 8}-TVar transaction keeps its full log in the inline slots (plus the
   * primitive version/value pairs) with zero {@code IdentityHashMap}, zero
   * {@code ArrayList}, and zero {@code TVar.Snapshot} allocation end to end
   * (read, write, validation, commit, retry-park); only the 9th distinct
   * TVar spills to the lazily allocated overflow maps.
   */
  private static final int INLINE_CAP = 8;

  /**
   * Wave 29AS abort sentinel for {@link #applyWritesTracedLocked}: returned
   * by identity when a traced write fails its version check. The sentinel is
   * a dedicated empty list, never a live wake list (live lists are either
   * {@code null} or heap-allocated {@code ArrayList}s), so the identity
   * comparison in {@code finishInline} cannot confuse an empty success with
   * an abort.
   */
  private static final List<TVar.Watch> TRACED_ABORTED = List.of();

  /**
   * Wave 29W kill switch: {@code -Dghcjvm.w29w.disable=true} restores every
   * pre-29W path (full scrub on acquire, fenced version re-reads) for exact
   * A/B comparison. Production enables the fast paths below.
   */
  static final boolean W29W_DISABLE = Boolean.getBoolean("ghcjvm.w29w.disable");

  private final StmTxn parent;
  /**
   * Trace list. Mutable (W17-4): pooled root transactions are reset and
   * reused across {@code atomically} runs with different traces, so the
   * trace is installed by {@link #reset}. The transaction itself is
   * fiber-private, so no synchronization is needed.
   */
  private List<String> trace;
  // Inline log: distinct TVars in insertion order with their first-read
  // snapshots. Slot i carries a pending write (w0..w3) exactly when bit i of
  // writeMask is set. Slots are append-only and hold distinct TVars by ==, so
  // slot order doubles as the historical readOrder for retry registration.
  private TVar t0;
  private TVar t1;
  private TVar t2;
  private TVar t3;
  private TVar t4;
  private TVar t5;
  private TVar t6;
  private TVar t7;
  private TVar.Snapshot s0;
  private TVar.Snapshot s1;
  private TVar.Snapshot s2;
  private TVar.Snapshot s3;
  private TVar.Snapshot s4;
  private TVar.Snapshot s5;
  private TVar.Snapshot s6;
  private TVar.Snapshot s7;
  /**
   * W29F primitive inline snapshot payloads. The inline fast path stores the
   * (version, value) pair directly here and leaves {@code s0..s3} null, so a
   * 1–4 TVar transaction commits with zero {@code TVar.Snapshot} allocation.
   * {@code s0..s3} materialize lazily in {@link #snapAt} only for white-box /
   * GC-trace / overflow-merge readers; every hot reader ({@link #read} hits,
   * validation, commit) uses the primitives directly. {@link #appendSlot}
   * (slow path) fills both representations so the two never disagree.
   */
  private long sv0;
  private long sv1;
  private long sv2;
  private long sv3;
  private long sv4;
  private long sv5;
  private long sv6;
  private long sv7;
  private Object sr0;
  private Object sr1;
  private Object sr2;
  private Object sr3;
  private Object sr4;
  private Object sr5;
  private Object sr6;
  private Object sr7;
  private Object w0;
  private Object w1;
  private Object w2;
  private Object w3;
  private Object w4;
  private Object w5;
  private Object w6;
  private Object w7;
  private int writeMask;
  private int inlineSize;
  // Spillover for the 9th+ distinct TVar; all null while the log fits inline.
  // overflowOrder preserves insertion order behind the inline slots, and every
  // written TVar always has a read entry (inline slot or overflowReads), so the
  // read sequence (inline slots then overflowOrder) is the full merged set.
  private Map<TVar, TVar.Snapshot> overflowReads;
  private Map<TVar, Object> overflowWrites;
  private List<TVar> overflowOrder;
  /**
   * Wave 29AK reusable flat-sort scratch for overflow commits (see {@link
   * #finishInner}). Lazily allocated on the first overflow commit of this
   * pooled root, then reused across commits: the old per-commit {@code new
   * TVar[8]} paid one TLAB array per overflow transaction. Fiber-private
   * (roots are pooled per fiber; nested children never touch the flat path —
   * every flat branch is gated on {@code parent == null}), single-threaded
   * like the log itself, so no synchronization is needed. Slots are cleared
   * on every exit (commit, overflow fallback, or throw) so a pooled
   * transaction never retains TVar references (INV-HEAP-002). Wave 40
   * (WO-P9): with the inline log widened to 8, overflow implies 9+ distinct
   * TVars, so this scratch is a safety net past {@link #lockOrderFlat}
   * capacity; the {@code <= 8} paths never allocate it.
   */
  private TVar[] flatScratch;
  private boolean retryRequested;
  /** Inconsistent nested observations condemn this transaction and its ancestors. */
  private boolean condemned;
  /**
   * Wave 29W: true while the pooled root is known-clean (scrubbed by {@link
   * #scrubForPool} at {@link #finish} and untouched since). {@link #acquire}
   * then installs only the trace and clears the flag instead of re-running
   * the full prefix scrub over already-null slots. Set only by {@link
   * #scrubForPool}; cleared by {@link #acquire} (hand-out) and {@link #reset}
   * (full scrub). Fiber-private while pooled or in use; the flag crosses
   * only the pool hand-off, where the owning fiber is single-threaded, so no
   * synchronization is needed. A retained (unscrubbed) pooled root always
   * observes {@code false} here and takes the full {@link #reset} path, so
   * toggling the white-box retention seam can never reuse a dirty log.
   */
  private boolean pooledClean;
  /**
   * Wave 33I: true when acquired on a mounted single-capability fiber with
   * {@code trace == NO_TRACE} while {@link
   * RtsSwitchPoints#isSingleCarrierCapability()} held (see Note
   * [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths] in {@link
   * RtsSwitchPoints}). Every fast-path read/commit re-checks {@code
   * isSingleCarrierCapability()} (constant-folded to zero instructions while
   * valid; safepoint-invalidated before any 2nd capability, bound thread, or
   * foreign upcall enters RTS, and false on any thread but the registered
   * carrier), and direct Java tests with {@code fiber == null ||
   * fiber.mountedCap == null} always keep {@code false} and stay on the full
   * locked path.
   */
  private boolean singleCapMounted;
  /**
   * Wave 29BD: cached flat-log predicate, exactly {@code parent == null
   * && overflowReads == null && overflowWrites == null}. The hot
   * {@link #read}/{@link #write} fast paths test this single field instead
   * of re-evaluating the triple. Maintenance: set to {@code parent == null}
   * at construction, {@link #reset}, and {@link #scrubForPool} (all three
   * null the overflow maps); cleared to {@code false} wherever an overflow
   * map is allocated ({@link #recordRead}, {@link #putWrite}). Every other
   * mutation of the log goes through those two methods, so a stale
   * {@code true} is impossible and {@code false} always takes the (correct)
   * general path.
   */
  private boolean flatFast;
  private static final AtomicLong NEXT_TOKEN = new AtomicLong(1L);

  public StmTxn(List<String> trace) {
    this(null, trace);
  }

  private StmTxn(StmTxn parent, List<String> trace) {
    this.parent = parent;
    this.trace = trace;
    this.flatFast = (parent == null);
  }

  public StmTxn beginOrElse() {
    return new StmTxn(this, trace);
  }

  /**
   * W17-4 per-fiber transaction pool. Returns the fiber's cached reusable
   * root transaction when present (reset for {@code trace}), else a new
   * one. Roots are stashed by {@link #finish} on terminal
   * committed/aborted outcomes; nested ({@code orElse}/{@code catchStm})
   * children stay heap-allocated. Fiber-private: no sharing, no locks,
   * survives capability migration.
   */
  public static StmTxn acquire(Fiber fiber, List<String> trace) {
    boolean singleCap = fiber != null && fiber.mountedCap != null
        && trace == NO_TRACE && RtsSwitchPoints.isSingleCarrierCapability();
    StmTxn t = fiber.stmTxnCache;
    if (t != null) {
      fiber.stmTxnCache = null;
      if (!W29W_DISABLE && t.pooledClean) {
        // Wave 29W: finish() already scrubbed every live slot (the pool
        // retains zero TVar references either way), so install only the new
        // trace. The flag clears here: the handed-out transaction is about
        // to be dirtied, and only finish()'s scrub may set it again.
        t.trace = trace;
        t.pooledClean = false;
      } else {
        t.reset(trace);
      }
      t.singleCapMounted = singleCap;
      return t;
    }
    StmTxn fresh = new StmTxn(trace);
    fresh.singleCapMounted = singleCap;
    return fresh;
  }

  /**
   * W21-3 white-box log retention gate: when true, a finished root keeps
   * its log in the fiber pool until the next {@link #acquire} so white-box
   * tests can inspect post-commit/abort snapshots; when false (production),
   * {@link #finish} scrubs immediately so pooled transactions retain zero
   * TVar references. Test-only seam; production never sets this.
   */
  private static volatile boolean retainLogForInspection = false;

  /** W21-3 test seam: enable/disable post-finish log retention. */
  static void setRetainLogForInspection(boolean retain) {
    retainLogForInspection = retain;
  }

  /** W21-3 test seam: current retention flag. */
  static boolean retainLogForInspection() {
    return retainLogForInspection;
  }

  /**
   * Wave 29AK test seam: true when the reusable overflow flat scratch
   * currently retains a {@link TVar} reference. Production commits clear the
   * scratch on every exit, so a pooled transaction observes {@code false}
   * here after {@link #finish}; a {@code true} observation proves a pooled
   * retention leak (INV-HEAP-002).
   */
  boolean flatScratchRetainedForTest() {
    if (flatScratch == null) {
      return false;
    }
    for (TVar tv : flatScratch) {
      if (tv != null) {
        return true;
      }
    }
    return false;
  }

  /**
   * Reset this transaction to an empty root log over {@code trace}
   * (W17-4 pooling). The parent chain is untouched: only parentless roots
   * are ever pooled.
   *
   * <p>W21-3 prefix-only scrub: only slots {@code [0, inlineSize)} actually
   * used by the transaction are cleared (1–2 TVar transactions touch 1–2
   * slots, not all 15 inline/overflow fields), plus the overflow maps only
   * when non-null. Write slots are cleared only when their {@link
   * #writeMask} bit is set.
   *
   * <p>See Note [W42 Capability Inline Budget] in {@link MVar}: the
   * rarely-touched upper slots ({@code 2..7}, only 3+-TVar transactions)
   * and the overflow scratch clear live out of line in {@link
   * #resetUpperSlots} / {@link #clearFlatScratch}, so the common 1–2 TVar
   * reset stays under C2 {@code FreqInlineSize} (325 B). Field order and
   * nulling are identical to the pre-outline sequence (INV-HEAP-002: the
   * pooled root retains zero guest references either way); fiber-private,
   * no locks either way.
   */
  private void reset(List<String> trace) {
    this.trace = trace;
    // Wave 29W: a reset transaction is handed straight out and dirtied, so
    // only finish()'s pool scrub may re-arm pooledClean.
    this.pooledClean = false;
    int n = inlineSize;
    int wm = writeMask;
    // Prefix-only scrub of the slots actually used (fall-through clears
    // exactly 0..n-1; write slots only when the mask bit is set). Reference
    // snapshot payloads (sr) are always cleared so pooled transactions retain
    // zero guest references (INV-HEAP-002); versions (sv) are primitives.
    // See Note [W42 Capability Inline Budget]: slots 2..7 are cold.
    resetUpperSlots(n, wm);
    if (n > 1) {
      t1 = null;
      s1 = null;
      sr1 = null;
      if ((wm & 2) != 0) {
        w1 = null;
      }
    }
    if (n > 0) {
      t0 = null;
      s0 = null;
      sr0 = null;
      if ((wm & 1) != 0) {
        w0 = null;
      }
    }
    writeMask = 0;
    inlineSize = 0;
    overflowReads = null;
    overflowWrites = null;
    overflowOrder = null;
    // Wave 29BD: overflows nulled and pooled roots are parentless.
    flatFast = (parent == null);
    clearFlatScratch();
    retryRequested = false;
    condemned = false;
  }

  /**
   * See Note [W42 Capability Inline Budget] in {@link MVar}.
   *
   * <p>Cold upper-slot arm of {@link #reset}: clears inline slots
   * {@code 2..7} exactly as the pre-outline cascade (same order, same
   * write-mask gating). Runs only for 3+-TVar transactions; fiber-private,
   * no locks.
   */
  private void resetUpperSlots(int n, int wm) {
    if (n > 7) {
      t7 = null;
      s7 = null;
      sr7 = null;
      if ((wm & 128) != 0) {
        w7 = null;
      }
    }
    if (n > 6) {
      t6 = null;
      s6 = null;
      sr6 = null;
      if ((wm & 64) != 0) {
        w6 = null;
      }
    }
    if (n > 5) {
      t5 = null;
      s5 = null;
      sr5 = null;
      if ((wm & 32) != 0) {
        w5 = null;
      }
    }
    if (n > 4) {
      t4 = null;
      s4 = null;
      sr4 = null;
      if ((wm & 16) != 0) {
        w4 = null;
      }
    }
    if (n > 3) {
      t3 = null;
      s3 = null;
      sr3 = null;
      if ((wm & 8) != 0) {
        w3 = null;
      }
    }
    if (n > 2) {
      t2 = null;
      s2 = null;
      sr2 = null;
      if ((wm & 4) != 0) {
        w2 = null;
      }
    }
  }

  /**
   * See Note [W42 Capability Inline Budget] in {@link MVar}.
   *
   * <p>Cold scratch arm of {@link #reset}: nulls the reusable overflow flat
   * scratch exactly as the pre-outline loop. Fiber-private, no locks.
   */
  private void clearFlatScratch() {
    if (flatScratch != null) {
      for (int i = 0; i < flatScratch.length; i++) {
        flatScratch[i] = null;
      }
    }
  }

  /**
   * W21-3: immediate prefix scrub of the live log (production path of
   * {@link #finish} when retention is disabled). Clears exactly the slots
   * in use so the pooled transaction retains zero TVar references.
   */
  private void scrubForPool() {
    // Wave 29W: arming pooledClean here is exact — every live slot is nulled
    // below, so the pooled root retains zero guest references either way.
    this.pooledClean = true;
    int n = inlineSize;
    int wm = writeMask;
    if (n > 7) {
      t7 = null;
      s7 = null;
      sr7 = null;
      if ((wm & 128) != 0) {
        w7 = null;
      }
    }
    if (n > 6) {
      t6 = null;
      s6 = null;
      sr6 = null;
      if ((wm & 64) != 0) {
        w6 = null;
      }
    }
    if (n > 5) {
      t5 = null;
      s5 = null;
      sr5 = null;
      if ((wm & 32) != 0) {
        w5 = null;
      }
    }
    if (n > 4) {
      t4 = null;
      s4 = null;
      sr4 = null;
      if ((wm & 16) != 0) {
        w4 = null;
      }
    }
    if (n > 3) {
      t3 = null;
      s3 = null;
      sr3 = null;
      if ((wm & 8) != 0) {
        w3 = null;
      }
    }
    if (n > 2) {
      t2 = null;
      s2 = null;
      sr2 = null;
      if ((wm & 4) != 0) {
        w2 = null;
      }
    }
    if (n > 1) {
      t1 = null;
      s1 = null;
      sr1 = null;
      if ((wm & 2) != 0) {
        w1 = null;
      }
    }
    if (n > 0) {
      t0 = null;
      s0 = null;
      sr0 = null;
      if ((wm & 1) != 0) {
        w0 = null;
      }
    }
    writeMask = 0;
    inlineSize = 0;
    overflowReads = null;
    overflowWrites = null;
    overflowOrder = null;
    // Wave 29BD: overflows nulled; stashed roots are parentless (see finish).
    flatFast = (parent == null);
    if (flatScratch != null) {
      for (int i = 0; i < flatScratch.length; i++) {
        flatScratch[i] = null;
      }
    }
    retryRequested = false;
    condemned = false;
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
    IdentityHashMap<TVar, TVar.Snapshot> copy = new IdentityHashMap<>(readCount());
    for (int i = 0; i < inlineSize; i++) {
      copy.put(keyAt(i), snapAt(i));
    }
    if (overflowReads != null) {
      copy.putAll(overflowReads);
    }
    return copy;
  }

  public Map<TVar, Object> writesSnapshot() {
    IdentityHashMap<TVar, Object> copy = new IdentityHashMap<>(writeCount());
    for (int i = 0; i < inlineSize; i++) {
      if ((writeMask & (1 << i)) != 0) {
        copy.put(keyAt(i), writeAt(i));
      }
    }
    if (overflowWrites != null) {
      copy.putAll(overflowWrites);
    }
    return copy;
  }

  public Object read(TVar tv) {
    // W17-4 small-transaction fast path (the common 1-2 TVar root): the
    // whole log is inline and parentless, so one indexOf scan decides
    // hit/write/miss with no parent walk and no re-scan. Transactions
    // touching at most 2 read TVars and at most 1 written TVar (and every
    // hit at any inline size) allocate nothing here.
    //
    // Wave 29AS: the parent-walk/merge slow path lives in {@link #readSlow}
    // so this hot entry stays small enough to inline into the
    // atomically-loop caller (under HotSpot's FreqInlineSize); behavior is
    // identical, only the outline moved. Wave 29BD: the flat-log
    // predicate is cached in {@link #flatFast} (same condition).
    if (flatFast) {
      int i = indexOf(tv);
      if (i >= 0) {
        note("stm-read");
        return (writeMask & (1 << i)) != 0 ? writeAt(i) : snapValAt(i);
      }
      if (inlineSize < INLINE_CAP) {
        // W29F / W33I: zero-allocation snapshot straight into the primitive slots.
        int j = inlineSize;
        if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
          tv.appendSnapshotIntoSingleCap(this);
        } else {
          tv.appendSnapshotInto(this);
        }
        note("stm-read");
        return snapValAt(j);
      }
    }
    return readSlow(tv);
  }

  /**
   * Wave 29AS outlined slow path of {@link #read}: parent-walk hit/merge and
   * the general log readers. Runs only when the inline parentless fast path
   * above did not decide (nested transaction, overflow log, or a full inline
   * log missing the TVar). Moved verbatim out of {@code read} so the hot
   * entry stays small; opacity, {@code orElse} merge, retry registration,
   * and {@code check} invariants are unchanged.
   */
  private Object readSlow(TVar tv) {
    if (!hasRead(tv)) {
      StmTxn owner = findEntryOwner(tv);
      if (owner == null) {
        recordRead(tv, tv.snapshot());
      } else {
        recordRead(tv, owner.snapshotOf(tv));
        if (owner.hasWrite(tv)) {
          putWrite(tv, owner.writeOf(tv));
        }
      }
    }
    if (hasWrite(tv)) {
      note("stm-read");
      return writeOf(tv);
    }
    note("stm-read");
    return snapshotOf(tv).value;
  }

  // --------------------------------------------------- inline log accessors

  /** Inline slot index of {@code tv} by reference identity, or -1. */
  private int indexOf(TVar tv) {
    if (inlineSize > 0 && t0 == tv) {
      return 0;
    }
    if (inlineSize > 1 && t1 == tv) {
      return 1;
    }
    if (inlineSize > 2 && t2 == tv) {
      return 2;
    }
    if (inlineSize > 3 && t3 == tv) {
      return 3;
    }
    if (inlineSize > 4 && t4 == tv) {
      return 4;
    }
    if (inlineSize > 5 && t5 == tv) {
      return 5;
    }
    if (inlineSize > 6 && t6 == tv) {
      return 6;
    }
    if (inlineSize > 7 && t7 == tv) {
      return 7;
    }
    return -1;
  }

  private TVar keyAt(int i) {
    switch (i) {
      case 0:
        return t0;
      case 1:
        return t1;
      case 2:
        return t2;
      case 3:
        return t3;
      case 4:
        return t4;
      case 5:
        return t5;
      case 6:
        return t6;
      default:
        return t7;
    }
  }

  /**
   * W29F: lazily materializing snapshot object view of slot {@code i}. Hot
   * readers never call this (they use {@link #snapVerAt} / {@link #snapValAt});
   * only white-box / GC-trace / overflow-merge readers do, where one
   * object per slot is the pre-W29F shape exactly.
   */
  private TVar.Snapshot snapAt(int i) {
    switch (i) {
      case 0:
        if (s0 == null) {
          s0 = new TVar.Snapshot(sv0, sr0);
        }
        return s0;
      case 1:
        if (s1 == null) {
          s1 = new TVar.Snapshot(sv1, sr1);
        }
        return s1;
      case 2:
        if (s2 == null) {
          s2 = new TVar.Snapshot(sv2, sr2);
        }
        return s2;
      case 3:
        if (s3 == null) {
          s3 = new TVar.Snapshot(sv3, sr3);
        }
        return s3;
      case 4:
        if (s4 == null) {
          s4 = new TVar.Snapshot(sv4, sr4);
        }
        return s4;
      case 5:
        if (s5 == null) {
          s5 = new TVar.Snapshot(sv5, sr5);
        }
        return s5;
      case 6:
        if (s6 == null) {
          s6 = new TVar.Snapshot(sv6, sr6);
        }
        return s6;
      default:
        if (s7 == null) {
          s7 = new TVar.Snapshot(sv7, sr7);
        }
        return s7;
    }
  }

  /** W29F: primitive snapshot version of slot {@code i} (never allocates). */
  private long snapVerAt(int i) {
    switch (i) {
      case 0:
        return sv0;
      case 1:
        return sv1;
      case 2:
        return sv2;
      case 3:
        return sv3;
      case 4:
        return sv4;
      case 5:
        return sv5;
      case 6:
        return sv6;
      default:
        return sv7;
    }
  }

  /** W29F: primitive snapshot value of slot {@code i} (never allocates). */
  private Object snapValAt(int i) {
    switch (i) {
      case 0:
        return sr0;
      case 1:
        return sr1;
      case 2:
        return sr2;
      case 3:
        return sr3;
      case 4:
        return sr4;
      case 5:
        return sr5;
      case 6:
        return sr6;
      default:
        return sr7;
    }
  }

  /**
   * W29F: snapshot version for {@code tv} without materializing any {@link
   * TVar.Snapshot}. Falls back to a live version read only when the TVar has
   * no read entry (commit paths call this only for written TVars, which
   * always have one — same shape as the old {@code snapshotOf} null-guard).
   */
  private long snapshotVersionOf(TVar tv) {
    switch (indexOf(tv)) {
      case 0:
        return sv0;
      case 1:
        return sv1;
      case 2:
        return sv2;
      case 3:
        return sv3;
      case 4:
        return sv4;
      case 5:
        return sv5;
      case 6:
        return sv6;
      case 7:
        return sv7;
      default:
        TVar.Snapshot s = overflowReads == null ? null : overflowReads.get(tv);
        return s == null ? tv.version() : s.version;
    }
  }

  private Object writeAt(int i) {
    switch (i) {
      case 0:
        return w0;
      case 1:
        return w1;
      case 2:
        return w2;
      case 3:
        return w3;
      case 4:
        return w4;
      case 5:
        return w5;
      case 6:
        return w6;
      default:
        return w7;
    }
  }

  private boolean hasRead(TVar tv) {
    return indexOf(tv) >= 0 || (overflowReads != null && overflowReads.containsKey(tv));
  }

  private boolean hasWrite(TVar tv) {
    int i = indexOf(tv);
    if (i >= 0) {
      return (writeMask & (1 << i)) != 0;
    }
    return overflowWrites != null && overflowWrites.containsKey(tv);
  }

  /** Any log entry (read or write) for {@code tv} in this transaction. */
  private boolean hasEntry(TVar tv) {
    return hasRead(tv) || hasWrite(tv);
  }

  private TVar.Snapshot snapshotOf(TVar tv) {
    // W29F: inline slots materialize through snapAt (one object per slot,
    // shared with any child that inherits it — the pre-W29F identity shape).
    // Hot readers use snapValAt/snapVerAt/snapshotVersionOf instead and never
    // come here.
    int i = indexOf(tv);
    if (i >= 0) {
      return snapAt(i);
    }
    return overflowReads == null ? null : overflowReads.get(tv);
  }

  private Object writeOf(TVar tv) {
    switch (indexOf(tv)) {
      case 0:
        return w0;
      case 1:
        return w1;
      case 2:
        return w2;
      case 3:
        return w3;
      case 4:
        return w4;
      case 5:
        return w5;
      case 6:
        return w6;
      case 7:
        return w7;
      default:
        return overflowWrites == null ? null : overflowWrites.get(tv);
    }
  }

  /** Number of distinct TVars in the read set (== union: every write has a read entry). */
  private int readCount() {
    return inlineSize + (overflowReads == null ? 0 : overflowReads.size());
  }

  private int writeCount() {
    return Integer.bitCount(writeMask) + (overflowWrites == null ? 0 : overflowWrites.size());
  }

  /** Read-sequence key: inline slots in insertion order, then overflow insertion order. */
  private TVar readKeyAt(int i) {
    if (i < inlineSize) {
      return keyAt(i);
    }
    return overflowOrder.get(i - inlineSize);
  }

  private void appendSlot(TVar tv, TVar.Snapshot snap) {
    // W29F: the slow path fills both representations so the primitive slots
    // and the object slots never disagree.
    switch (inlineSize) {
      case 0:
        t0 = tv;
        s0 = snap;
        sv0 = snap.version;
        sr0 = snap.value;
        break;
      case 1:
        t1 = tv;
        s1 = snap;
        sv1 = snap.version;
        sr1 = snap.value;
        break;
      case 2:
        t2 = tv;
        s2 = snap;
        sv2 = snap.version;
        sr2 = snap.value;
        break;
      case 3:
        t3 = tv;
        s3 = snap;
        sv3 = snap.version;
        sr3 = snap.value;
        break;
      case 4:
        t4 = tv;
        s4 = snap;
        sv4 = snap.version;
        sr4 = snap.value;
        break;
      case 5:
        t5 = tv;
        s5 = snap;
        sv5 = snap.version;
        sr5 = snap.value;
        break;
      case 6:
        t6 = tv;
        s6 = snap;
        sv6 = snap.version;
        sr6 = snap.value;
        break;
      default:
        t7 = tv;
        s7 = snap;
        sv7 = snap.version;
        sr7 = snap.value;
        break;
    }
    inlineSize++;
  }

  /**
   * W29F: append {@code tv} with a primitive (version, value) pair, leaving
   * the object slot null. Called by {@link TVar#appendSnapshotInto} after its
   * zero-allocation snapshot triple. Caller guarantees {@code inlineSize <
   * 8}.
   */
  void appendSlotFast(TVar tv, long version, Object value) {
    switch (inlineSize) {
      case 0:
        t0 = tv;
        sv0 = version;
        sr0 = value;
        break;
      case 1:
        t1 = tv;
        sv1 = version;
        sr1 = value;
        break;
      case 2:
        t2 = tv;
        sv2 = version;
        sr2 = value;
        break;
      case 3:
        t3 = tv;
        sv3 = version;
        sr3 = value;
        break;
      case 4:
        t4 = tv;
        sv4 = version;
        sr4 = value;
        break;
      case 5:
        t5 = tv;
        sv5 = version;
        sr5 = value;
        break;
      case 6:
        t6 = tv;
        sv6 = version;
        sr6 = value;
        break;
      default:
        t7 = tv;
        sv7 = version;
        sr7 = value;
        break;
    }
    inlineSize++;
  }

  private void putWrite(TVar tv, Object value) {
    switch (indexOf(tv)) {
      case 0:
        w0 = value;
        writeMask |= 1;
        return;
      case 1:
        w1 = value;
        writeMask |= 2;
        return;
      case 2:
        w2 = value;
        writeMask |= 4;
        return;
      case 3:
        w3 = value;
        writeMask |= 8;
        return;
      case 4:
        w4 = value;
        writeMask |= 16;
        return;
      case 5:
        w5 = value;
        writeMask |= 32;
        return;
      case 6:
        w6 = value;
        writeMask |= 64;
        return;
      case 7:
        w7 = value;
        writeMask |= 128;
        return;
      default:
        if (overflowWrites == null) {
          overflowWrites = new IdentityHashMap<>();
          // Wave 29BD: overflow allocated, flat predicate no longer holds.
          flatFast = false;
        }
        overflowWrites.put(tv, value);
        return;
    }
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
    if (hasRead(tv)) {
      return;
    }
    if (inlineSize < INLINE_CAP) {
      appendSlot(tv, snap);
      return;
    }
    if (overflowReads == null) {
      overflowReads = new IdentityHashMap<>();
      overflowOrder = new ArrayList<>();
      // Wave 29BD: overflow allocated, flat predicate no longer holds.
      flatFast = false;
    }
    overflowReads.put(tv, snap);
    overflowOrder.add(tv);
  }

  public void write(TVar tv, Object value) {
    // W17-4 small-transaction fast path: one scan, no parent walk, no
    // re-scan. A miss with a free inline slot appends and sets the write
    // bit directly; the 9th distinct TVar falls through to the general
    // overflow path. Wave 29BD: the flat-log predicate is cached in
    // {@link #flatFast} (same condition).
    if (flatFast) {
      int i = indexOf(tv);
      if (i >= 0) {
        setWriteAt(i, value);
        return;
      }
      if (inlineSize < INLINE_CAP) {
        // W29F / W33I: zero-allocation snapshot straight into the primitive slots.
        int j = inlineSize;
        if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
          tv.appendSnapshotIntoSingleCap(this);
        } else {
          tv.appendSnapshotInto(this);
        }
        setWriteAt(j, value);
        return;
      }
    }
    if (!hasRead(tv)) {
      StmTxn owner = findEntryOwner(tv);
      recordRead(tv, owner == null ? tv.snapshot() : owner.snapshotOf(tv));
    }
    putWrite(tv, value);
  }

  /** Set inline write slot {@code i} (caller found {@code i} via {@link #indexOf}). */
  private void setWriteAt(int i, Object value) {
    switch (i) {
      case 0 -> {
        w0 = value;
        writeMask |= 1;
      }
      case 1 -> {
        w1 = value;
        writeMask |= 2;
      }
      case 2 -> {
        w2 = value;
        writeMask |= 4;
      }
      case 3 -> {
        w3 = value;
        writeMask |= 8;
      }
      case 4 -> {
        w4 = value;
        writeMask |= 16;
      }
      case 5 -> {
        w5 = value;
        writeMask |= 32;
      }
      case 6 -> {
        w6 = value;
        writeMask |= 64;
      }
      default -> {
        w7 = value;
        writeMask |= 128;
      }
    }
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
    for (int i = 0; i < child.inlineSize; i++) {
      if ((child.writeMask & (1 << i)) == 0) {
        continue;
      }
      TVar tv = child.keyAt(i);
      if (!child.hasRead(tv)) {
        condemned = true;
        return;
      }
      TVar.Snapshot expected = child.snapAt(i);
      StmTxn owner = findSnapshotOwner(tv);
      if (owner != null && !sameSnapshot(owner.snapshotOf(tv), expected)) {
        owner.condemned = true;
        condemned = true;
        return;
      }
      if (!hasRead(tv)) {
        recordRead(tv, expected);
      }
      putWrite(tv, child.writeAt(i));
    }
    if (child.overflowWrites != null) {
      for (int i = 0, m = child.overflowOrder.size(); i < m; i++) {
        TVar tv = child.overflowOrder.get(i);
        if (!child.overflowWrites.containsKey(tv)) {
          continue;
        }
        if (!child.hasRead(tv)) {
          condemned = true;
          return;
        }
        TVar.Snapshot expected = child.overflowReads.get(tv);
        StmTxn owner = findSnapshotOwner(tv);
        if (owner != null && !sameSnapshot(owner.snapshotOf(tv), expected)) {
          owner.condemned = true;
          condemned = true;
          return;
        }
        if (!hasRead(tv)) {
          recordRead(tv, expected);
        }
        putWrite(tv, child.overflowWrites.get(tv));
      }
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
      for (int i = 0; i < txn.inlineSize; i++) {
        set.put(txn.keyAt(i), Boolean.TRUE);
      }
      if (txn.overflowReads != null) {
        // Wave 40 (WO-P9): indexed walk — zero keySet iterator allocation.
        List<TVar> keys = txn.overflowOrder;
        for (int i = 0, n = keys.size(); i < n; i++) {
          set.put(keys.get(i), Boolean.TRUE);
        }
      }
    }
    List<TVar> order = new ArrayList<>(set.keySet());
    order.sort(Comparator.comparingLong(tv -> tv.lockOrderId));
    lockAll(order);
    try {
      for (StmTxn txn : chain) {
        if (!txn.readsValidLocked()) {
          return false;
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
    for (int i = 0; i < child.inlineSize; i++) {
      TVar tv = child.keyAt(i);
      TVar.Snapshot snap = child.snapAt(i);
      StmTxn owner = findSnapshotOwner(tv);
      if (owner != null && !sameSnapshot(owner.snapshotOf(tv), snap)) {
        return true;
      }
    }
    if (child.overflowReads != null) {
      // Wave 40 (WO-P9): indexed walk over the child's insertion-ordered
      // overflow keys — zero entrySet iterator allocation.
      for (int i = 0, m = child.overflowOrder.size(); i < m; i++) {
        TVar tv = child.overflowOrder.get(i);
        TVar.Snapshot snap = child.overflowReads.get(tv);
        StmTxn owner = findSnapshotOwner(tv);
        if (owner != null && !sameSnapshot(owner.snapshotOf(tv), snap)) {
          return true;
        }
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
    // W17-4: a parentless transaction validates its own reads directly —
    // chainReadsValid would build a one-element chain plus a union set and
    // a lock-order list for the identical check.
    if (parent == null) {
      return validateReads();
    }
    return chainReadsValid();
  }

  /** Read-set validation under the ordered commit locks (no condemned check). */
  boolean validateReads() {
    // W35B: optimistic pre-lock validation (see readsStalePlain); a stale
    // observation here implies the locked check would fail too.
    if (readsStalePlain()) {
      return false;
    }
    if (overflowReads == null) {
      // Wave 40 (WO-P9): the whole inline log (up to 8 slots) validates
      // under zero-alloc ordered inline locks (see lockInlineN) — no union
      // set, no lock-order list.
      int n = inlineSize;
      lockInlineN(n);
      try {
        return readsValidLocked();
      } finally {
        unlockInlineN(n);
      }
    }
    // Wave 40 (WO-P9): with the inline log widened to 8, an overflow log
    // always carries 9+ distinct TVars, so this flat-scratch branch is a
    // dead safety net (lockOrderFlat returns -1 past capacity and the
    // general path below runs). It stays gated on parentless roots:
    // nested children never touch the fiber-pooled flat path and always
    // validate over the general path. Same ordered commit locks, same
    // authoritative readsValidLocked check, same early-abort trace
    // discipline; the scratch is cleared on every exit so a pooled
    // transaction never retains TVar references (INV-HEAP-002).
    if (parent == null && readCount() <= FLAT_SORT_CAP) {
      TVar[] flat = flatScratch;
      if (flat == null) {
        flat = new TVar[FLAT_SORT_CAP];
        flatScratch = flat;
      }
      int n = lockOrderFlat(flat);
      if (n >= 0) {
        try {
          lockAll(flat, n);
          try {
            return readsValidLocked();
          } finally {
            unlockAll(flat, n);
          }
        } finally {
          for (int i = 0; i < n; i++) {
            flat[i] = null;
          }
        }
      }
      for (int i = 0; i < flat.length; i++) {
        flat[i] = null;
      }
    }
    List<TVar> locked = lockOrder();
    lockAll(locked);
    try {
      return readsValidLocked();
    } finally {
      unlockAll(locked);
    }
  }

  /**
   * W35B: lock-free staleness pre-check. True when a read snapshot already
   * disagrees with the live version. TVar versions increase monotonically
   * (every commit writes {@code expectedVersion + 1}, never reset), so a
   * stale observation here implies the under-lock validation would fail too:
   * aborting early only skips lock traffic, never a commit that could
   * succeed. Callers still validate under the commit locks afterward
   * (TOCTOU: a passing pre-check proves nothing).
   */
  private boolean readsStalePlain() {
    // Wave 40 (WO-P9): plain version reads throughout — on the optimistic
    // pre-lock path a stale plain read can only skip a doomed lock trip
    // (versions increase monotonically, so staleness implies the locked
    // check would fail too), never commit a stale transaction (the
    // authoritative check re-reads under the commit locks).
    for (int i = 0; i < inlineSize; i++) {
      if (keyAt(i).versionPlain() != snapVerAt(i)) {
        return true;
      }
    }
    if (overflowReads != null) {
      // Indexed walk over the insertion-ordered overflow keys: zero
      // entrySet/keySet iterator allocation on this lock-free scan.
      List<TVar> order = overflowOrder;
      for (int i = 0, n = order.size(); i < n; i++) {
        TVar tv = order.get(i);
        if (tv.versionPlain() != overflowReads.get(tv).version) {
          return true;
        }
      }
    }
    return false;
  }

  /** Caller holds the ordered commit locks. True when every read snapshot still matches. */
  private boolean readsValidLocked() {
    // W29F: primitive version compare — no Snapshot materialization.
    for (int i = 0; i < inlineSize; i++) {
      if (keyAt(i).version() != snapVerAt(i)) {
        return false;
      }
    }
    if (overflowReads != null) {
      // Wave 40 (WO-P9): indexed walk over the insertion-ordered overflow
      // keys — zero entrySet/keySet iterator allocation while holding the
      // commit locks.
      List<TVar> order = overflowOrder;
      for (int i = 0, n = order.size(); i < n; i++) {
        TVar tv = order.get(i);
        if (tv.version() != overflowReads.get(tv).version) {
          return false;
        }
      }
    }
    return true;
  }

  /**
   * Wave 40 (WO-P9): acquire the commit locks of inline slots {@code
   * [0, n)} in {@code lockOrderId} order with zero allocation. The minimum
   * unpicked slot is selected per round ({@code lockOrderId} values are
   * unique, so the order matches the old manual sorting networks exactly);
   * unlocking needs no order record — any release order is sound for
   * reentrant {@link TVar#commitLock}s, so {@link #unlockInlineN} releases
   * by reverse slot order. Partial acquisition is unwound on {@link
   * Throwable} so a failed acquire never leaks a held lock.
   */
  private void lockInlineN(int n) {
    int picked = 0;
    try {
      for (int k = 0; k < n; k++) {
        long best = Long.MAX_VALUE;
        int bi = -1;
        for (int i = 0; i < n; i++) {
          if ((picked & (1 << i)) != 0) {
            continue;
          }
          long id = keyAt(i).lockOrderId;
          if (id < best) {
            best = id;
            bi = i;
          }
        }
        keyAt(bi).commitLock.lock();
        picked |= (1 << bi);
      }
    } catch (Throwable t) {
      for (int i = 0; i < n; i++) {
        if ((picked & (1 << i)) != 0) {
          keyAt(i).commitLock.unlock();
        }
      }
      throw t;
    }
  }

  /** Release inline commit locks in reverse slot order (any order is sound). */
  private void unlockInlineN(int n) {
    for (int i = n - 1; i >= 0; i--) {
      keyAt(i).commitLock.unlock();
    }
  }

  /**
   * Acquire up to 4 commit locks in the given (already {@code lockOrderId}
   * sorted) order. Callers pass the sorted locals, so no {@code List}
   * allocation is needed. Partial acquisition is unwound on {@link Throwable}
   * so a failed acquire never leaks a held lock.
   */
  private static void lockInline(TVar a, TVar b, TVar c, TVar d, int n) {
    int locked = 0;
    try {
      if (n > 0) {
        a.commitLock.lock();
        locked = 1;
      }
      if (n > 1) {
        b.commitLock.lock();
        locked = 2;
      }
      if (n > 2) {
        c.commitLock.lock();
        locked = 3;
      }
      if (n > 3) {
        d.commitLock.lock();
        locked = 4;
      }
    } catch (Throwable t) {
      unlockInline(a, b, c, d, locked);
      throw t;
    }
  }

  /** Release inline commit locks in reverse acquisition order. */
  private static void unlockInline(TVar a, TVar b, TVar c, TVar d, int n) {
    if (n > 3) {
      d.commitLock.unlock();
    }
    if (n > 2) {
      c.commitLock.unlock();
    }
    if (n > 1) {
      b.commitLock.unlock();
    }
    if (n > 0) {
      a.commitLock.unlock();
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

  /**
   * W35B v2 (Gate-2): flat sort capacity for overflow transactions. The
   * array is a plain commit-local (see {@link #finishInner}); no
   * {@code ThreadLocal}, no sharing, no release protocol. Wave 40 (WO-P9):
   * with the inline log widened to 8, overflow implies 9+ distinct TVars,
   * so this capacity is a safety net past it; the {@code <= 8} paths never
   * reach the flat branches.
   */
  private static final int FLAT_SORT_CAP = 8;

  private static boolean containsRef(TVar[] out, int n, TVar tv) {
    for (int i = 0; i < n; i++) {
      if (out[i] == tv) {
        return true;
      }
    }
    return false;
  }

  /**
   * W35B: fill {@code out} with the union read set (inline slots in insertion
   * order, then overflow keys, deduped by {@code ==} — every write has a read
   * entry) and insertion-sort it by {@code lockOrderId}. Flat linear scan,
   * no map/set/list allocation. Returns the count, or -1 when more than
   * {@code out.length} distinct TVars are present (caller keeps the general
   * path; {@code out} may hold partial references — the caller nulls the
   * whole array on release).
   */
  private int lockOrderFlat(TVar[] out) {
    int n = 0;
    int cap = out.length;
    for (int i = 0; i < inlineSize; i++) {
      if (n >= cap) {
        return -1;
      }
      out[n++] = keyAt(i);
    }
    if (overflowReads != null) {
      // Wave 40 (WO-P9): indexed walk over the insertion-ordered overflow
      // keys — zero keySet iterator allocation while the caller holds (or is
      // about to acquire) the commit locks.
      List<TVar> order = overflowOrder;
      for (int k = 0, m = order.size(); k < m; k++) {
        TVar tv = order.get(k);
        if (containsRef(out, n, tv)) {
          continue;
        }
        if (n >= cap) {
          return -1;
        }
        out[n++] = tv;
      }
    }
    if (overflowWrites != null) {
      List<TVar> order = overflowOrder;
      for (int k = 0, m = order.size(); k < m; k++) {
        TVar tv = order.get(k);
        if (containsRef(out, n, tv)) {
          continue;
        }
        if (n >= cap) {
          return -1;
        }
        out[n++] = tv;
      }
    }
    for (int i = 1; i < n; i++) {
      TVar t = out[i];
      long id = t.lockOrderId;
      int j = i - 1;
      while (j >= 0 && out[j].lockOrderId > id) {
        out[j + 1] = out[j];
        j--;
      }
      out[j + 1] = t;
    }
    return n;
  }

  /** Array variant of {@link #lockAll(List)}: same order, same unwind. */
  private static void lockAll(TVar[] order, int n) {
    int locked = 0;
    try {
      for (; locked < n; locked++) {
        order[locked].commitLock.lock();
      }
    } catch (Throwable t) {
      for (int i = locked - 1; i >= 0; i--) {
        order[i].commitLock.unlock();
      }
      throw t;
    }
  }

  /** Array variant of {@link #unlockAll(List)}. */
  private static void unlockAll(TVar[] order, int n) {
    for (int i = n - 1; i >= 0; i--) {
      order[i].commitLock.unlock();
    }
  }

  /**
   * W35B v2 (Gate-2): commit over a flat pre-sorted TVar array (overflow
   * transactions): same ordered locking, optimistic revalidation, write
   * application (payload-before-version) and deferred-wake protocol as
   * {@link #commitUnderLocks}, without the union-set/lock-order
   * allocations. The array is the caller-owned reusable scratch (see {@link
   * #finishInner}): it never escapes this commit, and the caller clears it
   * on every exit, so no pooled retention outlives the commit (INV-HEAP-002).
   */
  private Outcome commitUnderLocksFlat(Fiber fiber, TVar[] order, int n) {
    // W35B v2 (Gate-2): optimistic pre-lock validation, gated on the
    // overflow log — overflow transactions hold 9+ TVars, so skipping
    // doomed multi-lock traffic is worth one scan. Inline commits never
    // reach this path (see finishInline) and never pay the double read.
    // order is a commit-local array: it never escapes (lock/unlock/validate
    // only read it), so no release protocol is needed.
    if (overflowReads != null && readsStalePlain()) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    List<TVar.Watch> deferred = null;
    lockAll(order, n);
    List<MessageWakeup> pending = null;
    try {
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.ABORTED;
      }
      for (int i = 0; i < n; i++) {
        TVar tv = order[i];
        if (!hasWrite(tv)) {
          continue;
        }
        if (deferred == null && tv.hasWatchers()) {
          deferred = new ArrayList<>(writeCount());
        }
        long expect = snapshotVersionOf(tv);
        if (!tv.applyWriteLocked(expect, writeOf(tv), deferred)) {
          note("stm-abort");
          return Outcome.ABORTED;
        }
      }
      note("stm-commit");
      if (deferred != null && !deferred.isEmpty()) {
        pending = collectWakes(deferred);
      }
    } finally {
      unlockAll(order, n);
    }
    // D-028: owner wake posts only after the commit locks are released.
    if (pending != null && !pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
    return Outcome.COMMITTED;
  }

  private boolean mergeReadsInternal(StmTxn child) {
    if (child.hasCondemnedAncestor()) {
      condemned = true;
      return false;
    }
    boolean consistent = true;
    for (int i = 0; i < child.inlineSize; i++) {
      TVar tv = child.keyAt(i);
      TVar.Snapshot snap = child.snapAt(i);
      StmTxn owner = findSnapshotOwner(tv);
      if (owner == null) {
        recordRead(tv, snap);
      } else if (!sameSnapshot(owner.snapshotOf(tv), snap)) {
        owner.condemned = true;
        condemned = true;
        consistent = false;
      }
    }
    if (child.overflowReads != null) {
      // Wave 40 (WO-P9): indexed walk over the child's insertion-ordered
      // overflow keys — zero entrySet iterator allocation.
      for (int i = 0, m = child.overflowOrder.size(); i < m; i++) {
        TVar tv = child.overflowOrder.get(i);
        TVar.Snapshot snap = child.overflowReads.get(tv);
        StmTxn owner = findSnapshotOwner(tv);
        if (owner == null) {
          recordRead(tv, snap);
        } else if (!sameSnapshot(owner.snapshotOf(tv), snap)) {
          owner.condemned = true;
          condemned = true;
          consistent = false;
        }
      }
    }
    return consistent;
  }

  private StmTxn findSnapshotOwner(TVar tv) {
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      if (txn.hasRead(tv)) {
        return txn;
      }
    }
    return null;
  }

  private StmTxn findEntryOwner(TVar tv) {
    for (StmTxn txn = this; txn != null; txn = txn.parent) {
      if (txn.hasEntry(tv)) {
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
    Outcome out = finishInner(fiber, asRetry);
    // W17-4 pool: a parentless root is dropped by every caller on
    // COMMITTED/ABORTED (Stm.atomically loops with a fresh transaction,
    // AtomicallyFrame re-enters or parks under a fresh one), so stash it
    // for acquire(). W21-3: when white-box retention is disabled
    // (production), scrub immediately so the pooled transaction retains
    // zero TVar references; when enabled, the log is scrubbed lazily by
    // acquire() so post-finish reads observe exactly what the pre-pool code
    // left behind. RETRY/CONFLICT stay uncached (cold paths).
    if (fiber != null && parent == null && (out == Outcome.COMMITTED || out == Outcome.ABORTED)) {
      if (!retainLogForInspection) {
        scrubForPool();
      }
      fiber.stmTxnCache = this;
    }
    return out;
  }

  private Outcome finishInner(Fiber fiber, boolean asRetry) {
    // Wave 29Y: parentless roots (the whole production commit shape) check
    // only their own flag. The ancestor walk is exactly one iteration then
    // (parent == null terminates it), so the direct read is identical with
    // no call and no walk; nested transactions keep the exact walk below.
    // A root's own flag still condemns it (orElse/catchStm merges set the
    // outer root's flag directly), so semantics are unchanged.
    if (parent == null ? condemned : hasCondemnedAncestor()) {
      note("stm-abort");
      return asRetry || retryRequested ? Outcome.CONFLICT : Outcome.ABORTED;
    }
    if (asRetry || retryRequested) {
      return parkRetry(fiber);
    }
    if (overflowReads == null && overflowWrites == null) {
      return finishInline(fiber);
    }
    // Wave 40 (WO-P9): with the inline log widened to 8, an overflow log
    // always carries 9+ distinct TVars, so this flat-scratch branch is a
    // dead safety net (lockOrderFlat returns -1 past capacity and the
    // general path below runs). The W35B ThreadLocal sort scratch is gone:
    // on virtual-thread carriers ThreadLocal.get() hashes into a
    // per-virtual-thread map and defeats escape analysis. The scratch
    // travels with this pooled root (never shared across fibers, never
    // re-entered mid-commit) and is cleared on every exit, so pooled
    // retention stays empty (INV-HEAP-002); larger transactions keep the
    // exact general path. Gated on parentless roots: nested children never
    // touch the fiber-pooled flat path.
    if (parent == null) {
      TVar[] flat = flatScratch;
      if (flat == null) {
        flat = new TVar[FLAT_SORT_CAP];
        flatScratch = flat;
      }
      int n = lockOrderFlat(flat);
      if (n >= 0) {
        try {
          return commitUnderLocksFlat(fiber, flat, n);
        } finally {
          for (int i = 0; i < n; i++) {
            flat[i] = null;
          }
        }
      }
      // Over 8 distinct TVars: lockOrderFlat may hold partial references, so
      // scrub the whole scratch before the general path (same release the old
      // commit-local array had by construction).
      for (int i = 0; i < flat.length; i++) {
        flat[i] = null;
      }
    }
    List<TVar> locked = lockOrder();
    // W29F: the deferred list is allocated lazily inside commitUnderLocks
    // only when a committed TVar actually has watchers to drain.
    return commitUnderLocks(fiber, locked, null);
  }

  /**
   * Commit path for transactions that fit the inline log (at most 8 distinct
   * TVars). Locks at most 8 TVars in {@code lockOrderId} order with
   * zero-alloc inline locks — no {@code IdentityHashMap}, no {@code
   * ArrayList} for the lock set — and, since W29F, no deferred-wake
   * collection at all unless a committed TVar actually has watchers to
   * drain; the wake collection only when the drain is non-empty.
   */
  private Outcome finishInline(Fiber fiber) {
    int n = inlineSize;
    if (singleCapMounted && trace == NO_TRACE && RtsSwitchPoints.isSingleCarrierCapability()) {
      return finishInlineSingleCap(n);
    }
    // W35B v2 (Gate-2): first-try 1-8 TVar commits (the whole
    // stm-contended-bank shape) go straight to the ordered commit locks
    // and validate authoritatively under them while no concurrent
    // invalidator can exist. W29Z-P3-T1 adds the contended-only
    // optimistic pre-lock scan below: on a second capability a doomed
    // inline commit otherwise pays the full ordered lockInline traffic
    // before the authoritative validation fails it. readsStalePlain is
    // lock-free (plain version reads, no allocation); versions only
    // increase on commit, so a stale observation implies the locked check
    // would fail too, while a fresh one proves nothing (TOCTOU:
    // readsValidLocked below stays authoritative). Single-capability
    // commits skip the scan exactly as before (the W35B success-path win
    // is preserved where a stale observation is impossible).
    if (!RtsSwitchPoints.isSingleCapability() && readsStalePlain()) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    // Wave 29AV: the whole stm-contended-bank shape (from/to) commits here:
    // deterministic two-lock order, zero array allocation, zero sort, direct
    // slot validation and write application (see finishInline2). Larger logs
    // keep the exact general path below. Traced 2-TVar commits ride the
    // general path (test/observed only): same validation, same write
    // application, same wake discipline, so the dedicated path stays
    // production-only and small.
    if (n == 2 && trace == NO_TRACE) {
      return finishInline2();
    }
    return finishInlineGeneral(n);
  }

  /**
   * Wave 29AX outlined 1/3/4-TVar (and traced 2-TVar) inline commit. The
   * exact pre-outline {@link #finishInline} general body: deterministic
   * {@code lockOrderId} sort over locals, ordered locks, authoritative
   * validation, direct slot writes, and D-028 deferred wakes. Kept out of
   * the hot dispatcher so {@link #finishInline} stays small enough to
   * inline into {@link #finishInner}. The {@code fiber} parameter of the
   * old body was unused and is dropped.
   */
  private Outcome finishInlineGeneral(int n) {
    // Wave 40 (WO-P9): the whole inline log (up to 8 slots) commits under
    // zero-alloc ordered inline locks (see lockInlineN) — no union set, no
    // lock-order list. Write application walks insertion order (keyAt):
    // order is irrelevant with all commit locks held.
    // W29F: no eager ArrayList — allocated below only when a committed TVar
    // actually has watchers to drain (checked under the commit locks that
    // exclude new insertions, so a null list provably meets an empty queue).
    List<TVar.Watch> deferred = null;
    List<MessageWakeup> pending = null;
    lockInlineN(n);
    try {
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.ABORTED;
      }
      if (trace == NO_TRACE) {
        // Wave 33I: all n commit locks are already held; iterate inline slots
        // 0..n-1 directly by writeMask instead of 3x indexOf scans per TVar.
        int wm = writeMask;
        for (int i = 0; i < n; i++) {
          if ((wm & (1 << i)) == 0) {
            continue;
          }
          TVar tv = keyAt(i);
          if (deferred == null && tv.hasWatchers()) {
            deferred = new ArrayList<>(Integer.bitCount(wm));
          }
          if (!tv.applyWriteLocked(snapVerAt(i), writeAt(i), deferred)) {
            return Outcome.ABORTED;
          }
        }
      } else {
        // Wave 29AS: traced write application is outlined (test/observed
        // transactions only) so the production NO_TRACE loop above keeps
        // this hot method small; the abort sentinel preserves the exact
        // pre-outline trace event below.
        deferred = applyWritesTracedLocked(n);
        if (deferred == TRACED_ABORTED) {
          note("stm-abort");
          return Outcome.ABORTED;
        }
      }
      note("stm-commit");
      if (deferred != null && !deferred.isEmpty()) {
        pending = collectWakes(deferred);
      }
    } finally {
      unlockInlineN(n);
    }
    // D-028: owner wake posts only after the commit locks are released.
    if (pending != null && !pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
    return Outcome.COMMITTED;
  }

  /**
   * Wave 29AV dedicated 2-TVar inline commit (the stm-contended-bank from/to
   * shape). Same contract as {@link #finishInline} restricted to {@code
   * inlineSize == 2} with an overflow-free log: deterministic {@code
   * lockOrderId} order over two ordered locals (zero {@code TVar[]} array,
   * zero sort), direct acquire reads for validation, insertion-order (t0,
   * t1) write application through {@link TVar#applyWriteLocked} (the same
   * payload-before-version release publication, the same lazily allocated
   * deferred wake list, the same version-failure abort), and the same D-028
   * post-commit-lock wake posting (INV-RTS-004). Production-only
   * ({@code NO_TRACE}): traced 2-TVar commits ride {@link #finishInlineGeneral}
   * exactly as the general path does. Called only after the
   * single-capability and optimistic-staleness gates in {@link
   * #finishInline}, which are preserved.
   */
  private Outcome finishInline2() {
    TVar first = t0;
    TVar second = t1;
    if (t1.lockOrderId < t0.lockOrderId) {
      first = t1;
      second = t0;
    }
    // Wave 29AX: shared ordered two-lock shell (same partial-acquire unwind
    // as the hand-rolled sequence it replaces); the validated body lives in
    // finishInline2Locked so this entry stays small enough to inline.
    lockInline(first, second, null, null, 2);
    List<MessageWakeup> pending;
    try {
      pending = finishInline2Locked();
    } finally {
      unlockInline(first, second, null, null, 2);
    }
    if (pending == LOCKED_ABORTED) {
      return Outcome.ABORTED;
    }
    // D-028: owner wake posts only after the commit locks are released.
    if (pending != null && !pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
    return Outcome.COMMITTED;
  }

  /**
   * Wave 29AX abort sentinel for {@link #finishInline2Locked}: a dedicated
   * empty list by identity (never a live pending list, which is either
   * {@code null} or a heap-allocated {@code ArrayList}), so the lock shell
   * above distinguishes abort from commit-without-wakes.
   */
  private static final List<MessageWakeup> LOCKED_ABORTED = List.of();

  /**
   * Wave 29AX locked body of {@link #finishInline2}. Caller holds both
   * commit locks in {@code lockOrderId} order. Production-only ({@code
   * NO_TRACE}, enforced by {@link #finishInline}): direct slot validation
   * and write application, same version-failure abort, same lazily
   * allocated deferred wake list, same D-028 collect-under-locks via
   * {@link #collectWakes}. Returns the pending wakes (possibly {@code
   * null} when nothing drained), or {@link #LOCKED_ABORTED} by identity on
   * validation/write failure; never posts.
   */
  private List<MessageWakeup> finishInline2Locked() {
    if (t0.version() != sv0 || t1.version() != sv1) {
      note("stm-abort");
      return LOCKED_ABORTED;
    }
    List<TVar.Watch> deferred = null;
    int wm = writeMask;
    if ((wm & 1) != 0) {
      if (deferred == null && t0.hasWatchers()) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      if (!t0.applyWriteLocked(sv0, w0, deferred)) {
        return LOCKED_ABORTED;
      }
    }
    if ((wm & 2) != 0) {
      if (deferred == null && t1.hasWatchers()) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      if (!t1.applyWriteLocked(sv1, w1, deferred)) {
        return LOCKED_ABORTED;
      }
    }
    note("stm-commit");
    if (deferred != null && !deferred.isEmpty()) {
      return collectWakes(deferred);
    }
    return null;
  }

  /**
   * Wave 29AX cold outline shared by the inline commit paths: allocate the
   * pending wake list and claim the drained retry wakes. Called only when
   * a committed TVar actually drained watchers, and always under the
   * caller's commit locks (D-028), exactly as the pre-outline inline
   * sequences did. Never posts; the caller posts after unlock.
   */
  private static List<MessageWakeup> collectWakes(List<TVar.Watch> deferred) {
    List<MessageWakeup> pending = new ArrayList<>();
    TVar.collectRetryWakes(deferred, pending);
    return pending;
  }

  /**
   * Wave 29AS outlined traced-path write application for {@link
   * #finishInline} (test/observed transactions only; the production {@link
   * #NO_TRACE} path keeps its direct-slot loop inline). Applies every written
   * inline slot's payload under the already-held ordered commit locks,
   * allocating the deferred wake list lazily exactly as the pre-outline loop
   * did. Returns the deferred list (possibly {@code null} when no committed
   * TVar drained watchers) on success, or {@link #TRACED_ABORTED} by identity
   * when a version check failed. Caller holds the commit locks; lock ordering
   * ({@code lockOrderId}), payload-before-version publication, and D-028
   * deferred-wake discipline are unchanged.
   */
  private List<TVar.Watch> applyWritesTracedLocked(int n) {
    List<TVar.Watch> deferred = null;
    for (int i = 0; i < n; i++) {
      TVar tv = keyAt(i);
      if (!hasWrite(tv)) {
        continue;
      }
      // W29F: primitive version read — no Snapshot materialization.
      long expect = snapshotVersionOf(tv);
      if (deferred == null && tv.hasWatchers()) {
        deferred = new ArrayList<>(Integer.bitCount(writeMask));
      }
      if (!tv.applyWriteLocked(expect, writeOf(tv), deferred)) {
        return TRACED_ABORTED;
      }
    }
    return deferred;
  }

  /**
   * Wave 33I: lock-free single-capability inline commit for parentless
   * {@code <= 8}-TVar transactions over {@link #NO_TRACE}. Runs only when
   * {@code singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()}
   * holds (see Note [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths]
   * in {@link RtsSwitchPoints}: single registered carrier thread executing
   * Haskell/STM code; safepoint-invalidated before any 2nd capability, bound
   * thread, or foreign upcall enters RTS). Eliminates
   * per-TVar {@code commitLock} acquire/release, {@code lockOrderId} sorting,
   * and {@code indexOf} linear scans while preserving release-store publication
   * and D-028 post-commit watcher wakeups.
   */
  private Outcome finishInlineSingleCap(int n) {
    // Wave 29AX: the W29W kill-switch body lives in
    // finishInlineSingleCapLegacy (exact pre-outline protocol); the hot
    // entry keeps only the post-release census shape so it stays small
    // enough to inline into finishInline.
    if (W29W_DISABLE) {
      return finishInlineSingleCapLegacy(n);
    }
    if ((n > 0 && t0.versionPlain() != sv0)
        || (n > 1 && t1.versionPlain() != sv1)
        || (n > 2 && t2.versionPlain() != sv2)
        || (n > 3 && t3.versionPlain() != sv3)
        || (n > 4 && t4.versionPlain() != sv4)
        || (n > 5 && t5.versionPlain() != sv5)
        || (n > 6 && t6.versionPlain() != sv6)
        || (n > 7 && t7.versionPlain() != sv7)) {
      return Outcome.ABORTED;
    }
    int wm = writeMask;
    if (wm == 0) {
      return Outcome.COMMITTED;
    }
    // Wave 29W: single census per TVar, used only to size the cold drain
    // list. The watcher census is observed by TVar strictly AFTER
    // VERSION.setRelease (never pre-read here): a pre-release read could
    // miss a watcher registered by an off-carrier callback that invalidates
    // single-capability mid-commit, losing the wakeup. The hot no-watcher
    // path allocates nothing.
    //
    // Wave 29AX: the whole stm-contended-bank shape (2 TVars, both written)
    // applies inline; every other mask rides applySingleCapSlots (same
    // publication, same census, same abort) so this entry stays small
    // enough to inline into finishInline.
    if (n == 2 && wm == 3) {
      List<TVar.Watch> deferred = t0.applyWriteSingleCap(sv0, w0, null, 2);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
      deferred = t1.applyWriteSingleCap(sv1, w1, deferred, 2);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
      if (deferred != null && !deferred.isEmpty()) {
        postSingleCapWakes(deferred);
      }
      return Outcome.COMMITTED;
    }
    List<TVar.Watch> deferred = applySingleCapSlots(wm, Integer.bitCount(wm));
    if (deferred == TVar.COMMIT_ABORTED) {
      return Outcome.ABORTED;
    }
    if (deferred != null && !deferred.isEmpty()) {
      postSingleCapWakes(deferred);
    }
    return Outcome.COMMITTED;
  }

  /**
   * Wave 29AX cold wake-posting tail of {@link #finishInlineSingleCap}:
   * claim the drained watches and post the wakes. Runs only when a
   * committed TVar actually drained watchers.
   */
  private void postSingleCapWakes(List<TVar.Watch> deferred) {
    List<MessageWakeup> pending = collectWakes(deferred);
    if (!pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
  }

  /**
   * Wave 29AX outlined 1/3/4-TVar (and partially-written 2-TVar)
   * single-capability write application for {@link #finishInlineSingleCap}.
   * Same per-slot contract as the inline bank shape (release publication,
   * post-release census, {@link TVar#COMMIT_ABORTED} by identity on version
   * failure, lazily allocated deferred list), in slot order.
   */
  private List<TVar.Watch> applySingleCapSlots(int wm, int census) {
    List<TVar.Watch> deferred = null;
    if ((wm & 1) != 0) {
      deferred = t0.applyWriteSingleCap(sv0, w0, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 2) != 0) {
      deferred = t1.applyWriteSingleCap(sv1, w1, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 4) != 0) {
      deferred = t2.applyWriteSingleCap(sv2, w2, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 8) != 0) {
      deferred = t3.applyWriteSingleCap(sv3, w3, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 16) != 0) {
      deferred = t4.applyWriteSingleCap(sv4, w4, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 32) != 0) {
      deferred = t5.applyWriteSingleCap(sv5, w5, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 64) != 0) {
      deferred = t6.applyWriteSingleCap(sv6, w6, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 128) != 0) {
      deferred = t7.applyWriteSingleCap(sv7, w7, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    return deferred;
  }

  /**
   * Wave 29AX outlined W29W kill-switch body of {@link
   * #finishInlineSingleCap}: the exact pre-outline protocol (pre-release
   * {@code hasWatchers} probe sizing the drain list) for {@code
   * -Dghcjvm.w29w.disable=true} A/B comparison. Production never calls it.
   */
  private Outcome finishInlineSingleCapLegacy(int n) {
    if ((n > 0 && t0.versionPlain() != sv0)
        || (n > 1 && t1.versionPlain() != sv1)
        || (n > 2 && t2.versionPlain() != sv2)
        || (n > 3 && t3.versionPlain() != sv3)
        || (n > 4 && t4.versionPlain() != sv4)
        || (n > 5 && t5.versionPlain() != sv5)
        || (n > 6 && t6.versionPlain() != sv6)
        || (n > 7 && t7.versionPlain() != sv7)) {
      return Outcome.ABORTED;
    }
    int wm = writeMask;
    if (wm == 0) {
      return Outcome.COMMITTED;
    }
    int census = Integer.bitCount(wm);
    List<TVar.Watch> deferred = null;
    if ((wm & 1) != 0) {
      boolean watched = t0.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t0.applyWriteSingleCap(sv0, w0, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 2) != 0) {
      boolean watched = t1.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t1.applyWriteSingleCap(sv1, w1, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 4) != 0) {
      boolean watched = t2.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t2.applyWriteSingleCap(sv2, w2, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 8) != 0) {
      boolean watched = t3.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t3.applyWriteSingleCap(sv3, w3, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 16) != 0) {
      boolean watched = t4.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t4.applyWriteSingleCap(sv4, w4, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 32) != 0) {
      boolean watched = t5.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t5.applyWriteSingleCap(sv5, w5, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 64) != 0) {
      boolean watched = t6.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t6.applyWriteSingleCap(sv6, w6, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if ((wm & 128) != 0) {
      boolean watched = t7.hasWatchers();
      if (watched && deferred == null) {
        deferred = new ArrayList<>(Integer.bitCount(wm));
      }
      deferred = t7.applyWriteSingleCap(sv7, w7, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return Outcome.ABORTED;
      }
    }
    if (deferred != null && !deferred.isEmpty()) {
      List<MessageWakeup> pending = new ArrayList<>();
      TVar.collectRetryWakes(deferred, pending);
      if (!pending.isEmpty()) {
        TVar.postRetryWakes(pending, trace);
      }
    }
    return Outcome.COMMITTED;
  }

  private Outcome commitUnderLocks(Fiber fiber, List<TVar> locked, List<TVar.Watch> deferred) {
    // W35B v2 (Gate-2): optimistic version validation before locking, gated
    // on the overflow log (see readsStalePlain). The general path always
    // carries overflow, where skipping doomed multi-lock traffic is worth
    // one scan; inline commits never reach this path (see finishInline).
    if (overflowReads != null && readsStalePlain()) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    lockAll(locked);
    List<MessageWakeup> pending = null;
    try {
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.ABORTED;
      }
      // Wave 29AS: indexed loop (zero Iterator allocation on the general
      // >8-TVar path); element order and deferred discipline are unchanged.
      for (int i = 0, n = locked.size(); i < n; i++) {
        TVar tv = locked.get(i);
        if (!hasWrite(tv)) {
          continue;
        }
        // W29F: allocate the deferred list only when a committed TVar
        // actually has watchers to drain (checked under the commit locks
        // that exclude new insertions); primitive version read.
        if (deferred == null && tv.hasWatchers()) {
          deferred = new ArrayList<>(writeCount());
        }
        long expect = snapshotVersionOf(tv);
        if (!tv.applyWriteLocked(expect, writeOf(tv), deferred)) {
          note("stm-abort");
          return Outcome.ABORTED;
        }
      }
      note("stm-commit");
      if (deferred != null && !deferred.isEmpty()) {
        pending = collectWakes(deferred);
      }
    } finally {
      unlockAll(locked);
    }
    // D-028: owner wake posts only after the commit locks are released.
    if (pending != null && !pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
    return Outcome.COMMITTED;
  }

  private List<TVar> lockOrder() {
    IdentityHashMap<TVar, Boolean> set = new IdentityHashMap<>(readCount() + writeCount());
    for (int i = 0; i < inlineSize; i++) {
      set.put(keyAt(i), Boolean.TRUE);
    }
    if (overflowReads != null) {
      // Wave 40 (WO-P9): indexed walk over the insertion-ordered overflow
      // keys — zero keySet iterator allocation.
      List<TVar> order = overflowOrder;
      for (int i = 0, n = order.size(); i < n; i++) {
        set.put(order.get(i), Boolean.TRUE);
      }
    }
    if (overflowWrites != null) {
      List<TVar> order = overflowOrder;
      for (int i = 0, n = order.size(); i < n; i++) {
        set.put(order.get(i), Boolean.TRUE);
      }
    }
    List<TVar> order = new ArrayList<>(set.keySet());
    order.sort(Comparator.comparingLong(tv -> tv.lockOrderId));
    return order;
  }

  private Outcome parkRetry(Fiber fiber) {
    if (readCount() == 0) {
      // Boundary: empty-read-set retry — abort rather than park forever (M9).
      note("stm-retry");
      note("stm-abort");
      return Outcome.ABORTED;
    }
    if (overflowReads == null && overflowWrites == null) {
      return parkInline(fiber);
    }
    // Wave 40 (WO-P9): with the inline log widened to 8, an overflow log
    // always carries 9+ distinct TVars, so this flat-scratch branch is a
    // dead safety net (lockOrderFlat returns -1 past capacity and the
    // general path below runs). Gated on parentless roots: nested children
    // never touch the fiber-pooled flat path and always park over the
    // general path. The scratch is cleared on every exit (INV-HEAP-002).
    if (parent == null && readCount() <= FLAT_SORT_CAP) {
      TVar[] flat = flatScratch;
      if (flat == null) {
        flat = new TVar[FLAT_SORT_CAP];
        flatScratch = flat;
      }
      int n = lockOrderFlat(flat);
      if (n >= 0) {
        try {
          return parkUnderLocksFlat(fiber, flat, n);
        } finally {
          for (int i = 0; i < n; i++) {
            flat[i] = null;
          }
        }
      }
      for (int i = 0; i < flat.length; i++) {
        flat[i] = null;
      }
    }
    List<TVar> locked = lockOrder();
    return parkUnderLocks(fiber, locked);
  }

  /**
   * Retry-park path for transactions that fit the inline log. Locks the slots
   * in {@code lockOrderId} order with zero-alloc inline locks (see {@link
   * #lockInlineN}; no lock map/list), then registers every read TVar in slot
   * (insertion) order — the same merged read set and canonical-head identity
   * as the general path — without the transient edge list.
   */
  private Outcome parkInline(Fiber fiber) {
    // Wave 29AV: 2-TVar retry parks skip the general sort (see parkInline2);
    // larger inline logs keep the exact general path below.
    if (inlineSize == 2) {
      return parkInline2(fiber);
    }
    int n = inlineSize;
    lockInlineN(n);
    try {
      // H3: revalidate before watch registration (ST4-3 → CONFLICT, not M9).
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.CONFLICT;
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: DISTINCT per-TVar RESOURCE_TO_WAITER edges (correct
      // edge.resource each), but ONE canonical protocol token — the first
      // edge — shared by every registration of this retry.
      WaitEdge e0 = edgeFor(fiber, keyAt(0), token);
      StmRetryGroup group = new StmRetryGroup(fiber, e0);
      // D-028 cancel boundary: group link and watchlist appends happen
      // together under RtsLock while the ordered TVar commit locks are
      // held (commitLocks -> RtsLock -> edge; no reverse acquisition —
      // watchGrouped takes RtsLock reentrantly and no commit locks), so
      // both sides of the state machine observe the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < n; i++) {
          TVar tv = keyAt(i);
          WaitEdge e = i == 0 ? e0 : edgeFor(fiber, tv, token);
          tv.watchGrouped(fiber, e, e0, group);
          fiber.stmWatchTokens.add(new StmWatch(tv, token, e, group));
        }
        // Grouped-park identity: every link overwrites blockedOn, leaving the
        // last TVar, while the protocol token is the canonical first edge.
        // Pin the canonical (read head) TVar so blockedOn agrees with
        // waitToken and the accepted orElse park oracle; every TVar stays
        // watched and the authoritative wake identity remains waitToken plus
        // the stmWatchTokens roots. Non-empty read set is guaranteed by the
        // parkRetry empty-read abort above.
        fiber.blockedOn = keyAt(0);
      }
      return Outcome.RETRY;
    } finally {
      unlockInlineN(n);
    }
  }

  /**
   * Wave 29AV dedicated 2-TVar inline retry park (the stm-contended-bank
   * retry shape). Same contract as {@link #parkInline} restricted to {@code
   * inlineSize == 2}: deterministic {@code lockOrderId} lock order over two
   * ordered locals (zero lock map/list), the same H3 revalidation
   * (ST4-3 &rarr; CONFLICT, not M9), the same D-028 grouped park (distinct
   * per-TVar RESOURCE_TO_WAITER edges, ONE canonical protocol token — the
   * insertion-order head edge — shared by both registrations), the same
   * insertion-order watch registration, and the same canonical-head {@code
   * blockedOn} pin. Watch registration runs under the ordered TVar commit
   * locks plus {@link RtsLock#LOCK} exactly like the general path
   * (commitLocks -&gt; RtsLock -&gt; edge).
   */
  private Outcome parkInline2(Fiber fiber) {
    TVar first = t0;
    TVar second = t1;
    if (t1.lockOrderId < t0.lockOrderId) {
      first = t1;
      second = t0;
    }
    first.commitLock.lock();
    int locked = 1;
    try {
      second.commitLock.lock();
      locked = 2;
      // H3: revalidate before watch registration (ST4-3 &rarr; CONFLICT, not M9).
      if (t0.version() != sv0 || t1.version() != sv1) {
        note("stm-abort");
        return Outcome.CONFLICT;
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: DISTINCT per-TVar RESOURCE_TO_WAITER edges (correct
      // edge.resource each), but ONE canonical protocol token — the
      // insertion-order head edge — shared by both registrations of this retry.
      WaitEdge e0 = edgeFor(fiber, t0, token);
      WaitEdge e1 = edgeFor(fiber, t1, token);
      StmRetryGroup group = new StmRetryGroup(fiber, e0);
      // D-028 cancel boundary: group link and watchlist appends happen
      // together under RtsLock while the ordered TVar commit locks are
      // held (commitLocks -&gt; RtsLock -&gt; edge; no reverse acquisition —
      // watchGrouped takes RtsLock reentrantly and no commit locks), so
      // both sides of the state machine observe the same record set.
      synchronized (RtsLock.LOCK) {
        t0.watchGrouped(fiber, e0, e0, group);
        fiber.stmWatchTokens.add(new StmWatch(t0, token, e0, group));
        t1.watchGrouped(fiber, e1, e0, group);
        fiber.stmWatchTokens.add(new StmWatch(t1, token, e1, group));
        // Grouped-park identity: the canonical (read head) TVar is pinned
        // so blockedOn agrees with waitToken and the accepted orElse park
        // oracle; both TVars stay watched.
        fiber.blockedOn = t0;
      }
      return Outcome.RETRY;
    } finally {
      if (locked > 1) {
        second.commitLock.unlock();
      }
      first.commitLock.unlock();
    }
  }

  private static WaitEdge edgeFor(Fiber fiber, TVar tv, long token) {
    return new WaitEdge(
        WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, fiber, token);
  }

  /**
   * Wave 40 (WO-P9) flat retry-park for overflow-carrying transactions (9+
   * distinct TVars on the widened inline log; a safety net past {@link
   * #lockOrderFlat} capacity). Same contract as {@link #parkUnderLocks}: the
   * same ordered commit locks (over the caller-owned pre-sorted array, which
   * never escapes this commit and is cleared by the caller on every exit),
   * the same H3 revalidation (ST4-3 &rarr; CONFLICT, not M9), the same D-028
   * grouped park (distinct per-TVar RESOURCE_TO_WAITER edges, ONE canonical
   * protocol token, insertion-order registration, canonical-head {@code
   * blockedOn} pin), and the same lock nesting (commitLocks -&gt; RtsLock
   * -&gt; edge). Zero IdentityHashMap/ArrayList allocation on this path.
   */
  private Outcome parkUnderLocksFlat(Fiber fiber, TVar[] order, int n) {
    lockAll(order, n);
    try {
      // H3: revalidate before watch registration (ST4-3 → CONFLICT, not M9).
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.CONFLICT;
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: DISTINCT per-TVar RESOURCE_TO_WAITER edges (correct
      // edge.resource each), but ONE canonical protocol token — the first
      // edge — shared by every registration of this retry. Registration
      // walks the insertion-ordered read sequence (readKeyAt), exactly as
      // the listed path; only the lock shell rides the flat array.
      int total = readCount();
      WaitEdge canonical = edgeFor(fiber, readKeyAt(0), token);
      StmRetryGroup group = new StmRetryGroup(fiber, canonical);
      // D-028 cancel boundary: group link and watchlist appends happen
      // together under RtsLock while the ordered TVar commit locks are
      // held (commitLocks -> RtsLock -> edge; no reverse acquisition —
      // watchGrouped takes RtsLock reentrantly and no commit locks), so
      // both sides of the state machine observe the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < total; i++) {
          TVar tv = readKeyAt(i);
          WaitEdge e = i == 0 ? canonical : edgeFor(fiber, tv, token);
          tv.watchGrouped(fiber, e, canonical, group);
          fiber.stmWatchTokens.add(new StmWatch(tv, token, e, group));
        }
        // Grouped-park identity: every link overwrites blockedOn, leaving the
        // last TVar, while the protocol token is the canonical first edge.
        // Pin the canonical (read head) TVar so blockedOn agrees with
        // waitToken and the accepted orElse park oracle; every TVar stays
        // watched and the authoritative wake identity remains waitToken plus
        // the stmWatchTokens roots. Non-empty read set is guaranteed by the
        // parkRetry empty-read abort above.
        fiber.blockedOn = readKeyAt(0);
      }
      return Outcome.RETRY;
    } finally {
      unlockAll(order, n);
    }
  }

  private Outcome parkUnderLocks(Fiber fiber, List<TVar> locked) {
    lockAll(locked);
    try {
      // H3: revalidate before watch registration (ST4-3 → CONFLICT, not M9).
      if (!readsValidLocked()) {
        note("stm-abort");
        return Outcome.CONFLICT;
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: DISTINCT per-TVar RESOURCE_TO_WAITER edges (correct
      // edge.resource each), but ONE canonical protocol token — the first
      // edge — shared by every registration of this retry.
      //
      // <p>W35B: the canonical edge and group are created up front (pure
      // allocations, no locks); member edges are created at registration
      // time inside the RtsLock section. No transient per-park edge list:
      // the read sequence (insertion order, the merged set) is walked twice
      // over the same indices, so the resource set, order, and canonical
      // identity are identical to the listed path.
      int total = readCount();
      WaitEdge canonical = edgeFor(fiber, readKeyAt(0), token);
      StmRetryGroup group = new StmRetryGroup(fiber, canonical);
      // D-028 cancel boundary: group link and watchlist appends happen
      // together under RtsLock while the ordered TVar commit locks are
      // held (commitLocks -> RtsLock -> edge; no reverse acquisition —
      // watchGrouped takes RtsLock reentrantly and no commit locks), so
      // both sides of the state machine observe the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < total; i++) {
          TVar tv = readKeyAt(i);
          WaitEdge e = i == 0 ? canonical : edgeFor(fiber, tv, token);
          tv.watchGrouped(fiber, e, canonical, group);
          fiber.stmWatchTokens.add(new StmWatch(tv, token, e, group));
        }
        // Grouped-park identity: every link overwrites blockedOn, leaving the
        // last TVar, while the protocol token is the canonical first edge.
        // Pin the canonical (read head) TVar so blockedOn agrees with
        // waitToken and the accepted orElse park oracle; every TVar stays
        // watched and the authoritative wake identity remains waitToken plus
        // the stmWatchTokens roots. Non-empty read set is guaranteed by the
        // parkRetry empty-read abort above.
        fiber.blockedOn = readKeyAt(0);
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
    // RtsLock section (cancelWatch/group-edge calls nest reentrantly;
    // group locks stay leaf-level, preserving RtsLock->edge order), so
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
      // Wave 29AX: zero-alloc drain. The list is fiber-private and every
      // callee below touches only TVar queues / group / edge state, never
      // this list, so two indexed passes plus one clear observe exactly the
      // snapshot-then-clear order with no ArrayList copy and no Iterator.
      List<StmWatch> watches = fiber.stmWatchTokens;
      int n = watches.size();
      for (int i = 0; i < n; i++) {
        StmRetryGroup group = watches.get(i).group;
        if (group != null) {
          group.tryCancel();
        }
      }
      for (int i = 0; i < n; i++) {
        StmWatch w = watches.get(i);
        w.tvar.cancelWatch(fiber, w.token);
        StmRetryGroup group = w.group;
        if (group == null) {
          continue;
        }
        if (w.edge != group.canonical() || group.isCancelled()) {
          w.edge.tryCancel();
        }
      }
      watches.clear();
    }
  }

  public static final class StmWatch {
    public final TVar tvar;
    public final long token;
    /** D-028: this watch's own per-TVar edge (null for pre-group records). */
    public final WaitEdge edge;
    /** D-028: shared claim state of the retry park (null for pre-group watches). */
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
