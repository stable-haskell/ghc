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
  // W288: package-private so {@link TVar#appendSnapshotIntoIfRoom} gates on
  // the same capacity constant (same package; no API surface change).
  static final int INLINE_CAP = 8;

  /*
   * Note [B3 Shared Lock-Order Comparator]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The general (>8-TVar, nested-chain, lockOrder) union sorts below used
   * to build their {@code Comparator} per call ({@code
   * Comparator.comparingLong(tv -> tv.lockOrderId)} allocates a fresh
   * key-extractor plus wrapper object on every sort). The order itself is
   * fixed — ascending global {@code lockOrderId} — so one shared constant
   * serves every general sort with zero per-call allocation. Same order,
   * same locks, same validation/publication discipline (INV-RTS-004); the
   * flat 9..16-TVar envelope keeps its comparator-free insertion sort.
   */
  /** B3: shared lock-order comparator for the general union sorts (see Note above). */
  static final Comparator<TVar> LOCK_ORDER = Comparator.comparingLong(tv -> tv.lockOrderId);

  /**
   * Wave 29W fast paths (graduate, committed on): pooled acquire installs
   * only the new trace (finish() already scrubbed every live slot), and
   * single-cap commits use the post-release census shape below.
   */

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
  /**
   * Previous inline log size at the last pool hand-off (see Note [Pooled
   * Deferred-Head Scrub]). {@link #finish} nulls only the shrink tail
   * {@code [inlineSize, prevInlineSize)} and then records the just-finished
   * size here; {@link #reset} clears it to {@code 0} with the full scrub.
   * Plain int, fiber-private like the log itself.
   */
  private int prevInlineSize;
  // Spillover for the 9th+ distinct TVar; all null while the log fits inline.
  // overflowOrder preserves insertion order behind the inline slots, and every
  // written TVar always has a read entry (inline slot or overflowReads), so the
  // read sequence (inline slots then overflowOrder) is the full merged set.
  private Map<TVar, TVar.Snapshot> overflowReads;
  private Map<TVar, Object> overflowWrites;
  private List<TVar> overflowOrder;
  /**
   * Wave 29AK reusable flat-sort scratch for overflow commits (see {@link
   * #finishInner}, Note [Flat-16 Overflow Envelope]). Lazily allocated on
   * the first 9..16-TVar commit of this pooled root, then reused across
   * commits: the old per-commit {@code new TVar[8]} paid one TLAB array per
   * overflow transaction. Fiber-private (roots are pooled per fiber; nested
   * children never touch the flat path — every flat branch is gated on
   * {@code parent == null}), single-threaded like the log itself, so no
   * synchronization is needed. Slots are cleared on every exit (commit,
   * overflow fallback, or throw) so a pooled transaction never retains
   * TVar references (INV-HEAP-002). The {@code <= 8} paths never allocate
   * it; 17+ distinct TVars keep the general path.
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
   *
   * <p>See Note [B4 Pooled Hand-Off Without Fiber Round-Trip] for the
   * cache discipline (no per-op null/restore round-trip on the tenured
   * Fiber; {@code pooledClean} doubles as the checkout mark).
   */
  /*
   * Note [B4 Pooled Hand-Off Without Fiber Round-Trip]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pooled root used to bounce through the Fiber cache once per
   * commit: {@code acquire} nulled {@code fiber.stmTxnCache} and {@code
   * finish} restored it, two reference stores per op onto the tenured
   * Fiber — each paying a G1 post-write barrier (card mark) — while a
   * fresh transaction pays a single young-gen TLAB allocation (or
   * nothing at all once C2 scalar-replaces its non-escaping log). On a
   * quiet box that gap measured ~15ns/op against a ~22ns commit (a rock-
   * solid 1.68x pooled-vs-fresh inversion), with every steady round past
   * the 1.5x ceiling.
   *
   * <p>The hand-off below removes both stores in the steady state. {@code
   * acquire} leaves a clean root cached and marks it in use with {@code
   * pooledClean = false} (a plain boolean store: no barrier, no fence);
   * {@code finish} stashes with a guarded store ({@code if
   * (fiber.stmTxnCache != this)}) that skips exactly when the cache still
   * names this root — the steady state — and still covers the first stash,
   * checkin-drained, fiber-reset, and cross-fiber finishes. Safety is
   * unchanged: an in-use root always observes {@code pooledClean ==
   * false}, so a re-entrant acquire (nested {@code atomically} without an
   * intervening {@code finish}) takes the fresh path exactly as when the
   * cache was nulled; a retained (unscrubbed) root keeps the exact old
   * drop-plus-reset path with identical pool-object identity; and {@link
   * Fiber#isQuiescentForCarrierReuse} only inspects the cache on DONE
   * fibers, whose stashed state is identical under both disciplines.
   * Fiber-private either way; no locks, no new flags, no JMM change (the
   * stash stays a plain store, exactly as before).
   *
   * <p>Generality is pool-cardinality only (any pooled root on any
   * workload skips the redundant round-trip) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006).
   */
  public static StmTxn acquire(Fiber fiber, List<String> trace) {
    boolean singleCap = fiber != null && fiber.mountedCap != null
        && trace == NO_TRACE && RtsSwitchPoints.isSingleCarrierCapability();
    StmTxn t = fiber.stmTxnCache;
    if (t != null) {
      if (t.pooledClean) {
        // Wave 29W: finish() already scrubbed every live slot (the pool
        // retains zero TVar references either way), so install only the new
        // trace.
        //
        // See Note [B4 Pooled Hand-Off Without Fiber Round-Trip]: the
        // cache stays populated across the hand-off — no null store here,
        // no restore store in finish (both hit the tenured Fiber with G1
        // card marks) — and pooledClean=false is the checkout mark: the
        // handed-out transaction is about to be dirtied, only finish()'s
        // scrub may set it again, and an in-use root always observes
        // false, so a re-entrant acquire takes the fresh path exactly as
        // when the cache was nulled. B4-timing: skip provably redundant
        // stores on the tenured pooled root (same reference/flag value —
        // exact, fiber-private here).
        if (t.trace != trace) {
          t.trace = trace;
        }
        t.pooledClean = false;
      } else {
        // Retained (unscrubbed) root: keep the exact pre-B4 hand-off
        // (drop from the cache, full prefix reset, same identity reuse),
        // so white-box retention tests observe the identical pool object.
        fiber.stmTxnCache = null;
        t.reset(trace);
      }
      // B4-timing: same redundant-store skip as above (exact).
      if (t.singleCapMounted != singleCap) {
        t.singleCapMounted = singleCap;
      }
      // Post-G/H phase attribution: a parentless root transaction started.
      RtsCounters.bumpStmRootStarted();
      return t;
    }
    StmTxn fresh = new StmTxn(trace);
    fresh.singleCapMounted = singleCap;
    // Post-G/H phase attribution: a parentless root transaction started.
    RtsCounters.bumpStmRootStarted();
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
   * Cold shrink-tail arm of {@link #scrubForPool} and {@link #reset} (see
   * Note [Pooled Deferred-Head Scrub]). Nulls every inline reference slot
   * (TVars, primitive-pair payloads, write values, and materialized snapshot
   * objects) in {@code [from, to)}. Write slots are nulled unconditionally:
   * the tail carries an older log whose {@link #writeMask} bits are gone, so
   * mask gating would miss stale write values. Runs only when a commit
   * shrinks below its predecessor (or a retained root resets); the steady
   * same-size path never reaches here. Fiber-private, no locks.
   */
  private void nullSlots(int from, int to) {
    for (int i = from; i < to; i++) {
      switch (i) {
        case 0 -> {
          t0 = null;
          sr0 = null;
          w0 = null;
          s0 = null;
        }
        case 1 -> {
          t1 = null;
          sr1 = null;
          w1 = null;
          s1 = null;
        }
        case 2 -> {
          t2 = null;
          sr2 = null;
          w2 = null;
          s2 = null;
        }
        case 3 -> {
          t3 = null;
          sr3 = null;
          w3 = null;
          s3 = null;
        }
        case 4 -> {
          t4 = null;
          sr4 = null;
          w4 = null;
          s4 = null;
        }
        case 5 -> {
          t5 = null;
          sr5 = null;
          w5 = null;
          s5 = null;
        }
        case 6 -> {
          t6 = null;
          sr6 = null;
          w6 = null;
          s6 = null;
        }
        default -> {
          t7 = null;
          sr7 = null;
          w7 = null;
          s7 = null;
        }
      }
    }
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
    // B4-timing: the guard skips the cold outline call (not just its body)
    // on the common 1-2 TVar path — under C1's small inline budget a call
    // is the cost, and the guard is exact (resetUpperSlots touches only
    // slots 2..7, so it is a no-op when n <= 2 either way).
    if (n > 2) {
      resetUpperSlots(n, wm);
    }
    // B4-timing: the lazily materialized object snapshot slots (s0..s7,
    // see snapAt) stay null unless a white-box/GC-trace reader materialized
    // them, and the overflow maps stay null unless a 9th TVar spilled, so
    // the guards skip the store (and its G1 card mark on the tenured pooled
    // root) when already null — exact, since the post-state is identical
    // either way and the pooled root is fiber-private here.
    if (n > 1) {
      t1 = null;
      if (s1 != null) {
        s1 = null;
      }
      sr1 = null;
      if ((wm & 2) != 0) {
        w1 = null;
      }
    }
    if (n > 0) {
      t0 = null;
      if (s0 != null) {
        s0 = null;
      }
      sr0 = null;
      if ((wm & 1) != 0) {
        w0 = null;
      }
    }
    // See Note [Pooled Deferred-Head Scrub]: the retained root may carry a
    // shrink tail from an older bigger log (slots the prefix cascade above
    // does not cover); null it exactly. Cold: retained hand-offs only.
    int p = prevInlineSize;
    if (p > n) {
      nullSlots(n, p);
    }
    prevInlineSize = 0;
    writeMask = 0;
    inlineSize = 0;
    // B4-timing: one order-null check covers all three maps — order is
    // allocated together with reads and before writes (see recordRead /
    // putWrite), and all three are nulled together here and in
    // scrubForPool, so order==null implies reads==writes==null and the
    // post-state is identical either way. Fiber-private; white-box
    // retention tests fail loudly on any violation.
    if (overflowOrder != null) {
      overflowReads = null;
      overflowWrites = null;
      overflowOrder = null;
    }
    // Wave 29BD: overflows nulled and pooled roots are parentless.
    flatFast = (parent == null);
    // B4-timing: skip the cold scratch-outline call when the reusable
    // scratch was never allocated (the <= 8-TVar paths never allocate it);
    // exact, since clearFlatScratch is a no-op on a null scratch either way.
    if (flatScratch != null) {
      clearFlatScratch();
    }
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

  /*
   * Note [Pooled Deferred-Head Scrub]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The per-commit pool scrub used to null every live inline slot
   * ({@code t/sr/w} plus the materialized {@code s} objects): six
   * reference stores with G1 card marks on the tenured pooled root, plus
   * the cold upper-slot/overflow/scratch arms — ~14ns of stores, loads,
   * and branches on every commit, while a fresh transaction pays one
   * young-gen TLAB allocation (or nothing once C2 scalar-replaces its
   * non-escaping log). On a quiet box that gap measured ~14ns/op against
   * a ~22ns commit (a rock-solid 1.62x pooled-vs-fresh inversion past the
   * 1.5x ceiling), and the stores scale with log size on every tier.
   *
   * <p>The scrub below nulls only the shrink tail {@code [inlineSize,
   * prevInlineSize)} — slots the just-finished log no longer covers but a
   * bigger predecessor may have filled — and records the finished size for
   * the next hand-off. The head {@code [0, inlineSize)} keeps the
   * just-committed references until the next body overwrites them, which
   * is exact because every head reader is bounded:
   *
   * <ul>
   *   <li>indexOf, hasRead/hasWrite, readsValidLocked, lockInlineN, park
   *   paths, readsStalePlain, and the commit/merge loops all range over
   *   {@code [0, inlineSize)} (plus overflow maps) — and
   *   {@code inlineSize}/{@code writeMask} reset to {@code 0} here, so a
   *   handed-out root exposes an empty log (readsSnapshot/writesSnapshot
   *   stay empty, exactly as the white-box hygiene legs assert).</li>
   *   <li>readSmall2/writeSmall2 gate slot {@code 0} on {@code inlineSize
   *   > 0} (the slot-1 check always did; indexOf always did), so a stale
   *   head TVar can never false-hit on an empty log.</li>
   *   <li>snapAt re-materializes whenever the cached object disagrees with
   *   the primitive pair, so a stale materialized snapshot can never
   *   escape through a reused slot (merge identity is unchanged: the
   *   match path returns the shared object exactly as before).</li>
   * </ul>
   *
   * <p>Reachability (INV-HEAP-002): the shrink tail, the overflow maps,
   * and the flat scratch are always nulled here, so a pooled root never
   * accumulates dead slots across shrinking shapes; the head holds only
   * the last commit's working set between back-to-back operations on a
   * running fiber, and the full {@link #reset} scrub (plus fiber-death
   * cache loss) still covers the retained hand-off and every idle fiber.
   * Generality is pool-cardinality only (any pooled root on any workload
   * skips the redundant head stores) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006). Zero new
   * flags; the outcome set is unchanged.
   */
  /**
   * W21-3: pool hand-off scrub (production path of {@link #finish} when
   * retention is disabled). Nulls only the shrink tail (see Note [Pooled
   * Deferred-Head Scrub]); the head keeps the just-finished references
   * until the next body overwrites them, which is exact by the
   * inlineSize/writeMask bounds plus the slot-0 guards and the snapAt
   * re-materialization above.
   *
   * @param committed true when the finished outcome is {@link
   *     Outcome#COMMITTED}: then {@code retryRequested} and {@code
   *     condemned} are provably already false (a condemned root aborts, a
   *     retry-requested root parks), so their stores are skipped on the hot
   *     path. ABORTED keeps the full flag scrub. See Note [B4 Pooled Hand-Off
   *     Without Fiber Round-Trip].
   */
  private void scrubForPool(boolean committed) {
    // Arming pooledClean here is exact: the shrink tail below is nulled,
    // the overflow maps and scratch are nulled, and the head is guarded
    // (see Note [Pooled Deferred-Head Scrub]), so the next acquire may
    // take the fast path exactly as before.
    this.pooledClean = true;
    int n = inlineSize;
    // Only a shrink leaves a stale tail: the next body overwrites [0, n).
    // Same-size (steady) and growing commits skip the cold outline call
    // itself — exact, since nullSlots is a no-op on an empty range.
    int p = prevInlineSize;
    if (p > n) {
      nullSlots(n, p);
    }
    prevInlineSize = n;
    writeMask = 0;
    inlineSize = 0;
    // B4-timing: one order-null check covers all three maps — order is
    // allocated together with reads and before writes (see recordRead /
    // putWrite), and all three are nulled together here and in reset, so
    // order==null implies reads==writes==null and the post-state is
    // identical either way. Fiber-private; white-box retention tests fail
    // loudly on any violation.
    if (overflowOrder != null) {
      overflowReads = null;
      overflowWrites = null;
      overflowOrder = null;
    }
    // Wave 29BD: overflows nulled; stashed roots are parentless (see finish).
    // B4-timing (job-1323 residual): skip the redundant re-arm on the steady
    // path. A stashed root is parentless by construction and the overflow
    // maps above are null, so the predicate is already true; only a previous
    // overflow (flatFast false) pays the store. Exact: the post-state is
    // identical either way, and every flat-path reader re-checks the maps.
    if (!flatFast) {
      flatFast = true;
    }
    // B4-timing: skip the cold scratch-outline call when the reusable
    // scratch was never allocated (exact: clearFlatScratch is a no-op on a
    // null scratch either way).
    if (flatScratch != null) {
      clearFlatScratch();
    }
    // See Note [B4 Pooled Hand-Off Without Fiber Round-Trip]: on the hot
    // COMMITTED path both flags are provably false already (condemned
    // would have aborted in finishInner; retryRequested would have taken
    // the parkRetry branch instead of committing), so only ABORTED pays
    // these two stores.
    if (!committed) {
      retryRequested = false;
      condemned = false;
    }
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

  /**
   * W279-s4b cold null-cell refusal for {@link #read} / {@link #write}:
   * outlined so the hot entries keep only the inline null compare. Same
   * {@link NullPointerException} type and message as the former {@code
   * Objects.requireNonNull} call (B3 fail-closed contract unchanged).
   */
  private static NullPointerException nullTVarCold(String msg) {
    return new NullPointerException(msg);
  }

  public Object read(TVar tv) {
    // B3: fail closed on a null cell (a null TVar reference is a caller
    // bug, never a readable cell — the old reference-identity scan would
    // have treated it as a slot hit and committed a vacuous log).
    // W279-s4b: inline compare + cold refusal (see nullTVarCold).
    if (tv == null) {
      throw nullTVarCold("readTVar# of null TVar");
    }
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
    //
    // See Note [Two-Slot Direct Log Access] in {@link TVar}: logs of at most 2 TVars ride
    // the direct-slot entry below (no 8-way indexOf/snapValAt dispatch);
    // larger inline logs keep the exact general entry after it.
    if (flatFast) {
      // W282-s5b: one witness load of the fiber-private log size threads
      // through the small-log dispatch (no mutation or call intervenes
      // between this load and the callee's slot gating), replacing the
      // callee's three further field loads on every 1-2 TVar read.
      int n = inlineSize;
      // W291: the single-TVar slot-0 hit (the contended counter/balance
      // shape, and every read-your-writes re-read) resolves inline here,
      // skipping the readSmall2 call layer entirely; same note, same
      // writeMask rule, same inlineSize gating as the callee's slot-0 arm.
      if (n == 1 && t0 == tv) {
        note("stm-read");
        return (writeMask & 1) != 0 ? w0 : sr0;
      }
      if (n <= 2) {
        return readSmall2(tv, n);
      }
      // W286-e05: 3-4 TVar logs ride the direct-slot entry below (slots
      // t2/t3 named directly) instead of the 8-way indexOf/snapValAt
      // dispatch in readFlatGeneral; a miss on a full 4-slot log falls
      // through to readFlatGeneral exactly as before.
      if (n <= 4) {
        return readSmall4(tv, n);
      }
      return readFlatGeneral(tv);
    }
    return readSlow(tv);
  }

  /**
   * See Note [Two-Slot Direct Log Access] in {@link TVar}.
   *
   * <p>General inline entry for {@link #read}: the pre-fusion {@code
   * flatFast} body verbatim (full {@code indexOf} scan, zero-allocation
   * snapshot append up to {@link #INLINE_CAP}, {@code readSlow} fallback
   * past it). Runs for 3..8-TVar inline logs and for a miss on a full
   * 2-slot log (the 3rd TVar appends exactly as before); the 1-2 TVar
   * hot path above never reaches here.
   */
  private Object readFlatGeneral(TVar tv) {
    int i = indexOf(tv);
    if (i >= 0) {
      note("stm-read");
      return (writeMask & (1 << i)) != 0 ? writeAt(i) : snapValAt(i);
    }
    if (inlineSize < INLINE_CAP) {
      // W29F / W33I: zero-allocation snapshot straight into the primitive slots.
      // The SingleCap entry is caller-verified: the gate above was
      // established in this thread with no safepoint, lock, or allocation
      // before the append, so the callee takes the plain-load lane
      // without a redundant carrier re-probe (same JMM ordering).
      int j = inlineSize;
      if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
        tv.appendSnapshotIntoSingleCap(this);
      } else {
        tv.appendSnapshotInto(this);
      }
      note("stm-read");
      return snapValAt(j);
    }
    return readSlow(tv);
  }

  /**
   * See Note [Two-Slot Direct Log Access] in {@link TVar}.
   *
   * <p>Direct-slot read for logs of at most 2 TVars. Every hit compares at
   * most two references and returns the slot field directly (no {@code
   * indexOf} scan, no {@code snapValAt}/{@code writeAt} switch); every
   * miss with room appends through the slot-indexed snapshot path (no
   * {@code appendSlotFast} 8-way switch) and returns the slot field
   * directly. A miss on a full 2-slot log (the 3rd distinct TVar) falls
   * through to {@link #readFlatGeneral} and appends exactly as before.
   */
  private Object readSmall2(TVar tv, int n) {
    // See Note [Pooled Deferred-Head Scrub]: slot 0 is inlineSize-gated
    // exactly like indexOf and the slot-1 check below, so a pooled root
    // handed out with a stale (un-nulled) head can never false-hit here.
    // W282-s5b: {@code n} is the caller's just-read {@code inlineSize}
    // witness (see {@link #read}); gating on it is the same predicate.
    if (n > 0 && t0 == tv) {
      note("stm-read");
      return (writeMask & 1) != 0 ? w0 : sr0;
    }
    if (n > 1 && t1 == tv) {
      note("stm-read");
      return (writeMask & 2) != 0 ? w1 : sr1;
    }
    if (n == 2) {
      return readFlatGeneral(tv);
    }
    // Miss with room: slot j == inlineSize is 0 or 1 (see Note
    // [Two-Slot Direct Log Access]). Same SingleCap caller-verified gate
    // as the general entry; same zero-allocation primitive slots.
    int j = n;
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      tv.appendSnapshotIntoSingleCapSmall(this, j);
    } else {
      tv.appendSnapshotIntoSmall(this, j);
    }
    note("stm-read");
    return j == 0 ? sr0 : sr1;
  }

  /**
   * W286-e05 direct-slot read for logs of 3-4 TVars (see Note [Two-Slot
   * Direct Log Access] in {@link TVar}, widened to four slots). Slots
   * 0..3 are named directly (no 8-way {@code indexOf} / {@code
   * snapValAt} dispatch); a miss with room appends through the
   * slot-indexed snapshot path ({@link #appendSlotSmall} now covers
   * slots 2-3) and returns the slot field directly. A miss on a full
   * 4-slot log (the 5th distinct TVar) falls through to {@link
   * #readFlatGeneral} and appends exactly as before. Same single-cap
   * caller-verified gate, same trace note, same read-your-writes rule.
   */
  private Object readSmall4(TVar tv, int n) {
    if (t0 == tv) {
      note("stm-read");
      return (writeMask & 1) != 0 ? w0 : sr0;
    }
    if (t1 == tv) {
      note("stm-read");
      return (writeMask & 2) != 0 ? w1 : sr1;
    }
    if (n > 2 && t2 == tv) {
      note("stm-read");
      return (writeMask & 4) != 0 ? w2 : sr2;
    }
    if (n > 3 && t3 == tv) {
      note("stm-read");
      return (writeMask & 8) != 0 ? w3 : sr3;
    }
    if (n == 4) {
      return readFlatGeneral(tv);
    }
    int j = n;
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      tv.appendSnapshotIntoSingleCapSmall(this, j);
    } else {
      tv.appendSnapshotIntoSmall(this, j);
    }
    note("stm-read");
    return j == 2 ? sr2 : sr3;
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
        // W288: zero-allocation inline append (see recordReadFast); the
        // allocating Snapshot record runs only on a full inline log.
        if (!recordReadFast(tv)) {
          recordRead(tv, tv.snapshot());
        }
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
    // W282-s5b: one witness load replaces eight field loads (same
    // fiber-private log, no call intervenes inside this scan).
    int n = inlineSize;
    if (n > 0 && t0 == tv) {
      return 0;
    }
    if (n > 1 && t1 == tv) {
      return 1;
    }
    if (n > 2 && t2 == tv) {
      return 2;
    }
    if (n > 3 && t3 == tv) {
      return 3;
    }
    if (n > 4 && t4 == tv) {
      return 4;
    }
    if (n > 5 && t5 == tv) {
      return 5;
    }
    if (n > 6 && t6 == tv) {
      return 6;
    }
    if (n > 7 && t7 == tv) {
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
        // See Note [Pooled Deferred-Head Scrub]: the cached object slot is
        // re-materialized whenever the primitive pair moved underneath it
        // (a pooled root reused without a head scrub), so a stale snapshot
        // can never escape here. Match path keeps the shared identity.
        if (s0 == null || s0.version != sv0 || s0.value != sr0) {
          s0 = new TVar.Snapshot(sv0, sr0);
        }
        return s0;
      case 1:
        if (s1 == null || s1.version != sv1 || s1.value != sr1) {
          s1 = new TVar.Snapshot(sv1, sr1);
        }
        return s1;
      case 2:
        if (s2 == null || s2.version != sv2 || s2.value != sr2) {
          s2 = new TVar.Snapshot(sv2, sr2);
        }
        return s2;
      case 3:
        if (s3 == null || s3.version != sv3 || s3.value != sr3) {
          s3 = new TVar.Snapshot(sv3, sr3);
        }
        return s3;
      case 4:
        if (s4 == null || s4.version != sv4 || s4.value != sr4) {
          s4 = new TVar.Snapshot(sv4, sr4);
        }
        return s4;
      case 5:
        if (s5 == null || s5.version != sv5 || s5.value != sr5) {
          s5 = new TVar.Snapshot(sv5, sr5);
        }
        return s5;
      case 6:
        if (s6 == null || s6.version != sv6 || s6.value != sr6) {
          s6 = new TVar.Snapshot(sv6, sr6);
        }
        return s6;
      default:
        if (s7 == null || s7.version != sv7 || s7.value != sr7) {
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
    // Hot readers use snapValAt/snapVerAt (B4: commit publication rides
    // publishInlineSlotWrite) instead and never come here.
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

  /** W288: inline log size for the {@link TVar#appendSnapshotIntoIfRoom} capacity gate. */
  int inlineLogSize() {
    return inlineSize;
  }

  /**
   * W288: zero-allocation first-read recording for the general tails (see
   * Note [W288 Contended Snapshot Fast Logging] in {@link TVar}). Returns
   * {@code true} when the SEQ-bracketed snapshot landed in the inline log;
   * {@code false} on a full log, where the caller runs {@link #recordRead}
   * with {@link TVar#snapshot} exactly as before. Caller guarantees no
   * existing read entry and no ancestor owner for {@code tv}.
   */
  boolean recordReadFast(TVar tv) {
    return tv.appendSnapshotIntoIfRoom(this);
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
    // B3: fail closed on a null cell (see read above).
    // W279-s4b: inline compare + cold refusal (see nullTVarCold).
    if (tv == null) {
      throw nullTVarCold("writeTVar# of null TVar");
    }
    // W17-4 small-transaction fast path: one scan, no parent walk, no
    // re-scan. A miss with a free inline slot appends and sets the write
    // bit directly; the 9th distinct TVar falls through to the general
    // overflow path. Wave 29BD: the flat-log predicate is cached in
    // {@link #flatFast} (same condition).
    //
    // See Note [Two-Slot Direct Log Access] in {@link TVar}: logs of at most 2 TVars ride
    // the direct-slot entry below (no 8-way indexOf/setWriteAt dispatch);
    // larger inline logs keep the exact general entry after it.
    if (flatFast) {
      // W282-s5b: one witness load threads into the small-log write
      // (see {@link #readSmall2}); same fiber-private predicate.
      int n = inlineSize;
      // W291: the single-TVar slot-0 hit stores inline here (see the
      // sibling shortcut in {@link #read}); same field store and write
      // bit as writeSmall2's slot-0 arm, no call layer.
      if (n == 1 && t0 == tv) {
        w0 = value;
        writeMask |= 1;
        return;
      }
      if (n <= 2) {
        if (writeSmall2(tv, value, n)) {
          return;
        }
      } else if (n <= 4) {
        // W286-e05: 3-4 TVar logs ride writeSmall4 (direct slots t2/t3);
        // a miss on a full 4-slot log delegates to writeFlatGeneral there.
        if (writeSmall4(tv, value, n)) {
          return;
        }
      } else if (writeFlatGeneral(tv, value)) {
        return;
      }
    }
    if (!hasRead(tv)) {
      StmTxn owner = findEntryOwner(tv);
      // W288: unowned first reads ride the zero-allocation inline append;
      // owned reads and full logs keep the exact Snapshot record below.
      if (owner != null || !recordReadFast(tv)) {
        recordRead(tv, owner == null ? tv.snapshot() : owner.snapshotOf(tv));
      }
    }
    putWrite(tv, value);
  }

  /**
   * See Note [Two-Slot Direct Log Access] in {@link TVar}.
   *
   * <p>General inline entry for {@link #write}: the pre-fusion {@code
   * flatFast} body verbatim (full {@code indexOf} scan, direct write-bit
   * set on hit, zero-allocation snapshot append plus write-bit set on
   * miss with room). Returns true when it decided (hit, or miss with
   * room below {@link #INLINE_CAP}); false when the log is full and the
   * caller must take the overflow tail. Runs for 3..8-TVar inline logs
   * and for a miss on a full 2-slot log; the 1-2 TVar hot path above
   * never reaches here.
   */
  private boolean writeFlatGeneral(TVar tv, Object value) {
    int i = indexOf(tv);
    if (i >= 0) {
      setWriteAt(i, value);
      return true;
    }
    if (inlineSize < INLINE_CAP) {
      // W29F / W33I: zero-allocation snapshot straight into the primitive slots.
      // The SingleCap entry is caller-verified: the gate above was
      // established in this thread with no safepoint, lock, or allocation
      // before the append, so the callee takes the plain-load lane
      // without a redundant carrier re-probe (same JMM ordering).
      int j = inlineSize;
      if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
        tv.appendSnapshotIntoSingleCap(this);
      } else {
        tv.appendSnapshotInto(this);
      }
      setWriteAt(j, value);
      return true;
    }
    return false;
  }

  /**
   * See Note [Two-Slot Direct Log Access] in {@link TVar}.
   *
   * <p>Direct-slot write for logs of at most 2 TVars. Every hit stores
   * the slot field and sets the slot write bit directly (no {@code
   * indexOf} scan, no {@code setWriteAt} switch); every miss with room
   * appends through the slot-indexed snapshot path (no {@code
   * appendSlotFast} 8-way switch) and stores the slot field directly. A
   * miss on a full 2-slot log (the 3rd distinct TVar) falls through to
   * the general inline/overflow tail in {@link #write} exactly as before.
   *
   * @return true when the write decided here (hit, or miss with room);
   *     false on a miss against a full 2-slot log (the caller takes the
   *     general inline/overflow tail).
   */
  private boolean writeSmall2(TVar tv, Object value, int n) {
    // See Note [Pooled Deferred-Head Scrub]: slot 0 is inlineSize-gated
    // exactly like indexOf and the slot-1 check below, so a pooled root
    // handed out with a stale (un-nulled) head can never false-hit here.
    // W282-s5b: {@code n} is the caller's just-read {@code inlineSize}
    // witness (see {@link #write}); gating on it is the same predicate.
    if (n > 0 && t0 == tv) {
      w0 = value;
      writeMask |= 1;
      return true;
    }
    if (n > 1 && t1 == tv) {
      w1 = value;
      writeMask |= 2;
      return true;
    }
    if (n == 2) {
      return false;
    }
    // Miss with room: slot j == inlineSize is 0 or 1 (see Note
    // [Two-Slot Direct Log Access]). Same SingleCap caller-verified gate
    // as the general entry; same zero-allocation primitive slots.
    int j = n;
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      tv.appendSnapshotIntoSingleCapSmall(this, j);
    } else {
      tv.appendSnapshotIntoSmall(this, j);
    }
    if (j == 0) {
      w0 = value;
      writeMask |= 1;
    } else {
      w1 = value;
      writeMask |= 2;
    }
    return true;
  }

  /**
   * W286-e05 direct-slot write for logs of 3-4 TVars (see {@link
   * #readSmall4}). Hits store the slot field and set the write bit
   * directly; a miss with room appends through the slot-indexed
   * snapshot path and sets the new slot's write bit. A miss on a full
   * 4-slot log delegates to {@link #writeFlatGeneral}, exactly as the
   * pre-existing general entry did.
   *
   * @return always true (the miss-on-full case delegates)
   */
  private boolean writeSmall4(TVar tv, Object value, int n) {
    if (t0 == tv) {
      w0 = value;
      writeMask |= 1;
      return true;
    }
    if (t1 == tv) {
      w1 = value;
      writeMask |= 2;
      return true;
    }
    if (n > 2 && t2 == tv) {
      w2 = value;
      writeMask |= 4;
      return true;
    }
    if (n > 3 && t3 == tv) {
      w3 = value;
      writeMask |= 8;
      return true;
    }
    if (n == 4) {
      return writeFlatGeneral(tv, value);
    }
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      tv.appendSnapshotIntoSingleCapSmall(this, n);
    } else {
      tv.appendSnapshotIntoSmall(this, n);
    }
    if (n == 2) {
      w2 = value;
      writeMask |= 4;
    } else {
      w3 = value;
      writeMask |= 8;
    }
    return true;
  }

  /**
   * See Note [Two-Slot Direct Log Access] in {@link TVar}.
   *
   * <p>Slot-indexed append for the 2-slot entries above. Stores the
   * (version, value) pair into slot {@code 0} or {@code 1} directly — no
   * {@code appendSlotFast} 8-way switch — and advances {@code inlineSize}
   * past it. Callers ({@link TVar#appendSnapshotIntoSmall}, {@link
   * TVar#appendSnapshotIntoSingleCapSmall} via {@link #readSmall2} /
   * {@link #writeSmall2}) guarantee {@code slot == inlineSize} with {@code
   * slot} 0 or 1 (the same caller-guaranteed discipline as {@link
   * #appendSlotFast}'s {@code inlineSize < 8} premise); the object slot
   * stays null exactly as there, so {@link #snapAt} materializes it
   * lazily and identically, and {@link #reset} / {@link #scrubForPool}
   * clear the same prefix.
   */
  void appendSlotSmall(int slot, TVar tv, long version, Object value) {
    // W286-e05: widened from slots 0-1 to 0-3 for readSmall4/writeSmall4;
    // the 0-1 stores are field-identical to the pre-widening two-way branch.
    switch (slot) {
      case 0 -> {
        t0 = tv;
        sv0 = version;
        sr0 = value;
      }
      case 1 -> {
        t1 = tv;
        sv1 = version;
        sr1 = value;
      }
      case 2 -> {
        t2 = tv;
        sv2 = version;
        sr2 = value;
      }
      default -> {
        t3 = tv;
        sv3 = version;
        sr3 = value;
      }
    }
    inlineSize = slot + 1;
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
    if (child.retryRequested()) {
      // Fail closed on a success-path merge of a retry-flagged child: a
      // retry aborts the branch (reads retained, writes discarded), so
      // merging its writes as committed would silently lose the retry.
      // Condemn instead — the outer aborts and re-runs — exactly like an
      // inconsistent nested observation. Production run paths never merge
      // a retry-flagged child (retry always raises before the merge); only
      // direct-API misuse reaches here.
      condemned = true;
      return;
    }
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

  /*
   * Note [Single-Level Chain Validation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * When this transaction is a root, the validation chain is exactly
   * [this]: the union set is this transaction's own read set and the
   * ordered acquisition is this transaction's own {@code lockOrderId}
   * order. The general path below would build a one-element chain list,
   * an {@code IdentityHashMap} union, and a sorted order list (plus sort
   * run arrays) for the identical check {@link #validateReads} already
   * performs: same ordered commit locks, same authoritative {@link
   * #readsValidLocked} under the held locks, plus the sound optimistic
   * pre-lock scan (versions increase monotonically, so a stale plain
   * observation implies the locked check would fail too). The fast path
   * therefore validates identically with zero chain/set/order
   * allocation — the dominant {@code catchSTM#}/{@code orElse} shape
   * (parent directly under {@code atomically#}) pays no union
   * construction per nested commit. Generality: the discriminator is
   * nesting depth only (single-level vs deeper chains on any workload) —
   * no workload, account, or benchmark identity anywhere on this path
   * (INV-QUAL-006). Deeper chains keep the exact general path below.
   * INV-RTS-004: the global {@code lockOrderId} acquisition order and the
   * acquire-load validation pairing with every release publication are
   * unchanged on both paths.
   */
  /**
   * Full-chain read-set validation: every level from this transaction to
   * the root is checked against live TVar versions under ONE union-lock
   * acquisition in the global {@code lockOrderId} order — atomic across
   * the chain (no inter-level TOCTOU), sequential with (never nested in)
   * the child validation phase, one host frame for any cardinality
   * (INV-STACK-001). Read-only: no merge, no condemnation, no watches.
   */
  private boolean chainReadsValid() {
    // See Note [Single-Level Chain Validation]: a root's chain is [this],
    // so its union validation is exactly validateReads (same ordered locks,
    // same authoritative check) with zero chain/set/order allocation.
    if (parent == null) {
      return validateReads();
    }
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
    order.sort(LOCK_ORDER);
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
    // W284-s5a: inline-only logs of at most 2 TVars skip the speculative
    // pre-scan (the same dedicated-entry exemption as finishInline1 in
    // Note [Dedicated-Entry Pre-Scan Exemption]): the authoritative
    // under-lock check below still runs on every path, so outcomes are
    // identical; a doomed 1-2 TVar validation pays one ordered lock trip
    // instead of probe-plus-branch, and the fresh path saves the call
    // and its plain slot loads outright. Overflow logs keep the scan.
    // W286-e05: the <=2 exemption widened to <=4 inline-only logs (same
    // rationale: the authoritative under-lock check below still runs; the
    // speculative plain pre-scan over 8 slot branches bought only a lock
    // trip on doomed validations, paid on every fresh one).
    if (!(overflowReads == null && inlineSize <= 4) && readsStalePlain()) {
      return false;
    }
    if (overflowReads == null) {
      // Wave 40 (WO-P9): the whole inline log (up to 8 slots) validates
      // under zero-alloc ordered inline locks (see lockInlineN) — no union
      // set, no lock-order list.
      int n = inlineSize;
      // W288: 0-2 TVar logs validate over the dedicated direct lanes below
      // (zero allocation, no lockInlineN selection, no 8-slot chain); the
      // empty log is vacuously valid exactly as the old no-op lock trip was.
      if (n == 0) {
        return true;
      }
      if (n == 1) {
        return validateInline1();
      }
      if (n == 2) {
        return validateInline2();
      }
      // W286-e05: 3-4 TVar logs validate over the 4-wide direct-slot lane.
      if (n == 3 || n == 4) {
        return validateSmall34(n);
      }
      lockInlineN(n);
      try {
        return readsValidLocked();
      } finally {
        unlockInlineN(n);
      }
    }
    // See Note [Flat-16 Overflow Envelope]: 9..16-TVar overflow logs ride
    // this pooled flat scratch (zero per-commit allocation; lockOrderFlat
    // returns -1 past capacity and 17+ keep the general path below). It
    // stays gated on parentless roots: nested children never touch the
    // fiber-pooled flat path and always validate over the general path.
    // Same ordered commit locks, same authoritative readsValidLocked check,
    // same early-abort trace discipline; the scratch is cleared on every
    // exit so a pooled transaction never retains TVar references
    // (INV-HEAP-002).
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
   * W288: authoritative validation for an inline-only 1-TVar log. Acquires
   * the single commit lock through {@link #acquireSingle} (plain stale probe
   * plus TTAS spin — a stale observation already proves this validation
   * false, versions being monotonic) and compares the acquire load against
   * {@code sv0} under the held lock, exactly as {@link #readsValidLocked}.
   * Zero allocation; the lock is released on every exit.
   */
  private boolean validateInline1() {
    if (!acquireSingle(t0, sv0)) {
      return false;
    }
    try {
      return t0.version() == sv0;
    } finally {
      t0.commitLock.unlock();
    }
  }

  /**
   * W288: authoritative validation for an inline-only 2-TVar log. Acquires
   * the ordered pair through {@link #acquireOrderedPair} (same
   * {@code lockOrderId} order, same stale-probe early abort as the pair
   * commit) and compares both acquire loads against {@code sv0}/{@code sv1}
   * under the held locks, exactly as {@link #readsValidLocked}. Zero
   * allocation; locks release in reverse order on every exit.
   */
  private boolean validateInline2() {
    TVar first = t0;
    TVar second = t1;
    long firstExpect = sv0;
    long secondExpect = sv1;
    if (t1.lockOrderId < t0.lockOrderId) {
      first = t1;
      second = t0;
      firstExpect = sv1;
      secondExpect = sv0;
    }
    if (!acquireOrderedPair(first, second, firstExpect, secondExpect)) {
      return false;
    }
    try {
      return t0.version() == sv0 && t1.version() == sv1;
    } finally {
      second.commitLock.unlock();
      first.commitLock.unlock();
    }
  }

  /**
   * W286-e05: authoritative validation for inline-only 3-4 TVar logs.
   * Locks the slots in {@code lockOrderId} order ({@link #lockSmall34},
   * zero allocation) and compares acquire loads {@link TVar#version}
   * directly against {@code sv0..sv3} — the same short-circuit slot
   * order as {@link #readsValidLocked}, without its 8-slot branch chain.
   */
  private boolean validateSmall34(int n) {
    lockSmall34(n);
    try {
      return t0.version() == sv0
          && t1.version() == sv1
          && (n < 3 || t2.version() == sv2)
          && (n < 4 || t3.version() == sv3);
    } finally {
      unlockSmall34(n);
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
    // Flat-txn lane (Astra 5b, see Note [Flat-Txn Direct-Slot Commit]): the
    // inline scan below names the slots directly — same plain loads, same
    // slot order and short-circuit, zero keyAt/snapVerAt dispatch.
    int sz = inlineSize;
    if (sz > 0 && t0.versionPlain() != sv0) {
      return true;
    }
    if (sz > 1 && t1.versionPlain() != sv1) {
      return true;
    }
    if (sz > 2 && t2.versionPlain() != sv2) {
      return true;
    }
    if (sz > 3 && t3.versionPlain() != sv3) {
      return true;
    }
    if (sz > 4 && t4.versionPlain() != sv4) {
      return true;
    }
    if (sz > 5 && t5.versionPlain() != sv5) {
      return true;
    }
    if (sz > 6 && t6.versionPlain() != sv6) {
      return true;
    }
    if (sz > 7 && t7.versionPlain() != sv7) {
      return true;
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
    // Flat-txn lane (Astra 5b, see Note [Flat-Txn Direct-Slot Commit]): the
    // inline scan below names the slots directly — same acquire loads, same
    // slot order and short-circuit, zero keyAt/snapVerAt dispatch. The
    // overflow tail is unchanged.
    int sz = inlineSize;
    if (sz > 0 && t0.version() != sv0) {
      return false;
    }
    if (sz > 1 && t1.version() != sv1) {
      return false;
    }
    if (sz > 2 && t2.version() != sv2) {
      return false;
    }
    if (sz > 3 && t3.version() != sv3) {
      return false;
    }
    if (sz > 4 && t4.version() != sv4) {
      return false;
    }
    if (sz > 5 && t5.version() != sv5) {
      return false;
    }
    if (sz > 6 && t6.version() != sv6) {
      return false;
    }
    if (sz > 7 && t7.version() != sv7) {
      return false;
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

  /*
   * Note [Flat-Txn Direct-Slot Commit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The multi-carrier flat commit (validate + ordered lock + publish +
   * unlock over the inline log) is the measured dominant share of a
   * parentless multi-TVar transaction (Astra item 5b profiling over
   * 4-8 TVar read-all/write-all commit shapes with
   * ``ghcjvm.rts.counters=true``: commit ~50-65% of the cycle,
   * log-build ~35-50%, ``AtomicallyFrame`` push/finish ~0%).
   * The old loops re-dispatched the ``keyAt``/``snapVerAt``/``writeAt``
   * slot switches on every access — the ordered selection in {@link
   * #lockInlineN} alone paid ~n^2/2 dispatches per commit — so the inline
   * scans below name the slots (``t0..t7``, ``sv0..sv7``, ``w0..w7``)
   * directly: same loads (acquire stays acquire, plain stays plain), same
   * slot order and short-circuit, same ``lockOrderId`` order (ids are
   * unique, so selection over the cached locals matches the old order
   * exactly), same partial-acquire unwind, same validate-all-before-
   * publish-any atomicity (validation and publication stay two separate
   * passes under the held locks). Generality: the shape is slot-count
   * only (1-8 distinct TVars on any workload) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006).
   */

  /**
   * Wave 40 (WO-P9): acquire the commit locks of inline slots {@code
   * [0, n)} in {@code lockOrderId} order with zero allocation. The minimum
   * unpicked slot is selected per round ({@code lockOrderId} values are
   * unique, so the order matches the old manual sorting networks exactly);
   * unlocking needs no order record — any release order is sound for
   * reentrant {@link TVar#commitLock}s, so {@link #unlockInlineN} releases
   * by reverse slot order. Partial acquisition is unwound on {@link
   * Throwable} so a failed acquire never leaks a held lock. Flat-txn lane
   * (see Note [Flat-Txn Direct-Slot Commit]): slots and ids are cached in
   * locals once, so selection runs with zero further slot dispatch.
   */
  private void lockInlineN(int n) {
    TVar a0 = n > 0 ? t0 : null;
    TVar a1 = n > 1 ? t1 : null;
    TVar a2 = n > 2 ? t2 : null;
    TVar a3 = n > 3 ? t3 : null;
    TVar a4 = n > 4 ? t4 : null;
    TVar a5 = n > 5 ? t5 : null;
    TVar a6 = n > 6 ? t6 : null;
    TVar a7 = n > 7 ? t7 : null;
    long k0 = n > 0 ? a0.lockOrderId : Long.MAX_VALUE;
    long k1 = n > 1 ? a1.lockOrderId : Long.MAX_VALUE;
    long k2 = n > 2 ? a2.lockOrderId : Long.MAX_VALUE;
    long k3 = n > 3 ? a3.lockOrderId : Long.MAX_VALUE;
    long k4 = n > 4 ? a4.lockOrderId : Long.MAX_VALUE;
    long k5 = n > 5 ? a5.lockOrderId : Long.MAX_VALUE;
    long k6 = n > 6 ? a6.lockOrderId : Long.MAX_VALUE;
    long k7 = n > 7 ? a7.lockOrderId : Long.MAX_VALUE;
    int picked = 0;
    try {
      for (int round = 0; round < n; round++) {
        long best = Long.MAX_VALUE;
        int bi = -1;
        if ((picked & 1) == 0 && k0 < best) {
          best = k0;
          bi = 0;
        }
        if ((picked & 2) == 0 && k1 < best) {
          best = k1;
          bi = 1;
        }
        if ((picked & 4) == 0 && k2 < best) {
          best = k2;
          bi = 2;
        }
        if ((picked & 8) == 0 && k3 < best) {
          best = k3;
          bi = 3;
        }
        if ((picked & 16) == 0 && k4 < best) {
          best = k4;
          bi = 4;
        }
        if ((picked & 32) == 0 && k5 < best) {
          best = k5;
          bi = 5;
        }
        if ((picked & 64) == 0 && k6 < best) {
          best = k6;
          bi = 6;
        }
        if ((picked & 128) == 0 && k7 < best) {
          best = k7;
          bi = 7;
        }
        switch (bi) {
          case 0:
            a0.commitLock.lock();
            break;
          case 1:
            a1.commitLock.lock();
            break;
          case 2:
            a2.commitLock.lock();
            break;
          case 3:
            a3.commitLock.lock();
            break;
          case 4:
            a4.commitLock.lock();
            break;
          case 5:
            a5.commitLock.lock();
            break;
          case 6:
            a6.commitLock.lock();
            break;
          case 7:
            a7.commitLock.lock();
            break;
          default:
            throw new AssertionError("lockInlineN: no unpicked slot");
        }
        picked |= (1 << bi);
      }
    } catch (Throwable t) {
      if ((picked & 1) != 0) {
        a0.commitLock.unlock();
      }
      if ((picked & 2) != 0) {
        a1.commitLock.unlock();
      }
      if ((picked & 4) != 0) {
        a2.commitLock.unlock();
      }
      if ((picked & 8) != 0) {
        a3.commitLock.unlock();
      }
      if ((picked & 16) != 0) {
        a4.commitLock.unlock();
      }
      if ((picked & 32) != 0) {
        a5.commitLock.unlock();
      }
      if ((picked & 64) != 0) {
        a6.commitLock.unlock();
      }
      if ((picked & 128) != 0) {
        a7.commitLock.unlock();
      }
      throw t;
    }
  }

  /**
   * Release inline commit locks in reverse slot order (any order is sound).
   * Flat-txn lane (see Note [Flat-Txn Direct-Slot Commit]): direct-slot
   * unlocks, zero {@code keyAt} dispatch.
   */
  private void unlockInlineN(int n) {
    if (n > 7) {
      t7.commitLock.unlock();
    }
    if (n > 6) {
      t6.commitLock.unlock();
    }
    if (n > 5) {
      t5.commitLock.unlock();
    }
    if (n > 4) {
      t4.commitLock.unlock();
    }
    if (n > 3) {
      t3.commitLock.unlock();
    }
    if (n > 2) {
      t2.commitLock.unlock();
    }
    if (n > 1) {
      t1.commitLock.unlock();
    }
    if (n > 0) {
      t0.commitLock.unlock();
    }
  }

  /**
   * W286-e05: acquire the commit locks of inline slots {@code [0, n)} for
   * {@code n} 3 or 4 in {@code lockOrderId} order with zero allocation.
   * Selection runs over four cached locals only (the 8-wide {@link
   * #lockInlineN} scans eight slots per round even for a 3-TVar log);
   * ids are unique, so the order matches {@code lockInlineN} exactly.
   * Partial acquisition is unwound by slot bit so a failed acquire never
   * leaks a held lock. Release ({@link #unlockSmall34}) is reverse slot
   * order, sound for reentrant {@code commitLock}s exactly as there.
   */
  private void lockSmall34(int n) {
    TVar a2 = n > 2 ? t2 : null;
    TVar a3 = n > 3 ? t3 : null;
    long k2 = a2 == null ? Long.MAX_VALUE : a2.lockOrderId;
    long k3 = a3 == null ? Long.MAX_VALUE : a3.lockOrderId;
    int picked = 0;
    try {
      for (int round = 0; round < n; round++) {
        long best = Long.MAX_VALUE;
        int bi = -1;
        if ((picked & 1) == 0 && t0.lockOrderId < best) {
          best = t0.lockOrderId;
          bi = 0;
        }
        if ((picked & 2) == 0 && t1.lockOrderId < best) {
          best = t1.lockOrderId;
          bi = 1;
        }
        if ((picked & 4) == 0 && k2 < best) {
          best = k2;
          bi = 2;
        }
        if ((picked & 8) == 0 && k3 < best) {
          best = k3;
          bi = 3;
        }
        switch (bi) {
          case 0 -> t0.commitLock.lock();
          case 1 -> t1.commitLock.lock();
          case 2 -> a2.commitLock.lock();
          case 3 -> a3.commitLock.lock();
          default -> throw new AssertionError("lockSmall34: no unpicked slot");
        }
        picked |= (1 << bi);
      }
    } catch (Throwable t) {
      if ((picked & 1) != 0) {
        t0.commitLock.unlock();
      }
      if ((picked & 2) != 0) {
        t1.commitLock.unlock();
      }
      if ((picked & 4) != 0) {
        a2.commitLock.unlock();
      }
      if ((picked & 8) != 0) {
        a3.commitLock.unlock();
      }
      throw t;
    }
  }

  /** W286-e05: release {@link #lockSmall34} locks in reverse slot order. */
  private void unlockSmall34(int n) {
    if (n > 3) {
      t3.commitLock.unlock();
    }
    if (n > 2) {
      t2.commitLock.unlock();
    }
    t1.commitLock.unlock();
    t0.commitLock.unlock();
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

  /*
   * Note [Flat-16 Overflow Envelope]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Parentless transactions carrying 9..16 distinct TVars (past the 8-slot
   * inline log, at or under {@link #FLAT_SORT_CAP}) validate ({@link
   * #validateReads}), commit ({@link #commitUnderLocksFlat}), and retry-park
   * ({@link #parkUnderLocksFlat}) over the pooled {@link #flatScratch} with
   * zero per-commit allocation: {@link #lockOrderFlat} dedupes by reference
   * identity and insertion-sorts the union set by {@code lockOrderId} in
   * place — no {@code IdentityHashMap}, no {@code ArrayList}, no {@code
   * Comparator} closure, no TimSort — and the lock, validation, publication,
   * and wake shells keep the same ordered, validate-all-before-publish-any,
   * D-028 discipline as the general path ({@link #lockOrder} / {@link
   * #commitUnderLocks} / {@link #parkUnderLocks}), only over the
   * caller-owned array. The scratch is allocated once per pooled root (see
   * {@link #finishInner}), travels with it, and is cleared on every exit,
   * so a pooled transaction never retains TVar references (INV-HEAP-002).
   * Transactions with 17+ distinct TVars keep the exact general path.
   *
   * <p>Generality: the envelope is cardinality only (9..16 distinct TVars
   * on any workload) — no workload, account, or benchmark identity anywhere
   * on this path (INV-QUAL-006). INV-RTS-004: the global {@code
   * lockOrderId} acquisition order and the acquire-load validation pairing
   * with every release publication are unchanged on both paths.
   */
  /**
   * W35B v2 (Gate-2): flat sort capacity for overflow transactions. The
   * array is pooled with this root (see {@link #finishInner}); no
   * {@code ThreadLocal}, no sharing, no release protocol. See Note
   * [Flat-16 Overflow Envelope]: 9..16 distinct TVars ride the flat
   * branches; the {@code <= 8} paths never reach them, and 17+ keep the
   * general path.
   */
  private static final int FLAT_SORT_CAP = 16;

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
      // Wave 45: validated above under these same locks — publish without
      // the dead version re-check (see TVar.publishWriteLocked).
      // B3: fused census publication (see Note [B3 Fused Census
      // Publication] in TVar) — one call per written TVar, no outer
      // volatile census load; the census is loop-invariant (the log is
      // immutable from validation through publication).
      // B4: single-scan fused publication (See Note [B4 Fused Commit Publication]).
      // Same loop order, one indexOf per TVar instead of three dispatches.
      int census = writeCount();
      for (int i = 0; i < n; i++) {
        deferred = publishLockedWrite(order[i], deferred, census);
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

  /**
   * True when this transaction is the given transaction or one of its
   * ancestors (the only kinship under which aborting the given transaction
   * into this one is sound). Cold paths only (abort, nested commit); the
   * chain is short and fiber-private, so no lock is needed.
   */
  boolean isAncestorOfOrSelf(StmTxn descendant) {
    for (StmTxn t = descendant; t != null; t = t.parent) {
      if (t == this) {
        return true;
      }
    }
    return false;
  }

  /**
   * Condemn this transaction without merging anything: the next finish
   * aborts (or conflicts on a retry finish) and the owner re-runs. Used to
   * fail closed when an abort arrives for a stale or foreign child whose
   * reads must never poison this log.
   */
  void markCondemned() {
    condemned = true;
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
    // Post-G/H phase attribution: root completions by outcome. Nested
    // ({@code orElse}/{@code catchStm}) children merge into their parent
    // and are not counted separately; only parentless roots settle here.
    if (RtsCounters.ENABLED && parent == null) {
      if (out == Outcome.COMMITTED) {
        // Flat (inline-only log, no overflow maps) XOR general.
        if (flatFast) {
          RtsCounters.bumpStmFlatCommit();
        } else {
          RtsCounters.bumpStmGeneralCommit();
        }
      } else if (out == Outcome.ABORTED) {
        RtsCounters.bumpStmAbort();
      } else if (out == Outcome.CONFLICT) {
        RtsCounters.bumpStmConflictRetry();
      } else if (out == Outcome.RETRY) {
        RtsCounters.bumpStmRetryPark();
      }
    }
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
        // See Note [B4 Pooled Hand-Off Without Fiber Round-Trip]: the
        // outcome rides along so the hot COMMITTED path skips the two
        // provably dead flag stores (condemned would have aborted,
        // retryRequested would have parked).
        scrubForPool(out == Outcome.COMMITTED);
      }
      // See Note [B4 Pooled Hand-Off Without Fiber Round-Trip]: acquire
      // no longer nulls the cache, so the steady state still names this
      // root and the stash store (plus its G1 card mark on the tenured
      // Fiber) is skipped; the guard is exact and covers the first stash,
      // checkin-drained, fiber-reset, and cross-fiber finishes.
      if (fiber.stmTxnCache != this) {
        fiber.stmTxnCache = this;
      }
    }
    return out;
  }

  /*
   * Note [Nested Retry Never Parks]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A nested transaction (an {@code orElse} / {@code catchStm} child, whose
   * {@code parent} is non-null) that is asked to finish as-retry — or that
   * carries {@code retryRequested} — never registers retry watches, never
   * pins {@code blockedOn}, and never returns {@code RETRY}. Parking a
   * child would strand the park: the enclosing frame re-raises
   * {@code STM_RETRY} and the merged root parks again, so the child's group
   * stays OPEN with TVar-side watches and fiber tokens behind the root's
   * park. The root's wake then carries the root's canonical token while the
   * fiber still waits on it, but the child's earlier claim already ran the
   * fiber-wide cleanup and cancelled the root's group — a lost wakeup with
   * the fiber stranded BLOCKED and no watches left to fire. Returning
   * {@code CONFLICT} instead propagates the retry to the enclosing
   * {@code orElse} / {@code catchStm} / {@code atomically} arm, which owns
   * the single root park over the fully merged read set. Roots are
   * unaffected: every production as-retry finish runs on a parentless root.
   */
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
    if (parent != null && (asRetry || retryRequested)) {
      // See Note [Nested Retry Never Parks]: refuse the child park so the
      // retry propagates to the enclosing arm's single root park.
      note("stm-abort");
      return Outcome.CONFLICT;
    }
    if (asRetry || retryRequested) {
      return parkRetry(fiber);
    }
    if (overflowReads == null && overflowWrites == null) {
      return finishInline(fiber);
    }
    // Cold 9+-TVar arm (see finishInnerGeneral): outlined so the hot
    // inline dispatcher above stays small enough to inline into finish,
    // leaving headroom for the pair-commit acquisition below.
    return finishInnerGeneral(fiber);
  }

  /**
   * Cold general arm of {@link #finishInner} (9+ distinct TVars). The exact
   * pre-outline tail verbatim: the pooled flat scratch for 9..16-TVar logs
   * and the union-set general path for 17+. Kept out of the hot dispatcher
   * so it stays small enough to inline into {@link #finish} (same C2
   * inline-budget discipline as the read/write/commit outlines: the hot
   * entry keeps only the post-release census shape while cold arms ride
   * here). Lock hierarchy, JMM pairing, the outcome set, and the
   * every-exit scratch clearing (INV-HEAP-002) are unchanged.
   */
  private Outcome finishInnerGeneral(Fiber fiber) {
    // See Note [Flat-16 Overflow Envelope]: 9..16-TVar overflow logs ride
    // this pooled flat scratch (zero per-commit allocation; lockOrderFlat
    // returns -1 past capacity and 17+ keep the general path below). The
    // W35B ThreadLocal sort scratch is gone: on virtual-thread carriers
    // ThreadLocal.get() hashes into a per-virtual-thread map and defeats
    // escape analysis. The scratch travels with this pooled root (never
    // shared across fibers, never re-entered mid-commit) and is cleared on
    // every exit, so pooled retention stays empty (INV-HEAP-002). Gated on
    // parentless roots: nested children never touch the fiber-pooled flat
    // path.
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
      // Over 16 distinct TVars: lockOrderFlat may hold partial references, so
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
    // See Note [Dedicated-Entry Pre-Scan Exemption] below: the
    // production 1/2-TVar entries validate under their own acquisition
    // discipline (one ordered lock; ordered pair with single-held and
    // spin probes), so they precede the speculative pre-lock scan, which
    // stays on the general path.
    //
    // Wave 29AV: the whole stm-contended-bank shape (from/to) commits here:
    // deterministic two-lock order, zero array allocation, zero sort, direct
    // slot validation and write application (see finishInline2). Larger logs
    // keep the exact general path below. Traced 2-TVar commits ride the
    // general path (test/observed only): same validation, same write
    // application, same wake discipline, so the dedicated path stays
    // production-only and small.
    //
    // P0: single-TVar transactions commit through finishInline1: one lock,
    // no ordering, direct slot validation and publication. Traced 1-TVar
    // commits ride the general path exactly as before.
    // See Note [Single-TVar Inline Commit and Park].
    if (n == 1 && trace == NO_TRACE) {
      return finishInline1();
    }
    if (n == 2 && trace == NO_TRACE) {
      return finishInline2();
    }
    // W286-e05: dedicated 3-4 TVar inline commit (see finishInline34):
    // fused plain stale probe, 4-wide ordered locks, direct-slot
    // validation and publication. Traced 3-4 TVar commits ride
    // finishInlineGeneral exactly as traced 1-2 TVar commits do.
    if ((n == 3 || n == 4) && trace == NO_TRACE) {
      return finishInline34(n);
    }
    // W35B v2 (Gate-2): first-try 3-8 TVar commits go straight to the
    // ordered commit locks and validate authoritatively under them while
    // no concurrent invalidator can exist. W29Z-P3-T1 adds the
    // contended-only optimistic pre-lock scan below: on a second
    // capability a doomed inline commit otherwise pays the full ordered
    // lockInline traffic before the authoritative validation fails it.
    // readsStalePlain is lock-free (plain version reads, no allocation);
    // versions only increase on commit, so a stale observation implies
    // the locked check would fail too, while a fresh one proves nothing
    // (TOCTOU: readsValidLocked below stays authoritative).
    // Single-capability commits skip the scan exactly as before (the W35B
    // success-path win is preserved where a stale observation is
    // impossible).
    if (!RtsSwitchPoints.isSingleCapability() && readsStalePlain()) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    return finishInlineGeneral(n);
  }

  /*
   * Note [Dedicated-Entry Pre-Scan Exemption]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The production 1/2-TVar commit entries ({@link #finishInline1},
   * {@link #finishInline2}) run before the speculative pre-lock staleness
   * scan ({@link #readsStalePlain}) instead of after it. The scan is a
   * heuristic-only probe: a stale observation implies the authoritative
   * under-lock validation would fail too (versions increase monotonically),
   * while a fresh observation proves nothing (TOCTOU — the authoritative
   * acquire-load check under the held locks still runs on every path).
   * The pair entry carries its own fused gate-free probe instead (two
   * plain loads inline, no call, no switchpoint gate — see Note
   * [Pair-Commit Pre-Lock Staleness Probe]): fusing saves even the call
   * and gate on every successful commit while skipping both lock trips
   * for a commit that is already doomed, and the entry's own
   * single-held/TTAS probes (See Note [Single-Held Pre-Check Before the
   * Second Try-Lock], See Note [Slot-5 Ordered Try-Lock Commit]) still
   * catch invalidations that land after the fused probe. The single
   * entry rides the same probe discipline since W288 (see Note [W288
   * Single-TVar Contended Acquisition]): under contention its one lock
   * trip is exactly what a doomed commit must not pay, so it probes and
   * spins like the pair entry and validates under the held lock. The
   * general path (3+-TVar inline, traced, overflow)
   * keeps the shared scan: its lockInlineN acquisition has no
   * per-iteration probe, so the scan is its only early abort.
   * Generality is log-cardinality only (1-TVar transactions skip the
   * redundant probe; 2-TVar transactions ride the fused one) — no
   * workload, account, or benchmark identity anywhere on this path
   * (INV-QUAL-006). Zero new flags; the outcome set is unchanged.
   */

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
        // Wave 45: writes publish through TVar.publishWriteLocked — the
        // version re-check is dead here (readsValidLocked above ran under
        // these same locks, so no writer can interleave).
        // Flat-txn lane (see Note [Flat-Txn Direct-Slot Commit]): direct
        // slots — same publication, same lazily allocated deferred list,
        // zero keyAt/snapVerAt/writeAt dispatch.
        int wm = writeMask;
        int census = Integer.bitCount(wm);
        // B3: fused census publication (see Note [B3 Fused Census
        // Publication] in TVar) — one call per written slot, no outer
        // volatile census load, no eager drain list.
        if ((wm & 1) != 0) {
          deferred = t0.publishWriteFused(sv0, w0, deferred, census);
        }
        if ((wm & 2) != 0) {
          deferred = t1.publishWriteFused(sv1, w1, deferred, census);
        }
        if ((wm & 4) != 0) {
          deferred = t2.publishWriteFused(sv2, w2, deferred, census);
        }
        if ((wm & 8) != 0) {
          deferred = t3.publishWriteFused(sv3, w3, deferred, census);
        }
        if ((wm & 16) != 0) {
          deferred = t4.publishWriteFused(sv4, w4, deferred, census);
        }
        if ((wm & 32) != 0) {
          deferred = t5.publishWriteFused(sv5, w5, deferred, census);
        }
        if ((wm & 64) != 0) {
          deferred = t6.publishWriteFused(sv6, w6, deferred, census);
        }
        if ((wm & 128) != 0) {
          deferred = t7.publishWriteFused(sv7, w7, deferred, census);
        }
      } else {
        // Wave 29AS: traced write application is outlined (test/observed
        // transactions only) so the production NO_TRACE loop above keeps
        // this hot method small. Wave 45: publication cannot fail (the
        // read set validated above under these same locks).
        deferred = applyWritesTracedLocked(n);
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
   * W286-e05 dedicated 3-4 TVar inline commit. Same contract as {@link
   * #finishInline}, {@link #finishInline1}, and {@link #finishInline2}
   * restricted to {@code inlineSize} 3 or 4 with an overflow-free log:
   * a fused plain-load stale probe (direct slot compares, no {@link
   * #readsStalePlain} call), {@code lockOrderId}-ordered locks over four
   * locals ({@link #lockSmall34}, zero array/sort/list allocation),
   * authoritative acquire-load validation under the held locks, then
   * direct-slot publication of the written slots through {@link
   * TVar#publishWriteFused} (payload-before-version releases, lazily
   * allocated deferred list presized in {@link TVar#publishWriteFused}
   * by the write census, never allocated when nothing drains), and the
   * same D-028 post-commit-lock wake posting. Validation and
   * publication stay two separate passes under the held locks, so a
   * late validation failure can never observe an early write. Production
   * only ({@code NO_TRACE}, enforced by {@link #finishInline}); traced
   * 3-4 TVar commits ride {@link #finishInlineGeneral} exactly as
   * before. Generality is log cardinality only (INV-QUAL-006).
   */
  private Outcome finishInline34(int n) {
    if (t0.versionPlain() != sv0
        || t1.versionPlain() != sv1
        || (n > 2 && t2.versionPlain() != sv2)
        || (n > 3 && t3.versionPlain() != sv3)) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    lockSmall34(n);
    List<TVar.Watch> deferred = null;
    List<MessageWakeup> pending = null;
    try {
      if (t0.version() != sv0
          || t1.version() != sv1
          || (n > 2 && t2.version() != sv2)
          || (n > 3 && t3.version() != sv3)) {
        note("stm-abort");
        return Outcome.ABORTED;
      }
      int wm = writeMask;
      int census = Integer.bitCount(wm);
      if ((wm & 1) != 0) {
        deferred = t0.publishWriteFused(sv0, w0, deferred, census);
      }
      if ((wm & 2) != 0) {
        deferred = t1.publishWriteFused(sv1, w1, deferred, census);
      }
      if ((wm & 4) != 0) {
        deferred = t2.publishWriteFused(sv2, w2, deferred, census);
      }
      if ((wm & 8) != 0) {
        deferred = t3.publishWriteFused(sv3, w3, deferred, census);
      }
      note("stm-commit");
      if (deferred != null && !deferred.isEmpty()) {
        pending = collectWakes(deferred);
      }
    } finally {
      unlockSmall34(n);
    }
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
   * t1) write application through {@link TVar#publishWriteLocked} (the same
   * payload-before-version release publication, the same lazily allocated
   * deferred wake list; no version-failure abort — validation above is
   * authoritative under the held locks), and the same D-028
   * post-commit-lock wake posting (INV-RTS-004). Production-only
   * ({@code NO_TRACE}): traced 2-TVar commits ride {@link #finishInlineGeneral}
   * exactly as the general path does. Called only after the
   * single-capability and optimistic-staleness gates in {@link
   * #finishInline}, which are preserved.
   */
  /*
   * Note [Slot-5 Ordered Try-Lock Commit]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The multi-carrier 2-TVar commit below acquires its ordered
   * {@code lockOrderId} pair with try-lock plus bounded spinning instead of
   * blocking immediately. A holder's critical section is a handful of
   * release stores (validation plus publication, no blocking call), so a
   * waiter usually observes the release within nanoseconds; parking the
   * carrier (and later unparking it) costs microseconds and convoyed the
   * whole transfer shape under contention. Spinning first removes the
   * park/unpark round trip from the common contended interleaving.
   *
   * <p>While spinning, the waiter re-reads both expected versions with
   * plain loads. Versions increase monotonically (every commit publishes
   * {@code expectedVersion + 1}, never reset), so a stale observation
   * proves the authoritative under-lock validation would fail too: the
   * doomed commit aborts early without further lock traffic. A fresh
   * observation proves nothing (TOCTOU) and the authoritative check in
   * {@link #finishInline2Locked} still runs under both locks.
   *
   * <p>Lock hierarchy is unchanged: {@code commitLocks} (in {@code
   * lockOrderId} order) -&gt; {@code RtsLock} -&gt; edge. The pair is always
   * taken in {@code lockOrderId} order with the same partial-acquire
   * unwind as the blocking shell it replaces, and the spin budget falls
   * back to blocking {@code lock()} — progress never depends on winning a
   * race, so no livelock or starvation discipline is introduced. Spurious
   * early aborts are ordinary STM validation failures: the caller
   * re-runs the transaction body exactly as for a locked validation
   * failure (INV-RTS-004: no torn publish — nothing is written before
   * both locks are held and validation passes; no lost wakeup — nothing
   * was drained, so there is nothing to post).
   *
   * <p>JMM: only the heuristic spin probe uses plain loads — a lagging
   * plain read there only delays an early abort, never a commit (a spurious
   * mismatch from a torn or stale read is an ordinary STM validation
   * failure: the caller re-runs the body). The authoritative validation in
   * {@link #finishInline2Locked} stays acquire loads, exactly as {@link
   * #readsValidLocked}: the acquire pairs with every release publication
   * (lock-held {@code publishWriteLocked} via the lock handoff, lock-free
   * single-capability {@code VERSION.setRelease} directly), so no stale
   * commit can pass. Publication stays release stores in
   * payload-before-version order.
   *
   * <p>Generality: no workload, account, or benchmark identity appears
   * anywhere on this path — any 2-TVar transaction on any workload takes
   * the same acquisition discipline (INV-QUAL-006).
   */
  /*
   * Note [TTAS Ordered-Pair Acquisition]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The multi-carrier 2-TVar commit below acquires its ordered {@code
   * lockOrderId} pair test-and-test-and-set style, refining the discipline in
   * See Note [Slot-5 Ordered Try-Lock Commit]. The old spin
   * re-attempted {@code tryLock} (a CAS) on every iteration, so a waiter
   * hammered the holder's cache line with failed CAS traffic while the
   * holder's own release stores were still in flight — slowing the holder
   * and burning the spin budget on interconnect contention instead of lock
   * waiting. The waiter now spins on the volatile {@code isLocked()} read
   * (no CAS, no line ownership taken) and CAS-grabs with {@code tryLock}
   * only once the lock appears free; the last leg falls back to the
   * blocking {@code lock()}, which CAS-grabs immediately when the TTAS
   * observation was exact and parks only on a true lost race.
   *
   * <p>The staleness probe still runs on every spin iteration: versions
   * increase monotonically, so a stale plain observation proves the
   * authoritative under-lock validation would fail too and the doomed
   * commit aborts early with no lock held (first) or after releasing the
   * first lock (second). A fresh observation proves nothing (TOCTOU); the
   * authoritative acquire-load validation in {@link #finishInline2Locked}
   * still runs under both held locks. The budget still falls back to
   * blocking acquisition, so progress never depends on winning a race: no
   * livelock or starvation discipline is introduced, and the lock hierarchy
   * ({@code commitLock}s in {@code lockOrderId} order -&gt; {@code
   * RtsLock} -&gt; edge) and its partial-acquire unwind are unchanged.
   *
   * <p>JMM: the TTAS observation is a volatile read and the grab is the
   * same CAS the old spin used — no barrier is added to or removed from
   * the commit protocol (INV-RTS-004). Only the heuristic spin probe uses
   * plain loads, exactly as before.
   *
   * <p>Generality: the acquisition shape is transaction-cardinality only
   * (any 2-TVar multi-carrier commit on any workload spins TTAS; 1-TVar
   * commits take one lock in {@link #finishInline1}, 3+-TVar commits ride
   * {@link #lockInlineN}) — no workload, account, or benchmark identity
   * anywhere on this path (INV-QUAL-006).
   */
  /*
   * Note [Single-Held Pre-Check Before the Second Try-Lock]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * After {@code first} is held (immediately or after the TTAS spin above)
   * and before {@code second} is attempted, the pair commit re-reads both
   * expected versions with the same plain-load heuristic probe ({@link
   * #staleOrderedPair}). Versions increase monotonically (every commit
   * publishes {@code expectedVersion + 1}, never reset), so a stale
   * observation proves the authoritative under-both-locks validation in
   * {@link #finishInline2Locked} would fail too: the doomed commit releases
   * {@code first} and aborts without ever touching {@code second} — no
   * second CAS, no second spin, no second park, and a shorter first-hold
   * for neighbours waiting on it. A fresh observation proves nothing
   * (TOCTOU) and the authoritative acquire-load validation under both held
   * locks still runs. Early aborts are ordinary STM validation failures:
   * the caller re-runs the transaction body exactly as for a locked
   * validation failure (INV-RTS-004: no torn publish — nothing is written
   * before both locks are held and validation passes; no lost wakeup —
   * nothing was drained, so there is nothing to post). Lock hierarchy and
   * partial-acquire unwind are unchanged ({@code commitLock}s in {@code
   * lockOrderId} order -> {@code RtsLock} -> edge); progress never depends
   * on winning a race (the blocking {@code lock()} fallback below is
   * retained).
   *
   * <p>JMM: only the heuristic single-held probe uses plain loads — a
   * lagging plain read there only delays an early abort, never a commit.
   * The authoritative validation stays acquire loads, exactly as {@link
   * #readsValidLocked}: the acquire pairs with every release publication.
   *
   * <p>Generality: the acquisition shape is transaction-cardinality only
   * (any 2-TVar multi-carrier commit on any workload takes the same
   * single-held pre-check) — no workload, account, or benchmark identity
   * anywhere on this path (INV-QUAL-006).
   */
  /*
   * Spin budget for the ordered-pair TTAS acquisition below. Sized to cover
   * microsecond-scale holder sections: a holder's critical section is a
   * handful of release stores plus two lock handoffs (hundreds of
   * nanoseconds even with cache-line transfer under contention), so a few
   * hundred {@code onSpinWait} iterations ride the wait out while the
   * waiter observes the lock go free and CAS-grabs it with no AQS queue,
   * no Node allocation, and no carrier park/unpark. JFR on a 4-worker
   * contended 2-TVar transfer ring shows the unlock-queue machinery ({@code
   * ReentrantLock.unlock} via {@code signalNext}) as the top contended
   * sample cluster: waiters that exhaust a shorter budget fall into the
   * blocking {@code lock()} and queue even for sub-microsecond holds,
   * convoying every subsequent handoff through park/unpark. The blocking
   * fallback below is retained for longer holds (a descheduled holder, a
   * test-held lock): progress never depends on winning a race.
   */
  private static final int COMMIT_PAIR_SPIN_TRIES = 512;

  /**
   * See Note [Slot-5 Ordered Try-Lock Commit].
   * See Note [TTAS Ordered-Pair Acquisition].
   * See Note [Single-Held Pre-Check Before the Second Try-Lock].
   * Acquire {@code first} then {@code second} (caller
   * established {@code lockOrderId} order) test-and-test-and-set style,
   * falling back to blocking {@code lock()} when the budget is exhausted.
   * Returns {@code true} with both locks held, or {@code false} when a
   * stale version observation proved the commit doomed (caller aborts; the
   * first lock is released before returning {@code false}).
   */
  private static boolean acquireOrderedPair(
      TVar first, TVar second, long firstExpect, long secondExpect) {
    if (!first.commitLock.tryLock()) {
      boolean held = false;
      int spins = COMMIT_PAIR_SPIN_TRIES;
      while (!held && first.commitLock.isLocked()) {
        if (staleOrderedPair(first, second, firstExpect, secondExpect)) {
          return false;
        }
        if (--spins == 0) {
          first.commitLock.lock();
          held = true;
        } else {
          Thread.onSpinWait();
        }
      }
      if (!held && !first.commitLock.tryLock()) {
        first.commitLock.lock();
      }
    }
    // See Note [Single-Held Pre-Check Before the Second Try-Lock]: with only
    // the first lock held, a stale plain observation already proves the
    // authoritative under-both-locks validation would fail, so release the
    // first lock and abort before touching the second lock at all.
    if (staleOrderedPair(first, second, firstExpect, secondExpect)) {
      first.commitLock.unlock();
      return false;
    }
    if (!second.commitLock.tryLock()) {
      int spins = COMMIT_PAIR_SPIN_TRIES;
      while (second.commitLock.isLocked()) {
        if (staleOrderedPair(first, second, firstExpect, secondExpect)) {
          first.commitLock.unlock();
          return false;
        }
        if (--spins == 0) {
          break;
        }
        Thread.onSpinWait();
      }
      second.commitLock.lock();
    }
    return true;
  }

  /** Plain-load staleness probe for {@link #acquireOrderedPair} (heuristic only). */
  private static boolean staleOrderedPair(
      TVar first, TVar second, long firstExpect, long secondExpect) {
    return first.versionPlain() != firstExpect || second.versionPlain() != secondExpect;
  }

  /**
   * W288: single-TVar sibling of the {@link #acquireOrderedPair} first-lock
   * arm (see Note [W288 Single-TVar Contended Acquisition] below). A plain
   * stale observation aborts before any lock traffic; a contended lock is
   * taken test-and-test-and-set style with a bounded spin re-probing
   * staleness each iteration (versions are monotonic, so a stale spin
   * observation proves the caller's under-lock validation would fail too),
   * falling back to blocking {@code lock()} only when the budget is
   * exhausted — the same CAS the old blocking entry used, so no AQS queue
   * node is allocated on the spin-success path and no barrier changes
   * (INV-RTS-004). Returns {@code true} with the lock held, {@code false}
   * with the lock not held (caller aborts / reports invalid).
   */
  private static boolean acquireSingle(TVar tv, long expect) {
    if (tv.versionPlain() != expect) {
      return false;
    }
    if (!tv.commitLock.tryLock()) {
      boolean held = false;
      int spins = COMMIT_PAIR_SPIN_TRIES;
      while (!held && tv.commitLock.isLocked()) {
        if (tv.versionPlain() != expect) {
          return false;
        }
        if (--spins == 0) {
          tv.commitLock.lock();
          held = true;
        } else {
          Thread.onSpinWait();
        }
      }
      if (!held && !tv.commitLock.tryLock()) {
        tv.commitLock.lock();
      }
    }
    return true;
  }

  /*
   * Note [Pair-Commit Pre-Lock Staleness Probe]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The production 2-TVar commit below opens with a fused gate-free
   * staleness probe (two plain version loads, no call, no switchpoint
   * read) before either commit lock is touched. TVar versions increase
   * monotonically (every commit publishes {@code expectedVersion + 1},
   * never reset), so a stale observation proves the authoritative
   * under-both-locks validation in {@link #finishInline2Locked} would
   * fail too: the doomed commit aborts with zero lock traffic — no
   * {@code tryLock} CAS, no AQS queue/park churn, no single-held window
   * convoying neighbours waiting on either lock. A fresh observation
   * proves nothing (TOCTOU) and the ordered acquisition below still runs
   * with all its probes plus the authoritative acquire-load validation.
   *
   * <p>This is deliberately NOT the shared {@link #readsStalePlain} scan
   * the general path uses (see Note [Dedicated-Entry Pre-Scan
   * Exemption]): fusing the two loads inline keeps this entry small
   * enough to inline (no call, no bounds checks, no switchpoint gate —
   * the probe is valid on every path, and this entry runs only off the
   * single-capability lane anyway), while the general path keeps the
   * shared scan. Early aborts are ordinary STM validation failures: the
   * caller re-runs the transaction body exactly as for a locked
   * validation failure (INV-RTS-004: nothing is published before both
   * locks are held and validation passes; nothing was drained, so there
   * is nothing to post).
   *
   * <p>JMM: only this heuristic probe uses plain loads — a lagging plain
   * read only delays an early abort, never a commit (a spurious mismatch
   * is an ordinary validation failure; a spuriously fresh observation
   * still meets the authoritative acquire-load check under both locks,
   * which pairs with every release publication). Publication stays
   * payload-before-version release stores.
   *
   * <p>Generality: the probe is transaction-cardinality only (any 2-TVar
   * transaction on any workload takes it) — no workload, account, or
   * benchmark identity anywhere on this path (INV-QUAL-006). Zero new
   * flags; the outcome set is unchanged.
   */
  private Outcome finishInline2() {
    // See Note [Pair-Commit Pre-Lock Staleness Probe]: order-independent
    // (equality against the slot's own expectation), so it runs before the
    // lockOrderId ordering below.
    if (t0.versionPlain() != sv0 || t1.versionPlain() != sv1) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    TVar first = t0;
    TVar second = t1;
    long firstExpect = sv0;
    long secondExpect = sv1;
    if (t1.lockOrderId < t0.lockOrderId) {
      first = t1;
      second = t0;
      firstExpect = sv1;
      secondExpect = sv0;
    }
    // See Note [Slot-5 Ordered Try-Lock Commit]: same order and unwind as
    // the blocking shell it replaces; a stale observation aborts the doomed
    // commit, otherwise both locks are held below. The validated body lives
    // in finishInline2Locked so this entry stays small enough to inline.
    if (!acquireOrderedPair(first, second, firstExpect, secondExpect)) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    List<MessageWakeup> pending;
    try {
      pending = finishInline2Locked();
    } finally {
      second.commitLock.unlock();
      first.commitLock.unlock();
    }
    if (pending == LOCKED_ABORTED) {
      return Outcome.ABORTED;
    }
    return postPairWakesCommitted(pending);
  }

  /**
   * B3 cold outline of the {@link #finishInline2} wake-posting tail. Runs
   * only when a committed pair actually drained watchers (the common
   * unwatched path passes {@code null}, the common traced path never
   * reaches the pair entry). Kept out of the hot entry so it stays small
   * enough to inline into {@link #finishInline}. D-028 posting discipline
   * is unchanged: owner wakes post only after the commit locks are
   * released.
   */
  private Outcome postPairWakesCommitted(List<MessageWakeup> pending) {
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
   * and write application, same lazily allocated deferred wake list, same
   * D-028 collect-under-locks via {@link #collectWakes}. Wave 45: writes
   * publish through {@link TVar#publishWriteLocked} — the version re-check
   * is dead here (both locks held since the validation above, so no writer
   * can interleave). Returns the pending wakes (possibly {@code null} when
   * nothing drained), or {@link #LOCKED_ABORTED} by identity on validation
   * failure; never posts.
   */
  private List<MessageWakeup> finishInline2Locked() {
    // Authoritative validation under the held ordered pair: acquire loads,
    // exactly as readsValidLocked (see Note [Slot-5 Ordered Try-Lock
    // Commit] — only the heuristic spin probe uses plain loads).
    if (t0.version() != sv0 || t1.version() != sv1) {
      note("stm-abort");
      return LOCKED_ABORTED;
    }
    List<TVar.Watch> deferred = null;
    int wm = writeMask;
    int census = Integer.bitCount(wm);
    if ((wm & 1) != 0) {
      // B3: single authoritative census read inside the fused entry (see
      // Note [B3 Fused Census Publication] in TVar) — no outer volatile
      // load, no eager list.
      deferred = t0.publishWriteFused(sv0, w0, deferred, census);
    }
    if ((wm & 2) != 0) {
      deferred = t1.publishWriteFused(sv1, w1, deferred, census);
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
    // W286-e05: presize to the drained count (at most one wake per retry
    // group, never more than drained watches) — one exact-size backing
    // array instead of default-size growth on the watcher-drain path.
    List<MessageWakeup> pending = new ArrayList<>(deferred.size());
    TVar.collectRetryWakes(deferred, pending);
    return pending;
  }

  /*
   * Note [Single-TVar Inline Commit and Park]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A parentless transaction touching exactly one TVar commits ({@link
   * #finishInline1}) and parks ({@link #parkInline1}) under that TVar's
   * single {@code commitLock}: no {@code lockOrderId} ordering (one lock
   * needs no order), no {@link #lockInlineN} dispatch, no union set. The
   * contract otherwise matches the 2-TVar pair path bit for bit: the same
   * authoritative acquire-load validation under the held lock ({@link
   * TVar#version}, exactly as {@link #readsValidLocked}), the same
   * payload-before-version release publication through {@link
   * TVar#publishWriteLocked} (the version re-check is dead there — the
   * read set validated above under this same lock, so no writer can
   * interleave — exactly as the pair path), the same lazily allocated
   * deferred wake list (allocated only when a committed TVar actually has
   * watchers to drain), and the same D-028 post-commit-lock wake posting
   * (INV-RTS-004: {@code commitLock} -&gt; {@code RtsLock} -&gt; edge,
   * unchanged; the park registers its single watch under the held commit
   * lock plus {@code RtsLock} with the same H3 revalidation and the same
   * canonical-head {@code blockedOn} pin as the general path).
   *
   * <p>Read-only single-TVar transactions need no separate path: the
   * write application is already mask-gated, so a read-only commit
   * validates under the one lock and publishes nothing, and a read-only
   * park validates and registers the same single watch. Traced 1-TVar
   * transactions ride {@link #finishInlineGeneral} exactly as before, so
   * the dedicated path stays production-only ({@code NO_TRACE}).
   *
   * <p>Generality: the discriminator is log cardinality only (exactly one
   * distinct TVar on any workload) — no workload, account, or benchmark
   * identity anywhere on this path (INV-QUAL-006).
   */

  /*
   * Note [W288 Single-TVar Contended Acquisition]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The dedicated 1-TVar commit used to enter through a bare blocking
   * {@code commitLock.lock()}: every contended single-cell commit (the
   * hot counter/balance shape) queued on the AQS, allocating a waiter
   * node and parking the carrier even when the transaction was already
   * doomed by a fresher version — while the 2-TVar pair entry right
   * below/above it already aborted doomed commits lock-free and spun
   * TTAS on a fresh one. The single entry now acquires through {@link
   * #acquireSingle}: one plain version probe (monotonic versions make a
   * stale observation decisive), then {@code tryLock}, then a bounded
   * TTAS spin ({@code COMMIT_PAIR_SPIN_TRIES}, re-probing staleness per
   * iteration), then the same blocking {@code lock()} fallback. The
   * authoritative acquire-load validation in {@link #finishInline1Locked}
   * still runs under the held lock, publication still goes through
   * {@link TVar#publishWriteFused} payload-before-version, and the D-028
   * post-release wake posting is unchanged (INV-RTS-002/004): only the
   * doomed-commit lock trip and the spin-success AQS node are gone.
   * {@link #validateInline1} rides the same acquisition, so validation
   * of a stale 1-TVar log is likewise lock-free. Generality is
   * log-cardinality only (exactly one distinct TVar on any workload) —
   * no workload identity anywhere (INV-QUAL-006). Zero new flags.
   */

  /**
   * P0 dedicated 1-TVar inline commit. Same contract as {@link #finishInline2}
   * restricted to {@code inlineSize == 1}: the single commit lock (no
   * ordering), direct slot validation and write application, the same
   * lazily allocated deferred wake list, and the same D-028 post-lock wake
   * posting. Production-only ({@code NO_TRACE}, enforced by {@link
   * #finishInline}). See Note [Single-TVar Inline Commit and Park].
   */
  private Outcome finishInline1() {
    // See Note [W288 Single-TVar Contended Acquisition]: doomed contended
    // commits abort here with zero lock traffic instead of parking.
    if (!acquireSingle(t0, sv0)) {
      note("stm-abort");
      return Outcome.ABORTED;
    }
    List<MessageWakeup> pending;
    try {
      pending = finishInline1Locked();
    } finally {
      t0.commitLock.unlock();
    }
    if (pending == LOCKED_ABORTED) {
      return Outcome.ABORTED;
    }
    // D-028: owner wake posts only after the commit lock is released.
    if (pending != null && !pending.isEmpty()) {
      TVar.postRetryWakes(pending, trace);
    }
    return Outcome.COMMITTED;
  }

  /**
   * P0 locked body of {@link #finishInline1}. Caller holds the single
   * commit lock. Production-only: direct slot validation and write
   * application, same lazily allocated deferred wake list, same D-028
   * collect-under-lock via {@link #collectWakes}. Returns the pending
   * wakes (possibly {@code null} when nothing drained), or {@link
   * #LOCKED_ABORTED} by identity on validation failure; never posts.
   */
  private List<MessageWakeup> finishInline1Locked() {
    // Authoritative validation under the held lock: acquire load, exactly
    // as readsValidLocked. See Note [Single-TVar Inline Commit and Park].
    if (t0.version() != sv0) {
      note("stm-abort");
      return LOCKED_ABORTED;
    }
    List<TVar.Watch> deferred = null;
    if ((writeMask & 1) != 0) {
      // W291: fused single-write publication (Note [W291 Single-TVar Fused Commit]
      // in TVar) — one call carries the SEQ-bracketed
      // releases, the post-release census, and the lazy drain; the census
      // presize is the literal single write, no bitCount.
      deferred = t0.publishWriteFusedSingle(sv0, w0, deferred);
    }
    note("stm-commit");
    if (deferred != null && !deferred.isEmpty()) {
      return collectWakes(deferred);
    }
    return null;
  }

  /*
   * Note [B4 Fused Commit Publication]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The general commit paths resolved every written TVar with three
   * independent dispatches ({@code hasWrite}, {@code snapshotVersionOf},
   * {@code writeOf}) — three {@code indexOf} scans (plus overflow-map
   * lookups) per written TVar per commit, on top of the sort and the lock
   * traffic. The helpers below fuse the resolution into one scan: {@link
   * #publishInlineSlotWrite} names the slot directly (one mask test, one
   * fused publication), {@link #publishLockedWrite} does the single {@code
   * indexOf} and delegates (inline slots ride the direct helper, overflow
   * keys keep the exact map resolution with the exact live-version
   * fallback). Validation ({@link #readsValidLocked} under the held
   * ordered locks), publication (payload-before-version release via {@link
   * TVar#publishWriteFused}), the lazily allocated drain list, and the
   * D-028 post-commit-lock wake posting are unchanged; the published set
   * and values are identical, only the redundant re-scans are gone
   * (INV-RTS-004). Each caller's iteration order is unchanged, so the
   * drain-list order and wake-post order match the pre-fusion sequence
   * exactly. The lock hierarchy (commitLock -> RtsLock -> edge) is
   * unchanged. Generality is log-cardinality only (any inline/overflow log
   * on any workload) — no workload, account, or benchmark identity
   * anywhere on this path (INV-QUAL-006). Zero new flags.
   */

  /**
   * B4: fused single-scan write publication for one locked TVar (see Note
   * [B4 Fused Commit Publication]). One {@code indexOf}: inline slots ride
   * {@link #publishInlineSlotWrite}, overflow keys keep the exact map
   * resolution (presence test, then the snapshot version with the exact
   * pre-fusion live-version fallback). Requires: caller holds this TVar's
   * {@code commitLock}; the read set validated above under these same
   * locks.
   */
  private List<TVar.Watch> publishLockedWrite(TVar tv, List<TVar.Watch> deferred, int census) {
    int i = indexOf(tv);
    if (i >= 0) {
      return publishInlineSlotWrite(i, deferred, census);
    }
    if (overflowWrites == null || !overflowWrites.containsKey(tv)) {
      return deferred;
    }
    TVar.Snapshot s = overflowReads == null ? null : overflowReads.get(tv);
    long expect = s == null ? tv.version() : s.version;
    return tv.publishWriteFused(expect, overflowWrites.get(tv), deferred, census);
  }

  /**
   * B4: direct-slot write publication for inline slot {@code i} (see Note
   * [B4 Fused Commit Publication]). One mask test and one fused {@link
   * TVar#publishWriteFused}; read-only slots pass the deferred list
   * through. Requires: caller holds this slot's {@code commitLock}; the
   * read set validated above under these same locks.
   */
  private List<TVar.Watch> publishInlineSlotWrite(int i, List<TVar.Watch> deferred, int census) {
    switch (i) {
      case 0:
        return (writeMask & 1) == 0 ? deferred : t0.publishWriteFused(sv0, w0, deferred, census);
      case 1:
        return (writeMask & 2) == 0 ? deferred : t1.publishWriteFused(sv1, w1, deferred, census);
      case 2:
        return (writeMask & 4) == 0 ? deferred : t2.publishWriteFused(sv2, w2, deferred, census);
      case 3:
        return (writeMask & 8) == 0 ? deferred : t3.publishWriteFused(sv3, w3, deferred, census);
      case 4:
        return (writeMask & 16) == 0 ? deferred : t4.publishWriteFused(sv4, w4, deferred, census);
      case 5:
        return (writeMask & 32) == 0 ? deferred : t5.publishWriteFused(sv5, w5, deferred, census);
      case 6:
        return (writeMask & 64) == 0 ? deferred : t6.publishWriteFused(sv6, w6, deferred, census);
      default:
        return (writeMask & 128) == 0 ? deferred : t7.publishWriteFused(sv7, w7, deferred, census);
    }
  }

  /**
   * Wave 29AS outlined traced-path write application for {@link
   * #finishInline} (test/observed transactions only; the production {@link
   * #NO_TRACE} path keeps its direct-slot loop inline). Applies every written
   * inline slot's payload under the already-held ordered commit locks,
   * allocating the deferred wake list lazily exactly as the pre-outline loop
   * did. Wave 45: publishes through {@link TVar#publishWriteLocked} — the
   * version re-check is dead here (the caller validated under these same
   * locks in {@link #readsValidLocked}), so this always succeeds and returns
   * the deferred list (possibly {@code null} when no committed TVar drained
   * watchers). Caller holds the commit locks; lock ordering ({@code
   * lockOrderId}), payload-before-version publication, and D-028
   * deferred-wake discipline are unchanged.
   */
  private List<TVar.Watch> applyWritesTracedLocked(int n) {
    List<TVar.Watch> deferred = null;
    // B3: fused census publication (see Note [B3 Fused Census Publication]
    // in TVar) — the traced publication, notes, and lazily allocated drain
    // list are unchanged, only the outer volatile census load is gone.
    // B4: single-scan slot publication (See Note [B4 Fused Commit Publication]).
    // The slot index is the loop counter, so no indexOf re-scan per slot.
    int census = Integer.bitCount(writeMask);
    for (int i = 0; i < n; i++) {
      deferred = publishInlineSlotWrite(i, deferred, census);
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
  private boolean readsValidSingleCapPlain(int n) {
    // Single-capability plain-version validation over the inline slots in
    // slot order. Same loads and same short-circuit order as the former
    // inline chain; NO_TRACE carries no trace so a mismatch returns false
    // with no note. Cold outline: C2 inlines this tiny leaf back into the
    // hot entry while the bytecode budget counts the call, not the chain.
    if (n > 0 && t0.versionPlain() != sv0) {
      return false;
    }
    if (n > 1 && t1.versionPlain() != sv1) {
      return false;
    }
    if (n > 2 && t2.versionPlain() != sv2) {
      return false;
    }
    if (n > 3 && t3.versionPlain() != sv3) {
      return false;
    }
    if (n > 4 && t4.versionPlain() != sv4) {
      return false;
    }
    if (n > 5 && t5.versionPlain() != sv5) {
      return false;
    }
    if (n > 6 && t6.versionPlain() != sv6) {
      return false;
    }
    if (n > 7 && t7.versionPlain() != sv7) {
      return false;
    }
    return true;
  }

  private Outcome finishInlineSingleCap(int n) {
    // Wave 29AX: the hot entry keeps only the post-release census shape
    // (W29W graduate, committed on) so it stays small enough to inline
    // into finishInline. The plain-version validation chain lives in
    // readsValidSingleCapPlain below (same loads, same order, same
    // no-note ABORTED on mismatch: NO_TRACE carries no trace either way).
    if (!readsValidSingleCapPlain(n)) {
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
    // applies through the bank-pair helper below; every other mask rides
    // the general helper (same publication, same census, same abort) so
    // this entry stays small enough to inline into finishInline (Wave 29AX
    // budget: Code < 250B). Slice B: each helper verifies the
    // single-carrier gate ONCE for its batch and publishes through
    // TVar.publishWriteSingleCap (fused release-before-census, no per-slot
    // re-check); a batch that observes the gate lost keeps the exact legacy
    // per-slot re-checking path below, locked fallback included.
    List<TVar.Watch> deferred;
    if (n == 2 && wm == 3) {
      deferred = applyBankPairSingleCap();
    } else {
      deferred = applyGeneralSingleCap(wm);
    }
    if (deferred == TVar.COMMIT_ABORTED) {
      return Outcome.ABORTED;
    }
    if (deferred != null && !deferred.isEmpty()) {
      postSingleCapWakes(deferred);
    }
    return Outcome.COMMITTED;
  }

  /**
   * Slice B bank-pair batch for {@link #finishInlineSingleCap} (2 TVars,
   * both written). Verifies the single-carrier gate once for the pair;
   * verified pairs publish through {@link TVar#publishWriteSingleCap} with
   * no per-slot re-check, while a pair that observes the gate lost keeps
   * the exact legacy per-slot re-checking inline apply below. Outlined so
   * the hot entry above stays under the Wave 29AX inline budget.
   */
  private List<TVar.Watch> applyBankPairSingleCap() {
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      List<TVar.Watch> deferred = t0.publishWriteSingleCap(sv0, w0, null, 2);
      if (deferred != TVar.COMMIT_ABORTED) {
        deferred = t1.publishWriteSingleCap(sv1, w1, deferred, 2);
      }
      return deferred;
    }
    List<TVar.Watch> deferred = t0.applyWriteSingleCap(sv0, w0, null, 2);
    if (deferred == TVar.COMMIT_ABORTED) {
      return TVar.COMMIT_ABORTED;
    }
    return t1.applyWriteSingleCap(sv1, w1, deferred, 2);
  }

  /**
   * Slice B general-mask batch for {@link #finishInlineSingleCap}. Verifies
   * the single-carrier gate once for the batch; verified batches ride
   * {@link #applySingleCapSlotsVerified} (no per-slot re-check), unverified
   * batches ride {@link #applySingleCapSlots} exactly as before. Outlined
   * so the hot entry above stays under the Wave 29AX inline budget.
   */
  private List<TVar.Watch> applyGeneralSingleCap(int wm) {
    if (singleCapMounted && RtsSwitchPoints.isSingleCarrierCapability()) {
      return applySingleCapSlotsVerified(wm, Integer.bitCount(wm));
    }
    return applySingleCapSlots(wm, Integer.bitCount(wm));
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
   * Slice B verified-batch sibling of {@link #applySingleCapSlots}: the same
   * per-slot contract in slot order (fused release publication, post-release
   * census, {@link TVar#COMMIT_ABORTED} by identity on version failure,
   * lazily allocated deferred list), but through {@link
   * TVar#publishWriteSingleCap} with no per-slot carrier re-check. Callers
   * ({@link #applyBankPairSingleCap}, {@link #applyGeneralSingleCap})
   * verify {@link RtsSwitchPoints#isSingleCarrierCapability()} once for the
   * batch before delegating here.
   */
  private List<TVar.Watch> applySingleCapSlotsVerified(int wm, int census) {
    List<TVar.Watch> deferred = null;
    if ((wm & 1) != 0) {
      deferred = t0.publishWriteSingleCap(sv0, w0, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 2) != 0) {
      deferred = t1.publishWriteSingleCap(sv1, w1, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 4) != 0) {
      deferred = t2.publishWriteSingleCap(sv2, w2, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 8) != 0) {
      deferred = t3.publishWriteSingleCap(sv3, w3, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 16) != 0) {
      deferred = t4.publishWriteSingleCap(sv4, w4, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 32) != 0) {
      deferred = t5.publishWriteSingleCap(sv5, w5, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 64) != 0) {
      deferred = t6.publishWriteSingleCap(sv6, w6, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    if ((wm & 128) != 0) {
      deferred = t7.publishWriteSingleCap(sv7, w7, deferred, census);
      if (deferred == TVar.COMMIT_ABORTED) {
        return TVar.COMMIT_ABORTED;
      }
    }
    return deferred;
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
      // Wave 45: validated above under these same locks — publish without
      // the dead version re-check (see TVar.publishWriteLocked).
      // B3: fused census publication (see Note [B3 Fused Census
      // Publication] in TVar) — one call per written TVar, no outer
      // volatile census load; the census is loop-invariant (the log is
      // immutable from validation through publication).
      // B4: single-scan fused publication (See Note [B4 Fused Commit Publication]).
      // Same loop order, one indexOf per TVar instead of three dispatches.
      int census = writeCount();
      for (int i = 0, n = locked.size(); i < n; i++) {
        deferred = publishLockedWrite(locked.get(i), deferred, census);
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
    order.sort(LOCK_ORDER);
    return order;
  }

  private Outcome parkRetry(Fiber fiber) {
    if (readCount() == 0) {
      note("stm-retry");
      Scheduler sched = fiber.scheduler;
      if (sched != null && sched.timeoutQueue().hasArmedFor(fiber)) {
        // T5866: `timeout n (evaluate x)` with x = atomically retry (empty
        // read set) must park until the armed timeout throws into the
        // fiber, exactly like native GHC's BlockedOnSTM park; the abort
        // below would raise BlockedIndefinitelyOnSTM at once and beat the
        // timeout. Park watch-less on a canonical-edge group: no TVar can
        // ever wake it, only async delivery (clearBlockForAsync's STM leg)
        // or deadlock census (blockedOn instanceof StmRetryGroup) can.
        long token = NEXT_TOKEN.getAndIncrement();
        WaitEdge e0 = new WaitEdge(
            WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, null, fiber, token);
        StmRetryGroup group = new StmRetryGroup(fiber, e0);
        e0.resource = group;
        synchronized (RtsLock.LOCK) {
          fiber.blockedOn = group;
          fiber.waitToken = e0;
        }
        return Outcome.RETRY;
      }
      // Boundary: empty-read-set retry with nobody to wake it — abort
      // rather than park forever (M9; AtomicallyFrame raises
      // blockedIndefinitelyOnSTM on this outcome).
      note("stm-abort");
      return Outcome.ABORTED;
    }
    if (overflowReads == null && overflowWrites == null) {
      return parkInline(fiber);
    }
    // See Note [Flat-16 Overflow Envelope]: 9..16-TVar overflow logs ride
    // this pooled flat scratch (zero per-park allocation; lockOrderFlat
    // returns -1 past capacity and 17+ keep the general path below).
    // Gated on parentless roots: nested children never touch the
    // fiber-pooled flat path and always park over the general path. The
    // scratch is cleared on every exit (INV-HEAP-002).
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
    //
    // P0: single-TVar retry parks skip it through parkInline1.
    // See Note [Single-TVar Inline Commit and Park].
    if (inlineSize == 1) {
      return parkInline1(fiber);
    }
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
      // watchGroupedUnderLock takes no lock, only the held RtsLock section,
      // and no commit locks), so both sides of the state machine observe
      // the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < n; i++) {
          TVar tv = keyAt(i);
          WaitEdge e = i == 0 ? e0 : edgeFor(fiber, tv, token);
          tv.watchGroupedUnderLock(fiber, e, e0, group);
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
    // P2 stm-contended-bank remediation: the waitq-registration arm lives in
    // the cold outline below so this hot entry (ordered two-lock shell plus
    // H3 revalidation) stays under C2 FreqInlineSize (325 B). Same locks,
    // same revalidation, same registration — only the outline moved.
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
      return parkInline2Registered(fiber);
    } finally {
      if (locked > 1) {
        second.commitLock.unlock();
      }
      first.commitLock.unlock();
    }
  }

  /**
   * Cold outline of the {@link #parkInline2} waitq-registration arm. Runs
   * only after the H3 revalidation passed, under both ordered commit locks
   * (insertion-order registration, canonical-head {@code blockedOn} pin, and
   * the D-028 cancel boundary are exactly the pre-outline sequence).
   * Fiber-private log plus held commit locks: no new synchronization, no new
   * allocation, no changed wake identity.
   */
  private Outcome parkInline2Registered(Fiber fiber) {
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
    // watchGroupedUnderLock takes no lock, only the held RtsLock section,
    // and no commit locks), so both sides of the state machine observe the
    // same record set.
    synchronized (RtsLock.LOCK) {
      t0.watchGroupedUnderLock(fiber, e0, e0, group);
      fiber.stmWatchTokens.add(new StmWatch(t0, token, e0, group));
      t1.watchGroupedUnderLock(fiber, e1, e0, group);
      fiber.stmWatchTokens.add(new StmWatch(t1, token, e1, group));
      // Grouped-park identity: the canonical (read head) TVar is pinned
      // so blockedOn agrees with waitToken and the accepted orElse park
      // oracle; both TVars stay watched.
      fiber.blockedOn = t0;
    }
    return Outcome.RETRY;
  }

  /**
   * P0 dedicated 1-TVar inline retry park. Same contract as {@link #parkInline2}
   * restricted to {@code inlineSize == 1}: the single commit lock (no
   * ordering), the same H3 revalidation (ST4-3 &rarr; CONFLICT, not M9),
   * the same D-028 grouped park (one per-TVar RESOURCE_TO_WAITER edge which
   * is also the canonical protocol token), and the same canonical-head
   * {@code blockedOn} pin. Watch registration runs under the commit lock
   * plus {@link RtsLock#LOCK} exactly like the general path.
   * See Note [Single-TVar Inline Commit and Park].
   */
  private Outcome parkInline1(Fiber fiber) {
    t0.commitLock.lock();
    try {
      // H3: revalidate before watch registration (ST4-3 &rarr; CONFLICT, not M9).
      if (t0.version() != sv0) {
        note("stm-abort");
        return Outcome.CONFLICT;
      }
      long token = NEXT_TOKEN.getAndIncrement();
      if (fiber.stmWatchTokens == null) {
        fiber.stmWatchTokens = new ArrayList<>();
      }
      // D-028: the single edge is both the per-TVar RESOURCE_TO_WAITER
      // edge (correct edge.resource) and the canonical protocol token.
      // The group link and the watchlist append happen together under
      // RtsLock while the commit lock is held (commitLock -&gt; RtsLock
      // -&gt; edge; no reverse acquisition — watchGroupedUnderLock takes
      // no lock, only the held RtsLock section), so both sides of the
      // state machine observe the same record set.
      WaitEdge e0 = edgeFor(fiber, t0, token);
      StmRetryGroup group = new StmRetryGroup(fiber, e0);
      synchronized (RtsLock.LOCK) {
        t0.watchGroupedUnderLock(fiber, e0, e0, group);
        fiber.stmWatchTokens.add(new StmWatch(t0, token, e0, group));
        // Grouped-park identity: the canonical (read head) TVar is pinned
        // so blockedOn agrees with waitToken and the accepted orElse park
        // oracle; the TVar stays watched.
        fiber.blockedOn = t0;
      }
      return Outcome.RETRY;
    } finally {
      t0.commitLock.unlock();
    }
  }

  private static WaitEdge edgeFor(Fiber fiber, TVar tv, long token) {
    return new WaitEdge(
        WaitEdge.Kind.STM_RETRY, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, tv, fiber, token);
  }

  /**
   * Flat retry-park for overflow-carrying transactions (9..16 distinct
   * TVars; see Note [Flat-16 Overflow Envelope]). Same contract as {@link
   * #parkUnderLocks}: the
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
      // watchGroupedUnderLock takes no lock, only the held RtsLock section,
      // and no commit locks), so both sides of the state machine observe
      // the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < total; i++) {
          TVar tv = readKeyAt(i);
          WaitEdge e = i == 0 ? canonical : edgeFor(fiber, tv, token);
          tv.watchGroupedUnderLock(fiber, e, canonical, group);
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
      // watchGroupedUnderLock takes no lock, only the held RtsLock section,
      // and no commit locks), so both sides of the state machine observe
      // the same record set.
      synchronized (RtsLock.LOCK) {
        for (int i = 0; i < total; i++) {
          TVar tv = readKeyAt(i);
          WaitEdge e = i == 0 ? canonical : edgeFor(fiber, tv, token);
          tv.watchGroupedUnderLock(fiber, e, canonical, group);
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
    // W301: a watch-less empty-read-set retry park (see parkRetry) pins the
    // StmRetryGroup itself in blockedOn and registers no stmWatchTokens, so
    // clearWatchesOnWake above early-returns without ever cancelling its
    // group: an async delivery (killThread / timeout throwTo) to such a
    // parked fiber then left it BLOCKED on an OPEN group that no TVar commit
    // can ever claim. Cancel the group and clear the park exactly like the
    // TVar-pinned arm below (tryCancel is a no-op when a wake already
    // claimed the group; the async raise still owns delivery).
    // Cancel the group and its canonical WaitEdge together under
    // RtsLock.LOCK before clearing the park (preserve RtsLock->edge order;
    // a WAKE_CLAIMED group refuses cancel and its AWAKE canonical edge
    // survives, mirroring the D-028 cancel boundary).
    if (fiber.blockedOn instanceof StmRetryGroup group) {
      synchronized (RtsLock.LOCK) {
        if (group.tryCancelUnderLock()) {
          group.canonical().tryCancel();
        }
      }
    }
    if (fiber.blockedOn instanceof TVar || fiber.blockedOn instanceof StmRetryGroup) {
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
      // B3: one park installs exactly one group shared by every watch of
      // the park (see the parkInline arms), so the pre-cancel pass skips
      // already-cancelled duplicates and the cleanup pass queries each
      // distinct group's settled state once. Both are exact: tryCancel is
      // idempotent (a duplicate returns false with no state change), and
      // the group state is frozen while this section holds RtsLock (every
      // claim/cancel transition needs it), so the hoisted verdict agrees
      // with a per-watch query on every watch.
      List<StmWatch> watches = fiber.stmWatchTokens;
      int n = watches.size();
      // W291: the single-watch park (the common 1-TVar retry shape) drains
      // in one pass through clearWatchesSingle (see Note [W291 Zero-Alloc
      // Retry Cleanup] in TVar): group pre-cancel, queue removal via the
      // under-lock core, edge settlement, list clear — exactly the
      // sequence the two general passes below run for n == 1, with no
      // second loop, no duplicate-group query, and no monitor re-entry.
      if (n == 1) {
        clearWatchesSingle(fiber, watches.get(0));
        watches.clear();
        return;
      }
      StmRetryGroup cancelled = null;
      for (int i = 0; i < n; i++) {
        StmRetryGroup group = watches.get(i).group;
        if (group != null && group != cancelled) {
          // B4: under-lock group core, no reentrant re-entry — this whole
          // drain already holds RtsLock, the sole group linearization guard
          // (See Note [B4 Under-Lock Group Endpoints]).
          group.tryCancelUnderLock();
          cancelled = group;
        }
      }
      StmRetryGroup lastGroup = null;
      boolean lastGroupCancelled = false;
      for (int i = 0; i < n; i++) {
        StmWatch w = watches.get(i);
        // W291: this section already holds RtsLock, so the under-lock core
        // runs with no per-watch monitor re-entry (see Note [W291
        // Zero-Alloc Retry Cleanup] in TVar).
        w.tvar.cancelWatchLocked(fiber, w.token);
        StmRetryGroup group = w.group;
        if (group == null) {
          continue;
        }
        if (group != lastGroup) {
          lastGroupCancelled = group.isCancelledUnderLock();
          lastGroup = group;
        }
        if (w.edge != group.canonical() || lastGroupCancelled) {
          w.edge.tryCancel();
        }
      }
      watches.clear();
    }
  }

  /**
   * W291: one-pass drain of a single-watch park (see the {@code n == 1}
   * arm in {@link #clearWatchesOnWake}). Caller holds {@link RtsLock#LOCK}
   * and owns the (not yet cleared) watch list. The sequence is exactly
   * the general drain specialized to one watch: group pre-cancel first
   * (the D-028 cancel boundary — a concurrent claim then finds CANCELLED
   * and loses), then the under-lock queue removal (which itself settles
   * the edge when it matches), then the edge settlement the general pass
   * applies when the edge is not the canonical edge or the group was
   * cancelled. Settlement is idempotent ({@code tryCancel}), so the
   * duplicate settle a matching removal already performed is a no-op,
   * exactly as in the general two-pass form. Zero allocation.
   */
  private static void clearWatchesSingle(Fiber fiber, StmWatch w) {
    StmRetryGroup group = w.group;
    boolean groupCancelled = false;
    if (group != null) {
      group.tryCancelUnderLock();
      groupCancelled = group.isCancelledUnderLock();
    }
    w.tvar.cancelWatchLocked(fiber, w.token);
    if (group == null) {
      return;
    }
    if (w.edge != group.canonical() || groupCancelled) {
      w.edge.tryCancel();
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
