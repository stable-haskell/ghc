// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.IdentityHashMap;
import java.util.List;

/**
 * One Haskell thread's machine state (ADR 0012 section 2).
 *
 * <p>Registers carry arguments and results; the explicit stack carries frames
 * in banks that start at 64 slots per lane and grow on demand, spilling
 * into segments of {@link Abi#INITIAL_STACK} slots per lane linked by
 * {@link UnderflowFrame} (Goal 0007). Both lanes are {@code long} and
 * {@code Object}. {@code Float#} and {@code Double#} travel in the word lane
 * as raw bits. Implements {@link Stack}.
 *
 * <p>Live extent: at every safe point, reference slots above the stack pointer
 * and registers that hold no current argument or result are null. Popping and
 * {@link #takeR} clear the slot they read.
 *
 * <p>Pending async requests (Goal 0008) are a FIFO deque delivered only at
 * semantic safe points when {@link #mask} permits.
 *
 * <p>W0.7 ownership (operator D2 Option 4): field read/write rules are in
 * {@code docs/architecture/GOAL-0023-RTS-INTERFACE-FREEZE.md}. Sole BLOCK entry
 * is {@link #park}; cross-fiber effects go through {@link Waker#postToOwner}.
 * From {@code park} return until {@link Dispatcher#run} returns {@link Abi#BLOCK},
 * the parking carrier must not read or write any Fiber field (WE-1).
 */
public final class Fiber implements Stack {
  /**
   * Call-scratch register capacity, in slots per lane. Aliases {@link
   * Abi#REGISTER_CAPACITY}; every {@code RUNNING} fiber observes exactly
   * this many addressable {@code w}/{@code r} slots, whether the backing
   * arrays are fiber-private (standalone fibers) or the owning capability's
   * scratch (scheduled fibers mounted at dispatch).
   */
  public static final int REG_CAPACITY = Abi.REGISTER_CAPACITY;

  /**
   * Shared zero-length unmounted lanes (W14-2). A scheduled fiber that is
   * not currently dispatched ({@code READY} queued or {@code BLOCKED}
   * parked) holds these instead of 3 KiB of scratch: {@code w} and {@code
   * r} are non-null but zero-length, so any direct {@code w[i]}/{@code
   * r[i]} access fails fast instead of aliasing another fiber's live
   * registers. Never mutated; never replaced per-fiber.
   */
  static final long[] UNMOUNTED_W = new long[0];
  static final Object[] UNMOUNTED_R = new Object[0];

  /**
   * Word-lane registers. Non-final since W14-2: while {@code RUNNING}
   * (mounted) this is either the fiber's private scratch (standalone
   * fibers built by the public constructors) or the owning capability's
   * {@code scratchW} (scheduled fibers mounted at {@link Dispatcher#run}
   * entry); while queued or parked (unmounted) a scheduled fiber holds
   * {@link #UNMOUNTED_W}. Bytecode-compatible: still {@code public long[]}.
   */
  public long[] w;
  /**
   * Reference-lane registers. Non-final since W14-2: while {@code RUNNING}
   * (mounted) this is either the fiber's private scratch or the owning
   * capability's {@code scratchR}; while queued or parked a scheduled
   * fiber holds {@link #UNMOUNTED_R}. Bytecode-compatible: still {@code
   * public Object[]}.
   */
  public Object[] r;

  /**
   * Parked word handoff slots (W14-2). While unmounted, the first two live
   * word registers rest here (mirrored into {@link #savedW} when the live
   * word extent exceeds two slots). Written by the parking carrier during
   * {@link #park} / dispatch exit and by foreign handoff writers under
   * {@link RtsLock#LOCK}; restored to the capability scratch at the next
   * mount. Word lanes carry no heap references, so these are never GC
   * roots.
   */
  public long parkW0;
  public long parkW1;
  /**
   * Parked reference handoff slots (W14-2). While unmounted, the first
   * two live reference registers rest here (mirrored into {@link #savedR}
   * when the live reference extent exceeds two slots). Owners: same as
   * {@link #parkW0}. Traced by the GC snapshot exactly like live
   * registers, so no live Haskell state is missed while parked
   * (INV-HEAP-002).
   */
  public Object parkR0;
  public Object parkR1;
  /**
   * Overflow live word registers (W14-2). Null unless the fiber unmounted
   * with more than two live word registers; then it holds the full live
   * word prefix ({@code [0, liveWords)}). Allocated only on that rare
   * path; cleared back to null at the next mount. Never a GC root.
   */
  public long[] savedW;
  /**
   * Overflow live reference registers (W14-2). Null unless the fiber
   * unmounted with more than two live reference registers; then it holds
   * the full live reference prefix ({@code [0, liveRefs)}). Allocated
   * only on that rare path; cleared back to null at the next mount (the
   * cleared references keep no garbage alive). Traced by the GC snapshot
   * exactly like live registers (INV-HEAP-002).
   */
  public Object[] savedR;

  /**
   * W13-3 unboxed single-{@code Addr#} return lane: {@code (retAddrOwner,
   * retAddrOffset)} carries an {@code Addr#} result without allocating a
   * wrapper. Canonical {@code $addr2} ABI ALSO stages the lanes into
   * {@code r[0]} (owner) + {@code w[0]} (offset) so the value stays visible
   * to the live-register extent and to {@link WeakTrace} through the
   * ordinary {@code r[]} scan (owner leaves: NativeSegment/Anchor/byte[],
   * never the raw referent per INV-HEAP-002/005). This scratch triple is
   * cleared at safe points ({@link #clearResultBank}, {@link
   * #releaseDoneStorage}) unless consumed in the same straight-line region,
   * so it never constitutes a heap root across a GC safe point.
   */
  public Object retAddrOwner;
  public long retAddrOffset;
  public boolean hasUnboxedAddrReturn;

  /**
   * W23: slow-path status for {@code $unboxed} sibling workers. A worker
   * returning {@code null} (bounce) records the non-{@code RETURN} status
   * here so the caller can outline its cold path into a helper and keep
   * the hot {@code ret != null} path under the inlining budget. Zero on
   * the fast path; never a GC root.
   */
  public int unboxedStatus;

  /**
   * Initial explicit-stack bank size, in slots per lane. Short-lived
   * fibers start here instead of at the full segment quantum and grow on
   * demand through {@link #reserve}; the spill quantum stays {@link
   * Abi#INITIAL_STACK}.
   */
  static final int INITIAL_BANK_SLOTS = 64;

  private long[] ws;
  // Wave 32D: package-visible for the CatchFrame sync-unwind scan and the
  // AsyncUnwind zero-capture probe (same package, same carrier, no copy).
  Object[] rs;

  /**
   * Wave 34M: reusable fiber-private head-spill scratch for the {@link
   * ListOps} bounded prefix lanes ({@code appendEvaluated}, {@code
   * wspanEvaluated}, {@code reverseEvaluated}, {@code reverse1Evaluated},
   * {@code unsafeTakeEvaluated}). Lazily allocated to 256 slots by {@link
   * #acquireListOpsScratch} ({@code MAX_REVERSE_SPINE == 256}, so the 252
   * reverse spill slots fit, and the 60 spill slots of the {@code
   * MAX_SHORT_SPINE == 64} / {@code MAX_TAKE_PREFIX == 64} lanes fit with
   * room to spare) and shared by every call on this fiber instead of
   * allocating a fresh spill array per call. Strictly non-reentrant: those
   * lanes never force thunks or re-enter Haskell code, so no second call
   * can interleave, and every return path scrubs the slots it wrote before
   * publishing the result (see those methods). Fiber-private, never
   * published: {@link RootSnapshot} and {@link StackClone} capture only
   * the live stack lanes and {@code SavedSegment} links, so this array is
   * invisible to the reachability pass; it is nulled in {@link
   * #releaseDoneStorage} and {@link #resetForUpcallPoolReuse} so dead or
   * pooled fibers pin zero arrays (INV-HEAP-002).
   */
  Object[] listOpsScratch;

  /**
   * Wave 29X: anti-rewalk cooldown for the {@link ListOps} bounded prefix
   * lanes. When one of those lanes walks {@code k >= 4} evaluated cells
   * and then bails out with {@code NO_PROGRESS} (over-long spine or an
   * unevaluated tail), STG advances a single cell and re-enters the lane,
   * which would re-walk the same prefix on every element ({@code O(64*N)}
   * work). The bailing lane therefore arms this counter to {@code min(k,
   * 64)}; each subsequent lane entry with a live counter just decrements
   * it and returns {@code NO_PROGRESS} in one instruction, re-engaging
   * the full walk exactly when STG reaches the lazy tail or the next
   * 64-cell window ({@code O(1)} amortized per element). Plain primitive,
   * zero GC roots; reset alongside {@link #listOpsScratch} in {@link
   * #releaseDoneStorage} and {@link #resetForUpcallPoolReuse}.
   */
  int listOpsCooldown;

  /**
   * Wave 34M: the fiber-private {@link #listOpsScratch}, allocating it to
   * 256 slots on first use (grown to 256 when a stale 64-slot array from
   * an older run is observed). Package-private: only {@link ListOps} calls
   * this.
   */
  Object[] acquireListOpsScratch() {
    Object[] s = listOpsScratch;
    if (s == null || s.length < 256) {
      s = new Object[256];
      listOpsScratch = s;
    }
    return s;
  }

  /**
   * One-segment spill recycle cache (JFR wave 28: {@code json-parse-render}
   * recursion hovering at the 1024-slot segment boundary allocated
   * {@code new long[1024] + new Object[1024]} per {@link #spillSegment} and
   * dropped them in {@link #restoreSegment}). {@link #restoreSegment}
   * stashes the departing default-sized banks here (scrubbed of guest refs,
   * never semantic roots — see below) and {@link #spillSegment} reuses them.
   * Fiber-private, never published: {@link RootSnapshot} and
   * {@link StackClone} capture only the live stack lanes and
   * {@code SavedSegment} links, so the cached banks (always all-{@code null}
   * on the ref lane) are invisible to the reachability pass. Drained to the
   * capability pool by {@link #releaseDoneStorage}.
   */
  private long[] cachedSpillWs;
  private Object[] cachedSpillRs;

  /**
   * Allocated stack slots across the attached chain (words + refs).
   * Maintained at the existing bank mutations only: reserve grow adds
   * new-minus-old, spill adds the combined new banks, restore subtracts
   * the departing banks. Failed reserves mutate nothing and leave this
   * unchanged. Volatile for remote-coherent publication.
   */
  private volatile long allocatedStackSlots;
  /**
   * Guest logical allocation counter (signed Int64 bytes, initially 0).
   * Native contract: charge subtracts with wrap, the setter replaces,
   * getters read. Per-Fiber (thread), never duplicated by spill/restore:
   * it lives on the Fiber, not in the banks. Wired by the integrator
   * (callsite charges, foreign getters); primop families access this
   * field directly. FROZEN SEAM for AllocationCounterOps.
   */
  public final java.util.concurrent.atomic.AtomicLong allocCounter =
      new java.util.concurrent.atomic.AtomicLong();
  /** When enabled, negative {@link #allocCounter} raises {@code AllocationLimitExceeded}. */
  public volatile boolean allocLimitEnabled;
  /**
   * W12-0/W12-4 carrier-local nursery allocation buffer (bytes not yet flushed
   * into {@link #allocCounter}). Subtracted by {@link
   * AllocationCounterOps#readCurrent} and added by {@link
   * AllocationCounterOps#setCurrent} via {@code currentOffset(f)}, and flushed
   * at safe points, {@link #park}, and {@link Dispatcher#run} exit.
   */
  long unchargedAllocBytes;
  /** True while owned and executing inside {@link Dispatcher#run}. */
  boolean nurseryBufferingActive;
  /**
   * Note [Charge speculation snapshot]
   *
   * <p>Per-fiber snapshot of {@code SP_SINGLE_FIBER_UNBOUNDED} refreshed on
   * every {@code false -> true} nursery-buffering transition (see {@link
   * AllocationCounterOps#enterNurseryBuffering}, the sole path that
   * activates buffering). The remaining charge leaf that consults this
   * plain field is {@code BigNatOps.chargeCon}; it replaced the
   * speculation {@code MethodHandle} invocation on every charged
   * constructor: in the interpreter one handle invocation costs hundreds
   * of nanoseconds while the field load costs a couple, and a single
   * benchmark seed charges tens of thousands of constructors, so the
   * per-charge handle probe dominated warm execution. Compiled code kept
   * the same shape (one loop-invariant field load per method). W289:
   * {@code AllocationCharge.chargeAfterSuccess} no longer reads the
   * snapshot — its buffered leg is the identical plain accumulation
   * chargeCurrent already performed, so the load bought nothing there.
   *
   * <p>Used only for the buffered-vs-atomic charge choice, never for
   * control flow: both legs land the identical total in {@code
   * allocCounter} plus {@code unchargedAllocBytes} (the buffer flush
   * preserves the sum and allocation limits stay refused), so a stale bit
   * after a post-arm speculation flip is accounting-invisible. Fibers that
   * never arm buffering keep the default {@code false} and the legacy
   * atomic behavior bit-for-bit. Fuel/quantum, slot-selection, and
   * pin/shrink speculations keep their live handle reads.
   */
  boolean singleUnboundedSnap;

  /** Flush buffered nursery charges into {@link #allocCounter} while owned. */
  void flushNurseryAlloc() {
    long u = unchargedAllocBytes;
    if (u != 0L) {
      unchargedAllocBytes = 0L;
      allocCounter.getAndAdd(-u);
    }
  }

  /**
   * W289 park/death nursery teardown (See Note [W289 Spawn Bookkeeping
   * Budget] in {@link StackBankPool}): flush buffered charges and
   * deactivate buffering in one call, replacing the open-coded
   * flush-then-store pair at {@link #parkImpl}, {@link
   * #releaseDoneStorage}, and {@link #resetForUpcallPoolReuse}. Assembly
   * is one buffered-load, one conditional atomic RMW (zero when nothing
   * is buffered — the common park after a dispatch-exit flush), and one
   * flag store; totals are bit-identical to the pair it replaces.
   */
  void flushNurseryAndDeactivate() {
    flushNurseryAlloc();
    nurseryBufferingActive = false;
  }
  private int wsp;
  // Wave 32D: package-visible (see rs above).
  int rsp;
  /**
   * Every reference slot at or above it is null: the last live-extent check that
   * passed saw the slots above the stack pointer null and lowered it there, and
   * every later push raises it past the slot it writes.
   */
  private int rhw;
  /** Slots used in previous segments (not counting the current one). */
  private int committedW;
  // Wave 32D: package-visible (see rs above).
  int committedR;
  /** Fast-path upper bounds for {@link #reserve(int, int)} in the current segment. */
  private int maxW;
  private int maxR;

  /**
   * W17-4 range-unwind side stack: one entry per pushed frame whose {@link
   * Code} overrides {@link Code#unwind} (see {@link #isUnwindSpecial}), in
   * push order. Each entry records the exact {@code (wsp, rsp)} just past
   * the frame's {@link Info} slot plus the {@link Info} itself, so a
   * synchronous {@code raise#} can jump {@code (wsp, rsp)} directly from
   * one special frame to the next, bulk-clearing the skipped
   * default-unwind (Case/Apply) slots in between. Ordinary return frames
   * never touch these arrays: zero overhead on the hot normal-call path
   * beyond a single precomputed-byte check in {@link #pushInfo}. Lazily
   * allocated on the first recorded push; pops never trim (stale entries
   * are dropped by the next record or unwind). Cleared wholesale whenever
   * the bank identity changes ({@link #spillSegment}, {@link
   * #restoreSegment}, {@link #releaseDoneStorage}).
   *
   * <p>Only frames pushed while a catch is (or may be) active below them
   * are recorded: the pre-pass never unwinds past the lowest catch, so
   * with no catch on the stack every special push is a plain frame push.
   *
   * <p>Completeness (INV-STACK-002): every {@link Code#unwind} override in
   * the RTS carries a non-normal {@link Info#unwindKind} — the 16 override
   * sites are enumerated in the {@code CODE_UNWIND_KIND} table. The fast
   * loop bulk-skips a range only
   * after verifying the target slot still holds the recorded {@link Info},
   * and bails to the frame-by-frame dispatcher loop on any mismatch, so
   * an unrecognised frame can never be silently skipped.
   */
  private int[] specialWsp;
  // Wave 33D: package-visible (see rs above) for the AsyncUnwind
  // zero-capture probe (same package, same carrier, no copy).
  int[] specialRsp;
  Info[] specialInfo;
  int specialTop;
  /**
   * Post-push {@code rsp} of the lowest recorded {@code CatchFrame} entry,
   * or {@link Integer#MAX_VALUE} when no catch is recorded. While this is
   * {@code MAX_VALUE}, special (non-catch) pushes record nothing: the range
   * pre-pass exists solely to reach a catch handler and never unwinds past
   * the lowest one. Normal frame returns decrement {@link #rsp} directly
   * without touching this field; staleness resolves lazily (a special push
   * at or below it proves every recorded catch was popped and clears the
   * side stack; {@link #trimSpecials} resets it when it sits above {@link
   * #rsp}; {@link #hasCatchEntry} keeps its exact scan). Reset everywhere
   * {@link #specialTop} is reset.
   */
  private int lowestCatchRsp = Integer.MAX_VALUE;
  /**
   * Wave 29X incremental nearest-catch hint: side-stack index of a recorded
   * {@code CatchFrame} entry, or -1 when unknown. Unlike {@link
   * #lowestCatchRsp} (a depth bound), this names an entry, so the {@link
   * #unwindRangeFast} handler-presence check can probe it in O(1) instead of
   * scanning the side stack on every re-raise of a nested {@code bracket_} /
   * {@code catch} nest. The probe validates the entry against the current
   * side-stack state (bounds plus catch identity) and falls back to the
   * exact scan on any mismatch, so a stale hint can only cost a scan, never
   * change the verdict: probe-positive implies the pure scan would find the
   * very same entry. Recorded where catch entries land (first-catch
   * transitions); an int index pins no heap reference (INV-HEAP-002) and
   * needs no reset hook — invalidation is by validation at use.
   */
  int syncCatchHint = -1;
  /**
   * W69: post-push {@code rsp} of the newest live {@code CatchFrame}, or
   * {@link Integer#MAX_VALUE} when zero catches are live. Set unconditionally
   * on every catch push in {@link #pushInfo} (even when the side-stack record
   * is skipped); repaired on every side-stack pop in {@link
   * #refreshTopCatchAfterPop} (via {@link #dropTopSpecialIf}).
   *
   * <p>Exact two-state invariant (INV-STACK-002):
   * <ol>
   *   <li>Live catch: while a catch is live — including an outer catch that
   *   survives an inner catch's unwind — the gate names the newest live
   *   catch's post-push {@code rsp} ({@code != Integer.MAX_VALUE}). A mask
   *   restore pushed after a repair nests above the gate and is consumed
   *   inline by the O(1) loop by design.</li>
   *   <li>Empty: when the final catch is popped (normal return or raise
   *   commit) and zero catches remain, the gate parks at {@link
   *   Integer#MAX_VALUE}. A stale-high value can only name a dead frame
   *   (pushes strictly grow {@code rsp}, so a live catch pushed later sits
   *   strictly higher), hence fails the slot-identity validation in {@link
   *   #tryUnwindZeroUpdateFast} and takes the exact slow path.</li>
   * </ol>
   * Reset in {@link #clearSpecials} (bank identity change). An int pins no
   * heap reference (INV-HEAP-002).
   */
  int topCatchRsp = Integer.MAX_VALUE;
  /**
   * W69: post-push {@code rsp} of the newest pushed {@code ThunkUpdate}, or
   * {@link Integer#MIN_VALUE} when none is known. Set unconditionally on
   * every update push in {@link #pushInfo}: the new push sits strictly above
   * every live frame, so this always dominates every live update's depth
   * (stale-low is impossible; stale-high only names dead frames and fails
   * validation). Together with {@link #topCatchRsp} this proves the O(1)
   * zero-update verdict in {@link #tryUnwindZeroUpdateFast}. Reset in
   * {@link #clearSpecials}. An int pins no heap reference (INV-HEAP-002).
   */
  int topUpdateRsp = Integer.MIN_VALUE;
  /**
   * Slot-12: live {@code ThunkUpdate} frames in the current segment.
   * Incremented on every update push in {@link #pushInfoCold} (the same funnel
   * that sets {@link #topUpdateRsp}), decremented by {@link
   * #noteThunkUpdatePop} on every update pop ({@link #popThunkUpdatee} normal
   * return and {@link ThunkUpdate#unwind} raise settlement, including the
   * inline {@code top.code.unwind(f)} commits in {@code CatchFrame}). When the
   * count decays to zero the gate parks at {@link Integer#MIN_VALUE}, so
   * transient {@code bracket_} thunks re-enable {@link
   * #tryUnwindZeroUpdateFast} (plus the lazy/fast adoption in {@link
   * #refreshTopCatchAfterPop}) instead of pinning the gate stale-high for the
   * whole tower. Reset in {@link #clearSpecials} (per-segment: bank identity
   * change); saved/restored with {@link #topUpdateRsp} in {@link DebugState}
   * and carried on {@link SavedSegment} across spill/restore. An int pins no
   * heap reference (INV-HEAP-002). Clamped at zero: an unbalanced pop parks
   * the gate (fail-closed decline to the exact scan + walk) instead of going
   * negative (INV-STACK-002).
   */
  int segLiveUpdates;
  /**
   * W17-4 observability: number of bulk-skip jumps executed by {@link
   * #unwindRangeFast} on this fiber. Nonzero proves the range-unwind fast
   * path engaged (a frame-by-frame unwind never touches this). Package
   * visible for the W17-4 audit test; single-carrier only, never a
   * semantic root.
   */
  long unwindFastJumps;
  /**
   * W69 observability: number of raises consumed by {@link
   * #tryUnwindZeroUpdateFast} with the handler reached (zero live {@code
   * ThunkUpdate} frames above the nearest {@code CatchFrame}, only {@code
   * MaskFrame} restores plus default-frame bulk skips on the way). Package
   * visible for the Wave 69 audit test; single-carrier only, never a
   * semantic root.
   */
  long unwindZeroUpdateFast;
  /**
   * W17-4 pooled reusable root {@link StmTxn} (fiber-private). A committed
   * or aborted root transaction is reset and stashed here by {@link
   * StmTxn#finish} instead of being dropped; {@link StmTxn#acquire}
   * reuses it, so steady-state {@code atomically} loops allocate no
   * transaction object. Fiber-private: no sharing, no locks, survives
   * capability migration. Nested ({@code orElse}/{@code catchStm})
   * children stay heap-allocated.
   */
  StmTxn stmTxnCache;

  /**
   * Read-only view of live explicit-stack storage for {@link StackClone}.
   * The arrays are the live lanes, not copies: the reader must copy what it
   * keeps, never mutate through this view, and never retain the view or the
   * arrays past the capture call.
   */
  static final class StackView {
    final long[] ws;
    final Object[] rs;
    final int wsp;
    final int rsp;
    final int committedW;
    final int committedR;

    StackView(long[] ws, Object[] rs, int wsp, int rsp, int committedW, int committedR) {
      this.ws = ws;
      this.rs = rs;
      this.wsp = wsp;
      this.rsp = rsp;
      this.committedW = committedW;
      this.committedR = committedR;
    }
  }

  private static final long[] EMPTY_WORDS_0 = new long[0];
  private static final Object[] EMPTY_REFS_0 = new Object[0];

  /**
   * Drop all guest storage of a DONE fiber so no dead value keeps garbage
   * alive (INV-HEAP-002). Besides the explicit stack and the mounted
   * register banks, this clears the W14-2 parked handoff slots ({@code
   * parkW0/parkW1}, {@code parkR0/parkR1}) and the overflow banks ({@code
   * savedW/savedR}): {@link Dispatcher#run} exit already detached the fiber
   * (unmounted scheduled fibers hold their DONE results in exactly these
   * slots), so without this the DONE result would stay rooted through the
   * parked slots.
   *
   * <p>Call order (Goal 0024 D1): every {@link Scheduler#recordRootStatus}
   * caller (foreign-fault arm, Exception arm, post-dispatch record) runs
   * BEFORE this method in {@link Scheduler#runOne}, and the record stores
   * only the raw int dispatch status — never fiber storage — so clearing
   * here cannot disturb the recorded root status.
   */
  void releaseDoneStorage() {
    flushNurseryAndDeactivate();
    wsp = 0;
    rsp = 0;
    // Wave 29X: capture the live ref-bank extent before zeroing it so the
    // pool scrubs exactly the slots that could be stale.
    int liveRhw = rhw;
    rhw = 0;
    clearSpecials();
    releaseSpecialArraysToPool();
    clearCausal();
    committedW = 0;
    committedR = 0;
    maxW = 0;
    maxR = 0;
    allocatedStackSlots = 0L;
    // W20-3: offer default-sized banks to the capability pool before
    // dropping them (scrubbed inside the pool; declined banks drop for GC
    // exactly as before).
    offerBanksToPool(ws, rs, liveRhw);
    if (cachedSpillWs != null) {
      // The recycle cache is always scrubbed at stash time (all-null refs),
      // but route it through the pool anyway so pool accounting stays exact.
      offerBanksToPool(cachedSpillWs, cachedSpillRs, 0);
      cachedSpillWs = null;
      cachedSpillRs = null;
    }
    ws = EMPTY_WORDS_0;
    rs = EMPTY_REFS_0;
    // Wave 29L: guarded scrub (identical zero-retention post-state, no
    // barrier on already-null slots). The word lane has no barriers.
    // Wave 29X: skip each lane when it is zero-length (unmounted scheduled
    // fibers hold the shared UNMOUNTED_W/UNMOUNTED_R, so both calls vanish
    // there). The word lane still fills whenever it is non-empty: the
    // pinned Wave 29L post-state requires a zeroed word bank on DONE even
    // outside checking mode (the checking-only skip applies solely to the
    // pooled-upcall reuse path in resetForUpcallPoolReuse).
    if (r.length > 0) {
      clearRefsGuarded(r);
    }
    if (w.length > 0) {
      Arrays.fill(w, 0L);
    }
    // Wave 34M: drop the ListOps spill scratch so a DONE fiber retains zero
    // guest arrays (INV-HEAP-002). Its slots are already all-null: every
    // ListOps return path scrubs what it wrote.
    listOpsScratch = null;
    // Wave 29X: a DONE fiber carries no ListOps cooldown into its next life.
    listOpsCooldown = 0;
    parkW0 = 0L;
    parkW1 = 0L;
    parkR0 = null;
    parkR1 = null;
    savedW = null;
    savedR = null;
    retAddrOwner = null;
    retAddrOffset = 0L;
    hasUnboxedAddrReturn = false;
    // W21-3: drop any cached MVar waiter token so a DONE fiber retains no
    // MVar/edge closure (INV-HEAP-002). The node itself is fiber-private.
    // (Wave 29AD edge cache retired for O2R-2: edges are fresh per park,
    // so there is no cached edge to drop here.)
    if (mvarWaiterCache != null) {
      mvarWaiterCache.edge = null;
      mvarWaiterLive = false;
    }
    // Wave 29A: drop the cached USER wrapper so a DONE fiber retains no
    // thrown payload past termination (INV-HEAP-002). The cell itself is
    // fiber-private.
    cachedUserException = null;
    // Wave 29W: scrub an empty lazy pending queue back to null so a dead
    // fiber retained in the registry pins zero ArrayDeque/Object[] arrays
    // (INV-HEAP-002). A non-empty queue is left untouched: this runs before
    // ackThrowers drains it (see finishFastDispatchSlow / runOne DONE arms).
    if (pending != null && pending.isEmpty()) {
      pending = null;
    }
  }

  /** W29K: retain small idle banks across upcall pool checkins (INV-HEAP-002). */
  boolean resetForUpcallPoolReuse() {
    if (ws == null || ws.length < INITIAL_BANK_SLOTS || ws.length > 256
        || rs == null || rs.length < INITIAL_BANK_SLOTS || rs.length > 256
        || cachedSpillWs != null || cachedSpillRs != null
        || stackDepthWords() != 0 || stackDepthRefs() != 0) {
      releaseDoneStorage();
      return false;
    }
    flushNurseryAndDeactivate();
    wsp = 0; rsp = 0;
    // Wave 29M: stale refs can only hide below the high-water mark (every
    // push raises rhw past the slot it writes; every pop nulls what it
    // drops), so a guarded clear of [0, rhw) reaches every possibly-stale
    // slot while already-null slots cost zero G1GC barriers. Slots at or
    // above rhw are null by the live-extent invariant (see the rhw field).
    int liveRefs = Math.min(rhw, rs.length);
    rhw = 0;
    clearSpecials(); clearCausal();
    allocatedStackSlots = (long) ws.length + (long) rs.length;
    // Wave 29L: guarded scrub (identical zero-retention post-state, no
    // barrier on already-null slots). The word lane has no barriers.
    // The side-stack banks stay fiber-private for the next pooled upcall
    // (no pool round-trip on this hot reuse path).
    clearRefsGuarded(r);
    Object[] refBank = rs;
    for (int i = 0; i < liveRefs; i++) {
      if (refBank[i] != null) {
        refBank[i] = null;
      }
    }
    // The word lane holds no GC roots and the next callback's prologue
    // writes its argument slots before reading them, so skipping the
    // 2 KiB zero is observably identical; checking mode keeps the zeroed
    // lane so its snapshots stay bit-identical to releaseDoneStorage.
    if (checking) {
      java.util.Arrays.fill(w, 0L);
    }
    parkW0 = 0L; parkW1 = 0L; parkR0 = null; parkR1 = null;
    savedW = null; savedR = null;
    retAddrOwner = null; retAddrOffset = 0L; hasUnboxedAddrReturn = false;
    if (mvarWaiterCache != null) { mvarWaiterCache.edge = null; mvarWaiterLive = false; }
    cachedUserException = null;
    // Wave 34M: drop the ListOps spill scratch so a pooled fiber pins zero
    // arrays (INV-HEAP-002). Its slots are already all-null (see above).
    listOpsScratch = null;
    // Wave 29X: a pooled fiber re-enters ListOps with a cold cooldown.
    listOpsCooldown = 0;
    return true;
  }

  /**
   * W20-3: return default-sized overflow banks to the owning capability's
   * {@link StackBankPool}. Best-effort: schedulerless fibers, foreign
   * capabilities, and non-default (grown/spilled) banks are declined by the
   * pool and drop for GC exactly as before — missing a release only loses
   * the optimization, never correctness.
   */
  private void offerBanksToPool(long[] oldWs, Object[] oldRs, int liveRhw) {
    // W290 shape-first decline: grown banks and spill segments (the
    // common restoreSegment departure) can never enter the pool, so
    // refuse them on the lane lengths alone before paying the scheduler
    // null check, the caps bounds probe, and the list lookup. The pool
    // revalidates the shape on its own entry (defense in depth for its
    // other callers); accepted pairs take the identical path as before.
    if (oldWs == null
        || oldRs == null
        || oldWs.length != INITIAL_BANK_SLOTS
        || oldRs.length != INITIAL_BANK_SLOTS) {
      return;
    }
    Scheduler s = scheduler;
    if (s == null) {
      return;
    }
    int c = capId;
    if (c < 0 || c >= s.caps.size()) {
      return;
    }
    s.caps.get(c).bankPool.release(oldWs, oldRs, liveRhw);
  }

  /**
   * Note [Slice G fiber carrier recycling]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Short-lived {@code forkIO} fibers die carrying nothing but an empty
   * shell: {@link #releaseDoneStorage} already returned the overflow banks
   * to the capability {@link StackBankPool} and scrubbed every guest
   * reference. Slice G additionally pools the shell itself in the
   * capability-local {@link Capability#carrierPool} (bounded, same
   * discipline as the bank pool): {@link Scheduler#forkConfigured} checks
   * out a scrubbed shell instead of allocating a fresh {@code Fiber}, and
   * the DONE death arms check one back in.
   *
   * <p>Identity contract (INV-RTS-002/INV-HEAP-002): a checkout consumes a
   * fresh scheduler id ({@code allocId}, so the numeric domain stays
   * strictly increasing and id-ordering oracles are unaffected) and
   * installs a fresh canonical {@link ThreadId} holder — ids are never
   * duplicated among LIVE fibers (a shell is only pooled after DONE
   * publication, and a checkout re-publishes it as RUNNING), holder
   * identity and {@code holder.id == fiber.id} hold at every instant, and
   * hash/eq stay consistent because they are holder-identity based. A
   * holder retained past its thread's death still names the recycled
   * shell object under a retired holder (See Note [ThreadId Lifetime
   * Retirement] in {@link ThreadId}): check-in retires the authentic holder
   * under {@code RtsLock} before the shell becomes pool-available, so a
   * retained holder denotes its dead generation only — kills no-op, Eq/Ord
   * never alias the replacement, and frozen terminal state never reads the
   * new life. (Native TSO-slot aliasing is deliberately NOT mirrored: a
   * recycled shell that still aliases would kill the wrong thread.)
   *
   * <p>Fail-closed check-in ({@link #isQuiescentForCarrierReuse}): only a
   * scheduled, DONE, fully drained, unblocked, unbound, memo-consistent
   * fiber with no STM/transaction residue is pooled; anything else (live
   * fibers, escaped-state fibers that still carry waits, upcall/root
   * shells, foreign schedulers) declines to plain GC. Double release is
   * refused via {@link #inCarrierPool}.
   */
  boolean inCarrierPool;

  /**
   * Fail-closed check-in gate for {@link Capability#carrierPool}. Caller
   * holds {@link RtsLock#LOCK}. Every clause must hold; a single violation
   * declines (the fiber drops for GC exactly as before).
   */
  boolean isQuiescentForCarrierReuse() {
    if (!scheduled || state != FiberState.DONE || inCarrierPool) {
      return false;
    }
    if (blockedOn != null || waitToken != null || lastThrowToWaitIndex != null) {
      return false;
    }
    if (deferredAsync != null || hasPendingAsync() || maskedSlot != null) {
      return false;
    }
    if (raised != null || deliveringAsync || skipAsyncPoll || deferredLostToken != null) {
      return false;
    }
    if (faultMessage() != null) {
      return false;
    }
    if (currentTxn != null || stmWatchTokens != null || stmResumeBody != null) {
      return false;
    }
    if (osBound || isRootFiber) {
      return false;
    }
    if (stmTxnCache != null) {
      return false;
    }
    ThreadId tid = threadId;
    if (tid == null || tid.fiber != this || tid.retired) {
      return false;
    }
    // In-flight killThread dispatch pins decline pooling (scoped pin: held
    // only for the duration of one dispatch, see KillThreadOps). A posted
    // throwTo that outlives this dispatch is generation-stamped on its
    // AsyncReq and dropped at owner apply if the shell has been recycled
    // (see Scheduler.applyThrowToMessage); live waits/pending above are
    // what block pooling while such a message can still deliver here.
    if (holderPins != 0) {
      return false;
    }
    Scheduler s = scheduler;
    if (s == null || capId < 0 || capId >= s.caps.size()) {
      return false;
    }
    // Only shells whose banks were already returned at DONE (zero-length
    // lanes) are pooled: a fiber that never released storage still pins
    // live guest references and declines to plain GC.
    if (ws == null || ws.length != 0 || rs == null || rs.length != 0) {
      return false;
    }
    return true;
  }

  /**
   * Attach stack banks to a recycled carrier shell (checked out from {@link
   * Capability#carrierPool}, whose banks were returned at DONE). The pair
   * is caller-owned from here until {@link #releaseDoneStorage} offers it
   * back. Shapes are validated defensively.
   */
  void mountPooledBanks(long[] banksW, Object[] banksR) {
    installPooledBanks(banksW, banksR);
  }

  /**
   * W289 allocation-free pooled-bank install (See Note [W289 Spawn
   * Bookkeeping Budget] in {@link StackBankPool}): attach an exclusive
   * default-sized pair popped by {@link StackBankPool#acquireInto}
   * directly, with no intermediate {@code BankPair} record. Shape
   * validation is identical to {@link #mountPooledBanks} (which delegates
   * here): wrong-shape pairs fail closed with {@link
   * IllegalArgumentException} before any field is touched, so a declined
   * install leaves the fiber bankless. The pair is caller-owned from here
   * until {@link #releaseDoneStorage} offers it back.
   */
  void installPooledBanks(long[] banksW, Object[] banksR) {
    if (banksW == null
        || banksR == null
        || banksW.length != INITIAL_BANK_SLOTS
        || banksR.length != INITIAL_BANK_SLOTS) {
      throw new IllegalArgumentException("carrier banks have wrong shape");
    }
    installTrustedBanks(banksW, banksR);
  }

  /**
   * W291 trusted pooled-bank install (See Note [W291 Spawn Bookkeeping
   * Budget] in {@link StackBankPool}): {@code StackBankPool} only ever
   * retains pairs whose lanes are exactly {@link #INITIAL_BANK_SLOTS}
   * ({@code release} refuses every other shape), so the checkout path
   * skips revalidating a shape the pool already proved and installs the
   * pair directly. The post-state is identical to {@link
   * #installPooledBanks} minus its redundant refusal: same lanes, same
   * {@code allocatedStackSlots}, same {@code maxW}/{@code maxR} bound
   * computation honoring {@code limitDisabledForTest} and the committed
   * depths, so no overflow or stack-limit check is relaxed. The
   * validating entry point above stays for every non-pool caller.
   */
  void installTrustedBanks(long[] banksW, Object[] banksR) {
    this.ws = banksW;
    this.rs = banksR;
    this.allocatedStackSlots = (long) banksW.length + (long) banksR.length;
    if (limitDisabledForTest) {
      maxW = banksW.length;
      maxR = banksR.length;
    } else {
      maxW = Math.min(banksW.length, stackLimit - committedW);
      maxR = Math.min(banksR.length, stackLimit - committedR);
    }
  }

  /** Install fresh initial banks on a bankless scheduled fiber or carrier. */
  void mountFreshInitialBanks(int init) {
    this.ws = new long[init];
    this.rs = new Object[init];
    this.allocatedStackSlots = 2L * init;
    recomputeMax();
  }

  /**
   * Scrub a recycled carrier shell back to constructor-equivalent state
   * (see Note [Slice G fiber carrier recycling]). The shell keeps its
   * scheduler, capability id, stack limit, fuel reset, checking mode, and
   * pooled side-stack/causal scratch; the checkout assigns a fresh id, a
   * fresh {@link ThreadId} holder, mask, entry, and run-queue publication.
   * Every other mutable field — registers, handoff slots, waits, masks,
   * async state, STM residue, limits, CCS, observability counters — resets
   * so zero cross-fiber state leaks (INV-HEAP-002). Caller holds {@link
   * RtsLock#LOCK}; the fiber is DONE and owned (not yet republished).
   */
  void resetForCarrierReuse() {
    wsp = 0;
    rsp = 0;
    rhw = 0;
    committedW = 0;
    committedR = 0;
    maxW = 0;
    maxR = 0;
    w = UNMOUNTED_W;
    r = UNMOUNTED_R;
    parkW0 = 0L;
    parkW1 = 0L;
    parkR0 = null;
    parkR1 = null;
    savedW = null;
    savedR = null;
    retAddrOwner = null;
    retAddrOffset = 0L;
    hasUnboxedAddrReturn = false;
    unboxedStatus = 0;
    next = null;
    fuel = fuelReset;
    yields = 0L;
    framesPushed = 0L;
    jvmDirectAbort = false;
    jvmDirectCooldown = 0;
    jvmDirectThunkStreak = 0;
    jvmDirectEnters = 0L;
    jvmDirectCommits = 0L;
    jvmDirectAborts = 0L;
    jvmDirectCharge = 0L;
    runQueueCap = -1;
    yieldToScheduler = false;
    isRootFiber = false;
    inAccelerator = false;
    capabilityLocked = false;
    osBound = false;
    blockedOn = null;
    waitToken = null;
    lastThrowToWaitIndex = null;
    if (mvarWaiterCache != null) {
      mvarWaiterCache.edge = null;
      mvarWaiterLive = false;
    }
    deferredAsync = null;
    deferredLostToken = null;
    pending = null;
    maskedSlot = null;
    stmWatchTokens = null;
    currentTxn = null;
    stmResumeBody = null;
    stmResumeTrace = null;
    stmTxnCache = null;
    mask = Abi.UNMASKED;
    deviceErrno = 0;
    raised = null;
    cachedUserException = null;
    deliveringAsync = false;
    skipAsyncPoll = false;
    debugStepping = false;
    currentCcs = CostCentreStack.EMPTY;
    currentCostCenterId = 0L;
    activeThunkUpdateDepth = 0;
    mountedCap = null;
    asyncHarness = null;
    label = null;
    fault = null;
    heapOverflowFault = false;
    // Cut the old canonical holder here (under the checkout lock, before
    // the fresh id is assigned and forFiber re-memoizes): a pooled shell
    // keeps its stale memo while parked so census legs never forge a
    // holder with a pre-assign id, and exactly one fresh holder escapes
    // per checkout. Zeroing the id alongside the memo closes the checkout
    // window entirely (See Note [ThreadId Lifetime Retirement] in ThreadId):
    // no racing forFiber can mint a holder carrying the old generation's
    // id, because the id reads unassigned until the locked publish assigns
    // the fresh one. Previously escaped holders are authentic-retired (set
    // at pool check-in) and keep naming their dead generation only.
    threadId = null;
    id = 0;
    // holderPins is already zero (quiescence gate). Authentic stale
    // holders from every earlier life are recognized by their own
    // retirement witness (See Note [ThreadId Lifetime Retirement] in
    // ThreadId), never by per-shell state that reset would have to keep.
    causalCallerCc = null;
    causalProducerCc = null;
    causalFrameRsp = null;
    unchargedAllocBytes = 0L;
    nurseryBufferingActive = false;
    singleUnboundedSnap = false;
    allocLimitEnabled = false;
    // W289 (See Note [W289 Spawn Bookkeeping Budget] in StackBankPool):
    // lazySet, not set — this shell is DONE, unpublished, and reset under
    // the checkout lock (see the method contract above), so no fence is
    // needed here; the lock release that publishes the fiber to its
    // run queue orders the store before any carrier can read it. Saves
    // one volatile-store fence per recycled-carrier spawn.
    allocCounter.lazySet(0L);
    limitDisabledForTest = false;
    directDepth = 0;
    unwindFastJumps = 0L;
    unwindZeroUpdateFast = 0L;
    lowestCatchRsp = Integer.MAX_VALUE;
    syncCatchHint = -1;
    topCatchRsp = Integer.MAX_VALUE;
    topUpdateRsp = Integer.MIN_VALUE;
    segLiveUpdates = 0;
    specialTop = 0;
    clearSpecials();
    clearCausal();
    listOpsScratch = null;
    listOpsCooldown = 0;
    cachedSpillWs = null;
    cachedSpillRs = null;
    refreshPollFlags();
  }

  /**
   * Exports a read-only view of the live explicit stack for cold cloning.
   * Call only with the executing fiber at a materialized safe point; see
   * {@link StackClone} for the capture discipline.
   */
  StackView exportForClone() {
    return new StackView(ws, rs, wsp, rsp, committedW, committedR);
  }

  /**
   * W11-0 seam for W11-4 bulk continuation slices: true when no spilled
   * segment is attached (nothing in {@code committedW}/{@code committedR}),
   * so the whole live stack sits in the current banks.
   */
  boolean isTopSegmentOnly() {
    return committedW == 0 && committedR == 0;
  }

  /**
   * W11-0 seam for W11-4: drop a prepared top slice ({@code dropWords} word
   * slots, {@code dropRefs} reference slots) that a continuation capture
   * already copied out. The expected depths pin the owner: any drift (another
   * push/pop after prepare) refuses loudly instead of detaching the wrong
   * extent. Every dropped reference slot is nulled (INV-HEAP-002).
   *
   * <p>{@code rhw} is left untouched: dropping only lowers {@code rsp}, so
   * {@code rhw >= rsp} still holds and every slot at or above {@code rhw} is
   * still null, keeping the live-extent invariant strict.
   */
  void detachTopSlice(int expectedOldWsp, int expectedOldRsp, int dropWords, int dropRefs) {
    if (dropWords < 0
        || dropRefs < 0
        || wsp != expectedOldWsp
        || rsp != expectedOldRsp
        || dropWords > wsp
        || dropRefs > rsp) {
      throw new IllegalStateException("continuation owner changed stack after prepare");
    }
    if (dropRefs > 0) {
      // W182: same canonical eager-null helper as every other rsp-lowering
      // path (INV-HEAP-002); identical post-state to the fill.
      clearRefs(rs, rsp - dropRefs, rsp);
    }
    wsp -= dropWords;
    rsp -= dropRefs;
    trimSpecials();
    truncateCausalToRsp(committedR + rsp);
  }

  /**
   * W11-0 seam for W11-4: push back a captured top slice. Reserves first
   * (which may grow or spill the banks), then copies both lanes into the
   * (possibly fresh) current segment. When {@code outerMaskWordOffset >= 0},
   * the destination word at {@code wsp + outerMaskWordOffset} is overwritten
   * with {@code invokerMask} (the caller's {@code wsSlice} is never
   * mutated). Returns false without mutating anything when the reserve
   * refuses; otherwise updates both pointers, raises {@code rhw} past the new
   * references like {@link #pushR}, accounts {@code framesInSlice}, and
   * returns true.
   */
  boolean restoreTopSlice(
      long[] wsSlice, Object[] rsSlice, int framesInSlice, int outerMaskWordOffset, long invokerMask) {
    if (outerMaskWordOffset >= 0 && outerMaskWordOffset >= wsSlice.length) {
      throw restoreSliceOffsetSlow(outerMaskWordOffset);
    }
    if (!reserve(wsSlice.length, rsSlice.length)) {
      return false;
    }
    if (wsSlice.length > 0) {
      System.arraycopy(wsSlice, 0, ws, wsp, wsSlice.length);
    }
    if (outerMaskWordOffset >= 0) {
      ws[wsp + outerMaskWordOffset] = invokerMask;
    }
    if (rsSlice.length > 0) {
      System.arraycopy(rsSlice, 0, rs, rsp, rsSlice.length);
    }
    int sliceBaseAbsRsp = committedR + rsp;
    wsp += wsSlice.length;
    rsp += rsSlice.length;
    if (rsp > rhw) {
      rhw = rsp;
    }
    attachCausalForRestoredSlice(rsSlice, sliceBaseAbsRsp);
    framesPushed += framesInSlice;
    return true;
  }

  /**
   * P7-2: all-stop debugger time-travel capture. A plain data carrier owned
   * by {@link DebugStackSnapshot}: every lane a restore must reinstall is
   * cloned here at capture time, so later mutation of the live fiber can
   * never corrupt the checkpoint (and the checkpoint pins no live bank).
   */
  static final class DebugState {
    long[] ws;
    Object[] rs;
    int wsp;
    int rsp;
    int rhw;
    int committedW;
    int committedR;
    long[] wRegs;
    Object[] rRegs;
    long parkW0;
    long parkW1;
    Object parkR0;
    Object parkR1;
    long[] savedW;
    Object[] savedR;
    int pollFlags;
    boolean debugStepping;
    long fuel;
    Info next;
    int mask;
    HsException raised;
    boolean deliveringAsync;
    boolean skipAsyncPoll;
    long currentCostCenterId;
    int activeThunkUpdateDepth;
    long[] causalCallerCc;
    long[] causalProducerCc;
    int[] causalFrameRsp;
    int[] specialWsp;
    int[] specialRsp;
    Info[] specialInfo;
    int specialTop;
    int lowestCatchRsp;
    int syncCatchHint;
    int topCatchRsp;
    int topUpdateRsp;
    int segLiveUpdates;
  }

  /**
   * P7-2: capture a full time-travel checkpoint of this fiber. Call only
   * at a semantic safe point (same discipline as {@link #exportForClone}).
   *
   * <p>Beyond the stack banks this captures {@link #next}, {@link #mask},
   * {@link #raised}, {@link #deliveringAsync}, {@link #skipAsyncPoll},
   * {@link #currentCostCenterId} / {@link #activeThunkUpdateDepth} with
   * their causal arrays, the unwind side stack ({@code specialWsp} /
   * {@code specialRsp} / {@code specialInfo} / {@code topCatchRsp} /
   * {@code topUpdateRsp}, plus the {@code lowestCatchRsp} / {@code
   * syncCatchHint} validity state), and <em>both</em> register lanes: the
   * mounted banks ({@code w}/{@code r}) and the parked lanes ({@code
   * parkW*} / {@code parkR*} / {@code savedW} / {@code savedR}) for
   * unmounted fibers (INV-STACK-002/003, INV-RTS-002).
   */
  DebugState captureDebugSnapshot() {
    DebugState d = new DebugState();
    d.ws = Arrays.copyOf(ws, wsp);
    d.rs = Arrays.copyOf(rs, rsp);
    d.wsp = wsp;
    d.rsp = rsp;
    d.rhw = rhw;
    d.committedW = committedW;
    d.committedR = committedR;
    d.wRegs = w == null ? new long[0] : w.clone();
    d.rRegs = r == null ? new Object[0] : r.clone();
    d.parkW0 = parkW0;
    d.parkW1 = parkW1;
    d.parkR0 = parkR0;
    d.parkR1 = parkR1;
    d.savedW = savedW == null ? null : savedW.clone();
    d.savedR = savedR == null ? null : savedR.clone();
    d.pollFlags = pollFlags;
    d.debugStepping = debugStepping;
    d.fuel = fuel;
    d.next = next;
    d.mask = mask;
    d.raised = raised;
    d.deliveringAsync = deliveringAsync;
    d.skipAsyncPoll = skipAsyncPoll;
    d.currentCostCenterId = currentCostCenterId;
    d.activeThunkUpdateDepth = activeThunkUpdateDepth;
    d.causalCallerCc =
        causalCallerCc == null ? null : causalCallerCc.clone();
    d.causalProducerCc =
        causalProducerCc == null ? null : causalProducerCc.clone();
    d.causalFrameRsp = causalFrameRsp == null ? null : causalFrameRsp.clone();
    d.specialWsp = specialWsp == null ? null : specialWsp.clone();
    d.specialRsp = specialRsp == null ? null : specialRsp.clone();
    d.specialInfo = specialInfo == null ? null : specialInfo.clone();
    d.specialTop = specialTop;
    d.lowestCatchRsp = lowestCatchRsp;
    d.syncCatchHint = syncCatchHint;
    d.topCatchRsp = topCatchRsp;
    d.topUpdateRsp = topUpdateRsp;
    d.segLiveUpdates = segLiveUpdates;
    return d;
  }

  /**
   * P7-2: restore a checkpoint captured by {@link #captureDebugSnapshot}.
   * Returns {@code false} — installing nothing — when the spill extent
   * changed across the checkpoint ({@code committedW}/{@code committedR}
   * drift) or the bank reserve refuses.
   *
   * <p>Unlike the continuation slice seams, this overwrites the full live
   * banks {@code [0..wsp)} and {@code [0..rsp)} (copying the checkpoint
   * prefix even when the depths are unchanged, so mutated and
   * popped-and-re-pushed frames are restored, not just trimmed) and nulls
   * {@code [rsp..rhw)} on the reference lane, keeping the live-extent
   * invariant strict. Mixed {@code wsp}/{@code rsp} deltas grow via {@link
   * #reserveCurrentSegment} instead of sizing arrays off a
   * possibly-negative delta, so they can never throw {@code
   * NegativeArraySizeException}.
   */
  boolean restoreDebugSnapshot(DebugState d) {
    if (d.committedW != committedW || d.committedR != committedR) {
      return false;
    }
    // Non-spilling growth only: a spill would park the live banks in a
    // saved segment and then duplicate them when the checkpoint prefix is
    // copied into the fresh segment. Over-limit growth refuses loudly.
    if (!reserveCurrentSegment(
        Math.max(0, d.wsp - wsp), Math.max(0, d.rsp - rsp))) {
      return false;
    }
    System.arraycopy(d.ws, 0, ws, 0, d.wsp);
    System.arraycopy(d.rs, 0, rs, 0, d.rsp);
    int newRsp = d.rsp;
    int newRhw = Math.max(rhw, newRsp);
    if (newRsp < newRhw) {
      // W182: every truncated refStack slot is nulled eagerly (INV-HEAP-002),
      // through the same canonical helper as every other rsp-lowering path
      // (popR, popFrame, detachTopSlice, unwind bulk-skips), so HotSpot's
      // OopMap never retains dead Haskell thunks/CAFs after a shrink.
      clearRefs(rs, newRsp, Math.min(newRhw, rs.length));
    }
    wsp = d.wsp;
    rsp = newRsp;
    rhw = newRhw;
    if (w != null && d.wRegs != null) {
      System.arraycopy(d.wRegs, 0, w, 0, Math.min(d.wRegs.length, w.length));
    }
    if (r != null && d.rRegs != null) {
      System.arraycopy(d.rRegs, 0, r, 0, Math.min(d.rRegs.length, r.length));
    }
    parkW0 = d.parkW0;
    parkW1 = d.parkW1;
    parkR0 = d.parkR0;
    parkR1 = d.parkR1;
    savedW = d.savedW == null ? null : d.savedW.clone();
    savedR = d.savedR == null ? null : d.savedR.clone();
    pollFlags = d.pollFlags;
    debugStepping = d.debugStepping;
    fuel = d.fuel;
    next = d.next;
    mask = d.mask;
    raised = d.raised;
    deliveringAsync = d.deliveringAsync;
    skipAsyncPoll = d.skipAsyncPoll;
    currentCostCenterId = d.currentCostCenterId;
    activeThunkUpdateDepth = d.activeThunkUpdateDepth;
    causalCallerCc =
        d.causalCallerCc == null ? null : d.causalCallerCc.clone();
    causalProducerCc =
        d.causalProducerCc == null ? null : d.causalProducerCc.clone();
    causalFrameRsp = d.causalFrameRsp == null ? null : d.causalFrameRsp.clone();
    specialWsp = d.specialWsp == null ? null : d.specialWsp.clone();
    specialRsp = d.specialRsp == null ? null : d.specialRsp.clone();
    specialInfo = d.specialInfo == null ? null : d.specialInfo.clone();
    specialTop = d.specialTop;
    lowestCatchRsp = d.lowestCatchRsp;
    syncCatchHint = d.syncCatchHint;
    topCatchRsp = d.topCatchRsp;
    topUpdateRsp = d.topUpdateRsp;
    segLiveUpdates = d.segLiveUpdates;
    trimSpecials();
    truncateCausalToRsp(committedR + rsp);
    return true;
  }

  /** The Info to run next. */
  public Info next;

  /** Backedge polls left before the next yield. */
  public long fuel;
  private final long fuelReset;
  /** Yields so far; a test observable. */
  public long yields;
  /** Frames pushed so far; a test observable. */
  public long framesPushed;

  /**
   * W24: set by a {@code $jvmDirect} worker when it bails out (depth
   * exhaustion, unevaluated {@link Thunk} on the scrutinized path, pending
   * async/yield work in {@link #pollFlags}, or fiber-fuel expiry). The
   * entry bridge that invoked the worker observes the flag, clears it,
   * and runs the normal explicit-stack path with identical Haskell
   * semantics (pure {@code Con} allocations have no observable side
   * effects unless allocation limits are armed, which gates entry;
   * INV-STACK-001..005, INV-RTS-002).
   */
  public boolean jvmDirectAbort;
  /**
   * W24: anti-retry cooldown for {@code $jvmDirect} speculation. The
   * abort block sets it to {@link ghcjvm.rts.JvmDirectSupport#ABORT_COOLDOWN}
   * and every entry bridge decrements-and-skips while it is positive, so a
   * tree deeper than {@code MAX_JVM_DIRECT_DEPTH} costs one bounded
   * speculation plus one linear eager traversal (never exponential retry;
   * INV-STACK-004/005). Auto-decaying: no restore is needed on any of the
   * eager path's many return points.
   */
  public int jvmDirectCooldown;

  /**
   * W24: consecutive thunk-peek abort streak for {@code $jvmDirect}
   * speculation. Incremented by {@link ghcjvm.rts.JvmDirectSupport#abortThunkPeek}
   * on each unevaluated-{@code Thunk} bailout; reset to zero on every
   * {@code $jvmDirect} commit and every {@code quantumSlowPath} refill.
   * Arms {@code jvmDirectCooldown} only when 8 such aborts occur without
   * an intervening commit or refill, so 1-step lazy free-var forces
   * (tail-sum, nqueens) re-enter immediately while genuinely lazy
   * infinite streams keep O(1) amortized cost.
   */
  public int jvmDirectThunkStreak;

  /**
   * W24: observability counters for {@code $jvmDirect} speculation
   * (enter/commit/abort). Incremented only on cold bridge paths (the
   * entry prologue, non-tail call bridge, and lifted local-call
   * bridge); worker hot loops never count. Every bridge attempt ends
   * in exactly one commit or abort, so {@code enters == commits +
   * aborts} after a quiescent run. Used for warm-run attribution
   * (tail-sum re-entry, nqueens sibling commits); never a
   * correctness gate.
   */
  public long jvmDirectEnters;
  /** W24: see {@link #jvmDirectEnters} (bridge observed no abort flag). */
  public long jvmDirectCommits;
  /** W24: see {@link #jvmDirectEnters} (bridge observed the abort flag). */
  public long jvmDirectAborts;

  /**
   * W24: per-speculation allocation accumulator for {@code $jvmDirect}
   * workers ("charge only on commit"). The worker adds {@code
   * Codegen.constructorChargeBytes} per allocated {@code Con}; the entry
   * bridge flushes the total through {@code
   * AllocationCharge.chargeAfterSuccess} exactly once when the root
   * speculation commits, and discards it on abort (the eager
   * re-execution charges exactly, so aborts never double-count and
   * committed paths account exactly like the eager path).
   */
  public long jvmDirectCharge;

  /**
   * Note [Shared pure abort cell]
   *
   * <p>Eager {@code $pure} / {@code $pureRec} root calls need a two-slot
   * abort/step cell (slot 0: worker-set abort flag, slot 1: accumulated
   * speculation steps bounded by the worker). Allocating a fresh {@code
   * int[2]} per call puts one small heap object on every loop iteration
   * whose body makes a strict nested worker call (a trial-division sieve
   * step, a tree-map insert probe, any counted loop with an inner kernel).
   * Instead the fiber owns one lazily-created cell shared by every root
   * call in every method: {@link #pureAbortCell()} hands out the same
   * array with both slots zeroed, so each call observes exactly the
   * fresh-array protocol the workers were compiled against.
   *
   * <p>Sharing is sound because the root protocol is strictly
   * zero-then-invoke-then-read with no interleaving root call in between:
   * workers only run nested worker calls (which take the cell as an
   * explicit parameter, never re-enter a root callsite), and the eager
   * fallback runs only after the flag read. Nested calls therefore share
   * the cell exactly like a fresh per-call array (same object down the
   * whole nest), and sequential calls each re-zero before invoking, so a
   * set abort flag or a saturated step count can never leak from one call
   * into the next. Guarded {@code $pure} leaves use slot 0 only (their
   * compiled protocol never touches slot 1), so they share the same cell
   * with no additional clearing. Fibers are capability-owned and workers
   * are synchronous Java calls, so no cross-thread or re-entrant use can
   * interleave a zero-invoke-read sequence (and even a foreign unwind
   * stays sound: the next use re-zeroes first).
   */
  public int[] pureAbortCell;

  /**
   * The fiber's shared {@code $pure} / {@code $pureRec} abort/step cell
   * (See Note [Shared pure abort cell]): created once per fiber, handed
   * out zeroed on every root call. Generated code calls this instead of
   * allocating a fresh array per call site execution.
   */
  public int[] pureAbortCell() {
    int[] cell = pureAbortCell;
    if (cell == null) {
      cell = new int[2];
      pureAbortCell = cell;
    }
    cell[0] = 0;
    cell[1] = 0;
    return cell;
  }

  /** Scheduler identity (Goal 0009). Zero until a scheduler assigns one. */
  public int id;
  /** Capability index. */
  public int capId;
  /**
   * O(1) run-queue membership: the capability id whose {@code runq} holds
   * this fiber, or -1 when queued nowhere. Maintained by {@link Scheduler}
   * under {@link RtsLock#LOCK} on every enqueue, dequeue, poll, steal,
   * migration, and clear; read under the same lock. A fiber is on at most
   * one run queue at a time.
   */
  int runQueueCap = -1;
  /** When set, {@link Abi#YIELD} returns to the scheduler instead of resuming. */
  public boolean yieldToScheduler;
  /**
   * Wave 29S: true only for startup roots registered in {@link
   * Scheduler#rootStatus}. Fast guard so per-turn {@code recordRootStatus}
   * returns without acquiring {@link RtsLock#LOCK} for the 99.99% of
   * fibers that are never roots. Set once at root publication; never reset.
   */
  boolean isRootFiber;
  /**
   * Wave 34K: O(1) membership bit mirroring {@code Scheduler.censusEligible}
   * (guarded by {@link RtsLock#LOCK}). Avoids O(N) {@code ArrayList.contains}
   * on fiber completion in high-churn workloads ({@code cancel-O0}, {@code async}).
   */
  boolean inCensusEligible;
  /** Test/handshake: fiber still inside an accelerator frame. */
  public boolean inAccelerator;
  /** Owning scheduler, or null. */
  public Scheduler scheduler;

  /**
   * Canonical ThreadId# holder (ADR 0023 O1; H4 factory rule). Null until
   * first {@code myThreadId#} or fork return. Volatile: the fast path stays
   * a field load (acquire against the publication write); the miss path
   * allocates through {@link ThreadId#forFiber} under {@link RtsLock#LOCK}.
   * HRP NON-ROOT: the snapshot never captures this field and the pass never
   * traces from fiber to memo — retention flows only from a reached holder
   * to its fiber, so rooting a memo can never immortalize a blocked fiber.
   */
  public volatile ThreadId threadId;
  /**
   * In-flight {@code killThread} dispatch pins (See Note [ThreadId Lifetime
   * Retirement] in {@link ThreadId}): one scoped pin per validated
   * canonical resolution, incremented under {@link RtsLock#LOCK} in
   * {@code KillThreadOps.canonicalTarget} and decremented in its
   * {@code finally} when the single dispatch returns or throws — never
   * transferred to a parked sender or a posted message. Nonzero declines
   * carrier pooling (the pin is nonblocking: retirement simply does not
   * happen while a dispatch is in flight). Guarded by {@link RtsLock#LOCK}.
   */
  int holderPins;
  /**
   * Thread label carrier (ADR 0023 L1): the caller's ByteArray# by
   * reference (no copy — pinned ThreadLabels aliases; observable
   * post-label mutation of the array is native-faithful), null when unset.
   * Volatile: set is release-or-stronger, get is acquire (H4 label row).
   * Captured by REFERENCE into the snapshot and traced exactly when the
   * fiber is marked (live) or retained-DONE through a reached holder — a
   * conditional edge source, never a pass root. The pass never copies the
   * payload ({@code ByteArray.payload()} is not a snapshot path).
   */
  public volatile ByteArray label;
  /**
   * Capability-affinity flag (ADR 0023): set by forkOn#, read by the
   * threadStatus# locked column (pinned TSO_LOCKED). Distinct from OS
   * binding: forkOn# must never make a thread report OS-bound.
   */
  public boolean capabilityLocked;
  /**
   * OS-bound flag (ADR 0023): mirrors pinned {@code tso->bound != NULL}
   * ({@code isThreadBound}, Threads.c). Fork children (plain and forkOn#)
   * are always unbound. The startup root's binding is explicit per
   * construction path ({@link Scheduler#newRoot}): no bound-task machinery
   * exists yet, so current startup passes false — which DIFFERS from a
   * native threaded main (bound task per RtsMain:74-77, RtsAPI:563-564,
   * Schedule:2696-2705). That gap is recorded target-defined behavior
   * (D-STARTUP-BIND), not a universal "false everywhere" claim.
   */
  public boolean osBound;

  /**
   * Named run state (W0.7). {@link #park} writes {@link FiberState#BLOCKED};
   * owner wake/cancel apply write {@link FiberState#READY} (or DONE);
   * {@link Dispatcher#run} writes {@link FiberState#READY}→{@link FiberState#RUNNING}
   * at CONTINUE dispatch entry (F7R-1). Storage refinement (atomicity under
   * which guard) is Goal 0023 / W1.2; the field exists so park performs the
   * WE-1 transition now.
   */
  public FiberState state = FiberState.RUNNING;

  /**
   * When non-null, this fiber is parked on a black-hole wait (Goal 0006
   * deterministic harness), MVar, STM retry, timer, or NIO wait. Cleared when
   * woken or cancelled. After W0.7, writers are {@link #park}, owner cancel
   * apply, and owner wake apply; foreign carriers must not clear it (use
   * {@link Waker}).
   */
  public Object blockedOn;

  /**
   * Cancel token from the last {@link #park} (typically the {@link WaitEdge}
   * object). Null when not parked via {@code park}. Goal 0023 migrates legacy
   * producers onto this field. Cleared by owner cancel (REMOVED) or owner wake.
   */
  public Object waitToken;

  /**
   * Last {@link ThrowToWaitIndex} this sender registered a {@code throwTo}
   * wait in (the owning scheduler's index the current wait edge was linked
   * in), or null when no {@code throwTo} wait is live. A cross-scheduler
   * re-park prunes the stale edge in this previous foreign index as well as
   * the new index before overwriting {@link #blockedOn}, so no
   * {@code (target, sender)} edge outlives the wait it mirrors. Guarded by
   * {@link RtsLock#LOCK}.
   */
  ThrowToWaitIndex lastThrowToWaitIndex;

  /**
   * W21-3 reusable MVar waiter node (zero per-park heap allocation while
   * parked on a single MVar). The cached node is reused by {@link MVar}
   * when this fiber is not already parked on an MVar wait ({@code
   * mvarWaiterLive == false}); when somehow already in use the MVar falls
   * back to a fresh node. Guarded by {@link RtsLock#LOCK} together with the
   * MVar queues. Release clears the edge reference so no dead closure
   * leaks (INV-HEAP-002: the cached node retains only its owning fiber).
   */
  MVar.Waiter mvarWaiterCache = null;
  boolean mvarWaiterLive = false;

  /**
   * Async request deferred after {@link CancelResult#LOST}: raise at the
   * <em>next</em> safe point without undoing the hand-off (WE-5 / F7-4).
   *
   * <p>Preferential only while {@link #mask} is {@link Abi#UNMASKED} (TD-3).
   * Under masked, LOST requests enter ordinary LIFO pending instead.
   */
  AsyncReq deferredAsync;

  /**
   * Wait token recorded at {@link CancelResult#LOST} (freeze §3.3). Under
   * {@link Abi#MASKED_INTERRUPTIBLE}, delivery waits until the fiber parks on a
   * <em>different</em> interruptible wait (TD-4).
   */
  Object deferredLostToken;

  /** Active STM retry watches (Goal 0010); cleared on wake or cancel. */
  public java.util.ArrayList<StmTxn.StmWatch> stmWatchTokens;

  /**
   * Current STM transaction for compiled primops (W1.4). Null outside
   * {@code atomically#} / nested {@code catchRetry#} children. Harness
   * {@link Stm} still passes {@link StmTxn} explicitly.
   */
  public StmTxn currentTxn;

  /**
   * Whole retained STM operation to re-run after a retry wake (H7).
   * Helper-only resume: the supplier re-enters the originating helper
   * ({@code atomically}, {@code atomicallyValue}, or {@code orElse}) with its
   * original arguments. Cleared on terminal outcomes and on cancel.
   */
  public java.util.function.Supplier<StmTxn.Outcome> stmResumeBody;

  /** Trace list paired with {@link #stmResumeBody}. */
  public java.util.List<String> stmResumeTrace;

  private final int stackLimit;
  /** Test-only: skip the logical limit so a negative control can grow past it. */
  private boolean limitDisabledForTest;
  /** When set, the dispatcher checks the live extent before every block. */
  public final boolean checking;

  /**
   * Masking state: {@link Abi#UNMASKED}, {@link Abi#MASKED_UNINTERRUPTIBLE}, or
   * {@link Abi#MASKED_INTERRUPTIBLE} (GHC Exception.cmm encoding). Restored by
   * mask and catch frames.
   *
   * <p>Note [Mask Publication / JMM Ordering]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The owning carrier writes this word on its own thread (mask/catch
   * frames), but a <em>foreign</em> {@code throwTo} sender thread reads it
   * cross-thread through {@link AsyncHarness#maskAllows} (and the
   * {@link Scheduler} direct/masked fast paths built on it, under
   * {@link RtsLock#LOCK}) to decide synchronous delivery versus deferral.
   * As a plain {@code int} that read raced with the owner's writes
   * (JLS 17.4.5 data race): a sender could observe a stale
   * {@link Abi#UNMASKED} after the target entered a masked section and
   * deliver an async exception inside it — corrupting the masked
   * {@code MVar} critical sections {@code Chan}/{@code QSem} rely on — or
   * a stale masked value after unmask and defer spuriously. {@code
   * volatile} gives the textbook pairing: the owner's volatile store
   * happens-before any later volatile read that observes it, so the
   * sender's verdict is never older than the latest completed mask
   * transition. Owner-local reads are unaffected (a thread always
   * observes its own latest write), and no scheduling state moves
   * (INV-RTS-001/002, INV-STACK-001..005).
   */
  public volatile int mask;

  /**
   * This Haskell thread's device errno (ADR 0015 version 3). GHC saves and
   * restores C errno across thread switches ({@code rts/Schedule.c}); here
   * the value lives in the TSO, so switches need no copy. The dispatcher
   * binds the running fiber ({@link DeviceErrno}) on entry; device shims
   * read and write this field through {@link DeviceErrno#get}/
   * package-private set. Plain {@code int}: only the owning carrier touches
   * it while bound. 0 until a shim sets it.
   */
  public int deviceErrno;

  /** The exception being unwound, or null. Not a {@link Throwable}. */
  public HsException raised;

  /**
   * Slice-1 dynamic cost-centre stack (See Note [Cost-Centre Stacks and -xc Exception Traces]).
   * The per-fiber profiling carrier: every change goes through an explicit
   * {@link CostCentreStack.SetCcsFrame} on this stack, so the enclosing
   * CCS restores on both return and unwind. {@link CostCentreStack#EMPTY}
   * (never null after construction) while profiling is OFF or unattributed.
   */
  public CostCentreStack currentCcs = CostCentreStack.EMPTY;

  /**
   * Wave 29A per-fiber {@code raise#}/{@code raiseIO#} reuse cell: the last
   * {@code USER}-tagged wrapper this fiber raised. Re-raising the identical
   * payload object reuses the wrapper instead of allocating a fresh {@code
   * HsException} per frame (the {@code bracket_} rethrow path). Cleared in
   * {@link #releaseDoneStorage} so no dead payload outlives the fiber
   * (INV-HEAP-002). Fiber-private: only the owning carrier touches it while
   * {@code RUNNING}, exactly like {@code raised}.
   */
  private HsException cachedUserException;

  /** True while an asynchronous delivery is unwinding (raiseAsync). */
  public boolean deliveringAsync;

  /**
   * Slice 3 causal laziness tracking (INV-STACK-001..005, INV-RTS-001..002).
   *
   * <p>{@code currentCostCenterId} is the forcing context new claims
   * attribute to; {@code activeThunkUpdateDepth} counts live {@code
   * ThunkUpdate} frames. The parallel causal arrays are lazily allocated
   * on first claim (null until then) and grow 2x: per live update frame
   * they record the forcing caller ID, the producer (updatee) ID, and the
   * frame's absolute post-push {@code rsp} ({@code committedR + rsp}, so
   * segment spills never invalidate them). They hold no references — zero
   * GC/header impact (INV-HEAP-001).
   *
   * <p>Every {@code rsp}-lowering path truncates entries whose frame is
   * gone ({@code causalFrameRsp > newAbsRsp}), restoring {@code
   * currentCostCenterId} from the deepest popped frame's caller, so sync
   * unwind, async unwind, and range pre-pass dispatches stay self-healing
   * with no per-frame bookkeeping at unwind sites.
   */
  public long currentCostCenterId;

  public int activeThunkUpdateDepth;

  private long[] causalCallerCc;

  private long[] causalProducerCc;

  private int[] causalFrameRsp;

  /**
   * Wave 19 Track 4: the capability this fiber is currently mounted on, or
   * null while unmounted (queued, parked, or standalone). Set by {@link
   * #mount} and cleared by {@link #saveAndUnmount}; read by the hot
   * inbox/async probes instead of walking {@code scheduler -> caps ->
   * capability} (a 4-pointer chain) on every block boundary. Written only
   * by the owning carrier at mount/unmount; read by the owner on hot paths
   * and by posting threads through {@link Capability} (volatile), so the
   * field itself is volatile for cross-thread publication.
   */
  public volatile Capability mountedCap;

  /**
   * Wave 19 Track 4: summary poll word for the hot {@code CONTINUE} /
   * {@code RETURN} path. Bitwise OR of {@link #POLL_INBOX_BIT},
   * {@link #POLL_DELIVERING_BIT}, {@link #POLL_LIMIT_BIT}, {@link
   * #POLL_SKIP_BIT}, {@link #POLL_QUEUED_BIT}, and {@link
   * #POLL_DEBUG_BIT}; zero means no inbox, async, limit, skip, queued, or
   * debug-step work is pending. Refreshed by {@link #refreshPollFlags} at
   * mount/unmount, drain, poll, enqueue, and limit-toggle points, and by
   * foreign inbox posts through the mounted capability back-pointer.
   * Volatile: foreign posts release-store it and the owner acquire-loads
   * it (a stale true only costs a slow-path drain; a stale false is
   * bounded by the 1024-tick periodic fresh drain, which is retained as
   * the backstop).
   *
   * <p>P7-3: the debug-step bit is never set by a raw read-modify-write
   * of this word (which would race foreign {@link #markInboxPending}
   * posts). The debugger owns the dedicated {@link #debugStepping} field;
   * {@link #pollBits} folds it into every recompute, so refreshes preserve
   * stepping instead of wiping it.
   */
  public volatile int pollFlags;

  /** Poll word bits (see {@link #pollFlags}). */
  public static final int POLL_INBOX_BIT = 1;
  public static final int POLL_DELIVERING_BIT = 2;
  public static final int POLL_LIMIT_BIT = 4;
  public static final int POLL_SKIP_BIT = 8;
  public static final int POLL_QUEUED_BIT = 16;
  /**
   * Debug-step poll bit (P7-3: single source of truth is {@link
   * DapRuntimeGate#POLL_DEBUG_BIT}; this compile-time-constant copy keeps
   * the hot {@link #pollBits} recompute free of a {@code DapRuntimeGate}
   * class-init while staying identical by construction). Present in this
   * word exactly when {@link #debugStepping} is true; set only via {@link
   * #pollBits}, never by a raw {@code pollFlags |=} from any thread.
   */
  public static final int POLL_DEBUG_BIT = DapRuntimeGate.POLL_DEBUG_BIT;

  /**
   * P7-3: dedicated debugger-stepping mark. Owned by the debugger thread
   * (via {@link DapRuntimeGate#markStepping} / {@link
   * DapRuntimeGate#clearStepping}); volatile so the owning carrier observes
   * it promptly. Folded into {@link #pollFlags} by {@link #pollBits} (and
   * therefore by {@link #refreshPollFlags} and {@link #markInboxPending}),
   * so stepping survives every recompute and forces the dispatcher slow
   * loop — where {@link DapRuntimeGate#onSafePointPoll} fires — without
   * adding an async delivery point (INV-RTS-002).
   */
  public volatile boolean debugStepping;

  /**
   * When set, the next dispatcher safe-point poll skips delivery so a catch
   * handler runs with the exception before another request is considered.
   */
  public boolean skipAsyncPoll;

  /** Optional harness that records delivery events; null in production runs. */
  public AsyncHarness asyncHarness;

  /**
   * Wave 29W: lazily allocated pending-async deque. Most fibers never
   * receive an async exception, so the eager {@code new ArrayDeque<>()}
   * (object header plus an empty {@code Object[17]} table) is pure waste —
   * and dead fibers retained in the scheduler registry would pin those
   * arrays in old-gen. Every reader/writer below treats {@code null} as
   * empty; {@link #drainPendingAsync} and {@link #releaseDoneStorage}
   * scrub the field back to {@code null} (INV-HEAP-002). A non-empty
   * queue is never dropped: {@code releaseDoneStorage} only nulls an
   * empty queue so a DONE fiber drained before {@code ackThrowers} keeps
   * its requests until the death drain runs.
   */
  private ArrayDeque<AsyncReq> pending;

  /**
   * Note [Slice G masked throwTo slot]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A single inline pending-{@code throwTo} slot for a masked target with
   * zero queued requests (INV-RTS-002). When {@code throwTo} arrives on a
   * same-capability masked target that is mask-hidden ({@link
   * AsyncHarness#maskAllows} false, so no synchronous delivery is possible)
   * and has no queued or deferred request, the owner installs the prepared
   * {@link AsyncReq} here instead of allocating the pending deque — the
   * slow path's per-call {@code ArrayDeque} plus its map/register activity.
   * The sender parks on the ordinary {@link ThrowToBlocker} (owner already
   * holds the target, so no post and no {@code throwToRequests} map entry),
   * keeping cancel/revoke, death-drain, and wait-index semantics identical
   * to the slow path.
   *
   * <p>Ordering: the slot holds the OLDEST request. A second sender finds
   * {@link #hasPendingAsync} true and takes the exact slow path, whose
   * {@code addFirst} deque entries are all newer; {@link #pollAsync}
   * therefore drains the deque head (newest) first and the slot last,
   * preserving the native LIFO order (RaiseAsync.c:523-524). Unmask,
   * death-drain, snapshot, and poll-word legs all observe the slot through
   * the shared helpers below, so no delivery site needs a special case.
   *
   * <p>A settled (REVOKED/RAISED/RELEASED) slot is garbage: the fast-path
   * entry drops it before reuse, and delivery skips it like any tombstone.
   */
  AsyncReq maskedSlot;

  private String fault;

  /**
   * Typed heap-overflow evidence for {@link #fault}: set only by the
   * package-private {@link #faultHeapOverflow(String)} lane (the scheduler
   * fault arms, on a typed {@code HeapOverflowExit}), never by fault
   * message text. {@code Main} decides exit 251 from this mark (copied to
   * its outcome snapshot), so a lookalike fault string recorded through
   * the public {@link #fault(String)} lane can never spoof the mapping.
   */
  private boolean heapOverflowFault;

  public Fiber(long fuel, int stackLimit, boolean checking) {
    this(fuel, stackLimit, checking, INITIAL_BANK_SLOTS, false);
  }

  /**
   * Full initialization with an explicit initial bank size, in slots per
   * lane. The initial banks are {@code Math.max(64, initialCapacity)}
   * clamped to the stack limit; deeper stacks grow on demand through
   * {@link #reserve} (doubling, bounded by {@code stackLimit}) and spill
   * in {@link Abi#INITIAL_STACK} quanta as before.
   *
   * <p>Standalone fibers (the public shape): allocate private 256-slot
   * call-scratch banks, exactly as before W14-2, so direct unit tests that
   * stage {@code f.w[0]}/{@code f.r[0]} without a capability keep working
   * unchanged.
   */
  public Fiber(long fuel, int stackLimit, boolean checking, int initialCapacity) {
    this(fuel, stackLimit, checking, initialCapacity, false);
  }

  /**
   * Note [Initial stack banks on scheduled fibers]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * RtsFlags validates the eager byte request before starting the scheduler.
   * Divide the requested 64-bit words over the two equally sized banks.
   * Round an odd word up to a complete pair so the reservation covers the
   * request. The default 128 words fit exactly in our 64-slot minimum.
   * The hard limit wins even when smaller. The flag reports the requested
   * size, independently of the physical banks and their later growth.
   */
  static int scheduledInitialSlots(int stackLimit) {
    long words = RtsFlags.initialStkBytes() / Long.BYTES;
    int slots = (int) ((words + 1) / 2);
    return Math.min(stackLimit, Math.max(INITIAL_BANK_SLOTS, slots));
  }

  /**
   * Scheduled-fiber allocator (W14-2): the fiber starts <em>unmounted</em>
   * ({@code w}/{@code r} are the shared zero-length {@link #UNMOUNTED_W} /
   * {@link #UNMOUNTED_R}) with zero call-scratch bytes allocated. The
   * scheduler stages the entry action into the parked handoff slots (or
   * the overflow banks); {@link Dispatcher#run} mounts the owning
   * capability's scratch and restores the live prefix before executing.
   * Used by {@link Scheduler} fork/root/finalizer paths; never by direct
   * unit tests. Initial banks carry the {@code -k}/{@code -ki}
   * reservation from {@link #scheduledInitialSlots(int)}.
   */
  static Fiber newScheduledFiber(long fuel, int stackLimit, boolean checking) {
    return new Fiber(fuel, stackLimit, checking, scheduledInitialSlots(stackLimit), true);
  }

  /**
   * W20-3 pooled scheduled-fiber allocator: reuses a default-sized bank
   * pair from the owning capability's {@link StackBankPool} when the
   * requested shape matches (the limit admits default banks), else
   * allocates fresh. Used by production {@code forkIO} paths (short-lived
   * fibers); roots, upcalls and test scaffolding keep private banks.
   */
  static Fiber newPooledScheduledFiber(
      Scheduler owner, int cap, long fuel, int stackLimit, boolean checking) {
    // W289 (See Note [W289 Spawn Bookkeeping Budget] in StackBankPool):
    // build bankless, then let the pool install a scrubbed pair in place.
    // A hit allocates zero bank arrays and no BankPair record; a miss
    // allocates banks sized as in newScheduledFiber.
    Fiber f = new Fiber(fuel, stackLimit, checking, true);
    // The bank pool retains only INITIAL_BANK_SLOTS pairs, so it backs
    // exactly the default-sized scheduled shape. An explicit -k/-ki
    // reservation above that size (or a limit below it) allocates fresh
    // sized banks instead of silently shrinking to the pooled shape;
    // with no flag the pool leg is identical to before.
    int initialSlots = scheduledInitialSlots(stackLimit);
    if (owner != null
        && initialSlots == INITIAL_BANK_SLOTS
        && cap >= 0
        && cap < owner.caps.size()
        && owner.caps.get(cap).bankPool.acquireInto(f)) {
      return f;
    }
    f.mountFreshInitialBanks(initialSlots);
    return f;
  }

  /**
   * W289 bankless scheduled-fiber constructor: the {@code emptyBanks} leg
   * of the general constructor shape with zero-length lanes and zero
   * allocated stack slots, for {@link #newPooledScheduledFiber} to fill
   * from the pool (or freshly, on a miss) before publication. Never
   * escapes unmounted-bankless: the factory mounts banks on both legs
   * before returning, and {@link #installPooledBanks} /
   * {@link #mountFreshInitialBanks(int)} are the only installs. Fuel/stack
   * validation is identical to every other constructor.
   */
  private Fiber(long fuel, int stackLimit, boolean checking, boolean bankless) {
    if (!bankless) {
      throw new IllegalArgumentException("bankless constructor requires bankless=true");
    }
    if (fuel <= 0 || stackLimit <= 0) {
      throw new IllegalArgumentException("fuel and stack limit must be positive");
    }
    this.ws = EMPTY_WORDS_0;
    this.rs = EMPTY_REFS_0;
    this.allocatedStackSlots = 0L;
    this.scheduled = true;
    this.w = UNMOUNTED_W;
    this.r = UNMOUNTED_R;
    this.fuel = fuel;
    this.fuelReset = fuel;
    this.stackLimit = stackLimit;
    this.checking = checking;
    recomputeMax();
  }

  /**
   * True while this fiber runs on capability-local scratch (W14-2). Set
   * only by the scheduled constructor; standalone fibers keep private
   * banks for their whole life and never mount or unmount. Read by {@link
   * Dispatcher} at run entry/exit and by the handoff helpers to pick the
   * array lane versus the parked slots.
   */
  final boolean scheduled;

  private Fiber(
      long fuel, int stackLimit, boolean checking, int initialCapacity, boolean scheduled) {
    if (fuel <= 0 || stackLimit <= 0) {
      throw new IllegalArgumentException("fuel and stack limit must be positive");
    }
    int init = Math.min(Math.max(INITIAL_BANK_SLOTS, initialCapacity), stackLimit);
    this.ws = new long[init];
    this.rs = new Object[init];
    this.allocatedStackSlots = 2L * init;
    this.scheduled = scheduled;
    if (scheduled) {
      // Zero call-scratch bytes: mount installs the capability scratch.
      this.w = UNMOUNTED_W;
      this.r = UNMOUNTED_R;
    } else {
      this.w = new long[Abi.REGISTER_CAPACITY];
      this.r = new Object[Abi.REGISTER_CAPACITY];
    }
    this.fuel = fuel;
    this.fuelReset = fuel;
    this.stackLimit = stackLimit;
    this.checking = checking;
    recomputeMax();
  }

  private void recomputeMax() {
    if (limitDisabledForTest) {
      maxW = ws.length;
      maxR = rs.length;
    } else {
      maxW = Math.min(ws.length, stackLimit - committedW);
      maxR = Math.min(rs.length, stackLimit - committedR);
    }
  }

  /**
   * TARGET-DEFINED guest capacity mapping for the overflow report leg:
   * 8 bytes per word/ref slot across the attached segment chain ({@code
   * allocatedStackSlots * 8}), mirroring native all-chunks allocated
   * accounting ({@code rts/Threads.c:89,113,645-648,783-784}) read from
   * the PASSED target thread. Excludes registers, JVM object headers,
   * and detached snapshots; no claim of native chunk geometry. The
   * volatile scalar gives remote-coherent completed publication, not a
   * stopped-target snapshot. Package-visible: reporting only.
   */
  long allocatedStackBytes() {
    return allocatedStackSlots * 8L;
  }

  /** Goal 0007 freeze AC3 negative control: grow past the logical limit. */
  void disableLimitForTest() {
    limitDisabledForTest = true;
    recomputeMax();
  }

  // ---------------------------------------------------------------- stack

  /**
   * A previous segment saved under an {@link UnderflowFrame}. Package-private
   * so the underflow frame can restore it.
   */
  static final class SavedSegment {
    final long[] ws;
    final Object[] rs;
    final int wsp;
    final int rsp;
    final int rhw;
    final int segLiveUpdates;

    SavedSegment(long[] ws, Object[] rs, int wsp, int rsp, int rhw, int segLiveUpdates) {
      this.ws = ws;
      this.rs = rs;
      this.wsp = wsp;
      this.rsp = rsp;
      this.rhw = rhw;
      this.segLiveUpdates = segLiveUpdates;
    }

    // Synthetic segments built outside spill (underflow tests): no live
    // updates were counted, matching the clearSpecials post-state.
    SavedSegment(long[] ws, Object[] rs, int wsp, int rsp, int rhw) {
      this(ws, rs, wsp, rsp, rhw, 0);
    }
  }

  /**
   * Make room for {@code words} word slots and {@code refs} reference slots.
   * Spills into a new segment when the current one is full. Returns false and
   * raises {@link HsException#STACK_OVERFLOW} when the logical limit would be
   * passed, counting a prospective spill's link pair. A block that gets false
   * should return {@link Abi#RAISE} when {@link #raised} is non-null,
   * otherwise {@link Abi#FAULT}.
   */
  public boolean reserve(int words, int refs) {
    if (wsp + words <= maxW && rsp + refs <= maxR) {
      return true;
    }
    return reserveSlow(words, refs);
  }

  private boolean reserveSlow(int words, int refs) {
    return reserve(words, refs, true);
  }

  /**
   * Make room in the current segment without spilling its existing frame
   * layout. The logical stack limit and overflow behavior match
   * {@link #reserve}; successful growth only enlarges the current lane arrays.
   * This is for resumptions that must inspect the old frame after reserving.
   */
  public boolean reserveCurrentSegment(int words, int refs) {
    if (wsp + words <= maxW && rsp + refs <= maxR) {
      return true;
    }
    return reserve(words, refs, false);
  }

  /**
   * Whether the current segment banks already hold {@code words} word slots
   * and {@code refs} reference slots, with no spill and no growth. W9-4
   * {@code INDIRECTION -> Pap} shortcut headroom: when the slow path's peak
   * need fits the current banks, no reserve along that path can spill the
   * segment (see {@link Apply} for the peak table).
   */
  boolean currentSegmentHasRoom(int words, int refs) {
    return wsp + words <= ws.length && rsp + refs <= rs.length;
  }

  /**
   * Note [W278 Fused Indirection Headroom Probe]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The evaluated-thunk shortcut in {@link Apply} needs one non-mutating
   * verdict: the logical limit holds depth plus peak on both lanes AND
   * the current segment banks hold the peak outright (then no reserve on
   * the slow path can spill or grow; see {@link Apply}). The old shape
   * spelled that as three probes ({@code stackDepthWords} +
   * {@code stackLimit} + {@link #currentSegmentHasRoom}) at both chase
   * sites. This single probe reads each field once, mutates nothing, and
   * keeps the arithmetic (and its overflow-free bound: depths and needs
   * are both at most {@code stackLimit}) verdict-identical, so C2 sees one
   * small straight-line guard on the WHNF/PAP hot path instead of three
   * calls. No safe point, fence, or state sits inside the probe
   * (INV-STACK-001..005, INV-RTS-004 unchanged).
   */
  boolean indirectionHeadroom(int wNeed, int rNeed) {
    return committedW + wsp + wNeed <= stackLimit
        && committedR + rsp + rNeed <= stackLimit
        && wsp + wNeed <= ws.length
        && rsp + rNeed <= rs.length;
  }

  /**
   * W41-04 spill-window entry headroom probe (PRD §4, entry-guard leg).
   *
   * <p>See Note [Top-Down Capability-Staged evalWhnf Window] in
   * {@link Dispatcher}. Pure probe: mirrors the {@link #reserve} fast path
   * ({@code wsp + words <= maxW && rsp + refs <= maxR}) with no mutation,
   * no growth, and no spill, so a window that cannot materialize its full
   * {@code 16}-frame worst case fails closed to the legacy Dispatcher path
   * at entry instead of faulting mid-window.
   */
  boolean canReserveFast(int words, int refs) {
    return wsp + words <= maxW && rsp + refs <= maxR;
  }

  /** Shared reserve path; only ordinary reserve may install an underflow link. */
  private boolean reserve(int words, int refs, boolean allowSpill) {
    int needW = wsp + words;
    int needR = rsp + refs;
    int seg = Abi.INITIAL_STACK;
    // Spill when this segment cannot hold the request within INITIAL_STACK, and
    // a fresh segment (plus the underflow frame) can. Otherwise grow.
    boolean spill = allowSpill
        && (needW > seg || needR > seg)
        && words <= seg
        && refs + 2 <= seg
        && (wsp > 0 || rsp > 0)
        && ws.length <= seg
        && rs.length <= seg;
    int totalW = committedW + wsp + words;
    // A spill installs a SavedSegment plus Underflow Info pair, both counted
    // by stackDepthRefs. Charge the pair before mutating so a capped fiber
    // refuses instead of landing past its logical limit.
    int totalR = committedR + rsp + refs + (spill ? 2 : 0);
    if (!limitDisabledForTest && (totalW > stackLimit || totalR > stackLimit)) {
      return faultStackLimitSlow(totalW, totalR);
    }
    if (needW <= ws.length && needR <= rs.length) {
      return true;
    }
    growReserveCold(words, refs, spill);
    return true;
  }

  /**
   * Wave B3 cold growth tail of {@link #reserve}: segment spill plus bank
   * doubling, out of line so the hot reserve body (spill decision, stack
   * limit gate, fast fit) stays under the C2 {@code FreqInlineSize}
   * budget. Runs only when the fast fit misses (amortized rare: spill
   * installs a fresh segment, growth doubles); the mutation sequence is
   * exactly the previously inline one (INV-STACK-002).
   */
  private void growReserveCold(int words, int refs, boolean spill) {
    if (spill) {
      spillSegment();
      if (wsp + words <= ws.length && rsp + refs <= rs.length) {
        return;
      }
    }
    if (wsp + words > ws.length) {
      int grown = grow(ws.length, wsp + words);
      allocatedStackSlots += (long) grown - (long) ws.length;
      ws = Arrays.copyOf(ws, grown);
    }
    if (rsp + refs > rs.length) {
      int grown = grow(rs.length, rsp + refs);
      allocatedStackSlots += (long) grown - (long) rs.length;
      rs = Arrays.copyOf(rs, grown);
    }
    recomputeMax();
  }

  private void spillSegment() {
    SavedSegment prev = new SavedSegment(ws, rs, wsp, rsp, rhw, segLiveUpdates);
    committedW += wsp;
    committedR += rsp;
    if (!checking && cachedSpillWs != null) {
      ws = cachedSpillWs;
      rs = cachedSpillRs;
      cachedSpillWs = null;
      cachedSpillRs = null;
    } else {
      ws = new long[Abi.INITIAL_STACK];
      rs = new Object[Abi.INITIAL_STACK];
    }
    // The old banks stay live in the saved segment; the new banks add.
    allocatedStackSlots += 2L * Abi.INITIAL_STACK;
    wsp = 0;
    clearSpecials();
    // W290: rsp/rhw are known-zero here (just reset above), so the link
    // pair lands by direct store with no post-increment read-modify-write
    // pair and no separate rhw copy; all other spill state is unchanged.
    rs[0] = prev;
    rs[1] = UnderflowFrame.frame();
    rsp = 2;
    rhw = 2;
    framesPushed++;
    recomputeMax();
  }

  /**
   * Restore the segment under an underflow frame (Goal 0007). Callers must
   * validate the link first (See Note [Underflow link fail-closed] in {@link
   * UnderflowFrame}): this method trusts the segment it is given.
   */
  void restoreSegment(SavedSegment prev) {
    committedW -= prev.wsp;
    committedR -= prev.rsp;
    long[] departingWs = ws;
    Object[] departingRs = rs;
    int departingRhw = rhw;
    long departing = (long) departingWs.length + (long) departingRs.length;
    ws = prev.ws;
    rs = prev.rs;
    // The departing current banks detach; the restored banks were counted
    // when installed.
    allocatedStackSlots -= departing;
    wsp = prev.wsp;
    rsp = prev.rsp;
    rhw = prev.rhw;
    clearSpecials();
    segLiveUpdates = prev.segLiveUpdates;
    recomputeMax();
    if (!checking
        && departingWs.length == Abi.INITIAL_STACK
        && departingRs.length == Abi.INITIAL_STACK
        && cachedSpillWs == null) {
      // INV-HEAP-002: scrub guest refs before caching so the cached banks
      // retain no live Haskell state; the cache is fiber-private and never
      // a semantic root (RootSnapshot/StackClone see only live lanes and
      // SavedSegment links). W290 guarded scrub: slots in [0, departingRhw)
      // that pops already nulled execute no reference write and pay no G1GC
      // barrier (the StackBankPool.scrub discipline), instead of the
      // unconditional Arrays.fill over the whole live extent; slots at or
      // above departingRhw are null by the live-extent invariant. Post-state
      // is identical: the cached bank is all-null.
      int bound = departingRhw <= 0 ? 0 : Math.min(departingRhw, departingRs.length);
      for (int i = 0; i < bound; i++) {
        if (departingRs[i] != null) {
          departingRs[i] = null;
        }
      }
      cachedSpillWs = departingWs;
      cachedSpillRs = departingRs;
    } else {
      offerBanksToPool(departingWs, departingRs, departingRhw);
    }
  }

  private int grow(int current, int needed) {
    long n = Math.max((long) current * 2, needed);
    return (int) Math.min(n, stackLimit);
  }

  public void pushW(long v) {
    ws[wsp++] = v;
  }

  public void pushR(Object o) {
    int p = rsp;
    rs[p++] = o;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
  }

  /**
   * Push a frame's return Info, which is always on top of its slots.
   *
   * <p>W17-HF1: the hot path checks one precomputed byte ({@link
   * Info#unwindKind}) with no method call, no reflection, and no string
   * compare, so ordinary {@code RETURN_POINT} pushes stay C2 leaf-inlinable.
   */
  public void pushInfo(Info i) {
    int p = rsp;
    rs[p++] = i;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
    framesPushed++;
    // Wave 33D: single cold outline. The hot normal-frame trajectory is one
    // unwindKind load plus one predicted not-taken branch; every special
    // frame (catch, update, mask, apply) funnels into pushInfoCold, which
    // maintains the W69 O(1) gate tops and the range-unwind side stack with
    // the exact legacy semantics. One invoke keeps this method C2-leaf-sized
    // (see the w33d budget check); C2 re-inlines the cold body on the rare
    // special trajectory, so the catch-free special pushes that Wave 29AD
    // used to skip outright now pay one cold call that returns before any
    // store instead.
    if (i.unwindKind != Info.UNWIND_NORMAL) {
      pushInfoCold(i, p);
    }
  }

  /**
   * Wave 33D cold outline of {@link #pushInfo}: W69 gate-top maintenance
   * plus the range-unwind side-stack record. Runs only for non-normal
   * frames (ordinary {@code RETURN_POINT} pushes never enter).
   *
   * <p>Gate tops are unconditional on side-stack recording: the new push
   * sits strictly above every live frame, so {@link #topCatchRsp} always
   * names the newest catch push and {@link #topUpdateRsp} always dominates
   * every live update's depth (see {@code tryUnwindZeroUpdateFast} for the
   * exactness proof). All catch/update installs funnel through here
   * ({@link #pushContinuation} rejects specials in checking mode; no direct
   * {@code rs} install ever places a {@code CatchFrame} or {@code
   * ThunkUpdate} frame), the same funnel the side stack itself trusts.
   * A non-catch special pushed with no catch recorded anywhere stays a
   * proven no-op inside {@link #noteSpecialPushSlow} (the Wave 29T prefix
   * returns before any store).
   */
  private void pushInfoCold(Info i, int postPushRsp) {
    byte kind = i.unwindKind;
    if (kind == Info.UNWIND_CATCH) {
      topCatchRsp = postPushRsp;
    } else if (i == ThunkUpdate.frame()) {
      topUpdateRsp = postPushRsp;
      segLiveUpdates++;
      // Post-G/H phase attribution: an update frame was pushed.
      RtsCounters.bumpUpdateFramePush();
    }
    if (kind == Info.UNWIND_CATCH || lowestCatchRsp != Integer.MAX_VALUE) {
      noteSpecialPushSlow(i, postPushRsp);
    }
  }

  /**
   * Slot-12 narrowed record for a {@link MaskFrame} install (the caller's word
   * slot is already pushed; this records the frame's {@link Info} exactly like
   * {@link #pushInfo} would for a mask-kind frame, minus the kind dispatch).
   *
   * <p>General-purpose (no benchmark, symbol, or handler recognition): the
   * contract is positional, not nominal — the caller installs the canonical
   * {@link MaskFrame#frame()}. The record verdict is identical to the
   * {@code pushInfo} path for a mask frame: the gate tops are untouched (a
   * mask is never a catch and never an update), the Wave 29T empty-side-stack
   * early-out returns before any store, the straight-line append runs the
   * exact four {@link #noteSpecialPushSlow} stores, and every other shape
   * (stale entries at/above the push depth, a push at/below the lowest catch,
   * missing or full banks) funnels into the shared {@link #noteSpecialPushCold}
   * with the identical arguments the generic path would compute. Splitting
   * the mask shape out keeps this method (plus its mask-install callers)
   * under HotSpot C2's inline budget on the
   * {@code mask_}-per-level trajectory, where the generic
   * {@code pushInfo}-then-dispatch chain otherwise survives as real calls
   * (INV-QUAL-006: zero special-casing — the geometry, not the call site,
   * selects this path).
   */
  void pushMaskInfo() {
    Info i = MaskFrame.frame();
    int p = rsp;
    rs[p++] = i;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
    framesPushed++;
    int low = lowestCatchRsp;
    if (low == Integer.MAX_VALUE) {
      return;
    }
    int top = specialTop;
    int[] sw = specialWsp;
    int[] sRsp = specialRsp;
    if (sw == null
        || top == sw.length
        || p <= low
        || (top > 0 && sRsp[top - 1] >= p)) {
      noteSpecialPushCold(i, p, top, low);
      return;
    }
    specialWsp[top] = wsp;
    specialRsp[top] = p;
    specialInfo[top] = i;
    specialTop = top + 1;
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold checking-mode fault of
   * {@link #pushContinuation}, out of line so the hot push keeps zero {@code
   * invokedynamic} string concatenation. Never returns normally.
   */
  private static void throwPushContinuationSpecialSlow(Info i) {
    throw new IllegalStateException(
        "pushContinuation of special frame " + i + " (unwindKind=" + i.unwindKind + ")");
  }

  /**
   * Push a compiler-generated {@link Abi#RETURN_POINT} continuation frame.
   *
   * <p>Wave 29H: identical to {@link #pushInfo} except it skips the
   * unwind-kind side-stack check. The caller guarantees
   * {@code i.unwindKind == Info.UNWIND_NORMAL} (a compile-time invariant:
   * every generated return block uses the default {@link Code#unwind}), so
   * {@link #noteSpecialPushSlow} would be a no-op. In {@code checking} mode
   * a special frame is rejected loudly instead of silently skipping the
   * record. Keep {@link #pushInfo} for every RTS special frame
   * ({@code CatchFrame}, {@code MaskFrame}, {@code ThunkUpdate}, {@code
   * ApplyFrame}, ...).
   */
  @Override
  public void pushContinuation(Info i) {
    if (checking && i.unwindKind != 0) {
      throwPushContinuationSpecialSlow(i);
    }
    int p = rsp;
    rs[p++] = i;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
    framesPushed++;
  }

  /**
   * W279 fused overrides (see {@link Stack#pushRefFrame}): the paired
   * pushR/pushContinuation sequence with one rsp/rhw update and the
   * checking refusal hoisted before either slot is written, so a refused
   * special frame leaves the stack bit-identical (INV-STACK-002). The word
   * twin writes the unboxed slot first (never a GC root, reused as-is on
   * pop). Both bodies stay C2-leaf-sized; no safepoint, lock, or VarHandle
   * sits inside (INV-RTS-004 untouched, INV-STACK-001/003 intact).
   */
  @Override
  public void pushRefFrame(Object o, Info i) {
    if (checking && i.unwindKind != 0) {
      throwPushContinuationSpecialSlow(i);
    }
    int p = rsp;
    rs[p++] = o;
    rs[p++] = i;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
    framesPushed++;
  }

  @Override
  public void pushWordFrame(long v, Info i) {
    if (checking && i.unwindKind != 0) {
      throwPushContinuationSpecialSlow(i);
    }
    ws[wsp++] = v;
    int p = rsp;
    rs[p++] = i;
    rsp = p;
    if (p > rhw) {
      rhw = p;
    }
    framesPushed++;
  }

  /**
   * Whether {@code i} carries an unwind effect beyond the default
   * pop-and-raise ({@link Code#unwind}). Reads the precomputed {@link
   * Info#unwindKind}, which covers every override in the RTS (16 sites;
   * see the {@code CODE_UNWIND_KIND} table) exactly. Package-private for
   * the unwind audit tests.
   */
  static boolean isUnwindSpecial(Info i) {
    return i != null && i.unwindKind != Info.UNWIND_NORMAL;
  }

  /**
   * Record a special-frame push on the range-unwind side stack (W17-4,
   * W17-HF1). Cold: runs only for non-normal frames.
   *
   * <p>Pushes are recorded even while {@link #deliveringAsync}: the range
   * pre-pass itself still bails on async delivery, but the handler-install
   * {@code MaskFrame} that {@code CatchFrame} pushes runs while delivery is
   * armed and stays live afterwards, so a later synchronous {@code raise#}
   * must see it — skipping it lets the pre-pass bulk-clear the live mask
   * restore without running its unwind (INV-STACK-002). Nothing is recorded
   * for a non-catch frame while {@link #lowestCatchRsp} is empty (the
   * pre-pass only runs with a catch entry present and never unwinds past
   * the lowest one). A push at or below the lowest recorded catch proves
   * every recorded entry was already popped (normal returns decrement
   * {@code rsp} directly), so the side stack is cleared wholesale instead
   * of appending a duplicate. Otherwise stale entries at or above the push
   * depth are popped first — an equal-depth re-push replaces the dead entry
   * instead of appending a second copy — keeping the side stack bounded
   * (Bug B fix: the old strict-{@code >} trim never dropped equal-depth
   * entries).
   */
  private void noteSpecialPushSlow(Info i, int postPushRsp) {
    // Wave 29P: single-leg hot path. The common append (inside a catch#,
    // above the lowest catch, no stale entries, capacity available) is
    // straight-line after one cold predicate: one specialTop load, one
    // lowestCatchRsp load, three array stores, two field stores. Every
    // deviation (wholesale reset, stale trim, non-catch with empty side
    // stack, growth) routes to noteSpecialPushCold, which replicates the
    // exact original body. The method stays tiny (<= 110B) and C2-inlinable
    // into pushInfo on the exception-catch-unwind trajectory.
    //
    // Wave 29T: the dominant record shape (a ThunkUpdate/MaskFrame pushed
    // with no catch# on the stack) returns before the cold predicate: two
    // loads and one fused bound/kind check, never entering
    // noteSpecialNeedsCold/noteSpecialPushCold. Reachable-state exactness:
    // every lowestCatchRsp -> MAX_VALUE transition either empties the side
    // stack or leaves entries strictly below any future push depth, so the
    // skipped cold legs (wholesale reset, stale trim) cannot fire here.
    int low = lowestCatchRsp;
    if (low == Integer.MAX_VALUE && i.unwindKind != Info.UNWIND_CATCH) {
      return;
    }
    int top = specialTop;
    if (noteSpecialNeedsCold(i, top, postPushRsp, low)) {
      noteSpecialPushCold(i, postPushRsp, top, low);
      return;
    }
    specialWsp[top] = wsp;
    specialRsp[top] = postPushRsp;
    specialInfo[top] = i;
    specialTop = top + 1;
    // Hot path implies NOT (non-catch && low == MAX), so low == MAX implies
    // a catch push: recording it as the new lowest catch is exact (writing
    // MAX when postPushRsp == MAX is a same-value no-op).
    if (low == Integer.MAX_VALUE) {
      lowestCatchRsp = postPushRsp;
      syncCatchHint = top;
    }
  }

  /**
   * Wave 29P cold predicate for {@link #noteSpecialPushSlow}: true when the
   * push needs anything but a straight-line append (push at/below the lowest
   * catch, stale entries at/above the push depth, a non-catch frame with an
   * empty side stack, or no bank capacity). Small and single-caller, so C2
   * inlines it back into the hot path.
   */
  private boolean noteSpecialNeedsCold(Info i, int top, int postPushRsp, int low) {
    if (low != Integer.MAX_VALUE && postPushRsp <= low) {
      return true;
    }
    if (top > 0 && specialRsp[top - 1] >= postPushRsp) {
      return true;
    }
    if (i.unwindKind != Info.UNWIND_CATCH && low == Integer.MAX_VALUE) {
      return true;
    }
    int[] sw = specialWsp;
    return sw == null || top == sw.length;
  }

  /**
   * Wave 29X cold entry for {@link #noteSpecialPushSlow}: a C2-inlinable
   * prefix for the dominant 1-stale-entry in-place overwrite (the {@code
   * exception-catch-unwind:sync} {@code bracket_} shape, where a {@code
   * MaskFrame} push/pop by normal return inside an outer {@code catch#}
   * leaves one stale entry behind). Because {@code specialRsp[0..top)} is
   * strictly increasing at all times, {@code postPushRsp > low && top > 0
   * && specialRsp[top - 1] >= postPushRsp && (top == 1 || specialRsp[top -
   * 2] < postPushRsp)} proves exactly one stale entry sits on top, so the
   * push overwrites it in place: {@code trimSpecialsForPush} would pop
   * exactly {@code top - 1} (nulling it) and stop, {@code
   * ensureSpecialCapacity} is a no-op (the slot is already in-bounds), the
   * three lanes are rewritten identically, {@code specialTop} stays {@code
   * top}, and {@code lowestCatchRsp} stays {@code low} ({@code postPushRsp
   * > low} also proves {@code low != Integer.MAX_VALUE}, and a catch push
   * cannot lower it). Every other shape delegates to {@link
   * #noteSpecialPushSlowest}.
   */
  private void noteSpecialPushCold(Info i, int postPushRsp, int top, int low) {
    if (postPushRsp > low
        && top > 0
        && specialRsp[top - 1] >= postPushRsp
        && (top == 1 || specialRsp[top - 2] < postPushRsp)) {
      int idx = top - 1;
      specialWsp[idx] = wsp;
      specialRsp[idx] = postPushRsp;
      specialInfo[idx] = i;
      return;
    }
    noteSpecialPushColdRest(i, postPushRsp, top, low);
  }

  /**
   * Wave 29Z cold continuation of {@link #noteSpecialPushCold}: the 2- and
   * 3-stale-entry in-place overwrites (the {@code modifyMVar_} / {@code
   * withMVar} / {@code bracket} shapes, where nested {@code MaskFrame} /
   * {@code CatchFrame} pushes popped by normal return leave 2 or 3 stale
   * entries behind) and the root re-push/reset ({@code postPushRsp <= low}
   * proves every recorded catch was popped). Because {@code
   * specialRsp[0..top)} is strictly increasing, the stale count is provable
   * from the top entries; every popped slot is nulled (INV-HEAP-002).
   * Anything else (4+ stale entries, initial bank allocation) delegates to
   * {@link #noteSpecialPushSlowest}. Outlined so {@link #noteSpecialPushCold}
   * keeps its 1-stale-entry prefix under the Wave 29X bytecode budget.
   */
  private void noteSpecialPushColdRest(Info i, int postPushRsp, int top, int low) {
    if (postPushRsp > low && top > 0 && specialRsp[top - 1] >= postPushRsp) {
      if (top >= 2 && (top == 2 || specialRsp[top - 3] < postPushRsp)) {
        specialInfo[top - 1] = null;
        int idx = top - 2;
        specialWsp[idx] = wsp;
        specialRsp[idx] = postPushRsp;
        specialInfo[idx] = i;
        specialTop = top - 1;
        return;
      }
      if (top >= 3 && (top == 3 || specialRsp[top - 4] < postPushRsp)) {
        specialInfo[top - 1] = null;
        specialInfo[top - 2] = null;
        int idx = top - 3;
        specialWsp[idx] = wsp;
        specialRsp[idx] = postPushRsp;
        specialInfo[idx] = i;
        specialTop = top - 2;
        return;
      }
    }
    if (low != Integer.MAX_VALUE && postPushRsp <= low && top >= 1 && top <= 3) {
      if (top >= 2) {
        specialInfo[1] = null;
      }
      if (top == 3) {
        specialInfo[2] = null;
      }
      if (i.unwindKind == Info.UNWIND_CATCH) {
        specialWsp[0] = wsp;
        specialRsp[0] = postPushRsp;
        specialInfo[0] = i;
        specialTop = 1;
        lowestCatchRsp = postPushRsp;
        syncCatchHint = 0;
        return;
      }
      specialInfo[0] = null;
      specialTop = 0;
      lowestCatchRsp = Integer.MAX_VALUE;
      return;
    }
    noteSpecialPushSlowest(i, postPushRsp);
  }

  /**
   * Wave 29X slowest leg of {@link #noteSpecialPushSlow}: the exact original
   * record path (wholesale reset, stale trim, empty-stack early return,
   * growth, append, lowest-catch maintenance). Runs only when the {@link
   * #noteSpecialPushCold} 1-stale-entry prefix declines, so its size never
   * taxes the hot path.
   */
  private void noteSpecialPushSlowest(Info i, int postPushRsp) {
    int low = lowestCatchRsp;
    int top = specialTop;
    if (low != Integer.MAX_VALUE && postPushRsp <= low) {
      trimSpecialsFrom(0);
      lowestCatchRsp = Integer.MAX_VALUE;
      low = Integer.MAX_VALUE;
      top = 0;
    } else if (top > 0 && specialRsp[top - 1] >= postPushRsp) {
      top = trimSpecialsForPush(postPushRsp, top);
    }
    specialTop = top;
    if (i.unwindKind != Info.UNWIND_CATCH && low == Integer.MAX_VALUE) {
      return;
    }
    int[] sw = specialWsp;
    if (sw == null || top == sw.length) {
      ensureSpecialCapacity();
      sw = specialWsp;
    }
    sw[top] = wsp;
    specialRsp[top] = postPushRsp;
    specialInfo[top] = i;
    specialTop = top + 1;
    if (i.unwindKind == Info.UNWIND_CATCH && postPushRsp < low) {
      lowestCatchRsp = postPushRsp;
      syncCatchHint = top;
    }
  }

  /**
   * Wave 29P cold leg of {@link #noteSpecialPushSlow}: pop stale side-stack
   * entries at or above {@code postPushRsp} (an equal-depth re-push replaces
   * the dead entry instead of appending a second copy), nulling every popped
   * reference (INV-HEAP-002). Outlined so the common append path stays
   * straight-line and register-hoisted.
   *
   * @return the trimmed top
   */
  private int trimSpecialsForPush(int postPushRsp, int top) {
    int[] sr = specialRsp;
    Info[] si = specialInfo;
    while (top > 0 && sr[top - 1] >= postPushRsp) {
      top--;
      si[top] = null;
    }
    return top;
  }

  /**
   * Wave 29L cold path: allocate or grow the range-unwind side-stack banks.
   * Outlined from {@link #noteSpecialPushSlow} so the record path stays well
   * under HotSpot C2 {@code FreqInlineSize} (325B) and remains C2-inlinable
   * on the {@code exception-catch-unwind} trajectory. Exact-16 bundles are
   * recycled through the per-thread {@link #SPECIAL_POOL}; grown bundles stay
   * fiber-private (as before) and are never pooled.
   */
  private void ensureSpecialCapacity() {
    int[] sw = specialWsp;
    if (sw == null) {
      SpecialBundle pooled = acquireSpecialBundle();
      if (pooled != null) {
        specialWsp = pooled.wsp;
        specialRsp = pooled.rsp;
        specialInfo = pooled.info;
      } else {
        specialWsp = new int[16];
        specialRsp = new int[16];
        specialInfo = new Info[16];
      }
    } else if (specialTop == sw.length) {
      int n = sw.length * 2;
      specialWsp = Arrays.copyOf(sw, n);
      specialRsp = Arrays.copyOf(specialRsp, n);
      specialInfo = Arrays.copyOf(specialInfo, n);
    }
  }

  /**
   * Wave 29L recycle unit for the range-unwind side-stack banks: one
   * exact-16 triple, always fully scrubbed (every {@code Info} slot null)
   * while pooled, so reuse never observes a stale frame (INV-HEAP-002).
   * Bundles are fungible across fibers on the same thread; never a semantic
   * root (pooled bundles are always all-null on the reference lane).
   */
  private static final class SpecialBundle {
    final int[] wsp;
    final int[] rsp;
    final Info[] info;

    SpecialBundle(int[] wsp, int[] rsp, Info[] info) {
      this.wsp = wsp;
      this.rsp = rsp;
      this.info = info;
    }
  }

  /** Wave 29L per-thread cap on pooled exact-16 side-stack bundles. */
  private static final int MAX_POOLED_SPECIAL_BUNDLES = 4;

  /**
   * Wave 29L per-thread pool of exact-16 side-stack bundles. Thread-local
   * (lock-free on the catch-install path), entirely inside {@link Fiber} so
   * no other owner changes: short-lived forked fibers that install a catch
   * reuse the previous fiber's bundle instead of allocating {@code new
   * int[16]} x2 plus {@code new Info[16]} per fiber.
   */
  private static final ThreadLocal<ArrayDeque<SpecialBundle>> SPECIAL_POOL =
      ThreadLocal.withInitial(ArrayDeque::new);

  /** Wave 29L: take a scrubbed exact-16 bundle, or null when the pool is empty. */
  private static SpecialBundle acquireSpecialBundle() {
    return SPECIAL_POOL.get().pollFirst();
  }

  /**
   * Wave 29L: return exact-16 side-stack banks to the per-thread pool at
   * fiber teardown. The caller ({@link #releaseDoneStorage}) runs {@link
   * #clearSpecials} first, so {@code [0..specialTop)} is already nulled; the
   * full defensive scrub below additionally covers every slot above the top
   * (all null by construction: every pop path nulls as it decrements), so
   * the pooled bundle retains zero stale {@link Info} references
   * (INV-HEAP-002). Grown bundles and a full pool keep the previous
   * behavior (cleared banks stay on the dead fiber for GC).
   */
  private void releaseSpecialArraysToPool() {
    int[] sw = specialWsp;
    int[] sr = specialRsp;
    Info[] si = specialInfo;
    if (sw == null || sr == null || si == null) {
      return;
    }
    if (sw.length != 16 || sr.length != 16 || si.length != 16) {
      return;
    }
    ArrayDeque<SpecialBundle> pool = SPECIAL_POOL.get();
    if (pool.size() >= MAX_POOLED_SPECIAL_BUNDLES) {
      return;
    }
    clearRefsGuarded(si);
    pool.offerFirst(new SpecialBundle(sw, sr, si));
    specialWsp = null;
    specialRsp = null;
    specialInfo = null;
  }

  /**
   * Wave 29L guarded reference-bank scrub: nulls exactly the non-null slots,
   * so already-null slots execute no reference write and no G1GC
   * write barrier (card-table dirtying + SATB). Post-state is identical to
   * {@code Arrays.fill(refs, null)} (every slot null), keeping the exact
   * INV-HEAP-002 zero-retention semantics while the common sparse-bank path
   * (a few live result registers out of 256) writes only live slots.
   *
   * <p>Wave 29N: 8-wide non-short-circuiting chunked scan. The hot loop
   * tests 8 slots with a single branch (the {@code |} keeps C2 from
   * splitting the null tests into 8 branches) and only enters the cold
   * {@link #clearChunk8} helper when the chunk holds a live reference, so
   * the steady-state all-null 256-slot scrub is ~32 branch checks with zero
   * reference writes and zero G1GC barriers — and {@code clearRefsGuarded}
   * itself stays well under HotSpot's 325-byte {@code FreqInlineSize}, so
   * C2 inlines the hot loop at every call site.
   */
  private static void clearRefsGuarded(Object[] refs) {
    int i = 0;
    int len = refs.length;
    int limit = len - 7;
    for (; i < limit; i += 8) {
      if ((refs[i] != null)
          | (refs[i + 1] != null)
          | (refs[i + 2] != null)
          | (refs[i + 3] != null)
          | (refs[i + 4] != null)
          | (refs[i + 5] != null)
          | (refs[i + 6] != null)
          | (refs[i + 7] != null)) {
        clearChunk8(refs, i);
      }
    }
    for (; i < len; i++) {
      if (refs[i] != null) {
        refs[i] = null;
      }
    }
  }

  /**
   * Wave 29N: cold half of {@link #clearRefsGuarded} — nulls one 8-slot
   * chunk that the hot loop proved non-all-null. Outlined so the hot loop
   * above stays small enough to inline while the rare non-null chunk still
   * writes only live slots (zero G1GC barriers on already-null slots).
   */
  private static void clearChunk8(Object[] refs, int i) {
    if (refs[i] != null) {
      refs[i] = null;
    }
    if (refs[i + 1] != null) {
      refs[i + 1] = null;
    }
    if (refs[i + 2] != null) {
      refs[i + 2] = null;
    }
    if (refs[i + 3] != null) {
      refs[i + 3] = null;
    }
    if (refs[i + 4] != null) {
      refs[i + 4] = null;
    }
    if (refs[i + 5] != null) {
      refs[i + 5] = null;
    }
    if (refs[i + 6] != null) {
      refs[i + 6] = null;
    }
    if (refs[i + 7] != null) {
      refs[i + 7] = null;
    }
  }

  /**
   * Drop side-stack entries above the current top (popped frames). Runs on
   * the record path and in {@link #unwindRangeFast} (where no push just
   * occurred, so live frames reach {@code rs[rsp - 1]} and the strict
   * {@code >} bound is exact). Also repairs {@link #lowestCatchRsp} when
   * the stack drained past it.
   */
  private void trimSpecials() {
    while (specialTop > 0 && specialRsp[specialTop - 1] > rsp) {
      specialTop--;
      specialInfo[specialTop] = null;
    }
    if (specialTop == 0 || lowestCatchRsp > rsp) {
      lowestCatchRsp = Integer.MAX_VALUE;
    }
  }

  /** Drop side-stack entries down to {@code newTop} (nulling references). */
  private void trimSpecialsFrom(int newTop) {
    while (specialTop > newTop) {
      specialTop--;
      specialInfo[specialTop] = null;
    }
  }

  /** Forget the whole side stack when bank identity changes (spill/restore/reset). */
  private void clearSpecials() {
    if (specialTop > 0) {
      Arrays.fill(specialInfo, 0, specialTop, null);
      specialTop = 0;
    }
    lowestCatchRsp = Integer.MAX_VALUE;
    // W69: rsp-relative tops belong to the old bank and must not validate
    // against the new one (same rsp values could otherwise alias a live
    // catch/update and fake the O(1) verdict).
    topCatchRsp = Integer.MAX_VALUE;
    topUpdateRsp = Integer.MIN_VALUE;
    // Slot-12: the live-update count is per-segment like the gate tops.
    segLiveUpdates = 0;
  }

  /**
   * Wave 33D: O(1) non-loop drop of a stale top side-stack entry (CatchFrame
   * pop paths). When the top entry names {@code expected} but sits above the
   * current top (its frame was just popped, so it can never go live again),
   * null it and pop the top, repairing {@link #lowestCatchRsp} when the
   * stack drained past it. Anything else (empty stack, live entry, foreign
   * top) is a no-op. Zero branches on the hot normal-call path: only the
   * explicit pop/unwind sites above call this.
   */
  void dropTopSpecialIf(Info expected) {
    int top = specialTop - 1;
    if (top >= 0 && specialInfo[top] == expected && specialRsp[top] > rsp) {
      specialInfo[top] = null;
      specialTop = top;
      if (top == 0 || lowestCatchRsp > rsp) {
        lowestCatchRsp = Integer.MAX_VALUE;
      }
      refreshTopCatchAfterPop();
    }
  }

  /**
   * O(1) {@link #topCatchRsp} repair after a side-stack pop. Popping the
   * tracked catch (normal return or raise commit) otherwise leaves the gate
   * stale-high, so every later raise in a rethrow chain declines {@link
   * #tryUnwindZeroUpdateFast} on the slot check and pays the scan + walk
   * despite the next handler sitting directly below. When the new top entry
   * is a slot-live catch it is provably the newest live one (entries above
   * it were just dropped as stale or consumed as non-catches, and every
   * catch push funnels through {@link #pushInfo}), so it becomes the gate.
   *
   * <p>Slot-12 one-deep adoption: when the new top is a slot-live {@link
   * MaskFrame} and the entry directly below it is a slot-live catch (the
   * {@code bracket_} rethrow shape — every catch in the tower has exactly
   * its level mask directly above it after the inner commit), the repair
   * adopts that catch, so the next rethrow still takes the O(1) consume
   * loop (which pops the mask inline with the exact {@link MaskFrame#unwind}
   * effect) instead of the scan + walk. The adoption preserves the {@link
   * #tryUnwindZeroUpdateFast} exactness proof: both entries are slot-live,
   * the adopted catch is the nearest live catch below the top (the only
   * entry between them is the live mask the loop consumes inline), and
   * {@code topUpdateRsp <= adopted} proves no live update sits above it (a
   * stale-high update gate merely parks at empty — the safe decline
   * direction). Anything else (empty stack, stale entry, a live non-mask
   * special on top, or anything but a live catch directly below the mask)
   * parks the gate at empty exactly as before. A mask pushed above the
   * adopted gate nests above it (consumed inline by design); a catch pushed
   * above it replaces the gate unconditionally at {@link #pushInfo} time;
   * any pop re-runs this repair; any doubt in the consume loop itself (a
   * non-adopted live catch, a stale slot, an armed delivery) declines to
   * the exact scan + walk with the stack written back well-formed. The
   * check stays branch-flat with zero new calls so this repair (like the
   * pre-existing legs) keeps its HotSpot C2 inline budget on the pop path.
   */
  private void refreshTopCatchAfterPop() {
    int top = specialTop;
    if (top > 0) {
      int tr = specialRsp[top - 1];
      Info t = specialInfo[top - 1];
      if (t != null && tr > 0 && tr <= rsp && rs[tr - 1] == t) {
        if (t == CatchFrame.frame()
            || t == CatchFrame.compiledFrame()
            || t == CatchFrame.compiledLazyFrame()
            || t == CatchFrame.compiledLazyWideFrame()) {
          topCatchRsp = tr;
          return;
        }
        if (t == MaskFrame.frame() && top > 1) {
          int dr = specialRsp[top - 2];
          Info d = specialInfo[top - 2];
          if (d != null
              && dr > 0
              && dr <= rsp
              && rs[dr - 1] == d
              && (d == CatchFrame.frame()
                  || d == CatchFrame.compiledFrame()
                  || d == CatchFrame.compiledLazyFrame()
                  || d == CatchFrame.compiledLazyWideFrame())
              && topUpdateRsp <= dr) {
            topCatchRsp = dr;
            return;
          }
        }
      }
    }
    topCatchRsp = Integer.MAX_VALUE;
  }

  public long popW() {
    // Read before committing the new depth. A malformed pop must not
    // leave the lane at -1 when the bounds check fails.
    int p = wsp - 1;
    long value = ws[p];
    wsp = p;
    return value;
  }

  public Object popR() {
    int p = rsp - 1;
    Object o = rs[p];
    rs[p] = null;
    rsp = p;
    // WO-NOFIB-FIBER-STACK-FAST: truncateCausalToRsp is a no-op when no
    // causal frame is live (its first instruction returns on
    // activeThunkUpdateDepth == 0), so skip the committedR + rsp computation
    // and the call on that trajectory. The popped slot is still nulled
    // above (INV-HEAP-002), and the truncate runs exactly when it could
    // observe anything.
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
    return o;
  }

  /**
   * W279 fused overrides (see {@link Stack#popRefFrame}): both reference
   * slots nulled (INV-HEAP-002), one causal truncate to the final depth
   * (the trim is monotonic, so the intermediate truncate of the paired
   * sequence is unobservable), and the word twin reuses its unboxed slot
   * without a clearing store.
   */
  @Override
  public Object popRefFrame() {
    int p = rsp - 2;
    Object o = rs[p];
    rs[p] = null;
    rs[p + 1] = null;
    rsp = p;
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
    return o;
  }

  @Override
  public long popWordFrame() {
    // Check both lane indices before consuming either half of the frame.
    int p = rsp - 1;
    int w = wsp - 1;
    long v = ws[w];
    rs[p] = null;
    rsp = p;
    wsp = w;
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
    return v;
  }

  /** The return Info on top of the stack. */
  public Info topInfo() {
    return (Info) rs[rsp - 1];
  }

  /**
   * Number of contiguous {@link ApplyFrame}s on top of the current segment,
   * capped at {@code max}. Each frame accounts one formal (the marker-only
   * void frame included); a ref frame with its argument slot missing, a
   * non-apply frame, a segment link, or the stack bottom stops the walk.
   * Lets multi-argument curried calls drain whatever the stack already holds:
   * exact saturation enters in place, a shorter run folds into one combined
   * PAP instead of one intermediate PAP per frame.
   */
  int contiguousApplyFrameCount(int max) {
    int p = rsp;
    Object[] stackR = rs;
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    Info voidFrame = ApplyFrame.voidFrame();
    int n = 0;
    while (n < max && p > 0) {
      Object top = stackR[p - 1];
      if (top == refFrame) {
        if (p < 2) {
          break;
        }
        p -= 2;
      } else if (top == wordFrame || top == voidFrame) {
        p -= 1;
      } else {
        break;
      }
      n++;
    }
    return n;
  }

  /**
   * True when the top {@code needed} frames on the current segment are
   * {@link ApplyFrame}s, allowing multi-argument curried calls to saturate in
   * place without intermediate PAP allocations or dispatcher bounces.
   */
  boolean canSaturateFromStack(int needed) {
    return contiguousApplyFrameCount(needed) >= needed;
  }

  /** True if the current segment top is a MaskFrame with the given saved mask. */
  boolean topIsMaskFrame(int mask) {
    return rsp > 0 && wsp > 0 && rs[rsp - 1] == MaskFrame.frame() && ws[wsp - 1] == mask;
  }

  /** Resume snap for async packaging: {@link #next}'s effective receiver and live registers. */
  ApStack.FrameSnap resumeSnap() {
    // Async unwind removes segment links; resume at their actual receiver.
    Info receiver = effectiveReceiverInfo(next);
    if (!isMounted()) {
      // W14-2: snapshot path for a queued/parked fiber (e.g. the GC pass
      // capturing a BLOCKED fiber at a safe point). Reconstruct the full
      // 256/257 geometry from the parked slots / overflow banks so the
      // trace observes exactly the live saved extent; the fresh arrays are
      // adopted without a second defensive clone.
      Object[] refs = snapshotRefBank();
      long[] words = snapshotWordBank();
      Object[] refsPlus = new Object[refs.length + 1];
      System.arraycopy(refs, 0, refsPlus, 0, refs.length);
      refsPlus[refs.length] = receiver;
      return ApStack.FrameSnap.adopt(AsyncResume.frame(), words, refsPlus);
    }
    // W3-5a: the snapshot shape stays the full register file (the ApStack
    // replay, ApStackVal, and bound checks pin the 256/257 geometry), but one
    // transient ~2 KiB copy is gone: the live word bank is cloned explicitly
    // once and the fresh +1-receiver ref array is adopted without a second
    // clone (single carrier, no interleaving, so no caller-visible aliasing).
    Object[] refs = new Object[r.length + 1];
    System.arraycopy(r, 0, refs, 0, r.length);
    refs[r.length] = receiver;
    // Wave 29AI: refs never escapes this method, so the adopting construction
    // (documented for exactly this shape) drops the constructor's second
    // clone; the explicit w.clone() keeps the live-bank defensive copy.
    return ApStack.FrameSnap.adopt(AsyncResume.frame(), w.clone(), refs);
  }

  public int stackDepthWords() {
    return committedW + wsp;
  }

  public int stackDepthRefs() {
    return committedR + rsp;
  }

  @Override
  public int depthWords() {
    return stackDepthWords();
  }

  @Override
  public int depthRefs() {
    return stackDepthRefs();
  }

  @Override
  public String summary() {
    return stackSummary();
  }

  /**
   * Sole legal {@link Abi#BLOCK} entry once Goal 0023 migrates producers
   * (W0.7 / WE-1 / RC-2). Legacy sites may still return {@link Abi#BLOCK}
   * directly until that migration.
   *
   * <p>Called by the owning capability while holding the blocker's guard
   * ({@link RtsLock#LOCK} for D2's first implementation). Precondition: fiber
   * is {@link FiberState#RUNNING}; registers, explicit stack, and {@link #next}
   * already hold every live Haskell value (INV-STACK-003), including a
   * {@link ResumePoint} in {@code next} ({@link ReEnter} or compiler
   * {@link Abi#RETURN_POINT}). Binds the cancel token ({@link WaitEdge} object
   * identity, WE-9), transitions {@link #state} to {@link FiberState#BLOCKED},
   * sets {@link #blockedOn} / {@link #waitToken}, and links via
   * {@link Blocker#link}. Returns the token while the guard is still held; the
   * caller releases the guard after return and must not touch Fiber fields
   * until {@link Dispatcher#run} returns {@link Abi#BLOCK}. On success the
   * fiber is dequeued from its run queue (after all validation, so a
   * refused park leaves every queue unchanged); explicit producer
   * dequeues after park observe a no-op.
   *
   * @return cancel token (the {@code edge} object)
   */
  public static Object park(Fiber fiber, Blocker blocker, WaitEdge edge) {
    return parkImpl(fiber, blocker, edge, false);
  }

  /**
   * Wave 29Z lock-held park for hot resource paths ({@link MVar} contended
   * park, {@link TimerService} arm) whose callers already hold {@link
   * RtsLock#LOCK} across re-check → link → BLOCKED. Identical to {@link
   * #park} except the throwTo-replacement prune runs inline instead of
   * re-acquiring the already-held global monitor (one fewer reentrant
   * enter/exit per park on the single-cap ping-pong/timeout paths).
   * Callers must hold {@link RtsLock#LOCK}; all other contracts match
   * {@link #park} exactly.
   */
  static Object parkResourceLocked(Fiber fiber, Blocker blocker, WaitEdge edge) {
    return parkImpl(fiber, blocker, edge, true);
  }

  /*
   * Note [B3 Park Guard Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The park body ({@link #parkImpl}, 272 B pre-slice) runs on every
   * contended hand-off, but its four validation guards (null / resume /
   * waiter-identity / RUNNING) throw only on harness or compiler misuse:
   * the throw construction (including string concatenation) and the extra
   * branches stay outlined in {@link #parkImplGuardsCold} so the hot body
   * (park attribution, unmount, prune-skip, link, BLOCKED publication, the
   * Wave 43 block-skip) keeps its HotSpot C2 inline budget. Pure code
   * motion: same order, same exception types and messages, same guards
   * (INV-RTS-001..004, INV-STACK-001..005). Zero new flags, zero workload
   * identity anywhere on this path (INV-QUAL-006).
   */

  /**
   * Cold outline of {@link #parkImpl}'s throwTo-replacement prune arm (P2
   * conc-unwind remediation): throwTo parks are vanishingly rare next to
   * MVar/STM/timer parks, so the owner/index resolution plus the conditional
   * monitor acquisition live here, keeping the hot {@code parkImpl} entry
   * under HotSpot C2 {@code FreqInlineSize} (325 B). Pure code motion: the
   * lockHeld leg prunes inline under the already-held guard, the other leg
   * under {@link RtsLock#LOCK}, exactly as before.
   */
  private static void parkImplPruneThrowTo(
      Fiber fiber, Blocker blocker, ThrowToBlocker tb, boolean lockHeld) {
    Scheduler owner = tb.owner();
    ThrowToWaitIndex newIndex =
        owner != null
            ? owner.throwToWaitIndex
            : (fiber.scheduler != null ? fiber.scheduler.throwToWaitIndex : null);
    if (lockHeld) {
      Scheduler.pruneReplacedThrowToWait(fiber, blocker, newIndex);
    } else {
      synchronized (RtsLock.LOCK) {
        Scheduler.pruneReplacedThrowToWait(fiber, blocker, newIndex);
      }
    }
  }

  /**
   * Cold validation guards of {@link #parkImpl} (See Note [B3 Park Guard
   * Budget]): null / resume-point / waiter-identity / RUNNING checks, in
   * the exact pre-split order with the exact exception types and messages.
   * Throws only on harness or compiler misuse; the hot park body runs only
   * after every guard passes (INV-RTS-001..004, INV-STACK-001..005).
   */
  private static void parkImplGuardsCold(Fiber fiber, Blocker blocker, WaitEdge edge) {
    if (fiber == null || blocker == null || edge == null) {
      throw new NullPointerException("park(fiber, blocker, edge)");
    }
    if (!Dispatcher.hasResumeNext(fiber.next)) {
      throw new IllegalStateException("park requires ResumePoint in f.next (RC-2 / INV-STACK-003)");
    }
    if (edge.waiter != fiber) {
      throw new IllegalArgumentException("WaitEdge.waiter must be the parking fiber");
    }
    if (fiber.state != FiberState.RUNNING) {
      throw new IllegalStateException("park requires FiberState.RUNNING, got " + fiber.state);
    }
  }

  private static Object parkImpl(Fiber fiber, Blocker blocker, WaitEdge edge, boolean lockHeld) {
    // See Note [B3 Park Guard Budget]: the four validation guards below
    // throw only on misuse; they stay outlined so this hot body keeps its
    // HotSpot C2 inline budget.
    parkImplGuardsCold(fiber, blocker, edge);
    // Post-G/H phase attribution: the park is committed (all guards above passed).
    RtsCounters.bumpPark();
    // W14-2: snapshot the live resumption registers into the parked handoff
    // slots (and detach from capability scratch) BEFORE blocker.link, while
    // still confined to the parking carrier per WE-1. Foreign handoffs then
    // land in the parked slots under RtsLock.LOCK; the parking carrier never
    // touches this fiber again until Dispatcher.run returns Abi.BLOCK (at
    // which point saveAndUnmount is already a no-op). Standalone and
    // already-unmounted fibers are untouched.
    fiber.saveAndUnmount();
    // Decision 1: no wakeCredits. Lost-wakeup is closed by the producer holding
    // RtsLock across re-check → link → BLOCKED (see MVar); a wake that arrives
    // earlier sees RUNNING and is a no-op. Addition A: owner applies only at
    // named drains on the same carrier. WaitEdge identity is the ABA token
    // (waitEpoch deleted, Addition B.4).
    // W4-1 P1: reset the direct-call depth while still RUNNING and holding the
    // guard, before any waking thread can observe the parked fiber. Post-park
    // the carrier must not touch Fiber fields until Dispatcher.run returns
    // Abi.BLOCK, so unwinding direct frames must not call leaveDirect() on a
    // BLOCK status (the depth is already zero here).
    fiber.directDepth = 0;
    fiber.flushNurseryAndDeactivate();
    // Cross-scheduler replacement re-park (Wave 8-1 P2): before overwriting
    // blockedOn, prune any stale throwTo edge for this sender in its previous
    // foreign index and unlink the prior wait through its owning scheduler.
    // ThrowToBlocker.link repeats this idempotently for the throwTo shape;
    // a non-throwTo park ends any prior throwTo wait outright.
    if (blocker instanceof ThrowToBlocker tb) {
      parkImplPruneThrowTo(fiber, blocker, tb, lockHeld);
    } else if (lockHeld) {
      // Wave 29AI: the prune is a proven no-op when no throwTo wait was ever
      // recorded (lastThrowToWaitIndex == null) and no wait is live
      // (blockedOn == null): the last-index leg skips on the null index and
      // the old-blocker leg returns on the null blocker. Skip the call; the
      // idempotent null store below is unchanged.
      if (fiber.lastThrowToWaitIndex != null || fiber.blockedOn != null) {
        Scheduler.pruneReplacedThrowToWait(fiber, blocker, null);
      }
      fiber.lastThrowToWaitIndex = null;
    } else {
      // Wave 29AI: same no-op proof as the lock-held leg, plus skipping one
      // uncontended RtsLock enter/exit per MVar/STM/timer park on the
      // exception-catch-unwind ping-pong trajectories (every async/cancel
      // round parks with no throwTo wait live).
      if (fiber.lastThrowToWaitIndex != null || fiber.blockedOn != null) {
        synchronized (RtsLock.LOCK) {
          Scheduler.pruneReplacedThrowToWait(fiber, blocker, null);
        }
      }
      fiber.lastThrowToWaitIndex = null;
    }
    blocker.link(fiber, edge);
    fiber.blockedOn = blocker;
    fiber.waitToken = edge;
    fiber.state = FiberState.BLOCKED;
    if (fiber.scheduler != null) {
      if (lockHeld && fiber.runQueueCap < 0) {
        // Wave 43 (P2 mvar/thread-ring): the lockHeld park already holds
        // RtsLock.LOCK continuously, and every production run-queue mutation
        // (enqueueLocked / dequeueLocked / takeNext / tryBeginFastDispatch /
        // tryChainNextLocked / commitMigrationLocked) maintains runQueueCap
        // under that same lock — so the off-queue flag read here observes
        // exactly what block() would re-read under its reentrant acquisition,
        // and block() would return without touching anything (its early-out,
        // with no trace line). Skipping the reentrant monitor trip removes one
        // lock round-trip per contended park on the MVar ping-pong / thread
        // ring hand-off. No new memory ordering is introduced or removed: the
        // outer RtsLock section still orders every store above, and a
        // reentrant acquire/release pair on the already-held monitor carries
        // no additional cross-thread edge. FIFO, cancel, and async throwTo
        // paths are untouched (block() is still called whenever the flag
        // admits the fiber may be queued).
      } else {
        fiber.scheduler.block(fiber);
      }
    }
    return edge;
  }

  /**
   * Count this segment and each canonical saved-segment link. A spill installs
   * its {@link Fiber.SavedSegment} and {@link UnderflowFrame} in reference slots
   * zero and one; later frames may be pushed above that pair without changing
   * the link. A saved segment with fewer than two live references is still
   * counted, then naturally ends the walk. Walk links directly without copying
   * or mutating the stack.
   */
  int segmentCount() {
    int n = 1;
    Object[] walkR = rs;
    int walkRsp = rsp;
    while (walkRsp >= 2
        && walkR[1] == UnderflowFrame.frame()
        && walkR[0] instanceof SavedSegment prev
        && prev.rs != null
        && prev.rsp >= 0
        && prev.rsp <= prev.rs.length) {
      n++;
      walkR = prev.rs;
      walkRsp = prev.rsp;
    }
    return n;
  }

  // ------------------------------------------------------------ registers

  /** Read a reference register and clear it. */
  public Object takeR(int i) {
    Object o = r[i];
    r[i] = null;
    return o;
  }

  // --------------------------------------- W14-2 capability-local scratch

  /**
   * True when the call-scratch lanes are bound (standalone private banks,
   * or a scheduled fiber currently mounted on capability scratch). A
   * scheduled fiber that is queued or parked is unmounted: {@code w} /
   * {@code r} are the shared zero-length sentinels.
   */
  boolean isMounted() {
    return w != null && r != null && w.length > 0 && r.length > 0;
  }

  /**
   * Mount this fiber on {@code cap}'s scratch (W14-2; owning carrier at
   * {@link Dispatcher#run} entry). Standalone fibers are already on
   * private banks and skip. Re-mount on the same scratch is a no-op (it
   * must not restore over live registers). Otherwise binds {@code w} /
   * {@code r} to the capability lanes and restores the parked live
   * prefix: the two parked slots unconditionally (behavior-identical:
   * above-extent slots are null by the live-extent invariant, so
   * restoring them reproduces the exact pre-park array state including
   * any owner-applied handoff), plus the overflow banks when present
   * (which also clears the {@code savedR} references for GC).
   */
  void mount(Capability cap) {
    if (!scheduled) {
      return;
    }
    if (w == cap.scratchW && r == cap.scratchR) {
      // Already mounted: the cache links are current (mount is a no-op).
      // w294-e03: guarded link stores + fused poll refresh against the
      // known {@code cap} (was two unconditional volatile stores and a
      // {@link #refreshPollFlags} call that re-read {@code mountedCap}).
      // Verdict-identical: {@code mountedCap} can only name this same cap
      // here (owner-only mount/unmount writes it), a foreign post's
      // {@code markInboxPending} still lands on the same word, and the
      // recompute below reads the same live {@code cap.inboxPending}
      // volatile {@code refreshPollFlags} would read via the mount cache
      // (INV-RTS-001/002/004; the word stays a hint with the drain
      // backstop unchanged).
      if (mountedCap != cap) {
        mountedCap = cap;
      }
      if (cap.mountedFiber != this) {
        cap.mountedFiber = this;
      }
      int p = pollBits(cap.inboxPending);
      if (pollFlags != p) {
        pollFlags = p;
      }
      return;
    }
    w = cap.scratchW;
    r = cap.scratchR;
    if (savedW != null) {
      System.arraycopy(savedW, 0, w, 0, Math.min(savedW.length, w.length));
      savedW = null;
    } else if (w.length > 1) {
      w[0] = parkW0;
      w[1] = parkW1;
    } else if (w.length > 0) {
      w[0] = parkW0;
    }
    if (savedR != null) {
      System.arraycopy(savedR, 0, r, 0, Math.min(savedR.length, r.length));
      savedR = null;
    } else if (r.length > 1) {
      r[0] = parkR0;
      r[1] = parkR1;
    } else if (r.length > 0) {
      r[0] = parkR0;
    }
    // Wave 19 Track 4: cache the mount for the hot inbox/async probes and
    // link the capability back-pointer used by foreign inbox posts.
    // w294-e03: guarded link stores + fused poll refresh against the
    // known {@code cap}, exactly as the already-mounted arm above (the
    // {@code mountedFiber} store is skipped when a stale link already
    // names this fiber; the word recompute is the same live read
    // {@link #refreshPollFlags} performed through the just-stored cache).
    if (mountedCap != cap) {
      mountedCap = cap;
    }
    if (cap.mountedFiber != this) {
      cap.mountedFiber = this;
    }
    int p = pollBits(cap.inboxPending);
    if (pollFlags != p) {
      pollFlags = p;
    }
  }

  /**
   * Cold overflow half of {@link #saveAndUnmount} (Pass 2 of the Note below).
   * Materializes the above-two-lane live-extent banks into {@code savedW} /
   * {@code savedR} (null when the extent fits the two unconditionally mirrored
   * lanes). Same clamps and copy bounds as the inline arms; allocation only,
   * never throws for in-range extents. See Note [W42 ApplyDirect Force Budget].
   *
   * <p>Note [Unmount Guarded Scrub]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The mounted-prefix scrub below is guarded instead of filled: the common
   * unmount carries at most two live reference lanes (often already null),
   * so conditional stores skip the G1GC write barriers and card-table
   * dirtying an unconditional fill would pay on every dispatch turn, with a
   * post-state identical to the fill — every slot in {@code [0, n)} is null
   * and slots at/above {@code n} are untouched. It lives here (not inline)
   * so the warm {@link #saveAndUnmount} keeps its HotSpot C2 inline budget;
   * this helper runs once per unmount either way, so folding the scrub in
   * costs no extra call versus the original fill. {@link #pollBits} legs
   * stay live reads (no shadow masks), and parked-slot mirroring is
   * unchanged (INV-STACK-002, INV-HEAP-002). The reference counterpart
   * is the call site in {@link #saveAndUnmount}.
   */
  private void saveUnmountOverflowBanks(long[] wLane, Object[] rLane, int liveWords, int liveRefs) {
    if (liveWords > 2) {
      long[] full = new long[liveWords];
      System.arraycopy(wLane, 0, full, 0, Math.min(liveWords, wLane.length));
      savedW = full;
    } else {
      savedW = null;
    }
    if (liveRefs > 2) {
      Object[] full = new Object[liveRefs];
      System.arraycopy(rLane, 0, full, 0, Math.min(liveRefs, rLane.length));
      savedR = full;
    } else {
      savedR = null;
    }
    // Guarded prefix scrub (identical post-state to the old fill of
    // [0, min(max(2, liveRefs), len))): the two mirrored lanes are usually
    // already null, so conditional stores skip the G1GC barriers.
    int sr = Math.min(2, rLane.length);
    if (sr > 0) {
      if (rLane[0] != null) {
        rLane[0] = null;
      }
      if (sr > 1 && rLane[1] != null) {
        rLane[1] = null;
      }
    }
    if (liveRefs > 2) {
      int n = Math.min(liveRefs, rLane.length);
      if (n > 2) {
        Arrays.fill(rLane, 2, n, null);
      }
    }
  }

  /**
   * Save the live register prefix into the parked slots and detach from
   * the capability scratch (W14-2). Called by the owning carrier at
   * {@link #park} (before {@link Blocker#link}, while still confined per
   * WE-1) and at every {@link Dispatcher} exit that leaves the fiber
   * runnable-or-dead but undispatched (YIELD to the scheduler; DONE /
   * FAULT / EXIT_REQUEST). Standalone fibers and already-unmounted fibers
   * are untouched (the BLOCK path is therefore a WE-1 no-op: {@code park}
   * already detached). Total: never throws.
   *
   * <p>The two parked slots are snapshotted unconditionally from the
   * mounted lanes (clamped to the mounted length, so a never-mounted
   * fiber saves zeros without faulting); a wider live extent (from the
   * resume descriptor, transparent masks resolved exactly like the
   * checking live-extent rule) additionally allocates the overflow
   * banks. The mounted reference prefix is then nulled so the next fiber
   * on this capability never observes stale references (and the
   * capability scratch keeps no garbage alive).
   *
   * <p>The overflow banks plus the guarded prefix scrub live in {@link
   * #saveUnmountOverflowBanks} (See Note [Unmount Guarded Scrub]): one
   * call per unmount either way, so the warm path keeps its HotSpot C2
   * inline budget with no extra call versus the old fill.
   */
  private Info unmountReceiver() {
    Info n = next;
    if (n == null) {
      return null;
    }
    try {
      Info recv = liveExtentReceiver(n);
      return recv != null ? recv : n;
    } catch (RuntimeException _) {
      return null;
    }
  }

  void saveAndUnmount() {
    if (!scheduled) {
      return;
    }
    long[] wLane = w;
    Object[] rLane = r;
    if (wLane == UNMOUNTED_W && rLane == UNMOUNTED_R) {
      return;
    }
    if (wLane == null || rLane == null) {
      w = UNMOUNTED_W;
      r = UNMOUNTED_R;
      return;
    }
    Info recv = unmountReceiver();
    int liveWords = recv == null ? 0 : Math.max(0, Math.min(recv.wordArgs, REG_CAPACITY));
    int liveRefs = recv == null ? 0 : Math.max(0, Math.min(recv.refArgs, REG_CAPACITY));
    int sw = Math.min(2, wLane.length);
    int sr = Math.min(2, rLane.length);
    // Mirror the first two lanes unconditionally: at/above-extent slots
    // are null by the live-extent invariant, so this reproduces the exact
    // pre-park state (including owner handoffs and DONE results) rather
    // than dropping or inventing values.
    if (sw > 0) {
      parkW0 = wLane[0];
      if (sw > 1) {
        parkW1 = wLane[1];
      }
    }
    if (sr > 0) {
      parkR0 = rLane[0];
      if (sr > 1) {
        parkR1 = rLane[1];
      }
    }
    // Overflow banks plus the guarded prefix scrub live out of line.
    // See Note [Unmount Guarded Scrub]. The allocation, arraycopy, and
    // scrub on every dispatch turn would push this warm method over the
    // HotSpot C2 FreqInlineSize budget (Pass 2 of the W42 ApplyDirect
    // Force Budget note).
    saveUnmountOverflowBanks(wLane, rLane, liveWords, liveRefs);
    w = UNMOUNTED_W;
    r = UNMOUNTED_R;
    // Wave 19 Track 4: clear the mount cache (and the capability
    // back-pointer when it still names this fiber) so hot probes fall back
    // to the scheduler walk; unmounted fibers are never dispatched, so the
    // refreshed word only matters at the next mount.
    Capability was = mountedCap;
    mountedCap = null;
    if (was != null && was.mountedFiber == this) {
      was.mountedFiber = null;
    }
    // Slot 7D: skip the unmounted scheduler walk when the fiber is clean
    // (empty poll word plus no delivering, limit, skip, or debug-step leg
    // and no queued async): the recompute could only add the inbox bit, and
    // the word is only a hint — every safe point drains the queue
    // structurally through drainInbox (which polls regardless of the word),
    // the periodic 1024-tick drain backstop bounds a stale-false inbox bit
    // exactly like any foreign post after unmount (INV-RTS-004), and the
    // next mount refreshes from the mounted capability with no walk. Any
    // set leg (or a stale word) still takes the exact refresh below.
    if (pollFlags == 0
        && !deliveringAsync
        && !allocLimitEnabled
        && !skipAsyncPoll
        && !debugStepping
        && deferredAsync == null
        && (pending == null || pending.isEmpty())
        && maskedSlot == null) {
      return;
    }
    refreshPollFlags();
  }

  /**
   * Wave 29P v2: record a foreign inbox post in {@link #pollFlags} with zero
   * RMWs and zero {@code caps.get(id)} walks (called by {@link
   * Capability.PendingInbox#raised} through the mounted back-pointer, after
   * it already volatile-stored {@code inboxPending = true}).
   *
   * <p>Fast shared-read bailout: when {@link #POLL_INBOX_BIT} is already
   * visible, the post is already published — one volatile read, zero stores,
   * zero RMWs, zero cache-line bouncing across capability cores. Otherwise
   * recompute the word with the inbox bit set (same legs as {@link
   * #refreshPollFlags}, minus the capability walk: the caller just published
   * {@code inboxPending = true}) and publish it with a plain volatile store.
   *
   * <p>INV-RTS-004: the word stays a hint, never ground truth. The
   * authoritative post signal is the {@code inboxPending} volatile plus the
   * queue itself (both ordered by the caller's release store before this
   * call); the owner drains through {@link Capability#drainInbox} and
   * re-syncs via {@link #refreshPollFlags}, and a stale-false word is
   * bounded by the retained 1024-tick periodic fresh-drain backstop.
   */
  void markInboxPending() {
    // W283-s5b fast bailout: when the inbox bit is already visible the post
    // is already published, so one shared volatile read suffices -- no
    // pollBits recompute (no hasQueuedAsync deque probe, no leg branches)
    // and no MESI exclusive write on the steady-state burst path. Other
    // legs changed since the bit was set are folded by the owner's next
    // refreshPollFlags; the word stays a hint (see above), never ground
    // truth, so deferring them here changes no delivery verdict
    // (INV-RTS-002/004). Otherwise publish the full recompute directly
    // (no mountedCap / scheduler.caps.get(id) walk).
    // w294-e03: one volatile read serves the bailout and the guarded
    // store (was two reads on every transition post -- the first post
    // after a drain, i.e. every ping-pong hop's wake mark). Verdict-
    // identical under the same race the two-read shape already allowed:
    // a concurrent publisher landing between the read and the store is
    // overwritten by the same recompute either way, and the owner's next
    // refresh re-syncs authoritatively (INV-RTS-002/004).
    int seen = pollFlags;
    if ((seen & POLL_INBOX_BIT) != 0) {
      return;
    }
    int p = pollBits(true);
    if (seen != p) {
      pollFlags = p;
    }
  }

  /**
   * Wave 19 Track 4: recompute {@link #pollFlags} from current state and
   * publish it (volatile store). Owner-only: foreign inbox posts set the
   * inbox bit through {@link #markInboxPending}, never through this
   * recompute. Reads the mounted capability when available (one volatile
   * load) instead of the scheduler walk; every other leg is owner-local or
   * lock-guarded. Wave 29P v2: the store is skipped when the word is
   * unchanged, so steady-state refreshes cost one shared volatile read with
   * no MESI exclusive write.
   *
   * @return the refreshed summary word
   */
  public int refreshPollFlags() {
    Capability cap = mountedCap;
    int p = cap != null ? pollBits(cap.inboxPending) : pollBits(unmountedInboxPending());
    if (pollFlags != p) {
      pollFlags = p;
    }
    return p;
  }

  /**
   * Wave 29Z bit core of {@link #refreshPollFlags}, outlined so the refresh
   * entry stays tiny and leaf-inlinable. Reads the same legs in the same
   * order (inbox, delivering, limit, skip, queued) plus the P7-3 debug
   * leg: {@link #debugStepping} folds in {@link #POLL_DEBUG_BIT}, so every
   * recompute (refresh and foreign inbox post alike) preserves stepping
   * instead of wiping it, and no thread ever needs a raw racy
   * {@code pollFlags |=} to mark it.
   */
  private int pollBits(boolean inbox) {
    int p = inbox ? POLL_INBOX_BIT : 0;
    if (deliveringAsync) {
      p |= POLL_DELIVERING_BIT;
    }
    if (allocLimitEnabled) {
      p |= POLL_LIMIT_BIT;
    }
    if (skipAsyncPoll) {
      p |= POLL_SKIP_BIT;
    }
    if (hasQueuedAsync()) {
      p |= POLL_QUEUED_BIT;
    }
    if (debugStepping) {
      p |= POLL_DEBUG_BIT;
    }
    return p;
  }

  /**
   * Wave 29Z queued leg of {@link #refreshPollFlags}, outlined for size.
   *
   * <p>Wave 29AD: {@link #drainPendingAsync} nulls {@link #pending} as soon
   * as it drains empty, so {@code this.pending != null} short-circuits
   * without touching an empty deque while staying compatible with
   * white-box reflection probes. {@link #pollAsync} deliberately keeps an
   * emptied deque allocated until {@link #releaseDoneStorage} scrubs it.
   */
  private boolean hasQueuedAsync() {
    // Cheap plain-field legs first: a set deferred/slot verdict avoids the
    // pending-deque virtual call on the delivery path. The legs stay live
    // reads (no shadow masks), so masking, delivery, and TSO-wake
    // semantics are unchanged (INV-RTS-001..004).
    if (deferredAsync != null || maskedSlot != null) {
      return true;
    }
    ArrayDeque<AsyncReq> q = pending;
    return q != null && !q.isEmpty();
  }

  /**
   * Wave 29Z cold leg of {@link #refreshPollFlags}: the scheduler walk for
   * unmounted fibers. Outlined so the hot path ({@code mountedCap != null})
   * stays tiny and leaf-inlinable.
   *
   * <p>Wave 29Z audit: {@code deliveringAsync}, {@code allocLimitEnabled},
   * and {@code skipAsyncPoll} are all written by external RTS classes (P7-3:
   * {@code debugStepping} is the deliberate exception — debugger-owned and
   * Fiber-local, and itself the authority folded by {@link #pollBits})
   * ({@code AsyncUnwind}, {@code CatchFrame}, {@code Scheduler}, {@code
   * Dispatcher}, {@code MallocOps}, {@code StmCatchOps}, ...), so none is
   * folded into a Fiber-local mask (a shadow copy would go stale).
   */
  private boolean unmountedInboxPending() {
    Scheduler s = scheduler;
    if (s == null) {
      return false;
    }
    int id = capId;
    return id >= 0 && id < s.caps.size() && s.caps.get(id).inboxPending;
  }

  /**
   * Foreign/owner handoff write of reference slot 0 (W14-2, WE-2 under
   * {@link RtsLock#LOCK}): writes the mounted array lane when bound, or
   * the parked slot (plus the overflow mirror, when present) when the
   * target is queued or parked. Replaces every direct {@code target.r[0]
   * = v} on a fiber the writer does not own.
   */
  public void writeHandoffRef0(Object v) {
    writeHandoffRef(0, v);
  }

  /**
   * Foreign/owner handoff write of word slot 0 (W14-2, WE-2 under {@link
   * RtsLock#LOCK}): writes the mounted array lane when bound, or the
   * parked slot (plus the overflow mirror, when present) when the target
   * is queued or parked. Replaces every direct {@code target.w[0] = v} on
   * a fiber the writer does not own.
   */
  public void writeHandoffWord0(long v) {
    writeHandoffWord(0, v);
  }

  /**
   * Wave 29AE fused slots-0/1 handoff write: the MVar hand-off protocol
   * always stages exactly slots 0 and 1 together (payload + null, or null
   * + null), so one fused call pays one mount check and two plain stores
   * instead of two full {@link #writeHandoffRef} trips (two bound checks,
   * two mount checks, two branch ladders). Slots 0/1 never touch the
   * overflow bank — mounted writes hit {@code r[0..1]}, parked writes hit
   * the {@code parkR0}/{@code parkR1} fields plus the overflow mirror when
   * present — so the fused write is structurally allocation-free on every
   * hand-off, with identical post-state to the sequential pair (either
   * order). Slots stay within the parked extent by construction.
   */
  public void writeHandoffRefs01(Object v0, Object v1) {
    if (isMounted()) {
      r[0] = v0;
      r[1] = v1;
      return;
    }
    parkR0 = v0;
    parkR1 = v1;
    if (savedR != null) {
      if (savedR.length > 0) {
        savedR[0] = v0;
      }
      if (savedR.length > 1) {
        savedR[1] = v1;
      }
    }
  }

  /**
   * Slot-indexed reference handoff write (W14-2; see {@link #writeHandoffRef0}).
   *
   * <p>W14-4: staging a slot at/above 2 on a fiber whose overflow bank is
   * absent (a fresh scheduled fiber that never mounted, e.g. a test
   * staging a multi-argument entry before the first dispatch) allocates
   * the bank instead of throwing. The grown bank is seeded from the
   * parked slots, so earlier slot-0/1 stages survive regardless of
   * staging order, and the mount restores the full staged prefix. A
   * present-but-short bank still refuses (genuine parked-extent
   * violation); slots at/above {@link #REG_CAPACITY} are rejected.
   */
  public void writeHandoffRef(int slot, Object v) {
    if (slot < 0 || slot >= REG_CAPACITY) {
      throw handoffArgSlow(slot);
    }
    if (isMounted()) {
      r[slot] = v;
      return;
    }
    if (slot == 0) {
      parkR0 = v;
    } else if (slot == 1) {
      parkR1 = v;
    } else if (savedR != null && slot < savedR.length) {
      savedR[slot] = v;
      return;
    } else if (savedR == null) {
      savedR = grownRefBank(slot);
      savedR[slot] = v;
      return;
    } else {
      throw handoffStateSlow(slot);
    }
    if (savedR != null && slot < savedR.length) {
      savedR[slot] = v;
    }
  }

  /**
   * Slot-indexed word handoff write (W14-2; see {@link #writeHandoffWord0}).
   * W14-4 fresh-fiber overflow allocation: see {@link #writeHandoffRef}.
   */
  public void writeHandoffWord(int slot, long v) {
    if (slot < 0 || slot >= REG_CAPACITY) {
      throw handoffArgSlow(slot);
    }
    if (isMounted()) {
      w[slot] = v;
      return;
    }
    if (slot == 0) {
      parkW0 = v;
    } else if (slot == 1) {
      parkW1 = v;
    } else if (savedW != null && slot < savedW.length) {
      savedW[slot] = v;
      return;
    } else if (savedW == null) {
      savedW = grownWordBank(slot);
      savedW[slot] = v;
      return;
    } else {
      throw handoffStateSlow(slot);
    }
    if (savedW != null && slot < savedW.length) {
      savedW[slot] = v;
    }
  }

  /**
   * Allocate the overflow bank for fresh-fiber staging (W14-4; caller
   * holds no lock beyond what the handoff writer holds). The bank covers
   * {@code [0, slot]}, seeded from the parked slots so slot-0/1 stages
   * made before or after survive; any pre-existing bank content is
   * overlaid (slot-0/1 owner writes always mirror into the bank, so the
   * overlay cannot go stale).
   */
  private Object[] grownRefBank(int slot) {
    Object[] grown = new Object[slot + 1];
    if (savedR != null) {
      System.arraycopy(savedR, 0, grown, 0, Math.min(savedR.length, grown.length));
    }
    grown[0] = parkR0;
    if (grown.length > 1) {
      grown[1] = parkR1;
    }
    return grown;
  }

  /** Word-lane counterpart of {@link #grownRefBank}. */
  private long[] grownWordBank(int slot) {
    long[] grown = new long[slot + 1];
    if (savedW != null) {
      System.arraycopy(savedW, 0, grown, 0, Math.min(savedW.length, grown.length));
    }
    grown[0] = parkW0;
    if (grown.length > 1) {
      grown[1] = parkW1;
    }
    return grown;
  }

  /**
   * Parked reference read (W14-2): the mounted array lane when bound, or
   * the parked slots / overflow banks when queued or parked. For handoff
   * readers (e.g. the MVar putter payload in slot 1) that must observe a
   * parked fiber's staged value without touching capability scratch.
   */
  public Object readHandoffRef(int slot) {
    if (slot < 0) {
      throw handoffArgSlow(slot);
    }
    if (isMounted()) {
      return r[slot];
    }
    if (slot == 0) {
      return parkR0;
    }
    if (slot == 1) {
      return parkR1;
    }
    if (savedR != null && slot < savedR.length) {
      return savedR[slot];
    }
    throw handoffStateSlow(slot);
  }

  /** Parked reference read of slot 0 (W14-4 convenience; see {@link #readHandoffRef}). */
  public Object readHandoffRef0() {
    return readHandoffRef(0);
  }

  /**
   * Parked word read (W14-4): the mounted array lane when bound, or the
   * parked slots / overflow banks when queued or parked. Word-lane
   * counterpart of {@link #readHandoffRef}; lets whitebox checks inspect
   * a yielded or finished scheduled fiber's staged value without
   * touching capability scratch.
   */
  public long readHandoffWord(int slot) {
    if (slot < 0 || slot >= REG_CAPACITY) {
      throw handoffArgSlow(slot);
    }
    if (isMounted()) {
      return w[slot];
    }
    if (slot == 0) {
      return parkW0;
    }
    if (slot == 1) {
      return parkW1;
    }
    if (savedW != null && slot < savedW.length) {
      return savedW[slot];
    }
    throw handoffStateSlow(slot);
  }

  /** Parked word read of slot 0 (W14-4 convenience; see {@link #readHandoffWord}). */
  public long readHandoffWord0() {
    return readHandoffWord(0);
  }

  /**
   * Full-capacity reference bank copy for the GC snapshot (W14-2): the
   * mounted lane clone when bound, or a 256-slot reconstruction from the
   * parked slots / overflow banks when queued or parked. Keeps the frozen
   * {@code rRegs} lane geometry (and every handoff-slot bound check)
   * identical for both states.
   */
  Object[] snapshotRefBank() {
    if (isMounted()) {
      return r.clone();
    }
    Object[] bank = new Object[REG_CAPACITY];
    if (savedR != null) {
      System.arraycopy(savedR, 0, bank, 0, Math.min(savedR.length, bank.length));
    } else {
      if (bank.length > 0) {
        bank[0] = parkR0;
        if (bank.length > 1) {
          bank[1] = parkR1;
        }
      }
    }
    return bank;
  }

  /**
   * Full-capacity word bank copy for the GC snapshot (W14-2): the mounted
   * lane clone when bound, or a 256-slot reconstruction from the parked
   * slots / overflow banks when queued or parked.
   */
  long[] snapshotWordBank() {
    if (isMounted()) {
      return w.clone();
    }
    long[] bank = new long[REG_CAPACITY];
    if (savedW != null) {
      System.arraycopy(savedW, 0, bank, 0, Math.min(savedW.length, bank.length));
    } else {
      if (bank.length > 0) {
        bank[0] = parkW0;
        if (bank.length > 1) {
          bank[1] = parkW1;
        }
      }
    }
    return bank;
  }

  // -------------------------------------------------------------- faults

  /** Record a fault that is not a stack-limit fault and return FAULT. */
  public int fault(String message) {
    fault = message;
    // A plain fault recording supersedes any earlier typed heap-overflow
    // mark: fault text alone never (re)arms the exit-251 mapping.
    heapOverflowFault = false;
    return Abi.FAULT;
  }

  /**
   * Record a heap-overflow fault and return FAULT. Package-private typed
   * lane: only the scheduler fault arms call this, on a typed
   * {@code HeapOverflowExit} caught from dispatch, so the exit-251
   * evidence is the exception type at the catch site — never the fault
   * message text, which any producer could spoof.
   */
  int faultHeapOverflow(String message) {
    fault = message;
    heapOverflowFault = true;
    return Abi.FAULT;
  }

  /** Typed heap-overflow evidence for the recorded fault (see {@link #faultHeapOverflow}). */
  boolean heapOverflowFault() {
    return heapOverflowFault;
  }

  /*
   * Note [W164 Catch-Unwind Fast-Path Envelope]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * P2 remediation envelope for ``exception-catch-unwind:async`` and
   * ``stm-contended-bank`` on the ``catch#`` / ``catchRetry#`` /
   * ``throwTo`` / ``StmTxn`` unwinding and ``Mask`` / catch-frame
   * push-pop paths (this file plus ``StmTxn.java`` and ``MVar.java``).
   * The audited steady-state shape, pinned by
   * {@code W164CatchUnwindFastPathCheck} and
   * {@code test_rts_w164_catch_unwind_perf_triad.py} (See Note [W164
   * Catch-Unwind Fast-Path Envelope] in W164CatchUnwindFastPathCheck):
   * zero steady-state allocation on the uncontended ``Mask`` push/pop,
   * ``MVar`` put/take, and 2-``TVar`` ``StmTxn`` commit; a nested
   * ``catch#``+``mask#`` tower unwinds through the O(1) zero-update
   * direct path (``unwindZeroUpdateFast``), never the scan+walk
   * fallback; every hot method sits under the C2 ``FreqInlineSize``
   * (325 B) budget except the three deliberate outlines (``takeSlow``
   * anti-inline, unbudgeted ``unwindRangeFastWalk``, prefix-preserving
   * ``tryUnwindZeroUpdateFast``); first-touch banks/episodes/roots ride
   * the existing per-thread and per-capability pools. The remaining P2
   * gap is scheduler/dispatcher/lock/thread-handoff machinery outside
   * these files plus inherent per-round work — no avoidable allocation
   * or linear frame walk remains on the owned catch/unwind fast path
   * (INV-STACK-001..005, INV-RTS-001..004 intact; zero benchmark
   * special-casing per INV-TEST-004).
   */

  /**
   * Arm a synchronous unwind. Does not throw; always returns {@link
   * Abi#RAISE} with {@link #raised} set (the dispatcher loop performs the
   * handler install).
   *
   * <p>W17-4: when the stack is a single flat segment with no prompts ever
   * pushed and a {@code Catch} handler is reachable, the raise first runs
   * the range-unwind pre-pass inline ({@link #unwindRangeFast}), jumping
   * directly between unwind-special frames above the handler and leaving
   * the handler frame on top for the dispatcher loop. The per-frame
   * effects are identical to the frame-by-frame loop (every visited
   * special runs its real {@link Code#unwind}; skipped frames are exactly
   * the default pop-and-raise ones), only the per-frame dispatch overhead
   * is gone. Handler-less trajectories (and any ineligible or ambiguous
   * state) skip the pre-pass entirely, so the arm-then-drive contract —
   * stack untouched except by the pre-pass above the handler, {@link
   * #raised} intact — holds exactly as before.
   */
  public int raise(HsException ex) {
    // Wave 29I: refreshPollFlags recomputes only deliveringAsync (plus
    // legs this method never touches), so the synchronous raise#/raiseIO#
    // path — deliveringAsync already false — skips the volatile load and
    // the volatile store. Every deliveringAsync=true write site pairs
    // with its own refresh (or runs before a raise that now refreshes),
    // so the word cannot be stale when !wasDelivering.
    boolean wasDelivering = deliveringAsync;
    deliveringAsync = false;
    raised = ex;
    // Slice 4: snapshot the raise site before the unwind starts, behind
    // the profiling/-xc gate (one volatile gate read, zero allocation
    // when OFF; see CostCentreStack.stampRaiseSite).
    CostCentreStack.stampRaiseSite(this, ex);
    if (wasDelivering) {
      // Wave 19 Track 4: the delivering leg of the poll word changes here.
      refreshPollFlags();
    }
    return unwindRangeFast();
  }

  /**
   * Wave 29A fused {@code raise#}/{@code raiseIO#} entry: raises a {@code
   * USER}-tagged wrapper around {@code payload}, reusing the fiber-private
   * {@link #cachedUserException} when it already wraps the identical payload
   * object ({@code ==}, not {@code equals}: the {@code bracket_} rethrow
   * path re-raises the same closure, and a fresh wrapper per frame is pure
   * waste). A new payload object allocates one fresh wrapper and becomes
   * the cached one. The cell is scrubbed in {@link #releaseDoneStorage}, so
   * reuse never crosses fiber termination (INV-HEAP-002).
   */
  public int raiseUser(Object payload) {
    return raise(wrapUserException(payload));
  }

  /**
   * Wave 29Z target-side {@code USER} wrapper reuse without raising: returns
   * the fiber-private cached wrapper when it already wraps the identical
   * payload object ({@code ==}), else allocates one fresh wrapper and caches
   * it. Lets the same-scheduler {@code throwTo}/{@code killThread#} path
   * reuse the target's wrapper for a repeated payload (the {@code async}
   * round rethrows one {@code UserInterrupt} closure per iteration) instead
   * of allocating a fresh {@code HsException} per delivery. Wrapper identity
   * is unobservable (handlers receive {@link HsException#payload()}, never
   * the wrapper); the cell is scrubbed at termination (INV-HEAP-002).
   */
  HsException wrapUserException(Object payload) {
    HsException c = cachedUserException;
    if (c == null || c.payload() != payload) {
      c = new HsException(HsException.USER, payload);
      cachedUserException = c;
    }
    return c;
  }

  /**
   * Clear the fiber-private {@link #cachedUserException} reuse cell at GC /
   * reachability snapshot boundaries so a live long-running fiber never
   * retains a dead caught exception payload on the JVM heap (INV-HEAP-001/002).
   */
  public void clearCachedUserException() {
    cachedUserException = null;
  }

  /** Package-private test hook for {@code Wave29AExceptionAndPapFastPathCheck}. */
  HsException peekCachedUserExceptionForTest() {
    return cachedUserException;
  }

  /**
   * W17-4 synchronous range pre-unwind to the nearest {@code Catch}
   * handler, in {@code O(unwind-special frames)}.
   *
   * <p>Uses the {@link #pushInfo} side stack to jump {@code (wsp, rsp)}
   * from one special frame ({@code Update}/{@code Mask}/{@code
   * Atomically}/{@code Prompt}/STM/segment-link/stop frames, see {@link
   * #isUnwindSpecial}) directly to the next, bulk-clearing the skipped
   * default-unwind {@code Case}/{@code Apply} slots with one {@link
   * #clearRefs} range, and stops with the {@code Catch} handler frame on
   * top — the dispatcher loop then performs the handler install itself.
   * Every special frame above the handler still runs its exact {@link
   * Code#unwind} override in bottom-to-top order — blackhole updates (ADR
   * 0013 L3/L4), mask restores, STM abort/retry, prompt transparency, and
   * segment restores are preserved verbatim — so the observable behavior
   * matches the frame-by-frame dispatcher unwind loop step for step.
   *
   * <p>Always returns {@link Abi#RAISE} with {@link #raised} intact (a
   * non-RAISE status from a visited custom unwind, e.g. an STM park, is
   * the only exception, exactly as the slow loop would produce it).
   * Handler-less stacks — and, conservatively, checking mode, armed async
   * delivery, ever-pushed prompts (CoW/shared-prefix risk), segmented
   * stacks, or any side-stack entry failing its slot-identity check —
   * bail with the stack left well-formed for the dispatcher loop.
   */
  private int unwindRangeFast() {
    // Wave 29T: the raise hot prefix. Guards, one stale-top trim, the
    // handler-presence check (fast top identity plus a top-down fallback —
    // the nearest CatchFrame in nested bracket_/catch sits at the top or
    // one below a MaskFrame), and the handler-on-top immediate return all
    // live here; the general below-top walk is the unbudgeted {@link
    // #unwindRangeFastWalk} (reached only when frames sit above the
    // handler). Split this way the prefix stays <= 260B, under HotSpot C2
    // FreqInlineSize (325B), so C2 inlines it into Fiber.raise, while the
    // walk keeps every fast-path optimization (register hoists, immediate
    // catch stop with no wasted re-resolve iteration, zero-call inline
    // MaskFrame pops, outlined slow specials). Causal truncation is
    // deferred to the walk tail (pops only lower the depth, so one
    // truncate to the final depth is exact) and to the slow helper (which
    // truncates before invoking the real unwind).
    if (checking || deliveringAsync) {
      return Abi.RAISE;
    }
    // B2: cheapest guards first. The prompt switchpoint probe runs after the
    // two pure field guards, so segmented and handler-less raises skip its
    // call; the bound verdict is precomputed without writing, so the repair
    // still fires under exactly the old conditions (a prompts-armed return
    // leaves the field untouched, bit-identical to the old order).
    if (!isTopSegmentOnly()) {
      return Abi.RAISE;
    }
    boolean boundOk = lowestCatchRsp <= rsp;
    if (!RtsSwitchPoints.isNoPrompts()) {
      return Abi.RAISE;
    }
    if (!boundOk) {
      // Every recorded catch was popped (hasCatchEntry fails fast the same
      // way): leave the stack fully untouched for the frame-by-frame loop,
      // repairing only the drained bound exactly as trimSpecials would.
      lowestCatchRsp = Integer.MAX_VALUE;
      return Abi.RAISE;
    }
    int[] sRsp = specialRsp;
    Info[] sInfo = specialInfo;
    Object[] refs = rs;
    Info catchDirect = CatchFrame.frame();
    Info catchCompiled = CatchFrame.compiledFrame();
    int curRsp = rsp;
    int top = specialTop;
    while (top > 0 && sRsp[top - 1] > curRsp) {
      top--;
      sInfo[top] = null;
    }
    specialTop = top;
    if (top == 0) {
      lowestCatchRsp = Integer.MAX_VALUE;
      return Abi.RAISE;
    }
    // W69: O(1)-decision direct unwind (unbudgeted outline, so the prefix
    // stays under budget): when the tracked nearest catch is live and no
    // live ThunkUpdate sits above it, consume straight to the handler with
    // only inline MaskFrame restores plus default-frame bulk skips. Declines
    // (MIN_VALUE) with the stack untouched on any doubt; the exact scan +
    // walk below then run unchanged.
    int direct = tryUnwindZeroUpdateFast();
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    // The low > rsp case already returned above, so a missing handler here
    // needs no bound repair: the trimmed top above is already written back.
    int idx = top - 1;
    Info topInfo = sInfo[idx];
    // Wave 29AA: hint folded into the outlined scan (same verdict, prefix
    // stays under budget). A hint hit proves the scan would find that very
    // entry (same array, pure existence check), skipping the O(top) scan on
    // nested re-raises; a miss runs the exact scan.
    if (!unwindRangeFastScanCatch(sInfo, top, topInfo, syncCatchHint, catchDirect, catchCompiled)) {
      // Handler-less trajectory: leave the stack fully untouched for the
      // frame-by-frame loop (manual unwind drivers observe the armed
      // state exactly as before).
      return Abi.RAISE;
    }
    // The writer invariant (every recorded postPushRsp >= 1) plus the
    // equality below makes the slot load safe: it runs only when the top
    // entry names a catch exactly at the current depth. The walk
    // re-validates the full geometry (including the word lane) on any
    // fall-through, and a word-skewed on-top catch returns here or bails
    // there with the stack equally untouched.
    if ((topInfo == catchDirect || topInfo == catchCompiled
            || topInfo == CatchFrame.compiledLazyFrame()
            || topInfo == CatchFrame.compiledLazyWideFrame())
        && sRsp[idx] == curRsp
        && refs[sRsp[idx] - 1] == topInfo) {
      // The handler is on top: stop and let the dispatcher loop install
      // it (arm-then-drive contract preserved). Anything else falls
      // through to the walk, which drops stale entries or bulk-skips to
      // the live handler and stops immediately (no wasted re-resolve
      // iteration).
      return Abi.RAISE;
    }
    return unwindRangeFastWalk();
  }

  /**
   * W69 kill-switch for {@link #tryUnwindZeroUpdateFast} (paired before/after
   * microbenchmarks only): when set via {@link #setZeroUpdateFastDisabled},
   * the probe always declines and every raise takes the exact pre-W69 scan +
   * walk. Precedent: {@code StmTxn.setRetainLogForInspection}.
   */
  private static volatile boolean zeroUpdateFastDisabled = false;

  /** Test/benchmark hook for {@link #zeroUpdateFastDisabled} (same package). */
  static void setZeroUpdateFastDisabled(boolean disabled) {
    zeroUpdateFastDisabled = disabled;
  }

  /**
   * W69 O(1)-decision direct unwind to the nearest {@code CatchFrame} when
   * zero live {@code ThunkUpdate} frames sit above it. Unbudgeted outline
   * (called from {@link #unwindRangeFast}, so the prefix stays under
   * HotSpot C2 {@code FreqInlineSize}).
   *
   * <p>Decision ({@code O(1)}: four field loads, two slot loads, no scan):
   * {@link #topCatchRsp} names the newest catch push and {@link
   * #topUpdateRsp} dominates every live update's depth (both maintained in
   * {@link #pushInfo}, where every catch/update install funnels — the same
   * funnel the side stack itself trusts). The verdict is proven, not
   * heuristic:
   * <ul>
   *   <li>Nearest: every catch push sets {@code topCatchRsp} to its own
   *   post-push {@code rsp}, so any live catch above the tracked one would
   *   have moved the field higher. Slot-identity validation ({@code
   *   rs[tc-1]} still holds a {@code UNWIND_CATCH} frame) proves the tracked
   *   catch itself is live; stale-high values fail it and decline.</li>
   *   <li>Zero updates: a live update above the catch was pushed after the
   *   catch (higher on the stack, hence a strictly greater post-push {@code
   *   rsp}), and its push set {@code topUpdateRsp} to at least that depth
   *   (later pushes only move the field to strictly greater depths while
   *   the update lives, since pushes grow the stack; stale-low is
   *   impossible). So {@code topUpdateRsp <= topCatchRsp} proves no live
   *   update sits above the catch, and {@code ThunkUpdate} blackhole-revert
   *   effects are vacuously exact (INV-STACK-002).</li>
   * </ul>
   *
   * <p>Consume loop: bulk-skip default frames into the next special (one
   * {@link #clearRefs} range, exactly like {@link #unwindRangeFastWalk}),
   * pop live {@code MaskFrame}s inline (the exact {@link MaskFrame#unwind}
   * effect on locals, INV-HEAP-002 nulling included, so {@code MaskState}
   * restoration stays 100% exact per INV-RTS-002), drop slot-stale entries,
   * and stop with the handler on top for the dispatcher loop. Any live
   * non-mask, non-catch special (including any live update, which the
   * verdict above rules out), any geometry doubt, an armed async delivery,
   * or a catch entry that is not the tracked one writes back the
   * well-formed partial state and declines ({@link Integer#MIN_VALUE}) so
   * the exact scan + walk run instead. The shared tail (one write-back, one
   * bound repair, at most one causal truncate) mirrors {@link
   * #unwindRangeFastWalk} exactly.
   *
   * @return {@link Abi#RAISE} with the handler on top for the dispatcher
   *   loop, or {@link Integer#MIN_VALUE} when declined.
   */
  private int tryUnwindZeroUpdateFast() {
    if (zeroUpdateFastDisabled) {
      return Integer.MIN_VALUE;
    }
    int tc = topCatchRsp;
    if (tc == Integer.MAX_VALUE || topUpdateRsp > tc) {
      return Integer.MIN_VALUE;
    }
    int curRsp = rsp;
    int curWsp = wsp;
    int top = specialTop;
    if (tc > curRsp || top <= 0) {
      return Integer.MIN_VALUE;
    }
    Object[] refs = rs;
    Object slot = refs[tc - 1];
    if (!(slot instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    Info handler = (Info) slot;
    if (handler.unwindKind != Info.UNWIND_CATCH) {
      return Integer.MIN_VALUE;
    }
    Info catchDirect = CatchFrame.frame();
    Info catchCompiled = CatchFrame.compiledFrame();
    // The lazy geometries share COMPILED_CODE (hence UNWIND_CATCH) and stop
    // the consume loop exactly like the legacy shapes: the loop never pops
    // the catch itself, and the dispatcher loop installs every geometry
    // through its own unwind leg. Excluding them here forced every lazy
    // raise through the O(top) scan + walk.
    Info catchLazy = CatchFrame.compiledLazyFrame();
    Info catchWide = CatchFrame.compiledLazyWideFrame();
    if (handler != catchDirect
        && handler != catchCompiled
        && handler != catchLazy
        && handler != catchWide) {
      return Integer.MIN_VALUE;
    }
    int[] sRsp = specialRsp;
    int[] sWsp = specialWsp;
    Info[] sInfo = specialInfo;
    long[] wsl = ws;
    Info maskFrame = MaskFrame.frame();
    for (;;) {
      if (deliveringAsync) {
        break;
      }
      if (curRsp == 0 || top <= 0) {
        break;
      }
      int idx = top - 1;
      int targetRsp = sRsp[idx];
      int targetWsp = sWsp[idx];
      Info target = sInfo[idx];
      if (target == null
          || targetRsp <= 0
          || targetRsp > curRsp
          || targetWsp > curWsp) {
        break;
      }
      if (refs[targetRsp - 1] != target) {
        // Stale entry (frame popped, slot reused by a default frame):
        // drop it and continue from the next entry down.
        sInfo[idx] = null;
        top = idx;
        continue;
      }
      if (target == catchDirect
          || target == catchCompiled
          || target == catchLazy
          || target == catchWide) {
        if (targetRsp != tc) {
          // A live catch that is not the tracked nearest: the funnel
          // invariant misfired. Fall back to the exact scan + walk, which
          // stop at this (actually nearest) handler correctly.
          rsp = curRsp;
          wsp = curWsp;
          specialTop = top;
          return Integer.MIN_VALUE;
        }
        if (targetRsp < curRsp) {
          // Default-unwind frames above the handler: bulk-skip them, then
          // stop with the handler on top for the dispatcher loop.
          clearRefs(refs, targetRsp, curRsp);
          curRsp = targetRsp;
          curWsp = targetWsp;
          unwindFastJumps++;
        }
        unwindZeroUpdateFast++;
        break;
      }
      if (targetRsp < curRsp) {
        // Default-unwind frames above the special: bulk-skip them, exactly
        // like the walk (word slots hold no references; the reference range
        // is nulled exactly like per-slot popR, INV-HEAP-002).
        clearRefs(refs, targetRsp, curRsp);
        curRsp = targetRsp;
        curWsp = targetWsp;
        unwindFastJumps++;
      }
      if (target == maskFrame && targetWsp > 0) {
        // Zero-call inline MaskFrame pop: exactly MaskFrame.unwind on
        // locals (popR nulls the Info slot with causal truncation deferred
        // to the tail; popW restores the mask).
        sInfo[idx] = null;
        top = idx;
        refs[targetRsp - 1] = null;
        curRsp = targetRsp - 1;
        curWsp = targetWsp - 1;
        mask = (int) wsl[curWsp];
        continue;
      }
      // A live non-mask, non-catch special (a malformed MaskFrame, an
      // AtomicallyFrame, a PromptFrame, or any live update, which the O(1)
      // verdict above rules out): leave the well-formed remainder to the
      // exact scan + walk. The entry stays recorded so the walk re-resolves
      // it exactly as if this probe never ran.
      rsp = curRsp;
      wsp = curWsp;
      specialTop = top;
      return Integer.MIN_VALUE;
    }
    // Shared RAISE tail, mirroring unwindRangeFastWalk exactly: one
    // write-back, one bound repair (exactly the trimSpecials post-state),
    // and at most one causal truncate (only when pops lowered the stack).
    if (curRsp != rsp) {
      truncateCausalToRsp(committedR + curRsp);
    }
    specialTop = top;
    rsp = curRsp;
    wsp = curWsp;
    if (top == 0 || lowestCatchRsp > curRsp) {
      lowestCatchRsp = Integer.MAX_VALUE;
    }
    return Abi.RAISE;
  }

  /**
   * Wave 29AA handler-presence check (unbudgeted outline): the top-identity
   * and Wave 29X sync-catch hint probes run here instead of the {@link
   * #unwindRangeFast} prefix so the prefix stays under HotSpot C2 {@code
   * FreqInlineSize}. Pure existence checks; the verdict matches the old
   * bottom-up scan exactly (a hint hit names an entry the loop below would
   * find; the top probe short-circuits the loop's first comparison).
   */
  private boolean unwindRangeFastScanCatch(
      Info[] sInfo, int top, Info topInfo, int hint, Info direct, Info compiled) {
    // Lazy geometries live in this same side stack (UNWIND_CATCH funnel);
    // without them the scan reports handler-less on every pure-lazy tower
    // and the raise falls back to the AboveZero commit after an O(top) miss.
    Info lazy = CatchFrame.compiledLazyFrame();
    Info wide = CatchFrame.compiledLazyWideFrame();
    if (topInfo == direct || topInfo == compiled || topInfo == lazy || topInfo == wide) {
      return true;
    }
    if (hint >= 0 && hint < top
        && (sInfo[hint] == direct
            || sInfo[hint] == compiled
            || sInfo[hint] == lazy
            || sInfo[hint] == wide)) {
      return true;
    }
    for (int i = top - 2; i >= 0; i--) {
      if (sInfo[i] == direct || sInfo[i] == compiled || sInfo[i] == lazy || sInfo[i] == wide) {
        return true;
      }
    }
    return false;
  }

  /**
   * Wave 29T general below-top walk of {@link #unwindRangeFast}: entered
   * only when validated frames sit above the handler. Register-hoisted;
   * stops immediately on the handler (no wasted re-resolve iteration);
   * MaskFrame pops run inline on locals with zero calls (exact {@link
   * MaskFrame#unwind} semantics, INV-HEAP-002 nulling, causal truncation
   * deferred to the shared tail or the slow sync); every other special
   * outlines to {@link #unwindRangeFastSlowStep}. Unbudgeted by design —
   * only the raise prefix above must fit C2's inline budget.
   */
  private int unwindRangeFastWalk() {
    int[] sRsp = specialRsp;
    int[] sWsp = specialWsp;
    Info[] sInfo = specialInfo;
    Object[] refs = rs;
    long[] wsl = ws;
    Info catchDirect = CatchFrame.frame();
    Info catchCompiled = CatchFrame.compiledFrame();
    Info catchLazy = CatchFrame.compiledLazyFrame();
    Info catchWide = CatchFrame.compiledLazyWideFrame();
    Info maskFrame = MaskFrame.frame();
    int curRsp = rsp;
    int curWsp = wsp;
    int top = specialTop;
    for (;;) {
      if (deliveringAsync) {
        break;
      }
      if (curRsp == 0) {
        // The handler entry proved stale and the stack drained: same
        // outcome the slow loop reaches, via the slow loop.
        break;
      }
      if (top <= 0) {
        break;
      }
      int idx = top - 1;
      int targetRsp = sRsp[idx];
      int targetWsp = sWsp[idx];
      Info target = sInfo[idx];
      if (target == null
          || targetRsp <= 0
          || targetRsp > curRsp
          || targetWsp > curWsp) {
        break;
      }
      if (refs[targetRsp - 1] != target) {
        // Stale entry (frame popped, slot reused by a default frame):
        // drop it and continue from the next entry down.
        sInfo[idx] = null;
        top = idx;
        continue;
      }
      // Wave 29AU: the lazy-handler catch stops the walk exactly like the
      // compiled catch (the dispatcher loop installs it via its unwind leg).
      // The wide geometry stops identically (unwindLazyWide via the same
      // dispatcher loop); without it a wide catch installs inside the
      // pre-pass instead of stopping for the loop.
      if (target == catchDirect || target == catchCompiled
          || target == catchLazy
          || target == catchWide) {
        if (targetRsp < curRsp) {
          // Default-unwind frames above the handler: bulk-skip them, then
          // stop with the handler on top for the dispatcher loop (the
          // shared tail writes back and truncates once): no wasted
          // re-resolve iteration.
          clearRefs(refs, targetRsp, curRsp);
          curRsp = targetRsp;
          curWsp = targetWsp;
          unwindFastJumps++;
        }
        break;
      }
      if (targetRsp < curRsp) {
        // Default-unwind frames above the special: bulk-skip them. Word
        // slots hold no references (same as discardWords); the reference
        // range is nulled exactly like per-slot popR (INV-HEAP-002).
        clearRefs(refs, targetRsp, curRsp);
        curRsp = targetRsp;
        curWsp = targetWsp;
        unwindFastJumps++;
      }
      // The special frame is on top: pop its side-stack entry, then run
      // its real effect.
      sInfo[idx] = null;
      top = idx;
      if (target == maskFrame && targetWsp > 0) {
        // Zero-call inline MaskFrame pop: exactly MaskFrame.unwind on
        // locals (popR nulls the Info slot with causal truncation
        // deferred to the tail/slow sync; popW restores the mask).
        refs[targetRsp - 1] = null;
        curRsp = targetRsp - 1;
        curWsp = targetWsp - 1;
        mask = (int) wsl[curWsp];
        continue;
      }
      // A malformed MaskFrame (empty word lane) or any other special
      // (ThunkUpdate, AtomicallyFrame, PromptFrame, ...): outline the
      // field sync, causal truncate, and virtual unwind.
      rsp = curRsp;
      wsp = curWsp;
      specialTop = top;
      int status = unwindRangeFastSlowStep(target);
      if (status != Abi.RAISE) {
        return status;
      }
      curRsp = rsp;
      curWsp = wsp;
      refs = rs;
      wsl = ws;
      sRsp = specialRsp;
      sWsp = specialWsp;
      sInfo = specialInfo;
      top = specialTop;
      while (top > 0 && sRsp[top - 1] > curRsp) {
        top--;
        sInfo[top] = null;
      }
    }
    // Shared RAISE tail: one write-back, one bound repair (exactly the
    // trimSpecials post-state), and at most one causal truncate (only when
    // pops lowered the stack).
    if (curRsp != rsp) {
      truncateCausalToRsp(committedR + curRsp);
    }
    specialTop = top;
    rsp = curRsp;
    wsp = curWsp;
    if (top == 0 || lowestCatchRsp > curRsp) {
      lowestCatchRsp = Integer.MAX_VALUE;
    }
    return Abi.RAISE;
  }

  /**
   * Wave 29T cold leg of {@link #unwindRangeFast}: run one non-catch,
   * non-mask special frame's real {@link Code#unwind} (ThunkUpdate blackhole
   * settlement, AtomicallyFrame abort/retry, PromptFrame transparency,
   * UnderflowFrame restore, ...). The caller syncs the fields first; the
   * truncate drops causal entries for the already-skipped range before the
   * override observes them. Returns the override status verbatim; on {@link
   * Abi#RAISE} the caller re-syncs its locals and re-trims stale top
   * entries. Outlined so the fast loop stays under HotSpot C2 {@code
   * FreqInlineSize} and inlines into {@link #raise}.
   */
  private int unwindRangeFastSlowStep(Info target) {
    truncateCausalToRsp(committedR + rsp);
    return target.code.unwind(this);
  }

  /**
   * Whether a {@code Catch} handler entry is currently tracked (caller trims
   * first). The {@link #lowestCatchRsp} bound fails fast when every recorded
   * catch was popped; the exact scan below is unchanged, so the verdict is
   * identical with or without the bound.
   */
  private boolean hasCatchEntry() {
    // Wave 29T: top-down scan. In nested bracket_/catch stacks the nearest
    // CatchFrame sits at the top or one below a MaskFrame, so the common
    // verdict resolves on the first iterations; the verdict is identical to
    // the old bottom-up scan (pure existence check).
    if (lowestCatchRsp > rsp) {
      return false;
    }
    Info direct = CatchFrame.frame();
    Info compiled = CatchFrame.compiledFrame();
    Info lazy = CatchFrame.compiledLazyFrame();
    Info wide = CatchFrame.compiledLazyWideFrame();
    for (int i = specialTop - 1; i >= 0; i--) {
      if (specialInfo[i] == direct
          || specialInfo[i] == compiled
          || specialInfo[i] == lazy
          || specialInfo[i] == wide) {
        return true;
      }
    }
    return false;
  }

  /**
   * Wave 33D: true when an unwind walk may consult the range-unwind side
   * stack instead of scanning raw slots. Requires a prompt-free switch (no
   * CoW/shared-prefix risk), a live (non-checking) fiber, a single top
   * segment (no committed banks the side stack cannot see), and a tracked
   * catch entry. Trims stale top entries first, exactly like {@link
   * #unwindRangeFast}.
   */
  boolean canUseSpecialUnwindIndex() {
    if (!RtsSwitchPoints.isNoPrompts() || checking || !isTopSegmentOnly()) {
      return false;
    }
    trimSpecials();
    return hasCatchEntry();
  }

  /**
   * Wave 33D: bulk-clear default-unwind frames above the nearest live
   * special entry, mirroring {@link #unwindRangeFast}'s jump ({@link
   * #trimSpecials} plus a {@link #clearRefs} range with the {@code (wsp, rsp)}
   * jump and the causal truncation). Stops with the special on top for the
   * caller's loop to drive; drops slot-stale entries and re-resolves, like
   * the pre-pass. Returns true when a bulk skip ran (the caller re-drives
   * the loop), false when the side stack is empty, an entry proved unusable,
   * or the special is already on top. Never runs a {@link Code#unwind}
   * override and never touches a live special frame.
   */
  boolean skipDefaultFramesToNextSpecial() {
    // Wave 29T: register-hoisted single trim. Stale top entries are dropped
    // once up front (re-resolving after a slot-stale drop only walks
    // entries already at or below the untouched rsp, so no per-iteration
    // re-trim can fire); specialTop is written back on every exit.
    int[] sRsp = specialRsp;
    int[] sWsp = specialWsp;
    Info[] sInfo = specialInfo;
    Object[] refs = rs;
    int curRsp = rsp;
    int top = specialTop;
    while (top > 0 && sRsp[top - 1] > curRsp) {
      top--;
      sInfo[top] = null;
    }
    specialTop = top;
    if (top == 0 || lowestCatchRsp > curRsp) {
      lowestCatchRsp = Integer.MAX_VALUE;
    }
    for (;;) {
      if (top <= 0) {
        return false;
      }
      int idx = top - 1;
      int targetRsp = sRsp[idx];
      int targetWsp = sWsp[idx];
      Info target = sInfo[idx];
      if (target == null || targetRsp <= 0 || targetRsp > curRsp || targetWsp > wsp) {
        specialTop = top;
        return false;
      }
      if (refs[targetRsp - 1] != target) {
        // Stale entry (frame popped, slot reused by a default frame): drop
        // it and re-resolve from the next entry down.
        sInfo[idx] = null;
        top = idx;
        specialTop = top;
        continue;
      }
      if (targetRsp >= curRsp) {
        // The special frame is on top: the caller's loop drives it.
        specialTop = top;
        return false;
      }
      clearRefs(refs, targetRsp, curRsp);
      rsp = targetRsp;
      wsp = targetWsp;
      // WO-NOFIB-FIBER-STACK-FAST: same live-depth guard as popR.
      if (activeThunkUpdateDepth != 0) {
        truncateCausalToRsp(committedR + targetRsp);
      }
      specialTop = top;
      return true;
    }
  }

  /**
   * Enqueue an async request LIFO (W1.6 DO-3): later requests are raised
   * before earlier ones (RaiseAsync.c:523–524). {@code addFirst} so
   * {@link #pollAsync()} returns the most recently enqueued request.
   */
  void enqueueAsync(AsyncReq req) {
    // W13-0: queueing the first AsyncReq ends no-async-throw speculation at
    // a global safepoint (idempotent; every throwTo path funnels here).
    RtsSwitchPoints.invalidateNoAsyncThrow();
    // Owner enqueue and bound-carrier poll race on this deque: every
    // mutation serializes under RtsLock.LOCK (reentrant for callers
    // already holding it), so an addFirst can never interleave with a
    // pollFirst head advance and strand the newer request unreachable.
    synchronized (RtsLock.LOCK) {
      // Wave 29W: lazy allocation — the deque only exists once a request
      // is actually queued.
      if (pending == null) {
        pending = new ArrayDeque<>(4);
      }
      pending.addFirst(req);
      // Wave 19 Track 4: the queued leg of the poll word changes here.
      refreshPollFlags();
    }
  }

  boolean hasPendingAsync() {
    synchronized (RtsLock.LOCK) {
      return (pending != null && !pending.isEmpty()) || maskedSlot != null;
    }
  }

  int pendingAsyncCount() {
    synchronized (RtsLock.LOCK) {
      return (pending == null ? 0 : pending.size()) + (maskedSlot == null ? 0 : 1);
    }
  }

  /**
   * Drop a settled Slice G masked-slot occupant (REVOKED/RAISED/RELEASED)
   * so the slot is reusable. A live PENDING occupant is kept. Zero
   * allocation; caller holds {@link RtsLock#LOCK}.
   */
  void dropSettledMaskedSlot() {
    synchronized (RtsLock.LOCK) {
      AsyncReq s = maskedSlot;
      // B3: unboxed int comparison (no STATES enum projection on this path).
      if (s != null && !s.isPending()) {
        maskedSlot = null;
      }
    }
  }

  /**
   * Pop the most recently enqueued pending request (LIFO). An emptied deque
   * stays allocated until {@link #drainPendingAsync} or {@link
   * #releaseDoneStorage} scrubs it, so a drained-but-live fiber still
   * observes a non-null queue (the slow-path throwTo delivery shape). The
   * Slice G masked slot holds the oldest request and drains last (see Note
   * [Slice G masked throwTo slot]).
   */
  AsyncReq pollAsync() {
    // Serialized with enqueueAsync under RtsLock.LOCK: the head advance
    // and a concurrent owner addFirst can no longer interleave.
    synchronized (RtsLock.LOCK) {
      if (pending != null) {
        AsyncReq head = pending.pollFirst();
        if (head != null) {
          return head;
        }
      }
      if (maskedSlot != null) {
        AsyncReq s = maskedSlot;
        maskedSlot = null;
        return s;
      }
      return null;
    }
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-FIBER-PENDING). Copy
   * of the pending-async queue in deque head order (newest first,
   * matching {@link #pollAsync}); the caller projects exceptions and
   * senders into the snapshot. Valid only at a GC safe
   * point with this fiber's owner parked (no lock; single-cap pass
   * first). The size must equal {@link #pendingAsyncCount} or the
   * snapshot fails closed.
   */
  List<AsyncReq> pendingAsyncSnapshot() {
    if ((pending == null || pending.isEmpty()) && maskedSlot == null) {
      return List.of();
    }
    java.util.ArrayList<AsyncReq> out =
        new java.util.ArrayList<>(pendingAsyncCount());
    if (pending != null) {
      out.addAll(pending);
    }
    if (maskedSlot != null) {
      out.add(maskedSlot);
    }
    return out;
  }

  /**
   * Clear pending queue on target death; returns drained requests. Wave
   * 29W: a null or empty queue drains to an immutable empty list and the
   * field is scrubbed back to {@code null} so no backing array outlives
   * the drain (INV-HEAP-002). The Slice G masked slot drains with the
   * queue (oldest last) and is scrubbed to {@code null} likewise.
   */
  java.util.List<AsyncReq> drainPendingAsync() {
    // Whole drain under RtsLock.LOCK: no enqueue/poll may interleave
    // with the slot take, the deque emptying, or the field scrub.
    synchronized (RtsLock.LOCK) {
      AsyncReq slot = maskedSlot;
      maskedSlot = null;
      if (pending == null || pending.isEmpty()) {
        pending = null;
        if (slot == null) {
          return List.of();
        }
        return new java.util.ArrayList<>(List.of(slot));
      }
      java.util.ArrayList<AsyncReq> out = new java.util.ArrayList<>(pending.size() + 1);
      AsyncReq req;
      while ((req = pending.pollFirst()) != null) {
        out.add(req);
      }
      pending = null;
      if (slot != null) {
        out.add(slot);
      }
      return out;
    }
  }

  /**
   * Legacy async unlink. Prefer {@link Blocker#cancel(Fiber, Object)} once
   * wait producers implement {@link Blocker} (Goal 0023). W0.7 freezes the
   * {@link Blocker} SPI; this instanceof chain is retained only for pre-park
   * producers and must not grow new arms.
   *
   * @return cancel outcome for {@link Blocker} waits; {@link CancelResult#REMOVED}
   *     for live legacy non-Blocker clears, {@link CancelResult#LOST} when the
   *     legacy wait already settled (a wake is in flight or applied; the
   *     fiber fields stay untouched for the owner apply)
   */
  /*
   * Cold outline of clearBlockForAsync's legacy direct-throwTo-pin arm (P2
   * conc-unwind remediation): the direct-pin shape predates the ThrowToBlocker
   * index and never fires on MVar/STM/TVar/timer waits, so its two-scheduler
   * unlink plus settle sequence lives here, keeping the hot per-delivery
   * clearBlockForAsync entry under HotSpot C2 FreqInlineSize (325 B). Pure
   * code motion, verbatim semantics: reentrant under RtsLock.LOCK, same
   * live-pin guard, same REMOVED settle.
   */
  private CancelResult clearBlockForAsyncDirectPin(Fiber target, Object block) {
    // Legacy direct throwTo pin (sender.blockedOn == target): drop this
    // registration's index edge through every scheduler that may hold it,
    // then settle exactly like a REMOVED Blocker clear. Reentrant under
    // RtsLock.LOCK (callers may or may not hold it); no new lock, no new
    // lock order.
    Scheduler home = scheduler;
    Scheduler targetSched = target.scheduler;
    synchronized (RtsLock.LOCK) {
      if (home != null) {
        home.throwToWaitIndex.unlink(target, this, target);
      }
      if (targetSched != null && targetSched != home) {
        targetSched.throwToWaitIndex.unlink(target, this, target);
      }
      // Only the live pin's end retires the index tracking: a superseded
      // pin cleared after a re-park must leave the newer wait alone.
      if (blockedOn == block) {
        blockedOn = null;
        if (lastThrowToWaitIndex != null) {
          lastThrowToWaitIndex.removeSender(this);
          lastThrowToWaitIndex = null;
        }
      }
    }
    waitToken = null;
    if (state == FiberState.BLOCKED) {
      state = FiberState.READY;
    }
    return CancelResult.REMOVED;
  }

  CancelResult clearBlockForAsync() {
    Object block = blockedOn;
    if (block instanceof Blocker blocker) {
      CancelResult result = blocker.cancel(this, waitToken);
      if (result == CancelResult.REMOVED) {
        synchronized (RtsLock.LOCK) {
          // Only the live wait's end retires the index tracking: a stale
          // cancel that wins after a re-park must leave the newer wait alone.
          if (blockedOn == block) {
            blockedOn = null;
            // ThrowTo wait ended: drop any edge in the previous foreign index
            // as well (a re-parked replacement leaves no stale edge behind).
            if (lastThrowToWaitIndex != null) {
              lastThrowToWaitIndex.removeSender(this);
              lastThrowToWaitIndex = null;
            }
          }
        }
        waitToken = null;
        if (state == FiberState.BLOCKED) {
          state = FiberState.READY;
        }
      }
      // LOST / NOT_INTERRUPTIBLE: leave wait state; see Dispatcher.pollAsync.
      return result;
    }
    if (block instanceof Fiber target) {
      return clearBlockForAsyncDirectPin(target, block);
    }
    if (block instanceof TVar) {
      Stm.cancel(this);
    } else if (block instanceof NioWait.Registration reg) {
      if (reg.cancelSelf()) {
        // trace is on the NioWait; best-effort settle only
      }
    } else if (block instanceof TimerService.Handle h) {
      // Exact-token close: a settled handle (fired or already cancelled)
      // reports LOST so an in-flight or applied wake is never undone;
      // only a live handle is removed and detached below.
      if (!h.cancelSelf()) {
        return CancelResult.LOST;
      }
    } else {
      Stm.cancel(this);
    }
    // TD-5 / TT-2: non-Blocker REMOVED must match Blocker REMOVED — clear
    // waitToken and leave READY so the raise path is not stranded BLOCKED.
    if (blockedOn == block) {
      blockedOn = null;
    }
    waitToken = null;
    if (state == FiberState.BLOCKED) {
      state = FiberState.READY;
    }
    return CancelResult.REMOVED;
  }

  /**
   * BH-1/MF-7: revert black holes owned by this dead fiber and wake waiters.
   * Called from Scheduler fault arms (FAULT and catch Exception) after DONE.
   * Walks the explicit stack for UPDATE frames; each updatee is reverted
   * (BLACKHOLE to UNEVALUATED) and its waiters woken to retry enter.
   * Already-published thunks are left alone (lost CAS).
   */
  void revertOwnedBlackholes() {
    // Slice 3 (S3): every caller is a Scheduler death arm (FAULT / catch
    // Exception after DONE) — the owner is dead, so its causal tracking
    // dies with it and clearCausal() is exact. If this ever ran on a
    // surviving raiseAsync handler with frames still below, it would have
    // to truncateCausalToRsp(stackDepthRefs()) instead of wiping, or the
    // limit would undercount the surviving depth.
    clearCausal();
    // D-178: follow the SavedSegment underflow links until the chain ends —
    // never stop at a fixed segment count. A deep stack (each spilled
    // segment is ~1024 slots against a 64M-slot limit) otherwise leaves
    // <update> frames on old segments BLACKHOLE after owner death. The
    // visited set breaks a defensive cycle; the cap is only a final backstop
    // at or above (stackLimit / 2) + 16.
    long cap = Math.max((long) stackLimit / 2 + 16, 1L << 20);
    IdentityHashMap<SavedSegment, Boolean> seen = new IdentityHashMap<>();
    Object[] curRs = rs;
    int curRsp = rsp;
    for (long seg = 0; seg <= cap; seg++) {
      for (int i = 1; i < curRsp; i++) {
        if (curRs[i] == ThunkUpdate.frame() && curRs[i - 1] instanceof Thunk t) {
          t.revertBlackhole();
        }
      }
      if (curRsp >= 2
          && curRs[1] == UnderflowFrame.frame()
          && curRs[0] instanceof SavedSegment prev) {
        if (seen.put(prev, Boolean.TRUE) != null) {
          break;
        }
        curRs = prev.rs;
        curRsp = prev.rsp;
        continue;
      }
      break;
    }
  }

  /** Package-private stack peeks for async unwind packaging. */
  Info peekTopInfo() {
    return topInfo();
  }

  void popFrameSlots(Info info) {
    popFrame(info);
  }

  /**
   * Bulk word-lane discard (W5-3 sync-unwind fast path). Drops the top
   * {@code n} word slots in one step; longs carry no references so no
   * clearing is needed. Fail-closed: a negative count or a depth below
   * {@code n} throws {@link IllegalStateException} instead of silently
   * underflowing (INV-STACK-002: the explicit stack stays well-formed).
   */
  public void discardWords(int n) {
    if (n < 0) {
      throw new IllegalStateException("discardWords: negative count " + n);
    }
    if (n == 0) {
      return;
    }
    if (wsp < n) {
      throw new IllegalStateException(
          "discardWords: underflow (depth " + wsp + ", discard " + n + ")");
    }
    wsp -= n;
  }

  /**
   * Null a reference range without the {@link java.util.Arrays#fill} call
   * overhead on tiny ranges (Wave 9-5: most Haskell frames clear 1-4 slots).
   * Ranges of 0-4 slots compile to direct stores; anything larger keeps the
   * single fill. INV-HEAP-002: every slot in {@code [from, to)} is null on
   * return, exactly like the fill.
   */
  static void clearRefs(Object[] rs, int from, int to) {
    switch (to - from) {
      case 0 -> { }
      case 1 -> rs[from] = null;
      case 2 -> {
        rs[from] = null;
        rs[from + 1] = null;
      }
      case 3 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[from + 2] = null;
      }
      case 4 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[from + 2] = null;
        rs[from + 3] = null;
      }
      default -> Arrays.fill(rs, from, to, null);
    }
  }

  /**
   * Pop one {@code ThunkUpdate} pair (the updatee plus its Info marker) in a
   * single step (Wave 9-5 two-slot fast path). When the pair sits fully in
   * the current segment ({@code rsp >= 2}) both slots are nulled and the
   * pointer drops by two at once, replacing two {@link #popR} bound checks
   * and null stores. Otherwise (the pair straddles the segment floor) it
   * falls back to two {@link #popR} calls, exactly the old sequence.
   * Returns the updatee slot for the caller's {@code instanceof} check.
   * INV-HEAP-002: both popped slots are null on return.
   */
  Object popThunkUpdatee() {
    if (rsp >= 2) {
      Object raw = rs[rsp - 2];
      rs[rsp - 1] = null;
      rs[rsp - 2] = null;
      rsp -= 2;
      // WO-NOFIB-FIBER-STACK-FAST: same live-depth guard as popR.
      if (activeThunkUpdateDepth != 0) {
        truncateCausalToRsp(committedR + rsp);
      }
      noteThunkUpdatePop();
      return raw;
    }
    popR(); // the UPDATE Info; identical underflow behavior to the old sequence
    Object updatee = popR(); // the updatee
    noteThunkUpdatePop();
    return updatee;
  }

  /**
   * Slot-12: decay the per-segment live-update count after one {@code
   * ThunkUpdate} frame is popped. Called from {@link #popThunkUpdatee}
   * (normal return) and {@link ThunkUpdate#unwind} (raise settlement, which
   * also covers the inline {@code top.code.unwind(f)} commits in {@code
   * CatchFrame}). When the last live update of this segment is gone the gate
   * parks at {@link Integer#MIN_VALUE}, re-enabling {@link
   * #tryUnwindZeroUpdateFast} (and the lazy/fast adoption in {@link
   * #refreshTopCatchAfterPop}) for the remaining {@code bracket_} tower.
   * Clamped at zero: an unbalanced pop (no live update recorded, e.g. a
   * cross-segment frame settled after {@link #clearSpecials}) parks the gate
   * so the O(1) probe declines to the exact scan + walk instead of going
   * negative (INV-STACK-002).
   */
  void noteThunkUpdatePop() {
    int live = segLiveUpdates;
    if (live <= 1) {
      segLiveUpdates = 0;
      topUpdateRsp = Integer.MIN_VALUE;
      return;
    }
    segLiveUpdates = live - 1;
  }

  private void ensureCausalCapacity(int need) {
    if (causalCallerCc == null) {
      int n = Math.max(8, need);
      causalCallerCc = new long[n];
      causalProducerCc = new long[n];
      causalFrameRsp = new int[n];
      return;
    }
    if (need <= causalCallerCc.length) {
      return;
    }
    long grown = Math.max((long) causalCallerCc.length * 2, need);
    // S2: cap at 1M entries (~12 MB across the three lanes), matching stack
    // bounds instead of the old 256M-entry (5 GiB) ceiling. A live causal
    // depth can never exceed the live ref-stack depth; anything beyond the
    // cap is a bug, and failing loudly beats retaining gigabytes.
    int n = (int) Math.min(grown, 1 << 20);
    if (n < need) {
      throw new IllegalStateException("causal stack capacity exceeded");
    }
    causalCallerCc = Arrays.copyOf(causalCallerCc, n);
    causalProducerCc = Arrays.copyOf(causalProducerCc, n);
    causalFrameRsp = Arrays.copyOf(causalFrameRsp, n);
  }

  private void appendCausal(long callerCc, long producerCc, int absRsp) {
    int d = activeThunkUpdateDepth;
    ensureCausalCapacity(d + 1);
    causalCallerCc[d] = callerCc;
    causalProducerCc[d] = producerCc;
    causalFrameRsp[d] = absRsp;
    activeThunkUpdateDepth = d + 1;
    currentCostCenterId = producerCc;
  }

  /**
   * Record one live {@code ThunkUpdate} frame at the current top of stack
   * (Slice 3 claim path). Stores the forcing caller, the producer, and
   * the frame's absolute post-push {@code rsp}, then points the fiber at
   * the producer.
   */
  void pushCausalFrame(long callerCc, long producerCc) {
    appendCausal(callerCc, producerCc, committedR + rsp);
  }

  /**
   * Drop every causal entry whose frame is gone (frame {@code rsp} above
   * the new absolute top), restoring {@code currentCostCenterId} from the
   * deepest popped frame's caller. Entries with {@code frameRsp == newAbsRsp}
   * name the still-live top frame and are kept. Called from every {@code
   * rsp}-lowering path, so unwind/continuation/async-revert trajectories
   * stay exact with no per-site bookkeeping.
   *
   * <p>S1: deliberately ungated on {@code CausalJfrTelemetry.isEnabledFast}
   * (a {@code MutableCallSite} fold at claim/update sites, not here): when
   * tracking is armed mid-flight or disarmed and re-armed, ungated pops
   * keep the causal stack exactly in sync with the real stack. Cost when
   * never armed: one field load plus one predictable not-taken branch
   * (zero allocations either way).
   */
  void truncateCausalToRsp(int newAbsRsp) {
    if (activeThunkUpdateDepth == 0) {
      return;
    }
    while (activeThunkUpdateDepth > 0
        && causalFrameRsp[activeThunkUpdateDepth - 1] > newAbsRsp) {
      activeThunkUpdateDepth--;
      currentCostCenterId = causalCallerCc[activeThunkUpdateDepth];
    }
  }

  /** Absolute {@code rsp} recorded for the top causal entry, or -1. */
  int peekCausalFrameRsp() {
    return activeThunkUpdateDepth == 0 ? -1 : causalFrameRsp[activeThunkUpdateDepth - 1];
  }

  /** Forcing caller of the top causal entry (or the current context). */
  long peekCausalCallerCc() {
    return activeThunkUpdateDepth == 0
        ? currentCostCenterId
        : causalCallerCc[activeThunkUpdateDepth - 1];
  }

  /** Producer of the top causal entry (or {@code 0L}). */
  long peekCausalProducerCc() {
    return activeThunkUpdateDepth == 0 ? 0L : causalProducerCc[activeThunkUpdateDepth - 1];
  }

  /**
   * Forget all causal tracking state (fiber death / storage release). S2:
   * arrays grown past 256 slots are dropped (nulled for GC) rather than
   * retained, so a single deep fiber never pins large causal lanes on a
   * reused fiber or in pool-returned storage.
   */
  void clearCausal() {
    activeThunkUpdateDepth = 0;
    currentCostCenterId = 0L;
    if (causalCallerCc != null && causalCallerCc.length > 256) {
      causalCallerCc = null;
      causalProducerCc = null;
      causalFrameRsp = null;
    }
  }

  /**
   * Re-attach causal edges for a restored raw slice (flat continuation
   * resume and manual detach/re-push round-trips). Walks the slice
   * top-down by {@code refSlots} geometry — every {@code ThunkUpdate}
   * frame's updatee slot names its producer — then appends bottom-up so
   * caller chains nest with strictly increasing {@code frameRsp}, starting
   * from the current context. Slices without update frames (every real
   * capture: the capture barrier rejects them) return without touching
   * anything.
   *
   * <p>S5: this is the single live re-attach path. Continuation detach
   * preserves outer entries by truncating to the new top (never touching
   * entries at or below it); restore re-attaches here. No separate
   * capture-side helper exists — detach truncation plus this re-attach
   * cover every trajectory, so there is no second representation to drift.
   */
  void attachCausalForRestoredSlice(Object[] rsSlice, int baseAbsRsp) {
    if (!CausalJfrTelemetry.isEnabledFast() || rsSlice == null || rsSlice.length == 0) {
      return;
    }
    int i = rsSlice.length - 1;
    int found = 0;
    while (i >= 0) {
      if (!(rsSlice[i] instanceof Info info)) {
        return;
      }
      if (info == ThunkUpdate.frame()) {
        found++;
      }
      int step = info.refSlots + 1;
      if (step <= 0 || step > i + 1) {
        return;
      }
      i -= step;
    }
    if (found == 0) {
      return;
    }
    int[] absRsps = new int[found];
    long[] producers = new long[found];
    int idx = found - 1;
    i = rsSlice.length - 1;
    while (i >= 0 && idx >= 0) {
      Info info = (Info) rsSlice[i];
      int step = info.refSlots + 1;
      if (info == ThunkUpdate.frame()) {
        Object updatee = info.refSlots > 0 ? rsSlice[i - info.refSlots] : null;
        long id = 0L;
        if (updatee instanceof Thunk thunk && thunk.info != null) {
          id = thunk.info.lexicalCostCenterId;
          CausalJfrTelemetry.noteInfo(thunk.info);
        }
        producers[idx] = id;
        absRsps[idx] = baseAbsRsp + i + 1;
        idx--;
      }
      i -= step;
    }
    if (idx >= 0) {
      return;
    }
    long caller = currentCostCenterId;
    for (int k = 0; k < found; k++) {
      appendCausal(caller, producers[k], absRsps[k]);
      caller = producers[k];
    }
  }

  /**
   * Bulk reference-lane discard (W5-3 sync-unwind fast path). Drops the top
   * {@code n} reference slots in one step with a single {@link
   * #clearRefs} null range, exactly matching {@code n} {@link
   * #popR} clears. Fail-closed on negative counts and underflow like {@link
   * #discardWords} (INV-HEAP-002: no popped reference stays reachable from
   * the stack).
   */
  public void discardRefs(int n) {
    if (n < 0) {
      throw new IllegalStateException("discardRefs: negative count " + n);
    }
    if (n == 0) {
      return;
    }
    if (rsp < n) {
      throw new IllegalStateException(
          "discardRefs: underflow (depth " + rsp + ", discard " + n + ")");
    }
    clearRefs(rs, rsp - n, rsp);
    rsp -= n;
    // WO-NOFIB-FIBER-STACK-FAST: same live-depth guard as popR.
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
  }

  /**
   * Wave B3 (C2 {@code FreqInlineSize} audit): cold underflow fault of {@link
   * #popFrame}, out of line so the hot pop keeps zero {@code invokedynamic}
   * string concatenation. Never returns normally.
   */
  private static void throwPopFrameUnderflowSlow(int wsp, int rsp, int words, int refs) {
    throw new IllegalStateException(
        "popFrame: underflow (depths w=" + wsp + " r=" + rsp
            + ", need words " + words + " refs " + refs + ")");
  }

  /*
   * Note [B3 fiber-sched handoff cold refusals]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The W14-2 parked-handoff lanes (`writeHandoffRef/Word`,
   * `readHandoffRef/Word`) and the `restoreTopSlice` offset gate sit on
   * hot cross-fiber paths (every MVar/STM handoff stages slots through
   * them). Every refusal below throws (never returns normally); the hot
   * bodies keep only the bounds check plus a `throw <builder>(slot)` tail
   * with zero `invokedynamic` string concatenation, staying under the C2
   * `FreqInlineSize` (325 B) budget. Exception types, messages, and check
   * order are byte-identical to the inline shapes (INV-RTS-002,
   * INV-STACK-001..005).
   */
  /** Cold arg refusal for the handoff lanes (see Note above). */
  private static IllegalArgumentException handoffArgSlow(int slot) {
    return new IllegalArgumentException("handoff slot " + slot);
  }

  /** Cold extent refusal for the handoff lanes (see Note above). */
  private static IllegalStateException handoffStateSlow(int slot) {
    return new IllegalStateException("handoff slot " + slot + " outside the parked extent");
  }

  /** Cold offset refusal for {@link #restoreTopSlice} (see Note above). */
  private static IllegalArgumentException restoreSliceOffsetSlow(int outerMaskWordOffset) {
    return new IllegalArgumentException(
        "restoreTopSlice mask offset outside slice: " + outerMaskWordOffset);
  }

  /**
   * Wave B3 cold underflow fault of {@link #snapAndPop}, mirroring {@link
   * #throwPopFrameUnderflowSlow} so the hot snapshot keeps zero {@code
   * invokedynamic} string concatenation. Never returns normally.
   */
  private static void throwSnapAndPopUnderflowSlow(int wsp, int rsp, int words, int refs) {
    throw new IllegalStateException(
        "snapAndPop: underflow (depths w=" + wsp + " r=" + rsp
            + ", need words " + words + " refs " + refs + ")");
  }

  /**
   * Wave B3 cold stack-limit fault of {@link #reserve}, out of line so the
   * hot reserve fast path keeps no `fault`-string concatenation in its
   * inline body. Sets the identical {@link #fault} message, the identical
   * {@code STACK_OVERFLOW} raise, and the identical Slice 4 raise-site
   * stamp, then answers false exactly like the inline shape.
   */
  private boolean faultStackLimitSlow(int totalW, int totalR) {
    heapOverflowFault = false;
    fault =
        "stack limit exceeded: "
            + stackLimit
            + " slots per lane (word "
            + totalW
            + ", reference "
            + totalR
            + ")";
    raised = new HsException(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow());
    // Slice 4: the overflow raise site, same gate as Fiber.raise (cold branch only).
    CostCentreStack.stampRaiseSite(this, raised);
    return false;
  }

  /**
   * Pop the top frame plus its declared slots in bulk (W5-3 sync-unwind
   * fast path). Pops the {@link Info} exactly like {@link #popR} (nulling
   * its slot), then bulk-discards {@code info.refSlots} reference slots
   * (nulled) and {@code info.wordSlots} word slots. Net stack and clearing
   * effects are identical to the per-slot pop sequence in {@link
   * Code#unwind}; only the per-slot call/bounds/null overhead is gone.
   * Fail-closed: a null frame, negative slot counts, or a depth below the
   * frame size throws {@link IllegalStateException} (an empty stack
   * reports underflow rather than an array-index fault).
   */
  public void popFrame(Info info) {
    if (info == null) {
      throw new NullPointerException("popFrame: null Info");
    }
    int refs = info.refSlots;
    int words = info.wordSlots;
    // Overflow-safe: rsp >= 1 + refs is refs < rsp, so underflow is
    // refs >= rsp with zero arithmetic (refs + 1 overflows at MAX_VALUE).
    if (words < 0 || refs < 0 || words > wsp || refs >= rsp) {
      throwPopFrameUnderflowSlow(wsp, rsp, words, refs);
    }
    rsp--;
    // Alpha.1 lever 1: null the Info slot and the frame ref slots in one
    // range (identical post-state to the split stores: every popped slot
    // null, INV-HEAP-002). Bounds are exact: the fail-closed check above
    // proves 0 <= rsp - refs and rsp + 1 <= old rsp <= rs.length.
    // W286-E10: the unwind hot path pops 0-3 ref slots; inline those direct
    // stores here instead of a clearRefs call plus a range-length switch.
    // Larger frames keep the single clearRefs fill (identical post-state).
    int from = rsp - refs;
    switch (refs) {
      case 0 -> rs[rsp] = null;
      case 1 -> {
        rs[from] = null;
        rs[rsp] = null;
      }
      case 2 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[rsp] = null;
      }
      case 3 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[from + 2] = null;
        rs[rsp] = null;
      }
      default -> clearRefs(rs, from, rsp + 1);
    }
    rsp -= refs;
    wsp -= words;
    // WO-NOFIB-FIBER-STACK-FAST: same live-depth guard as popR.
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
  }

  ApStack.FrameSnap snapAndPop(Info info) {
    if (info == null) {
      throw new NullPointerException("snapAndPop: null Info");
    }
    int refs = info.refSlots;
    int words = info.wordSlots;
    // Overflow-safe: rsp >= 1 + refs is refs < rsp, so underflow is
    // refs >= rsp with zero arithmetic (refs + 1 overflows at MAX_VALUE).
    if (words < 0 || refs < 0 || words > wsp || refs >= rsp) {
      throwSnapAndPopUnderflowSlow(wsp, rsp, words, refs);
    }
    // Bulk segment slice (W5-3 async-unwind fast path): one range copy per
    // lane plus one null range for the popped refs. Slot order matches the
    // per-slot pop sequence exactly (refs[0] is the earliest-pushed slot),
    // and every popped reference slot is nulled (INV-HEAP-002).
    long[] wordCopy = new long[words];
    Object[] refCopy = new Object[refs];
    rsp--;
    if (refs > 0) {
      System.arraycopy(rs, rsp - refs, refCopy, 0, refs);
    }
    // Alpha.1 lever 1: single null range over the frame ref slots plus the
    // Info slot (the copy above already preserved the values; identical
    // post-state, INV-HEAP-002). Bounds as in popFrame. W286-E10: the same
    // inline tiny range as popFrame (0-3 ref slots are the unwind norm).
    int from = rsp - refs;
    switch (refs) {
      case 0 -> rs[rsp] = null;
      case 1 -> {
        rs[from] = null;
        rs[rsp] = null;
      }
      case 2 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[rsp] = null;
      }
      case 3 -> {
        rs[from] = null;
        rs[from + 1] = null;
        rs[from + 2] = null;
        rs[rsp] = null;
      }
      default -> clearRefs(rs, from, rsp + 1);
    }
    rsp -= refs;
    if (words > 0) {
      System.arraycopy(ws, wsp - words, wordCopy, 0, words);
      wsp -= words;
    }
    // WO-NOFIB-FIBER-STACK-FAST: same live-depth guard as popR.
    if (activeThunkUpdateDepth != 0) {
      truncateCausalToRsp(committedR + rsp);
    }
    return ApStack.FrameSnap.adopt(info, wordCopy, refCopy);
  }

  /**
   * Status to return after a failed {@link #reserve}: {@link Abi#RAISE} when
   * a stack overflow was raised, otherwise {@link Abi#FAULT}.
   */
  public int reserveFailed() {
    return raised != null ? Abi.RAISE : Abi.FAULT;
  }

  /**
   * End an unwind that found no handler. Keeps a stack-limit message if
   * {@link #reserve} already recorded one.
   */
  public int uncaught() {
    String tag = raised == null ? "none" : raised.tag();
    String summary = stackSummary();
    String base = "uncaught " + tag;
    if (!summary.isEmpty()) {
      base = base + "\n" + summary;
    }
    heapOverflowFault = false;
    if (fault == null) {
      fault = base;
    } else if (!fault.contains("uncaught")) {
      fault = fault + "; " + base;
    }
    return Abi.FAULT;
  }

  public String faultMessage() {
    return fault;
  }

  void clearFault() {
    fault = null;
    heapOverflowFault = false;
  }

  void clearStackOverflowFault() {
    if (fault != null && fault.startsWith("stack limit exceeded:")) {
      fault = null;
      heapOverflowFault = false;
    }
  }

  int stackLimit() {
    return stackLimit;
  }

  void resetFuel() {
    fuel = fuelReset;
  }

  /**
   * W4-1 bounded direct-call accelerator (Goal 0005 WT-W4-DIRECT-CALL).
   *
   * <p>A non-tail, exactly-saturated call to a same-module {@code FUNCTION}
   * block may invoke the target block method directly on the Java stack
   * instead of bouncing through {@link Dispatcher}. The caller pushes its
   * explicit return frame and saved locals BEFORE the call and writes the
   * callee arguments into the register banks, exactly as on the bounce path,
   * so no unique live Haskell state ever lives only in Java frames or locals
   * (INV-STACK-001/002/003). The depth cap below bounds the added Java stack
   * (INV-STACK-004/005); async delivery still happens only in the dispatcher,
   * which every bounce reaches (INV-RTS-001/002).
   */
  public static final int MAX_DIRECT_DEPTH = 24;

  /**
   * Wave 29H: depth bound for {@link Apply} direct-IO entries
   * ({@code maskAsyncExceptions#}/{@code catch#}/{@code unmaskAsyncExceptions#}
   * saturation chains). A 64-deep {@code bracket_} nest needs ~192 Java frames
   * (3 hops per level), well under {@code MAX_JVM_DIRECT_DEPTH}; the
   * {@link #MAX_DIRECT_DEPTH} (24) cap exists only for generated same-module
   * direct calls asserted by {@code Wave4DirectCallPerfCheck} and {@code
   * Wave33BThunkSmallFrameVoidIndyAndFlatPicCheck}, which keep using {@link
   * #tryEnterDirect} unchanged.
   */
  public static final int MAX_APPLY_DIRECT_DEPTH = 256;

  /**
   * Wave 29H: depth bound for {@link Thunk} inline force chains (600-stage lazy
   * stream pipelines such as {@code thunk-sieve} and {@code wheel-sieve1}),
   * separate from {@link #MAX_APPLY_DIRECT_DEPTH} (256) so deep {@code Apply}
   * chains do not over-stack non-tail IO loops.
   */
  public static final int MAX_THUNK_DIRECT_DEPTH = 640;

  /**
   * Wave 29H: the fast gates are committed permanently (w263b-02 retired
   * the startup property that used to fold them at class load; the
   * packaged runtime always ran with them armed). No property lookup
   * remains: {@link #isFastOrAllowUserFfi} folds to true and {@link
   * Scheduler#isAllowUserFfi} — the user-facing FFI contract — is
   * consulted only where FFI permission itself is decided, never as a
   * fast-path gate.
   */
  static final boolean FAST_RUNTIME = true;

  /** Wave 29H: fast gates are permanently open (committed default). */
  static boolean isFastOrAllowUserFfi() {
    return FAST_RUNTIME || Scheduler.isAllowUserFfi();
  }

  /**
   * Current nesting of direct block-to-block calls above the dispatcher.
   * Zero at every dispatcher iteration: the generated direct-call sequence
   * pairs each successful {@link #tryEnterDirect} with a {@link #leaveDirect}
   * on the same straight-line status path, so only a Java {@link Throwable}
   * escaping generated code (fatal; status paths never throw) can leave it
   * non-zero, in which case the next {@link #tryEnterDirect} merely bounces
   * conservatively until the fiber is retired.
   */
  public int directDepth = 0;

  /**
   * Checks whether a non-tail same-module {@code FUNCTION} call may invoke
   * its target block method directly on the Java stack. Returns true and
   * increments {@link #directDepth} when under {@link #MAX_DIRECT_DEPTH},
   * more than one unit of fuel remains, and no owner inbox work is pending;
   * each grant consumes one unit of fuel so a long direct region still
   * reaches a dispatcher safe point. Otherwise returns false and the caller
   * takes the standard bounce path unchanged.
   */
  public boolean tryEnterDirect() {
    if (directDepth >= MAX_DIRECT_DEPTH) {
      return false;
    }
    if (fuel <= 1) {
      fuel = 0;
      return false;
    }
    if (inboxPending()) {
      return false;
    }
    fuel--;
    directDepth++;
    return true;
  }

  /** Releases one {@link #tryEnterDirect} grant. Never drives the depth negative. */
  public void leaveDirect() {
    if (directDepth > 0) {
      directDepth--;
    }
  }

  /**
   * Wave 29H: grant for an {@link Apply} direct-IO entry. Identical
   * discipline to {@link #tryEnterDirect} (fuel, inbox, depth accounting on
   * the same {@link #directDepth} field, paired with the same {@link
   * #leaveDirect}), except the depth cap is {@link #MAX_APPLY_DIRECT_DEPTH}
   * (256) once the fast gates ({@link #isFastOrAllowUserFfi}) are open, so
   * a 64-deep {@code bracket_} ({@code mask}/{@code catch#}/{@code unmask}
   * saturation chain) stays inline on the Java stack. With the gates closed
   * the cap is exactly {@link #MAX_DIRECT_DEPTH}, i.e. behavior is
   * bit-for-bit {@link #tryEnterDirect}.
   */
  public boolean tryEnterApplyDirect() {
    int cap = isFastOrAllowUserFfi() ? MAX_APPLY_DIRECT_DEPTH : MAX_DIRECT_DEPTH;
    if (directDepth >= cap) {
      return false;
    }
    if (fuel <= 1) {
      fuel = 0;
      return false;
    }
    if (inboxPending()) {
      return false;
    }
    fuel--;
    directDepth++;
    return true;
  }

  /**
   * Wave 29H: grant for a {@link Thunk} inline force entry, capped at
   * {@link #MAX_THUNK_DIRECT_DEPTH} (640) when fast gates are open and
   * {@link #MAX_DIRECT_DEPTH} (24) otherwise.
   */
  public boolean tryEnterThunkDirect() {
    int cap = isFastOrAllowUserFfi() ? MAX_THUNK_DIRECT_DEPTH : MAX_DIRECT_DEPTH;
    if (directDepth >= cap) {
      return false;
    }
    if (fuel <= 1) {
      fuel = 0;
      return false;
    }
    if (inboxPending()) {
      return false;
    }
    fuel--;
    directDepth++;
    return true;
  }

  /**
   * Wave 22A promotion of the proven ISO-02a winner: grant for a
   * depth-bounded direct cross-function tail call {@code f -> g} (ADR
   * 0012 §§3–4). Returns true and consumes one unit of {@link
   * Capability#tailBudget} plus one unit of fuel when the mounted (or
   * scheduler-resolved) capability holds budget, fuel remains, and no
   * owner inbox work is pending, so at most {@link
   * Capability#TAIL_BUDGET} {@code $direct} tail frames nest between two
   * dispatcher iterations (INV-STACK-001/004/005: no {@code
   * StackOverflowError} on unbounded mutual tail recursion). Otherwise
   * returns false and the caller takes the exact {@code Abi.CONTINUE}
   * bounce path unchanged (which re-arms the budget at the next
   * dispatcher iteration).
   *
   * <p>A tail call transfers with zero live caller state after it
   * (INV-STACK-003), so no frame is pushed and no register image is
   * materialized; the next dispatcher visit (at the latest {@link
   * Capability#TAIL_BUDGET} links out) still owns delivery, inbox drain,
   * and yield cadence (fuel is consumed per link, so exhaustion still
   * bounces to the dispatcher exactly as before).
   */
  public boolean tryEnterBoundedTail() {
    Capability c = resolveCap();
    if (c == null || c.tailBudget <= 0 || fuel <= 0) {
      return false;
    }
    // W283-s5b: the inbox leg reads the just-resolved capability directly
    // (the same volatile inboxPending inboxPending() would read for this
    // cap, mounted or scheduler-resolved) instead of re-resolving it.
    if (c.inboxPending) {
      return false;
    }
    c.tailBudget--;
    fuel--;
    return true;
  }

  /**
   * W283-s5b: mounted-then-scheduler capability resolution shared by the
   * bounded-tail enter/leave pair. Verdict-identical to the two inline
   * walks it replaces; the unmounted fallback keeps the exact bounds
   * check, so an out-of-range {@code capId} resolves to null (decline).
   */
  private Capability resolveCap() {
    Capability c = mountedCap;
    if (c == null) {
      Scheduler s = scheduler;
      if (s != null && capId >= 0 && capId < s.caps.size()) {
        c = s.caps.get(capId);
      }
    }
    return c;
  }

  /**
   * Wave 32D / w263b-02: bounded-tail release is committed permanently.
   * The startup properties that used to gate it (default release-on,
   * opt-out only) are retired: no property lookup remains on the hot
   * return path and the budget unit is always refunded. Retained for
   * source compatibility; the release is unconditional now.
   */
  public static void refreshReleaseBoundedTailFlag() {
    // No-op: w263b-02 committed the release-on default permanently.
  }

  /**
   * Wave 32D: releases one {@link #tryEnterBoundedTail} grant when the Java
   * callee frame that consumed it returns. Live Java tail depth fell by one,
   * so the budget unit is refunded; {@code fuel} stays debited so yield,
   * preemption, and inbox-drain cadence are exactly preserved. Never drives
   * the budget above {@link Capability#TAIL_BUDGET} (covers grant-free leaf
   * links that share the release emission).
   */
  public void leaveBoundedTail() {
    Capability c = resolveCap();
    if (c != null && c.tailBudget < Capability.TAIL_BUDGET) {
      c.tailBudget++;
    }
  }

  /**
   * Checks whether a direct callee that returned {@code st} may continue
   * directly into the caller's return block. Returns true only when {@code
   * st} is {@link Abi#RETURN}, the top frame on the explicit Haskell stack is
   * {@code expectedReturnInfo}, fuel remains, and no owner inbox work is
   * pending. Leaves the stack and
   * registers untouched: the return block method's own prologue pops the
   * frame and loads the results, exactly as on the dispatcher path, so the
   * caller invokes it with the identical stack effects and zero duplicated
   * logic. Otherwise returns false and the caller propagates {@code st} so
   * the dispatcher resumes from the explicit stack.
   */
  public boolean tryDirectReturn(int st, Info expectedReturnInfo) {
    if (st != Abi.RETURN) {
      return false;
    }
    if (rsp <= 0 || rs[rsp - 1] != expectedReturnInfo) {
      return false;
    }
    if (fuel <= 1) {
      fuel = 0;
      return false;
    }
    if (inboxPending()) {
      return false;
    }
    return true;
  }

  /**
   * Wave 32B slice 3a: grant for a direct unknown (non-{@code $direct}) call
   * that returned {@code st} immediately. Returns true only when {@code st}
   * is {@link Abi#RETURN}, the explicit reference stack still sits at {@code
   * expectedDepthRefs} with {@code expectedReturnInfo} on top, no poll work
   * is armed ({@link #pollFlags}), {@link #checking} is off, no async work is
   * pending or inbound, and fuel remains. Leaves the stack and registers
   * untouched: the return block method's own prologue pops the frame and
   * loads the results, exactly as on the dispatcher path. Otherwise returns
   * false and the caller propagates {@code st} so the dispatcher resumes
   * from the explicit stack.
   */
  public boolean tryDirectUnknownReturn(int expectedDepthRefs, int st, Info expectedReturnInfo) {
    if (st != Abi.RETURN) {
      return false;
    }
    if (rsp <= 0 || stackDepthRefs() != expectedDepthRefs || rs[rsp - 1] != expectedReturnInfo) {
      return false;
    }
    // Wave 29AF: queued-async probe behind the no-async-throw switchpoint
    // (same shape as MaskFrame.finishInline): verdict-identical, skips the
    // virtual isEmpty call while no throwTo was ever queued.
    if (pollFlags != 0
        || checking
        || (!RtsSwitchPoints.isNoAsyncThrow() && hasPendingAsync())
        || inboxPending()) {
      return false;
    }
    if (fuel <= 1) {
      fuel = 0;
      return false;
    }
    return true;
  }

  /**
   * Wave 33C: inline fast-path consumption of {@link ApplyFrame#voidFrame()}
   * when a direct oversaturated {@code [VOID]} call returned {@link Abi#RETURN}
   * straight to the pushed void frame at {@code expectedDepthRefs}. Leaves the
   * stack untouched and returns {@code false} whenever an inner frame sits above
   * {@code expectedDepthRefs}, poll/async/checking state requires the dispatcher,
   * or fuel is exhausted.
   *
   * <p>The depth/top gate reads the raw slot (like {@link
   * #tryDirectUnknownReturn}) instead of {@link #topInfo()} so a non-{@code
   * Info} top (an unbalanced direct callee that pushed a value and still
   * returned {@code RETURN}) declines cleanly instead of faulting with a
   * {@code ClassCastException}. The fast gate is the live {@link
   * Scheduler#isFastRuntime} (mid-JVM property toggles take effect
   * immediately); checking fibers decline through {@link #checking} exactly
   * like the unknown-return grant.
   */
  public boolean tryConsumeVoidReturn(int expectedDepthRefs) {
    if (rsp <= 0 || stackDepthRefs() != expectedDepthRefs || rs[rsp - 1] != ApplyFrame.voidFrame()) {
      return false;
    }
    // Wave 29AF: queued-async probe behind the no-async-throw switchpoint
    // (same shape as MaskFrame.finishInline): verdict-identical, skips the
    // virtual isEmpty call while no throwTo was ever queued.
    if (pollFlags != 0
        || (!RtsSwitchPoints.isNoAsyncThrow() && hasPendingAsync())
        || checking) {
      fuel = 0L;
      return false;
    }
    if (!Scheduler.isFastRuntime() || fuel <= 1) {
      return false;
    }
    popR(); // pop ApplyFrame.voidFrame()
    fuel--;
    return true;
  }

  /**
   * Whether the owning capability has undrained inbox work (same read as the
   * dispatcher's fast path: a volatile flag instead of a queue poll; false
   * when the fiber has no scheduler or names no live capability).
   *
   * <p>Wave 19 Track 4: reads the mounted capability directly (one volatile
   * load) while mounted, falling back to the scheduler walk only when
   * unmounted.
   */
  private boolean inboxPending() {
    Capability cap = mountedCap;
    if (cap != null) {
      return cap.inboxPending;
    }
    Scheduler s = scheduler;
    if (s == null) {
      return false;
    }
    int id = capId;
    if (id < 0 || id >= s.caps.size()) {
      return false;
    }
    return s.caps.get(id).inboxPending;
  }

  /**
   * Addressable reference-register capacity (W14-5): {@link #REG_CAPACITY}
   * for a scheduled fiber that is currently unmounted (its live registers
   * rest in the parked slots / overflow banks, reconstructed at full
   * geometry by {@link #snapshotRefBank}), else the bound bank length.
   * Mounted fibers (scheduled on capability scratch, or standalone on
   * private banks) always observe exactly {@code REG_CAPACITY} slots, so
   * this equals {@code r.length} whenever {@link #isMounted()}.
   */
  int registerRefCapacity() {
    return scheduled && !isMounted() ? REG_CAPACITY : r.length;
  }

  /**
   * Addressable word-register capacity (W14-5): {@link #REG_CAPACITY} for a
   * scheduled fiber that is currently unmounted, else the bound bank length.
   * Word lanes carry no heap references; this is the bounds twin of {@link
   * #registerRefCapacity} for geometry validation.
   */
  int registerWordCapacity() {
    return scheduled && !isMounted() ? REG_CAPACITY : w.length;
  }

  /**
   * Resolve only the canonical segment-transfer descriptor. Its receiver is
   * the saved segment's top frame, possibly behind further empty segments.
   * This lookup changes no runtime storage, register, pointer, or descriptor.
   * Malformed links are internal stack corruption, not a permissive extent.
   *
   * <p>Geometry bounds use {@link #registerRefCapacity} / {@link
   * #registerWordCapacity}, not the bound lanes: an unmounted scheduled
   * fiber holds zero-length lanes while its saved receiver still declares
   * the in-flight result arity, and the length check must not misread that
   * as a malformed saved top ({@link #resumeSnap} and the GC snapshot take
   * this path on parked fibers).
   */
  private Info effectiveReceiverInfo(Info entry) {
    // W291: hoist the canonical underflow descriptor into a local once;
    // the segment-chain walk re-tests it per hop instead of re-calling
    // the accessor on every underflow resolution.
    Info underflow = UnderflowFrame.frame();
    if (entry != underflow) {
      return entry;
    }
    Object[] walkRefs = rs;
    int walkRsp = rsp;
    IdentityHashMap<SavedSegment, Boolean> seen = new IdentityHashMap<>();
    while (entry == underflow) {
      if (walkRefs == null || walkRsp != 2 || walkRefs.length < 2 || walkRefs[1] != entry
          || !(walkRefs[0] instanceof SavedSegment saved)) {
        throw new IllegalStateException("underflow receiver: malformed segment link");
      }
      if (seen.put(saved, Boolean.TRUE) != null) {
        throw new IllegalStateException("underflow receiver: cyclic segment chain");
      }
      if (saved.rs == null || saved.ws == null || saved.rsp <= 0
          || saved.rsp > saved.rs.length || saved.wsp < 0 || saved.wsp > saved.ws.length
          || saved.rhw < saved.rsp || saved.rhw > saved.rs.length
          || !(saved.rs[saved.rsp - 1] instanceof Info receiver)
          || receiver.code == null || receiver.refArgs < 0 || receiver.refArgs > registerRefCapacity()
          || receiver.wordArgs < 0 || receiver.wordArgs > registerWordCapacity()
          || receiver.refSlots < 0 || receiver.refSlots >= saved.rsp
          || receiver.wordSlots < 0 || receiver.wordSlots > saved.wsp) {
        throw new IllegalStateException("underflow receiver: malformed saved top");
      }
      entry = receiver;
      walkRefs = saved.rs;
      walkRsp = saved.rsp;
    }
    return entry;
  }

  /**
   * Null every reference register, establishing the VOID-result extent
   * invariant ({@link #liveExtentViolation} accepts an all-null bank under
   * any continuation). Called by emitted code for VOID-returning blocking
   * primops (killThread#) after live values are preserved in the return
   * frame and before the handshake/return, so stale references left by
   * earlier result-producing operations cannot fault a later extent
   * check. Word registers are untouched (the invariant does not cover
   * them).
   *
   * <p>W14-5 audit: intentionally still the bound lane, not the capacity
   * helpers. Every production caller runs on the mounted dispatch path
   * (VOID-result primop epilogues, continuation installs), where the bound
   * lane IS the live bank. On an unmounted scheduled fiber the parked
   * slots hold live handoff state (not stale results), so they must NOT be
   * cleared here — that is {@link #releaseDoneStorage}'s job at DONE.
   */
  public void clearResultBank() {
    // Wave 29L: guarded scrub — every slot still ends null (exact
    // INV-HEAP-002 post-state), but already-null slots execute no reference
    // write and therefore no G1GC write barrier (card-table dirtying +
    // SATB), which the unconditional 256-slot fill paid on every call.
    clearRefsGuarded(r);
    // W13-3: the unboxed Addr return scratch never survives a safe point
    // unless the $addr2 consumer already moved it into r[0]/w[0].
    // Wave 29L: the triple is only dirty while a $addr2 result is in
    // flight (every producer/consumer sets or clears all three together),
    // so skip the stores on the already-clear fast path.
    if (hasUnboxedAddrReturn) {
      retAddrOwner = null;
      retAddrOffset = 0L;
      hasUnboxedAddrReturn = false;
    }
  }

  /**
   * W13-3: produce an unboxed {@code Addr#} return. Stages the lanes into
   * both the scratch triple and the canonical {@code r[0]}/{@code w[0]}
   * registers so the live extent and {@link WeakTrace} observe the owner
   * through the ordinary register scan.
   *
   * <p>W14-5 audit: direct {@code r[0]}/{@code w[0]} staging is correct —
   * this runs only on the mounted dispatch path (the generated {@code
   * $addr2} region), where both lanes are bound. An unmounted call fails
   * fast on the zero-length lane instead of silently rooting nowhere.
   */
  public void produceUnboxedAddrReturn(Object owner, long offset) {
    retAddrOwner = owner;
    retAddrOffset = offset;
    hasUnboxedAddrReturn = true;
    r[0] = owner;
    w[0] = offset;
  }

  /** W13-3: consume the unboxed {@code Addr#} return owner, clearing the scratch triple. */
  public Object consumeUnboxedAddrOwner() {
    if (!hasUnboxedAddrReturn) {
      throw new IllegalStateException("no unboxed Addr# return to consume");
    }
    Object o = retAddrOwner;
    retAddrOwner = null;
    retAddrOffset = 0L;
    hasUnboxedAddrReturn = false;
    return o;
  }

  /** W13-3: consume the unboxed {@code Addr#} return offset, clearing the scratch triple. */
  public long consumeUnboxedAddrOffset() {
    if (!hasUnboxedAddrReturn) {
      throw new IllegalStateException("no unboxed Addr# return to consume");
    }
    long off = retAddrOffset;
    retAddrOwner = null;
    retAddrOffset = 0L;
    hasUnboxedAddrReturn = false;
    return off;
  }

  /** W13-3: discard a dead unboxed {@code Addr#} return (safe-point clear). */
  public void clearUnboxedAddrReturn() {
    retAddrOwner = null;
    retAddrOffset = 0L;
    hasUnboxedAddrReturn = false;
  }

  /**
   * The opaque receiver whose declared result geometry governs the checking
   * live extent at a safe point. Transparent {@link MaskFrame}s resolve to
   * the frame below them (recursively, through underflow links into saved
   * segments), so validation uses the exact in-flight result geometry and
   * still rejects stale registers above it. A mask with no opaque frame
   * below falls back to its own (strict, empty) extent: fail closed.
   * Canonical {@link UnderflowFrame} entries resolve the same way, through
   * saved segments and any transparent masks there (nested alternations in
   * either direction), so an Underflow-&gt;Mask link uses the opaque frame
   * below the mask, never the mask's empty extent.
   *
   * <p>Only the checking path uses this rule. {@link #resumeSnap} keeps the
   * canonical receiver ({@link #effectiveReceiverInfo}), which already
   * copies the whole register bank (pre-existing baseline).
   */
  private Info liveExtentReceiver(Info entry) {
    if (entry != MaskFrame.frame() && entry != UnderflowFrame.frame()) {
      return entry;
    }
    Object[] refs = rs;
    int pos = rsp;
    Info cur = entry;
    IdentityHashMap<SavedSegment, Boolean> seen = null;
    while (true) {
      while (cur == MaskFrame.frame()) {
        if (refs == null || pos <= 0 || pos > refs.length || refs[pos - 1] != cur) {
          return entry;
        }
        pos -= 1 + cur.refSlots;
        if (pos <= 0 || pos > refs.length) {
          return entry;
        }
        Object below = refs[pos - 1];
        if (!(below instanceof Info next) || next.code == null) {
          return entry;
        }
        cur = next;
      }
      if (cur != UnderflowFrame.frame()) {
        return cur;
      }
      // Mirror the canonical segment-transfer rule at this virtual link.
      if (refs == null || pos != 2 || refs.length < 2 || refs[1] != cur
          || !(refs[0] instanceof SavedSegment saved)) {
        throw new IllegalStateException("underflow receiver: malformed segment link");
      }
      if (seen == null) {
        seen = new IdentityHashMap<>();
      }
      if (seen.put(saved, Boolean.TRUE) != null) {
        throw new IllegalStateException("underflow receiver: cyclic segment chain");
      }
      if (saved.rs == null || saved.ws == null || saved.rsp <= 0
          || saved.rsp > saved.rs.length || saved.wsp < 0 || saved.wsp > saved.ws.length
          || saved.rhw < saved.rsp || saved.rhw > saved.rs.length
          || !(saved.rs[saved.rsp - 1] instanceof Info receiver)
          || receiver.code == null || receiver.refArgs < 0 || receiver.refArgs > registerRefCapacity()
          || receiver.wordArgs < 0 || receiver.wordArgs > registerWordCapacity()
          || receiver.refSlots < 0 || receiver.refSlots >= saved.rsp
          || receiver.wordSlots < 0 || receiver.wordSlots > saved.wsp) {
        throw new IllegalStateException("underflow receiver: malformed saved top");
      }
      cur = receiver;
      refs = saved.rs;
      pos = saved.rsp;
    }
  }

  /**
   * The live-extent rule at a safe point, for the Info about to run: no
   * reference register at or above its reference arguments, and no reference
   * slot above the stack pointer, holds a value. Returns null when it holds.
   * Transparent masks resolve to the opaque frame below and canonical
   * UNDERFLOW to the eventual receiver, so both use the exact reference
   * extent of the in-flight result.
   *
   * <p>The stack scan stops at {@code rhw}, above which every slot is null, and
   * a passing check lowers {@code rhw} to the stack pointer. A check so costs
   * the slots pushed since the previous one, not the stack's capacity, which
   * made a checked run at recursion depth n cost about n squared slot reads
   * (Goal 0005, finding F7).
   *
   * <p>W14-5 audit: the register loop intentionally scans the bound {@code
   * r} lane, not {@link #registerRefCapacity}: every caller runs on the
   * mounted dispatch path (the CONTINUE/YIELD extent gates), where the
   * bound lane IS the live bank, and the per-slot read needs the lane
   * itself, not just its capacity. Parked fibers are never extent-checked
   * (their slots are validated at mount/restore and traced by the GC
   * snapshot instead).
   */
  String liveExtentViolation(Info i) {
    Info receiver = liveExtentReceiver(i);
    for (int k = receiver.refArgs; k < r.length; k++) {
      if (r[k] != null) {
        return "reference register " + k + " is stale before " + i.name;
      }
    }
    for (int k = rsp; k < rhw; k++) {
      if (rs[k] != null) {
        return "reference stack slot " + k + " above " + rsp + " is stale before " + i.name;
      }
    }
    rhw = rsp;
    return null;
  }

  /**
   * Deterministic frame trace (Goal 0007). One line per explicit frame,
   * top first: {@code name wordSlots w refSlots r}. No identity hashes.
   * Walks underflow links into previous segments.
   */
  public String stackSummary() {
    StringBuilder sb = new StringBuilder();
    summarize(sb, ws, rs, wsp, rsp);
    return sb.toString();
  }

  private static void summarize(StringBuilder sb, long[] words, Object[] refs, int w, int r) {
    while (r > 0) {
      Object top = refs[r - 1];
      if (!(top instanceof Info info) || info.code == null) {
        break;
      }
      r--;
      if (r < info.refSlots || w < info.wordSlots) {
        break;
      }
      sb.append(info.name)
          .append(' ')
          .append(info.wordSlots)
          .append('w')
          .append(info.refSlots)
          .append('r')
          .append('\n');
      if (info == UnderflowFrame.frame()) {
        SavedSegment prev = (SavedSegment) refs[r - 1];
        summarize(sb, prev.ws, prev.rs, prev.wsp, prev.rsp);
        return;
      }
      r -= info.refSlots;
      w -= info.wordSlots;
    }
  }
}
