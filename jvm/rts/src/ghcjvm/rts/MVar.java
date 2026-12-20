// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.List;
import java.util.Map;
import java.util.WeakHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * MVar (Goal 0009 / W1.3). Empty/full with GHC-faithful single hand-off
 * ({@code PrimOps.cmm}): one logical waiter queue — readers head-inserted
 * (LIFO among readers), takers/putters tail FIFO. Put serves consecutive
 * readers then one taker; ownership transfers at put time (cell EMPTY,
 * value in the taker's r[0]), backed by a recovery record restored to
 * the cell if an async exception lands in the wake-to-resume window
 * (See Note [Handed-off taker recovery on async delivery] at
 * {@link #takeSlow}). Take refill from a putter leaves FULL.
 *
 * <p>O2T-4 / CC-12: payload is stored <em>before</em> FULL is published
 * (release). Takers observe the value only after a FULL→EMPTY acquire CAS.
 * State and value transitions install atomically, so a losing
 * putter cannot clobber a winner (R3-1).
 *
 * <p>Slot 1 single-lock (retires the W4-6 per-MVar monitor): waiter-free
 * ops publish through lock-free CAS / release stores with no lock at all;
 * every slow-path queue/state section holds only the global {@link
 * RtsLock#LOCK}. Slow-vs-slow exclusion is unchanged (every slow path
 * already held it), the lock-free fast paths never took either lock, and
 * fast and slow paths stay mutually excluded with identical trace lines
 * and hand-off protocol.
 *
 * <p>W17-4: the cell state is a single {@code volatile Object} word
 * packing value and waiter-presence. {@link #EMPTY} means empty with no
 * waiters; any other non-{@link Contended} reference is a FULL payload
 * (guest closures are never the sentinels; a null payload is stored as
 * {@link #NULL_VALUE}); {@link Contended} means waiters are or were
 * queued and the slow path owns the cell. Uncontended {@code put} is one
 * {@code CAS(EMPTY -> value)} and uncontended {@code take} one {@code
 * CAS(value -> EMPTY)} — zero locks, linearizable under any
 * capability count. Zero lost wakeups: a waiter is enqueued only after
 * the cell is CAS-installed to {@link Contended} under {@link RtsLock#LOCK},
 * and every installer uses CAS (never a blind store), so a concurrent
 * lock-free op either wins first (the enqueuer then observes the new
 * value inside the locked section and takes it without parking) or loses (its
 * CAS fails on {@link Contended} and it joins the slow path that wakes
 * the waiter). The converse queue invariant — a non-{@link Contended}
 * state implies every queue is empty — lets the fast path skip the queue
 * check entirely. The cell returns to the flat word via {@link
 * #maybeUninstallLocked} once the queues stay drained past the W17-HF1
 * hysteresis bound (one sticky {@link Contended} episode per cell,
 * allocated at most once and reused across episodes).
 *
 * <p>Blocking uses {@link Fiber#park}; wakes go through
 * {@link Scheduler#postHandoffWake} (single-lock bypass-or-inbox).
 * Decision 1: re-check → link → BLOCKED under the lock (no wakeCredits).
 *
 * <p>See Note [Single-Carrier Identity for Non-CAS MVar/STM Fast Paths] in
 * {@link RtsSwitchPoints}: every non-CAS single-capability store below is
 * gated on {@link RtsSwitchPoints#isSingleCarrierCapability()} and re-reads
 * the cell with a plain {@code VarHandle.get} load inside that branch.
 * Batch 34 Slot 6B: each gate below additionally probes {@code
 * f.mountedCap != null} first. The conjunction is strictly stronger than
 * the RtsSwitchPoints gate alone, so it can only route more executions to
 * the exact general (locked/CAS) path — fail-closed under INV-RTS-002 and
 * INV-RTS-004 with no barrier added or removed. It restores the pre-Wave-40
 * cheap field-load short-circuit for unmounted, harness, and foreign
 * threads (which skip the {@code Thread.currentThread()} carrier probe),
 * at the cost of one predictable L1 load on the mounted fast trajectory.
 * W279-s4b: the ten gates share {@link #singleCarrierLane}, which adds
 * the mounted capability's own opaque carrier probe ahead of the global
 * probe and reads the cell with {@code STATE.getOpaque} inside the
 * verified branch (See Note [W279 Single-Carrier Lane Gate and Opaque
 * Cell Read] at {@link #singleCarrierLane}).
 */
public final class MVar implements Blocker {
  private static final VarHandle STATE;

  /** Empty cell with no waiters (never a guest value). */
  private static final Object EMPTY = new Object();
  /** FULL cell holding a null guest payload (never a guest value). */
  private static final Object NULL_VALUE = new Object();

  /*
   * Wave 29W multi-cap park hint (graduate, committed on): single-capability
   * and traced paths are bit-identical (the hint never fires there).
   */

  /**
   * Slow-path cell: installed (by CAS under {@link RtsLock#LOCK}) before
   * the first waiter of an episode is enqueued, and uninstalled back to
   * the flat word once the queues stay drained past the hysteresis bound.
   * Guarded by {@link RtsLock#LOCK} alone (Slot 1 single-lock), except
   * that lock-free fast paths read it with acquire (any {@link Contended}
   * observation forces the slow path).
   * {@code val} is the stored payload in encoded form ({@link #NULL_VALUE}
   * for null) when {@code full}, and null when empty.
   *
   * <p>W17-HF1: a single sticky instance per {@link MVar}, allocated lazily
   * on first contention and reused across uninstall/reinstall episodes, so
   * strict-alternation ping-pong allocates no per-round episode object.
   * {@code emptyHandOffs} counts slow-path hand-offs since the last park,
   * install, or drained scan (reset whenever a waiter queues); the episode
   * uninstalls only at a drained scan once the count reaches {@link
   * #UNINSTALL_HYSTERESIS}, keeping hot contended cells allocation-free
   * while uncontended cells still return to the lock-free flat word.
   */
  private static final class Contended {
    Object val;
    /**
     * Wave 40 (WO-P9): volatile so {@link #isFull()} / {@link #isEmpty()}
     * observe a race-free full/empty bit across {@link
     * #UNINSTALL_HYSTERESIS} hand-offs without re-writing {@link #state}.
     * Under {@code STATE.getAcquire}, the acquire synchronizes-with only
     * the installing CAS; a plain {@code full} bit would be a JMM data
     * race (JLS 17.4.5) with the in-episode {@code full} transitions,
     * letting C2 hoist a {@code while (mv.isEmpty())} spin or go stale on
     * {@code aarch64}. Written under {@link RtsLock#LOCK} exactly as
     * before; the volatile only adds visibility for racy observers.
     */
    volatile boolean full;
    int emptyHandOffs;
    /**
     * W21-3 fast single-waiter slots: when at most one taker (or putter) is
     * queued, the waiter lives here instead of an {@link ArrayDeque} node.
     * Guarded by {@link RtsLock#LOCK} on slow paths, exactly like the
     * queues. A second waiter of the same kind
     * spills to the deque while preserving FIFO (single slot is the head).
     * Both slots are null whenever the episode uninstalls (uninstall is
     * gated on {@link #queuesEmptyIn(Contended)}, which observes them) and are scrubbed
     * on uninstall / reset on sticky reinstall, so the sticky W17-HF1
     * instance never carries a stale waiter across episodes.
     */
    Waiter singleTaker;
    Waiter singlePutter;
  }

  /**
   * Slow-path hand-offs between drained-queue scans before a {@link
   * Contended} episode uninstalls back to the flat word (W17-HF1
   * hysteresis, B2 counter-gated trim).
   */
  private static final int UNINSTALL_HYSTERESIS = 64;

  static {
    try {
      STATE = MethodHandles.lookup().findVarHandle(MVar.class, "state", Object.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private static Object encode(Object v) {
    return v == null ? NULL_VALUE : v;
  }

  private static Object decode(Object s) {
    return s == NULL_VALUE ? null : s;
  }

  /** Queued waiter with the token observed at link time (Decision 5). */
  static final class Waiter {
    final Fiber fiber;
    // W21-3: mutable for Fiber-embedded reuse (guarded by RtsLock).
    // Release clears this so no dead closure leaks.
    WaitEdge edge;

    Waiter(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }

  /**
   * W21-3 waiter allocation census (test seam): counts fresh {@link Waiter}
   * heap allocations (cache misses + fallbacks). Steady-state ping-pong on
   * one capability must not grow this after warmup (Fiber-embedded reuse +
   * single-waiter slot). Monotonic; read under any lock.
   */
  private static final AtomicLong waiterAllocCount = new AtomicLong(0L);

  /**
   * Handed-off taker recovery records (w294-p07, See Note [Handed-off
   * taker recovery on async delivery]): fiber identity ->
   * {@code {mvar, encodedValue}} for a put-time hand-off, held only
   * until the taker's staged resume runs (label 1 drops it) or an
   * async delivery commit restores it via {@link #recoverHandedOff}.
   * Guarded by {@link RtsLock#LOCK} alone (every mutator already holds
   * it; Java monitors are reentrant for the nested Stm.cancel funnel).
   * Administrative only (INV-HEAP-002): a WeakHashMap so a dead fiber's
   * record never pins it, and membership is never a Haskell root.
   */
  private static final Map<Fiber, Object[]> handedOff = new WeakHashMap<>();

  /**
   * FIFO queue of encoded values restored by async deliveries while
   * this cell was already FULL with a newer value; served ahead of
   * newer fills at the next contended install/refill (never dropped,
   * never reordered behind a later put). Lazy (null until the first
   * such restore). Guarded by {@link RtsLock#LOCK}.
   */
  private ArrayDeque<Object> restorePending;

  /** W21-3 test seam: fresh Waiter allocations so far. */
  static long waiterAllocations() {
    return waiterAllocCount.get();
  }

  /**
   * Register one put-time taker hand-off (caller holds RtsLock). The record's
   * third slot is the wait edge live at hand-off: the taker's {@code waitToken}
   * (still its park edge -- wake application has not run yet), which the
   * wave-302 cancel arm matches against the cancelling token.
   */
  private static void noteHandedOff(Fiber taker, MVar mvar, Object encodedValue) {
    synchronized (RtsLock.LOCK) {
      handedOff.put(taker, new Object[] {mvar, encodedValue, taker.waitToken});
    }
  }

  /**
   * Wave 302: a handed-off taker killed before its resume must have the value
   * restored. {@code cancel} has exactly two callers for a live MVar wait --
   * async delivery ({@code clearBlockForAsync}: the wait ends, the raise
   * commits) and wake application ({@code applyWake}: the hand-off wake ends
   * the wait and the fiber resumes to consume the value) -- and both pass the
   * live wait edge, indistinguishable by arguments or fiber state. Wake
   * application is the only caller that must NOT restore (its resume owns
   * the value), so this cold arm (reached only on a hand-off record match)
   * identifies it by its caller frame; logical stack frames include inlined
   * callers. Every other caller restores synchronously and reports REMOVED:
   * the deferred-raise arm commits its raise with no further cancel funnel,
   * so a deferred mark would still lose the value (the QSem
   * signal-after-kill shape: unit vanished with the dead waiter, next waiter
   * blocked forever). A stale edge never restores.
   */
  private boolean handedOffCancel(Fiber fiber, Object token) {
    Object[] rec = handedOff.get(fiber);
    if (rec == null || rec[0] != this) {
      return false;
    }
    if (token != null && rec.length > 2 && rec[2] != null && rec[2] != token) {
      return false;
    }
    if (inApplyWake()) {
      return false;
    }
    recoverHandedOff(fiber);
    return true;
  }

  /** True when the current logical stack is applying a wake (Scheduler.applyWake). */
  private static boolean inApplyWake() {
    for (StackTraceElement e : Thread.currentThread().getStackTrace()) {
      if (e.getClassName().equals("ghcjvm.rts.Scheduler") && e.getMethodName().equals("applyWake")) {
        return true;
      }
    }
    return false;
  }

  /**
   * Immediate restore for the explicit single-arg {@link #cancel(Fiber)} arm
   * (death/unlink paths; wake application always uses the token arm). Caller
   * holds RtsLock.
   */
  private boolean recoverHandedOffIfThis(Fiber fiber) {
    Object[] rec = handedOff.get(fiber);
    if (rec == null || rec[0] != this) {
      return false;
    }
    recoverHandedOff(fiber);
    return true;
  }

  /**
   * Drop one fiber's recovery record: its staged take resume ran, so
   * ownership of the handed value is the fiber's own (package-visible
   * for {@link MVarPutResume}).
   */
  static void clearHandedOff(Fiber taker) {
    synchronized (RtsLock.LOCK) {
      handedOff.remove(taker);
    }
  }

  /**
   * Async-delivery funnel (w294-p07): when a throwTo/killThread commit
   * reaches a fiber that was handed a take value but has not resumed
   * yet, put the value back. Every commit shape funnels here through
   * {@link Stm#cancel} (direct-unblocked replication and
   * {@code clearBlockForAsync}'s tail both call it); a fiber that
   * already resumed (record dropped at its take resume) or was never
   * handed off is a no-op, so ordinary deliveries are untouched. A
   * restored value that finds the cell already FULL with a newer
   * value queues in {@link #restorePending} (FIFO) and is served
   * ahead of later puts at the next contended fill.
   */
  static void recoverHandedOff(Fiber victim) {
    Object[] rec;
    synchronized (RtsLock.LOCK) {
      rec = handedOff.remove(victim);
    }
    if (rec == null) {
      return;
    }
    MVar mvar = (MVar) rec[0];
    synchronized (RtsLock.LOCK) {
      mvar.restoreLocked(rec[1]);
    }
  }

  /** Republish one recovered value ahead of newer fills (caller holds RtsLock). */
  private void restoreLocked(Object encoded) {
    Object s = state;
    if (s == EMPTY && (restorePending == null || restorePending.isEmpty())
        && STATE.compareAndSet(this, s, encoded)) {
      return;
    }
    // Contended (or a lost flat race): the ensure hook serves any
    // older queued restores first; then this value either fills the
    // now-empty cell or queues behind the resident newer value.
    Contended c = ensureContendedLocked(s);
    if (!c.full) {
      putIntoEmptyLocked(encoded, c);
      maybeUninstallLocked(c);
    } else {
      if (restorePending == null) {
        restorePending = new ArrayDeque<>();
      }
      restorePending.addLast(encoded);
    }
  }

  /**
   * Serve queued restored values into an empty contended episode
   * (caller holds RtsLock, {@code state == c}): each head either
   * hands to the next taker (cell stays empty, serve the next head)
   * or publishes FULL (stop). FIFO ahead of every later put.
   */
  private void serveRestorePendingIn(Contended c) {
    while (restorePending != null && !restorePending.isEmpty() && !c.full) {
      Object head = restorePending.pollFirst();
      putIntoEmptyLocked(head, c);
    }
  }

  /**
   * Serve queued restored values into a just-emptied flat cell after
   * a locked take consumed the resident value (caller holds
   * RtsLock): one CAS per head; a lost race to a lock-free put leaves
   * the rest queued for the next contended fill.
   */
  private void serveRestorePendingFlat() {
    while (restorePending != null && !restorePending.isEmpty()) {
      if (!STATE.compareAndSet(this, EMPTY, restorePending.peekFirst())) {
        return;
      }
      restorePending.pollFirst();
    }
  }

  /**
   * W21-3: acquire a waiter node for {@code (fiber, edge)}. Reuses the
   * Fiber-embedded cached node when the fiber is not already parked on an
   * MVar wait; otherwise falls back to a fresh heap node. Caller holds
   * {@link RtsLock#LOCK} (Slot 1 single-lock: the only slow-path lock).
   */
  private static Waiter acquireWaiter(Fiber fiber, WaitEdge edge) {
    Waiter cached = fiber.mvarWaiterCache;
    if (cached != null && !fiber.mvarWaiterLive) {
      cached.edge = edge;
      fiber.mvarWaiterLive = true;
      return cached;
    }
    if (cached == null) {
      Waiter w = new Waiter(fiber, edge);
      waiterAllocCount.incrementAndGet();
      fiber.mvarWaiterCache = w;
      fiber.mvarWaiterLive = true;
      return w;
    }
    // Fiber somehow already parked on an MVar wait: fresh fallback, never
    // disturbing the live cached node (preserves FIFO + cancellation).
    waiterAllocCount.incrementAndGet();
    return new Waiter(fiber, edge);
  }

  /**
   * W21-3: release a waiter node after it leaves every queue (wake or
   * unlink). Clears the edge reference so no dead closure leaks
   * (INV-HEAP-002). The Fiber-embedded node stays cached for reuse but
   * unmarked; fallback nodes become garbage. Caller holds the locks.
   *
   * <p>O2R-2: WaitEdge identity is the per-park ABA token, so edges are
   * never cached or rearmed across parks (Wave 29AD reuse retired); the
   * released edge simply becomes garbage once the waiter and any drained
   * message drop it.
   */
  private static void releaseWaiter(Waiter w) {
    Fiber f = w.fiber;
    // Clear the token/edge reference first: zero dead closures.
    w.edge = null;
    if (f.mvarWaiterCache == w) {
      f.mvarWaiterLive = false;
    }
  }

  /**
   * The cell word (W17-4): {@link #EMPTY}, an encoded FULL payload, or a
   * {@link Contended} episode. Volatile: lock-free fast paths use
   * acquire/CAS; all slow-path transitions run under {@link RtsLock#LOCK}
   * (with CAS where a concurrent fast path could interleave).
   */
  private volatile Object state = EMPTY;
  /**
   * Sticky episode cell (W17-HF1): allocated at most once per {@link MVar},
   * on first contention under {@link RtsLock#LOCK}, and reused across
   * uninstall/reinstall episodes. Reuse is ABA-safe: lock-free fast paths
   * only CAS against flat words ({@code EMPTY} or a non-{@link Contended}
   * payload, never a stale episode), and every slow path re-reads {@link
   * #state} under {@link RtsLock#LOCK} before acting on the episode it observes.
   */
  private Contended contended;
  // Wave 7: waiter queues are lazy — an uncontended MVar holds no queue
  // objects at all (each ArrayDeque would otherwise allocate an Object[16]
  // on construction). Queues are allocated on first enqueue via the
  // takeQueue()/putQueue()/readQueue() helpers under RtsLock (Slot 1);
  // every emptiness check is null-safe so the fast paths never allocate.
  private ArrayDeque<Waiter> takeQ;
  private ArrayDeque<Waiter> putQ;
  private ArrayDeque<Waiter> readQ;
  private final List<String> trace;
  /**
   * W30B: per-MVar waiter-edge sequence. Formerly an {@link AtomicLong}
   * allocated on every {@code new MVar()} (8,000 heap objects in {@code
   * exception-catch-unwind} alone); now a plain {@code long} incremented
   * only on the contended slow path in {@link #parkLocked}, which always
   * runs under {@link RtsLock#LOCK} (Slot 1 single-lock),
   * so the increment is mutually excluded exactly like the old
   * {@code getAndIncrement} with zero allocation on uncontended cells.
   */
  private long nextEdge = 1L;
  /** Queue {@link #link} targets under {@link RtsLock#LOCK}. */
  private ArrayDeque<Waiter> linkingInto;
  /** Readers are head-inserted (GHC LIFO among readers). */
  private boolean linkingReader;

  public MVar(List<String> trace) {
    this.trace = trace;
  }

  /**
   * Production ctor: unobserved trace (compiler {@code newMVar#}). The cell logs
   * over the shared {@link StmTxn#NO_TRACE} singleton instead of a per-cell
   * {@code ArrayList}, so unobserved production cells allocate and format nothing.
   */
  public MVar() {
    this(StmTxn.NO_TRACE);
  }

  /** Append one trace event unless this cell runs over {@link StmTxn#NO_TRACE}. */
  private void note(String event) {
    if (trace != StmTxn.NO_TRACE) {
      trace.add(event);
    }
  }

  // ------------------------------------------------------- lazy waiter queues
  //
  // Callers hold RtsLock (Slot 1 single-lock: slow paths only; fast
  // paths never touch the queues by the waiter-free invariant); the queues
  // below are only touched under it, so lazy allocation needs no extra
  // synchronization. Queue
  // entries are removed eagerly on cancel, so a non-empty queue holds only
  // live waiters and poll helpers need no validity filter.

  /** Allocate-on-first-enqueue accessors (caller holds RtsLock). */
  private ArrayDeque<Waiter> takeQueue() {
    if (takeQ == null) {
      takeQ = new ArrayDeque<>();
    }
    return takeQ;
  }

  private ArrayDeque<Waiter> putQueue() {
    if (putQ == null) {
      putQ = new ArrayDeque<>();
    }
    return putQ;
  }

  private ArrayDeque<Waiter> readQueue() {
    if (readQ == null) {
      readQ = new ArrayDeque<>();
    }
    return readQ;
  }

  /** True when at least one reader is queued (null-safe; never allocates). */
  private boolean hasReadWaiters() {
    return readQ != null && !readQ.isEmpty();
  }

  // W284-s5a: the former hasTakeWaiters()/hasPutWaiters()/queuesEmpty()
  // predicates had no callers (every drain check rides queuesEmptyIn
  // below under RtsLock with the episode in hand); retired so the cell
  // carries no dead volatile re-reads.

  /**
   * W29F: episode-aware queue emptiness for callers already holding {@code c}
   * under RtsLock, with no volatile {@code state} re-read at all
   * (the single-waiter slots live on {@code c}
   * itself). Precondition: caller holds RtsLock and {@code state == c}.
   */
  private boolean queuesEmptyIn(Contended c) {
    return (takeQ == null || takeQ.isEmpty())
        && (putQ == null || putQ.isEmpty())
        && (readQ == null || readQ.isEmpty())
        && c.singleTaker == null
        && c.singlePutter == null;
  }

  /**
   * Wrap the current flat state for a waiter episode (caller holds
   * RtsLock). Installs by CAS — never a blind store — so a concurrent
   * lock-free {@code put}/{@code take} that won the word first makes this
   * fail, and the caller re-reads the new flat value instead of
   * overwriting it (zero lost wakeups, zero lost updates). Retries until
   * the install wins or the state is already {@link Contended}. Reuses the
   * sticky {@link #contended} instance: at most one episode object per
   * {@link MVar} lifetime, never one per round.
   */
  private Contended ensureContendedLocked() {
    return ensureContendedLocked(state);
  }

  /**
   * Note [Contended Episode Threading]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Contended slow-path sections (put/take/read miss, put/take park) run
   * under {@link RtsLock#LOCK} and already hold the cell word they just
   * observed there. The observed-word overloads ({@link
   * #ensureContendedLocked(Object)} here, and the {@code known} episode of
   * {@link #parkLocked}) skip one volatile {@code state} re-read (plus the
   * repeated {@code instanceof}) each: the first loop turn (or the park
   * hysteresis reset) consumes the witnessed word instead of reloading it.
   * Strict-alternation 1-to-1 hand-offs pay this on every hop, so the
   * saving lands on the hottest contended path
   * with no new allocation, flag, or queue churn.
   *
   * <p>Safety is the W29F invariant: lock-free fast paths only CAS flat
   * words ({@code EMPTY} or a non-{@link Contended} payload), never a
   * {@link Contended} word, and every episode uninstall ({@link
   * #maybeUninstallLocked}) runs under the same {@link RtsLock#LOCK} the
   * caller already holds — so between the caller's observation and this
   * use the word cannot change shape. An observed {@link Contended} is
   * therefore the live episode (the sticky per-cell instance is the only
   * {@link Contended} this cell ever installs); an observed flat word feeds
   * the identical wrap/CAS/retry loop, whose CAS still guards a concurrent
   * lock-free winner exactly as before (zero lost wakeups or updates,
   * O2T-4). The retry turn re-reads fresh, so a lost CAS converges
   * identically. Ordering, waiter FIFO, trace lines, and bank writes are
   * untouched (INV-RTS-001..004, INV-RTS-004 JMM ordering,
   * INV-STACK-001..005).
   *
   * <p>Episode threading (P0 mvar-cas-opt): the guarantee above extends one
   * step further. Once {@link #ensureContendedLocked(Object)} returns under
   * the held {@link RtsLock#LOCK}, the word IS the returned episode until
   * the lock is released: uninstalls need this lock (held, so none can
   * interleave), and lock-free paths bail on a {@link Contended} word
   * before any CAS or blind store. Three sites consume that directly
   * instead of re-reading the volatile word:
   * <ol>
   *   <li>the {@code takeSlow} empty arm uses the returned episode for the
   *   full-vs-park decision (the sibling put/read slow paths already do —
   *   the re-read was vestigial there);</li>
   *   <li>{@link #parkLocked} stashes its {@code known} episode in {@link
   *   #linkingContended} so {@link #link} skips its volatile {@code state}
   *   re-read on the parking trajectory (same thread, same lock section,
   *   cleared in the {@code finally}); a null stash (any non-park link)
   *   keeps the exact re-read fallback;</li>
   *   <li>the park hysteresis reset ({@code known.emptyHandOffs = 0})
   *   already ran on the episode.</li>
   * </ol>
   * The same-thread, same-lock stash is program order (no JMM race), and
   * every fallback and every waiter-queue, trace-line, and bank-write
   * behavior is unchanged.
   */
  /*
   * Note [B3 Hot-Cold Inline Splits]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * C2/Graal inline budgets are per-compilation: once a hot root (e.g.
   * takeSlow, putSlow) grows past the budget, every remaining callee —
   * however small — compiles as a real call (verified with
   * -XX:+PrintInlining: the episode install, the uninstall counter, the
   * single-slot polls, and the reader broadcast all showed "failed to
   * inline: callee is too large" from those roots). The strict-alternation
   * trajectory executes those callees on every hop, so each split below
   * keeps the hot check (a few bytecodes, always inlined at the call site)
   * inline and outlines its cold tail (episode install, drained-scan
   * uninstall, deque spill, reader broadcast), which runs at most once per
   * episode, park, or reader. Every split is a pure code motion: same lock
   * (all callers hold RtsLock.LOCK), same order, same volatile/CAS
   * operations, same waiter FIFO, same trace lines, same bank writes
   * (INV-RTS-001..004, INV-RTS-004 JMM ordering, INV-STACK-001..005).
   * Zero new flags, zero workload identity anywhere on these paths
   * (INV-QUAL-006).
   *
   * Note [B3 Link Spill Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The contended park entry ({@link #link}, 224 B pre-slice) runs on every
   * contended hand-off, but strict-alternation traffic always hits a
   * single-waiter slot: the deque spill (a second waiter of the same kind,
   * or any reader) runs at most once per multi-waiter episode. The spill
   * ({@link #linkSpillCold}: queue allocation, FIFO position, the
   * write-only {@link #linkingInto} channel) stays outlined so the hot
   * single-slot arms keep their HotSpot C2 inline budget. Pure code motion:
   * same lock (callers hold RtsLock.LOCK), same order, same allocation and
   * FIFO position, same trace lines (none), same bank writes
   * (INV-RTS-001..004, INV-RTS-004 JMM ordering, INV-STACK-001..005).
   * Zero new flags, zero workload identity anywhere on this path
   * (INV-QUAL-006).
   */
  private Contended ensureContendedLocked(Object observed) {
    // See Note [B3 Hot-Cold Inline Splits]: the already-installed hit is
    // the whole steady-state slow path; the install loop below is cold (at
    // most once per episode) and stays outlined.
    Contended c;
    if (observed instanceof Contended cc) {
      c = cc;
    } else {
      c = ensureContendedCold(observed);
    }
    // w294-p07: a queued async-restored value fills an empty episode
    // ahead of the caller's own fill (FIFO; see restorePending).
    if (restorePending != null && !restorePending.isEmpty() && !c.full) {
      serveRestorePendingIn(c);
    }
    return c;
  }

  /**
   * Cold tail of {@link #ensureContendedLocked(Object)}: wrap the flat word
   * and CAS-install the episode, retrying on a concurrent lock-free winner
   * (See Note [Contended Episode Threading] for the safety argument — the
   * CAS still guards every concurrent lock-free publish, and the retry
   * keeps its shape check defensively).
   */
  private Contended ensureContendedCold(Object observed) {
    Object s = observed;
    for (;;) {
      if (s instanceof Contended c) {
        return c;
      }
      Contended c = contended;
      if (c == null) {
        c = new Contended();
        contended = c;
      }
      // Payload before FULL (O2T-4): the volatile {@code full} store
      // happens-after the plain {@code val} store, so any observer that
      // reads {@code full == true} (lock-free {@link #isFull} hints) also
      // happens-after the value it announces; writing the flag first
      // (the previous FULL arm) published FULL over a stale/null payload.
      if (s == EMPTY) {
        c.val = null;
        c.full = false;
      } else {
        c.val = s;
        c.full = true;
      }
      if (STATE.compareAndSet(this, s, c)) {
        c.emptyHandOffs = 0;
        // Sticky W17-HF1 reuse meets W21-3 slots: a reused episode must
        // never carry a stale waiter. Uninstall already scrubbed them
        // (gated on queuesEmptyIn), so these are null here; reset
        // defensively to keep the invariant explicit.
        c.singleTaker = null;
        c.singlePutter = null;
        return c;
      }
      s = state;
    }
  }

  /**
   * Return to the flat word once the queues stay drained past {@link
   * #UNINSTALL_HYSTERESIS} consecutive drained hand-offs (caller holds
   * RtsLock). A stale {@link Contended} observation by a lock-free path
   * only costs a slow-path trip (correctness is re-checked under RtsLock),
   * so a release store suffices. On uninstall the episode is scrubbed
   * ({@code val}/{@code full}/{@code emptyHandOffs} cleared under RtsLock
   * before publication) so no dead closure stays referenced
   * (INV-HEAP-002); no lock-free reader ever reads {@code c.val} outside
   * RtsLock, and {@code c.full} is volatile so the lock-free
   * full/empty observers ({@link #isFull}, the park hints) are race-free
   * (a stale read only costs a slow-path trip, re-verified under RtsLock).
   */
  private void maybeUninstallLocked() {
    Object s = state;
    if (s instanceof Contended c) {
      maybeUninstallLocked(c);
    }
  }

  /**
   * W29F: episode-aware uninstall for callers already holding {@code c} under
   * RtsLock. Skips the redundant volatile {@code state} re-read
   * (callers observed this exact {@code Contended} under the same RtsLock
   * acquisition, and lock-free fast paths never CAS a {@code Contended} word,
   * so the word cannot have changed). Hysteresis, scrubbing, and
   * trace behavior are identical to {@link #maybeUninstallLocked()}.
   *
   * <p>B2 hysteresis-trim: the episode counter gates the queue scan. The
   * scan ({@link #queuesEmptyIn}, five loads plus branches) used to run on
   * every slow-path hand-off, including hot strict-alternation traffic
   * where it always finds drained queues and only bumps the counter. The
   * counter is now bumped first and the scan runs at most once per {@link
   * #UNINSTALL_HYSTERESIS} slow-path ops; the counter still resets on the
   * same schedule (every park in {@link #parkLocked}, every fresh install
   * in {@link #ensureContendedLocked}). Uninstall still requires a drained
   * scan under the same lock, so a busy episode stays sticky exactly as
   * before and returns to the flat word at most {@code UNINSTALL_HYSTERESIS}
   * ops later; that timing is performance-only (no trace line, no bank
   * write, no waiter/FIFO/cancel/async effect — every observer re-verifies
   * under RtsLock or reads the volatile word/full bit). Zero allocation,
   * zero new flags, and no workload identity anywhere on this path
   * (INV-QUAL-006).
   */
  private void maybeUninstallLocked(Contended c) {
    // See Note [B3 Hot-Cold Inline Splits]: the counter gate is the whole
    // steady-state cost; the drained scan + uninstall below runs at most
    // once per UNINSTALL_HYSTERESIS slow-path ops and stays outlined.
    if (++c.emptyHandOffs >= UNINSTALL_HYSTERESIS) {
      uninstallColdLocked(c);
    }
  }

  /**
   * Cold tail of {@link #maybeUninstallLocked(Contended)}: reset the
   * hysteresis, require a drained scan, and publish the flat word.
   * Identical behavior to the pre-split body (same lock, same scrubbing
   * for INV-HEAP-002, same release store, no trace line).
   */
  private void uninstallColdLocked(Contended c) {
    c.emptyHandOffs = 0;
    if (!queuesEmptyIn(c)) {
      return;
    }
    // Wave 302: never strand async-restored values behind a flat EMPTY word
    // (a later lock-free put would jump the FIFO queue). With the queues
    // drained, the head restore publishes FULL here; any remainder stays
    // queued behind that FULL value and is served at the next contended fill.
    if (!c.full) {
      serveRestorePendingIn(c);
    }
    Object flat = c.full ? c.val : EMPTY;
    c.val = null;
    c.full = false;
    // Null here by the queuesEmptyIn() gate above; scrubbed explicitly so
    // the sticky episode (and its waiter edges) never outlives the
    // episode (INV-HEAP-002).
    c.singleTaker = null;
    c.singlePutter = null;
    STATE.setRelease(this, flat);
  }

  /**
   * W29F: episode-aware head poll of the taker queue for callers already
   * holding {@code c} under RtsLock. Identical order to the guarded poll
   * (single slot is the head, deque is the tail) without the redundant
   * volatile {@code state} re-read. Precondition: caller holds RtsLock
   * and {@code state == c}.
   */
  private Waiter pollTakerIn(Contended c) {
    // See Note [B3 Hot-Cold Inline Splits]: the single-waiter slot is the
    // queue head and hits on every strict-alternation hand-off; the deque
    // spill (a second waiter of the same kind) stays outlined.
    Waiter w = c.singleTaker;
    if (w != null) {
      c.singleTaker = null;
      return w;
    }
    return pollTakerDeque();
  }

  /** Cold tail of {@link #pollTakerIn}: FIFO spill deque (caller holds RtsLock). */
  private Waiter pollTakerDeque() {
    return takeQ == null ? null : takeQ.pollFirst();
  }

  /**
   * W29F: episode-aware head poll of the putter queue for callers already
   * holding {@code c} under RtsLock. Same contract as {@link
   * #pollTakerIn}.
   */
  private Waiter pollPutterIn(Contended c) {
    // See Note [B3 Hot-Cold Inline Splits]: mirror of the taker split — the
    // single-waiter slot is the head; the deque spill stays outlined.
    Waiter w = c.singlePutter;
    if (w != null) {
      c.singlePutter = null;
      return w;
    }
    return pollPutterDeque();
  }

  /** Cold tail of {@link #pollPutterIn}: FIFO spill deque (caller holds RtsLock). */
  private Waiter pollPutterDeque() {
    return putQ == null ? null : putQ.pollFirst();
  }

  private boolean unlinkTaker(Fiber fiber, Object token) {
    Object s = state;
    if (s instanceof Contended c && c.singleTaker != null) {
      Waiter w = c.singleTaker;
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        c.singleTaker = null;
        releaseWaiter(w);
        return true;
      }
    }
    return unlinkDeque(takeQ, fiber, token);
  }

  private boolean unlinkPutter(Fiber fiber, Object token) {
    Object s = state;
    if (s instanceof Contended c && c.singlePutter != null) {
      Waiter w = c.singlePutter;
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        c.singlePutter = null;
        releaseWaiter(w);
        return true;
      }
    }
    return unlinkDeque(putQ, fiber, token);
  }

  private static boolean unlinkDeque(ArrayDeque<Waiter> q, Fiber fiber, Object token) {
    if (q == null) {
      return false;
    }
    for (var it = q.iterator(); it.hasNext(); ) {
      Waiter w = it.next();
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        it.remove();
        releaseWaiter(w);
        return true;
      }
    }
    return false;
  }

  private boolean unlinkAnyTaker(Fiber fiber) {
    Object s = state;
    if (s instanceof Contended c && c.singleTaker != null && c.singleTaker.fiber == fiber) {
      Waiter w = c.singleTaker;
      c.singleTaker = null;
      releaseWaiter(w);
      return true;
    }
    return unlinkAnyDeque(takeQ, fiber);
  }

  private boolean unlinkAnyPutter(Fiber fiber) {
    Object s = state;
    if (s instanceof Contended c && c.singlePutter != null && c.singlePutter.fiber == fiber) {
      Waiter w = c.singlePutter;
      c.singlePutter = null;
      releaseWaiter(w);
      return true;
    }
    return unlinkAnyDeque(putQ, fiber);
  }

  private static boolean unlinkAnyDeque(ArrayDeque<Waiter> q, Fiber fiber) {
    if (q == null) {
      return false;
    }
    for (var it = q.iterator(); it.hasNext(); ) {
      Waiter w = it.next();
      if (w.fiber == fiber) {
        it.remove();
        releaseWaiter(w);
        return true;
      }
    }
    return false;
  }

  private static int queueSize(ArrayDeque<Waiter> q) {
    return q == null ? 0 : q.size();
  }

  /** W21-3: deque size plus the fast single slot (caller holds the locks). */
  private int takeQueueSize() {
    int n = queueSize(takeQ);
    Object s = state;
    if (s instanceof Contended c && c.singleTaker != null) {
      n += 1;
    }
    return n;
  }

  /** W21-3: deque size plus the fast single slot (caller holds the locks). */
  private int putQueueSize() {
    int n = queueSize(putQ);
    Object s = state;
    if (s instanceof Contended c && c.singlePutter != null) {
      n += 1;
    }
    return n;
  }

  public boolean isFull() {
    Object s = STATE.getAcquire(this);
    if (s instanceof Contended c) {
      return c.full;
    }
    return s != EMPTY;
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-MVAR-PEEK).
   * Non-consuming peek: the cell value when FULL, else null. Takes
   * {@link RtsLock#LOCK} like the primop paths but appends no trace
   * entry and needs no fiber; never parks. Safe at a GC safe point.
   */
  Object peekTrace() {
    // Slot 1 single-lock: RtsLock alone guards the cell and episode.
    synchronized (RtsLock.LOCK) {
      Object s = state;
      if (s instanceof Contended c) {
        return c.full ? decode(c.val) : null;
      }
      return s == EMPTY ? null : decode(s);
    }
  }

  /**
   * MR-9 / {@code isEmptyMVar#}: empty iff not FULL. Under {@link RtsLock#LOCK}
   * during refill the cell is EMPTY until {@code setRelease(FULL)}, so a locked
   * observer never sees a FULL-without-value transient; unlocked acquire reads
   * see either pre-refill EMPTY or post-publish FULL with value already stored
   * (O2T-4).
   */
  public boolean isEmpty() {
    return !isFull();
  }

  @Override
  public Interruptibility interruptibility() {
    return Interruptibility.INTERRUPTIBLE;
  }

  /** W21-3 park kinds for the fast single-waiter slot. */
  static final int KIND_TAKE = 0;
  static final int KIND_PUT = 1;
  static final int KIND_READ = 2;

  /** W21-3: kind of the in-progress {@link #parkLocked} link (guarded by locks). */
  private int linkingKind = -1;

  /**
   * P0 mvar-cas-opt: stashed episode of the in-progress {@link #parkLocked}
   * link (See Note [Contended Episode Threading]). Set (possibly null, when
   * the park observed no episode) alongside {@link #linkingKind} and cleared
   * in the same {@code finally}; read only by {@link #link} on that same
   * thread under the same {@link RtsLock#LOCK} section, so the stash is
   * program order and never a cross-thread publication.
   */
  private Contended linkingContended;

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    Waiter w = acquireWaiter(fiber, edge);
    // See Note [Contended Episode Threading]: the parking trajectory stashes
    // its witnessed episode in linkingContended (same thread, same lock
    // section), so the link skips the volatile state re-read there. A null
    // stash (any non-park link) keeps the exact re-read fallback.
    Contended c = linkingContended;
    if (c == null) {
      Object s = state;
      c = s instanceof Contended ? (Contended) s : null;
    }
    if (linkingKind == KIND_TAKE
        && c != null
        && c.singleTaker == null
        && (takeQ == null || takeQ.isEmpty())) {
      c.singleTaker = w;
      return;
    }
    if (linkingKind == KIND_PUT
        && c != null
        && c.singlePutter == null
        && (putQ == null || putQ.isEmpty())) {
      c.singlePutter = w;
      return;
    }
    // See Note [B3 Link Spill Budget]: the FIFO spill below runs at most
    // once per multi-waiter episode (strict-alternation traffic always hits
    // a single slot above); it stays outlined so this hot entry keeps its
    // HotSpot C2 inline budget.
    //
    // w188-02: the kind check below keeps the hot take/put arms untouched
    // (both miss on an unknown kind and fall through here with zero extra
    // branches on the armed trajectory). parkLocked always arms the link
    // channel (kind + episode stash) before Fiber.parkResourceLocked reaches
    // this method, so an unknown kind means a direct Fiber.park on this MVar
    // (or a torn park section). Release the acquired waiter first so the
    // fiber cache keeps no live node or stale edge (INV-HEAP-002), then
    // refuse deterministically — the spill below would otherwise NPE on its
    // null channel with the waiter leaked live.
    if (linkingKind != KIND_TAKE && linkingKind != KIND_PUT && linkingKind != KIND_READ) {
      releaseWaiter(w);
      throw linkOutsideParkCold(linkingKind);
    }
    linkSpillCold(w);
  }

  /**
   * Cold refusal for {@link #link} outside a take/put/read park (w188-02).
   * Outlined so the hot link entry keeps no throw construction; the refusal
   * class and message are exact and pinned by the w188 triad.
   */
  private static IllegalStateException linkOutsideParkCold(int kind) {
    return new IllegalStateException("MVar.link outside a take/put/read park (kind=" + kind + ")");
  }

  /**
   * Cold tail of {@link #link} (See Note [B3 Link Spill Budget]): FIFO spill
   * for a second waiter of the same kind, any reader, or the defensive
   * non-park channel. The single slot (when present) is the head, the deque
   * is the tail; readers head-insert (LIFO among readers, tail FIFO
   * overall). Verbatim motion of the pre-split block: same lock (caller
   * holds {@link RtsLock#LOCK}), same queue allocation and FIFO position,
   * same write-only {@link #linkingInto} channel, no trace line, no bank
   * write (INV-RTS-001..004, INV-STACK-001..005).
   */
  private void linkSpillCold(Waiter w) {
    ArrayDeque<Waiter> q;
    if (linkingKind == KIND_TAKE) {
      q = takeQueue();
    } else if (linkingKind == KIND_PUT) {
      q = putQueue();
    } else if (linkingKind == KIND_READ) {
      q = readQueue();
    } else {
      q = linkingInto;
    }
    linkingInto = q;
    if (linkingKind == KIND_READ && linkingReader) {
      q.addFirst(w);
    } else {
      q.addLast(w);
    }
  }

  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    // Must hold RtsLock: async delivery (Fiber.clearBlockForAsync) unlinks
    // without the park/applyWake lock. Reentrant with callers that already hold it.
    // Slot 1 single-lock: RtsLock alone serializes every slow-path section
    // (the retired per-MVar monitor added no exclusion the global lock does
    // not already provide; lock-free fast paths never took either lock).
    // w188-02: the unlink arms below match (fiber, token) by WaitEdge
    // identity; a null token is the non-async wildcard (see Blocker#cancel).
    // A waiter already polled at wake-post is gone from the queues: a late
    // cancel reports LOST and never undoes the applied wake, except the
    // wave-302 hand-off arm above, which restores the unconsumed value.
    // REMOVED always unlinks exactly one live waiter (or restores one
    // handed-off value) and releases its edge (no dead closure survives).
    synchronized (RtsLock.LOCK) {
      if (!unlinkTaker(fiber, token)
          && !unlinkPutter(fiber, token)
          && !unlinkDeque(readQ, fiber, token)
          && !handedOffCancel(fiber, token)) {
        return CancelResult.LOST;
      }
      note("mvar-cancel");
      maybeUninstallLocked();
      return CancelResult.REMOVED;
    }
  }

  // (unlink lives with the lazy-queue helpers above.)

  /**
   * Put. Blocks the fiber when full. Value to put is {@code f.r[1]}.
   *
   * <p>Slot 1 single-lock: the W4-6 per-MVar monitor nesting is retired.
   * Queue emptiness is checked and published under the global lock alone,
   * and every slow-path queue/state section below holds only that lock.
   * Slow-vs-slow exclusion is unchanged (every slow path already held it),
   * and the lock-free fast paths never took either lock, so a fast
   * publish can neither miss a parked waiter nor race another publisher.
   * Any waiter present falls through to the slow path, which preserves
   * the exact GHC hand-off protocol and trace lines.
   */
  public int put(Fiber f) {
    Object v = encode(f.r[1]);
    // W17-4 / W33J lock-free fast path: EMPTY implies waiter-free by the queue
    // invariant, so one CAS (or release store on single mounted capability)
    // publishes value and FULL atomically — no monitor, linearizable under
    // -N1..N. Slow/traced paths are outlined so the hot entry stays well under
    // C2 FreqInlineSize (325B).
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(f)) {
        if (STATE.getOpaque(this) == EMPTY) {
          STATE.setRelease(this, v);
          consumePut(f);
          return Abi.CONTINUE;
        }
      } else if (STATE.compareAndSet(this, EMPTY, v)) {
        consumePut(f);
        return Abi.CONTINUE;
      }
    }
    return putSlow(f, v);
  }

  private int putSlow(Fiber f, Object v) {
    // Slot 1 single-lock: the traced monitor-only pre-claim is deleted —
    // the RtsLock loop below claims flat words first with identical trace
    // lines — and the loop holds only RtsLock (no per-MVar monitor
    // nesting). Slow-vs-slow exclusion is unchanged (every slow path
    // holds RtsLock); lock-free fast paths never took either lock.
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s == EMPTY) {
          // w294-p07: an async-restored value queued ahead of this put
          // fills first (ensure hook); re-read and park behind it.
          if (restorePending != null && !restorePending.isEmpty()) {
            ensureContendedLocked(s);
            continue;
          }
          // Flat empty: claim it, else a concurrent lock-free put won.
          if (STATE.compareAndSet(this, EMPTY, v)) {
            note("mvar-put");
            consumePut(f);
            return Abi.CONTINUE;
          }
          continue;
        }
        Contended c = ensureContendedLocked(s);
        if (!c.full) {
          putIntoEmptyLocked(v, c);
          consumePut(f);
          maybeUninstallLocked(c);
          return Abi.CONTINUE;
        }
        return parkLocked(f, KIND_PUT, false, "mvar-block-put", c);
      }
    }
  }

  private static boolean hasGeneratedReturnFrame(Fiber f) {
    if (f.stackDepthRefs() <= 0) {
      return false;
    }
    Info top = f.topInfo();
    return top != null && top.mvarTakeResumable;
  }

  public int take(Fiber f) {
    // W17-4 / W33J lock-free fast path: a flat FULL word implies waiter-free by
    // the queue invariant, so one CAS (or release store on single mounted
    // capability) takes value and empties atomically. The slow path is one
    // call to the monolithic cold takeSlow (intentionally larger than C2
    // FreqInlineSize so it never inlines here), so the hot entry stays tiny.
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(f)) {
        Object cur = STATE.getOpaque(this);
        if (cur != EMPTY && !(cur instanceof Contended)) {
          STATE.setRelease(this, EMPTY);
          f.r[0] = decode(cur);
          f.r[1] = null;
          return Abi.CONTINUE;
        }
      } else {
        Object cur = STATE.getAcquire(this);
        if (cur != EMPTY && !(cur instanceof Contended) && STATE.compareAndSet(this, cur, EMPTY)) {
          f.r[0] = decode(cur);
          f.r[1] = null;
          return Abi.CONTINUE;
        }
      }
    }
    return takeSlow(f);
  }

  private int takeSlow(Fiber f) {
    // Wave 29AZ: monolithic cold slow path (deliberately larger than C2's
    // 325B FreqInlineSize so HotSpot never inlines it into the hot
    // uncontended take() CAS caller: the monitor block plus the
    // park arms would otherwise inflate register spill and exception tables
    // on the uncontended fast path). Slot 1 single-lock: the traced
    // monitor-only pre-claim is deleted (the RtsLock loop below claims
    // flat words first with identical trace lines) and the loop holds
    // only RtsLock — no per-MVar monitor nesting.
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s == EMPTY) {
          // See Note [Contended Episode Threading]: ensure returns the live
          // episode and the word cannot change shape before the arms below
          // run (same RtsLock section; lock-free paths never touch a
          // Contended word), so the returned episode feeds the full-vs-park
          // decision directly with no volatile re-read — exactly like the
          // sibling put/read slow paths. No retry loop: a concurrent
          // lock-free winner can only have won before ensure returned (its
          // flat word is then wrapped by ensure itself), never after.
          Contended cc = ensureContendedLocked(s);
          if (cc.full) {
            // A lock-free put won the race before the wrap: take it.
            Object raw = decode(cc.val);
            cc.val = null;
            cc.full = false;
            f.r[0] = raw;
            f.r[1] = null;
            note("mvar-take");
            if (cc.singleTaker == null && cc.singlePutter == null) {
              maybeUninstallLocked(cc);
            }
            return Abi.CONTINUE;
          }
          // Note [Handed-off taker recovery on async delivery]
          // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
          // Parking always stages the take resume (next + r[1] = this;
          // r[0] untouched, O2R-1), for every next shape — not only the
          // generated-return-frame shape. The hand-off on the put side
          // transfers ownership at put time exactly as before (cell
          // EMPTY, value pre-delivered in r[0]; see
          // putIntoEmptyLocked), but registers a recovery record: an
          // async exception committed in the wake-to-resume window
          // (throwTo/killThread funnels through Stm.cancel) restores
          // the value to this cell instead of discarding it with the
          // dying fiber's r[0] (the pre-fix loss hung modifyMVar_
          // loops such as throwto003 on an empty cell). A taker that
          // does resume reaches MVarPutResume label 1 first, which
          // drops the record; async delivered after that point lands
          // at the next safe point inside the caller's region (the
          // native order: take already returned its value).
          f.next = MVarPutResume.takeFrame();
          f.r[1] = this;
          return parkLocked(f, KIND_TAKE, false, "mvar-block-take", cc);
        }
        if (s instanceof Contended c) {
          if (!c.full) {
            // See Note [Handed-off taker recovery on async delivery].
            f.next = MVarPutResume.takeFrame();
            f.r[1] = this;
            return parkLocked(f, KIND_TAKE, false, "mvar-block-take", c);
          }
          Object raw = decode(c.val);
          c.val = null;
          c.full = false;
          f.r[0] = raw;
          f.r[1] = null;
          note("mvar-take");
          wakePutterLocked(c);
          if (c.singleTaker == null && c.singlePutter == null) {
            maybeUninstallLocked(c);
          }
          return Abi.CONTINUE;
        }
        // Flat FULL: claim it (a concurrent lock-free take may win first).
        if (STATE.compareAndSet(this, s, EMPTY)) {
          f.r[0] = decode(s);
          f.r[1] = null;
          note("mvar-take");
          serveRestorePendingFlat();
          return Abi.CONTINUE;
        }
      }
    }
  }

  // -------------------------------------------- W10-6 synchronous fast paths
  //
  // Uncontended (and non-blocking waiter-handoff) putMVar#/takeMVar#/
  // readMVar# without the explicit return frame, the 256-slot
  // clearResultBank, the resume install, or the Dispatcher round trip. The
  // Codegen MVar emitter calls these BEFORE pushReturnFrameIfNeeded.
  //
  // INV-HEAP-002: fast-path results are NEVER staged through f.r. Take/read
  // return the payload Object directly on a hit (leaving the caller fiber's
  // f.r bank completely untouched) and FAST_MISS on a miss, so generated
  // code moves the payload straight into a Java local; a continuation that
  // discards the value leaves no stale guest reference behind for
  // resumeSnap()/WeakTrace to trace as a live root. Put returns a boolean
  // hit flag and likewise never touches the caller fiber's f.r bank. Only
  // the woken WAITER fibers' registers are written, exactly as the slow
  // path writes them (MVar.put/take hand-off protocol). Generated code
  // jumps straight to its inline continuation delivery on a hit and falls
  // through to the exact unmodified slow path (frame, clearResultBank,
  // resume, put/take/read) on a miss. FAST_MISS is a dedicated sentinel
  // (never a null-on-miss): Haskell MVar payloads are non-null lifted
  // closures in generated code, but a synthetic test may stage null, and
  // the sentinel keeps the contract total either way.
  //
  // INV-RTS-002: takeMVar#/readMVar#/putMVar# are interruptible only when
  // they block. A hit never blocks, so no delivery is due; the gate below
  // misses whenever any delivery state is armed (fiber-pending async,
  // deferred, skip-poll, or an undrained owner-capability inbox message)
  // or fuel is spent, handing the op to the slow path, which reaches the
  // dispatcher poll promptly.
  // INV-STACK-004: every synchronous step consumes one fuel unit; on
  // exhaustion the gate leaves fuel <= 0 so the slow path yields promptly.
  // INV-HEAP-002: no new roots; waiter wakes reuse the exact slow-path
  // postHandoffWake protocol under the same locks. No frame is pushed and the
  // caller fiber's f.r is never written, so a miss leaves the fiber exactly
  // as found (modulo fuel) for the slow path.

  /**
   * W10-6 miss sentinel for {@link #tryTakeSyncFast} and {@link
   * #tryReadSyncFast}: returned instead of a payload when the fast path
   * cannot complete synchronously. A dedicated object (never null) so a
   * staged null test payload cannot be confused with a miss.
   */
  public static final Object FAST_MISS = new Object();

  /**
   * W10-6 fast-mode flag, committed on (w271-s3a): completes the w263b-02
   * retirement {@link Scheduler#isFastRuntime} already folded, so the
   * sync-fast gate no longer depends on the retired startup property
   * being armed by the launcher (the {@code -cp ghcjvm.rts.Main} lane
   * never arms it). Checking fibers always miss so they keep exercising
   * the exact frame + clearResultBank extent verification.
   */
  private static final boolean FAST_RUNTIME = true;

  /**
   * Gate shared by the three W10-6 fast paths. Miss (false / {@link
   * #FAST_MISS}) falls straight through to the unmodified slow path.
   * Consumes one fuel unit on the way in; when fuel runs out it stays
   * {@code <= 0} (never restored) so the slow path / dispatcher yields
   * promptly on tight non-allocating MVar loops. Every delivery-armed
   * state misses WITHOUT consuming fuel, including an undrained message
   * in the owner capability's inbox (INV-RTS-002: the slow path drains it
   * at the dispatcher boundary instead of letting an inline hit skip it).
   *
   * <p>Wave 29AF: the queued-async probe rides behind the no-async-throw
   * switchpoint (same shape as MaskFrame.finishInline). While no throwTo was
   * ever queued the fiber's pending queue is provably empty — the queue is
   * created only in Fiber.enqueueAsync, which retires the speculation first —
   * so the virtual isEmpty call is skipped with a verdict-identical miss.
   * The deferred leg stays an exact plain read.
   */
  private static boolean fastSyncGate(Fiber f, Capability cap) {
    if (!FAST_RUNTIME || f.checking) {
      return false;
    }
    if (f.deliveringAsync || f.allocLimitEnabled || f.skipAsyncPoll) {
      return false;
    }
    if (f.deferredAsync != null
        || (!RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync())) {
      return false;
    }
    if (inboxPending(f, cap)) {
      return false;
    }
    if (--f.fuel <= 0) {
      return false;
    }
    return true;
  }

  /*
   * Note [W279 Single-Carrier Lane Gate and Opaque Cell Read]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every verified single-carrier branch below (put/take/read, the three
   * synchronous fast paths, tryPut/tryTake/tryRead) now enters through
   * {@link #singleCarrierLane}: the mounted capability's opaque
   * self-equality probe ({@link Capability#isCurrentCarrierOpaque}) runs
   * BEFORE the global {@link RtsSwitchPoints#isSingleCarrierCapability()}
   * registration probe, so a thread that is not the mounted capability's
   * carrier (harness, foreign, cross-scheduler fibers) fails closed to
   * the CAS/locked lanes without paying the switchpoint invoker legs.
   * The conjunction is strictly stronger than either leg alone — the
   * per-capability leg can only route more executions to the exact
   * general path — so the blind {@code setRelease} publishes keep the
   * identical gate premise as before (INV-RTS-002/-004).
   *
   * <p>Inside the verified branch the cell is read with {@code
   * STATE.getOpaque} (a plain load) instead of the volatile {@code
   * STATE.get}: the gate premise is that this thread is the sole possible
   * Haskell writer, so every value it can observe was written by this
   * same thread in program order (or published before this thread
   * started, which thread-start happens-before covers) — a plain load
   * observes it exactly as the volatile load did, and a racy foreign
   * writer is outside the guest contract the blind release store already
   * assumes (See Note [Single-Carrier Identity for Non-CAS MVar/STM Fast
   * Paths] in {@link RtsSwitchPoints}). The multi-capability lanes keep
   * {@code getAcquire} + CAS pairing with the release publishes
   * unchanged (payload-before-FULL, O2T-4), and every slow path re-reads
   * the volatile {@code state} under {@link RtsLock#LOCK} exactly as
   * before, so a lost gate or a miss can never act on an opaque stale
   * word. Effect is purely cost: one fewer acquire fence (ARM64 {@code
   * ldar}) per uncontended single-carrier op on the ping-pong lane.
   */
  private static boolean singleCarrierLane(Fiber f) {
    return singleCarrierLane(f.mountedCap);
  }

  /*
   * Note [W282 Single Witness Capability Load]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three synchronous fast paths ({@link #tryPutSyncFast}, {@link
   * #tryTakeSyncFast}, {@link #tryReadSyncFast}) now read {@code
   * f.mountedCap} once at entry and pass that one witness to both {@link
   * #fastSyncGate(Fiber, Capability)} (its inbox leg) and the lane gate
   * below, instead of reloading the mutable field twice per op (the gate
   * sits between the two loads, so no caller-visible CSE was guaranteed).
   * The witness is strictly stronger, never weaker: gate and lane now
   * judge the same capability the op entered on, and the lane still
   * re-probes that capability's carrier identity plus the global
   * registration at lane time, so the blind-release premise and every
   * VarHandle ordering mode (opaque load / release store on the verified
   * lane, acquire + CAS elsewhere) are byte-identical. No barrier is
   * added or removed (INV-RTS-002/-004); a fiber cannot migrate between
   * the entry load and the lane probe inside one primop (migration is a
   * dispatcher-boundary act), and even a hypothetical raced remount only
   * fails the carrier-identity leg closed toward the CAS/locked lanes.
   */
  /*
   * Note [W288 Fused Carrier Probe and CAS-First Try-Put]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The lane gate loads {@code Thread.currentThread()} once here and
   * compares it against the capability's opaque carrier word directly
   * ({@link Capability#carrierOpaque}, same package), instead of
   * paying a second {@code currentThread()} load inside
   * {@link Capability#isCurrentCarrierOpaque}. The global registration
   * leg ({@link RtsSwitchPoints#isSingleCarrierCapability}) is still
   * evaluated conjunctively afterwards and unchanged, so the gate
   * verdict is identical on every thread and the blind-release
   * premise is byte-identical (INV-RTS-002/-004: no barrier added or
   * removed, bind/unbind untouched).
   *
   * <p>The multi-capability try-put lanes ({@link #tryPutSyncFast},
   * {@link #tryPut}, {@link #tryPutDirect}) now CAS-first: the CAS
   * itself witnesses {@code EMPTY}, so the uncontended hit pays one
   * volatile RMW instead of an acquire load plus the CAS. Only a CAS
   * miss re-reads the word with {@code getAcquire} to classify flat
   * FULL (fail) versus {@link Contended} (locked hand-off/hint); a
   * stale classification can only route to the exact locked slow
   * path, which re-verifies under {@link RtsLock#LOCK}, so ordering
   * (payload-before-FULL, O2T-4), waiter FIFO, trace lines, and bank
   * writes are unchanged. The single-carrier lanes keep opaque load +
   * release store, and every take/read lane keeps its pairings.
   */
  private static boolean singleCarrierLane(Capability c) {
    if (c == null) {
      return false;
    }
    Thread self = Thread.currentThread();
    return c.carrierOpaque() == self && RtsSwitchPoints.isSingleCarrierCapability();
  }

  /**
   * Whether the fiber's owner capability has an undrained inbox message
   * (same volatile-flag read as the dispatcher's fast path in {@link
   * Dispatcher}, {@link Fiber#tryEnterDirect} and {@link ListOps}; false
   * when the fiber has no scheduler or names no live capability). A posted
   * {@code MessageThrowTo} sitting in the capability inbox must drain
   * through the slow/dispatcher boundary, never be skipped by an inline
   * MVar hit.
   */
  private static boolean inboxPending(Fiber f) {
    return inboxPending(f, f.mountedCap);
  }

  /** W282 single-witness form of {@link #inboxPending(Fiber)} (see Note [W282 Single Witness Capability Load]). */
  private static boolean inboxPending(Fiber f, Capability c) {
    return c != null ? c.inboxPending : inboxPendingSlow(f);
  }

  private static boolean inboxPendingSlow(Fiber f) {
    Scheduler s = f.scheduler;
    if (s == null) {
      return false;
    }
    int id = f.capId;
    if (id < 0 || id >= s.caps.size()) {
      return false;
    }
    return s.caps.get(id).inboxPending;
  }

  /**
   * Synchronous fast put: empty cell with no waiters publishes lock-free
   * (same shape as {@link #put}); an empty cell with
   * queued readers/takers takes the same non-blocking waiter hand-off as
   * the slow path (wake readers, hand to at most one taker, else publish),
   * under {@link RtsLock#LOCK} alone (Slot 1 single-lock). The caller
   * fiber's frame and result bank are left completely untouched (the value
   * arrives via {@code v}, read from the caller's local, never staged
   * through or cleared from the bank); only woken waiter fibers' registers
   * are written, exactly as the slow path writes them. A full cell misses
   * (the slow path parks).
   *
   * @param v the value to put (read from the caller's local, not f.r[1], so
   *     the fast path never stages through or clears the result bank)
   */
  public boolean tryPutSyncFast(Fiber f, Object v) {
    Capability cap = f.mountedCap;
    if (!fastSyncGate(f, cap)) {
      return false;
    }
    Object ev = encode(v);
    // W17-4 / W33J / W33M lock-free claim + fast-miss bailout; traced and
    // contended hand-off paths are outlined so the hot entry stays far below
    // C2 FreqInlineSize (325B). Returning false on flat FULL (or single-cap
    // Contended.full) skips acquiring RtsLock twice before put() parks.
    // Wave 43 (P2 mvar/thread-ring): the witnessed cell word is handed to the
    // slow path so the contended hand-off avoids a second volatile STATE
    // re-read per hop (a null witness means "probe fresh": traced cells).
    Object hint = null;
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(cap)) {
        Object cur = STATE.getOpaque(this);
        if (cur == EMPTY) {
          STATE.setRelease(this, ev);
          return true;
        }
        if (!(cur instanceof Contended) || ((Contended) cur).full) {
          return false;
        }
        hint = cur;
      } else {
        // See Note [W288 Fused Carrier Probe and CAS-First Try-Put]:
        // the CAS witnesses EMPTY on the hit; only a miss re-reads to
        // classify flat FULL (fail) versus Contended (hint).
        if (STATE.compareAndSet(this, EMPTY, ev)) {
          return true;
        }
        Object cur = STATE.getAcquire(this);
        if (cur != EMPTY && !(cur instanceof Contended)) {
          return false;
        }
        hint = cur instanceof Contended ? cur : null;
      }
    }
    return tryPutSyncSlow(ev, hint);
  }

  /**
   * Wave 29W park hint for {@link #tryPutSyncSlow}: when the volatile cell
   * word shows a FULL contended episode, a put will park (a concurrent take
   * that lands first is re-checked by the slow path, which then publishes
   * instead of parking — no lost wakeup). Returning false here skips one
   * {@link RtsLock#LOCK} trip on the multi-cap park path. The hint
   * reads only the volatile word and the episode {@code full} bit (same
   * racy-observer pattern as {@link #isFull}); a stale read merely sends the
   * op down the exact slow path, which re-verifies under RtsLock, so
   * fairness, waiter order, cancel, reachability, and trace lines are
   * unchanged. Fires only on untraced multi-cap probes: single-cap callers
   * decide FULL-vs-handoff before reaching the outline, and traced cells
   * keep the locked decision trip.
   *
   * <p>Wave 43: the caller may witness the word it already observed on the
   * same trajectory (non-null {@code hint}) instead of paying a second
   * volatile re-read per contended hand-off. The witness is advisory only —
   * a stale word merely routes to the exact locked section, which re-reads
   * under RtsLock — and on the mounted single-carrier trajectory no
   * concurrent Haskell mutator can interleave between the two reads, so the
   * witness is exact there.
   */
  private boolean putParkHinted(Object hint) {
    if (trace != StmTxn.NO_TRACE) {
      return false;
    }
    Object s = hint != null ? hint : STATE.getAcquire(this);
    return s instanceof Contended c && c.full;
  }

  /**
   * Wave 29W park hint for {@link #tryTakeSyncSlow}: mirror of {@link
   * #putParkHinted}. A take from an EMPTY flat cell or an empty contended
   * episode will park (a concurrent put that lands first is re-checked by
   * the slow path, which then takes instead of parking). A FULL flat cell or
   * a full episode may complete inline, so those still take the locked trip.
   * Same miss-is-safe contract as the put hint; a non-null {@code hint} is
   * the caller's witnessed word on the same trajectory (Wave 43), advisory
   * exactly like the fresh probe.
   */
  private boolean takeParkHinted(Object hint) {
    if (trace != StmTxn.NO_TRACE) {
      return false;
    }
    Object s = hint != null ? hint : STATE.getAcquire(this);
    return s == EMPTY || (s instanceof Contended c && !c.full);
  }

  private boolean tryPutSyncSlow(Object ev, Object hint) {
    // Slot 1 single-lock: the traced monitor-only pre-claim is deleted (the
    // RtsLock loop below claims flat words first with identical trace
    // lines); the loop holds only RtsLock.
    if (putParkHinted(hint)) {
      // Slow put() re-checks under RtsLock: a take that emptied
      // the cell in between publishes instead of parking (zero lost wakeup,
      // identical trace lines — the probe emits none on this path).
      return false;
    }
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s == EMPTY) {
          // Wave 302: an async-restored value queued ahead of this try-put
          // fills first (FIFO, mirror of tryPutSlow); never jump it via CAS.
          if (restorePending != null && !restorePending.isEmpty()) {
            ensureContendedLocked(s);
            continue;
          }
          if (STATE.compareAndSet(this, EMPTY, ev)) {
            note("mvar-put");
            return true;
          }
          continue;
        }
        Contended c = ensureContendedLocked(s);
        if (!c.full) {
          putIntoEmptyLocked(ev, c);
          maybeUninstallLocked(c);
          return true;
        }
        return false;
      }
    }
  }

  /**
   * Synchronous fast take: full cell with no waiters (or, under the lock,
   * with a refillable putter) completes without parking. Returns the
   * payload directly, leaving the caller fiber's f.r bank completely
   * untouched (INV-HEAP-002: generated code moves the payload straight into
   * a Java local). Only woken waiter fibers' registers are written, exactly
   * as the slow path writes them. An empty cell (or an armed gate) misses
   * with {@link #FAST_MISS}.
   */
  public Object tryTakeSyncFast(Fiber f) {
    Capability cap = f.mountedCap;
    if (!fastSyncGate(f, cap)) {
      return FAST_MISS;
    }
    // W17-4 / W33J / W33M lock-free claim + fast-miss bailout; traced and
    // contended refill paths are outlined so the hot entry stays far below C2
    // FreqInlineSize (325B). Returning FAST_MISS on EMPTY (or single-cap
    // !Contended.full) skips acquiring RtsLock twice before take() parks.
    // Wave 43 (P2 mvar/thread-ring): like the put path, the witnessed cell
    // word travels to the slow path so the contended refill avoids a second
    // volatile STATE re-read per hop (null witness: traced cells).
    Object hint = null;
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(cap)) {
        Object cur = STATE.getOpaque(this);
        if (cur == EMPTY) {
          return FAST_MISS;
        }
        if (cur instanceof Contended c) {
          if (!c.full) {
            return FAST_MISS;
          }
          hint = cur;
        } else {
          STATE.setRelease(this, EMPTY);
          return decode(cur);
        }
      } else {
        Object cur = STATE.getAcquire(this);
        if (cur == EMPTY) {
          return FAST_MISS;
        }
        if (!(cur instanceof Contended) && STATE.compareAndSet(this, cur, EMPTY)) {
          return decode(cur);
        }
        hint = cur;
      }
    }
    return tryTakeSyncSlow(hint);
  }

  private Object tryTakeSyncSlow(Object hint) {
    // Slot 1 single-lock: the traced monitor-only pre-claim
    // (tryTakeSyncSlowTraced) is deleted — the RtsLock loop below claims
    // flat words first with identical trace lines; the loop holds only
    // RtsLock.
    if (takeParkHinted(hint)) {
      // Slow take() re-checks under RtsLock: a put that filled
      // the cell in between is taken instead of parking (zero lost wakeup,
      // identical trace lines — the probe emits none on this path).
      return FAST_MISS;
    }
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s instanceof Contended c) {
          if (!c.full) {
            return FAST_MISS;
          }
          Object raw = decode(c.val);
          c.val = null;
          c.full = false;
          note("mvar-take");
          wakePutterLocked(c);
          maybeUninstallLocked(c);
          return raw;
        }
        if (s == EMPTY) {
          return FAST_MISS;
        }
        if (STATE.compareAndSet(this, s, EMPTY)) {
          note("mvar-take");
          return decode(s);
        }
      }
    }
  }

  /**
   * Synchronous fast read: a full cell completes without consuming and
   * without disturbing any queued waiters (same as the slow path, which
   * also returns CONTINUE on FULL under the lock). Returns the payload
   * directly, leaving the caller fiber's f.r bank completely untouched
   * (INV-HEAP-002). An empty cell (or an armed gate) misses with {@link
   * #FAST_MISS}.
   */
  public Object tryReadSyncFast(Fiber f) {
    Capability cap = f.mountedCap;
    if (!fastSyncGate(f, cap)) {
      return FAST_MISS;
    }
    // W17-4 / W33J / W33M lock-free read on flat FULL; fast-miss on EMPTY or
    // single-cap !Contended.full; contended FULL delegates to tryReadSyncSlow
    // without disturbing queued putters.
    if (trace == StmTxn.NO_TRACE) {
      boolean single = singleCarrierLane(cap);
      Object cur = single ? STATE.getOpaque(this) : STATE.getAcquire(this);
      if (cur == EMPTY) {
        return FAST_MISS;
      }
      if (!(cur instanceof Contended)) {
        return decode(cur);
      }
      if (single) {
        // W281-s4d: sole-writer lane reads the episode payload directly
        // (val written before the volatile full store, same premise as the
        // flat getOpaque read above); reads never consume or wake, so no
        // RtsLock trip is needed. Multi-cap contended reads stay locked.
        Contended c = (Contended) cur;
        return c.full ? decode(c.val) : FAST_MISS;
      }
    }
    return tryReadSyncSlow();
  }

  private Object tryReadSyncSlow() {
    // Slot 1 single-lock: reads never consume, but the cell word and the
    // episode fields are now guarded by RtsLock alone, so the whole read
    // takes it (never the retired per-MVar monitor).
    synchronized (RtsLock.LOCK) {
      Object s = state;
      if (s instanceof Contended c) {
        if (c.full) {
          note("mvar-read");
          return decode(c.val);
        }
        return FAST_MISS;
      }
      if (s != EMPTY) {
        note("mvar-read");
        return decode(s);
      }
      return FAST_MISS;
    }
  }

  public int read(Fiber f) {
    // W17-4 / W33J lock-free read: a flat FULL word is waiter-free by the queue
    // invariant. Reads never consume, so concurrent fast readers each observe
    // the same published payload.
    if (trace == StmTxn.NO_TRACE) {
      boolean single = singleCarrierLane(f);
      Object cur = single ? STATE.getOpaque(this) : STATE.getAcquire(this);
      if (cur != EMPTY && !(cur instanceof Contended)) {
        f.r[0] = decode(cur);
        f.r[1] = null;
        return Abi.CONTINUE;
      }
      // W281-s4d: single-carrier contended-FULL reads deliver payload
      // directly (see tryReadSyncFast); never consumes or wakes.
      if (single && cur instanceof Contended c && c.full) {
        f.r[0] = decode(c.val);
        f.r[1] = null;
        return Abi.CONTINUE;
      }
    }
    return readSlow(f);
  }

  private int readSlow(Fiber f) {
    // Slot 1 single-lock: the W35B monitor-only pre-read is deleted — the
    // RtsLock section below delivers flat FULL words first with identical
    // trace lines and bank writes — and the section holds only RtsLock.
    synchronized (RtsLock.LOCK) {
      Object s = state;
      if (s instanceof Contended c) {
        if (c.full) {
          f.r[0] = decode(c.val);
          f.r[1] = null;
          note("mvar-read");
          return Abi.CONTINUE;
        }
      } else if (s != EMPTY) {
        f.r[0] = decode(s);
        f.r[1] = null;
        note("mvar-read");
        return Abi.CONTINUE;
      }
      // A lock-free put may have won CAS(EMPTY -> v) after our read, so
      // re-check the wrapped state (mirrors take()'s post-install
      // re-check): a full cell delivers directly instead of parking.
      Contended c = ensureContendedLocked(s);
      if (c.full) {
        f.r[0] = decode(c.val);
        f.r[1] = null;
        note("mvar-read");
        return Abi.CONTINUE;
      }
      if (f.next == ContinueResume.frame() && hasGeneratedReturnFrame(f)) {
        // O2R-1: park stages next + r[1] only; r[0] untouched (see takeSlow).
        f.next = MVarPutResume.readFrame();
        f.r[1] = this;
      }
      return parkLocked(f, KIND_READ, true, "mvar-block-read", c);
    }
  }

  // --------------------------------- verified-window miss entries (W44)
  //
  // Post-probe slow entries for the codegen synchronous fast paths
  // ({@link #tryTakeSyncFast}, {@link #tryPutSyncFast}, {@link
  // #tryReadSyncFast}). The emitter calls these — instead of {@link #take},
  // {@link #put}, {@link #read} — exactly when its inline probe already
  // witnessed a non-takeable (EMPTY or contended-non-full) respectively
  // non-puttable word on the verified single-carrier window (no safepoint,
  // lock, or allocation between the probe and this call, and on the
  // single carrier no other Haskell thread can interleave, so the witness
  // is exact there). They skip the optimistic pre-lock claim the entry
  // would repeat and go straight to the slow path, which re-verifies every
  // state transition under {@link RtsLock#LOCK} alone (Slot 1 single-lock)
  // and therefore handles every cell state — including a word that changed
  // after a stale multi-capability witness — exactly like the full entry,
  // only without the redundant pre-lock probe. Total and safe to call for
  // any state; a direct call without a preceding probe merely skips an
  // optimization attempt, never verification. Zero allocation (the slow
  // paths already reuse waiter edges and lazy queues), zero new flags, no
  // benchmark-specific behavior: every MVar user observes the same
  // protocol, only with one fewer volatile read plus carrier probe on the
  // verified miss path.
  //
  // INV-RTS-001..004, INV-STACK-*: the slow paths reached here are the
  // exact unmodified takeSlow/putSlow/readSlow (same locks, same waiter
  // queues, same handoff protocol, same park/BLOCKED publication, same
  // trace lines), so scheduling, masking, async delivery, and stack
  // discipline are unchanged; only the redundant pre-lock read is gone.

  /**
   * Slow take after a verified sync-fast miss. Skips {@link #take}'s
   * optimistic pre-lock claim; correct for every cell state.
   */
  public int takeMiss(Fiber f) {
    return takeSlow(f);
  }

  /**
   * Slow put after a verified sync-fast miss. Encodes {@code f.r[1]} exactly
   * like {@link #put}, then skips its optimistic pre-lock claim; correct for
   * every cell state.
   */
  public int putMiss(Fiber f) {
    return putSlow(f, encode(f.r[1]));
  }

  /**
   * Slow read after a verified sync-fast miss. Skips {@link #read}'s
   * optimistic pre-lock read; correct for every cell state.
   */
  public int readMiss(Fiber f) {
    return readSlow(f);
  }

  public int tryPut(Fiber f) {
    Object v = encode(f.r[1]);
    // W17-4 / W33J / W33M lock-free claim + flat-FULL fast fail.
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(f)) {
        Object cur = STATE.getOpaque(this);
        if (cur == EMPTY) {
          STATE.setRelease(this, v);
          consumePut(f);
          f.w[0] = 1;
          return Abi.CONTINUE;
        }
        if (!(cur instanceof Contended)) {
          consumePut(f);
          f.w[0] = 0;
          return Abi.CONTINUE;
        }
      } else {
        // See Note [W288 Fused Carrier Probe and CAS-First Try-Put]:
        // CAS witnesses EMPTY on the hit; only a miss re-reads to
        // classify flat FULL (fail 0) versus Contended/raced-EMPTY
        // (locked slow path, which re-verifies under RtsLock).
        if (STATE.compareAndSet(this, EMPTY, v)) {
          consumePut(f);
          f.w[0] = 1;
          return Abi.CONTINUE;
        }
        Object cur = STATE.getAcquire(this);
        if (cur != EMPTY && !(cur instanceof Contended)) {
          consumePut(f);
          f.w[0] = 0;
          return Abi.CONTINUE;
        }
      }
    }
    return tryPutSlow(f, v);
  }

  private int tryPutSlow(Fiber f, Object v) {
    tryPutCore(f, v);
    return Abi.CONTINUE;
  }

  // The owner of a pending hs_try_putmvar has no producer fiber.
  // Reuse the locked tryPut path so restores, traces and waiter handoff
  // have exactly the same ordering. Only a staged put writes a result.
  private void tryPutCore(Fiber f, Object v) {
    // Slot 1 single-lock: the W35B monitor-only pre-claim is deleted (the
    // RtsLock loop below claims flat words first with identical trace
    // lines and bank writes); the loop holds only RtsLock.
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s == EMPTY) {
          // w294-p07: serve an async-restored value ahead of this put.
          if (restorePending != null && !restorePending.isEmpty()) {
            ensureContendedLocked(s);
            continue;
          }
          if (STATE.compareAndSet(this, EMPTY, v)) {
            if (f != null) {
              consumePut(f);
              f.w[0] = 1;
            }
            note("mvar-try-put");
            return;
          }
          continue;
        }
        // Flat FULL (or a Contended word that lost its shape race): wrap
        // into the episode exactly like the pre-Slot-1 locked loop, so a
        // concurrent lock-free take that lands first is observed on retry
        // instead of failing spuriously over a value that is gone.
        Contended c = ensureContendedLocked(s);
        if (!c.full) {
          putIntoEmptyLocked(v, c);
          if (f != null) {
            consumePut(f);
            f.w[0] = 1;
          }
          note("mvar-try-put");
          maybeUninstallLocked(c);
          return;
        }
        if (f != null) {
          consumePut(f);
          f.w[0] = 0;
        }
        note("mvar-try-put-fail");
        return;
      }
    }
  }

  /**
   * Wave 29E direct un-staged {@code tryPutMVar#}: the value arrives as
   * {@code rawVal} (read from the caller's Java local, never staged through
   * {@code f.r[1]}), and the 1/0 flag returns on the operand stack (never
   * through {@code f.w[0]}). The uncontended {@code NO_TRACE} CAS publishes
   * with zero {@code clearResultBank} and zero {@code f.r[]}/{@code f.w[]}
   * touches (not even {@code consumePut}: nothing was staged, and the
   * payload now lives in the cell itself). Any other state delegates to
   * the exact {@link #tryPut} logic (staging {@code f.r[1]} first, since
   * the bank is scratch at a primop call site), so the slow path keeps the
   * identical trace lines and hand-off protocol.
   */
  public long tryPutDirect(Fiber f, Object rawVal) {
    Object v = encode(rawVal);
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(f)) {
        Object cur = STATE.getOpaque(this);
        if (cur == EMPTY) {
          STATE.setRelease(this, v);
          return 1L;
        }
        if (!(cur instanceof Contended)) {
          return 0L;
        }
      } else {
        // See Note [W288 Fused Carrier Probe and CAS-First Try-Put].
        if (STATE.compareAndSet(this, EMPTY, v)) {
          return 1L;
        }
        Object cur = STATE.getAcquire(this);
        if (cur != EMPTY && !(cur instanceof Contended)) {
          return 0L;
        }
      }
    }
    f.r[1] = rawVal;
    tryPut(f);
    return f.w[0];
  }

  void tryPutValue(Object rawVal) {
    tryPutCore(null, encode(rawVal));
  }

  public int tryTake(Fiber f) {
    // W17-4 / W33J lock-free claim (uncontended production cells only; an EMPTY
    // pre-check skips the wasted RMW on the empty path).
    if (trace == StmTxn.NO_TRACE) {
      if (singleCarrierLane(f)) {
        Object cur = STATE.getOpaque(this);
        if (cur == EMPTY) {
          f.w[0] = 0;
          return Abi.CONTINUE;
        }
        if (!(cur instanceof Contended)) {
          STATE.setRelease(this, EMPTY);
          f.r[0] = decode(cur);
          f.w[0] = 1;
          return Abi.CONTINUE;
        }
      } else {
        Object cur = STATE.getAcquire(this);
        if (cur == EMPTY) {
          f.w[0] = 0;
          return Abi.CONTINUE;
        }
        if (!(cur instanceof Contended) && STATE.compareAndSet(this, cur, EMPTY)) {
          f.r[0] = decode(cur);
          f.w[0] = 1;
          return Abi.CONTINUE;
        }
      }
    }
    return tryTakeSlow(f);
  }

  /**
   * Note [W42 Capability Inline Budget]
   *
   * <p>Wave 42 Pass 3 (HotMethodOutliner): the two editable in-scope methods
   * over HotSpot C2 {@code FreqInlineSize} (325 B) were {@code tryTakeSlow}
   * (332 B) and {@code StmTxn.reset} (360 B). {@code takeSlow} (473 B) is
   * deliberately monolithic cold: it must stay above the inline budget so C2
   * never inlines it into the uncontended {@code take} CAS fast path
   * (INV-STACK-004: the park/block arms live out of line). {@code
   * Capability.drainInbox} (42 B) and every {@code Stack} method were already
   * under budget; the blackhole-claim/stack-push fast paths live in {@code
   * Thunk}/{@code Fiber}, untouched by this pass.
   *
   * <p>Slot 1 single-lock: the volatile-gated monitor-only pre-claim
   * ({@code tryTakePreClaimSlow}) is deleted — the RtsLock loop below
   * decides flat words first with identical trace lines and bank writes —
   * and every remaining section holds only {@link RtsLock#LOCK}. The
   * contended-FULL take with its putter-refill wake stays outlined in
   * {@code takeFullContendedLocked} (caller holds RtsLock), so JMM
   * VarHandle ordering (acquire/CAS/release), waiter FIFO, zero lost
   * wakeups (O2T-4), and {@code INV-RTS-001..004} /
   * {@code INV-STACK-001..005} are unchanged.
   */
  private int tryTakeSlow(Fiber f) {
    // See Note [W42 Capability Inline Budget]: the contended-FULL wake arm
    // stays outlined so this method stays under C2 FreqInlineSize (325B).
    synchronized (RtsLock.LOCK) {
      for (;;) {
        Object s = state;
        if (s == EMPTY) {
          f.w[0] = 0;
          note("mvar-try-take-fail");
          return Abi.CONTINUE;
        }
        if (s instanceof Contended c) {
          if (!c.full) {
            f.w[0] = 0;
            note("mvar-try-take-fail");
            return Abi.CONTINUE;
          }
          takeFullContendedLocked(f, c);
          return Abi.CONTINUE;
        }
        if (STATE.compareAndSet(this, s, EMPTY)) {
          f.r[0] = decode(s);
          f.w[0] = 1;
          note("mvar-take");
          serveRestorePendingFlat();
          return Abi.CONTINUE;
        }
      }
    }
  }

  /**
   * See Note [W42 Capability Inline Budget].
   *
   * <p>Cold FULL-take arm of {@link #tryTakeSlow}: consume the episode value
   * and refill from the oldest queued putter (GHC PerformPut, cell stays
   * FULL). Caller holds {@link RtsLock#LOCK} (Slot 1 single-lock: the
   * retired per-MVar monitor is no longer taken); order, trace lines, and
   * bank writes are identical to the pre-outline block.
   */
  private void takeFullContendedLocked(Fiber f, Contended c) {
    f.r[0] = decode(c.val);
    c.val = null;
    c.full = false;
    f.w[0] = 1;
    note("mvar-take");
    wakePutterLocked(c);
    maybeUninstallLocked(c);
  }

  /**
   * MR-9 {@code tryReadMVar#}: observe without consuming. Flag {@code 1} and
   * {@code f.r[0]=value} when FULL; flag {@code 0} when EMPTY (no park).
   */
  public int tryRead(Fiber f) {
    // W17-4 / W33J lock-free read (uncontended production cells only).
    if (trace == StmTxn.NO_TRACE) {
      boolean single = singleCarrierLane(f);
      Object cur = single
          ? STATE.getOpaque(this)
          : STATE.getAcquire(this);
      if (cur != EMPTY && !(cur instanceof Contended)) {
        f.r[0] = decode(cur);
        f.w[0] = 1;
        return Abi.CONTINUE;
      }
      if (cur == EMPTY) {
        f.w[0] = 0;
        return Abi.CONTINUE;
      }
      // W282-s5b: single-carrier contended-FULL reads deliver the payload
      // directly (same sole-writer premise and volatile {@code full} read
      // as {@link #read} / {@link #tryReadSyncFast}; reads never consume
      // or wake, so no RtsLock trip). Multi-cap contended reads stay on
      // the locked slow path below.
      if (single && cur instanceof Contended c && c.full) {
        f.r[0] = decode(c.val);
        f.w[0] = 1;
        return Abi.CONTINUE;
      }
    }
    return tryReadSlow(f);
  }

  private int tryReadSlow(Fiber f) {
    // Slot 1 single-lock: the traced monitor-only pre-read is deleted —
    // the RtsLock section below decides flat words first with identical
    // trace lines and bank writes — and the section holds only RtsLock.
    synchronized (RtsLock.LOCK) {
      Object s = state;
      if (s instanceof Contended c) {
        if (c.full) {
          f.r[0] = decode(c.val);
          f.w[0] = 1;
          note("mvar-try-read");
          return Abi.CONTINUE;
        }
      } else if (s != EMPTY) {
        f.r[0] = decode(s);
        f.w[0] = 1;
        note("mvar-try-read");
        return Abi.CONTINUE;
      }
      f.w[0] = 0;
      note("mvar-try-read-fail");
      return Abi.CONTINUE;
    }
  }

  /**
   * GHC put-into-empty hand-off under lock. Serve all queued readers, then at
   * most one taker. A served taker owns the value at put time (cell stays
   * EMPTY, value pre-delivered in its r[0]) backed by a recovery record
   * (See Note [Handed-off taker recovery on async delivery]); with no
   * taker the value publishes FULL (O2T-4).
   *
   * <p>w188-02 fairness order (pinned by the w188 triad — do not reorder):
   * readers broadcast first ({@link #wakeAll} polls the read deque head-first;
   * readers parked head-inserted, so the youngest queued reader wakes first
   * and every queued reader observes the same value without consuming it),
   * then at most one taker ({@link #pollTakerIn} polls the single slot head
   * first, then the tail FIFO deque, so the longest-waiting taker wins).
   * Waking the taker first would hand the value away and leave the broadcast
   * observing an EMPTY cell (spurious re-parks); publishing before the taker
   * poll would strand a queued taker behind a FULL cell it must immediately
   * re-contend. The broadcast-then-single-taker sequence below is the only
   * order that keeps every waiter reachable in one hand-off.
   */
  private void putIntoEmptyLocked(Object encodedV, Contended c) {
    Object raw = decode(encodedV);
    // See Note [B3 Hot-Cold Inline Splits]: readers are absent on the
    // strict-alternation trajectory (and rare generally); skip the
    // broadcast call outright when no reader queue exists. wakeAll keeps
    // its own null check (defensive; same verdict), so the guarded and
    // unguarded shapes coincide exactly.
    if (readQ != null) {
      wakeAll(readQ, raw);
    }
    Waiter taker = pollTakerIn(c);
    if (taker != null) {
      // See Note [Handed-off taker recovery on async delivery]:
      // ownership transfers now (cell stays EMPTY, r[0] pre-delivered
      // and the pending slot consumed exactly as the pre-fix hand-off
      // did), backed by a recovery record an async delivery in the
      // wake-to-resume window restores via recoverHandedOff. Direct
      // refs write + plain wake (no maybeDirectResume): the taker
      // must pass through MVarPutResume label 1, which drops the
      // record exactly once when it resumes. Readers above keep
      // their direct r[0] delivery: they never consume, and the
      // no-taker publish below backs their copy.
      note("mvar-put");
      taker.fiber.writeHandoffRefs01(raw, null);
      noteHandedOff(taker.fiber, this, encodedV);
      postWake(taker);
      releaseWaiter(taker);
      note("mvar-wake");
      c.val = null;
      c.full = false;
      return;
    }
    // The payload IS the word: encoded value and FULL install atomically.
    c.val = encodedV;
    c.full = true;
    note("mvar-put");
  }

  /**
   * After a successful take (cell EMPTY). Refill from the oldest putter and
   * leave FULL (GHC PerformPut), or leave EMPTY if none. Under the lock,
   * takeQ/readQ are empty whenever the cell was FULL, so this only wakes the
   * putter.
   */
  private void wakePutterLocked(Contended c) {
    // w294-p07: an async-restored value queued ahead of the putter
    // refills first; the putter stays queued behind it.
    if (restorePending != null && !restorePending.isEmpty() && !c.full) {
      serveRestorePendingIn(c);
      if (c.full) {
        return;
      }
    }
    Waiter putter = pollPutterIn(c);
    if (putter == null) {
      return;
    }
    // W14-2: the putter is parked (possibly unmounted); read its staged
    // payload through the handoff lane, never capability scratch.
    Object pv = putter.fiber.readHandoffRef(1);
    // The payload IS the word (encoded; RtsLock excludes slow-path
    // takers, and lock-free takers fail on Contended until uninstall).
    c.val = encode(pv);
    c.full = true;
    note("mvar-put");
    note("mvar-wake-put");
    // The VOID put has completed. Consume its explicit pending operation
    // before publishing the existing wake; unlike take/read it has no r[0]
    // result. Cancellation that won earlier never reaches this queue entry.
    consumePut(putter.fiber);
    postWake(putter);
    releaseWaiter(putter);
  }

  /** Caller holds RtsLock; null r[0] is the put-resume completion marker. */
  private static void consumePut(Fiber f) {
    // W14-2: state-agnostic — mounted fibers clear the array lane, parked
    // (unmounted) fibers clear the handoff slots. Wave 29AE: one fused
    // slots-0/1 write (same post-state, one mount check).
    f.writeHandoffRefs01(null, null);
    // Slot 7D: a completed put with no pending operation resumes the staged
    // return point directly. The resume-frame gate below is a three-compare
    // leaf (inlinable, no call): the common function-frame continuation
    // skips the outlined tail with zero call overhead, while a staged
    // MVarPutResume still takes the exact fail-closed path inside.
    if (isMVarResumeNext(f.next)) {
      maybeDirectResume(f);
    }
  }

  /**
   * Slot 7D leaf gate for {@link #maybeDirectResume}: true only while the
   * parked {@link MVarPutResume} frame is still installed. Kept tiny so it
   * inlines into the handoff call sites; the topInfo/tail work stays
   * outlined in {@link #maybeDirectResume} (which re-checks everything and
   * stays fail-closed on its own).
   */
  private static boolean isMVarResumeNext(Info next) {
    return next == MVarPutResume.frame()
        || next == MVarPutResume.takeFrame()
        || next == MVarPutResume.readFrame();
  }

  /**
   * Slot 7D: completed-handoff direct resume. When the handoff left no
   * pending operation ({@code r[1] == null} through the handoff lane, which
   * {@link #postHandOff} and {@link #consumePut} both just published) the
   * parked {@link MVarPutResume} frame would return {@link Abi#RETURN}
   * immediately, so when it is still installed as {@code fiber.next} and
   * the stack top is the resumable {@link Abi#RETURN_POINT} the park
   * staged for ({@link Info#mvarTakeResumable}), resume there directly and
   * skip one Dispatcher cycle per hand-off. Fail-closed on every other
   * shape: a pending MVar still retries through MVarPutResume (async
   * cancel-and-retry during park is untouched), a non-resume {@code next}
   * is never clobbered, and a non-resumable top (e.g. a test {@code Stop})
   * keeps the exact MVarPutResume cycle — so corrupt pendings still fault
   * in MVarPutResume and every waiter order, trace line, and bank write is
   * unchanged.
   */
  private static void maybeDirectResume(Fiber fiber) {
    if (fiber.readHandoffRef(1) != null) {
      return;
    }
    Info next = fiber.next;
    if (next != MVarPutResume.frame()
        && next != MVarPutResume.takeFrame()
        && next != MVarPutResume.readFrame()) {
      return;
    }
    Info top;
    try {
      top = fiber.topInfo();
    } catch (RuntimeException _) {
      return;
    }
    if (top == null
        || top.code == null
        || top.kind != Abi.RETURN_POINT
        || !top.mvarTakeResumable) {
      return;
    }
    fiber.next = top;
  }

  /** Remove {@code f} from every waiter queue. Returns whether it was waiting. */
  public boolean cancel(Fiber f) {
    // Slot 1 single-lock: RtsLock alone (the retired per-MVar monitor added
    // no exclusion the global lock does not already provide).
    synchronized (RtsLock.LOCK) {
      boolean removed =
          unlinkAnyTaker(f)
              || unlinkAnyPutter(f)
              || unlinkAnyDeque(readQ, f)
              || recoverHandedOffIfThis(f);
      maybeUninstallLocked();
      if (f.blockedOn == this) {
        f.blockedOn = null;
        f.waitToken = null;
        if (f.state == FiberState.BLOCKED) {
          f.state = FiberState.READY;
        }
      }
      if (removed) {
        note("mvar-cancel");
      }
      return removed;
    }
  }

  // (unlinkAny lives with the lazy-queue helpers above.)

  public int waiters() {
    synchronized (RtsLock.LOCK) {
      return takeQueueSize() + putQueueSize() + queueSize(readQ);
    }
  }

  /** W21-3 test seam: true when a take/put overflow deque exists (single slot bypassed it when false). */
  boolean hasOverflowDequeForTest() {
    synchronized (RtsLock.LOCK) {
      return takeQ != null || putQ != null;
    }
  }

  /**
   * B1 regression support (test-only, no behavior change): true iff a reader
   * is parked while the cell is FULL. This is a lock-protected exact snapshot
   * (RtsLock alone, like every slow path), so a hot sampler observes it
   * without skew. Post-fix it is unreachable: every fill path either removes
   * queued readers atomically ({@link #putIntoEmptyLocked}) or cannot run
   * while one is queued ({@link #wakePutterLocked}, lock-free CAS on flat
   * words only). A {@code true} observation therefore proves a lost-wakeup
   * park on a full cell (the pre-B1-fix {@code read()} gap).
   */
  boolean readParkedWhileFullForTest() {
    synchronized (RtsLock.LOCK) {
      Object s = state;
      boolean full = s instanceof Contended c ? c.full : s != EMPTY;
      return full && hasReadWaiters();
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Link → BLOCKED only; condition already
   * re-checked by the caller. Does <em>not</em> synthesise a resume frame —
   * the caller must install ReEnter / {@link Abi#RETURN_POINT} Info (W0.7);
   * {@link Fiber#park} faults loudly when {@code f.next} is missing that.
   */
  private int parkLocked(Fiber f, int kind, boolean reader, String traceLine, Contended known) {
    // A queued waiter restarts the W17-HF1 uninstall hysteresis (caller
    // holds RtsLock, so the episode counter cannot race a hand-off).
    // Runs before the W21-3 kind link below.
    // See Note [Contended Episode Threading]: the caller observed `known`
    // under this same RtsLock section and lock-free paths never CAS a
    // Contended word, so the witnessed episode is the live one and the
    // volatile re-read is redundant. A null witness (defensive arm only)
    // keeps the exact re-read fallback, so the reset never misses.
    if (known != null) {
      known.emptyHandOffs = 0;
    } else {
      Object s = state;
      if (s instanceof Contended c) {
        c.emptyHandOffs = 0;
      }
    }
    // Decision 5 (O2R-2): every park mints a FRESH WaitEdge whose object
    // identity is the ABA token. A fiber-private cached edge reused across
    // parks (Wave 29AD) breaks this: a stale wake message holding the old
    // park's edge object compares equal (==) to the live waitToken after a
    // re-park, so the stale wake is wrongly applied instead of refused and
    // counted. Fresh identity per park is the protocol; the waiter NODE
    // (mvarWaiterCache) stays reusable (its identity is never compared).
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.MVAR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            f,
            nextEdge++);
    linkingKind = kind;
    linkingInto = null;
    linkingReader = reader;
    // See Note [Contended Episode Threading]: stash the witnessed episode
    // for link (same thread, same lock section); cleared below with the
    // other link channels.
    linkingContended = known;
    try {
      // Wave 29Z: this method runs under RtsLock.LOCK (Slot 1 single-lock),
      // so the lock-held park skips one reentrant monitor round-trip per hop.
      Fiber.parkResourceLocked(f, this, edge);
    } finally {
      linkingInto = null;
      linkingReader = false;
      linkingKind = -1;
      linkingContended = null;
    }
    note(traceLine);
    if (f.state != FiberState.BLOCKED) {
      // B3: the refusal throw rides outlined (See Note
      // [B3 Hot-Cold Inline Splits]), so the park section keeps no throw
      // construction; identical refusal class and message.
      parkNotBlockedCold();
    }
    // Wave 29Y: no second scheduler.block here. Fiber.park above already
    // dequeued under the identical condition (scheduler != null) while this
    // thread holds RtsLock.LOCK continuously since before that call, so no
    // re-enqueue can interleave and a second block() is a pure no-op that
    // only costs one more uncontended lock round-trip per park.
    return Abi.BLOCK;
  }

  /**
   * B3 cold refusal (See Note [B3 Hot-Cold Inline Splits]): the park
   * must-BLOCK refusal of {@link #parkLocked}, outlined so the park
   * section keeps no throw construction. Identical refusal class and
   * message (INV-RTS-001..004, INV-STACK-001..005). Zero new flags, zero
   * workload identity (INV-QUAL-006).
   */
  private static void parkNotBlockedCold() {
    throw new IllegalStateException("park must BLOCK without wakeCredits");
  }

  /** Caller holds {@link RtsLock#LOCK}. Null-safe: a lazy queue may not exist yet. */
  private void wakeAll(ArrayDeque<Waiter> q, Object v) {
    if (q == null) {
      return;
    }
    Waiter w;
    while ((w = q.pollFirst()) != null) {
      postHandOff(w, v);
      releaseWaiter(w);
      note("mvar-wake-read");
    }
  }

  /**
   * Foreign wake: write result under lock, post with <em>link-time</em> token
   * (Decision 5). Owner applyWake clears blockedOn and unlinks.
   */
  private void postHandOff(Waiter w, Object v) {
    Fiber fiber = w.fiber;
    // W14-2 WE-2: the waiter is parked (possibly unmounted); publish under
    // the lock through the handoff lane. Mounted waiters (standalone test
    // fibers) take the array lane, exactly as before. Wave 29AE: one fused
    // slots-0/1 write (same post-state, one mount check, still zero-alloc).
    fiber.writeHandoffRefs01(v, null);
    // Slot 7D: a completed handoff resumes the staged return point directly
    // (leaf gate inlines; the outlined tail stays fail-closed: any pending
    // operation, any non-resume frame, or any non-resumable top keeps
    // MVarPutResume).
    if (isMVarResumeNext(fiber.next)) {
      maybeDirectResume(fiber);
    }
    postWake(w);
  }

  /**
   * W35B: shared hand-off payload slot (register 0, boxed once). The old
   * per-wake {@code Integer.valueOf(0)} paid a static call + cache probe on
   * every hand-off of the hottest wake path. Package-visible: the single-lock
   * {@link Scheduler#postHandoffWake} allocates the fallback message.
   */
  static final Integer HANDOFF_SLOT_ZERO = 0;

  /** Existing token/owner wake, with its payload already published under the lock. */
  private void postWake(Waiter w) {
    Fiber fiber = w.fiber;
    Object token = w.edge;
    Scheduler sched = fiber.scheduler;
    if (sched != null) {
      // Wave 29AK: every caller of postWake (putIntoEmptyLocked,
      // wakePutterLocked, wakeAll) already holds RtsLock.LOCK, so fuse the
      // wake directly into that same lock section with zero holdsLock VM call
      // and zero nested monitor re-entry.
      sched.postHandoffWakeLocked(fiber, token);
    } else {
      fiber.blockedOn = null;
      fiber.waitToken = null;
      if (fiber.state == FiberState.BLOCKED) {
        fiber.state = FiberState.READY;
      }
    }
  }
}
