// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.util.ArrayDeque;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * MVar (Goal 0009 / W1.3). Empty/full with GHC-faithful single hand-off
 * ({@code PrimOps.cmm}): one logical waiter queue — readers head-inserted
 * (LIFO among readers), takers/putters tail FIFO. Put serves consecutive
 * readers then one taker; MVar stays EMPTY after a taker, FULL after
 * readers-only. Take refill from a putter leaves FULL.
 *
 * <p>O2T-4 / CC-12: payload is stored <em>before</em> FULL is published
 * (release). Takers observe the value only after a FULL→EMPTY acquire CAS.
 * State and value transitions run under {@link RtsLock#LOCK} so a losing
 * putter cannot clobber a winner (R3-1).
 *
 * <p>W4-6: waiter-free ops (empty/full cell with all queues empty) run under
 * the per-MVar monitor only, skipping the global lock; every slow-path
 * queue/state section nests that monitor inside {@link RtsLock#LOCK}
 * (global {@code ->} per-object, never reversed), so fast and slow paths stay
 * mutually excluded with identical trace lines and hand-off protocol.
 *
 * <p>Blocking uses {@link Fiber#park}; wakes go through {@link Waker#postToOwner}.
 * Decision 1: re-check → link → BLOCKED under the lock (no wakeCredits).
 */
public final class MVar implements Blocker {
  private static final VarHandle STATE;
  private static final int EMPTY = 0;
  private static final int FULL = 1;

  static {
    try {
      STATE = MethodHandles.lookup().findVarHandle(MVar.class, "state", int.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  /** Queued waiter with the token observed at link time (Decision 5). */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;

    Waiter(Fiber fiber, WaitEdge edge) {
      this.fiber = fiber;
      this.edge = edge;
    }
  }

  private int state = EMPTY;
  private Object value;
  // Wave 7: waiter queues are lazy — an uncontended MVar holds no queue
  // objects at all (each ArrayDeque would otherwise allocate an Object[16]
  // on construction). Queues are allocated on first enqueue via the
  // takeQueue()/putQueue()/readQueue() helpers under synchronized (this);
  // every emptiness check is null-safe so the fast paths never allocate.
  private ArrayDeque<Waiter> takeQ;
  private ArrayDeque<Waiter> putQ;
  private ArrayDeque<Waiter> readQ;
  private final List<String> trace;
  private final AtomicLong nextEdge = new AtomicLong(1L);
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
  // Callers hold synchronized (this) (fast paths) or the RtsLock →
  // per-MVar nesting (slow paths); the queues below are only touched under
  // one of those, so lazy allocation needs no extra synchronization. Queue
  // entries are removed eagerly on cancel, so a non-empty queue holds only
  // live waiters and poll helpers need no validity filter.

  /** Allocate-on-first-enqueue accessors (caller holds the monitor). */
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

  /** True when at least one taker is queued (null-safe; never allocates). */
  private boolean hasTakeWaiters() {
    return takeQ != null && !takeQ.isEmpty();
  }

  /** True when at least one putter is queued (null-safe; never allocates). */
  private boolean hasPutWaiters() {
    return putQ != null && !putQ.isEmpty();
  }

  /** True when at least one reader is queued (null-safe; never allocates). */
  private boolean hasReadWaiters() {
    return readQ != null && !readQ.isEmpty();
  }

  /** True when no waiter is queued anywhere (null-safe; never allocates). */
  private boolean queuesEmpty() {
    return !hasTakeWaiters() && !hasPutWaiters() && !hasReadWaiters();
  }

  /** Null-safe head poll of the taker queue. */
  private Waiter pollValidTaker() {
    return takeQ == null ? null : takeQ.pollFirst();
  }

  /** Null-safe head poll of the putter queue. */
  private Waiter pollValidPutter() {
    return putQ == null ? null : putQ.pollFirst();
  }

  private static boolean unlink(ArrayDeque<Waiter> q, Fiber fiber, Object token) {
    if (q == null) {
      return false;
    }
    for (var it = q.iterator(); it.hasNext(); ) {
      Waiter w = it.next();
      if (w.fiber == fiber && (token == null || w.edge == token)) {
        it.remove();
        return true;
      }
    }
    return false;
  }

  private static boolean unlinkAny(ArrayDeque<Waiter> q, Fiber fiber) {
    if (q == null) {
      return false;
    }
    for (var it = q.iterator(); it.hasNext(); ) {
      if (it.next().fiber == fiber) {
        it.remove();
        return true;
      }
    }
    return false;
  }

  private static int queueSize(ArrayDeque<Waiter> q) {
    return q == null ? 0 : q.size();
  }

  public boolean isFull() {
    return (int) STATE.getAcquire(this) == FULL;
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-MVAR-PEEK).
   * Non-consuming peek: the cell value when FULL, else null. Takes
   * {@link RtsLock#LOCK} like the primop paths but appends no trace
   * entry and needs no fiber; never parks. Safe at a GC safe point.
   */
  Object peekTrace() {
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.getAcquire(this) == FULL) {
          return value;
        }
        return null;
      }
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

  @Override
  public void link(Fiber fiber, WaitEdge edge) {
    Waiter w = new Waiter(fiber, edge);
    if (linkingReader) {
      linkingInto.addFirst(w);
    } else {
      linkingInto.addLast(w);
    }
  }

  @Override
  public CancelResult cancel(Fiber fiber, Object token) {
    // Must hold RtsLock: async delivery (Fiber.clearBlockForAsync) unlinks
    // without the park/applyWake lock. Reentrant with callers that already hold it.
    // W4-6: nest the per-MVar monitor (global -> per-object order) so waiter
    // queues stay mutually excluded with the lock-free fast paths.
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if (!unlink(takeQ, fiber, token)
            && !unlink(putQ, fiber, token)
            && !unlink(readQ, fiber, token)) {
          return CancelResult.LOST;
        }
        note("mvar-cancel");
        return CancelResult.REMOVED;
      }
    }
  }

  // (unlink lives with the lazy-queue helpers above.)

  /**
   * Put. Blocks the fiber when full. Value to put is {@code f.r[1]}.
   *
   * <p>W4-6: the uncontended case (empty cell, no waiters) publishes under
   * the per-MVar monitor only, without touching the global {@link RtsLock#LOCK}.
   * Queue emptiness is checked and published under {@code synchronized (this)},
   * and every slow-path queue/state section below nests the same monitor
   * inside the global lock (global {@code ->} per-object order, never
   * reversed), so a fast publish can neither miss a parked waiter nor race
   * another publisher. Any waiter present falls through to the slow path,
   * which preserves the exact GHC hand-off protocol and trace lines.
   */
  public int put(Fiber f) {
    Object v = f.r[1];
    synchronized (this) {
      if ((int) STATE.getAcquire(this) == EMPTY && queuesEmpty()) {
        value = v;
        STATE.setRelease(this, FULL);
        note("mvar-put");
        consumePut(f);
        return Abi.CONTINUE;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.get(this) == EMPTY) {
          putIntoEmptyLocked(v);
          consumePut(f);
          return Abi.CONTINUE;
        }
        return parkLocked(f, putQueue(), false, "mvar-block-put");
      }
    }
  }

  private static boolean hasGeneratedReturnFrame(Fiber f) {
    if (f.stackDepthRefs() <= 0) {
      return false;
    }
    Info top = f.topInfo();
    if (top == null || top.code == null) {
      return false;
    }
    String cls = top.code.getClass().getName();
    return cls.startsWith("hs.")
        || cls.startsWith("ghcjvm.gen.")
        || top.code instanceof ThunkUpdate
        || top.code instanceof CatchFrame
        || top.code instanceof MaskFrame
        || top.code instanceof UnderflowFrame
        || top.code instanceof Stop;
  }

  public int take(Fiber f) {
    // W4-6: uncontended take (full cell, no waiters) under the per-MVar
    // monitor only. O2T-4 ordering is preserved: the acquire CAS observes the
    // release publish, so the payload read below sees the put value.
    synchronized (this) {
      if (queuesEmpty() && STATE.compareAndSet(this, FULL, EMPTY)) {
        Object v = value;
        value = null;
        f.r[0] = v;
        f.r[1] = null;
        note("mvar-take");
        return Abi.CONTINUE;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if (STATE.compareAndSet(this, FULL, EMPTY)) {
          Object v = value;
          value = null;
          f.r[0] = v;
          f.r[1] = null;
          note("mvar-take");
          wakePutterLocked();
          return Abi.CONTINUE;
        }
        if (f.next == ContinueResume.frame() && hasGeneratedReturnFrame(f)) {
          f.next = MVarPutResume.takeFrame();
          f.r[0] = null;
          f.r[1] = this;
        }
        return parkLocked(f, takeQueue(), false, "mvar-block-take");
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
  // postToOwner protocol under the same locks. No frame is pushed and the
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
   * W10-6 fast-mode flag, mirroring {@link Apply} (packaged runtime
   * pre-armed via {@code -Dghcjvm.fastRuntime=true}; user-FFI builds take
   * every fast path). Checking fibers always miss so they keep exercising
   * the exact frame + clearResultBank extent verification.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Gate shared by the three W10-6 fast paths. Miss (false / {@link
   * #FAST_MISS}) falls straight through to the unmodified slow path.
   * Consumes one fuel unit on the way in; when fuel runs out it stays
   * {@code <= 0} (never restored) so the slow path / dispatcher yields
   * promptly on tight non-allocating MVar loops. Every delivery-armed
   * state misses WITHOUT consuming fuel, including an undrained message
   * in the owner capability's inbox (INV-RTS-002: the slow path drains it
   * at the dispatcher boundary instead of letting an inline hit skip it).
   */
  private static boolean fastSyncGate(Fiber f) {
    if (!FAST_RUNTIME || f.checking) {
      return false;
    }
    if (f.deliveringAsync || f.allocLimitEnabled || f.skipAsyncPoll) {
      return false;
    }
    if (f.deferredAsync != null || f.hasPendingAsync()) {
      return false;
    }
    if (inboxPending(f)) {
      return false;
    }
    if (--f.fuel <= 0) {
      return false;
    }
    return true;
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
   * Synchronous fast put: empty cell with no waiters publishes under the
   * per-MVar monitor only (same shape as {@link #put}); an empty cell with
   * queued readers/takers takes the same non-blocking waiter hand-off as
   * the slow path (wake readers, hand to at most one taker, else publish),
   * under the same {@link RtsLock#LOCK} -&gt; monitor nesting. The caller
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
    if (!fastSyncGate(f)) {
      return false;
    }
    synchronized (this) {
      if ((int) STATE.getAcquire(this) == EMPTY && queuesEmpty()) {
        value = v;
        STATE.setRelease(this, FULL);
        note("mvar-put");
        return true;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.get(this) == EMPTY) {
          putIntoEmptyLocked(v);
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
    if (!fastSyncGate(f)) {
      return FAST_MISS;
    }
    synchronized (this) {
      if (queuesEmpty() && STATE.compareAndSet(this, FULL, EMPTY)) {
        Object v = value;
        value = null;
        note("mvar-take");
        return v;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if (STATE.compareAndSet(this, FULL, EMPTY)) {
          Object v = value;
          value = null;
          note("mvar-take");
          wakePutterLocked();
          return v;
        }
        return FAST_MISS;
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
    if (!fastSyncGate(f)) {
      return FAST_MISS;
    }
    synchronized (this) {
      if ((int) STATE.getAcquire(this) == FULL) {
        note("mvar-read");
        return value;
      }
      return FAST_MISS;
    }
  }

  public int read(Fiber f) {
    // W4-6: uncontended read (full cell, no waiters) under the per-MVar
    // monitor only. Reads never consume, so concurrent fast readers each
    // observe the same published payload.
    synchronized (this) {
      if ((int) STATE.getAcquire(this) == FULL && queuesEmpty()) {
        f.r[0] = value;
        f.r[1] = null;
        note("mvar-read");
        return Abi.CONTINUE;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.getAcquire(this) == FULL) {
          f.r[0] = value;
          f.r[1] = null;
          note("mvar-read");
          return Abi.CONTINUE;
        }
        if (f.next == ContinueResume.frame() && hasGeneratedReturnFrame(f)) {
          f.next = MVarPutResume.readFrame();
          f.r[0] = null;
          f.r[1] = this;
        }
        return parkLocked(f, readQueue(), true, "mvar-block-read");
      }
    }
  }

  public int tryPut(Fiber f) {
    Object v = f.r[1];
    // W4-6: waiter-free tryPut under the per-MVar monitor only. Any waiter
    // present falls through so the slow path can serve the GHC hand-off.
    synchronized (this) {
      if (queuesEmpty()) {
        int st = (int) STATE.getAcquire(this);
        if (st == EMPTY) {
          value = v;
          STATE.setRelease(this, FULL);
          consumePut(f);
          f.w[0] = 1;
          note("mvar-try-put");
          return Abi.CONTINUE;
        }
        if (st == FULL) {
          consumePut(f);
          f.w[0] = 0;
          note("mvar-try-put-fail");
          return Abi.CONTINUE;
        }
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.get(this) == EMPTY) {
          putIntoEmptyLocked(v);
          consumePut(f);
          f.w[0] = 1;
          note("mvar-try-put");
          return Abi.CONTINUE;
        }
        consumePut(f);
        f.w[0] = 0;
        note("mvar-try-put-fail");
        return Abi.CONTINUE;
      }
    }
  }

  public int tryTake(Fiber f) {
    // W4-6: waiter-free tryTake under the per-MVar monitor only. Wave 7: an
    // acquire pre-check for EMPTY skips the wasted FULL→EMPTY compareAndSet
    // RMW (cache-line write) on the empty fast path. Every mutator publishes
    // state under this same monitor, so acquire-then-CAS under the monitor
    // observes exactly what the unconditional CAS would; the acquire/CAS
    // ordering on the non-empty path is unchanged (ADR 0013 / O2T-4).
    synchronized (this) {
      if (queuesEmpty()) {
        if ((int) STATE.getAcquire(this) == EMPTY) {
          f.w[0] = 0;
          note("mvar-try-take-fail");
          return Abi.CONTINUE;
        }
        if (STATE.compareAndSet(this, FULL, EMPTY)) {
          f.r[0] = value;
          value = null;
          f.w[0] = 1;
          note("mvar-try-take");
          return Abi.CONTINUE;
        }
        if ((int) STATE.getAcquire(this) == EMPTY) {
          f.w[0] = 0;
          note("mvar-try-take-fail");
          return Abi.CONTINUE;
        }
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if (STATE.compareAndSet(this, FULL, EMPTY)) {
          f.r[0] = value;
          value = null;
          f.w[0] = 1;
          note("mvar-try-take");
          wakePutterLocked();
          return Abi.CONTINUE;
        }
        f.w[0] = 0;
        note("mvar-try-take-fail");
        return Abi.CONTINUE;
      }
    }
  }

  /**
   * MR-9 {@code tryReadMVar#}: observe without consuming. Flag {@code 1} and
   * {@code f.r[0]=value} when FULL; flag {@code 0} when EMPTY (no park).
   */
  public int tryRead(Fiber f) {
    // W4-6: waiter-free tryRead under the per-MVar monitor only.
    synchronized (this) {
      if (queuesEmpty()) {
        if ((int) STATE.getAcquire(this) == FULL) {
          f.r[0] = value;
          f.w[0] = 1;
          note("mvar-try-read");
          return Abi.CONTINUE;
        }
        f.w[0] = 0;
        note("mvar-try-read-fail");
        return Abi.CONTINUE;
      }
    }
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        if ((int) STATE.getAcquire(this) == FULL) {
          f.r[0] = value;
          f.w[0] = 1;
          note("mvar-try-read");
          return Abi.CONTINUE;
        }
        f.w[0] = 0;
        note("mvar-try-read-fail");
        return Abi.CONTINUE;
      }
    }
  }

  /**
   * GHC put-into-empty hand-off under lock. Serve all queued readers, then at
   * most one taker. Leave EMPTY if a taker was served; otherwise publish value
   * then FULL (O2T-4).
   */
  private void putIntoEmptyLocked(Object v) {
    wakeAll(readQ, v);
    Waiter taker = pollValidTaker();
    if (taker != null) {
      // Hand off without publishing FULL — cell stays EMPTY.
      note("mvar-put");
      postHandOff(taker, v);
      note("mvar-wake");
      return;
    }
    // O2T-4: payload before FULL release.
    value = v;
    STATE.setRelease(this, FULL);
    note("mvar-put");
  }

  /**
   * After a successful take (cell EMPTY). Refill from the oldest putter and
   * leave FULL (GHC PerformPut), or leave EMPTY if none. Under the lock,
   * takeQ/readQ are empty whenever the cell was FULL, so this only wakes the
   * putter.
   */
  private void wakePutterLocked() {
    Waiter putter = pollValidPutter();
    if (putter == null) {
      return;
    }
    // W14-2: the putter is parked (possibly unmounted); read its staged
    // payload through the handoff lane, never capability scratch.
    Object pv = putter.fiber.readHandoffRef(1);
    // O2T-4: value before FULL; lock excludes concurrent takers until unlock.
    value = pv;
    STATE.setRelease(this, FULL);
    note("mvar-put");
    note("mvar-wake-put");
    // The VOID put has completed. Consume its explicit pending operation
    // before publishing the existing wake; unlike take/read it has no r[0]
    // result. Cancellation that won earlier never reaches this queue entry.
    consumePut(putter.fiber);
    postWake(putter);
  }

  /** Caller holds RtsLock; null r[0] is the put-resume completion marker. */
  private static void consumePut(Fiber f) {
    // W14-2: state-agnostic — mounted fibers clear the array lane, parked
    // (unmounted) fibers clear the handoff slots.
    f.writeHandoffRef(0, null);
    f.writeHandoffRef(1, null);
  }

  /** Remove {@code f} from every waiter queue. Returns whether it was waiting. */
  public boolean cancel(Fiber f) {
    // W4-6: nest the per-MVar monitor (global -> per-object order) so waiter
    // queues stay mutually excluded with the lock-free fast paths.
    synchronized (RtsLock.LOCK) {
      synchronized (this) {
        boolean removed =
            unlinkAny(takeQ, f) || unlinkAny(putQ, f) || unlinkAny(readQ, f);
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
  }

  // (unlinkAny lives with the lazy-queue helpers above.)

  public int waiters() {
    synchronized (RtsLock.LOCK) {
      return queueSize(takeQ) + queueSize(putQ) + queueSize(readQ);
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Link → BLOCKED only; condition already
   * re-checked by the caller. Does <em>not</em> synthesise a resume frame —
   * the caller must install ReEnter / {@link Abi#RETURN_POINT} Info (W0.7);
   * {@link Fiber#park} faults loudly when {@code f.next} is missing that.
   */
  private int parkLocked(Fiber f, ArrayDeque<Waiter> q, boolean reader, String traceLine) {
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.MVAR,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            f,
            nextEdge.getAndIncrement());
    linkingInto = q;
    linkingReader = reader;
    try {
      Fiber.park(f, this, edge);
    } finally {
      linkingInto = null;
      linkingReader = false;
    }
    note(traceLine);
    if (f.state != FiberState.BLOCKED) {
      throw new IllegalStateException("park must BLOCK without wakeCredits");
    }
    if (f.scheduler != null) {
      f.scheduler.block(f);
    }
    return Abi.BLOCK;
  }

  /** Caller holds {@link RtsLock#LOCK}. Null-safe: a lazy queue may not exist yet. */
  private void wakeAll(ArrayDeque<Waiter> q, Object v) {
    if (q == null) {
      return;
    }
    Waiter w;
    while ((w = q.pollFirst()) != null) {
      postHandOff(w, v);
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
    // fibers) take the array lane, exactly as before.
    fiber.writeHandoffRef0(v);
    fiber.writeHandoffRef(1, null);
    postWake(w);
  }

  /** Existing token/owner wake, with its payload already published under the lock. */
  private void postWake(Waiter w) {
    Fiber fiber = w.fiber;
    Object token = w.edge;
    if (fiber.scheduler != null) {
      fiber.scheduler.postToOwner(
          fiber, new MessageHandOffComplete(fiber, token, Integer.valueOf(0)));
    } else {
      fiber.blockedOn = null;
      fiber.waitToken = null;
      if (fiber.state == FiberState.BLOCKED) {
        fiber.state = FiberState.READY;
      }
    }
  }
}
