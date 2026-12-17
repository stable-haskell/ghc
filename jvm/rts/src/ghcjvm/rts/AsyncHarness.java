// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Deterministic pre-scheduler async harness (Goal 0008).
 *
 * <p>Records enqueue / deliver / mask / death events. Does not use Java
 * interruption. Full concurrent sender scheduling is Goal 0009.
 *
 * <p>W0.7: delivery respects {@link CancelResult} three-way (F7-4): REMOVED
 * raises now; LOST defers to the next safe point; NOT_INTERRUPTIBLE leaves the
 * request pending.
 *
 * <p>W1.6 DN-3 / TD-2: one harness per capability/owner. Pending and deferred
 * live on the Fiber; this object is bookkeeping only.
 */
public final class AsyncHarness {
  /** Mirror {@link Abi} masking constants (GHC Exception.cmm encoding). */
  public static final int UNMASKED = Abi.UNMASKED;
  public static final int MASKED_UNINTERRUPTIBLE = Abi.MASKED_UNINTERRUPTIBLE;
  public static final int MASKED_INTERRUPTIBLE = Abi.MASKED_INTERRUPTIBLE;

  private final AtomicLong nextSeq = new AtomicLong(1);
  private final List<String> events = new ArrayList<>();
  /**
   * Bounded recent-request record (bookkeeping only; pending/deferred live
   * on the Fiber). Capped so long-running programs cannot retain every
   * {@link AsyncReq} for the life of the process; the oldest entry is
   * evicted past the cap.
   */
  private final ArrayDeque<AsyncReq> all = new ArrayDeque<>();
  /** Maximum retained entries in {@link #all}. */
  private static final int MAX_RETAINED = 1024;
  /**
   * Request most recently raised by {@link #tryDeliver} (attribution / FR-1).
   * Not a release source — raise-site release uses {@link AsyncReq#sender}
   * directly (TD-1).
   */
  private AsyncReq lastRaised;

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Wave 29V: scheduler DONE fast path probes this without touching trace state. */
  static boolean isFastRuntime() {
    return FAST_RUNTIME;
  }

  public List<String> events() {
    // Leaf monitor on the events list itself: record() callers run under
    // RtsLock (enqueue/deliver sections) or lock-free, and the unsynced
    // ArrayList add raced carrier polls against owner enqueues. The
    // monitor is only ever held for the add/copy (RtsLock -> events is
    // the sole order; nothing acquires RtsLock under it), so the frozen
    // RtsLock -> BoundTask monitor / harness-bookkeeping order holds and
    // no BoundTask-monitor -> RtsLock or harness -> RtsLock cycle opens:
    // BoundTask monitor bodies stay leaf-only and enqueuePrepared's
    // {@code all} deque monitor wraps deque ops only, released before
    // any record() call.
    synchronized (events) {
      return List.copyOf(events);
    }
  }

  public void record(String event) {
    if (!FAST_RUNTIME) {
      synchronized (events) {
        events.add(event);
      }
    }
  }

  /** Last request installed into {@link Fiber#raised} by {@link #tryDeliver}, or null. */
  public AsyncReq lastRaised() {
    return lastRaised;
  }

  /** Enqueue an async request on {@code target}. */
  public AsyncReq throwTo(Fiber target, HsException ex, String source) {
    return throwTo(target, ex, source, null);
  }

  /**
   * Enqueue an async request on {@code target}, recording the throwing fiber
   * so {@link Scheduler#throwTo} can ack the delivered sender (F7R-2).
   */
  public AsyncReq throwTo(Fiber target, HsException ex, String source, Fiber sender) {
    AsyncReq req = prepare(ex, source, sender);
    enqueuePrepared(target, req);
    return req;
  }

  /**
   * Allocate a PENDING {@link AsyncReq} without enqueue (Slice B: foreign path
   * builds the request before park; revoke may win before owner apply).
   */
  public AsyncReq prepare(HsException ex, String source, Fiber sender) {
    return new AsyncReq(nextSeq.getAndIncrement(), ex, source, sender);
  }

  /**
   * Owner enqueue of a prepared request. Non-PENDING requests (REVOKED,
   * RAISED, RELEASED) are treated as absent (design §4) and are not placed
   * on the target's pending list. Does not mutate
   * {@link #events} from a foreign caller — only the owner invokes this.
   */
  public void enqueuePrepared(Fiber target, AsyncReq req) {
    if (req == null) {
      throw new NullPointerException("enqueuePrepared");
    }
    // W307: only a PENDING request may enter the target's pending list.
    // REVOKED is absent (design §4); RAISED/RELEASED are equally absent —
    // enqueueing a claimed request would surface later as a spurious
    // double-delivery fault on an innocent target instead of refusing
    // the claimed request at the owner boundary.
    if (!req.isPending()) {
      // Wave 29V: guarded so fast runtime allocates no StringBuilder/req string.
      if (!FAST_RUNTIME) {
        recordSkipClaimedCold(req);
      }
      return;
    }
    target.enqueueAsync(req);
    // Wave 29V: the retention queue has no readers; skipping it in fast
    // runtime drops the monitor enter/exit plus the 1024-entry dead
    // AsyncReq/Fiber retention. Default mode stays bit-for-bit identical.
    if (!FAST_RUNTIME) {
      synchronized (all) {
        if (all.size() >= MAX_RETAINED) {
          all.removeFirst();
        }
        all.addLast(req);
      }
      recordEnqueueCold(req);
    }
  }

  /*
   * B3 cold diagnostic builders (See Note [B3 Hot-Cold Inline Splits] in
   * MVar): every string concatenation on the throwTo delivery trajectory
   * lives here, out of the hot entries. The guards stay at the call sites
   * (fast runtime still allocates nothing), the event texts and the fault
   * verdicts are byte-identical, and the delivery order, claim winners,
   * and mask predicates are untouched (INV-RTS-002, INV-RTS-004 JMM
   * ordering, INV-STACK-001..005). Zero new flags, zero workload identity
   * (INV-QUAL-006).
   */

  /** Cold tail of {@link #enqueuePrepared}: the skip-claimed event text.
   *  The revoked text is verbatim (existing observers); RAISED/RELEASED
   *  claims name themselves so a claimed-skip is distinguishable. */
  private void recordSkipClaimedCold(AsyncReq req) {
    record((req.state() == AsyncReq.State.REVOKED ? "skip-revoked " : "skip-claimed ") + req);
  }

  /** Cold tail of {@link #enqueuePrepared}: the enqueue event text. */
  private void recordEnqueueCold(AsyncReq req) {
    record("enqueue " + req);
  }

  /** Cold tail of {@link #tryDeliverLocked}: the double-delivery fault text. */
  private static int faultDoubleDeliveryCold(Fiber f, AsyncReq req) {
    return f.fault("double delivery of deferred " + req);
  }

  /** Cold tail of {@link #tryDeliverLocked}: the overwrite-raise fault text. */
  private static int faultOverwriteRaiseCold(Fiber f, AsyncReq req) {
    return f.fault("overwrite committed raise with deferred " + req);
  }

  /** Cold tail of {@link #tryDeliverLocked}: the deliver-deferred event text. */
  private void recordDeliverDeferredCold(Fiber f, AsyncReq req, String site) {
    record("deliver-deferred " + req + " at " + site + " mask=" + f.mask);
  }

  /** Cold tail of {@link #tryDeliverLocked}: the deliver/defer/keep event texts. */
  private void recordDeliverOutcomeCold(
      Fiber f, AsyncReq req, String site, int status, CancelResult result) {
    if (status == Abi.RAISE) {
      record("deliver " + req + " at " + site + " mask=" + f.mask + " cancel=" + result);
    } else if (result == CancelResult.LOST) {
      record("defer-lost " + req + " at " + site);
    } else if (result == CancelResult.NOT_INTERRUPTIBLE) {
      record("keep-pending " + req + " at " + site);
    }
  }

  /** Cold tail of {@link #noteDeath}: the death event text. */
  private void recordDeathCold(Fiber f) {
    record("death pending=" + f.pendingAsyncCount());
  }

  /** True when a deferred or pending request exists and the mask permits delivery. */
  public static boolean deliverable(Fiber f) {
    // W307: a deferred LOST request counts under every mask;
    // {@link #maskAllows} alone decides delivery. Gating the deferred
    // leg on UNMASKED made a masked-interruptible fiber parked on a
    // *different* interruptible wait (TD-4 delivery point) report
    // undeliverable whenever no ordinary pending peer existed, stranding
    // the deferred request until unmask.
    if (f.deferredAsync == null && !f.hasPendingAsync()) {
      return false;
    }
    return maskAllows(f);
  }

  /**
   * Mask predicate shared by pending and deferred (LOST) delivery (F7R-2 / TD-4).
   *
   * <p>Interruptibility comes from {@link Blocker#interruptibility()} and the
   * non-Blocker kind table (freeze §3.3), not from {@code blockedOn != null}.
   * Under {@link Abi#MASKED_INTERRUPTIBLE}, a LOST-deferred request raises only
   * on a <em>different</em> interruptible wait than {@link Fiber#deferredLostToken}.
   */
  public static boolean maskAllows(Fiber f) {
    int m = f.mask;
    if (m == UNMASKED) {
      return true;
    }
    if (m == MASKED_INTERRUPTIBLE) {
      if (!currentWaitInterruptible(f)) {
        return false;
      }
      Object lost = f.deferredLostToken;
      if (lost == null) {
        return true;
      }
      // Still on the lost wait itself → blockedThrowTo (keep V / no raise).
      return f.waitToken != null && f.waitToken != lost;
    }
    return false;
  }

  /**
   * Interruptibility of the fiber's current wait (TT-5 table). No wait → not
   * interruptible under MI.
   */
  static boolean currentWaitInterruptible(Fiber f) {
    Object block = f.blockedOn;
    if (block == null) {
      return false;
    }
    if (block instanceof Blocker blocker) {
      return blocker.interruptibility() == Interruptibility.INTERRUPTIBLE;
    }
    // Non-Blocker kind table (freeze §3.3): STM/timer/NIO interruptible; Thunk not.
    if (block instanceof Thunk) {
      return false;
    }
    // W307: legacy direct throwTo pin (sender.blockedOn == target Fiber) is
    // the same wait shape as {@link ThrowToBlocker}, which declares
    // INTERRUPTIBLE, and {@code Fiber.clearBlockForAsyncDirectPin} settles
    // it REMOVED. Reporting it non-interruptible here contradicted both:
    // under MASKED_INTERRUPTIBLE a direct-pinned sender could never be
    // interrupted out of its throwTo wait.
    if (block instanceof Fiber) {
      return true;
    }
    // W308 follow-up: a watch-less STM retry park pins the StmRetryGroup
    // itself in blockedOn (StmTxn parkRetry empty-read-set arm) and by
    // construction registers no stmWatchTokens, so it fell through to the
    // watch-token check below and reported non-interruptible, stranding
    // masked-interruptible delivery. The shape is the TVar park's twin:
    // Fiber.clearBlockForAsync settles it REMOVED via Stm.cancel ->
    // StmTxn.cancelWatches (group + canonical edge, park cleared), and
    // ThreadOps/Scheduler classify it with TVar. Returning the legacy
    // watch-token test stays correct for any other non-Blocker wait.
    if (block instanceof TimerService.Handle
        || block instanceof NioWait.Registration
        || block instanceof TVar
        || block instanceof StmRetryGroup) {
      return true;
    }
    // Legacy STM retry may pin blockedOn to a non-TVar watch object.
    return f.stmWatchTokens != null && !f.stmWatchTokens.isEmpty();
  }

  /**
   * Attempt delivery at a semantic safe point. Returns {@link Abi#RAISE} when
   * a request was installed into {@link Fiber#raised}, else -1.
   *
   * <p>W1.6 DO-2: refuse new delivery while {@link Fiber#deliveringAsync} is
   * set (raise gate lives in {@link Dispatcher}; this is the harness twin).
   *
   * <p>TD-3/TD-4: preferential {@link Fiber#deferredAsync} whenever
   * {@link #maskAllows} permits (unmasked, or masked-interruptible on a
   * different interruptible wait than the lost one). New LOST verdicts
   * under mask enter ordinary LIFO pending instead (TD-3).
   */
  public int tryDeliver(Fiber f, String site) {
    synchronized (RtsLock.LOCK) {
      return tryDeliverLocked(f, site);
    }
  }

  /**
   * The pending/deferred claim and its cancellation state share D2's lock.
   * In particular, a sender cannot revoke between the target's revoked check
   * and PENDING→RAISED claim.
   */
  private int tryDeliverLocked(Fiber f, String site) {
    // Only already-revoked tombstones repeat this loop. A real request,
    // including LOST / NOT_INTERRUPTIBLE, still ends this safe-point poll.
    while (true) {
      if (f.deliveringAsync) {
        return Abi.RAISE;
      }
      // LOST preferential (RaiseAsync.c:276–279 / freeze throwto-ack):
      // unmasked, or masked-interruptible at a different interruptible
      // wait than the lost one (TD-4, via {@link #maskAllows}).
      if (f.deferredAsync != null && maskAllows(f)) {
        AsyncReq req = f.deferredAsync;
        f.deferredAsync = null;
        if (req.state() == AsyncReq.State.REVOKED) {
          continue;
        }
        // Never overwrite a committed raise (design §1). Check BEFORE
        // claimRaised (W307): the old order consumed the request into
        // RAISED on the fault path, so the death drain could no longer
        // release it and the sender ack depended on the fault leg.
        if (f.raised != null && f.raised != req.exception) {
          f.deferredAsync = req;
          return faultOverwriteRaiseCold(f, req);
        }
        if (!req.claimRaised()) {
          return faultDoubleDeliveryCold(f, req);
        }
        f.deliveringAsync = true;
        f.raised = req.exception;
        // Slice 4: async delivery stamps the target's CCS (upstream
        // raiseAsync snapshots the target TSO), same gate as Fiber.raise.
        CostCentreStack.stampRaiseSite(f, req.exception);
        f.deferredLostToken = null;
        lastRaised = req;
        // Wave 29V: guarded so fast runtime allocates no event string.
        if (!FAST_RUNTIME) {
          recordDeliverDeferredCold(f, req, site);
        }
        releaseSenderAtRaise(f, req);
        return Abi.RAISE;
      }
      if (!deliverable(f)) {
        return -1;
      }
      AsyncReq req = f.pollAsync();
      if (req == null) {
        return -1;
      }
      if (req.state() == AsyncReq.State.REVOKED) {
        continue;
      }
      CancelResult result = f.clearBlockForAsync();
      int status = Dispatcher.applyCancelResult(f, req, result, site);
      // Wave 29V: guarded so fast runtime allocates no event strings here.
      // B3: the event-text selection rides in the outlined cold tail, so
      // this hot poll keeps no string-concat builders (See Note
      // [B3 Hot-Cold Inline Splits] in MVar).
      if (!FAST_RUNTIME) {
        recordDeliverOutcomeCold(f, req, site, status, result);
      }
      if (status == Abi.RAISE) {
        lastRaised = req;
        // applyCancelResult already released the sender (TD-1).
      }
      return status;
    }
  }

  public void noteDeath(Fiber f) {
    // Wave 29V: guarded so fast runtime allocates no event string.
    if (!FAST_RUNTIME) {
      recordDeathCold(f);
    }
  }

  /** Raise-site release (TD-1): wake the request's sender when claimRaised wins. */
  static void releaseSenderAtRaise(Fiber target, AsyncReq req) {
    if (req == null || req.sender == null) {
      return;
    }
    Scheduler s = target.scheduler;
    if (s == null) {
      return;
    }
    s.releaseThrowToSender(req.sender, target, "delivered");
  }
}
