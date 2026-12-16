// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.PriorityQueue;

/**
 * Timer service (Goal 0010; Goal 0023/0024 Blocker migration). Virtual-time
 * mode is deterministic; real-time mode uses {@link System#nanoTime()} with
 * test tolerances declared in the freeze (±50 ms). REAL mode is driven by
 * {@link #fireDue()} from the scheduler ingress or test harness — no private
 * driver thread.
 *
 * <p>W1.2 Decision 2: close/shutdown never clears {@code blockedOn} from a
 * foreign thread; unsettled waiters receive {@link MessageBlockedIndefinitely}
 * with {@link HsException#RESOURCE_CLOSED} via {@link Waker#postToOwner}.
 *
 * <p>Blocker shape (Goal 0024 TIMERSERVICE-BLOCKER-ADOPTED): the per-wait
 * {@link Handle} is the {@link Blocker}, so {@code blockedOn} stays a {@code
 * Handle} and every instanceof classifier (interruptibility, thread status,
 * snapshot park class, idle pump) keeps working. MVar-style unlink-in-cancel
 * for genuinely live waits: {@link Handle#cancel} unlinks a BLOCKED-edge
 * wait. A shutdown-selected close is settled at selection (edge to CANCELLED
 * under {@link RtsLock#LOCK}, retained in traced state), so a late-async
 * cancel observes a settled edge and reports {@link CancelResult#LOST}
 * without mutation. Settled-but-unapplied completions stay in the explicitly
 * traced {@code edges} list until the owner applies them; the accepted
 * exact-token owner close-apply invokes the captured {@link
 * Handle#afterWake} after detach, which prunes the deadline queue and the
 * traced edge — never only in a Java-local batch, and never from a
 * late-async cancel.
 */
public final class TimerService {
  public enum Mode {
    VIRTUAL,
    REAL
  }

  public static final class Handle implements Blocker {
    /** Owning service; null only for direct-constructed orphans (tests). */
    final TimerService service;
    final long id;
    final long deadline;
    /**
     * Absolute {@code System.nanoTime()} deadline (REAL mode; saturated on
     * overflow). The ms {@link #deadline} is only the queue-ordering /
     * {@code peekNextDeadline} projection (ceiling of the delay): firing
     * against truncated ms clocks alone can wake up to 1ms EARLY
     * (ThreadDelay001 never-early), so REAL due-ness compares this field.
     * Unused in VIRTUAL mode.
     */
    final long deadlineNanos;
    final Fiber fiber;
    final WaitEdge edge;
    boolean cancelled;

    Handle(long id, long deadline, Fiber fiber, WaitEdge edge) {
      this(null, id, deadline, Long.MAX_VALUE, fiber, edge);
    }

    Handle(TimerService service, long id, long deadline, Fiber fiber, WaitEdge edge) {
      this(service, id, deadline, Long.MAX_VALUE, fiber, edge);
    }

    Handle(
        TimerService service, long id, long deadline, long deadlineNanos, Fiber fiber,
        WaitEdge edge) {
      this.service = service;
      this.id = id;
      this.deadline = deadline;
      this.deadlineNanos = deadlineNanos;
      this.fiber = fiber;
      this.edge = edge;
    }

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    /**
     * Link this wait into the service deadline queue and traced edges.
     * Called by {@link Fiber#park} under {@link RtsLock#LOCK} after all park
     * validation, so a refused park enqueues nothing.
     */
    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      if (fiber != this.fiber || edge != this.edge) {
        throw new IllegalStateException("timer link without the armed (fiber, edge)");
      }
      if (service == null) {
        throw new IllegalStateException("timer link without a service");
      }
      service.q.add(this);
      service.edges.add(edge);
      service.refreshNextDeadlineLocked();
    }

    /**
     * Owner/async cancel with exact {@code (fiber, token)} identity. A live
     * (BLOCKED-edge) wait is settled, unlinked from the deadline queue, and
     * pruned from traced state ({@link CancelResult#REMOVED}). Anything else —
     * identity mismatch, a settled edge (fired, publicly cancelled, or
     * shutdown-selected), or an orphan handle — reports {@link
     * CancelResult#LOST} without mutation, so a selected-but-unapplied
     * completion is never undone and stays traced for the owner apply. The
     * owner close-apply's {@code cancel} likewise observes {@code LOST}; the
     * accepted exact-token close completes cleanup via {@link #afterWake}
     * after detach. A late-async cancel never calls {@code afterWake}.
     */
    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      TimerService svc = service;
      if (svc == null) {
        return CancelResult.LOST;
      }
      synchronized (RtsLock.LOCK) {
        if (fiber != this.fiber || token != this.edge) {
          return CancelResult.LOST;
        }
        if (edge.state() != WaitEdge.State.BLOCKED) {
          return CancelResult.LOST;
        }
        cancelled = true;
        edge.tryCancel();
        svc.removeHandle(this);
        svc.pruneEdgeLocked(edge);
        svc.note("timer-cancel");
        return CancelResult.REMOVED;
      }
    }

    /**
     * Owner completion-application prune: removes exactly this {@code (fiber,
     * token)} wait from the deadline queue and traced state. Invoked by the
     * owner after detach on both the wake path and the accepted exact-token
     * close path (a late-async cancel never calls this). Foreign identities
     * are a no-op.
     */
    @Override
    public void afterWake(Fiber fiber, Object token) {
      TimerService svc = service;
      if (svc == null || fiber != this.fiber || token != this.edge) {
        return;
      }
      synchronized (RtsLock.LOCK) {
        svc.removeHandle(this);
        svc.pruneEdgeLocked(this.edge);
      }
    }

    /**
     * Async/delivery settlement: settle edge without clearing blockedOn.
     * Caller holds {@link RtsLock#LOCK} (select/cancel/terminal-under-guard,
     * post-outside discipline).
     */
    boolean cancelSelf() {
      if (cancelled) {
        return false;
      }
      cancelled = true;
      return edge.tryCancel();
    }
  }

  private final Mode mode;
  private final List<String> trace;
  /**
   * Deadline queue; guarded by {@link RtsLock#LOCK}.
   *
   * <p>Note [REAL queue order is the nano deadline]: REAL due-ness compares
   * {@link Handle#deadlineNanos}, so the REAL queue must order by it first.
   * Ordering by the ceiled ms projection first strands an early-nanos
   * handle behind a later-nanos handle whose truncated-ms deadline is
   * smaller (armed just before a ms boundary with a sub-ms tail vs armed
   * just after it): {@link #fireDue} polls only from the head, and
   * {@link #hasDueFast} probes only the head's nanos, so the early handle
   * fires up to ~1ms late. VIRTUAL mode has no nano clock, so it keeps
   * the ms deadline first; the id tiebreak makes both orders total. The
   * queue is built in the constructor (after {@link #mode} is assigned)
   * because the comparator reads the blank-final mode.
   */
  private final PriorityQueue<Handle> q;
  /**
   * Explicitly traced service state: live waits plus selected-but-unapplied
   * completions (fired wakes, public-cancel wakes, posted closes). Guarded by
   * {@link RtsLock#LOCK}; pruned exactly at owner apply/unlink, never at
   * selection.
   */
  private final List<WaitEdge> edges = new ArrayList<>();
  private long virtualNow;
  /**
   * Wave 29AM: plain monotonic timer id, guarded by {@link RtsLock#LOCK}.
   * Every {@link #arm} already serializes on that lock for the park, so the
   * pre-lock {@code AtomicLong} CAS was pure overhead: the lock-held
   * increment below is exact (same 1-based monotonic sequence) with no CAS.
   */
  private long nextId = 1L;
  private long realEpoch = System.nanoTime();
  /**
   * Wave 29I: earliest deadline in {@link #q}, or {@link Long#MAX_VALUE}
   * when empty. Updated under {@link RtsLock#LOCK} on every queue
   * mutation; read lock-free by {@link #fireDue} and {@link #hasDueFast}
   * so the scheduler ingress skips the clock, the allocation, and the
   * lock on the empty/not-due fast path. Volatile for safe lock-free
   * publication (a stale read only delays a fire to the next tick).
   */
  private volatile long nextDeadline = Long.MAX_VALUE;
  /**
   * Wave 29V, w277-s3a: the queue head's absolute {@code deadlineNanos},
   * published under {@link RtsLock#LOCK} alongside {@link #nextDeadline} so
   * the scheduler ingress can probe REAL due-ness with one compare (no
   * division, no allocation, no lock). Valid only in REAL mode with a
   * non-empty queue; otherwise {@link #hasDueFast} falls back to the exact
   * {@code now() >= min} formula. (Pre-w277 this re-derived
   * {@code realEpoch + min * 1_000_000L} from the truncated ms deadline,
   * which is exactly the up-to-1ms-early fire ThreadDelay001 forbids.)
   *
   * <p>Publication order is nanos, valid flag, then {@link #nextDeadline};
   * the lock-free reader observes them in the reverse order, so observing
   * the newest deadline implies observing its matching nanos snapshot. A
   * merely stale read behaves exactly like the pre-29V stale
   * {@code nextDeadline} read (a fire delayed to the next tick at most);
   * {@link #fireDue} always re-checks under the lock with the exact formula.
   */
  private volatile long nextDeadlineNanos = Long.MAX_VALUE;
  private volatile boolean nextDeadlineNanosValid = false;

  /** Caller holds {@link RtsLock#LOCK}. */
  private void refreshNextDeadlineLocked() {
    if (q.isEmpty()) {
      nextDeadlineNanosValid = false;
      nextDeadlineNanos = Long.MAX_VALUE;
      nextDeadline = Long.MAX_VALUE;
      return;
    }
    long min = q.peek().deadline;
    if (mode == Mode.REAL) {
      nextDeadlineNanos = q.peek().deadlineNanos;
      nextDeadlineNanosValid = true;
    } else {
      nextDeadlineNanosValid = false;
      nextDeadlineNanos = Long.MAX_VALUE;
    }
    nextDeadline = min;
  }

  /** Append one trace event unless this service runs over {@link StmTxn#NO_TRACE}. */
  private void note(String ev) {
    if (trace != null && trace != StmTxn.NO_TRACE) {
      trace.add(ev);
    }
  }

  /**
   * Wave 29I: lock-free due probe for the scheduler ingress. True when a
   * deadline is armed and the clock has reached it; false when empty or
   * nothing is due yet. Takes no lock and allocates nothing.
   */
  boolean hasDueFast() {
    long min = nextDeadline;
    if (min == Long.MAX_VALUE) {
      return false;
    }
    // Wave 29V/w277: REAL-mode division-free probe against the head's
    // absolute nano deadline (never-early at ns precision, unlike the
    // truncated-ms formula).
    if (mode == Mode.REAL && nextDeadlineNanosValid) {
      long end = nextDeadlineNanos;
      return System.nanoTime() >= end;
    }
    return now() >= min;
  }

  /** Test hook: the earliest armed deadline, or {@link Long#MAX_VALUE} when empty. */
  long peekNextDeadline() {
    return nextDeadline;
  }

  public TimerService(Mode mode, List<String> trace) {
    this.mode = mode;
    this.trace = trace;
    // See Note [REAL queue order is the nano deadline] on the queue field.
    this.q =
        new PriorityQueue<>(
            (a, b) -> {
              int c;
              if (mode == Mode.REAL) {
                c = Long.compare(a.deadlineNanos, b.deadlineNanos);
                if (c != 0) {
                  return c;
                }
                c = Long.compare(a.deadline, b.deadline);
              } else {
                c = Long.compare(a.deadline, b.deadline);
                if (c != 0) {
                  return c;
                }
                c = Long.compare(a.deadlineNanos, b.deadlineNanos);
              }
              return c != 0 ? c : Long.compare(a.id, b.id);
            });
  }

  public long now() {
    if (mode == Mode.VIRTUAL) {
      return virtualNow;
    }
    return (System.nanoTime() - realEpoch) / 1_000_000L; // ms
  }

  public void advanceVirtual(long deltaMs) {
    if (mode != Mode.VIRTUAL) {
      throw new IllegalStateException("not virtual");
    }
    // Saturate, never wrap: a wrapped-negative clock would make every
    // armed deadline spuriously due (or strand them past negativity).
    try {
      virtualNow = Math.addExact(virtualNow, deltaMs);
    } catch (ArithmeticException overflow) {
      virtualNow = deltaMs > 0 ? Long.MAX_VALUE : Long.MIN_VALUE;
    }
    fireDue();
  }

  /**
   * Owner discipline for the park path (P1-4, O2T-2). A carrier that is
   * neither the capability owner nor the fiber's registered bound carrier
   * (See Note [Bound carrier park admission] in {@link Scheduler}) is
   * refused loudly with no mutation. The bound owner, the fiber's own
   * bound carrier, and the unbound/schedulerless legacy path park as
   * before.
   * RUNNING/ResumePoint preconditions are enforced by {@link Fiber#park}
   * (Goal 0023 Blocker migration); O2T-2-era probes that park without a
   * ResumePoint now observe the refusal.
   */
  private void refuseForeignCarrier(Fiber fiber) {
    // B3 I/O hot-path cold outlining: refusal construction rides cold
    // helpers so this per-arm gate carries zero string concatenation.
    if (fiber == null) {
      throw new NullPointerException("fiber");
    }
    Scheduler s = fiber.scheduler;
    if (s == null) {
      return;
    }
    int cap = fiber.capId;
    if (cap < 0 || cap >= s.caps.size()) {
      throw refuseBadCap(cap);
    }
    Thread owner = s.caps.get(cap).carrier;
    Thread self = Thread.currentThread();
    if (owner == null || owner == self || s.isBoundCarrierFor(fiber, self)) {
      return;
    }
    synchronized (RtsLock.LOCK) {
      noteRefuseForeign(fiber);
    }
    throw refuseForeign(fiber);
  }

  /** B3 I/O hot-path cold outlining: cold bad-cap refusal constructor. */
  private static IllegalStateException refuseBadCap(int cap) {
    return new IllegalStateException("timer: fiber cap " + cap + " names no capability");
  }

  /** B3 I/O hot-path cold outlining: cold foreign-carrier trace note. */
  private void noteRefuseForeign(Fiber fiber) {
    note("timer-refuse-foreign " + fiber.id);
  }

  /** B3 I/O hot-path cold outlining: cold foreign-carrier refusal constructor. */
  private static IllegalStateException refuseForeign(Fiber fiber) {
    return new IllegalStateException("timer: foreign carrier parks fiber " + fiber.id);
  }

  /**
   * Park {@code fiber} until {@code delayMs} elapses. Validation (foreign
   * carrier, ResumePoint, RUNNING) precedes every mutation: a refused arm
   * throws {@link IllegalStateException} and leaves the run queue, the
   * service queue, and the fiber fields unchanged. A valid arm links via
   * {@link Fiber#park} (BLOCKED + dequeue under {@link RtsLock#LOCK}).
   */
  public Handle arm(Fiber fiber, long delayMs) {
    long delayNanos;
    try {
      delayNanos = Math.multiplyExact(delayMs, 1_000_000L);
    } catch (ArithmeticException overflow) {
      delayNanos = delayMs > 0 ? Long.MAX_VALUE : Long.MIN_VALUE;
    }
    return armNanos(fiber, delayNanos);
  }

  /**
   * Park {@code fiber} for {@code delayNanos} nanoseconds at full REAL
   * precision: the absolute nano deadline is saturated-exact from the arm
   * instant, so REAL firing is never early (ThreadDelay001). The ms
   * deadline kept for queue ordering / {@link #peekNextDeadline} ceilings
   * the delay to whole ms (division-first, overflow-free). {@code
   * delayNanos <= 0} settles immediately, exactly as {@code delayMs <= 0}
   * did. VIRTUAL mode fires on the ms deadline as before.
   */
  public Handle armNanos(Fiber fiber, long delayNanos) {
    refuseForeignCarrier(fiber);
    // Wave 19 Track 4: an armed timeout can interrupt an unbounded loop, so
    // arming ends the speculation before the fiber parks on the deadline.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    long armInstant = System.nanoTime();
    long delayMs =
        delayNanos <= 0 ? delayNanos / 1_000_000L : (delayNanos - 1) / 1_000_000L + 1;
    // Note [Timer deadline saturation] (mirrors TimeoutOps.arm): the raw
    // sums wrap negative for a huge delay at a positive clock, which would
    // fire immediately instead of never-early. Exact arithmetic saturates
    // overflow to the matching extreme (due-or-never, never wrapped).
    long deadline;
    try {
      deadline = Math.addExact(now(), delayMs);
    } catch (ArithmeticException overflow) {
      deadline = delayMs > 0 ? Long.MAX_VALUE : Long.MIN_VALUE;
    }
    long deadlineNanos;
    try {
      deadlineNanos = Math.addExact(armInstant, delayNanos);
    } catch (ArithmeticException overflow) {
      deadlineNanos = delayNanos > 0 ? Long.MAX_VALUE : Long.MIN_VALUE;
    }
    // W20-3 already-due fast path: delayNanos <= 0 makes deadline <= now()
    // by construction, so the timer is due before it is even queued. Settle
    // it on the spot instead of waiting for the next ingress fireDue: same
    // BLOCK, same edge settlement, same "timer-arm"+"timer-fire" trace, wake
    // posted outside the lock — observationally identical to arm plus an
    // instant ingress fire, minus the queue insert/remove round-trip. A
    // later cancel observes the standard post-fire outcome (false / LOST),
    // exactly as if the ingress had fired it first.
    if (delayNanos <= 0) {
      Handle h;
      boolean settled = false;
      synchronized (RtsLock.LOCK) {
        h = newArmedHandleLocked(fiber, deadline, deadlineNanos);
        // Wave 29Z: already under RtsLock.LOCK; lock-held park skips the
        // reentrant monitor round-trip on every timeout arm.
        Fiber.parkResourceLocked(fiber, h, h.edge);
        note("timer-arm");
        if (!h.cancelled && h.edge.tryAwake()) {
          removeHandle(h);
          note("timer-fire");
          settled = true;
        }
      }
      if (settled) {
        postWake(h);
      }
      return h;
    }
    synchronized (RtsLock.LOCK) {
      Handle h = newArmedHandleLocked(fiber, deadline, deadlineNanos);
      // Wave 29Z: already under RtsLock.LOCK; lock-held park skips the
      // reentrant monitor round-trip on every timeout arm.
      Fiber.parkResourceLocked(fiber, h, h.edge);
      note("timer-arm");
      return h;
    }
  }

  /**
   * Wave 29AM: build the armed timer pair with the next id. The id leaves the
   * old {@code AtomicLong} CAS: every caller already holds {@link
   * RtsLock#LOCK} for the park that follows, so the lock-held increment is
   * exact (same 1-based monotonic sequence) with no CAS. A refused park still
   * enqueues nothing: the pair is only linked by the {@code parkResourceLocked}
   * call that follows in the same critical section.
   *
   * <p>Caller holds {@link RtsLock#LOCK}.
   */
  private Handle newArmedHandleLocked(Fiber fiber, long deadline, long deadlineNanos) {
    long id = nextId++;
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.TIMER,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            this,
            fiber,
            id);
    return new Handle(this, id, deadline, deadlineNanos, fiber, edge);
  }

  /**
   * W20-3: drop {@code h} from the deadline queue, polling when it is the
   * head (the uncontended single-shot shape: O(log n)) and scanning only
   * otherwise. Wave 29AI sub-5x: the lone-timer shape ({@code
   * System.Timeout.timeout} arms exactly one deadline and cancels it before
   * anything else is armed) clears in O(1) with no sift and no {@code
   * equals} scan. Caller holds {@link RtsLock#LOCK}.
   */
  private void removeHandle(Handle h) {
    if (q.size() == 1 && q.peek() == h) {
      // Lone-timer cancel (the timeout-wrapper steady state): clear in O(1)
      // with no poll sift. Any other shape keeps the exact poll/scan below.
      q.clear();
    } else if (q.peek() == h) {
      q.poll();
    } else {
      q.remove(h);
    }
    refreshNextDeadlineLocked();
  }

  /**
   * Cancel a timer. Settlement plus the deadline-queue change run under
   * {@link RtsLock#LOCK}; the wake posts outside the guard so cancel cannot
   * strand a fiber (adversarial M4). Owner apply clears {@code blockedOn}
   * and prunes the retained edge ({@link Handle#afterWake}); already-settled
   * handles report {@code false} and post nothing (exactly-once completion).
   */
  public boolean cancel(Handle h) {
    TimerService svc = h.service;
    Fiber f = h.fiber;
    Scheduler s = f != null ? f.scheduler : null;
    synchronized (RtsLock.LOCK) {
      if (!h.cancelSelf()) {
        return false;
      }
      if (svc != null) {
        svc.removeHandle(h);
      }
      note("timer-cancel");
      // Wave 29Z: single-cap cancel-before-fire direct wake. The edge is
      // already settled (CANCELLED) and the deadline queue entry removed, so
      // when the cancelling carrier is the sole capability's owner with an
      // empty inbox, detach + requeue inline: zero MessageWakeup allocation
      // and no inbox/drain round-trip per timeout cancel (every cancelRound
      // iteration). Otherwise the exact message fallback below applies.
      if (svc != null && s != null && s.timers() == svc && s.tryDirectWakeLocked(f, h.edge, h)) {
        svc.pruneEdgeLocked(h.edge);
        return true;
      }
    }
    postWake(h);
    return true;
  }

  /**
   * Fire all due timers; call from virtual advance, scheduler ingress, or
   * real poll. Selection (deadline scan, edge settle, trace) runs under
   * {@link RtsLock#LOCK}; the wake posts run outside the guard. A selected
   * completion stays in traced service state until the owner applies it.
   */
  public int fireDue() {
    // Wave 29I: lock-free/alloc-free fast path — empty or nothing due yet
    // skips the lock and the batch allocation entirely.
    long min = nextDeadline;
    if (min == Long.MAX_VALUE) {
      return 0;
    }
    long t = now();
    if (t < min
        && (mode != Mode.REAL
            || !nextDeadlineNanosValid
            || System.nanoTime() < nextDeadlineNanos)) {
      // REAL nano deadlines can be due up to 1ms before the truncated ms
      // clock reaches the (ceiled) ms projection; the lock check below is
      // authoritative either way.
      return 0;
    }
    List<Handle> due = null;
    synchronized (RtsLock.LOCK) {
      long nowNanos = mode == Mode.REAL ? System.nanoTime() : 0L;
      while (!q.isEmpty() && isDue(q.peek(), t, nowNanos)) {
        Handle h = q.poll();
        if (h.cancelled) {
          continue;
        }
        if (!h.edge.tryAwake()) {
          continue;
        }
        note("timer-fire");
        if (due == null) {
          due = new ArrayList<>(4);
        }
        due.add(h);
      }
      refreshNextDeadlineLocked();
    }
    if (due == null) {
      return 0;
    }
    for (Handle h : due) {
      postWake(h);
    }
    // Wave 19 Track 4: a fired timeout is an interrupt of the unbounded
    // lane; invalidate before the posted wakes are applied.
    RtsSwitchPoints.invalidateSingleFiberUnbounded();
    return due.size();
  }

  /** REAL due-ness is the absolute nano deadline; VIRTUAL is the ms deadline. */
  private boolean isDue(Handle h, long tMs, long nowNanos) {
    return mode == Mode.REAL ? nowNanos >= h.deadlineNanos : h.deadline <= tMs;
  }

  private void postWake(Handle h) {
    Fiber f = h.fiber;
    Object token = h.edge;
    if (f.scheduler != null) {
      f.scheduler.postToOwner(f, new MessageWakeup(f, token));
    }
    // No foreign blockedOn clear (Decision 2).
  }

  /**
   * Tear down: post {@link HsException#RESOURCE_CLOSED} for every live waiter
   * via {@link Waker#postToOwner}; never clear {@code blockedOn} here.
   * Selection runs under {@link RtsLock#LOCK}, posts outside. Already-settled
   * handles are skipped, so each live wait posts exactly once. Selection
   * settles the edge (BLOCKED to CANCELLED), so a before-owner late-async
   * cancel reports {@link CancelResult#LOST} with the wait and the traced
   * root retained; a selected close stays traced until the owner close-apply
   * prunes it via {@link Handle#afterWake}.
   */
  public void shutdown() {
    List<Handle> pending = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Iterator<Handle> it = q.iterator(); it.hasNext(); ) {
        Handle h = it.next();
        if (h.cancelled || h.edge.state() != WaitEdge.State.BLOCKED) {
          continue;
        }
        h.cancelled = true;
        h.edge.tryCancel();
        pending.add(h);
        it.remove();
      }
      refreshNextDeadlineLocked();
    }
    for (Handle h : pending) {
      postClosed(h);
    }
  }

  private void postClosed(Handle h) {
    Fiber f = h.fiber;
    if (f.scheduler == null) {
      return;
    }
    f.scheduler.postToOwner(
        f,
        new MessageBlockedIndefinitely(
            f, new HsException(HsException.RESOURCE_CLOSED, null), h.edge));
  }

  /**
   * Explicitly traced service state (M3 plus selected-unapplied retention):
   * live BLOCKED edges and completions selected but not yet applied by the
   * owner (fired wakes, public-cancel wakes, posted closes). Pruned exactly
   * at owner apply/unlink.
   */
  public List<WaitEdge> waitEdges() {
    synchronized (RtsLock.LOCK) {
      return List.copyOf(edges);
    }
  }

  /**
   * Caller holds {@link RtsLock#LOCK}. Removes {@code e} by identity. Wave
   * 29V: backward indexed loop — zero allocation (no lambda, no
   * {@code BitSet}), O(1) for the common 1-element {@code timeout} case, and
   * every identity match is removed in one pass. Wave 29AI sub-5x: the
   * just-armed edge sits at the tail (link appends), so an immediate cancel
   * prunes it with one indexed remove and no scan; anything else keeps the
   * exact loop.
   */
  private void pruneEdgeLocked(WaitEdge e) {
    int n = edges.size();
    if (n > 0 && edges.get(n - 1) == e) {
      edges.remove(n - 1);
      n--;
      for (int i = n - 1; i >= 0; i--) {
        if (edges.get(i) == e) {
          edges.remove(i);
        }
      }
      return;
    }
    for (int i = n - 1; i >= 0; i--) {
      if (edges.get(i) == e) {
        edges.remove(i);
      }
    }
  }
}
