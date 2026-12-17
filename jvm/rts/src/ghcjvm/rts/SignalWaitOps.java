// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Asynchronous {@code sigsuspend} wait service for the pinned
 * unix-2.8.8.0 row ({@code System.Posix.Signals.awaitSignal}):
 * {@code sigsuspendSafe(Fiber,Addr)I} parks the fiber here — never
 * on a carrier, never on a {@code SafeIoOps} worker — and the
 * waiter completes with {@code -1/EINTR} only when a signal is
 * <em>actually delivered</em> through the native ingress pipe
 * and is not blocked in the waiter's guest mask snapshot.
 *
 * <p>Note [sigsuspend snapshot semantics]
 * Real {@code sigsuspend(mask)} atomically installs {@code mask}
 * as the calling thread's mask, sleeps, and restores the prior
 * mask on return. This service installs nothing on any host
 * thread: {@link PosixSuspendOps} copies the guest mask bytes
 * into an immutable snapshot at park time, and delivery tests
 * that snapshot alone. The host mask is never edited
 * ({@code sigprocmask} is not called here), so no JVM thread's
 * disposition or mask is disturbed, and the snapshot is immune
 * to later guest writes to the mask storage. A delivered signo
 * blocked in the snapshot does not wake this waiter; it is
 * retained in the bounded pending set below (in C it stays
 * pending until the real mask is restored). {@code SIGKILL}
 * and {@code SIGSTOP} cannot be blocked by any mask, so their
 * bits are ignored exactly as the kernel ignores them. When
 * several waiters could accept a delivery, the earliest parked
 * unmasked waiter takes it (the kernel's choice among
 * unblocked threads is unspecified; FIFO is the deterministic
 * local rule).
 *
 * <p>Delivery source: the single dispatch point is {@link
 * SignalIngressDrain}, which calls {@link #onDeliveredBytes}
 * only with signo bytes read from the real self-pipe after a
 * zero-timeout {@code poll(2)}. There is no polling worker, no
 * timer, and no synthetic wake: no byte, no completion.
 * Settling posts {@link MessageSafeIoComplete} {@code (-1,
 * EINTR, null failure)} to the waiter's owner inbox outside
 * {@link RtsLock#LOCK}; the generic owner apply writes
 * {@code w[0] = -1} and the fiber errno cell {@code EINTR} —
 * the exact C return the pinned caller ignores.
 *
 * <p>Note [bounded pending set and the snapshot window] A
 * delivery that settles no waiter — blocked in every parked
 * snapshot, or arriving while none is parked (the
 * raised-while-blocked pattern: the pinned caller blocks the
 * signals, raises, then {@code awaitSignal} installs an empty
 * mask) — is retained in {@link #pendingMask}: one bit per
 * signo ({@code 1..nsig()-1}, at most 64&nbsp;bits, so the set
 * is bounded by construction and duplicate deliveries
 * coalesce exactly as standard POSIX signals do). Retention
 * happens under {@link RtsLock#LOCK}, and {@link #submit}
 * re-scans the set under the same lock immediately after
 * linking the waiter, settling it at once when a pending
 * signo is deliverable under its snapshot. A delivery in the
 * snapshot-copy&rarr;park window therefore pends and is then
 * found by the scan: no lost wake, and no wake without a real
 * delivered byte. When a waiter settles for any signo, pending
 * bits blocked in its snapshot are cleared: they model
 * signals delivered-and-handled when the real mask is restored
 * on {@code sigsuspend} return (the prior mask is not modelled;
 * the handler bridge must run each handler exactly once per
 * delivery and must not re-run a signo this set merely wakes a
 * waiter with). {@link #close} and {@link #detach} clear the
 * set, so no stale pending bit can spuriously wake a waiter
 * of a later scheduler lifetime. RT-signal queueing (multiple
 * pending instances of one signo) is not modelled: the pipe
 * carries bare signi with no {@code siginfo}, so coalescing is
 * the only faithful bounded reading.
 *
 * <p>Cancellation/teardown: the lane is {@link
 * Interruptibility#UNINTERRUPTIBLE} (the pinned {@code ccall
 * unsafe} spelling; async delivery lands after the completed
 * wait). Live {@code cancel} reports {@code NOT_INTERRUPTIBLE}
 * without mutating; settled reports {@code LOST}. {@link
 * #detach(Scheduler)} drops a dead scheduler's waiters at
 * shutdown; {@link #close()} settles every waiter with a
 * failure completion (a fault, never a fabricated EINTR).
 *
 * <p>Integrator wiring (exact, integrator-owned files): add
 * {@code WaitEdge.Kind.SIGNAL_WAIT} (used below with {@code
 * RESOURCE_TO_WAITER}); add {@code SIGNAL_WAIT} to the {@code
 * ThreadOps} {@code BLOCKED_ON_C_CALL} switch arm; add the
 * {@code SIGNAL_WAIT} + {@link #hasRequest} continuation arm
 * in {@code RootSnapshot} beside {@code SEMAPHORE_WAIT}; call
 * {@code SignalWaitOps.detach(this)} in {@code Scheduler}
 * shutdown; call {@code SignalWaitOps.hasPendingFor(s)} in the
 * {@code Main} idle-root foreign-wait scan and {@code
 * SignalWaitOps.close()} at the {@code Main} process-exit
 * boundary; wire the {@code lowerRtsCall.table} row for {@code
 * PosixSuspendOps.sigsuspendSafe}.
 */
public final class SignalWaitOps {
  private SignalWaitOps() {}

  /** Max concurrent parked sigsuspend waits. */
  static final int CAPACITY = 64;

  /** SIGKILL: unblockable on both pinned profiles. */
  static final int SIGKILL = 9;

  /** One parked {@code sigsuspend}. Fields guarded by {@link RtsLock#LOCK}. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;
    final byte[] mask;
    boolean settled;
    boolean dropped;

    Waiter(Fiber fiber, WaitEdge edge, byte[] mask) {
      this.fiber = fiber;
      this.edge = edge;
      this.mask = mask;
    }
  }

  /**
   * The sigsuspend lane. The waiter stays linked until the
   * owner applies the wake ({@code afterWake} unlinks); {@code
   * cancel} never mutates a live waiter.
   */
  static final class SignalLane implements Blocker {
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    Waiter linking;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Waiter w = linking;
      if (w == null || w.fiber != fiber || w.edge != edge) {
        throw new IllegalStateException("SignalLane.link without a submitted waiter");
      }
      waiters.addLast(w);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (Waiter w : waiters) {
          if (w.fiber == fiber && w.edge == token) {
            // Settled first: the owner-apply prologue calls cancel
            // on the completing waiter and must observe LOST.
            return w.settled ? CancelResult.LOST : CancelResult.NOT_INTERRUPTIBLE;
          }
        }
      }
      return CancelResult.LOST;
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      // Caller holds RtsLock (owner wake-apply); settle already
      // claimed the outcome, so this only unlinks.
      waiters.removeIf(w -> w.fiber == fiber && w.edge == token);
    }
  }

  static final SignalLane LANE = new SignalLane();
  static volatile boolean shutdown = false;

  /**
   * Bounded pending set: bit {@code signo-1} per retained
   * delivery (see Note [bounded pending set and the snapshot
   * window]). Guarded by {@link RtsLock#LOCK}; signi are
   * validated to {@code 1..nsig()-1} with {@code nsig() <= 65},
   * so signo 64 maps to bit 63 and one {@code long} suffices.
   */
  static long pendingMask;

  private static long pendBit(int signo) {
    return 1L << (signo - 1);
  }

  /** Lowest pending signo deliverable under {@code mask}, or -1. Caller holds LOCK. */
  private static int takeDeliverablePending(byte[] mask) {
    long m = pendingMask;
    while (m != 0L) {
      int signo = Long.numberOfTrailingZeros(m) + 1;
      if (!maskContains(mask, signo)) {
        pendingMask &= ~pendBit(signo);
        return signo;
      }
      m &= m - 1L;
    }
    return -1;
  }

  /** Clear pending bits blocked in {@code mask} (restore-delivery on settle). Caller holds LOCK. */
  private static void clearBlockedPending(byte[] mask) {
    long m = pendingMask;
    while (m != 0L) {
      int signo = Long.numberOfTrailingZeros(m) + 1;
      if (maskContains(mask, signo)) {
        pendingMask &= ~pendBit(signo);
      }
      m &= m - 1L;
    }
  }

  /** Snapshot of the bounded pending set (package seam for checks/integrator). */
  static long pendingMask() {
    synchronized (RtsLock.LOCK) {
      return pendingMask;
    }
  }

  /** True while this lane links exactly this request (caller holds RtsLock). */
  static boolean hasRequest(SignalLane lane, Fiber f, WaitEdge token) {
    if (lane != LANE) {
      return false;
    }
    for (Waiter w : lane.waiters) {
      if (w.fiber == f && w.edge == token) {
        return true;
      }
    }
    return false;
  }

  /** True while the lane links a waiter of {@code s} (idle-root scan). */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (w.fiber.scheduler == s) {
          return true;
        }
      }
    }
    return false;
  }

  /** Linked waiter count (package seam for checks). */
  static int waiterCount() {
    synchronized (RtsLock.LOCK) {
      return LANE.waiters.size();
    }
  }

  /**
   * Park {@code f} on a mask snapshot. The caller has already
   * copied the guest bytes; ownership of the array passes here.
   * Returns {@link Abi#BLOCK} (parked) or {@link Abi#FAULT}.
   */
  static int submit(Fiber f, byte[] maskSnapshot) {
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.SIGNAL_WAIT,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            LANE,
            f,
            LANE.nextEdge.getAndIncrement());
    Waiter w = new Waiter(f, edge, maskSnapshot);
    boolean enqueued = false;
    boolean parked = false;
    Waiter settledByPending = null;
    try {
      synchronized (RtsLock.LOCK) {
        if (shutdown) {
          return f.fault("SignalWaitOps: service shut down");
        }
        if (f.scheduler == null) {
          return f.fault(
              "REFUSED: SignalWaitOps park requires a scheduler for completion post");
        }
        if (LANE.waiters.size() >= CAPACITY) {
          return f.fault("SignalWaitOps: capacity " + CAPACITY + " exceeded");
        }
        LANE.linking = w;
        try {
          Fiber.park(f, LANE, edge);
        } finally {
          LANE.linking = null;
        }
        if (f.state != FiberState.BLOCKED) {
          throw new IllegalStateException("park must BLOCK without wakeCredits");
        }
        enqueued = LANE.waiters.contains(w);
        f.scheduler.block(f);
        // Atomic with onDeliveredSigno's pend/settle under this
        // lock: a delivery in the snapshot-copy->park window has
        // pended above and is found here, never lost.
        if (takeDeliverablePending(w.mask) >= 0) {
          w.settled = true;
          settledByPending = w;
          clearBlockedPending(w.mask);
        }
        parked = true;
      }
    } catch (RuntimeException e) {
      synchronized (RtsLock.LOCK) {
        if (LANE.waiters.remove(w)) {
          w.dropped = true;
          enqueued = false;
        }
      }
      if (e.getMessage() != null && e.getMessage().startsWith("REFUSED:")) {
        throw e;
      }
      return f.fault(
          e.getMessage() != null
              ? e.getMessage()
              : "REFUSED: SignalWaitOps could not park the fiber");
    }
    if (parked) {
      if (settledByPending != null) {
        settledByPending.fiber.scheduler.postToOwner(
            settledByPending.fiber,
            new MessageSafeIoComplete(
                settledByPending.fiber, settledByPending.edge, -1L, DeviceErrno.EINTR, null));
      }
      return Abi.BLOCK;
    }
    return f.fault("REFUSED: SignalWaitOps could not park the fiber");
  }

  // Note [Host signal numbers in sigsuspend]
  // Match SignalInstallOps on both supported signal tables. Signal 19
  // is SIGSTOP on Linux but SIGCONT on Darwin, where a mask may block
  // it. The shared nsig() check refuses an unsupported host.
  /**
   * Snapshot membership test: bit {@code signo-1} of the guest
   * sigset bytes (Darwin 4-byte and Linux 128-byte layouts both
   * store signal {@code n} at bit {@code n-1}, little-endian
   * bit order). {@code SIGKILL}/{@code SIGSTOP} are never
   * blocked. Pure: no errno cell is touched.
   */
  static boolean maskContains(byte[] mask, int signo) {
    // See Note [Host signal numbers in sigsuspend].
    int sigStop = SignalHandlerStore.nsig() == 32 ? 17 : 19;
    if (signo == SIGKILL || signo == sigStop) {
      return false;
    }
    int bit = signo - 1;
    int index = bit >>> 3;
    if (index < 0 || index >= mask.length) {
      return false;
    }
    return (mask[index] & (1 << (bit & 7))) != 0;
  }

  /**
   * Dispatch one actually-delivered signo: settles the earliest
   * parked waiter whose snapshot does not block it, posting
   * {@code -1/EINTR} outside the lock; when no waiter can take
   * it, retains it in the bounded pending set instead of
   * dropping it (Note [bounded pending set and the snapshot
   * window]). Returns true iff a waiter settled. Corrupt signi
   * (outside {@code 1..nsig()-1}) refuse loudly;
   * {@code SignalIngressDrain} gates before dispatch, so this
   * is defense in depth.
   */
  static boolean onDeliveredSigno(int signo) {
    int bound = SignalHandlerStore.nsig();
    if (signo < 1 || signo >= bound) {
      throw new IllegalStateException(
          "REFUSED: SignalWaitOps delivered signo " + signo + " outside 1.." + (bound - 1));
    }
    Waiter settled = null;
    synchronized (RtsLock.LOCK) {
      if (shutdown) {
        return false;
      }
      for (Waiter w : LANE.waiters) {
        if (!w.settled && !w.dropped && !maskContains(w.mask, signo)) {
          w.settled = true;
          settled = w;
          break;
        }
      }
      if (settled != null) {
        pendingMask &= ~pendBit(signo);
        clearBlockedPending(settled.mask);
      } else {
        pendingMask |= pendBit(signo);
      }
    }
    if (settled == null) {
      return false;
    }
    settled.fiber.scheduler.postToOwner(
        settled.fiber,
        new MessageSafeIoComplete(
            settled.fiber, settled.edge, -1L, DeviceErrno.EINTR, null));
    return true;
  }

  /** Dispatch every signo byte of one drained ingress payload, in order. */
  static void onDeliveredBytes(byte[] payload) {
    for (byte b : payload) {
      onDeliveredSigno(b & 0xFF);
    }
  }

  /** Settle every live waiter with a failure completion (never a fake EINTR). */
  static void close() {
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      shutdown = true;
      pendingMask = 0L;
      for (Waiter w : LANE.waiters) {
        if (!w.settled && !w.dropped) {
          w.settled = true;
          owned.add(w);
        }
      }
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1L, DeviceErrno.EINTR,
                "SignalWaitOps: service shut down"));
      }
    }
  }

  /**
   * Detach one scheduler's waiters silently (scheduler
   * shutdown). Also clears the pending set: a detached
   * scheduler's retained deliveries must never spuriously wake
   * a later scheduler lifetime in this JVM.
   */
  static void detach(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      pendingMask = 0L;
      for (java.util.Iterator<Waiter> it = LANE.waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber.scheduler == s) {
          w.dropped = true;
          it.remove();
        }
      }
    }
  }
}
