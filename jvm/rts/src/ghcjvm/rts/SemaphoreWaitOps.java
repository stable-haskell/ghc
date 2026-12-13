// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.util.ArrayDeque;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;

/**
 * Exact {@code sem_wait} lane for the pinned unix-2.8.8.0
 * {@code System.Posix.Semaphore} capi rows (ff48.tsv labels ZC3/ZC2):
 * {@code sem_waitSafe} ({@code capi safe "semaphore.h sem_wait"},
 * {@code (Ptr ()) -> IO CInt}) and {@code sem_waitInterruptible}
 * ({@code capi interruptible "semaphore.h sem_wait"}, same shape).
 * Owned and entered through {@link PosixSemaphoreOps}; this file is
 * only the wait machinery.
 *
 * <p>Never blocks any worker pool or capability: the blocking
 * {@code sem_wait} downcall is never issued on any thread. Each park
 * is served by bounded {@code sem_trywait} attempts
 * ({@link PosixSemaphoreOps#trywaitOnce}) -- first on the single
 * daemon worker after the park, then once per slice while the
 * semaphore stays unavailable (EAGAIN) or a signal interrupts the
 * attempt (EINTR, retried in place exactly like the pinned
 * {@code throwErrnoIfMinus1Retry_} wrappers). A successful trywait
 * is the claim: the atomic decrement either settles this waiter or,
 * when cancellation won the race below, is handed straight back
 * with {@code sem_post} ({@link PosixSemaphoreOps#postOnce}), so a
 * cancelled wait never eats a token. {@code sem_post} of a just-
 * decremented token can only fail on a pathological concurrent
 * fill to SEM_VALUE_MAX or a dead handle; that restores nothing, so
 * it kills the lane loudly (worker-death channel) instead of
 * silently losing the count.
 *
 * <p>Safe vs interruptible is the blocker, nothing else: the safe
 * lane declares {@link Interruptibility#UNINTERRUPTIBLE} (async
 * cancel reports NOT_INTERRUPTIBLE and stays queued for
 * post-completion delivery, the GHC {@code safe} contract and the
 * {@code SafeIoOps} lane discipline); the interruptible lane
 * declares {@link Interruptibility#INTERRUPTIBLE} (cancel unlinks
 * a live waiter, REMOVED). A {@code throwTo} landing before the
 * park raises instead of parking ({@code ProcessWaitOps}
 * preparkRaise discipline), so no attempt is ever made for a fiber
 * whose async exception is already deliverable: cancellation
 * before the claim costs no token by construction.
 *
 * <p>Claim-before-completion (See Note [Claim status before posting
 * completion] in {@code ProcessWaitOps}): the worker settles the
 * waiter under {@link RtsLock} before releasing its handle lease
 * or posting {@link MessageSafeIoComplete}; from that instant
 * cancel reports LOST and the fiber wakes with result 0 -- the
 * async exception is delivered after the completed wait, exactly
 * like C. The completion rides the existing safe-io apply (result
 * in {@code w[0]}, errno cell iff result is -1; failure text
 * faults), no new message kind.
 *
 * <p>Handle lifetime: the waiter carries the validated libc
 * {@code sem_t*} segment plus a {@link NativeOpLease} pin on the
 * guest handle and one active-wait registration in the
 * {@code PosixSemaphoreOps} LIVE registry, both taken by the leg
 * before submit. Ownership of both passes at submit; each is
 * released exactly once on every exit (settle, cancel, detach,
 * drain, worker death), arbitrated by the waiter flag under
 * {@code RtsLock}. While the registration is live {@code sem_close}
 * refuses under the LIVE lock (POSIX leaves {@code sem_wait} racing
 * {@code sem_close} undefined), and every attempt re-checks
 * liveness and downcalls under that same lock
 * ({@link PosixSemaphoreOps#trywaitOnce}), so a handle closed before
 * registration settles -1 with EBADF instead of downcalling into a
 * dead descriptor -- and the close refusal never blocks, so it
 * cannot starve the waiter or the {@code sem_post} that wakes it.
 * No native call and no completion post ever runs under
 * {@link RtsLock#LOCK}.
 *
 * <p>Integrator wiring: {@code WaitEdge.Kind.SEMAPHORE_WAIT} plus
 * its {@code ThreadOps} BLOCKED_ON_C_CALL case;
 * {@code SemaphoreWaitOps.detach(this)} in scheduler shutdown; the
 * snapshot {@link #hasRequest} hook for the parked continuation;
 * {@code SemaphoreWaitOps.hasPendingFor} in the idle-root foreign
 * wait and {@code SemaphoreWaitOps.close()} at the process-exit
 * boundary in {@code Main}; and the {@code lowerRtsCall.table} rows
 * for {@code PosixSemaphoreOps.sem_waitSafe} /
 * {@code sem_waitInterruptible}.
 */
public final class SemaphoreWaitOps {
  private SemaphoreWaitOps() {}

  /** Max concurrent parked semaphore waits across both lanes. */
  static final int CAPACITY = 64;

  /** Worker slice pause between attempt rounds (scheduling quantum). */
  private static final long SLICE_NANOS = 5_000_000L;

  private static final Object PARK_BLOCKER = new Object();

  /** One parked {@code sem_wait}. Fields guarded by {@link RtsLock#LOCK}. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;
    final SemaphoreLane lane;
    final NativeSegment owner;
    final MemorySegment sem;
    final NativeOpLease lease;
    boolean settled;
    boolean dropped;
    boolean inFlight;
    boolean leaseReleased;

    Waiter(Fiber fiber, WaitEdge edge, SemaphoreLane lane,
        NativeSegment owner, MemorySegment sem, NativeOpLease lease) {
      this.fiber = fiber;
      this.edge = edge;
      this.lane = lane;
      this.owner = owner;
      this.sem = sem;
      this.lease = lease;
    }

    /** Caller holds RtsLock. Takes the lease to release outside the lock, once. */
    NativeOpLease takeLeaseLocked() {
      if (leaseReleased) {
        return null;
      }
      leaseReleased = true;
      return lease;
    }
  }

  /**
   * Row-specific lane and {@link Blocker}. The waiter stays linked
   * until the owner applies the wake; {@code cancel} unlinks a
   * still-live waiter on the interruptible lane (its claim, if
   * already taken, is restored by the worker), while the safe lane
   * refuses cancellation without mutating anything; settled
   * reports LOST on both.
   */
  static final class SemaphoreLane implements Blocker {
    final boolean interruptible;
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    Waiter linking = null;

    SemaphoreLane(boolean interruptible) {
      this.interruptible = interruptible;
    }

    @Override
    public Interruptibility interruptibility() {
      return interruptible ? Interruptibility.INTERRUPTIBLE : Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Waiter w = linking;
      if (w == null || w.fiber != fiber || w.edge != edge) {
        throw new IllegalStateException("SemaphoreLane.link without a submitted waiter");
      }
      waiters.addLast(w);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      NativeOpLease toRelease = null;
      Waiter releaseWaiter = null;
      CancelResult result;
      synchronized (RtsLock.LOCK) {
        result = CancelResult.LOST;
        for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
          Waiter w = it.next();
          if (w.fiber == fiber && w.edge == token) {
            if (w.settled) {
              return CancelResult.LOST;
            }
            if (!interruptible) {
              return CancelResult.NOT_INTERRUPTIBLE;
            }
            w.dropped = true;
            it.remove();
            if (!w.inFlight) {
              toRelease = w.takeLeaseLocked();
              releaseWaiter = w;
            }
            result = CancelResult.REMOVED;
            break;
          }
        }
      }
      if (toRelease != null) {
        releaseWaiterLease(releaseWaiter, toRelease);
      }
      return result;
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      // Caller holds RtsLock (owner wake-apply); settle already
      // claimed the outcome, so this only unlinks.
      for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber == fiber && w.edge == token) {
          it.remove();
        }
      }
    }
  }

  static final SemaphoreLane SAFE_LANE = new SemaphoreLane(false);
  static final SemaphoreLane INTERRUPTIBLE_LANE = new SemaphoreLane(true);
  static volatile Throwable death = null;
  static volatile boolean shutdown = false;

  /** Lazily started daemon worker; null until the first park. */
  private static volatile Thread worker = null;

  /** Caller holds RtsLock. Starts the single worker on first park. */
  private static Thread ensureWorkerLocked() {
    Thread w = worker;
    if (w == null) {
      w = new Thread(SemaphoreWaitOps::run, "device-semwait");
      w.setDaemon(true);
      worker = w;
      w.start();
    }
    return w;
  }

  /** True while exactly this lane links exactly this request (caller holds RtsLock). */
  static boolean hasRequest(SemaphoreLane lane, Fiber f, WaitEdge token) {
    if (lane != SAFE_LANE && lane != INTERRUPTIBLE_LANE) {
      return false;
    }
    for (Waiter w : lane.waiters) {
      if (w.fiber == f && w.edge == token) {
        return true;
      }
    }
    return false;
  }

  /** True while either lane links a waiter of {@code s} (idle-root scan). */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Waiter w : SAFE_LANE.waiters) {
        if (w.fiber.scheduler == s) {
          return true;
        }
      }
      for (Waiter w : INTERRUPTIBLE_LANE.waiters) {
        if (w.fiber.scheduler == s) {
          return true;
        }
      }
      return false;
    }
  }

  /**
   * Queue one {@code sem_wait} over an already-validated handle.
   * The caller ({@link PosixSemaphoreOps} leg) has taken the handle
   * lease; ownership passes here on entry: every refusal exit
   * releases it exactly once and never parks. Returns
   * {@link Abi#BLOCK} (parked; result 0 or -1+errno at owner
   * apply), {@link Abi#RAISE} (interruptible lane only: a deliverable
   * async exception won before any attempt), or {@link Abi#FAULT}.
   */
  static int submit(Fiber f, NativeSegment owner, MemorySegment sem,
      NativeOpLease lease, boolean interruptible) {
    SemaphoreLane lane = interruptible ? INTERRUPTIBLE_LANE : SAFE_LANE;
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.SEMAPHORE_WAIT,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            lane,
            f,
            lane.nextEdge.getAndIncrement());
    Waiter w = new Waiter(f, edge, lane, owner, sem, lease);
    boolean enqueued = false;
    try {
      synchronized (RtsLock.LOCK) {
        if (interruptible && preparkRaise(f) == Abi.RAISE) {
          return Abi.RAISE;
        }
        if (death != null) {
          return refuseSubmit(f, w, "SemaphoreWaitOps: worker died: " + death);
        }
        if (shutdown) {
          return refuseSubmit(f, w, "SemaphoreWaitOps: service shut down");
        }
        if (f.scheduler == null) {
          return refuseSubmit(f, w,
              "REFUSED: SemaphoreWaitOps park requires a scheduler for completion post");
        }
        if (SAFE_LANE.waiters.size() + INTERRUPTIBLE_LANE.waiters.size() >= CAPACITY) {
          return refuseSubmit(f, w, "SemaphoreWaitOps: capacity " + CAPACITY + " exceeded");
        }
        Thread workerThread = ensureWorkerLocked();
        if (Thread.currentThread() == workerThread) {
          throw new IllegalStateException(
              "REFUSED: SemaphoreWaitOps park from the semaphore-wait worker");
        }
        lane.linking = w;
        try {
          Fiber.park(f, lane, edge);
        } finally {
          lane.linking = null;
        }
        if (f.state != FiberState.BLOCKED) {
          throw new IllegalStateException("park must BLOCK without wakeCredits");
        }
        enqueued = lane.waiters.contains(w);
        f.scheduler.block(f);
        LockSupport.unpark(workerThread);
        return Abi.BLOCK;
      }
    } catch (RuntimeException e) {
      // Park-entry failure: drop any linkage so the worker never
      // attempts an unparked fiber; the finally below releases the
      // lease (enqueued stays false unless the park completed).
      synchronized (RtsLock.LOCK) {
        if (lane.waiters.remove(w)) {
          w.dropped = true;
          // Unlinked here, so the finally must release the lease
          // even if the park itself completed before the failure.
          enqueued = false;
        }
      }
      if (e.getMessage() != null && e.getMessage().startsWith("REFUSED:")) {
        throw e;
      }
      return f.fault(e.getMessage() != null ? e.getMessage()
          : "REFUSED: SemaphoreWaitOps could not park the fiber");
    } finally {
      if (!enqueued) {
        NativeOpLease toRelease;
        synchronized (RtsLock.LOCK) {
          toRelease = w.leaseReleased ? null : w.takeLeaseLocked();
        }
        releaseWaiterLease(w, toRelease);
      }
    }
  }

  /** Caller holds RtsLock. Releases the waiter lease and faults the fiber. */
  private static int refuseSubmit(Fiber f, Waiter w, String message) {
    NativeOpLease lease = w.takeLeaseLocked();
    if (lease != null) {
      releaseWaiterLease(w, lease);
    }
    return f.fault(message);
  }

  /**
   * Releases one waiter's handle lease and its LIVE active-wait
   * registration together. Call exactly once per taken lease (the
   * {@code leaseReleased} flag arbitrates); in the claim-restore
   * path this runs only after the restoring {@code sem_post}, so a
   * racing close can never free the handle under the restore.
   */
  private static void releaseWaiterLease(Waiter w, NativeOpLease lease) {
    if (lease != null) {
      lease.release();
      PosixSemaphoreOps.releaseWaitHandle(w.owner);
    }
  }

  /** Pre-park async delivery (see {@code ProcessWaitOps.preparkRaise}). Caller holds RtsLock. */
  private static int preparkRaise(Fiber f) {
    if (f.raised != null) {
      return Abi.RAISE;
    }
    if (f.deferredAsync == null && !f.hasPendingAsync()) {
      return -1;
    }
    AsyncHarness h = f.asyncHarness;
    if (h == null && f.scheduler != null && f.capId >= 0 && f.capId < f.scheduler.caps.size()) {
      h = f.scheduler.caps.get(f.capId).async;
    }
    if (h == null) {
      return -1;
    }
    if (AsyncHarness.deliverable(f)) {
      return h.tryDeliver(f, "semaphorewait-prepark");
    }
    if (f.mask == Abi.MASKED_INTERRUPTIBLE && f.deferredAsync == null && f.hasPendingAsync()) {
      AsyncReq req = f.pollAsync();
      if (req == null || req.state() == AsyncReq.State.REVOKED) {
        return -1;
      }
      return Dispatcher.applyCancelResult(f, req, f.clearBlockForAsync(), "semaphorewait-prepark");
    }
    return -1;
  }

  /** One attempt outcome: settled result, or still unavailable (EAGAIN/EINTR). */
  private static final class Outcome {
    boolean running;
    boolean claimed;
    int result;
    int errno;
    String failureText;
  }

  /** One bounded {@code sem_trywait} attempt (never blocks this thread). */
  private static Outcome attemptOnce(Waiter w) {
    Outcome o = new Outcome();
    try {
      // Liveness re-check and downcall run under the LIVE lock in
      // trywaitOnce; a dead handle answers -1 + EBADF there.
      int rc = PosixSemaphoreOps.trywaitOnce(w.owner, w.sem);
      if (rc == 0) {
        o.claimed = true;
        o.result = 0;
        return o;
      }
      int errno = DeviceErrno.get();
      if (errno == 0) {
        errno = DeviceErrno.EINVAL;
      }
      if (DeviceErrno.isEagainOrWouldBlock(errno) || errno == DeviceErrno.EINTR) {
        if (errno == DeviceErrno.EINTR) {
          Thread.interrupted(); // runInt re-interrupts; keep the worker slice loop paced
        }
        o.running = true;
        return o;
      }
      o.result = -1;
      o.errno = errno;
      return o;
    } catch (RuntimeException e) {
      o.failureText = "SemaphoreWaitOps attempt: " + e;
      return o;
    }
  }

  /** Worker loop: bounded attempt rounds until every waiter decides. */
  static void run() {
    try {
      for (;;) {
        if (shutdown || death != null) {
          break;
        }
        java.util.ArrayList<Waiter> snap;
        synchronized (RtsLock.LOCK) {
          snap = new java.util.ArrayList<>();
          for (Waiter w : SAFE_LANE.waiters) {
            if (!w.settled && !w.dropped) {
              snap.add(w);
            }
          }
          for (Waiter w : INTERRUPTIBLE_LANE.waiters) {
            if (!w.settled && !w.dropped) {
              snap.add(w);
            }
          }
        }
        if (snap.isEmpty()) {
          LockSupport.park(PARK_BLOCKER);
          continue;
        }
        for (Waiter w : snap) {
          attempt(w);
        }
        LockSupport.parkNanos(SLICE_NANOS);
      }
    } catch (Throwable t) {
      workerDied(t);
      return;
    }
    if (death == null) {
      drainShutdown();
    }
  }

  /**
   * One bounded attempt. A successful claim is settled under
   * {@link RtsLock} before the lease drops or the completion posts,
   * so a later cancel loses (LOST) and the fiber wakes with 0. If
   * cancellation landed while the attempt was in flight, the claim
   * is handed back with {@code sem_post} and nothing posts.
   */
  private static void attempt(Waiter w) {
    synchronized (RtsLock.LOCK) {
      if (w.settled || w.dropped || !w.lane.waiters.contains(w)) {
        return;
      }
      w.inFlight = true;
    }
    Outcome o = attemptOnce(w);
    boolean restore = false;
    boolean postCompletion = false;
    NativeOpLease toRelease = null;
    synchronized (RtsLock.LOCK) {
      w.inFlight = false;
      if (w.dropped || !w.lane.waiters.contains(w)) {
        // Cancelled or detached mid-attempt: hand a taken claim
        // straight back; an unavailable attempt took nothing.
        restore = o.claimed;
        toRelease = w.takeLeaseLocked();
      } else if (o.running) {
        return;
      } else {
        // Note [Claim the semaphore before posting completion]
        // See the class note: settled under the lock first, so a
        // concurrent cancel reports LOST even while the lease is
        // being released and the completion is in flight.
        w.settled = true;
        toRelease = w.takeLeaseLocked();
        postCompletion = true;
      }
    }
    if (restore) {
      int rc = PosixSemaphoreOps.postOnce(w.owner, w.sem);
      if (rc != 0) {
        releaseWaiterLease(w, toRelease);
        workerDied(new IllegalStateException(
            "REFUSED: SemaphoreWaitOps could not restore a cancelled claim"
                + " (sem_post rc=" + rc + ", errno=" + DeviceErrno.get() + ")"));
        return;
      }
    }
    releaseWaiterLease(w, toRelease);
    if (postCompletion) {
      w.fiber.scheduler.postToOwner(
          w.fiber,
          new MessageSafeIoComplete(w.fiber, w.edge, o.result, o.errno, o.failureText));
    }
  }

  /** Snapshot of every unsettled, undropped waiter on both lanes. Caller holds RtsLock. */
  private static java.util.ArrayList<Waiter> ownedLocked() {
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    for (Waiter w : SAFE_LANE.waiters) {
      if (!w.settled && !w.dropped) {
        owned.add(w);
      }
    }
    for (Waiter w : INTERRUPTIBLE_LANE.waiters) {
      if (!w.settled && !w.dropped) {
        owned.add(w);
      }
    }
    return owned;
  }

  private static void workerDied(Throwable cause) {
    death = cause;
    java.util.ArrayList<Waiter> owned;
    java.util.ArrayList<Waiter> leaseWaiters = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      owned = ownedLocked();
      for (Waiter w : owned) {
        w.settled = true;
        if (w.takeLeaseLocked() != null) {
          leaseWaiters.add(w);
        }
      }
    }
    for (Waiter w : leaseWaiters) {
      releaseWaiterLease(w, w.lease);
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, 0, "SemaphoreWaitOps worker died: " + cause));
      }
    }
  }

  private static void drainShutdown() {
    java.util.ArrayList<Waiter> owned;
    java.util.ArrayList<Waiter> leaseWaiters = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      owned = ownedLocked();
      for (Waiter w : owned) {
        w.settled = true;
        if (w.takeLeaseLocked() != null) {
          leaseWaiters.add(w);
        }
      }
    }
    for (Waiter w : leaseWaiters) {
      releaseWaiterLease(w, w.lease);
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, DeviceErrno.EINTR, "SemaphoreWaitOps: service shut down"));
      }
    }
  }

  /** Let the worker restore any cancelled kernel claim before process exit. */
  static void close() {
    shutdown = true;
    Thread w = worker;
    if (w == null || w == Thread.currentThread()) return;
    LockSupport.unpark(w);
    long deadline = System.nanoTime() + 5_000_000_000L;
    boolean interrupted = false;
    try {
      while (w.isAlive()) {
        long left = deadline - System.nanoTime();
        if (left <= 0) throw new IllegalStateException("semaphore worker failed to drain");
        try {
          w.join(Math.max(1L, left / 1_000_000L));
        } catch (InterruptedException e) {
          interrupted = true;
        }
      }
    } finally {
      if (interrupted) Thread.currentThread().interrupt();
    }
  }

  /** Detach one scheduler's waiters silently (scheduler shutdown). */
  static void detach(Scheduler s) {
    java.util.ArrayList<Waiter> leaseWaiters = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      detachLaneLocked(SAFE_LANE, s, leaseWaiters);
      detachLaneLocked(INTERRUPTIBLE_LANE, s, leaseWaiters);
    }
    for (Waiter w : leaseWaiters) {
      releaseWaiterLease(w, w.lease);
    }
  }

  /** Caller holds RtsLock. In-flight waiters keep their lease for the worker. */
  private static void detachLaneLocked(SemaphoreLane lane, Scheduler s,
      java.util.ArrayList<Waiter> leaseWaiters) {
    for (java.util.Iterator<Waiter> it = lane.waiters.iterator(); it.hasNext(); ) {
      Waiter w = it.next();
      if (w.fiber.scheduler == s) {
        w.dropped = true;
        it.remove();
        if (!w.inFlight) {
          if (w.takeLeaseLocked() != null) {
            leaseWaiters.add(w);
          }
        }
      }
    }
  }
}
