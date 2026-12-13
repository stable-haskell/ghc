// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.concurrent.locks.LockSupport;

/**
 * Interruptible process-wait lane for the two pinned blocking waits:
 * {@code process-1.6.29.0} {@code ccall interruptible "waitForProcess"}
 * ({@code (PHANDLE, Ptr CInt, State#) -> CInt}; on Unix {@code PHANDLE}
 * is {@code CPid}, here carrying the {@link DirectoryAndProcessOps}
 * spawn-handle value exactly as the existing synchronous
 * {@code getProcessExitCode}/{@code terminateProcess} rows assume;
 * C returns 0 and writes the decoded exit code -- exit status, or
 * {@code -signo} on signal death -- through the pointer, -1 with
 * errno on failure) and {@code unix-2.8.8.0} {@code ccall
 * interruptible "waitpid"} ({@code (CPid, Ptr CInt, CInt, State#) ->
 * CPid}; returns the reaped pid, 0 when WNOHANG finds the child
 * still running, -1 with errno on failure; the raw wait-status word
 * lands through the pointer).
 *
 * <p>FFI descriptors (the JVM legs this lane parks behind):
 * {@code ProcessWaitOps.waitForProcess(Fiber,long,Addr)I} and
 * {@code ProcessWaitOps.waitpid(Fiber,long,Addr,long)I}. The result
 * rides {@code f.w[0]} inline, or the {@link MessageSafeIoComplete}
 * completion when parked (owner stamps {@code w[0]}, errno cell iff
 * result is -1 -- the existing safe-io apply, no new message kind).
 * The synchronous unsafe twin {@link PosixPidOps#waitpid} is
 * unchanged and stays synchronous.
 *
 * <p>Never blocks the capability: every kernel attempt is a bounded
 * {@code WNOHANG} slice ({@link PosixPidOps#waitpidStatus} with
 * WNOHANG ORed in, never the caller's blocking options verbatim),
 * first inline on the caller, then on one daemon worker while the
 * fiber parks interruptibly ({@link WaitEdge.Kind#PROCESS_WAIT}).
 * Kernel EINTR retries inside the attempt and never settles.
 *
 * <p>No double-reap: all reaping funnels through the
 * {@link DirectoryAndProcessOps} single-claim registry (pid index,
 * decoded exit cache, arena closed once at the terminal claim). A
 * raw {@code waitpid} that reaps a registered posix child claims it
 * there ({@link DirectoryAndProcessOps#claimRawReaped}); losers get
 * -1 with a fresh ECHILD captured in their own attempt. A cancelled
 * waiter whose attempt already claimed the reap leaves the decoded
 * code cached, so a later wait on the same handle returns it
 * instead of a spurious ECHILD. Stopped (WUNTRACED) words settle
 * only that waiter and never claim the terminal reap. Generic
 * selectors ({@code pid <= 0}: any-child and process-group waits)
 * fail closed EINVAL in this slice -- a kernel {@code -1} wait could
 * reap a registered spawn child behind the claim registry's back;
 * widening them needs a registry-mediated group claim. Legacy
 * {@link Process} children are owned by the JDK reaper: a raw
 * {@code waitpid} on their pid fails closed ECHILD and
 * {@code waitForProcess} polls them without any kernel wait.
 *
 * <p>Snapshot rule: guest status storage is written only under a
 * short {@link NativeOpLease} span at settle time (never held across
 * a park); a lease refusal faults the fiber. A {@code throwTo}
 * landing before the park raises instead of parking
 * ({@code FdWaitOps.preparkRaise} discipline).
 *
 * <p>A fiber with no scheduler can never be resumed after parking,
 * so park faults it instead of stranding it BLOCKED (the
 * {@code OfdWaitOps} rule). One daemon worker, started lazily,
 * idles parked while the lane is empty; {@link #close()} is its
 * only exit. No native call and no completion post ever runs under
 * {@link RtsLock#LOCK}.
 */
public final class ProcessWaitOps {
  private ProcessWaitOps() {}

  /** Max concurrent parked process waits; beyond this park faults loudly. */
  static final int CAPACITY = 64;

  /** Worker slice pause between attempt rounds (scheduling quantum). */
  private static final long SLICE_NANOS = 5_000_000L;

  private static final Object PARK_BLOCKER = new Object();

  private enum Flavor { FOR_PROCESS, WAITPID }

  /** One parked process wait. Queue membership is guarded by RtsLock. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;
    final Flavor flavor;
    final long handleOrPid;
    final Addr out;
    final long options;
    // Note [Claim process status before writing guest memory]
    // The worker arbitrates under this waiter, without taking RtsLock
    // while holding the nonblocking poll monitor. A canceller holds
    // RtsLock then this waiter. Neither path takes locks in reverse.
    volatile boolean settled;
    volatile boolean cancelled;

    synchronized boolean cancelUnlessSettled() {
      if (settled) return false;
      cancelled = true;
      return true;
    }

    synchronized boolean claimUnlessCancelled() {
      if (cancelled || settled) return false;
      settled = true;
      return true;
    }

    Waiter(Fiber fiber, WaitEdge edge, Flavor flavor, long handleOrPid, Addr out, long options) {
      this.fiber = fiber;
      this.edge = edge;
      this.flavor = flavor;
      this.handleOrPid = handleOrPid;
      this.out = out;
      this.options = options;
    }
  }

  /**
   * Row-specific lane and {@link Blocker}: the waiter stays linked
   * until the owner applies the wake; {@code cancel} unlinks a
   * still-live waiter (its claim, if already taken, stays cached),
   * settled reports LOST.
   */
  static final class ProcessLane implements Blocker {
    final ArrayDeque<Waiter> waiters = new ArrayDeque<>();
    final java.util.concurrent.atomic.AtomicLong nextEdge =
        new java.util.concurrent.atomic.AtomicLong(0L);
    Waiter linking = null;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Waiter w = linking;
      if (w == null || w.fiber != fiber || w.edge != edge) {
        throw new IllegalStateException("ProcessLane.link without a submitted waiter");
      }
      waiters.addLast(w);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      CancelResult result;
      synchronized (RtsLock.LOCK) {
        result = CancelResult.LOST;
        for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
          Waiter w = it.next();
          if (w.fiber == fiber && w.edge == token) {
            if (!w.cancelUnlessSettled()) return CancelResult.LOST;
            it.remove();
            result = CancelResult.REMOVED;
            break;
          }
        }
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

  static final ProcessLane LANE = new ProcessLane();
  static volatile Throwable death = null;
  static volatile boolean shutdown = false;

  /** Lazily started daemon worker; null until the first park. */
  private static volatile Thread worker = null;

  /** Caller holds RtsLock. Starts the single worker on first park. */
  private static Thread ensureWorkerLocked() {
    Thread w = worker;
    if (w == null) {
      w = new Thread(ProcessWaitOps::run, "device-processwait");
      w.setDaemon(true);
      worker = w;
      w.start();
    }
    return w;
  }

  /** True while exactly this lane links exactly this request (caller holds RtsLock). */
  static boolean hasRequest(ProcessLane lane, Fiber f, WaitEdge token) {
    if (lane != LANE) {
      return false;
    }
    for (Waiter w : LANE.waiters) {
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
      return false;
    }
  }

  private static boolean isNullOut(Addr out) {
    return out == null || (out.profile() == Addr.Profile.PURE && out.token == 0L);
  }

  /** Writes one guest int32 under a short span lease. */
  private static void writeGuestInt32(Addr out, int value) {
    NativeOpLease lease = NativeOpLease.acquireSpan(out, 4L);
    try {
      NativeSegment seg = (NativeSegment) out.owner;
      seg.setInt(out.token, value);
    } finally {
      lease.release();
    }
  }

  /** One attempt outcome: settled result, or still running. */
  private static final class Outcome {
    boolean running;
    int result;
    int errno;
    int guestWord;
    boolean writeGuest;
    String failureText;
  }

  /** One bounded WNOHANG attempt for a waitpid waiter (never blocks). */
  private static Outcome attemptWaitpid(long pid, long options) {
    Outcome o = new Outcome();
    int effective = (int) options | PosixPidOps.WNOHANG;
    int prevErrno = DeviceErrno.get();
    int raw = PosixPidOps.waitpidStatus(pid, effective);
    if (raw == -2) {
      o.running = true;
      return o;
    }
    if (raw < 0) {
      int errno = DeviceErrno.get();
      if (errno == DeviceErrno.EINTR) {
        o.running = true;
        return o;
      }
      // A cancelled sibling may have kernel-claimed this reap and then
      // dropped its outcome; its exact raw word survives once here.
      Integer orphan = errno == DeviceErrno.ECHILD
          ? DirectoryAndProcessOps.consumeOrphanRaw(pid) : null;
      if (orphan != null) {
        DeviceErrno.set(prevErrno);
        o.result = (int) pid;
        o.guestWord = orphan;
        o.writeGuest = true;
        return o;
      }
      o.result = -1;
      o.errno = errno != 0 ? errno : DeviceErrno.ECHILD;
      return o;
    }
    o.result = (int) pid;
    o.guestWord = raw;
    o.writeGuest = true;
    return o;
  }

  /** One bounded claim/poll attempt for a waitForProcess waiter. */
  private static Outcome attemptForProcess(long handle) {
    Outcome o = new Outcome();
    Integer cached = DirectoryAndProcessOps.cachedExit(handle);
    if (cached != null) {
      o.result = 0;
      o.guestWord = cached;
      o.writeGuest = true;
      return o;
    }
    int claim = DirectoryAndProcessOps.tryClaimHandle(handle);
    if (claim == 1) {
      Integer won = DirectoryAndProcessOps.cachedExit(handle);
      if (won == null) {
        // Winner has not published yet (or cache was superseded): retry
        // next round instead of unboxing a null status.
        o.running = true;
        return o;
      }
      o.result = 0;
      o.guestWord = won;
      o.writeGuest = true;
      return o;
    }
    if (claim == 0) {
      o.running = true;
      return o;
    }
    if (claim == -3) {
      o.result = -1;
      o.errno = DeviceErrno.EBADF;
      return o;
    }
    if (claim == -1) {
      // Claim loser: re-read the winner's cache before settling ECHILD.
      Integer won = DirectoryAndProcessOps.cachedExit(handle);
      if (won != null) {
        o.result = 0;
        o.guestWord = won;
        o.writeGuest = true;
        return o;
      }
      o.result = -1;
      o.errno = DeviceErrno.ECHILD;
      return o;
    }
    int[] decoded = new int[1];
    int polled = DirectoryAndProcessOps.pollLegacy(handle, decoded);
    if (polled == 0) {
      o.running = true;
      return o;
    }
    if (polled < 0) {
      Integer won = DirectoryAndProcessOps.cachedExit(handle);
      if (won != null) {
        o.result = 0;
        o.guestWord = won;
        o.writeGuest = true;
        return o;
      }
      o.result = -1;
      o.errno = DeviceErrno.ECHILD;
      return o;
    }
    o.result = 0;
    o.guestWord = decoded[0];
    o.writeGuest = true;
    return o;
  }

  private static Outcome attemptOnce(Flavor flavor, long handleOrPid, long options) {
    try {
      return flavor == Flavor.WAITPID
          ? attemptWaitpid(handleOrPid, options)
          : attemptForProcess(handleOrPid);
    } catch (RuntimeException e) {
      Outcome o = new Outcome();
      o.failureText = "ProcessWaitOps attempt: " + e;
      return o;
    }
  }

  private static int settleInline(Fiber f, Addr out, Outcome o) {
    if (o.failureText != null) {
      return f.fault(o.failureText);
    }
    if (o.writeGuest && !isNullOut(out)) {
      try {
        writeGuestInt32(out, o.guestWord);
      } catch (RuntimeException e) {
        return f.fault("REFUSED: ProcessWaitOps status write: " + e.getMessage());
      }
    }
    if (o.result == -1) {
      DeviceErrno.set(o.errno);
    }
    f.w[0] = o.result;
    return Abi.CONTINUE;
  }

  /**
   * Entry for the pinned {@code ccall interruptible "waitForProcess"}
   * row: {@code (Fiber,long,Addr)I}. Inline when the child is
   * already reaped (cached or one claim) or the handle fails closed
   * ({@code -1}/EBADF unknown, {@code -1}/ECHILD claim lost); parks
   * the fiber while the child runs. Never sleeps or kernel-blocks
   * on the caller thread.
   */
  public static int waitForProcess(Fiber f, long handle, Addr out) {
    if (f == null) {
      throw new NullPointerException("ProcessWaitOps fiber");
    }
    if (handle <= 0) {
      DeviceErrno.set(DeviceErrno.EBADF);
      f.w[0] = -1;
      return Abi.CONTINUE;
    }
    Outcome o = attemptOnce(Flavor.FOR_PROCESS, handle, 0L);
    if (!o.running) {
      return settleInline(f, out, o);
    }
    return park(f, Flavor.FOR_PROCESS, handle, out, 0L);
  }

  /**
   * Entry for the pinned {@code ccall interruptible "waitpid"} row:
   * {@code (Fiber,long,Addr,long)I}. Option bits outside
   * WNOHANG|WUNTRACED|WCONTINUED, out-of-int32 pid/options, and
   * selector pids ({@code pid <= 0}) fail closed {@code -1} with a
   * fresh EINVAL cell and no downcall. A WNOHANG call decides
   * inline (0 while running); a blocking call parks after its first
   * bounded attempt. Every kernel attempt ORs WNOHANG in, so the
   * blocking form is never issued on any caller or worker thread.
   */
  public static int waitpid(Fiber f, long pid, Addr status, long options) {
    if (f == null) {
      throw new NullPointerException("ProcessWaitOps fiber");
    }
    int optionMask = PosixPidOps.WNOHANG | PosixPidOps.WUNTRACED | PosixPidOps.WCONTINUED;
    if (pid < Integer.MIN_VALUE || pid > Integer.MAX_VALUE
        || options < Integer.MIN_VALUE || options > Integer.MAX_VALUE
        || ((int) options & ~optionMask) != 0 || pid <= 0) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      f.w[0] = -1;
      return Abi.CONTINUE;
    }
    Long handle = DirectoryAndProcessOps.handleForPid(pid);
    if (handle != null && DirectoryAndProcessOps.isLegacyHandle(handle)) {
      // The JDK reaper owns this child; a kernel waitpid here would
      // race it. Fail closed exactly as an already-reaped child.
      DeviceErrno.set(DeviceErrno.ECHILD);
      f.w[0] = -1;
      return Abi.CONTINUE;
    }
    Outcome o = attemptOnce(Flavor.WAITPID, pid, options);
    if (!o.running) {
      return settleInline(f, status, o);
    }
    if ((options & PosixPidOps.WNOHANG) != 0) {
      f.w[0] = 0;
      return Abi.CONTINUE;
    }
    return park(f, Flavor.WAITPID, pid, status, options);
  }

  /** Pre-park async delivery (see {@code FdWaitOps.preparkRaise}). Caller holds RtsLock. */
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
      return h.tryDeliver(f, "processwait-prepark");
    }
    if (f.mask == Abi.MASKED_INTERRUPTIBLE && f.deferredAsync == null && f.hasPendingAsync()) {
      AsyncReq req = f.pollAsync();
      if (req == null || req.state() == AsyncReq.State.REVOKED) {
        return -1;
      }
      return Dispatcher.applyCancelResult(f, req, f.clearBlockForAsync(), "processwait-prepark");
    }
    return -1;
  }

  private static int park(Fiber f, Flavor flavor, long handleOrPid, Addr out, long options) {
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.PROCESS_WAIT,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            LANE,
            f,
            LANE.nextEdge.getAndIncrement());
    Waiter w = new Waiter(f, edge, flavor, handleOrPid, out, options);
    synchronized (RtsLock.LOCK) {
      if (preparkRaise(f) == Abi.RAISE) {
        return Abi.RAISE;
      }
      if (death != null) {
        return f.fault("ProcessWaitOps: worker died: " + death);
      }
      if (shutdown) {
        return f.fault("ProcessWaitOps: service shut down");
      }
      if (f.scheduler == null) {
        return f.fault("REFUSED: ProcessWaitOps park requires a scheduler for completion post");
      }
      if (LANE.waiters.size() >= CAPACITY) {
        return f.fault("ProcessWaitOps: capacity " + CAPACITY + " exceeded");
      }
      Thread workerThread = ensureWorkerLocked();
      if (Thread.currentThread() == workerThread) {
        throw new IllegalStateException("REFUSED: ProcessWaitOps park from the process-wait worker");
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
      f.scheduler.block(f);
      LockSupport.unpark(workerThread);
      return Abi.BLOCK;
    }
  }

  /** Worker loop: bounded attempt rounds until every waiter decides. */
  static void run() {
    try {
      for (;;) {
        if (shutdown) {
          break;
        }
        java.util.ArrayList<Waiter> snap;
        synchronized (RtsLock.LOCK) {
          snap = new java.util.ArrayList<>();
          for (Waiter w : LANE.waiters) {
            if (!w.settled && !w.cancelled) {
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
        // A restored interrupt flag (waitpidStatus) would spin parkNanos;
        // the worker is ours alone, so clear it before sleeping.
        Thread.interrupted();
        LockSupport.parkNanos(SLICE_NANOS);
      }
    } catch (Throwable t) {
      workerDied(t);
      return;
    }
    drainShutdown();
  }

  /**
   * One bounded nonblocking attempt. A terminal claim is taken into
   * the registry cache before the cancel race is rechecked, so a
   * cancelled waiter never loses the reap; only a waiter that wins
   * the race writes its guest word and posts completion. Only a nonblocking
   * reap holds the poll monitor. No lock spans the lease write or post.
   */
  private static void attempt(Waiter w) {
    if (w.settled || w.cancelled) return;
    Outcome o;
    if (w.flavor == Flavor.WAITPID) {
      // A retry may start as soon as cancel returns. Keep the WNOHANG
      // reap and its decision together, so ECHILD cannot precede the
      // saved word. Publishing every reap temporarily would allow two
      // successful waitpid calls for the same child.
      synchronized (PosixPidOps.POLL_LOCK) {
        if (w.cancelled) return;
        o = attemptOnce(w.flavor, w.handleOrPid, w.options);
        if (o.running) return;
        if (!w.claimUnlessCancelled()) {
          if (o.failureText == null && o.writeGuest) {
            DirectoryAndProcessOps.preserveRawOnCancel(w.handleOrPid, o.guestWord);
          }
          return;
        }
      }
    } else {
      o = attemptOnce(w.flavor, w.handleOrPid, w.options);
      if (o.running || !w.claimUnlessCancelled()) return;
    }
    String failureText = o.failureText;
    if (failureText == null && o.writeGuest && !isNullOut(w.out)) {
      try {
        writeGuestInt32(w.out, o.guestWord);
      } catch (RuntimeException e) {
        failureText = "REFUSED: ProcessWaitOps status write: " + e.getMessage();
      }
    }
    w.fiber.scheduler.postToOwner(
        w.fiber, new MessageSafeIoComplete(w.fiber, w.edge, o.result, o.errno, failureText));
  }

  private static void workerDied(Throwable cause) {
    death = cause;
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (w.claimUnlessCancelled()) {
          owned.add(w);
        }
      }
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, 0, "ProcessWaitOps worker died: " + cause));
      }
    }
  }

  private static void drainShutdown() {
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (w.claimUnlessCancelled()) {
          owned.add(w);
        }
      }
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, DeviceErrno.EINTR, "ProcessWaitOps: service shut down"));
      }
    }
  }

  /** Mark shut down and wake the worker to drain. Integrator-wired. */
  static void close() {
    shutdown = true;
    Thread w = worker;
    if (w != null) {
      LockSupport.unpark(w);
    }
  }

  /** Detach one scheduler's waiters silently (scheduler shutdown). */
  static void detach(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (java.util.Iterator<Waiter> it = LANE.waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber.scheduler == s) {
          w.cancelUnlessSettled();
          it.remove();
        }
      }
    }
  }
}
