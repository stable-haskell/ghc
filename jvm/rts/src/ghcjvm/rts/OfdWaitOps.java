// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.util.ArrayDeque;
import java.util.concurrent.locks.LockSupport;

/**
 * Interruptible {@code F_OFD_SETLKW} leg for the pinned
 * {@code GHC.Internal.IO.Handle.Lock.LinuxOFD} capi row
 * ({@code (int32,int32,addr,void#)->int32}, interruptible).
 *
 * <p>Every blocking vocabulary is translated to its nonblocking
 * command before any attempt: Darwin OFD {@code 91 -> 90}
 * ({@link PosixFdOps#DARWIN_F_OFD_SETLKW} /
 * {@link PosixFdOps#DARWIN_F_OFD_SETLK}, 24-byte flock, {@code l_type}
 * at 20, {@code F_UNLCK}=2), Linux OFD {@code 38 -> 37}
 * ({@link PosixFdOps#F_OFD_SETLKW} / {@link PosixFdOps#F_OFD_SETLK},
 * 32-byte flock, {@code l_type} at 0, {@code F_UNLCK}=2), and Darwin
 * POSIX {@code 9 -> 8} ({@code DARWIN_F_SETLKW -> DARWIN_F_SETLK}, same
 * Darwin geometry). The registry blocking form ({@code PosixFdOps}
 * SETLKW, which monitor-waits on the lifecycle lock) is therefore
 * NEVER issued on any caller thread. Linux POSIX {@code F_SETLKW}=7
 * is REFUSED here: {@code 7} is also Darwin {@code F_GETLK}, so this
 * entry (which the LinuxOFD row alone feeds) never guesses the
 * vocabulary — a {@code 7} reaching the three-argument seam
 * untranslated would monitor-wait the capability carrier (the former
 * defect) or silently query instead of lock. Every other command
 * (90/92, 37/36, Darwin POSIX 7/8) passes through to
 * {@link PosixFdOps#fcntlOfdLock} unchanged and decides inline.
 *
 * <p>An uncontended blocking command completes inline on its first
 * nonblocking attempt ({@link Abi#CONTINUE}, answer in {@code f.w[0]},
 * errno in the fiber device cell on {@code -1}). Only a contended
 * attempt ({@code -1}/{@code EAGAIN}) parks the <em>fiber</em> on this
 * lane (capability released via {@link Scheduler#block}; INV-STACK-001..
 * 004, no Haskell state in Java locals).
 *
 * <p>Fd-reuse rule: the waiter stamps the fd's
 * {@link PosixFdTable#incarnationOf} epoch captured atomically with
 * the inline attempt under {@link PosixFdTable#lifecycleLock} (the
 * same monitor close/dup/dup2/open-recycle hold across their kernel
 * syscall plus mirror commit). Every retry revalidates the epoch
 * under that lock and issues its native call inside the same hold,
 * so check-and-lock is atomic against lifecycle mutations (the
 * registry leg re-enters the monitor): a mismatch settles
 * {@code -1}/{@code EBADF} with no native call, and the cancel-race
 * undo likewise revalidates before touching the fd — a parked wait
 * can never lock (or unlock) a reused fd number. No
 * {@code PosixFdOps} helper is needed; the lifecycle lock is the
 * existing same-package seam.
 *
 * <p>Snapshot rule: at park time the validated guest {@code flock}
 * bytes and the exact command pair are copied to a private native
 * segment owned by the waiter, under a {@link NativeOpLease} span
 * lease on the guest buffer (profile/owner/bounds/lifted checks plus
 * the 8-alignment rule, atomic against segment close). A lease
 * refusal at park faults the fiber; it never escapes as a raw throw
 * on the caller thread after the inline {@code EAGAIN}. Every worker
 * retry, and the
 * release-of-a-just-acquired-hold on the cancel race, run on that
 * private copy through the explicit-layout
 * {@link PosixFdOps#fcntlOfdLock(long, long, Addr, boolean)} seam —
 * the guest buffer is never read again and never written (no
 * type-flip-and-restore on guest storage, which raced any concurrent
 * guest access and mutated the wrong offset under the Darwin layout).
 * The private segment is closed exactly once under the {@link RtsLock}
 * claim protocol: by the worker after its final attempt, by cancel /
 * detach when no attempt is in flight, or by the worker when it
 * observes the lost race.
 *
 * <p>A fiber with no scheduler can never be resumed after parking
 * (no owner will ever apply its wake), so park faults it instead of
 * stranding it BLOCKED — the {@code OpenRequestOps} submit rule.
 *
 * <p>One daemon worker retries the nonblocking attempt in bounded
 * slices off-capability until acquired, a non-{@code EAGAIN} errno
 * decides, the wait is cancelled, or the lane dies (loud fault).
 * {@code SETLKW} has no product timeout: rounds repeat until a
 * decision, the slice pause is a scheduling quantum, not a deadline.
 * The worker is started lazily on the first park and idles parked
 * (no polling spin) while the lane is empty; {@link #close()} is its
 * only exit. Lock order: no native call and no completion post ever
 * runs under {@link RtsLock#LOCK} (the registry lifecycle lock is
 * taken only with no RtsLock held, so no inversion is possible).
 *
 * <p>Cancellation/masking: the lane is
 * {@link Interruptibility#INTERRUPTIBLE} (the pinned import is
 * interruptible; lane policy never overrides the fiber mask). Cancel
 * unlinks a live waiter ({@code REMOVED}); a settled waiter reports
 * {@code LOST} and its wake delivers first. If the worker acquired
 * the lock in the same round the cancel won, the worker releases
 * that just-taken hold on the private snapshot before dropping the
 * waiter: a cancelled {@code SETLKW} never leaves a lock behind.
 *
 * <p>Errno parity: completion rides {@link MessageSafeIoComplete} —
 * the owner stamps {@code result} into {@code w[0]} and {@code errno}
 * into the device cell iff result is {@code -1}. The worker captures
 * {@link DeviceErrno} on its own thread immediately after each attempt.
 */
public final class OfdWaitOps {
  private OfdWaitOps() {}

  /** Max concurrent parked OFD waits; beyond this park faults loudly. */
  static final int CAPACITY = 64;

  /** Worker slice pause between retry rounds (scheduling quantum). */
  private static final long SLICE_NANOS = 5_000_000L;

  /** Idle-park blocker token for the worker (diagnostics only). */
  private static final Object PARK_BLOCKER = new Object();

  /**
   * One blocking-command vocabulary: the guest command pair and the
   * {@code struct flock} geometry the snapshot copies. {@code unlck}
   * is the guest {@code F_UNLCK} type value written on the PRIVATE
   * snapshot to undo a just-acquired hold (2 in both vocabularies).
   */
  private enum Vocab {
    DARWIN(PosixFdOps.DARWIN_F_OFD_SETLKW, PosixFdOps.DARWIN_F_OFD_SETLK, 24L, 20L,
        PosixFdOps.DARWIN_F_UNLCK, true),
    DARWIN_POSIX(PosixFdOps.DARWIN_F_SETLKW, PosixFdOps.DARWIN_F_SETLK, 24L, 20L,
        PosixFdOps.DARWIN_F_UNLCK, true),
    LINUX(PosixFdOps.F_OFD_SETLKW, PosixFdOps.F_OFD_SETLK, 32L, 0L,
        PosixFdOps.F_UNLCK, false);

    final long blockingCmd;
    final long nonblockingCmd;
    final long bytes;
    final long typeOff;
    final short unlck;
    final boolean darwinLayout;

    Vocab(long blockingCmd, long nonblockingCmd, long bytes, long typeOff, int unlck,
        boolean darwinLayout) {
      this.blockingCmd = blockingCmd;
      this.nonblockingCmd = nonblockingCmd;
      this.bytes = bytes;
      this.typeOff = typeOff;
      this.unlck = (short) unlck;
      this.darwinLayout = darwinLayout;
    }

    /** The blocking vocabulary of {@code cmd}, or null for every other command. */
    static Vocab ofBlocking(long cmd) {
      if (cmd == DARWIN.blockingCmd) {
        return DARWIN;
      }
      if (cmd == DARWIN_POSIX.blockingCmd) {
        return DARWIN_POSIX;
      }
      if (cmd == LINUX.blockingCmd) {
        return LINUX;
      }
      return null;
    }
  }

  /** One parked SETLKW wait. Fields guarded by {@link RtsLock#LOCK}. */
  static final class Waiter {
    final Fiber fiber;
    final WaitEdge edge;
    final long fd;
    final long incarnation;
    final Vocab vocab;
    final NativeSegment snapshot;
    final Addr snapshotAddr;
    boolean settled;
    boolean cancelled;
    boolean inFlight;
    boolean snapshotClaimed;

    Waiter(Fiber fiber, WaitEdge edge, long fd, long incarnation, Vocab vocab,
        NativeSegment snapshot) {
      this.fiber = fiber;
      this.edge = edge;
      this.fd = fd;
      this.incarnation = incarnation;
      this.vocab = vocab;
      this.snapshot = snapshot;
      this.snapshotAddr = Addr.nativeAddr(snapshot, 0L);
    }
  }

  /**
   * Row-specific lane and {@link Blocker} (link-until-afterWake shape):
   * the waiter stays linked until the owner applies the wake;
   * {@code cancel} unlinks a still-live waiter, settled reports LOST.
   * Snapshot close is claimed under RtsLock (exactly once) and the
   * segment is closed after the claim, never by two owners.
   */
  static final class OfdLane implements Blocker {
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
        throw new IllegalStateException("OfdLane.link without a submitted waiter");
      }
      waiters.addLast(w);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      NativeSegment toClose = null;
      CancelResult result;
      synchronized (RtsLock.LOCK) {
        result = CancelResult.LOST;
        for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
          Waiter w = it.next();
          if (w.fiber == fiber && w.edge == token) {
            if (w.settled) {
              return CancelResult.LOST;
            }
            w.cancelled = true;
            it.remove();
            if (!w.inFlight) {
              toClose = claimSnapshotLocked(w);
            }
            result = CancelResult.REMOVED;
            break;
          }
        }
      }
      if (toClose != null) {
        toClose.close();
      }
      return result;
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      // Caller holds RtsLock (owner wake-apply); snapshot was already
      // claimed by the settling worker, so this only unlinks.
      for (java.util.Iterator<Waiter> it = waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber == fiber && w.edge == token) {
          it.remove();
        }
      }
    }
  }

  static final OfdLane LANE = new OfdLane();
  static volatile Throwable death = null;
  static volatile boolean shutdown = false;

  /** Lazily started daemon worker; null until the first park. */
  private static volatile Thread worker = null;

  /** Caller holds RtsLock. Starts the single worker on first park. */
  private static Thread ensureWorkerLocked() {
    Thread w = worker;
    if (w == null) {
      w = new Thread(OfdWaitOps::run, "device-ofdwait");
      w.setDaemon(true);
      worker = w;
      w.start();
    }
    return w;
  }

  /** Claims the waiter's private snapshot for closing. Caller holds RtsLock. */
  private static NativeSegment claimSnapshotLocked(Waiter w) {
    if (w.snapshotClaimed) {
      return null;
    }
    w.snapshotClaimed = true;
    return w.snapshot;
  }

  /**
   * True while exactly this lane links exactly this request (caller
   * holds RtsLock, mirroring {@code SafeIoOps.hasRequest}). The lane
   * must be the admitted singleton: a forged sibling lane never
   * consults this registry. Typed active-request check for the
   * snapshot park classifier in {@code RootSnapshot}.
   */
  static boolean hasRequest(OfdLane lane, Fiber f, WaitEdge token) {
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

  /**
   * Entry for the LinuxOFD capi row. Blocking commands (Darwin OFD
   * 91, Darwin POSIX 9, Linux OFD 38) translate to their nonblocking
   * form for the inline attempt; Linux POSIX {@code F_SETLKW}=7 —
   * indistinguishable from Darwin {@code F_GETLK} at this seam — is
   * refused rather than issued, so no blocking registry form ever
   * runs on the caller thread. Every other command passes through
   * unchanged. Uncontended attempts and all nonblocking decisions
   * complete inline ({@code CONTINUE}, {@code f.w[0]} = C result,
   * errno set by the PosixFdOps leg on {@code -1}). Only an
   * {@code EAGAIN}-contended blocking attempt parks ({@code BLOCK});
   * completion re-enters through the installed continue frame with
   * the answer in {@code w[0]}. Validation refusals (null/non-native/
   * closed/overrun/misaligned flock, out-of-int fd/cmd) throw from
   * the PosixFdOps leg before any wait state exists.
   */
  public static int request(Fiber f, long fd, long cmd, Addr flock) {
    if (f == null) {
      throw new NullPointerException("OfdWaitOps fiber");
    }
    Vocab vocab = Vocab.ofBlocking(cmd);
    if (vocab == null) {
      if (cmd == PosixFdOps.LINUX_F_SETLKW) {
        throw new IllegalStateException(
            "REFUSED: OfdWaitOps cmd 7 is both Linux F_SETLKW (blocking) and "
                + "Darwin F_GETLK; refusing to guess the vocabulary or issue "
                + "a blocking lock on the calling thread");
      }
      int rc = PosixFdOps.fcntlOfdLock(fd, cmd, flock);
      f.w[0] = rc;
      return Abi.CONTINUE;
    }
    // Capture-and-attempt is one lifecycle transaction: close/dup/
    // dup2/open-recycle hold the same monitor across syscall+mirror,
    // so the stamped epoch names the description this attempt (and
    // any later retry) acts on. An out-of-int fd never reaches here:
    // the attempt below throws its REFUSED before any stamp is used.
    long incarnation;
    int rc;
    synchronized (PosixFdTable.lifecycleLock()) {
      incarnation = fd == (int) fd ? PosixFdTable.incarnationOf((int) fd) : -1L;
      rc = PosixFdOps.fcntlOfdLock(fd, vocab.nonblockingCmd, flock, vocab.darwinLayout);
    }
    if (rc == 0 || DeviceErrno.get() != DeviceErrno.EAGAIN) {
      f.w[0] = rc;
      return Abi.CONTINUE;
    }
    return park(f, fd, incarnation, vocab, flock);
  }

  /**
   * Copies the validated guest flock span into a private native
   * segment (exact bytes) under a {@link NativeOpLease} span lease:
   * the lease revalidates profile/owner/bounds/lifted disjointness
   * and pins the segment atomically against close (the inline
   * attempt's validation can be stale by a concurrent close — the
   * lease is the authoritative check), plus the struct alignment
   * rule the lease does not carry. Runs with no lock held, on the
   * still-running caller, before the fiber parks.
   */
  private static NativeSegment snapshotFlock(Addr flock, Vocab vocab) {
    NativeOpLease lease = NativeOpLease.acquireSpan(flock, vocab.bytes);
    NativeSegment snapshot = new NativeSegment(vocab.bytes);
    try {
      if ((flock.token & 7L) != 0L) {
        throw new IllegalStateException(
            "REFUSED: OfdWaitOps flock snapshot base offset "
                + flock.token
                + " is not 8-aligned (struct flock alignment)");
      }
      NativeSegment seg = (NativeSegment) flock.owner;
      MemorySegment src = seg.segment().asSlice(flock.token, vocab.bytes);
      MemorySegment.copy(src, 0L, snapshot.segment(), 0L, vocab.bytes);
      return snapshot;
    } catch (RuntimeException | Error e) {
      snapshot.close();
      throw e;
    } finally {
      lease.release();
    }
  }

  private static int park(Fiber f, long fd, long incarnation, Vocab vocab, Addr flock) {
    NativeSegment snapshot;
    try {
      snapshot = snapshotFlock(flock, vocab);
    } catch (IllegalStateException e) {
      // A concurrent close/reuse invalidated the guest buffer after
      // the inline EAGAIN: fault the fiber, never throw raw here.
      return f.fault(e.getMessage());
    }
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.OFD_LOCK,
            WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            LANE,
            f,
            LANE.nextEdge.getAndIncrement());
    Waiter w = new Waiter(f, edge, fd, incarnation, vocab, snapshot);
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        snapshot.close();
        return f.fault("OfdWaitOps: worker died: " + death);
      }
      if (shutdown) {
        snapshot.close();
        return f.fault("OfdWaitOps: service shut down");
      }
      if (f.scheduler == null) {
        // No owner will ever apply this waiter's wake; parking would
        // strand the fiber BLOCKED forever (the OpenRequestOps rule).
        snapshot.close();
        return f.fault("REFUSED: OfdWaitOps park requires a scheduler for completion post");
      }
      if (LANE.waiters.size() >= CAPACITY) {
        snapshot.close();
        return f.fault("OfdWaitOps: capacity " + CAPACITY + " exceeded");
      }
      Thread workerThread = ensureWorkerLocked();
      if (Thread.currentThread() == workerThread) {
        snapshot.close();
        throw new IllegalStateException("REFUSED: OfdWaitOps park from the OFD worker");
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

  /** Worker loop: bounded retry rounds until every waiter decides. */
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
        LockSupport.parkNanos(SLICE_NANOS);
      }
    } catch (Throwable t) {
      workerDied(t);
      return;
    }
    drainShutdown();
  }

  /**
   * One nonblocking attempt on the waiter's PRIVATE snapshot. No
   * RtsLock is held across the native call or the completion post;
   * the guest buffer is never touched. The epoch revalidation and
   * the native call run inside one lifecycle-lock hold (separate
   * from, never nested with, {@link RtsLock#LOCK}), so a close/dup2/
   * recycle cannot slip a reused fd number between check and lock:
   * a stale epoch settles {@code -1}/{@code EBADF} with no call.
   */
  private static void attempt(Waiter w) {
    synchronized (RtsLock.LOCK) {
      if (w.settled || w.cancelled || !LANE.waiters.contains(w)) {
        return;
      }
      w.inFlight = true;
    }
    int rc;
    int errno = 0;
    Throwable failure = null;
    try {
      synchronized (PosixFdTable.lifecycleLock()) {
        if (w.fd != (int) w.fd || PosixFdTable.incarnationOf((int) w.fd) != w.incarnation) {
          rc = -1;
          errno = DeviceErrno.EBADF;
        } else {
          rc = PosixFdOps.fcntlOfdLock(
              w.fd, w.vocab.nonblockingCmd, w.snapshotAddr, w.vocab.darwinLayout);
          errno = DeviceErrno.get();
        }
      }
    } catch (Throwable th) {
      rc = -1;
      failure = th;
    }
    boolean retry = rc < 0 && failure == null && errno == DeviceErrno.EAGAIN;
    NativeSegment toClose = null;
    boolean post = false;
    synchronized (RtsLock.LOCK) {
      w.inFlight = false;
      if (w.cancelled || !LANE.waiters.contains(w)) {
        toClose = claimSnapshotLocked(w);
      } else if (retry) {
        return;
      } else {
        w.settled = true;
        toClose = claimSnapshotLocked(w);
        post = true;
      }
    }
    if (toClose != null) {
      // Cancel/detach won the race: undo a just-acquired hold on the
      // private copy before it closes (never on the guest buffer).
      if (!post && rc == 0 && failure == null) {
        releaseAcquired(w);
      }
      toClose.close();
    }
    if (post) {
      String failureText = failure == null ? null : "OfdWaitOps worker: " + failure;
      w.fiber.scheduler.postToOwner(
          w.fiber, new MessageSafeIoComplete(w.fiber, w.edge, rc, errno, failureText));
    }
  }

  /**
   * Undo a just-acquired hold on the PRIVATE snapshot (F_UNLCK type,
   * guest geometry). The epoch revalidates under the lifecycle lock
   * in the same hold as the unlock call: on a reused fd number the
   * undo is skipped entirely — unlocking would drop the new owner's
   * hold, which this waiter never took.
   */
  private static void releaseAcquired(Waiter w) {
    synchronized (PosixFdTable.lifecycleLock()) {
      if (w.fd != (int) w.fd || PosixFdTable.incarnationOf((int) w.fd) != w.incarnation) {
        return;
      }
      short saved = 0;
      try {
        saved = w.snapshot.getShort(w.vocab.typeOff);
        w.snapshot.setShort(w.vocab.typeOff, w.vocab.unlck);
        PosixFdOps.fcntlOfdLock(w.fd, w.vocab.nonblockingCmd, w.snapshotAddr, w.vocab.darwinLayout);
      } catch (Throwable ignored) {
        // Best-effort undo on an already-doomed wait; the cancel path
        // has won and no fiber remains to fault.
      } finally {
        try {
          w.snapshot.setShort(w.vocab.typeOff, saved);
        } catch (Throwable ignored) {
          // Snapshot already closing; nothing left to restore.
        }
      }
    }
  }

  private static void workerDied(Throwable cause) {
    death = cause;
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    java.util.ArrayList<NativeSegment> toClose = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (!w.settled && !w.cancelled) {
          w.settled = true;
          owned.add(w);
          NativeSegment s = claimSnapshotLocked(w);
          if (s != null) {
            toClose.add(s);
          }
        }
      }
    }
    for (NativeSegment s : toClose) {
      s.close();
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, 0, "OfdWaitOps worker died: " + cause));
      }
    }
  }

  private static void drainShutdown() {
    java.util.ArrayList<Waiter> owned = new java.util.ArrayList<>();
    java.util.ArrayList<NativeSegment> toClose = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Waiter w : LANE.waiters) {
        if (!w.settled && !w.cancelled) {
          w.settled = true;
          owned.add(w);
          NativeSegment s = claimSnapshotLocked(w);
          if (s != null) {
            toClose.add(s);
          }
        }
      }
    }
    for (NativeSegment s : toClose) {
      s.close();
    }
    for (Waiter w : owned) {
      if (w.fiber.scheduler != null) {
        w.fiber.scheduler.postToOwner(
            w.fiber,
            new MessageSafeIoComplete(
                w.fiber, w.edge, -1, DeviceErrno.EINTR, "OfdWaitOps: service shut down"));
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
    java.util.ArrayList<NativeSegment> toClose = new java.util.ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (java.util.Iterator<Waiter> it = LANE.waiters.iterator(); it.hasNext(); ) {
        Waiter w = it.next();
        if (w.fiber.scheduler == s) {
          it.remove();
          if (!w.inFlight) {
            NativeSegment seg = claimSnapshotLocked(w);
            if (seg != null) {
              toClose.add(seg);
            }
          }
        }
      }
    }
    for (NativeSegment seg : toClose) {
      seg.close();
    }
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
}
