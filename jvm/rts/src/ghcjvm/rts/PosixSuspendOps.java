// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;

/**
 * {@code sigsuspend} leg for the pinned unix-2.8.8.0 row:
 * {@code c_sigsuspend :: Ptr CSigset -> IO CInt} ({@code ccall
 * unsafe "sigsuspend"}, {@code System.Posix.Signals.awaitSignal};
 * pinned JSTG {@code ff48}: args {@code [addr, State#]}, reps
 * {@code [int32]}, state filtered).
 *
 * <p>Note [sigsuspend is a snapshot park, never a downcall]
 * The pinned caller copies the (possibly current) guest mask
 * into a {@code ForeignPtr} and ignores the return, documented
 * as only ever {@code -1/EINTR}. The former implementation
 * queued a genuine libc {@code sigsuspend} downcall on a
 * {@code SafeIoOps} worker: correct C, wrong RTS shape — one
 * worker was occupied unboundedly per waiter, four waiters
 * saturated the lane, and lane cancellation could not retract
 * a worker already inside the C call. {@link
 * #sigsuspendSafe(Fiber, Addr)} is now purely asynchronous: it
 * snapshots the guest mask bytes (leased, copied, lease
 * released before parking), parks the fiber in {@link
 * SignalWaitOps}, and returns {@code BLOCK}. No thread blocks,
 * no worker is occupied, and no host signal mask is edited
 * anywhere ({@code sigprocmask}/{@code sigsuspend} downcalls do
 * not exist in this class or in {@code SignalWaitOps}).
 * Completion comes only from {@link SignalIngressDrain}'s
 * single dispatch of actually-drained self-pipe bytes: the
 * earliest waiter whose snapshot does not block the delivered
 * signo wakes with {@code -1/EINTR} (owner-posted {@link
 * MessageSafeIoComplete}); masked deliveries never wake. No
 * fake {@code EINTR} and no fake success are ever produced.
 *
 * <p>Snapshot linearization: the guest bytes are copied at
 * {@code sigsuspendSafe} entry (the snapshot is the waiter's
 * immutable mask thereafter; later guest writes do not leak
 * in). A delivery racing the copy&rarr;park window cannot be
 * lost: {@link SignalWaitOps} retains unsettled deliveries in
 * its bounded pending set under {@code RtsLock.LOCK} and
 * re-scans that set under the same lock as the waiter links
 * (See Note [bounded pending set and the snapshot window] in
 * {@link SignalWaitOps}), which is the atomicity
 * {@code sigsuspend}'s install-mask-and-sleep provides in C.
 *
 * <p>Genuine profile gaps (accepted, documented):
 * (1) A signal masked in the snapshot stays in the bounded
 * pending set until a waiter settles (restore-delivery clears
 * bits blocked in the settling waiter's snapshot) or the
 * scheduler detaches/closes; the prior guest mask is not
 * modelled, so a signo blocked in both the suspend mask and
 * the prior mask is treated as handled on restore rather
 * than retained. Handler exactly-once dispatch for pended
 * signi is the ingress/handler bridge's contract.
 * (2) Only signals with an installed trampoline disposition
 * ever reach the self-pipe; a default-disposition signal
 * terminates/stops a real process in the host and correspondingly
 * produces no ingress byte here. Closing either gap would
 * require per-thread host mask/disposition edits, which this
 * design forbids.
 * (3) Multiple unmasked waiters: FIFO-first takes the delivery
 * (kernel choice is unspecified).
 *
 * <p>Integrator wiring for {@code SignalWaitOps} (WaitEdge
 * kind, ThreadOps arm, RootSnapshot arm, scheduler detach,
 * Main pending/close hooks, {@code lowerRtsCall.table} row for
 * {@code sigsuspendSafe(Fiber,Addr)I}) is specified in {@link
 * SignalWaitOps}; this class defines only the guest entry and
 * the snapshot seam.
 */
public final class PosixSuspendOps {
  private PosixSuspendOps() {}

  /** Pinned {@code sizeof(sigset_t)} via the {@link PosixTermOps} OS gate. Package-private. */
  static int sigsetBytes() {
    return PosixTermOps.sigsetBytes();
  }

  /**
   * Asynchronous {@code sigsuspend(set)} leg: snapshot the
   * const mask span and park in {@link SignalWaitOps}; never a
   * downcall on any thread. Returns {@link Abi#BLOCK} when
   * parked (completion later lands {@code -1} in {@code w[0]}
   * with {@code EINTR} in the fiber errno cell; a signo already
   * pending and deliverable under the snapshot settles the
   * waiter during this call) or {@link
   * Abi#FAULT} for structural malformations, with every lease
   * released and the errno cell untouched. Works identically
   * in the pure profile: parking needs no native binding, and
   * only genuinely drained ingress bytes can complete it.
   */
  public static int sigsuspendSafe(Fiber f, Addr set) {
    if (f == null) {
      throw new NullPointerException("PosixSuspendOps fiber");
    }
    byte[] snapshot;
    try {
      snapshot = snapshotMask(set);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SignalWaitOps.submit(f, snapshot);
  }

  /**
   * Copy exactly {@code sigsetBytes()} over the const mask span
   * (read-only storage is a legal const source, like
   * {@code sigismember}'s set). The span lease is held only for
   * the copy and released exactly once on every exit; the
   * returned array is the waiter's immutable snapshot.
   * Package seam for checks. Structural refusals throw {@code
   * REFUSED:} {@link IllegalStateException}s.
   */
  static byte[] snapshotMask(Addr set) {
    if (set == null) {
      throw coldNullAddr();
    }
    int need = sigsetBytes();
    NativeOpLease lease = leaseSigset(set, need);
    try {
      MemorySegment slice = sigsetSlice(set, need);
      return slice.toArray(ValueLayout.JAVA_BYTE);
    } finally {
      lease.release();
    }
  }

  private static NativeOpLease leaseSigset(Addr a, int need) {
    long span = remainingSpan(a);
    if (span < need) {
      throw coldShort(span, need);
    }
    a.refuseIfLiftedIntersect("PosixSuspendOps sigsuspend set", a.token, need);
    return NativeOpLease.acquireSpan(a, need);
  }

  /** Remaining span {@code [offset, segment size)}; cold refusals off-path. */
  private static long remainingSpan(Addr a) {
    if (!(a.owner instanceof NativeSegment seg)) {
      throw coldNotNative(a.profile());
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw coldSpan(offset, size);
    }
    return size - offset;
  }

  /** Leased sigset slice: revalidates owner and span on the snapshot path. */
  private static MemorySegment sigsetSlice(Addr a, int need) {
    if (!(a.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: PosixSuspendOps sigsuspend set native Addr owner closed or missing");
    }
    long offset = a.token;
    return seg.segment().asSlice(offset, need);
  }

  private static IllegalStateException coldNullAddr() {
    return new IllegalStateException(
        "REFUSED: PosixSuspendOps sigsuspendSafe with null set Addr");
  }

  private static IllegalStateException coldNotNative(Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: PosixSuspendOps sigsuspendSafe set address is not a NATIVE Addr (have "
            + profile + ")");
  }

  private static IllegalStateException coldSpan(long offset, long size) {
    return new IllegalStateException(
        "REFUSED: PosixSuspendOps sigsuspendSafe set offset " + Long.toUnsignedString(offset)
            + " over segment of " + size);
  }

  private static IllegalStateException coldShort(long span, long need) {
    return new IllegalStateException(
        "REFUSED: PosixSuspendOps sigsuspendSafe set span " + span
            + " bytes shorter than the required " + need + " bytes");
  }
}
