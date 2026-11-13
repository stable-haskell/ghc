// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Lifetime leases for safe native I/O (Goal 0024 safe-io row).
 *
 * <p>A lease pins one {@link NativeSegment} against close while a {@link SafeIoOps}
 * request is queued or in flight on a worker. The lease registry is lifetime
 * bookkeeping ONLY: it is never a {@link RootSnapshot}-edge substitute, and no
 * reachability claim flows from it. Request/fiber rooting comes from the park
 * edge plus the completion message through exact owner settlement; the snapshot
 * mapping for this row is integrator-owned.
 *
 * <p><b>Lifetime lock (frozen).</b> The {@code NativeSegment} instance monitor
 * is THE lock for this protocol, and it is a leaf: code holding a segment
 * monitor takes no other lock. The global lock order is {@code RtsLock -&gt;
 * segment monitor}, never reversed. Concretely:
 * <ul>
 *   <li>Acquire (this class): {@code synchronized (seg) { if closed -&gt;
 *   REFUSED; register/increment }}. The closed check inside the monitor is
 *   authoritative: a close racing validation fails the acquire closed, so a
 *   lease on a closed segment can never exist.</li>
 *   <li>Close hook (integrator-owned, in {@code NativeSegment.close}):
 *   {@code synchronized (seg) { if leasedCount &gt; 0 -&gt; REFUSED; CAS
 *   closed; arena.close with rollback }}. A leaked lease blocks close loudly
 *   (fail-closed); it never silently unpins storage.</li>
 * </ul>
 * The {@link PosixFdTable} lifecycle lock is taken only transiently by the
 * recorded-bits consult below, before the segment monitor, and is never held
 * together with it. Nesting {@code RtsLock -&gt; lifecycle} follows the {@link
 * FdWaitOps} submit precedent; {@code lifecycle -&gt; RtsLock} never happens.
 *
 * <p><b>Acquire checks are in-memory only.</b> {@link #acquire} performs the
 * int32 fd range check, the {@link PosixFdTable} RECORDED lifecycle-bits
 * consult, and the Addr checks (NATIVE profile, live owner, unsigned span,
 * lifted-cell disjointness). {@link #acquireSpan} performs exactly the Addr
 * checks: a span lease carries no fd (never a fake one), so no fd lookup of
 * any kind happens on that path. No native call, no cold probe on capability.
 * A records-dead fd throws the nested {@link ErrnoFailure} (errno channel, not
 * a structural refusal); real OS truth (badfd and friends) comes ONLY from the
 * worker downcall errno. Structural failures throw {@link IllegalStateException}
 * with a message starting {@code REFUSED:}.
 *
 * <p>Retention classification (INV-HEAP-002): the registry's strong {@code
 * NativeSegment} keys are a non-semantic administrative root. They keep
 * in-flight I/O storage alive across the worker handoff; close stays explicit
 * and is never GC-driven, and dropping the registry entry (explicit unregister
 * at count zero) releases the segment.
 */
public final class NativeOpLease {
  /**
   * Errno-shaped acquire failure: the fd is records-dead in the {@link
   * PosixFdTable} mirror (recorded closed, never re-aliased). Carries the
   * device errno for the synchronous {@code w[0] = -1} channel. This is not a
   * structural refusal: callers map it to {@code -1} + errno cell + {@link
   * Abi#CONTINUE}, never to a fault.
   */
  public static final class ErrnoFailure extends RuntimeException {
    private static final long serialVersionUID = 1L;

    private final int errno;

    /**
     * @param errno device errno to record (records-dead always reports {@code
     *     EBADF})
     * @param message human-readable detail (must name the fd)
     */
    public ErrnoFailure(int errno, String message) {
      super(message);
      this.errno = errno;
    }

    /** Device errno for the synchronous failure channel. */
    public int errno() {
      return errno;
    }
  }

  /** Leased storage pins: strong segment to in-flight lease count. */
  private static final ConcurrentHashMap<NativeSegment, AtomicInteger> LEASED =
      new ConcurrentHashMap<>();

  /**
   * The fd lane this lease was acquired for (int32 value in a long lane), or
   * {@code null} for a span-only lease. Null is never a fake fd: {@link #fd()}
   * refuses loudly on spans and {@link #hasFd()} reports the lane.
   */
  private final Long fd;

  /** The leased buffer address (NATIVE, span-validated at acquire). */
  private final Addr buf;

  /** The leased unsigned byte count. */
  private final long count;

  /** The pinned segment (registry key). */
  private final NativeSegment seg;

  /** Guarded by the segment monitor; makes {@link #release} idempotent. */
  private boolean released;

  private NativeOpLease(Long fd, Addr buf, long count, NativeSegment seg) {
    this.fd = fd;
    this.buf = buf;
    this.count = count;
    this.seg = seg;
  }

  /**
   * Acquire a lease pinning the buffer's segment. In-memory checks only (see
   * the class note): no native call, no cold probe.
   *
   * @param fd file descriptor (must fit the int32 lane)
   * @param buf NATIVE buffer with a live owner and {@code offset + count} in
   *     span (unsigned), disjoint from every registered lifted cell
   * @param count unsigned byte count
   * @return the lease; the caller must {@link #release} it exactly once per
   *     logical owner ({@code release} is idempotent)
   * @throws ErrnoFailure when the fd is records-dead (errno channel)
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message on
   *     any structural failure
   */
  public static NativeOpLease acquire(long fd, Addr buf, long count) {
    if (fd != (int) fd) {
      throw new IllegalStateException(
          "REFUSED: NativeOpLease acquire fd " + fd + " outside the int32 lane");
    }
    int ifd = (int) fd;
    // Recorded-bits consult only: unknown fds proceed (the kernel decides via
    // the worker downcall); records-dead fds take the errno channel. This is
    // the ONLY fd lookup on the acquire path, and it runs before the segment
    // monitor below (via acquireCommon), never inside it.
    if (PosixFdTable.isKnownClosed(ifd)) {
      throw new ErrnoFailure(DeviceErrno.EBADF, "NativeOpLease acquire fd " + ifd + " records-dead");
    }
    return acquireCommon(Long.valueOf(ifd), buf, count);
  }

  /**
   * Acquire a span-only lease pinning the buffer's segment. Identical storage
   * semantics to {@link #acquire} (same registry, same close hook, same
   * release), but with no fd lane: {@link #hasFd()} is false and {@link #fd()}
   * refuses. No fd lookup of any kind happens on this path.
   *
   * @param buf NATIVE buffer with a live owner and {@code offset + count} in
   *     span (unsigned), disjoint from every registered lifted cell
   * @param count unsigned byte count
   * @return the lease; the caller must {@link #release} it exactly once per
   *     logical owner ({@code release} is idempotent)
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message on
   *     any structural failure
   */
  public static NativeOpLease acquireSpan(Addr buf, long count) {
    return acquireCommon(null, buf, count);
  }

  /**
   * Shared address validation plus authoritative closed-check and registry
   * increment under the segment monitor (leaf; see the class note). The lease
   * object is allocated BEFORE the monitor increment, so an allocation failure
   * can never leave a registered pin behind. Callers perform their own fd
   * checks first; none happen here.
   *
   * @param fd the fd lane, or {@code null} for a span-only lease
   */
  private static NativeOpLease acquireCommon(Long fd, Addr buf, long count) {
    if (buf == null) {
      throw new IllegalStateException("REFUSED: NativeOpLease acquire with null Addr");
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException(
          "REFUSED: NativeOpLease acquire address is not a NATIVE Addr");
    }
    if (!(buf.owner instanceof NativeSegment seg)) {
      throw new IllegalStateException(
          "REFUSED: NativeOpLease acquire native Addr owner closed or missing");
    }
    long offset = buf.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(count, size - offset) > 0) {
      throw new IllegalStateException(
          "REFUSED: NativeOpLease acquire span "
              + Long.toUnsignedString(offset)
              + "+"
              + Long.toUnsignedString(count)
              + " over segment of "
              + size);
    }
    // Direction-agnostic: read-only storage is a valid lease target (a valid
    // write source). The read row refuses read-only targets separately before
    // acquiring, since the lease carries no direction.
    buf.refuseIfLiftedIntersect("NativeOpLease acquire", offset, count);
    // Allocate the lease BEFORE the registry increment: if this allocation
    // throws, no pin was registered, so no entry can leak. (The AtomicInteger
    // below is likewise allocated before its put for the same reason.)
    NativeOpLease lease = new NativeOpLease(fd, buf, count, seg);
    synchronized (seg) {
      if (seg.isClosed()) {
        throw new IllegalStateException(
            "REFUSED: NativeOpLease acquire native Addr owner closed or missing");
      }
      AtomicInteger pins = LEASED.get(seg);
      if (pins == null) {
        pins = new AtomicInteger(0);
        LEASED.put(seg, pins);
      }
      pins.incrementAndGet();
    }
    return lease;
  }

  /**
   * Release this lease (idempotent). Explicitly unregisters the segment when
   * its pin count reaches zero, so the registry never retains released
   * storage. Under the segment monitor (leaf; see the class note).
   */
  public void release() {
    synchronized (seg) {
      if (released) {
        return;
      }
      released = true;
      AtomicInteger pins = LEASED.get(seg);
      if (pins == null) {
        throw new IllegalStateException("NativeOpLease release without a registry entry");
      }
      int left = pins.decrementAndGet();
      if (left == 0) {
        LEASED.remove(seg, pins);
      } else if (left < 0) {
        throw new IllegalStateException("NativeOpLease pin underflow");
      }
    }
  }

  /**
   * Current pin count for {@code seg} (the close-hook consult). Self-
   * synchronizing on the segment monitor, so the integrator close hook's
   * {@code synchronized (seg) { leasedCount ... }} check-then-act is atomic;
   * the reentrant nesting is harmless.
   */
  public static int leasedCount(NativeSegment seg) {
    if (seg == null) {
      throw new NullPointerException("leasedCount segment");
    }
    synchronized (seg) {
      AtomicInteger pins = LEASED.get(seg);
      return pins == null ? 0 : pins.get();
    }
  }

  /** Whether this lease carries an fd lane (false for span-only leases). */
  public boolean hasFd() {
    return fd != null;
  }

  /**
   * The fd lane this lease was acquired for.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message when
   *     called on a span-only lease, which has no fd (never a fake one)
   */
  public long fd() {
    if (fd == null) {
      throw new IllegalStateException(
          "REFUSED: NativeOpLease fd() on a span-only lease has no fd lane");
    }
    return fd;
  }

  /** The leased buffer address. */
  public Addr buf() {
    return buf;
  }

  /** The leased unsigned byte count. */
  public long count() {
    return count;
  }
}
