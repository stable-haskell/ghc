// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Lifetime leases for safe native I/O (Goal 0024 safe-io row).
 *
 * <p>A lease pins one {@link NativeSegment} against close while a {@link SafeIoOps}
 * request is queued or in flight on a worker. The lease OBJECT is the pin: it
 * holds its segment strongly and counts one monitor-guarded pin in the segment
 * itself ({@link NativeSegment#claimLease}, B3: no separate registry map, no
 * hash lookup, no box allocation on the acquire/release/consult path). The
 * pin count is lifetime bookkeeping ONLY: it is never a {@link
 * RootSnapshot}-edge substitute, and no reachability claim flows from it.
 * Request/fiber rooting comes from the park edge plus the completion message
 * through exact owner settlement; the snapshot mapping for this row is
 * integrator-owned.
 *
 * <p><b>Lifetime lock (frozen).</b> The {@code NativeSegment} instance monitor
 * is THE lock for this protocol, and it is a leaf: code holding a segment
 * monitor takes no other lock. The global lock order is {@code RtsLock -&gt;
 * segment monitor}, never reversed. Concretely:
 * <ul>
 *   <li>Acquire (this class): {@code synchronized (seg) { seg.claimLease() }}
 *   (closed -&gt; REFUSED, else the segment's pin count increments). The
 *   closed check inside the monitor is authoritative: a close racing
 *   validation fails the acquire closed, so a lease on a closed segment can
 *   never exist.</li>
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
 * <p>Retention classification (INV-HEAP-002): each live lease's strong {@code
 * NativeSegment} edge is a non-semantic administrative root. It keeps
 * in-flight I/O storage alive across the worker handoff (B3: no separate
 * registry map retains anything); close stays explicit and is never
 * GC-driven, and dropping the last pin releases the segment.
 *
 * <p>Note [NativeOpLease cold refusals]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Every structural refusal message is built in a small cold {@code cold*}
 * helper, so the hot {@code acquire}/{@code acquireCommon} entries carry
 * zero {@code invokedynamic} string concatenations and stay under the C2
 * inline budget. The messages are byte-identical to the historical inline
 * forms; only the construction site moves. (See Note [NativeOpLease cold
 * refusals].)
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

  /**
   * The fd lane this lease was acquired for (int32 value in a long lane).
   * Stored unboxed so the hot acquire path allocates no {@code Long};
   * {@link #hasFd} distinguishes span-only leases (never a fake fd: {@link
   * #fd()} refuses loudly on spans).
   */
  private final long fd;

  /** Whether this lease carries an fd lane (false for span-only leases). */
  private final boolean hasFd;

  /** The leased buffer address (NATIVE, span-validated at acquire). */
  private final Addr buf;

  /** The leased unsigned byte count. */
  private final long count;

  /** The pinned segment (registry key). */
  private final NativeSegment seg;

  /**
   * Guarded by the segment monitor for the exactly-once decrement; volatile
   * so unsynchronized use-after-release refusal ({@link #isReleased} and the
   * accessors) observes the release without taking the monitor.
   */
  private volatile boolean released;

  private NativeOpLease(long fd, boolean hasFd, Addr buf, long count, NativeSegment seg) {
    this.fd = fd;
    this.hasFd = hasFd;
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
      throw coldFdLane(fd);
    }
    int ifd = (int) fd;
    // Recorded-bits consult only: unknown fds proceed (the kernel decides via
    // the worker downcall); records-dead fds take the errno channel. This is
    // the ONLY fd lookup on the acquire path, and it runs before the segment
    // monitor below (via acquireCommon), never inside it.
    if (PosixFdTable.isKnownClosed(ifd)) {
      throw coldRecordsDead(ifd);
    }
    return acquireCommon(ifd, true, buf, count);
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
    return acquireCommon(0L, false, buf, count);
  }

  /**
   * Shared address validation plus authoritative closed-check and registry
   * increment under the segment monitor (leaf; see the class note). The lease
   * object is allocated BEFORE the monitor increment, so an allocation failure
   * can never leave a registered pin behind. Callers perform their own fd
   * checks first; none happen here.
   *
   * @param fd the fd lane ({@code 0} with {@code hasFd == false} for spans)
   * @param hasFd whether {@code fd} names an fd lane (false for spans)
   */
  private static NativeOpLease acquireCommon(long fd, boolean hasFd, Addr buf, long count) {
    if (buf == null) {
      throw coldNullAddr();
    }
    if (buf.profile() != Addr.Profile.NATIVE) {
      throw coldProfile();
    }
    if (!(buf.owner instanceof NativeSegment seg)) {
      throw coldOwner();
    }
    long offset = buf.token;
    long size = seg.byteSize();
    if (offset < 0L
        || Long.compareUnsigned(offset, size) > 0
        || Long.compareUnsigned(count, size - offset) > 0) {
      throw coldSpan(offset, count, size);
    }
    // Direction-agnostic: read-only storage is a valid lease target (a valid
    // write source). The read row refuses read-only targets separately before
    // acquiring, since the lease carries no direction.
    buf.refuseIfLiftedIntersect("NativeOpLease acquire", offset, count);
    // Allocate the lease BEFORE the monitor increment: if this allocation
    // throws, no pin was registered, so no count can leak. The authoritative
    // closed check and the increment are atomic under the segment monitor
    // (B3: the pin lives in the segment itself, no registry entry to leak).
    NativeOpLease lease = new NativeOpLease(fd, hasFd, buf, count, seg);
    synchronized (seg) {
      seg.claimLease();
    }
    return lease;
  }

  /** Cold int32-lane refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldFdLane(long fd) {
    return new IllegalStateException(
        "REFUSED: NativeOpLease acquire fd " + fd + " outside the int32 lane");
  }

  /** Cold records-dead errno refusal (See Note [NativeOpLease cold refusals]). */
  private static ErrnoFailure coldRecordsDead(int ifd) {
    return new ErrnoFailure(DeviceErrno.EBADF, "NativeOpLease acquire fd " + ifd + " records-dead");
  }

  /** Cold null-Addr refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldNullAddr() {
    return new IllegalStateException("REFUSED: NativeOpLease acquire with null Addr");
  }

  /** Cold profile refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldProfile() {
    return new IllegalStateException(
        "REFUSED: NativeOpLease acquire address is not a NATIVE Addr");
  }

  /** Cold owner refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldOwner() {
    return new IllegalStateException(
        "REFUSED: NativeOpLease acquire native Addr owner closed or missing");
  }

  /** Cold span refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldSpan(long offset, long count, long size) {
    return new IllegalStateException(
        "REFUSED: NativeOpLease acquire span "
            + Long.toUnsignedString(offset)
            + "+"
            + Long.toUnsignedString(count)
            + " over segment of "
            + size);
  }

  /** Cold use-after-release refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldReleased(String accessor) {
    return new IllegalStateException(
        "REFUSED: NativeOpLease " + accessor + "() on a released lease");
  }

  /** Cold span-fd refusal (See Note [NativeOpLease cold refusals]). */
  private static IllegalStateException coldSpanFd() {
    return new IllegalStateException(
        "REFUSED: NativeOpLease fd() on a span-only lease has no fd lane");
  }

  /**
   * Release this lease (idempotent). Drops one monitor-guarded pin in the
   * segment itself (B3: no registry entry to remove), so the segment never
   * retains released storage. Under the segment monitor (leaf; see the class
   * note).
   */
  public void release() {
    synchronized (seg) {
      if (released) {
        return;
      }
      released = true;
      seg.dropLease();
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
      return seg.leaseCount();
    }
  }

  /** Whether this lease carries an fd lane (false for span-only leases). */
  public boolean hasFd() {
    return hasFd;
  }

  /** Whether {@link #release} has dropped this lease's pin. */
  public boolean isReleased() {
    return released;
  }

  /**
   * The fd lane this lease was acquired for.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message when
   *     called on a released lease, or on a span-only lease, which has no fd
   *     (never a fake one)
   */
  public long fd() {
    if (released) {
      throw coldReleased("fd");
    }
    if (!hasFd) {
      throw coldSpanFd();
    }
    return fd;
  }

  /**
   * The leased buffer address.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message
   *     when called on a released lease (the pin is gone; the segment may
   *     have closed under it)
   */
  public Addr buf() {
    if (released) {
      throw coldReleased("buf");
    }
    return buf;
  }

  /**
   * The leased unsigned byte count.
   *
   * @throws IllegalStateException with a {@code REFUSED:}-prefixed message
   *     when called on a released lease
   */
  public long count() {
    if (released) {
      throw coldReleased("count");
    }
    return count;
  }
}
