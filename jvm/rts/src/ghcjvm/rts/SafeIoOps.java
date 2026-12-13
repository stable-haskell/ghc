// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemoryLayout;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;

/**
 * Safe native read/write service (Goal 0024 safe-io row): the capability-
 * releasing {@code read}/{@code write} legs.
 *
 * <p>Every call ALWAYS queues: no inline syscall ever runs on the capability,
 * not even for always-ready fds. The submit path performs in-memory checks
 * only (int32 fd range, recorded fd lifecycle bits, buffer shape, queue
 * capacity), parks the fiber, and hands the request to a pool of exactly four
 * daemon workers ({@code safeio-0..3}). Each worker runs one {@link
 * PosixFdOps#read}/{@link PosixFdOps#write} downcall DIRECTLY (zero-copy
 * through the leased segment), captures rc/errno, releases the lease, and
 * posts a {@link MessageSafeIoComplete} via the fiber scheduler's {@link
 * Waker} — the {@link FdWaitOps} worker-post mirror.
 *
 * <p>Failure channels, kept distinct:
 * <ul>
 *   <li>Structural (bad fd lane, malformed buffer, dead pool, full queue, no
 *   scheduler): {@link Fiber#fault} + {@link Abi#FAULT}, loudly.</li>
 *   <li>Records-dead fd: synchronous errno channel — {@code w[0] = -1}, the
 *   target's device cell set, {@link Abi#CONTINUE}. No lease, no queue, no
 *   native call.</li>
 *   <li>Real OS truth (badfd and friends): ONLY the worker-downcall errno,
 *   delivered as a {@code result == -1} completion with null failure text.</li>
 *   <li>Worker-internal failure (downcall threw, pool died): completion with
 *   non-null failure text, which the owner faults.</li>
 * </ul>
 *
 * <p>Park discipline: the lane-owned {@link SafeIoLane} blocker declares {@link
 * Interruptibility#UNINTERRUPTIBLE}, so async cancel reports {@link
 * CancelResult#NOT_INTERRUPTIBLE} and the request stays queued; settled or
 * absent reports {@link CancelResult#LOST}. The {@link WaitEdge} reuses {@code
 * FD_READ}/{@code FD_WRITE} (direction by call) with {@code resource} set to
 * the lane itself, so thread-status needs no new mapping.
 *
 * <p>Pool death: the first worker death marks the service dead, fails every
 * conclusively not-started (QUEUED) request loudly with a {@code FAILED}-
 * shaped completion (non-null failure text; no waiter hangs), releases their
 * leases, and refuses every later submit at the death flag. Requests already
 * claimed by a worker (ACTIVE, possibly in a C call) are left untouched: no
 * premature fault or completion, lease and lane linkage retained until their
 * worker returns and settles exactly once with the true downcall outcome.
 * Only an asynchronous VM error outside a request's try block can kill a
 * worker; request failures stay on the request. Live workers observe the flag
 * and exit; a worker blocked in a syscall exits once that call returns (after
 * settling its ACTIVE request).
 *
 * <p>Roots (INV-HEAP-002): a request and its fiber are rooted by the park edge
 * (lane linkage until owner {@code afterWake}) plus the completion message
 * through exact owner settlement. The {@link NativeOpLease} registry is
 * lifetime bookkeeping ONLY and never a snapshot-edge substitute; the snapshot
 * mapping for this row is integrator-owned, as are the {@code Message} permits
 * entry, the scheduler owner-apply case, and the shutdown detach wiring (see
 * {@link #detach}).
 *
 * <p>Locks: submit nests {@code RtsLock -&gt; segment monitor} (lease acquire
 * inside the submit critical section), never reversed; the segment monitor
 * stays a leaf. The worker holds no lock across the downcall. Settlement takes
 * {@code RtsLock} alone; the lifecycle lock is never held with any of these.
 */
public final class SafeIoOps {
  private SafeIoOps() {}

  /** Max concurrent safe-io requests (linked + queued + in flight). */
  static final int CAPACITY = 64;

  /** Exactly four daemon workers, {@code safeio-0..3}. */
  static final int POOL_SIZE = 4;

  /** Blocker token for the workers' idle park (diagnostics only). */
  private static final Object PARK_BLOCKER = new Object();

  /** Process-wide safe-io lane and {@link Blocker}. */
  static final SafeIoLane LANE = new SafeIoLane();

  /** Shared FIFO drained by all four workers. */
  private static final ConcurrentLinkedQueue<Request> QUEUE = new ConcurrentLinkedQueue<>();

  /** Non-null once the pool is dead; read by every submitter. */
  static volatile Throwable death = null;

  static final Thread[] WORKERS = startWorkers();

  private static Thread[] startWorkers() {
    Thread[] workers = new Thread[POOL_SIZE];
    for (int i = 0; i < POOL_SIZE; i++) {
      Thread worker = new Thread(SafeIoOps::runWorker, "safeio-" + i);
      worker.setDaemon(true);
      worker.setUncaughtExceptionHandler((t, e) -> workerDied(e));
      worker.start();
      workers[i] = worker;
    }
    return workers;
  }

  /**
   * Safe {@code read} leg: queue only, never an inline syscall. Returns {@link
   * Abi#BLOCK} (parked), {@link Abi#CONTINUE} with {@code w[0] = -1} and the
   * device cell set (records-dead fd only), or {@link Abi#FAULT} (loud
   * structural failure).
   */
  public static int readSafe(Fiber f, long fd, Addr buf, long count) {
    return submit(f, fd, buf, count, false);
  }

  /**
   * Safe {@code write} leg: same contract as {@link #readSafe}. Read-only
   * storage is a legal write source (input-validated); only the read row
   * refuses read-only targets.
   */
  public static int writeSafe(Fiber f, long fd, Addr buf, long count) {
    return submit(f, fd, buf, count, true);
  }

  // Note [Safe realpath rides the safe-io lane]
  // `char *realpath(const char *path, char *resolved)` (the directory
  // package `c_realpath :: CString -> CString -> IO CString` safe row):
  // resolution is a filesystem walk, so the safe leg queues on this
  // lane exactly like read/write — never inline on the capability.
  // The request carries span leases on BOTH spans (the pinned path
  // bytes and the caller-owned output buffer; a STATIC path needs no
  // lease, its immutable bytes riding the strong Addr edge), parks on
  // an FD_WRITE edge (the lane-classifier direction: realpath writes
  // the buffer), and a worker runs the pinned directory leg —
  // `CStringOps.decodeCString`, `DirectoryAndProcessOps.realpath`,
  // `DirectoryAndProcessOps.writeRealpathBuffer` — off-capability.
  // Completion rides `MessageSafeIoComplete`: the long result is the
  // C success sentinel (0) or -1 with the captured errno (the directory
  // leg publishes `DeviceErrno` on the worker thread; too-small output
  // buffer publishes ERANGE), and the Addr answer ALSO lands in the
  // reference handoff slot 0 at settle (`writeHandoffRef0`: the buffer
  // itself on success, `Addr.nullAddr()` on any failure), which the
  // dispatch mount restores to `r[0]` — the lane the `addr` result
  // rep names. Structural malformations (null/non-NATIVE/read-only or
  // overrun buffer, PURE/MANAGED/unleased path, lifted-cell span)
  // refuse on the capability with `FAULT` before any park; semantic
  // failures (empty, traversing, missing path) complete -1 + errno
  // exactly like the synchronous pinned leg. Roots: the request and
  // its fiber ride the park edge into lane linkage until owner
  // `afterWake`, both leases pin their segments across the hop, and
  // the completion message roots the fiber through owner settlement.
  // Cancellation inherits the lane discipline: UNINTERRUPTIBLE while
  // queued or in flight, LOST once settled.

  /** ERANGE on both pinned profiles (Linux and Darwin): no DeviceErrno pin. */
  private static final int REALPATH_ERANGE = 34;

  /**
   * Which pinned path call a {@link Request} rides (See Note [Safe unlinkat
   * rides the safe-io lane]).
   */
  private enum PathCall {
    REALPATH,
    UNLINKAT
  }

  /**
   * Pinned path payload shared by the path calls: the path address plus the
   * span lease pinning it (null for STATIC), and — for {@code unlinkat}
   * only — the {@code dirfd}/{@code flags} lanes (zero for realpath).
   */
  private record PinnedPath(
      PathCall call, Addr path, NativeOpLease pathLease, long dirfd, long flags) {}

  /**
   * Safe {@code realpath(path, buf)} leg: queue only, never inline.
   * Returns {@link Abi#BLOCK} (parked; success delivers {@code buf} in
   * {@code r[0]}, failure delivers {@code Addr.nullAddr()} in {@code r[0]}
   * with the errno in the fiber's device cell at owner apply), or {@link
   * Abi#FAULT} (loud structural refusal before any park).
   */
  public static int realpathSafe(Fiber f, Addr path, Addr buf) {
    if (f == null) {
      throw new NullPointerException("SafeIoOps fiber");
    }
    if (isReadOnlyTarget(false, buf)) {
      return f.fault("REFUSED: SafeIoOps realpathSafe on read-only native storage");
    }
    NativeOpLease bufLease;
    long bufCount;
    try {
      bufCount = remainingSpan(buf, "buffer", "realpathSafe");
      bufLease = NativeOpLease.acquireSpan(buf, bufCount);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    NativeOpLease pathLease = null;
    try {
      if (path == null) {
        throw coldRealpathNullPath();
      }
      if (path.profile() == Addr.Profile.NATIVE) {
        pathLease = NativeOpLease.acquireSpan(path, remainingSpan(path, "path", "realpathSafe"));
      } else if (path.profile() != Addr.Profile.STATIC) {
        throw coldRealpathPathProfile(path.profile());
      }
    } catch (IllegalStateException e) {
      bufLease.release();
      return f.fault(e.getMessage());
    }
    // Death + capacity + park + enqueue atomic under RtsLock, mirroring
    // submit: every exit below the acquires releases both leases.
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        bufLease.release();
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault(coldWorkerDead());
      }
      if (f.scheduler == null) {
        bufLease.release();
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault("REFUSED: SafeIoOps realpathSafe requires a scheduler for completion post");
      }
      if (LANE.requests.size() >= CAPACITY) {
        bufLease.release();
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault(coldCapacity());
      }
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.FD_WRITE,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          LANE,
          f,
          LANE.nextEdge.getAndIncrement());
      Request req = new Request(
          BoundTask.OwnerKind.POOL, f, edge, 0, buf, bufCount, true, bufLease, null,
          new PinnedPath(PathCall.REALPATH, path, pathLease, 0L, 0L));
      return enqueueRequestLocked(f, req);
    }
  }

  // Note [Safe unlinkat rides the safe-io lane]
  // `int unlinkat(int dirfd, const char *path, int flags)` (the directory
  // package `c_unlinkat :: CInt -> CString -> CInt -> IO CInt` safe row,
  // pinned JSTG label `unlinkat`, conv `ccall`, safety `safe`, target
  // `static`, result `int32`): removal is a filesystem operation, so the
  // safe leg queues on this lane exactly like read/write/realpath —
  // never inline on the capability, and never through an unsafe entry
  // (the safe/unsafe distinction is preserved by construction: this is
  // the only unlinkat entry). The generalized pinned-path request
  // carries a span lease on the path alone (a STATIC path needs no
  // lease, its immutable bytes riding the strong Addr edge; there is
  // no output buffer and no buffer lease, so `Request.lease` is null
  // for this call — the lane representation `BoundTask.NativeRequest`
  // expressly admits), parks on an FD_WRITE edge, and a worker runs
  // the genuine libc downcall off-capability (JDK 25 FFM, providers
  // via `PosixLibcLookup.candidates()`, errno captured per call).
  // Completion rides `MessageSafeIoComplete` exactly like `readSafe`:
  // the long result lands in `f.w[0]` at owner apply (0 on success,
  // -1 with the captured errno in the fiber's device cell on failure;
  // success preserves the cell). There is no Addr answer, so no
  // handoff reference is staged. Structural malformations (dirfd or
  // flags outside the int32 lane, null/PURE/MANAGED/unleased path,
  // closed or overrun owner, lifted-cell span) refuse on the
  // capability with `FAULT` before any park. Flag VALUES other than 0
  // and this OS's `AT_REMOVEDIR` (0x80 Darwin `<sys/fcntl.h>`, 0x200
  // Linux `<fcntl.h>`) are the kernel's EINVAL case, not a structural
  // refusal: the worker answers -1 + EINVAL with no syscall, like C.
  // Semantic failures (missing path, bad dirfd, directory without
  // AT_REMOVEDIR) complete -1 + the worker-captured errno. Roots: the
  // request and its fiber ride the park edge into lane linkage until
  // owner `afterWake`, the path lease pins its segment across the hop,
  // and the completion message roots the fiber through owner
  // settlement. Cancellation inherits the lane discipline:
  // UNINTERRUPTIBLE while queued or in flight, LOST once settled.

  /**
   * Safe {@code unlinkat(dirfd, path, flags)} leg: queue only, never
   * inline. Returns {@link Abi#BLOCK} (parked; the int32 result lands
   * in {@code f.w[0]} at owner apply, with the errno in the fiber's
   * device cell on -1), or {@link Abi#FAULT} (loud structural refusal
   * before any park).
   */
  public static int unlinkatSafe(Fiber f, long dirfd, Addr path, long flags) {
    if (f == null) {
      throw new NullPointerException("SafeIoOps fiber");
    }
    if (dirfd != (int) dirfd) {
      return f.fault(coldUnlinkatDirfdLane(dirfd).getMessage());
    }
    if (flags != (int) flags) {
      return f.fault(coldUnlinkatFlagsLane(flags).getMessage());
    }
    NativeOpLease pathLease = null;
    try {
      if (path == null) {
        throw coldUnlinkatNullPath();
      }
      if (path.profile() == Addr.Profile.NATIVE) {
        pathLease =
            NativeOpLease.acquireSpan(path, remainingSpan(path, "path", "unlinkatSafe"));
      } else if (path.profile() != Addr.Profile.STATIC) {
        throw coldUnlinkatPathProfile(path.profile());
      }
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    // Death + capacity + park + enqueue atomic under RtsLock, mirroring
    // realpathSafe: every exit below the acquire releases the path lease.
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault(coldWorkerDead());
      }
      if (f.scheduler == null) {
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault("REFUSED: SafeIoOps unlinkatSafe requires a scheduler for completion post");
      }
      if (LANE.requests.size() >= CAPACITY) {
        if (pathLease != null) {
          pathLease.release();
        }
        return f.fault(coldCapacity());
      }
      WaitEdge edge = new WaitEdge(
          WaitEdge.Kind.FD_WRITE,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          LANE,
          f,
          LANE.nextEdge.getAndIncrement());
      Request req = new Request(
          BoundTask.OwnerKind.POOL, f, edge, (int) dirfd, null, 0L, true, null, null,
          new PinnedPath(PathCall.UNLINKAT, path, pathLease, dirfd, flags));
      return enqueueRequestLocked(f, req);
    }
  }

  private static IllegalStateException coldUnlinkatDirfdLane(long dirfd) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps unlinkatSafe dirfd " + dirfd + " outside the int32 lane");
  }

  private static IllegalStateException coldUnlinkatFlagsLane(long flags) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps unlinkatSafe flags " + flags + " outside the int32 lane");
  }

  private static IllegalStateException coldUnlinkatNullPath() {
    return new IllegalStateException("REFUSED: SafeIoOps unlinkatSafe with null path Addr");
  }

  private static IllegalStateException coldUnlinkatPathProfile(Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps unlinkatSafe path address has unsupported profile " + profile);
  }

  /**
   * Remaining span {@code [offset, segment size)}; cold refusals off-path.
   * The {@code facade} names the submitting entry in refusal text
   * ({@code realpathSafe} bytes are unchanged from the pre-generalization
   * helpers).
   */
  private static long remainingSpan(Addr a, String what, String facade) {
    if (a == null) {
      throw coldPathNullAddr(facade, what);
    }
    if (!(a.owner instanceof NativeSegment seg)) {
      throw coldPathNotNative(facade, what);
    }
    long offset = a.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw coldPathSpan(facade, what, offset, size);
    }
    return size - offset;
  }

  private static IllegalStateException coldPathNullAddr(String facade, String what) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps " + facade + " with null " + what + " Addr");
  }

  private static IllegalStateException coldPathNotNative(String facade, String what) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps " + facade + " " + what + " address is not a NATIVE Addr");
  }

  private static IllegalStateException coldPathSpan(
      String facade, String what, long offset, long size) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps " + facade + " " + what + " offset "
            + Long.toUnsignedString(offset) + " over segment of " + size);
  }

  private static IllegalStateException coldRealpathNullPath() {
    return new IllegalStateException("REFUSED: SafeIoOps realpathSafe with null path Addr");
  }

  private static IllegalStateException coldRealpathPathProfile(Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: SafeIoOps realpathSafe path address has unsupported profile " + profile);
  }

  /**
   * Release a request's buffer lease (absent on unlinkat) and, for the
   * pinned-path calls, its path lease.
   */
  private static void releaseLeases(Request r) {
    if (r.lease != null) {
      r.lease.release();
    }
    if (r.pinnedPath != null && r.pinnedPath.pathLease() != null) {
      r.pinnedPath.pathLease().release();
    }
  }

  /**
   * Direction-specific read-only-target check, hoisted out of {@link #submit}
   * so the hot entry stays small. No allocation, no concatenation: the
   * refusal text lives at the single call site.
   */
  private static boolean isReadOnlyTarget(boolean write, Addr buf) {
    return !write
        && buf != null
        && buf.profile() == Addr.Profile.NATIVE
        && buf.owner instanceof NativeSegment seg
        && !seg.isClosed()
        && seg.segment().isReadOnly();
  }

  /** Cold worker-death fault text: message byte-identical, built off the path. */
  private static String coldWorkerDead() {
    return "SafeIoOps: worker dead: " + death;
  }

  /** Cold death-settlement text: message byte-identical, built off the path. */
  private static String coldDeathText(Throwable cause) {
    return "SafeIoOps: worker died: " + cause;
  }

  /** Cold capacity fault text: message byte-identical, built off the path. */
  private static String coldCapacity() {
    return "SafeIoOps: capacity " + CAPACITY + " requests exceeded";
  }

  // Note [A kevent wait owns its output]
  // The ordinary read request leases a byte count. The Darwin kernel
  // instead takes a count of 32-byte records. Keep the conversion at
  // this boundary and retain the immutable timespec across the park.
  static int waitKevent(Fiber f, long fd, Addr buf, long events, Addr timeout) {
    return submit(f, fd, buf, Math.multiplyExact(events, 32L), false,
        new KeventWait(events, timeout));
  }

  private record KeventWait(long events, Addr timeout) {}

  private static int submit(Fiber f, long fd, Addr buf, long count, boolean write) {
    return submit(f, fd, buf, count, write, null);
  }

  private static int submit(
      Fiber f, long fd, Addr buf, long count, boolean write, KeventWait wait) {
    if (f == null) {
      throw new NullPointerException("SafeIoOps fiber");
    }
    // Direction-specific structural check up front: the lease carries no
    // direction, and read-only-ness is immutable, so refusing before acquiring
    // never retries spuriously and never registers a doomed lease. (The worker
    // downcall revalidates anyway; this is the loud capability-side refusal.)
    if (isReadOnlyTarget(write, buf)) {
      return f.fault("REFUSED: SafeIoOps readSafe on read-only native storage");
    }
    NativeOpLease lease;
    try {
      lease = NativeOpLease.acquire(fd, buf, count);
    } catch (NativeOpLease.ErrnoFailure e) {
      // Records-dead fd: synchronous errno channel. Direct cell write: exact
      // whether or not this carrier has the fiber bound.
      f.w[0] = -1L;
      f.deviceErrno = e.errno();
      return Abi.CONTINUE;
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    // Death + capacity + lease + park + enqueue are atomic under RtsLock (no
    // TOCTOU across capabilities). The lease acquire nests the segment monitor
    // inside RtsLock: the documented global order, never reversed. Every exit
    // below the acquire releases the lease it holds.
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        lease.release();
        return f.fault(coldWorkerDead());
      }
      if (f.scheduler == null) {
        lease.release();
        return f.fault("REFUSED: SafeIoOps submit requires a scheduler for completion post");
      }
      if (LANE.requests.size() >= CAPACITY) {
        lease.release();
        return f.fault(coldCapacity());
      }
      return enqueueLocked(f, lease, fd, buf, count, write, wait);
    }
  }

  /**
   * Park + enqueue tail of {@link #submit}: edge allocation, lane linkage,
   * scheduler block, queue add, and worker wakeups. Called with {@link
   * RtsLock#LOCK} held; the park/block/enqueue order is unchanged.
   */
  private static int enqueueLocked(
      Fiber f, NativeOpLease lease, long fd, Addr buf, long count, boolean write, KeventWait wait) {
    WaitEdge edge = new WaitEdge(
        write ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        LANE,
        f,
        LANE.nextEdge.getAndIncrement());
    Request req =
        new Request(BoundTask.OwnerKind.POOL, f, edge, (int) fd, buf, count, write, lease, wait);
    return enqueueRequestLocked(f, req);
  }

  /**
   * Park + enqueue tail shared by the fd submit and the pinned-path submits:
   * lane linkage, scheduler block, queue add, and worker wakeups. Called
   * with {@link RtsLock#LOCK} held.
   */
  private static int enqueueRequestLocked(Fiber f, Request req) {
    WaitEdge edge = req.edge;
    LANE.linking = req;
    try {
      Fiber.park(f, LANE, edge);
    } catch (RuntimeException e) {
      LANE.linking = null;
      releaseLeases(req);
      throw e;
    }
    LANE.linking = null;
    if (f.state != FiberState.BLOCKED) {
      releaseLeases(req);
      throw new IllegalStateException("park must BLOCK without wakeCredits");
    }
    f.scheduler.block(f);
    QUEUE.add(req);
    for (Thread w : WORKERS) {
      LockSupport.unpark(w);
    }
    return Abi.BLOCK;
  }

  /**
   * One queued or in-flight safe-io request. Implements the adopted BOUND
   * REQUEST seam view ({@link BoundTask.NativeRequest}) directly: identity
   * (owner/fiber/token/lease) is fixed in final fields before park/enqueue,
   * and the pre-existing {@link #settled} field stays the ONE authoritative
   * latch (every path uses this same field; {@link #trySettle} is its guarded
   * winner decision). The current submit path is POOL-owned (pool QUEUE);
   * BOUND routing lands with Scheduler/Main integration.
   */
  static final class Request implements BoundTask.NativeRequest {
    final BoundTask.OwnerKind owner;
    final Fiber fiber;
    final WaitEdge edge;
    final int fd;
    final Addr buf;
    final long count;
    final boolean write;
    final NativeOpLease lease;
    final KeventWait kevent;
    /**
     * Non-null only for pinned-path requests (realpath/unlinkat: span
     * leases, no fd lane).
     */
    final PinnedPath pinnedPath;
    /** Worker-written Addr answer for realpath (buffer or nullAddr). */
    Addr resultAddr;
    // Lifecycle, RtsLock only: QUEUED (!claimed && !settled) -> ACTIVE
    // (claimed && !settled, worker committed, C call may be in flight) ->
    // SETTLED (settled, terminal, exactly once). Claim (poll -> ACTIVE) and
    // death (QUEUED -> SETTLED) are ordered by RtsLock: either the worker
    // marks ACTIVE first (death leaves it) or death settles QUEUED first
    // (the worker skips without running). ACTIVE never fails early.
    boolean claimed;
    boolean settled;
    long result;
    int errno;
    String failure;

    Request(
        BoundTask.OwnerKind owner,
        Fiber fiber,
        WaitEdge edge,
        int fd,
        Addr buf,
        long count,
        boolean write,
        NativeOpLease lease) {
      this(owner, fiber, edge, fd, buf, count, write, lease, null);
    }

    private Request(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge edge, int fd,
        Addr buf, long count, boolean write, NativeOpLease lease, KeventWait kevent) {
      this(owner, fiber, edge, fd, buf, count, write, lease, kevent, null);
    }

    private Request(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge edge, int fd,
        Addr buf, long count, boolean write, NativeOpLease lease, KeventWait kevent,
        PinnedPath pinnedPath) {
      this.kevent = kevent;
      this.pinnedPath = pinnedPath;
      if (owner == null || fiber == null || edge == null
          || (pinnedPath != null && (pinnedPath.path() == null || pinnedPath.call() == null))) {
        throw new IllegalStateException("REFUSED: SafeIoOps.Request binding has a null lane");
      }
      // The buffer lease is null exactly on unlinkat (no output buffer;
      // see Note [Safe unlinkat rides the safe-io lane]); every other
      // lane carries one.
      if (lease == null
          && (pinnedPath == null || pinnedPath.call() != PathCall.UNLINKAT)) {
        throw new IllegalStateException("REFUSED: SafeIoOps.Request binding has a null lane");
      }
      if (edge.waiter != fiber) {
        throw new IllegalStateException("REFUSED: SafeIoOps.Request token waiter is not the fiber");
      }
      if (edge.kind != (write ? WaitEdge.Kind.FD_WRITE : WaitEdge.Kind.FD_READ)) {
        throw new IllegalStateException(
            "REFUSED: SafeIoOps.Request direction does not match the edge kind");
      }
      if (pinnedPath == null) {
        if (!lease.hasFd()) {
          throw new IllegalStateException(
              "REFUSED: SafeIoOps.Request fd lane carries a span-only lease");
        }
        if (lease.fd() != fd) {
          throw new IllegalStateException("REFUSED: SafeIoOps.Request fd does not match the lease fd");
        }
      } else {
        // Pinned-path calls: span leases only, never a fabricated fd
        // lane. A NATIVE path carries the lease pinning that exact
        // Addr; a STATIC path carries none (immutable bytes ride the
        // strong Addr edge). Realpath additionally carries the span
        // lease on its output buffer; unlinkat carries no buffer lane
        // at all.
        String label = pinnedPath.call() == PathCall.UNLINKAT ? "unlinkat" : "realpath";
        if (pinnedPath.call() == PathCall.UNLINKAT) {
          if (lease != null) {
            throw new IllegalStateException(
                "REFUSED: SafeIoOps.Request unlinkat carries a buffer lease lane");
          }
          if (buf != null) {
            throw new IllegalStateException(
                "REFUSED: SafeIoOps.Request unlinkat carries a buffer Addr lane");
          }
          if (pinnedPath.dirfd() != (int) pinnedPath.dirfd()
              || pinnedPath.flags() != (int) pinnedPath.flags()) {
            throw new IllegalStateException(
                "REFUSED: SafeIoOps.Request unlinkat dirfd/flags outside the int32 lane");
          }
        } else if (lease.hasFd()) {
          throw new IllegalStateException(
              "REFUSED: SafeIoOps.Request " + label + " buffer lease carries an fd lane");
        }
        if (pinnedPath.path().profile() == Addr.Profile.NATIVE) {
          if (pinnedPath.pathLease() == null
              || pinnedPath.pathLease().buf() != pinnedPath.path()) {
            throw new IllegalStateException(
                "REFUSED: SafeIoOps.Request " + label + " NATIVE path lacks its span lease");
          }
        } else if (pinnedPath.pathLease() != null) {
          throw new IllegalStateException(
              "REFUSED: SafeIoOps.Request " + label + " non-NATIVE path carries a span lease");
        }
      }
      this.owner = owner;
      this.fiber = fiber;
      this.edge = edge;
      this.fd = fd;
      this.buf = buf;
      this.count = count;
      this.write = write;
      this.lease = lease;
    }

    @Override
    public BoundTask.OwnerKind owner() {
      return owner;
    }

    @Override
    public Fiber fiber() {
      return fiber;
    }

    @Override
    public WaitEdge token() {
      return edge;
    }

    @Override
    public NativeOpLease lease() {
      return lease;
    }

    @Override
    public boolean settled() {
      return settled;
    }

    @Override
    public boolean trySettle() {
      if (settled) {
        return false;
      }
      settled = true;
      return true;
    }
  }

  /**
   * Row-specific lane and {@link Blocker}. Safe foreign calls are
   * uninterruptible: cancel of a live request reports {@code NOT_INTERRUPTIBLE}
   * and the request stays queued (the async stays queued for post-completion
   * delivery); settled or absent reports {@code LOST}; {@link #afterWake}
   * unlinks exactly at owner wake-apply. Never cleared from a worker.
   */
  static final class SafeIoLane implements Blocker {
    final ArrayDeque<Request> requests = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    // Submit handoff: the submitter sets the full request record before
    // Fiber.park; link() moves it into the deque while the guard is held.
    // RtsLock only.
    Request linking = null;

    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.UNINTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Request r = linking;
      if (r == null || r.fiber != fiber || r.edge != edge) {
        throw new IllegalStateException("SafeIoLane.link without a submitted request");
      }
      requests.addLast(r);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (Request r : requests) {
          if (r.fiber == fiber && r.edge == token) {
            if (r.settled) {
              return CancelResult.LOST;
            }
            return CancelResult.NOT_INTERRUPTIBLE;
          }
        }
        return CancelResult.LOST;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      // Explicit iterator instead of removeIf: the lane unlink on owner
      // wake-apply keeps its exact removal semantics with no lambda
      // capture allocation and no invokedynamic.
      for (Iterator<Request> it = requests.iterator(); it.hasNext(); ) {
        Request r = it.next();
        if (r.fiber == fiber && r.edge == token) {
          it.remove();
        }
      }
    }
  }

  /**
   * True while exactly this lane links exactly this request (caller holds
   * RtsLock). The lane must be the admitted singleton: a forged sibling
   * lane never consults this registry. Typed active-request check for the
   * snapshot park classifier: a linked request (parked or
   * completion-in-flight until owner wake-apply) keeps the fiber's
   * continuation a semantic root.
   */
  static boolean hasRequest(SafeIoLane lane, Fiber f, WaitEdge e) {
    if (lane != LANE) {
      return false;
    }
    for (Request r : LANE.requests) {
      if (r.fiber == f && r.edge == e) {
        return true;
      }
    }
    return false;
  }

  /**
   * Detach one scheduler's linked requests from the lane silently, settled or
   * not (shutdown path): their fibers are dying via scheduler shutdown, so no
   * completion is posted. Settled in-flight records must go too: their
   * completions refuse DONE at apply and would otherwise retain the lane
   * record forever. Other schedulers' requests are untouched. Queued-but-
   * unpolled requests of the dying scheduler still drain through the workers,
   * but their completions no-op on the missing linkage after the lease is
   * released. Integrator wires this into scheduler shutdown.
   */
  static void detach(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      // Explicit iterator instead of removeIf: the same single pass with
      // no lambda capture and no invokedynamic on the shutdown path.
      for (Iterator<Request> it = LANE.requests.iterator(); it.hasNext(); ) {
        if (it.next().fiber.scheduler == s) {
          it.remove();
        }
      }
    }
  }

  /**
   * True while {@code s} owns a linked safe-io request, settled or not
   * (RtsLock). Settled requests deliberately remain linked until owner {@code
   * afterWake}, so linkage (not settled-ness) marks pending-or-in-flight: a
   * completion marked-settled but not yet posted/applied still counts, closing
   * the settle-then-post window for idle roots. Integrator wires this into the
   * foreign-root wait alongside the fd-wait pending check.
   */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (Request r : LANE.requests) {
        if (r.fiber.scheduler == s) {
          return true;
        }
      }
      return false;
    }
  }

  /** Test-only worker handles (a copy; never interrupt them). */
  static Thread[] workersForTest() {
    return WORKERS.clone();
  }

  /**
   * Test-only pool death injection (runs last; the pool is process-global).
   * Same funnel as a genuine worker death.
   */
  static void dieForTest(Throwable cause) {
    workerDied(cause);
  }

  /**
   * Pool death: loud, and no request is ever stranded silently. Only
   * conclusively not-started (QUEUED: still-unsettled and unclaimed) requests
   * fail; ACTIVE requests (claimed, possibly in a C call) are left untouched
   * with lease and linkage retained until their worker returns and settles
   * exactly once — death never detaches another worker's active C call and
   * never posts a premature fault for it. Settled winners keep the completion
   * already posted or in flight. Linkage is retained until owner wake-apply;
   * every QUEUED failure carries its park token and releases its lease, so no
   * segment wedges. Live workers observe the flag and exit; a worker blocked
   * in a syscall settles its ACTIVE request with the true outcome once that
   * call returns, then exits.
   */
  static void workerDied(Throwable cause) {
    death = cause;
    for (Thread w : WORKERS) {
      LockSupport.unpark(w);
    }
    String failureText = coldDeathText(cause);
    ArrayList<Request> owned = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (Request r : LANE.requests) {
        if (!r.claimed && r.trySettle()) {
          r.result = -1L;
          r.errno = 0;
          r.failure = failureText;
          owned.add(r);
        }
      }
    }
    settleDeathFailures(owned, failureText);
  }

  /**
   * Cold death-settlement tail of {@link #workerDied}: drops queued-but-
   * unpolled requests, releases their leases, and posts every owned {@code
   * FAILED} completion. The owned scan uses a hash set instead of the
   * historical quadratic {@code owned.contains} drain scan; failure
   * accumulation and the terminal throw are byte-identical.
   */
  private static void settleDeathFailures(ArrayList<Request> owned, String failureText) {
    java.util.HashSet<Request> ownedSet = new java.util.HashSet<>(owned);
    // Drop queued-but-unpolled requests. Lane-linked QUEUED entries were
    // settled above; a worker that already polled one skips it (see runWorker)
    // without running. Detached QUEUED (shutdown removed the lane entry)
    // never appears in the scan, so release here to avoid a wedge (no post:
    // fibers dying). ACTIVE never appears here (already polled).
    Throwable drainFailure = null;
    Request q;
    while ((q = QUEUE.poll()) != null) {
      if (ownedSet.contains(q)) {
        continue;
      }
      boolean claimed;
      synchronized (RtsLock.LOCK) {
        claimed = q.claimed;
      }
      if (claimed) {
        continue;
      }
      try {
        releaseLeases(q);
      } catch (Throwable t) {
        if (drainFailure == null) {
          drainFailure = t;
        }
      }
    }
    Throwable postFailure = drainFailure;
    for (Request r : owned) {
      try {
        releaseLeases(r);
      } catch (Throwable t) {
        if (postFailure == null) {
          postFailure = t;
        }
      }
      try {
        r.fiber.scheduler.postToOwner(
            r.fiber, new MessageSafeIoComplete(r.fiber, r.edge, -1L, 0, failureText));
      } catch (Throwable t) {
        if (postFailure == null) {
          postFailure = t;
        }
      }
    }
    if (postFailure != null) {
      throw new IllegalStateException("SafeIoOps: workerDied post failure", postFailure);
    }
  }

  /**
   * One worker loop: poll, claim, run one request, repeat. Claim (QUEUED ->
   * ACTIVE) and death (QUEUED -> SETTLED) are ordered by RtsLock: a request
   * settled by death is skipped without running, and a request claimed before
   * death retains its lease until this worker returns. Idles parked until
   * submit (submit always unparks after enqueueing; the park permit makes an
   * early unpark safe, and the loop re-polls after every park, so no wakeup is
   * lost and spurious wakeups are harmless). Never interrupted: no reference
   * escapes except the test-only copy, no code interrupts them, and they never
   * call an interrupt-sensitive wait.
   */
  static void runWorker() {
    try {
      for (;;) {
        if (death != null) {
          return;
        }
        Request r = QUEUE.poll();
        if (r == null) {
          LockSupport.park(PARK_BLOCKER);
          continue;
        }
        boolean run = false;
        boolean releaseDetached = false;
        synchronized (RtsLock.LOCK) {
          if (r.settled) {
            // Already failed by death (lease released + completion posted).
          } else if (r.claimed) {
            // Duplicate poll of an ACTIVE request (poll is exclusive, so this
            // cannot happen); the owning worker retains the lease.
          } else if (death != null) {
            // Service dead, conclusively not-started: leave for death to
            // fail. Detached entries are invisible to death's lane scan, so
            // release the lease here to avoid a wedge (no post: dying).
            if (!hasRequest(LANE, r.fiber, r.edge)) {
              releaseDetached = true;
            }
          } else {
            r.claimed = true;
            run = true;
          }
        }
        if (releaseDetached) {
          try {
            releaseLeases(r);
          } catch (Throwable t) {
            workerDied(t);
            return;
          }
          continue;
        }
        if (!run) {
          continue;
        }
        runRequest(r);
      }
    } catch (Throwable t) {
      workerDied(t);
    }
  }

  /**
   * Run one claimed (ACTIVE) request on a worker: the {@link PosixFdOps} leg
   * DIRECTLY (no lock held across the downcall), capturing rc/errno. A
   * throwing downcall is a worker-internal failure (failure text; rc/errno
   * placeholders the owner ignores). The finally releases the lease first and
   * then settles + posts the completion via the fiber scheduler's {@link
   * Waker}, even after pool death (ACTIVE settles once with its true outcome;
   * death never settled it).
   */
  static void runRequest(Request r) {
    long rc = -1L;
    int errno = 0;
    String failure = null;
    try {
      try {
        if (r.pinnedPath != null) {
          // See Note [Safe realpath rides the safe-io lane] and Note
          // [Safe unlinkat rides the safe-io lane].
          rc = r.pinnedPath.call() == PathCall.UNLINKAT ? runUnlinkat(r) : runRealpath(r);
        } else if (r.kevent != null) {
          // See Note [A kevent wait owns its output].
          rc = FdWaitOps.nativeKevent(r.fd, Addr.nullAddr(), 0, r.buf,
              r.kevent.events(), r.kevent.timeout());
        } else if (r.write) {
          rc = PosixFdOps.write(r.fd, r.buf, r.count);
        } else {
          rc = PosixFdOps.read(r.fd, r.buf, r.count);
        }
        // The leg sets the calling thread's errno cell exactly on -1; the
        // worker is fiber-unbound, so this reads its own host cell. Success
        // preserves it and reports errno 0 (untouched, like C).
        if (rc < 0L) {
          errno = DeviceErrno.get();
        }
      } catch (Throwable t) {
        failure = r.pinnedPath != null
            ? coldWorkerPathFailed(r.pinnedPath.call(), t)
            : coldWorkerFailed(r.write, t);
        rc = -1L;
        errno = 0;
      }
    } finally {
      try {
        releaseLeases(r);
      } catch (Throwable t) {
        if (failure == null) {
          failure = coldLeaseFailed(t);
        }
      }
      complete(r, rc, errno, failure);
    }
  }

  /** Cold worker-failure text: message byte-identical, built off the hot leg. */
  private static String coldWorkerFailed(boolean write, Throwable t) {
    return "SafeIoOps: worker " + (write ? "write" : "read") + " failed: " + t;
  }

  /** Cold pinned-path worker-failure text, built off the leg. */
  private static String coldWorkerPathFailed(PathCall call, Throwable t) {
    return "SafeIoOps: worker "
        + (call == PathCall.UNLINKAT ? "unlinkat" : "realpath")
        + " failed: "
        + t;
  }

  /**
   * Worker leg of {@link #realpathSafe} (see Note [Safe realpath rides the
   * safe-io lane]): decode the pinned path under its lease, resolve with
   * the pinned directory leg, and write the caller buffer through the
   * pinned buffer leg. Answers 0 with {@code resultAddr = buf} on success;
   * -1 with {@code resultAddr = Addr.nullAddr()} on any failure — the
   * directory leg has published the worker thread's errno cell (read by
   * the caller exactly on -1), and an over-long resolution publishes
   * ERANGE here because the pinned buffer leg answers nullAddr without
   * touching the cell.
   */
  private static long runRealpath(Request r) {
    String path = CStringOps.decodeCString(r.pinnedPath.path());
    String resolved = DirectoryAndProcessOps.realpath(path);
    if (resolved == null) {
      r.resultAddr = Addr.nullAddr();
      return -1L;
    }
    Addr out = DirectoryAndProcessOps.writeRealpathBuffer(r.buf, resolved);
    if (out == Addr.nullAddr()) {
      DeviceErrno.set(REALPATH_ERANGE);
      r.resultAddr = Addr.nullAddr();
      return -1L;
    }
    r.resultAddr = out;
    return 0L;
  }

  // Note [Safe unlinkat worker leg]
  // The worker runs the genuine libc `unlinkat` downcall directly (zero
  // copy through the leased path segment for a NATIVE path). The path
  // slice is bounded by the owner's remaining span: a bounded NUL scan
  // over exactly the bytes the kernel may read, a lifted-cell probe
  // over `[offset, nul]`, and no NUL in span refuses loudly with no
  // syscall (the `pathSlice` discipline of the synchronous legs). A
  // STATIC path has no native address, so its bytes (virtual NUL at
  // the payload end) are copied into a confined arena segment freed
  // when the call returns. Flag values other than 0 and this OS's
  // AT_REMOVEDIR answer -1 + EINVAL with no syscall, like C on a bad
  // flag (See Note [Safe unlinkat rides the safe-io lane] for the
  // constant provenance). On a -1 return the captured errno is
  // published to the worker thread's device cell, which `runRequest`
  // reads back exactly on -1; success preserves the cell.

  /** Captured-state layout ({@code struct{int errno}}); leads each unlinkat call. */
  private static final MemoryLayout UNLINKAT_ERRNO_LAYOUT = Linker.Option.captureStateLayout();

  /**
   * Carrier-thread-local preallocated errno capture segment (the
   * {@code PosixFdOps} discipline: one writer, read back in the same
   * straight-line region, no cross-thread state).
   */
  private static final ThreadLocal<MemorySegment> UNLINKAT_ERRNO_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(UNLINKAT_ERRNO_LAYOUT));

  /** Lazily bound {@code unlinkat} handle (providers via PosixLibcLookup). */
  private static volatile MethodHandle unlinkatHandle;

  private static volatile boolean unlinkatTried;

  private static final Object UNLINKAT_BIND_LOCK = new Object();

  /**
   * {@code AT_REMOVEDIR} for an {@code os.name} probe: 0x80 on Darwin
   * ({@code <sys/fcntl.h>}), 0x200 on Linux ({@code <fcntl.h>}), -1
   * (fail-closed sentinel) on an unknown OS. The only nonzero flag the
   * {@code unlinkat} leg admits.
   */
  private static int atRemovedirFor(String osName) {
    if (PosixLibcLookup.isDarwinOs(osName)) {
      return 0x80;
    }
    if (PosixLibcLookup.isLinuxOs(osName)) {
      return 0x200;
    }
    return -1;
  }

  /**
   * The bound {@code unlinkat} downcall handle, bound once from the first
   * {@link PosixLibcLookup#candidates()} provider carrying the symbol.
   * Refuses loudly (no guess, no default lookup) when no provider does.
   */
  @SuppressWarnings("restricted")
  private static MethodHandle unlinkatHandle() {
    MethodHandle h = unlinkatHandle;
    if (h != null) {
      return h;
    }
    synchronized (UNLINKAT_BIND_LOCK) {
      h = unlinkatHandle;
      if (h != null) {
        return h;
      }
      if (unlinkatTried) {
        throw coldUnlinkatNoBinding();
      }
      unlinkatTried = true;
      PosixFdOps.requireNativeAccess();
      FunctionDescriptor descriptor = FunctionDescriptor.of(
          ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
      for (String candidate : PosixLibcLookup.candidates()) {
        SymbolLookup lookup;
        try {
          lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        } catch (RuntimeException e) {
          continue;
        }
        var found = lookup.find("unlinkat");
        if (found.isEmpty()) {
          continue;
        }
        try {
          h = Linker.nativeLinker().downcallHandle(
              found.get(), descriptor, Linker.Option.captureCallState("errno"));
        } catch (RuntimeException e) {
          h = null;
        }
        if (h != null) {
          break;
        }
      }
      unlinkatHandle = h;
      if (h == null) {
        throw coldUnlinkatNoBinding();
      }
      return h;
    }
  }

  private static IllegalStateException coldUnlinkatNoBinding() {
    return new IllegalStateException(
        "REFUSED: SafeIoOps unlinkatSafe requires a libc unlinkat symbol"
            + " (PosixLibcLookup candidates); refusing to guess a provider");
  }

  /**
   * Worker leg of {@link #unlinkatSafe} (see Note [Safe unlinkat worker
   * leg]): answers the C return (0, or -1 with the worker thread's errno
   * cell published) for {@code runRequest} to complete.
   */
  private static long runUnlinkat(Request r) throws Throwable {
    long flags = r.pinnedPath.flags();
    int removedir = atRemovedirFor(System.getProperty("os.name", ""));
    if (flags != 0L && flags != (long) removedir) {
      DeviceErrno.set(DeviceErrno.EINVAL);
      return -1L;
    }
    MethodHandle h = unlinkatHandle();
    Addr path = r.pinnedPath.path();
    Arena arena = null;
    try {
      MemorySegment cPath;
      if (path.profile() == Addr.Profile.STATIC) {
        arena = Arena.ofConfined();
        cPath = staticPathSlice(path, arena);
      } else {
        cPath = nativePathSlice(path);
      }
      MemorySegment state = UNLINKAT_ERRNO_STATE.get();
      int rc = (int) h.invokeExact(state, (int) r.pinnedPath.dirfd(), cPath, (int) flags);
      if (rc < 0) {
        DeviceErrno.set(state.get(ValueLayout.JAVA_INT, 0L));
      }
      return rc;
    } finally {
      if (arena != null) {
        arena.close();
      }
    }
  }

  /** NUL-terminated slice of a STATIC path, copied into {@code arena}. */
  private static MemorySegment staticPathSlice(Addr path, Arena arena) {
    if (!(path.owner instanceof byte[] payload)) {
      throw new IllegalStateException(
          "REFUSED: SafeIoOps unlinkatSafe STATIC path has a malformed owner");
    }
    long start = path.token;
    if (start < 0L || start > payload.length) {
      throw new IllegalStateException(
          "REFUSED: SafeIoOps unlinkatSafe STATIC path offset "
              + Long.toUnsignedString(start) + " over payload of " + payload.length);
    }
    int s = (int) start;
    int end = s;
    while (end < payload.length && payload[end] != 0) {
      end++;
    }
    MemorySegment copy = arena.allocate((long) (end - s) + 1L);
    for (int i = s; i < end; i++) {
      copy.set(ValueLayout.JAVA_BYTE, (long) (i - s), payload[i]);
    }
    copy.set(ValueLayout.JAVA_BYTE, (long) (end - s), (byte) 0);
    return copy;
  }

  /**
   * NUL-terminated slice of a NATIVE path over its remaining span (the
   * lease pins the segment): bounded scan, lifted probe over exactly
   * the bytes the kernel reads, refusal with no syscall on a missing
   * NUL or a closed/missing owner.
   */
  private static MemorySegment nativePathSlice(Addr path) {
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: SafeIoOps unlinkatSafe path native Addr owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: SafeIoOps unlinkatSafe path offset "
              + Long.toUnsignedString(offset) + " over segment of " + size);
    }
    MemorySegment mem = seg.segment();
    long remaining = size - offset;
    long len = -1L;
    for (long i = 0L; i < remaining; i++) {
      if (mem.get(ValueLayout.JAVA_BYTE, offset + i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      throw new IllegalStateException(
          "REFUSED: SafeIoOps unlinkatSafe path has no NUL in " + remaining + " bytes");
    }
    path.refuseIfLiftedIntersect("SafeIoOps unlinkat", offset, len + 1L);
    return mem.asSlice(offset, len + 1L);
  }

  /** Cold lease-release-failure text: message byte-identical, built off the leg. */
  private static String coldLeaseFailed(Throwable t) {
    return "SafeIoOps: lease release failed: " + t;
  }

  /**
   * Settle one ACTIVE request and post its completion. Settles + posts only
   * for still-linked, still-unsettled requests (a shutdown detach may have
   * unlinked it, in which case the lease is already released and no post
   * follows); pool death never settles ACTIVE, so an ACTIVE completion always
   * settles once with its true outcome. Linkage stays until owner wake-apply.
   */
  static void complete(Request r, long rc, int errno, String failure) {
    boolean post = false;
    synchronized (RtsLock.LOCK) {
      if (hasRequest(LANE, r.fiber, r.edge) && r.trySettle()) {
        r.result = rc;
        r.errno = errno;
        r.failure = failure;
        if (failure == null && r.pinnedPath != null && r.pinnedPath.call() == PathCall.REALPATH) {
          // Stage the Addr answer in reference handoff slot 0 before the
          // post (the StrerrorOps complete discipline): the mount
          // restores it to r[0], the lane the addr result rep names.
          r.fiber.writeHandoffRef0(
              r.resultAddr != null ? r.resultAddr : Addr.nullAddr());
        }
        post = true;
      }
    }
    if (post) {
      r.fiber.scheduler.postToOwner(
          r.fiber, new MessageSafeIoComplete(r.fiber, r.edge, rc, errno, failure));
    }
  }
}
