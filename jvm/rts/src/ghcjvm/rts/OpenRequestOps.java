// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.locks.LockSupport;

/**
 * Off-capability {@code __hscore_open} service (Goal 0037 parkopen row):
 * the safe and interruptible {@code ccall __hscore_open} twins
 * {@code (addr,int32,word16,void#)->int32} of the pinned 207 corpus
 * ({@code c_safe_open_} / {@code c_safe_open1_} / {@code c_interruptible_open_}
 * in {@code GHC.Internal.System.Posix.Internals}).
 *
 * <p>Every call queues: no {@code open(2)} ever runs on the capability, even
 * for always-fast paths. The submit path performs in-memory checks only
 * (int32 flags / int mode lanes, path shape, queue capacity), pins the
 * guest owner with a zero-span lease BEFORE the first guest byte is read
 * (the {@code CStringOps} decode precedent: the pin makes a racing guest
 * close refuse loudly instead of invalidating storage mid-scan), copies
 * the exact NUL-terminated path span into a private pinned
 * {@link NativeSegment} buffer (checked byte count, lifted-cell probe over
 * exactly the copied span) under that pin, and releases the guest pin
 * immediately — no guest lease and no guest storage access ever crosses
 * the park or the blocking open. The request carries the
 * private buffer's span lease instead; its explicit lifetime ends when the
 * worker (or the QUEUED-cancel/detach/death settler that removes the entry)
 * releases that lease and closes the private segment. The fiber then parks
 * and the request hands off to a pool of exactly four daemon workers
 * ({@code openio-0..3}), started lazily by the first real submit only —
 * consults such as {@link #hasPendingFor} never start them. Each worker
 * runs {@link PosixFdOps#open} on the private copy directly, captures
 * rc/errno exactly like C, releases the private buffer, and posts a
 * {@link MessageSafeIoComplete} via the fiber scheduler's {@link Waker} —
 * the {@link SafeIoOps} completion mirror, so the existing scheduler
 * owner-apply (result into {@code w[0]}, errno into the target's device
 * cell iff result {@code -1}, success preserves the cell) is reused
 * unchanged. The unsafe twin stays the synchronous
 * {@link PosixFdOps#open} row; neither spelling here is promoted to it.
 *
 * <p>Two lanes share one queue and pool (the {@link FdWaitOps} two-lane
 * precedent), because {@link Blocker#interruptibility()} is lane-declared:
 * <ul>
 *   <li><b>Safe</b> ({@link Interruptibility#DEFERRED_TO_CALL_RETURN}):
 *   cancel of a live request reports {@link CancelResult#NOT_INTERRUPTIBLE}
 *   and the async exception stays queued for post-completion delivery;
 *   settled or absent reports {@link CancelResult#LOST}.</li>
 *   <li><b>Interruptible</b> ({@link Interruptibility#INTERRUPTIBLE}):
 *   cancel of a live (unsettled) request abandons it and reports
 *   {@link CancelResult#REMOVED} — mask permitting, the {@link Dispatcher}
 *   delivery path then unwinds the fiber immediately. The syscall itself
 *   is never recalled (no {@code Thread.interrupt} anywhere; a native
 *   {@code open} in flight runs to its kernel answer): a still-queued
 *   request is removed from the queue here and never runs (an entry a
 *   worker already polled but has not claimed is drained by that worker,
 *   likewise without running), an in-flight request's worker closes the
 *   fresh fd on return instead of posting it, and every worker access is
 *   to the private copy only, so no guest storage is touched after
 *   cancellation. If the worker settled first, cancel
 *   reports {@link CancelResult#LOST} and the handed-off fd delivers
 *   normally (the async exception is deferred past the call return).</li>
 * </ul>
 *
 * <p>Failure channels, kept distinct (the {@link SafeIoOps} discipline):
 * structural failures (bad lanes, malformed path, dead pool, full queue,
 * no scheduler) fault the fiber loudly; real OS outcomes are delivered
 * as {@code result == -1} completions with the exact worker errno (null
 * failure text); worker-internal failures (downcall threw, pool died)
 * fault via non-null failure text.
 *
 * <p>Pool death: the first worker death fails every conclusively
 * not-started (QUEUED) request loudly, releases their private buffers, and
 * refuses later submits. ACTIVE requests settle exactly once with their
 * true outcome (or fd-cleanup when abandoned/detached); linkage is
 * retained until owner wake-apply.
 *
 * <p>Capacity (hard cap): {@code outstanding} (RtsLock) counts every
 * accepted request exactly once from enqueue until its terminal removal —
 * QUEUED in the queue, polled in-transit, ACTIVE in {@code open}, and
 * abandoned-ACTIVE until its worker returns. A QUEUED cancel/detach
 * removes the queue entry under the same lock and frees its slot
 * immediately; an ACTIVE abandon frees its slot only in the worker's
 * completion path. Hence {@code QUEUE.size() <= CAPACITY} always, however
 * often cancellations repeat while all four workers are blocked.
 *
 * <p>Roots (INV-HEAP-002): a request and its fiber are rooted by the park
 * edge (lane linkage until owner {@code afterWake}) plus the completion
 * message through exact owner settlement. The private lease is lifetime
 * bookkeeping only.
 *
 * <p>Locks: submit and settlement take {@code RtsLock} (segment monitors
 * nest inside it as leaves, never reversed); the worker holds no lock
 * across {@link PosixFdOps#open}.
 *
 * <p><b>Integrator wiring owned outside this file:</b> a RootSnapshot
 * ingress arm for {@link OpenLane} (the {@link #hasRequest} typed check,
 * mirroring the safe-io arm), the {@link #hasPendingFor} idle-root consult
 * in Main, and the {@link #detach} call in scheduler shutdown. Edges ride
 * {@link WaitEdge.Kind#SAFE_OPEN}; the snapshot arm must key on the lane,
 * never the kind alone.
 */
public final class OpenRequestOps {
  private OpenRequestOps() {}

  /** Max concurrent linked open requests across both lanes. */
  static final int CAPACITY = 64;

  /** Exactly four daemon workers, {@code openio-0..3}. */
  static final int POOL_SIZE = 4;

  private static final Object PARK_BLOCKER = new Object();

  /** Safe lane: async cancel deferred to call return. */
  static final OpenLane SAFE_LANE = new OpenLane(false);

  /** Interruptible lane: live cancel abandons (REMOVED). */
  static final OpenLane INT_LANE = new OpenLane(true);

  /** Shared FIFO drained by all four workers. */
  private static final ConcurrentLinkedQueue<Request> QUEUE = new ConcurrentLinkedQueue<>();

  /** Accepted requests not yet terminally removed (RtsLock). */
  private static int outstanding = 0;

  /** Non-null once the pool is dead; read by every submitter. */
  static volatile Throwable death = null;

  /** Null until the first real submit starts the pool (never at class init). */
  static volatile Thread[] WORKERS = null;

  /** Start the four workers once. Caller holds RtsLock; real submits only. */
  private static void ensureWorkersLocked() {
    if (WORKERS != null || death != null) {
      return;
    }
    Thread[] workers = new Thread[POOL_SIZE];
    for (int i = 0; i < POOL_SIZE; i++) {
      Thread worker = new Thread(OpenRequestOps::runWorker, "openio-" + i);
      worker.setDaemon(true);
      worker.setUncaughtExceptionHandler((t, e) -> workerDied(e));
      workers[i] = worker;
    }
    WORKERS = workers;
    for (Thread worker : workers) {
      worker.start();
    }
  }

  /** Safe leg: queue only, never an inline syscall. */
  public static int openSafe(Fiber f, Addr path, long flags, long mode) {
    return submit(f, path, flags, mode, SAFE_LANE);
  }

  /** Interruptible leg: same contract, abandoning cancel. */
  public static int openInterruptible(Fiber f, Addr path, long flags, long mode) {
    return submit(f, path, flags, mode, INT_LANE);
  }

  private static String coldWorkerDead() {
    return "OpenRequestOps: worker dead: " + death;
  }

  private static String coldDeathText(Throwable cause) {
    return "OpenRequestOps: worker died: " + cause;
  }

  private static String coldCapacity() {
    return "OpenRequestOps: capacity " + CAPACITY + " requests exceeded";
  }

  /** Private pinned path copy plus its span lease (explicit lifetime). */
  private static final class PathCopy {
    final NativeSegment segment;
    final Addr addr;
    final NativeOpLease lease;

    PathCopy(NativeSegment segment, Addr addr, NativeOpLease lease) {
      this.segment = segment;
      this.addr = addr;
      this.lease = lease;
    }

    /** Idempotent, never throws: lease release precedes segment close. */
    void release() {
      try {
        lease.release();
      } catch (RuntimeException ignored) {
        // Idempotent release; close below must still run.
      }
      try {
        segment.close();
      } catch (RuntimeException ignored) {
        // Unpublished copy: a close failure leaks only this buffer.
      }
    }
  }

  /**
   * Copy the exact NUL-terminated path span into a private pinned buffer
   * (the {@link PosixFdOps} {@code openPathSlice} discipline, in-memory
   * only): null, non-NATIVE, closed-owner, overrun, and unterminated shapes
   * refuse before any park.
   *
   * <p>Lifetime: the metadata checks above the pin read no guest bytes
   * ({@code byteSize} is a plain extent read). The guest owner is then
   * pinned by a zero-span lease BEFORE the NUL scan — the {@code
   * CStringOps} decode precedent — so a guest {@code close} racing the
   * scan/copy refuses loudly under the segment monitor (or {@code
   * acquireSpan}'s in-monitor closed check refuses this copy when the
   * close won first); storage can never be invalidated mid-copy. The
   * zero span pins without rejecting lifted cells beyond a NUL that may
   * occur earlier; the lifted probe then runs over exactly {@code len+1}
   * checked bytes, byte-identical to the former post-scan {@code
   * acquireSpan(path, len+1)} refusal. The guest pin is released in
   * {@code finally} on every path (success, refusal, {@code Error}) and
   * never crosses park or blocking open; the returned lease pins the
   * private copy.
   */
  private static PathCopy copyPath(Addr path) {
    if (path == null) {
      throw new IllegalStateException("REFUSED: OpenRequestOps open with null Addr");
    }
    if (path.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: OpenRequestOps open path is not a NATIVE Addr");
    }
    if (!(path.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: OpenRequestOps open path owner closed or missing");
    }
    long offset = path.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw new IllegalStateException(
          "REFUSED: OpenRequestOps open path offset " + offset + " over segment of " + size);
    }
    long remaining = size - offset;
    // Pin BEFORE the first guest byte is read: claimLease's in-monitor
    // closed check is authoritative against a racing close, and while
    // pinned, NativeSegment.close refuses instead of invalidating the
    // arena under the scan/copy below.
    NativeOpLease guest = NativeOpLease.acquireSpan(path, 0L);
    NativeSegment priv = null;
    NativeOpLease lease = null;
    try {
      MemorySegment mem = seg.segment();
      long len = -1L;
      for (long i = 0L; i < remaining; i++) {
        if (mem.get(ValueLayout.JAVA_BYTE, offset + i) == 0) {
          len = i;
          break;
        }
      }
      if (len < 0L) {
        throw new IllegalStateException(
            "REFUSED: OpenRequestOps open path has no NUL in " + remaining + " bytes");
      }
      long count = len + 1L; // checked: 0 < count <= remaining <= segment size
      path.refuseIfLiftedIntersect("NativeOpLease acquire", offset, count);
      priv = new NativeSegment(count);
      MemorySegment dst = priv.segment();
      dst.copyFrom(mem.asSlice(offset, count));
      if (dst.get(ValueLayout.JAVA_BYTE, len) != 0) {
        throw new IllegalStateException(
            "REFUSED: OpenRequestOps open path changed during copy");
      }
      Addr addr = Addr.nativeAddr(priv, 0L);
      lease = NativeOpLease.acquireSpan(addr, count);
      return new PathCopy(priv, addr, lease);
    } catch (RuntimeException | Error e) {
      if (lease != null) {
        // Private pin already taken (only the PathCopy allocation can
        // throw here): release it first so the close below can succeed.
        try {
          lease.release();
        } catch (RuntimeException ignored) {
          // Close below must still run and must not mask the refusal.
        }
      }
      if (priv != null) {
        try {
          priv.close();
        } catch (RuntimeException ignored) {
          // Close must not mask the refusal.
        }
      }
      throw e;
    } finally {
      guest.release(); // guest pin never crosses park or blocking open
    }
  }

  private static int submit(Fiber f, Addr path, long flags, long mode, OpenLane lane) {
    if (f == null) {
      throw new NullPointerException("OpenRequestOps fiber");
    }
    if (flags != (int) flags) {
      return f.fault("REFUSED: OpenRequestOps flags " + flags + " outside the int32 lane");
    }
    if (mode != (int) mode) {
      return f.fault("REFUSED: OpenRequestOps mode " + mode + " outside the int lane");
    }
    PathCopy copy;
    try {
      copy = copyPath(path);
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    synchronized (RtsLock.LOCK) {
      if (death != null) {
        copy.release();
        return f.fault(coldWorkerDead());
      }
      if (f.scheduler == null) {
        copy.release();
        return f.fault("REFUSED: OpenRequestOps submit requires a scheduler for completion post");
      }
      if (outstanding >= CAPACITY) {
        copy.release();
        return f.fault(coldCapacity());
      }
      ensureWorkersLocked(); // first real submit starts the pool
      return enqueueLocked(f, copy, flags, mode, lane);
    }
  }

  /** Free one accepted request's capacity slot, exactly once (RtsLock held). */
  private static void releaseCapacityLocked(Request r) {
    if (r.counted) {
      r.counted = false;
      outstanding--;
    }
  }

  /**
   * End a request's private-buffer lifetime: release its lease, then close
   * the private segment (null for directly constructed legacy requests,
   * which carry only a lease). Idempotent and never throws: cleanup has no
   * fiber left to report to on the detach/abandon paths.
   */
  private static void releaseBuffer(Request r) {
    try {
      if (r.lease != null) {
        r.lease.release();
      }
    } catch (Throwable ignored) {
      // Idempotent release; close below must still run.
    }
    try {
      if (r.buffer != null) {
        r.buffer.close();
      }
    } catch (Throwable ignored) {
      // Lease already released; a close failure leaks only the copy.
    }
  }

  private static int enqueueLocked(
      Fiber f, PathCopy copy, long flags, long mode, OpenLane lane) {
    WaitEdge edge = new WaitEdge(
        WaitEdge.Kind.SAFE_OPEN,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        lane,
        f,
        lane.nextEdge.getAndIncrement());
    Request req =
        new Request(BoundTask.OwnerKind.POOL, f, edge, lane, copy.addr, flags, mode, copy.lease);
    req.buffer = copy.segment;
    lane.linking = req;
    try {
      Fiber.park(f, lane, edge);
    } catch (RuntimeException e) {
      lane.linking = null;
      releaseBuffer(req);
      throw e;
    }
    lane.linking = null;
    if (f.state != FiberState.BLOCKED) {
      releaseBuffer(req);
      throw new IllegalStateException("park must BLOCK without wakeCredits");
    }
    f.scheduler.block(f);
    req.counted = true;
    outstanding++;
    QUEUE.add(req);
    Thread[] workers = WORKERS;
    if (workers != null) {
      for (Thread w : workers) {
        LockSupport.unpark(w);
      }
    }
    return Abi.BLOCK;
  }

  /**
   * One queued or in-flight open request. Identity is fixed in final
   * fields before park/enqueue; {@link #settled} is the one authoritative
   * latch (RtsLock only). {@link #path} is the private-copy address on the
   * submit path (never guest storage), {@link #lease} pins that private
   * copy, and {@link #buffer} is its segment, null only for directly
   * constructed legacy requests. Lifecycle: QUEUED (!claimed && !settled,
   * in {@code QUEUE} or polled in-transit) {@literal ->} ACTIVE (claimed,
   * worker in {@code open}) {@literal ->} SETTLED (exactly once);
   * interruptible cancel may instead mark ABANDONED from QUEUED or ACTIVE,
   * unlinking the lane entry in {@code cancel} (the fdwait REMOVED
   * precedent). QUEUED abandonment removes the entry and ends the private
   * lifetime in {@code cancel}; ACTIVE abandonment leaves both to the
   * worker's completion path. {@link #counted} marks the held capacity
   * slot (RtsLock only), freed exactly once at terminal removal.
   */
  static final class Request implements BoundTask.NativeRequest {
    final BoundTask.OwnerKind owner;
    final Fiber fiber;
    final WaitEdge edge;
    final OpenLane lane;
    final Addr path;
    final long flags;
    final long mode;
    final NativeOpLease lease;
    NativeSegment buffer;
    boolean claimed;
    boolean settled;
    boolean abandoned;
    boolean counted;
    long result;
    int errno;
    String failure;

    Request(
        BoundTask.OwnerKind owner,
        Fiber fiber,
        WaitEdge edge,
        OpenLane lane,
        Addr path,
        long flags,
        long mode,
        NativeOpLease lease) {
      if (owner == null || fiber == null || edge == null || lane == null || lease == null) {
        throw new IllegalStateException("REFUSED: OpenRequestOps.Request binding has a null lane");
      }
      if (edge.waiter != fiber) {
        throw new IllegalStateException("REFUSED: OpenRequestOps.Request token waiter is not the fiber");
      }
      this.owner = owner;
      this.fiber = fiber;
      this.edge = edge;
      this.lane = lane;
      this.path = path;
      this.flags = flags;
      this.mode = mode;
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
   * Row lanes and {@link Blocker}. Safe lanes never unlink in cancel
   * (deferred); interruptible lanes unlink a live request and mark it
   * abandoned. A QUEUED entry still in the queue is removed and its
   * private buffer released here (it can never run); a polled in-transit
   * or ACTIVE entry stays with its worker, which drains it without
   * running or closes its fresh fd. Settled or absent reports LOST in
   * both. {@link #afterWake} unlinks exactly at owner wake-apply.
   */
  static final class OpenLane implements Blocker {
    final boolean interruptible;
    final ArrayDeque<Request> requests = new ArrayDeque<>();
    final AtomicLong nextEdge = new AtomicLong(0L);
    Request linking = null;

    OpenLane(boolean interruptible) {
      this.interruptible = interruptible;
    }

    @Override
    public Interruptibility interruptibility() {
      return interruptible
          ? Interruptibility.INTERRUPTIBLE
          : Interruptibility.DEFERRED_TO_CALL_RETURN;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {
      Request r = linking;
      if (r == null || r.fiber != fiber || r.edge != edge) {
        throw new IllegalStateException("OpenLane.link without a submitted request");
      }
      requests.addLast(r);
    }

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      synchronized (RtsLock.LOCK) {
        for (Iterator<Request> it = requests.iterator(); it.hasNext(); ) {
          Request r = it.next();
          if (r.fiber == fiber && r.edge == token) {
            if (r.settled) {
              return CancelResult.LOST;
            }
            if (!interruptible) {
              return CancelResult.NOT_INTERRUPTIBLE;
            }
            // Abandon: terminal latch first, then unlink. A QUEUED entry
            // still in QUEUE is removed here, freeing its capacity slot
            // and ending its private lifetime under the lock that forbids
            // the claim transition, so no worker can ever run it. A polled
            // in-transit entry (remove fails) or an ACTIVE entry stays
            // with its worker: drain-without-run, or close-and-drop.
            r.abandoned = true;
            r.settled = true;
            it.remove();
            if (!r.claimed && QUEUE.remove(r)) {
              releaseCapacityLocked(r);
              releaseBuffer(r);
            }
            return CancelResult.REMOVED;
          }
        }
        return CancelResult.LOST;
      }
    }

    @Override
    public void afterWake(Fiber fiber, Object token) {
      for (Iterator<Request> it = requests.iterator(); it.hasNext(); ) {
        Request r = it.next();
        if (r.fiber == fiber && r.edge == token) {
          it.remove();
        }
      }
    }
  }

  /** True while exactly this lane links exactly this request (RtsLock held). */
  static boolean hasRequest(OpenLane lane, Fiber f, WaitEdge e) {
    if (lane != SAFE_LANE && lane != INT_LANE) {
      return false;
    }
    for (Request r : lane.requests) {
      if (r.fiber == f && r.edge == e) {
        return true;
      }
    }
    return false;
  }

  /** Detach one scheduler's linked requests silently (shutdown path). */
  static void detach(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      detachLane(SAFE_LANE, s);
      detachLane(INT_LANE, s);
    }
  }

  private static void detachLane(OpenLane lane, Scheduler s) {
    for (Iterator<Request> it = lane.requests.iterator(); it.hasNext(); ) {
      Request r = it.next();
      if (r.fiber.scheduler == s) {
        it.remove();
        r.abandoned = true; // worker completes this as drop (fd cleanup)
        if (!r.claimed && QUEUE.remove(r)) {
          // QUEUED and unreachable by any worker: end it here. A polled
          // in-transit entry is drained by its worker without running.
          r.settled = true;
          releaseCapacityLocked(r);
          releaseBuffer(r);
        }
      }
    }
  }

  /** True while {@code s} owns a linked open request, settled or not (RtsLock). */
  static boolean hasPendingFor(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      for (OpenLane lane : new OpenLane[] {SAFE_LANE, INT_LANE}) {
        for (Request r : lane.requests) {
          if (r.fiber.scheduler == s) {
            return true;
          }
        }
      }
      return false;
    }
  }

  /**
   * Pool death: loud, no request stranded. Conclusively not-started
   * (QUEUED, linked) requests fail with a FAILED-shaped completion and
   * release their private buffers; ACTIVE requests settle exactly once
   * with their true outcome; abandoned/detached entries drain through the
   * workers with buffer release (and fd cleanup when an open returns).
   */
  static void workerDied(Throwable cause) {
    death = cause;
    Thread[] workers = WORKERS;
    if (workers != null) {
      for (Thread w : workers) {
        LockSupport.unpark(w);
      }
    }
    String failureText = coldDeathText(cause);
    ArrayList<Request> owned = new ArrayList<>();
    ArrayList<Request> drained = new ArrayList<>();
    synchronized (RtsLock.LOCK) {
      for (OpenLane lane : new OpenLane[] {SAFE_LANE, INT_LANE}) {
        for (Request r : lane.requests) {
          if (!r.claimed && r.trySettle()) {
            r.result = -1L;
            r.errno = 0;
            r.failure = failureText;
            owned.add(r);
          }
        }
      }
      // Exclusive poll: drained entries are terminally removed here (their
      // capacity slots freed exactly once). An entry a worker already
      // polled is not drained here; that worker frees its slot on drain.
      Request q;
      while ((q = QUEUE.poll()) != null) {
        releaseCapacityLocked(q);
        drained.add(q);
      }
    }
    Throwable postFailure = null;
    for (Request r : drained) {
      releaseBuffer(r);
    }
    for (Request r : owned) {
      releaseBuffer(r);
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
      throw new IllegalStateException("OpenRequestOps: workerDied post failure", postFailure);
    }
  }

  /** One worker loop: poll, claim, run one request, repeat. Never interrupted. */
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
        boolean releaseOnly = false;
        synchronized (RtsLock.LOCK) {
          if (r.claimed) {
            // Exclusive poll: cannot happen; owning worker retains it.
          } else if (r.settled || death != null || !hasRequest(r.lane, r.fiber, r.edge)) {
            // Cancelled/detached in-transit, or pool dead: never run the
            // open. This worker owns the in-transit terminal removal
            // (capacity + private buffer); a linked death-settled entry
            // is still posted by workerDied, which needs no latch here.
            releaseCapacityLocked(r);
            releaseOnly = true;
          } else {
            r.claimed = true;
            run = true;
          }
        }
        if (releaseOnly) {
          releaseBuffer(r);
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
   * Run one claimed request on a worker. The {@link PosixFdOps#open} leg
   * runs directly on the private copy (no lock held, no guest storage);
   * rc/errno captured exactly like C; the private buffer lifetime ends
   * before settlement publishes.
   */
  static void runRequest(Request r) {
    long rc = -1L;
    int errno = 0;
    String failure = null;
    try {
      try {
        rc = PosixFdOps.open(r.path, r.flags, r.mode);
        if (rc < 0L) {
          errno = DeviceErrno.get();
        }
      } catch (Throwable t) {
        failure = "OpenRequestOps: worker open failed: " + t;
        rc = -1L;
        errno = 0;
      }
    } finally {
      releaseBuffer(r);
      complete(r, rc, errno, failure);
    }
  }

  /**
   * Settle one ACTIVE request exactly once. A still-linked winner posts
   * its completion (fd or -1/errno, or failure text). An abandoned or
   * detached request posts nothing: a successful fresh fd is closed
   * here so no descriptor leaks past cancellation or shutdown.
   */
  static void complete(Request r, long rc, int errno, String failure) {
    boolean post = false;
    boolean drop = false;
    synchronized (RtsLock.LOCK) {
      releaseCapacityLocked(r);
      // A failure-shaped outcome never carries a live fd to the fiber:
      // rc >= 0 with failure drops (and closes) instead of posting, so a
      // positive fd is never lost after cancellation or cleanup failure.
      if (!r.abandoned
          && hasRequest(r.lane, r.fiber, r.edge)
          && (failure == null || rc < 0L)
          && r.trySettle()) {
        r.result = rc;
        r.errno = errno;
        r.failure = failure;
        post = true;
      } else {
        drop = true;
      }
    }
    if (drop) {
      if (rc >= 0L) {
        try {
          PosixFdOps.close(rc);
        } catch (Throwable ignored) {
          // Fresh fd, single close attempt: a close failure here has no
          // fiber left to report to (abandoned/detached); never kill the
          // worker over cleanup.
        }
      }
      return;
    }
    if (post) {
      r.fiber.scheduler.postToOwner(
          r.fiber, new MessageSafeIoComplete(r.fiber, r.edge, rc, errno, failure));
    }
  }
}
