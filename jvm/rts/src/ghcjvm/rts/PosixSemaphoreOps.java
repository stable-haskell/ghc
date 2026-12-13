// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Map;

/**
 * Safe named POSIX semaphore legs for the pinned unix-2.8.8.0
 * {@code System.Posix.Semaphore} capi {@code safe} wrappers (ff48.tsv
 * labels ZC0..ZC7: {@code sem_post}, {@code sem_trywait},
 * {@code sem_wait} interruptible/safe, {@code sem_getvalue},
 * {@code sem_close}, {@code sem_open}, {@code sem_unlink}):
 * {@code sem_openSafe} / {@code sem_closeSafe} / {@code sem_unlinkSafe} /
 * {@code sem_getvalueSafe} / {@code sem_trywaitSafe} / {@code sem_postSafe}.
 * Blocking {@code sem_wait} rides {@link SemaphoreWaitOps}:
 * {@code sem_waitSafe} (safe, uninterruptible) and
 * {@code sem_waitInterruptible} (interruptible) park on its lanes and
 * are served by bounded {@code sem_trywait} attempts on one dedicated
 * worker -- the blocking {@code sem_wait} downcall is never issued on
 * any thread, so no worker pool can be held indefinitely, and a cancel
 * landing after a claim hands the token straight back with
 * {@code sem_post}.
 *
 * <p>Every leg queues on the safe-io lane through
 * {@link SafeIoOps#submitNative(Fiber, SafeIoOps.NativeJob)}: preflight
 * (in-memory only) and {@link NativeOpLease} span leases run on the
 * capability before submit; the genuine libc downcall runs on a worker
 * inside the job. Ordinary libc failure returns -1 from
 * {@code NativeJob.run()} with the captured errno published through
 * {@link DeviceErrno#set}; an unchecked exception from {@code run()}
 * (for example an unbound symbol) is the structural-refusal channel.
 *
 * <p>Handle discipline (no raw pointer from guest): {@code sem_open}
 * returns a libc {@code sem_t*} which is kept outside guest storage and
 * registered by opaque token identity in
 * {@link #LIVE}. The guest {@link Addr} handed back is that opaque owner
 * at offset 0. {@code sem_close}/{@code sem_getvalue}/
 * {@code sem_trywait}/{@code sem_post}/{@code sem_wait} accept an
 * {@code Addr} only when preflight finds it NATIVE at offset 0 on a
 * live registered owner; a forged guest-allocated (or
 * pure/static/managed/offset) address refuses with {@link Abi#FAULT}
 * before submit and never reaches libc. A successful {@code sem_close}
 * unregisters the handle; a failed close keeps the handle live,
 * exactly like C. The downcall argument is always the registered libc
 * segment, never guest bits. While a {@code sem_wait} lease is active
 * on a handle its {@link LiveHandle} wait count is positive and
 * {@code sem_close} refuses (closing a semaphore another fiber is
 * waiting on is undefined in C; failing closed keeps the waiter -- and
 * every other nonblocking lane user contending for {@link #LIVE} --
 * making progress instead of downcalling into a freed descriptor).
 *
 * <p>Name discipline: a NATIVE name is leased over its full remaining
 * span and must hold a NUL inside that span (bounded preflight scan); a
 * STATIC name rides its strong immutable edge with no lease and is
 * copied into a confined arena on the worker (the
 * {@code SafeIoOps} unlinkat precedent). {@code sem_getvalue}'s
 * {@code sval} is a writable NATIVE span of at least 4 bytes. Numeric
 * lanes are checked before submit: {@code oflag} and {@code mode} must
 * fit the int32 lane, {@code value} the unsigned-32 lane.
 * {@code sem_open} is variadic in C: with {@code O_CREAT} set the
 * (mode, value) pair is passed, without it only (name, oflag).
 */
public final class PosixSemaphoreOps {
  private PosixSemaphoreOps() {}

  @SuppressWarnings("restricted")
  private static final java.lang.foreign.StructLayout CAPTURE_LAYOUT =
      Linker.Option.captureStateLayout();

  /**
   * One live handle: the exact libc {@code sem_t*} segment passed to
   * downcalls plus the count of active {@code sem_wait} leases on it.
   * Guarded exclusively by {@code synchronized (LIVE)}; the count is
   * incremented in {@link #registerWaitHandle} before park and
   * decremented exactly once when the wait lane releases the waiter
   * lease, so {@code sem_close} can refuse under the same lock while
   * any wait is active (no use-after-close) without ever blocking on
   * the wait itself (no starvation of the lane).
   */
  private static final class LiveHandle {
    final MemorySegment sem;
    int waits;

    LiveHandle(MemorySegment sem) {
      this.sem = sem;
    }
  }

  /**
   * Live semaphore handles, keyed by opaque token identity. An entry
   * lives from a successful {@code sem_open} until a successful
   * {@code sem_close} (the Haskell {@code ForeignPtr} finalizer path);
   * nothing here is a semantic root (INV-HEAP-002).
   */
  private static final Map<NativeSegment, LiveHandle> LIVE =
      Collections.synchronizedMap(new IdentityHashMap<>());

  /** Bytes leased for one {@code sem_t} handle argument (pointer pin). */
  private static final long HANDLE_LEASE_BYTES = 8L;

  /** Bytes in one {@code int} result span ({@code sem_getvalue}). */
  private static final long SVAL_BYTES = 4L;

  // ------------------------------------------------------------ binding

  private static volatile MethodHandle openCreatHandle;
  private static volatile MethodHandle openHandle;
  private static volatile MethodHandle closeHandle;
  private static volatile MethodHandle unlinkHandle;
  private static volatile MethodHandle getvalueHandle;
  private static volatile MethodHandle trywaitHandle;
  private static volatile MethodHandle postHandle;

  private static MethodHandle handleFor(String symbol) {
    MethodHandle h = cachedFor(symbol);
    if (h != null) {
      return h;
    }
    synchronized (PosixSemaphoreOps.class) {
      h = cachedFor(symbol);
      if (h != null) {
        return h;
      }
      FunctionDescriptor desc;
      Linker.Option[] extra;
      switch (symbol) {
        case "sem_open_creat" ->
            {
              desc = FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.ADDRESS,
                  ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT);
              extra = new Linker.Option[] {Linker.Option.firstVariadicArg(2)};
            }
        case "sem_open" ->
            {
              desc = FunctionDescriptor.of(ValueLayout.ADDRESS, ValueLayout.ADDRESS, ValueLayout.JAVA_INT);
              extra = new Linker.Option[0];
            }
        case "sem_unlink" ->
            {
              desc = FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
              extra = new Linker.Option[0];
            }
        case "sem_getvalue" ->
            {
              desc = FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
                  ValueLayout.ADDRESS);
              extra = new Linker.Option[0];
            }
        default ->
            {
              desc = FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS);
              extra = new Linker.Option[0];
            }
      }
      String libcSymbol = symbol.equals("sem_open_creat") ? "sem_open" : symbol;
      h = bind(libcSymbol, desc, extra);
      if (h == null) {
        throw refuse(libcSymbol, "has no libc binding on this JVM");
      }
      switch (symbol) {
        case "sem_open_creat" -> openCreatHandle = h;
        case "sem_open" -> openHandle = h;
        case "sem_close" -> closeHandle = h;
        case "sem_unlink" -> unlinkHandle = h;
        case "sem_getvalue" -> getvalueHandle = h;
        case "sem_trywait" -> trywaitHandle = h;
        default -> postHandle = h;
      }
      return h;
    }
  }

  private static MethodHandle cachedFor(String symbol) {
    return switch (symbol) {
      case "sem_open_creat" -> openCreatHandle;
      case "sem_open" -> openHandle;
      case "sem_close" -> closeHandle;
      case "sem_unlink" -> unlinkHandle;
      case "sem_getvalue" -> getvalueHandle;
      case "sem_trywait" -> trywaitHandle;
      case "sem_post" -> postHandle;
      default -> null;
    };
  }

  /** First allowlisted candidate providing {@code symbol} wins; null when unbound. */
  @SuppressWarnings("restricted")
  private static MethodHandle bind(String symbol, FunctionDescriptor desc, Linker.Option[] extra) {
    PosixFdOps.requireNativeProfile();
    for (String candidate : PosixLibcLookup.candidates()) {
      SymbolLookup lookup;
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
      } catch (RuntimeException e) {
        continue;
      }
      var found = lookup.find(symbol);
      if (found.isPresent()) {
        try {
          Linker.Option[] options = new Linker.Option[extra.length + 1];
          options[0] = Linker.Option.captureCallState("errno");
          System.arraycopy(extra, 0, options, 1, extra.length);
          return Linker.nativeLinker().downcallHandle(found.get(), desc, options);
        } catch (RuntimeException e) {
          return null;
        }
      }
    }
    return null;
  }

  /** True once every family symbol resolves on this JVM (check seam). */
  static boolean allBound() {
    try {
      handleFor("sem_open_creat");
      handleFor("sem_open");
      handleFor("sem_close");
      handleFor("sem_unlink");
      handleFor("sem_getvalue");
      handleFor("sem_trywait");
      handleFor("sem_post");
      return true;
    } catch (IllegalStateException e) {
      return false;
    }
  }

  private static IllegalStateException refuse(String what, String why) {
    return new IllegalStateException("REFUSED: PosixSemaphoreOps " + what + " " + why);
  }

  // ------------------------------------------------------------ downcalls

  private interface Downcall {
    int run(MemorySegment state) throws Throwable;
  }

  /**
   * Runs one int-returning downcall: -1 publishes the captured errno
   * (EINVAL when the capture is empty, EINTR on Java interrupt),
   * success preserves the cell exactly like C.
   */
  private static int runInt(String symbol, Downcall call) {
    try (var arena = Arena.ofConfined()) {
      @SuppressWarnings("restricted")
      MemorySegment state = arena.allocate(CAPTURE_LAYOUT);
      int rc = call.run(state);
      if (rc == -1) {
        int captured = state.get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
      }
      return rc;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return -1;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixSemaphoreOps." + symbol + " downcall failed: " + e, e);
    }
  }

  // ------------------------------------------------------------ preflight

  /** Resolved name operand: a native slice plus its lease, or a STATIC address to copy on the worker. */
  private record NamePrep(MemorySegment slice, Addr staticName, NativeOpLease lease) {}

  /** Bounded NUL scan of a NATIVE name over its remaining span; refuses with no syscall. */
  @SuppressWarnings("restricted")
  private static NamePrep prepName(Addr name, String op) {
    if (name == null) {
      throw refuse(op, "with null Addr name");
    }
    if (name.profile() == Addr.Profile.STATIC) {
      if (!(name.owner instanceof byte[] payload) || name.token < 0L || name.token > payload.length) {
        throw refuse(op, "STATIC name token outside its payload");
      }
      return new NamePrep(null, name, null);
    }
    if (name.profile() != Addr.Profile.NATIVE) {
      throw refuse(op, "name is not a NATIVE or STATIC Addr");
    }
    if (!(name.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw refuse(op, "name owner closed or missing");
    }
    long offset = name.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0) {
      throw refuse(op, "name span " + Long.toUnsignedString(offset) + " over segment of " + size);
    }
    long remaining = size - offset;
    MemorySegment mem = seg.segment();
    long len = -1L;
    for (long i = 0L; i < remaining; i++) {
      if (mem.get(ValueLayout.JAVA_BYTE, offset + i) == 0) {
        len = i;
        break;
      }
    }
    if (len < 0L) {
      throw refuse(op, "name has no NUL in " + remaining + " bytes");
    }
    name.refuseIfLiftedIntersect("PosixSemaphoreOps " + op, offset, len + 1L);
    NativeOpLease lease = NativeOpLease.acquireSpan(name, remaining);
    return new NamePrep(mem.asSlice(offset, len + 1L), null, lease);
  }

  /** The registered libc segment for a guest handle Addr; refuses forged or dead handles. */
  private static MemorySegment liveHandle(Addr sem, String op) {
    if (sem == null) {
      throw refuse(op, "with null Addr semaphore");
    }
    if (sem.profile() != Addr.Profile.NATIVE || !(sem.owner instanceof NativeSegment seg)) {
      throw refuse(op, "semaphore is not a sem_open handle Addr");
    }
    if (sem.token != 0L) {
      throw refuse(op, "semaphore handle offset " + sem.token + " is not the handle origin");
    }
    if (seg.isClosed()) {
      throw refuse(op, "semaphore handle owner closed");
    }
    MemorySegment libc;
    synchronized (LIVE) {
      LiveHandle live = LIVE.get(seg);
      libc = live == null ? null : live.sem;
    }
    if (libc == null) {
      throw refuse(op, "semaphore handle is unknown or already closed");
    }
    return libc;
  }

  private static NativeOpLease leaseHandle(Addr sem) {
    return NativeOpLease.acquireSpan(sem, HANDLE_LEASE_BYTES);
  }

  /**
   * Validates a {@code sem_wait} handle exactly like {@link #liveHandle}
   * and, under {@code synchronized (LIVE)}, takes one active-wait lease
   * on it. Registration and the close-side refusal in
   * {@code SemCloseJob} share the LIVE lock, so a racing close either
   * removes the entry first (this refuses, FAULT before any park) or
   * observes the positive count and refuses itself -- never both
   * succeed. The matching {@link #releaseWaitHandle} runs exactly once
   * when {@link SemaphoreWaitOps} releases the waiter lease.
   */
  private static MemorySegment registerWaitHandle(Addr sem, String op) {
    if (sem == null) {
      throw refuse(op, "with null Addr semaphore");
    }
    if (sem.profile() != Addr.Profile.NATIVE || !(sem.owner instanceof NativeSegment seg)) {
      throw refuse(op, "semaphore is not a sem_open handle Addr");
    }
    if (sem.token != 0L) {
      throw refuse(op, "semaphore handle offset " + sem.token + " is not the handle origin");
    }
    if (seg.isClosed()) {
      throw refuse(op, "semaphore handle owner closed");
    }
    synchronized (LIVE) {
      LiveHandle live = LIVE.get(seg);
      if (live == null) {
        throw refuse(op, "semaphore handle is unknown or already closed");
      }
      live.waits++;
      return live.sem;
    }
  }

  /** Drops one active-wait lease; a no-op when the entry is already gone. */
  static void releaseWaitHandle(NativeSegment owner) {
    synchronized (LIVE) {
      LiveHandle live = LIVE.get(owner);
      if (live != null && live.waits > 0) {
        live.waits--;
      }
    }
  }

  /**
   * One bounded {@code sem_trywait} attempt for the wait lane,
   * returning the raw rc (-1 publishes the captured errno on this
   * thread via {@link #runInt}). The liveness re-check and the
   * downcall run under {@code synchronized (LIVE)} -- the corrected
   * registry discipline the unary jobs use -- so a racing
   * {@code sem_close} can neither interleave between check and call
   * nor free the descriptor under an in-flight attempt; a handle
   * already closed answers -1 with EBADF instead of downcalling.
   */
  static int trywaitOnce(NativeSegment owner, MemorySegment sem) {
    synchronized (LIVE) {
      LiveHandle live = LIVE.get(owner);
      if (live == null || live.sem != sem) {
        DeviceErrno.set(DeviceErrno.EBADF);
        return -1;
      }
      return runInt("sem_trywait",
          state -> (int) handleFor("sem_trywait").invokeExact(state, sem));
    }
  }

  /** One {@code sem_post} for the wait lane (restores a cancelled claim); same LIVE discipline as {@link #trywaitOnce}. */
  static int postOnce(NativeSegment owner, MemorySegment sem) {
    synchronized (LIVE) {
      LiveHandle live = LIVE.get(owner);
      if (live == null || live.sem != sem) {
        DeviceErrno.set(DeviceErrno.EBADF);
        return -1;
      }
      return runInt("sem_post",
          state -> (int) handleFor("sem_post").invokeExact(state, sem));
    }
  }

  /** Writable NATIVE result span of at least {@code min} bytes, leased over its remainder. */
  @SuppressWarnings("restricted")
  private static MemorySegment prepSval(Addr sval, String op, NativeOpLease[] leaseOut) {
    if (sval == null) {
      throw refuse(op, "with null Addr sval");
    }
    if (sval.profile() != Addr.Profile.NATIVE || !(sval.owner instanceof NativeSegment seg)) {
      throw refuse(op, "sval is not a NATIVE Addr");
    }
    if (seg.isClosed()) {
      throw refuse(op, "sval owner closed or missing");
    }
    if (seg.segment().isReadOnly()) {
      throw refuse(op, "sval target is read-only; the kernel must write the value there");
    }
    long offset = sval.token;
    long size = seg.byteSize();
    if (offset < 0L || Long.compareUnsigned(offset, size) > 0 || size - offset < SVAL_BYTES) {
      throw refuse(op, "sval span " + Long.toUnsignedString(offset)
          + "+" + SVAL_BYTES + " over segment of " + size);
    }
    sval.refuseIfLiftedIntersect("PosixSemaphoreOps " + op, offset, SVAL_BYTES);
    leaseOut[0] = NativeOpLease.acquireSpan(sval, size - offset);
    return seg.segment().asSlice(offset, size - offset);
  }

  /** NUL-terminated copy of a STATIC name into {@code arena} (worker side). */
  @SuppressWarnings("restricted")
  private static MemorySegment staticNameSlice(Addr name, Arena arena) {
    if (!(name.owner instanceof byte[] payload)) {
      throw refuse("sem name", "STATIC name has a malformed owner");
    }
    int s = (int) name.token;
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

  private static void releaseQuietly(NativeOpLease lease) {
    if (lease != null) {
      lease.release();
    }
  }

  // ------------------------------------------------------------ jobs

  /** {@code sem_open(name, oflag[, mode, value])} job; always hands back a non-null Addr result. */
  static final class SemOpenJob implements SafeIoOps.NativeJob {
    private final MemorySegment nameSlice;
    private final Addr staticName;
    private final NativeOpLease lease;
    private final int oflag;
    private final int mode;
    private final int value;
    private volatile Addr result = Addr.nullAddr();

    SemOpenJob(MemorySegment nameSlice, Addr staticName, NativeOpLease lease,
        int oflag, int mode, int value) {
      this.nameSlice = nameSlice;
      this.staticName = staticName;
      this.lease = lease;
      this.oflag = oflag;
      this.mode = mode;
      this.value = value;
    }

    @Override
    public long run() {
      boolean creat = (oflag & PosixFdOps.oCreat()) != 0;
      Arena arena = null;
      try {
        MemorySegment name = nameSlice;
        if (name == null) {
          arena = Arena.ofConfined();
          name = staticNameSlice(staticName, arena);
        }
        MemorySegment res;
        if (creat) {
          MemorySegment n = name;
          res = runOpen("sem_open", () -> (MemorySegment) handleFor("sem_open_creat")
              .invokeExact(openState(), n, oflag, mode, value));
        } else {
          MemorySegment n = name;
          res = runOpen("sem_open", () -> (MemorySegment) handleFor("sem_open")
              .invokeExact(openState(), n, oflag));
        }
        if (res == null || res.address() == 0L || res.address() == -1L) {
          result = Addr.nullAddr();
          return -1L;
        }
        // Use an opaque identity token. POSIX sem_t* is neither a guest
        // buffer nor necessarily dereferenceable (Darwin uses an opaque id).
        NativeSegment owner = NativeSegment.readOnlyBytes(new byte[(int) HANDLE_LEASE_BYTES]);
        Addr handle = Addr.nativeAddr(owner, 0L);
        synchronized (LIVE) {
          LIVE.put(owner, new LiveHandle(res));
        }
        result = handle;
        return 0L;
      } finally {
        if (arena != null) {
          arena.close();
        }
      }
    }

    @Override
    public Addr resultAddr() {
      return result;
    }

    @Override
    public void release() {
      releaseQuietly(lease);
    }
  }

  private interface OpenCall {
    MemorySegment run() throws Throwable;
  }

  // Per-worker capture state for the pointer-returning sem_open downcall;
  // published on failure in runOpen before any suspension point.
  private static final ThreadLocal<MemorySegment> OPEN_STATE =
      ThreadLocal.withInitial(() -> Arena.ofAuto().allocate(CAPTURE_LAYOUT));

  private static MemorySegment openState() {
    return OPEN_STATE.get();
  }

  /** Runs sem_open; on NULL publishes the captured errno and answers null. */
  private static MemorySegment runOpen(String symbol, OpenCall call) {
    try {
      MemorySegment res = call.run();
      if (res == null || res.address() == 0L || res.address() == -1L) {
        int captured = openState().get(ValueLayout.JAVA_INT, 0L);
        DeviceErrno.set(captured != 0 ? captured : DeviceErrno.EINVAL);
        return null;
      }
      return res;
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      DeviceErrno.set(DeviceErrno.EINTR);
      return null;
    } catch (IllegalStateException e) {
      throw e;
    } catch (Throwable e) {
      throw new IllegalStateException(
          "REFUSED: PosixSemaphoreOps." + symbol + " downcall failed: " + e, e);
    }
  }

  /** {@code sem_unlink(name)} job. */
  static final class SemUnlinkJob implements SafeIoOps.NativeJob {
    private final MemorySegment nameSlice;
    private final Addr staticName;
    private final NativeOpLease lease;

    SemUnlinkJob(MemorySegment nameSlice, Addr staticName, NativeOpLease lease) {
      this.nameSlice = nameSlice;
      this.staticName = staticName;
      this.lease = lease;
    }

    @Override
    public long run() {
      Arena arena = null;
      try {
        MemorySegment name = nameSlice;
        if (name == null) {
          arena = Arena.ofConfined();
          name = staticNameSlice(staticName, arena);
        }
        MemorySegment n = name;
        return runInt("sem_unlink", state -> (int) handleFor("sem_unlink").invokeExact(state, n));
      } finally {
        if (arena != null) {
          arena.close();
        }
      }
    }

    @Override
    public void release() {
      releaseQuietly(lease);
    }
  }

  /** {@code sem_close(sem)} job; unregisters and closes the owner only on success. */
  static final class SemCloseJob implements SafeIoOps.NativeJob {
    private final NativeSegment owner;
    private final MemorySegment sem;
    private final NativeOpLease lease;

    SemCloseJob(NativeSegment owner, MemorySegment sem, NativeOpLease lease) {
      this.owner = owner;
      this.sem = sem;
      this.lease = lease;
    }

    @Override
    public long run() {
      synchronized (LIVE) {
        LiveHandle live = LIVE.get(owner);
        if (live == null || live.sem != sem) {
          throw refuse("sem_close", "handle already closed");
        }
        if (live.waits > 0) {
          // Fail closed, never block: the waiter keeps claiming under
          // this same lock between slices, so a close that waited
          // here would starve it (and the post that wakes it).
          throw refuse("sem_close", "handle has an active sem_wait");
        }
        int rc = runInt("sem_close", state -> (int) handleFor("sem_close").invokeExact(state, sem));
        if (rc == 0) {
          LIVE.remove(owner);
        }
        return rc;
      }
    }

    @Override
    public void release() {
      releaseQuietly(lease);
    }
  }

  /** {@code sem_trywait(sem)} / {@code sem_post(sem)} job. */
  static final class SemUnaryJob implements SafeIoOps.NativeJob {
    enum Op { TRYWAIT, POST }

    private final Op op;
    private final MemorySegment sem;
    private final NativeOpLease lease;

    SemUnaryJob(Op op, MemorySegment sem, NativeOpLease lease) {
      this.op = op;
      this.sem = sem;
      this.lease = lease;
    }

    @Override
    public long run() {
      String symbol = op == Op.TRYWAIT ? "sem_trywait" : "sem_post";
      // Preflight can race a queued close. Check liveness again while
      // excluding close for the duration of this nonblocking call.
      synchronized (LIVE) {
        LiveHandle live = LIVE.get(lease.buf().owner);
        if (live == null || live.sem != sem) {
          throw refuse(symbol, "handle already closed");
        }
        return runInt(symbol, state -> (int) handleFor(symbol).invokeExact(state, sem));
      }
    }

    @Override
    public void release() {
      releaseQuietly(lease);
    }
  }

  /** {@code sem_getvalue(sem, sval)} job. */
  static final class SemGetvalueJob implements SafeIoOps.NativeJob {
    private final MemorySegment sem;
    private final NativeOpLease semLease;
    private final MemorySegment sval;
    private final NativeOpLease svalLease;

    SemGetvalueJob(MemorySegment sem, NativeOpLease semLease,
        MemorySegment sval, NativeOpLease svalLease) {
      this.sem = sem;
      this.semLease = semLease;
      this.sval = sval;
      this.svalLease = svalLease;
    }

    @Override
    public long run() {
      synchronized (LIVE) {
        LiveHandle live = LIVE.get(semLease.buf().owner);
        if (live == null || live.sem != sem) {
          throw refuse("sem_getvalue", "handle already closed");
        }
        return runInt("sem_getvalue",
            state -> (int) handleFor("sem_getvalue").invokeExact(state, sem, sval));
      }
    }

    @Override
    public void release() {
      releaseQuietly(semLease);
      releaseQuietly(svalLease);
    }
  }

  // ------------------------------------------------------------ safe legs

  /**
   * Safe {@code sem_open(name, oflag, mode, value)} leg: queue only.
   * Returns {@link Abi#BLOCK} (parked; the opaque handle Addr, or
   * {@code Addr.nullAddr()} on NULL, is handed back even on -1), or
   * {@link Abi#FAULT} (loud structural refusal before any park).
   */
  public static int sem_openSafe(Fiber f, Addr name, long oflag, long mode, long value) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    if (oflag != (int) oflag) {
      return f.fault(refuse("sem_open", "oflag " + oflag + " outside the int32 lane").getMessage());
    }
    if (mode != (int) mode) {
      return f.fault(refuse("sem_open", "mode " + mode + " outside the int32 lane").getMessage());
    }
    if (value < 0L || value > 0xFFFF_FFFFL) {
      return f.fault(refuse("sem_open", "value " + value + " outside the unsigned int lane").getMessage());
    }
    NamePrep prep;
    try {
      prep = prepName(name, "sem_open");
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    SemOpenJob job = new SemOpenJob(prep.slice(), prep.staticName(), prep.lease(),
        (int) oflag, (int) mode, (int) value);
    return SafeIoOps.submitNative(f, job);
  }

  /**
   * Safe {@code sem_unlink(name)} leg: queue only. Returns
   * {@link Abi#BLOCK} (parked; int32 result in {@code w[0]} at owner
   * apply), or {@link Abi#FAULT} before any park.
   */
  public static int sem_unlinkSafe(Fiber f, Addr name) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NamePrep prep;
    try {
      prep = prepName(name, "sem_unlink");
    } catch (IllegalStateException e) {
      return f.fault(e.getMessage());
    }
    return SafeIoOps.submitNative(f, new SemUnlinkJob(prep.slice(), prep.staticName(), prep.lease()));
  }

  /**
   * Safe {@code sem_close(sem)} leg: queue only. The handle Addr must be
   * a live {@code sem_open} handle (see the class note); any other
   * address faults before submit.
   */
  public static int sem_closeSafe(Fiber f, Addr sem) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NativeOpLease lease = null;
    try {
      MemorySegment libc = liveHandle(sem, "sem_close");
      lease = leaseHandle(sem);
      return SafeIoOps.submitNative(f,
          new SemCloseJob((NativeSegment) sem.owner, libc, lease));
    } catch (IllegalStateException e) {
      releaseQuietly(lease);
      return f.fault(e.getMessage());
    }
  }

  /**
   * Safe {@code sem_trywait(sem)} leg: queue only, never blocks.
   * EAGAIN on an unavailable semaphore is the ordinary -1 + errno
   * channel, exactly like C.
   */
  public static int sem_trywaitSafe(Fiber f, Addr sem) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NativeOpLease lease = null;
    try {
      MemorySegment libc = liveHandle(sem, "sem_trywait");
      lease = leaseHandle(sem);
      return SafeIoOps.submitNative(f,
          new SemUnaryJob(SemUnaryJob.Op.TRYWAIT, libc, lease));
    } catch (IllegalStateException e) {
      releaseQuietly(lease);
      return f.fault(e.getMessage());
    }
  }

  /** Safe {@code sem_post(sem)} leg: queue only. Same handle contract as {@link #sem_trywaitSafe}. */
  public static int sem_postSafe(Fiber f, Addr sem) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NativeOpLease lease = null;
    try {
      MemorySegment libc = liveHandle(sem, "sem_post");
      lease = leaseHandle(sem);
      return SafeIoOps.submitNative(f,
          new SemUnaryJob(SemUnaryJob.Op.POST, libc, lease));
    } catch (IllegalStateException e) {
      releaseQuietly(lease);
      return f.fault(e.getMessage());
    }
  }

  /**
   * Safe {@code sem_getvalue(sem, sval)} leg: queue only. The kernel
   * writes the {@code int} value into the leased {@code sval} span.
   */
  public static int sem_getvalueSafe(Fiber f, Addr sem, Addr sval) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NativeOpLease semLease = null;
    NativeOpLease svalLease = null;
    try {
      MemorySegment libc = liveHandle(sem, "sem_getvalue");
      semLease = leaseHandle(sem);
      NativeOpLease[] out = new NativeOpLease[1];
      MemorySegment svalSlice = prepSval(sval, "sem_getvalue", out);
      svalLease = out[0];
      return SafeIoOps.submitNative(f, new SemGetvalueJob(libc, semLease, svalSlice, svalLease));
    } catch (IllegalStateException e) {
      releaseQuietly(semLease);
      releaseQuietly(svalLease);
      return f.fault(e.getMessage());
    }
  }

  /**
   * Safe (uninterruptible) blocking {@code sem_wait(sem)} leg: parks
   * on the {@link SemaphoreWaitOps} safe lane; result 0 or -1+errno
   * at owner apply. Same handle contract as {@link #sem_trywaitSafe};
   * the handle lease and the active-wait registration pass to the
   * lane at submit and are released exactly once there.
   */
  public static int sem_waitSafe(Fiber f, Addr sem) {
    return semWait(f, sem, false);
  }

  /**
   * Interruptible blocking {@code sem_wait(sem)} leg: parks on the
   * {@link SemaphoreWaitOps} interruptible lane. Cancellation before
   * the claim raises without touching the count; cancellation after
   * the claim hands the token back. Same handle contract as
   * {@link #sem_trywaitSafe}.
   */
  public static int sem_waitInterruptible(Fiber f, Addr sem) {
    return semWait(f, sem, true);
  }

  private static int semWait(Fiber f, Addr sem, boolean interruptible) {
    if (f == null) {
      throw new NullPointerException("PosixSemaphoreOps fiber");
    }
    NativeOpLease lease = null;
    boolean registered = false;
    try {
      MemorySegment libc = registerWaitHandle(sem, "sem_wait");
      registered = true;
      lease = leaseHandle(sem);
      // The lane owns the lease and the wait registration from entry:
      // every exit (settle, cancel, detach, drain, refusal, rethrown
      // park failure) releases each exactly once inside the lane.
      return SemaphoreWaitOps.submit(f, (NativeSegment) sem.owner, libc, lease, interruptible);
    } catch (IllegalStateException e) {
      if (!registered) {
        releaseQuietly(lease);
      } else if (lease == null) {
        // Registration succeeded but leaseHandle refused before the
        // lane took ownership: drop the registration here.
        releaseWaitHandle((NativeSegment) sem.owner);
      }
      return f.fault(e.getMessage());
    }
  }
}
