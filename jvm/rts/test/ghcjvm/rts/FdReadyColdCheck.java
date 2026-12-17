// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.locks.LockSupport;

/**
 * fdReady-safe lane checks (Goal 0024 fdReady row): queued-cold and
 * warm-inline tri-state behavior of {@link FdWaitOps#fdReadySafe},
 * probe/EINTR contract, park/wake/timeout, deferred cancel, shared
 * capacity, tri-state owner delivery, and FAILED owner fault consume
 * (producer text, legacy fallback, stale refusal).
 *
 * <p>Frozen API under test: a cold binding queues off-capability (no
 * first bind on a capability); tri-state results travel {@link
 * MessageFdReadyComplete} while worker failure travels {@link
 * MessageFdComplete} with {@code failureText()} (the 3-arg overload
 * is retained for legacy producers); the scheduler consumes FAILED
 * text on the owner after state/token guards, before enqueue.
 *
 * <p>Requires native access ({@code --enable-native-access=
 * ALL-UNNAMED}): the service binds real {@code poll(2)}, and the
 * test builds real pipes via test-only FFM ({@code pipe}/
 * {@code read}/{@code write}/{@code close}/{@code fcntl}/{@code
 * open}). Every test leaves both process-global fd lanes empty;
 * pipe fds are closed after use.
 *
 * <p>Ordering: {@code coldWarm} runs first because it is the only
 * test that can observe the cold binding; every later {@code
 * FdWaitOps} touch may publish it. The queued path itself (park +
 * worker completion + owner tri apply) is covered deterministically
 * by the park/timeout/capacity tests regardless of binding state.
 *
 * <p>EINTR scope: a real signal-interrupted poll slice is not
 * injectable in-process (the worker is never interrupted by design;
 * no signal control exists in the sandbox), so no test fabricates
 * EINTR. Instead the checks pin every observable half of the
 * re-observation discipline: each deterministic probe maps to its
 * deciding outcome (INTR arises only from a real EINTR, and callers
 * park for re-observation rather than deciding), and a set interrupt
 * flag still yields normal inline answers with the flag and errno
 * untouched (this lane never surfaces EINTR, unlike {@link
 * DevicePoll}).
 */
public final class FdReadyColdCheck {
  private FdReadyColdCheck() {}

  private static int total = 0;
  private static int failed = 0;

  private static void check(String name, boolean cond, String detail) {
    total++;
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failed++;
      System.out.println("FAIL " + name + " :: " + detail);
    }
  }

  // ---- test-only FFM pipe plumbing -------------------------------------

  private static MethodHandle PIPE;
  private static MethodHandle READ;
  private static MethodHandle WRITE;
  private static MethodHandle CLOSE;
  private static MethodHandle FCNTL;
  private static MethodHandle OPEN;

  @SuppressWarnings("restricted")
  private static void bindTestCalls() throws Throwable {
    Linker linker = Linker.nativeLinker();
    SymbolLookup lookup = null;
    String won = null;
    // NixOS parity (PosixLibcLookup.candidates()): the frozen absolute
    // glibc rows do not exist on NixOS, where libc lives only under
    // /nix/store/.../lib/libc.so.6. The shared helper appends those
    // mapped paths on Linux; every candidate still passes explicitly to
    // libraryLookup — no defaultLookup, no loader search, ever.
    for (String candidate : PosixLibcLookup.candidates()) {
      try {
        lookup = SymbolLookup.libraryLookup(candidate, Arena.global());
        won = candidate;
        break;
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
    }
    if (lookup == null) {
      throw new IllegalStateException("FdReadyColdCheck: no libc for test pipe calls");
    }
    PIPE = linker.downcallHandle(lookup.findOrThrow("pipe"),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
    READ = linker.downcallHandle(lookup.findOrThrow("read"),
        FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_LONG));
    WRITE = linker.downcallHandle(lookup.findOrThrow("write"),
        FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_LONG));
    CLOSE = linker.downcallHandle(lookup.findOrThrow("close"),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    FCNTL = linker.downcallHandle(lookup.findOrThrow("fcntl"),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT,
            ValueLayout.JAVA_INT));
    OPEN = linker.downcallHandle(lookup.findOrThrow("open"),
        FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS, ValueLayout.JAVA_INT));
    System.out.println("info libc=" + won);
  }

  private static int[] pipe() throws Throwable {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment pair = arena.allocate(ValueLayout.JAVA_INT, 2L);
      int rc = (int) PIPE.invokeExact(pair);
      if (rc != 0) {
        throw new IllegalStateException("pipe() failed rc=" + rc);
      }
      return new int[] {pair.get(ValueLayout.JAVA_INT, 0), pair.get(ValueLayout.JAVA_INT, 4)};
    }
  }

  private static long writeFd(int fd, byte[] bytes) throws Throwable {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buf = arena.allocate(bytes.length);
      for (int i = 0; i < bytes.length; i++) {
        buf.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
      }
      return (long) WRITE.invokeExact(fd, buf, (long) bytes.length);
    }
  }

  private static long readFd(int fd, int n) throws Throwable {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buf = arena.allocate(n);
      return (long) READ.invokeExact(fd, buf, (long) n);
    }
  }

  private static void closeFd(int fd) throws Throwable {
    int rc = (int) CLOSE.invokeExact(fd);
    if (rc != 0) {
      throw new IllegalStateException("close(" + fd + ") rc=" + rc);
    }
  }

  private static int openRead(String path) throws Throwable {
    byte[] bytes = (path + "\0").getBytes(java.nio.charset.StandardCharsets.UTF_8);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buf = arena.allocate(bytes.length);
      for (int i = 0; i < bytes.length; i++) {
        buf.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
      }
      int fd = (int) OPEN.invokeExact(buf, 0);
      if (fd < 0) {
        throw new IllegalStateException("open(" + path + ") failed");
      }
      return fd;
    }
  }

  private static void nonblock(int fd) throws Throwable {
    String os = System.getProperty("os.name", "").toLowerCase();
    boolean darwin = os.contains("mac");
    int onblock = darwin ? 0x4 : 0x800;
    int flags = (int) FCNTL.invokeExact(fd, 3, 0);
    int rc = (int) FCNTL.invokeExact(fd, 4, flags | onblock);
    if (rc != 0) {
      throw new IllegalStateException("fcntl nonblock rc=" + rc);
    }
  }

  // ---- helpers ----------------------------------------------------------

  private static void laneEmpty(String name) {
    boolean empty;
    synchronized (RtsLock.LOCK) {
      empty = FdWaitOps.LANE.waiters.isEmpty() && FdWaitOps.READY_LANE.waiters.isEmpty();
    }
    check(name, empty, "global fd lane leaked waiters");
  }

  private interface FibState {
    boolean done();
  }

  /** Bounded owner drain until {@code done} (worker posts async). */
  private static boolean drainUntil(Scheduler s, FibState done) {
    for (int i = 0; i < 3000; i++) {
      s.caps.get(0).drainInbox();
      if (done.done()) {
        return true;
      }
      LockSupport.parkNanos(1_000_000L);
    }
    s.caps.get(0).drainInbox();
    return done.done();
  }

  private static RootSnapshot.ParkClass parkOf(RootSnapshot snap, Fiber f) {
    for (RootSnapshot.FiberRoots roots : snap.fibers()) {
      if (roots.fiberId == f.id) {
        return roots.park;
      }
    }
    return null;
  }

  private static int threadStatus(Fiber f) {
    return ThreadOps.status(ThreadId.forFiber(f))[0];
  }

  /** Mirror emission: the resume point precedes any parking wait call. */
  private static Fiber parkable(Fiber f) {
    f.next = ContinueResume.frame();
    return f;
  }

  /**
   * Lane-free park stand-in: owner-apply must deliver or fault the
   * fiber from the message alone, without touching the global fd
   * lanes.
   */
  private static final class NoLaneBlocker implements Blocker {
    @Override
    public Interruptibility interruptibility() {
      return Interruptibility.INTERRUPTIBLE;
    }

    @Override
    public void link(Fiber fiber, WaitEdge edge) {}

    @Override
    public CancelResult cancel(Fiber fiber, Object token) {
      return CancelResult.REMOVED;
    }
  }

  // ---- tests ------------------------------------------------------------

  private static void coldWarm() {
    Scheduler s = new Scheduler(1);
    try {
      // First touch in this JVM: a cold binding queues the
      // msecs-0 probe to the shared worker (no first bind on a
      // capability); an already-published binding answers inline.
      // Either is legal; the second call must inline warm.
      Fiber f = parkable(s.newFiber(0));
      int first = FdWaitOps.fdReadySafe(f, 1L, 1L, 0L);
      if (first == Abi.BLOCK) {
        boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
        check("cold.queues-then-tri", ready && f.raised == null && f.w[0] == 1L
            && f.deviceErrno == 0,
            "state=" + f.state + " w0=" + f.w[0]);
      } else {
        check("cold.or-warm-continues", first == Abi.CONTINUE && f.w[0] == 1L,
            "rc=" + first + " w0=" + f.w[0]);
      }
      DeviceErrno.set(DeviceErrno.EBADF);
      Fiber g = parkable(s.newFiber(0));
      int second = FdWaitOps.fdReadySafe(g, 1L, 1L, 0L);
      check("warm.stdout-continues", second == Abi.CONTINUE && g.w[0] == 1L,
          "rc=" + second + " w0=" + g.w[0]);
      check("warm.no-park", g.state != FiberState.BLOCKED && g.blockedOn == null,
          "state=" + g.state);
      check("warm.errno-preserved", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      laneEmpty("warm.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void badFdHuge() {
    Scheduler s = new Scheduler(1);
    try {
      // Unrepresentable fds fail closed before any binding consult:
      // binding-independent, inline, on both legs.
      long huge = (long) Integer.MAX_VALUE + 1L;
      DeviceErrno.set(DeviceErrno.EINVAL);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, huge, 0L, 0L);
      check("huge.safe-continues-minus-one", rc == Abi.CONTINUE && f.w[0] == -1L,
          "rc=" + rc + " w0=" + f.w[0]);
      check("huge.safe-errno-ebadf", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      check("huge.safe-no-park", f.state != FiberState.BLOCKED && f.blockedOn == null,
          "state=" + f.state);
      DeviceErrno.set(DeviceErrno.EINVAL);
      int unsafe = FdWaitOps.pollReady(huge, 0L, 0L);
      check("huge.unsafe-minus-one", unsafe == -1, "rc=" + unsafe);
      check("huge.unsafe-errno-ebadf", DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      // Negative fds ride poll(2) itself, which ignores them:
      // msecs 0 reports timeout on both legs, errno preserved.
      DeviceErrno.set(DeviceErrno.EINVAL);
      Fiber g = parkable(s.newFiber(0));
      int neg = FdWaitOps.fdReadySafe(g, -5L, 0L, 0L);
      check("negative.safe-continues-zero", neg == Abi.CONTINUE && g.w[0] == 0L,
          "rc=" + neg + " w0=" + g.w[0]);
      check("negative.safe-no-park", g.state != FiberState.BLOCKED, "state=" + g.state);
      int unsafeNeg = FdWaitOps.pollReady(-5L, 0L, 0L);
      check("negative.unsafe-zero", unsafeNeg == 0, "rc=" + unsafeNeg);
      check("negative.errno-preserved", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      laneEmpty("badfd.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void closedFdReadyOne() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    closeFd(rd);
    closeFd(wr);
    Scheduler s = new Scheduler(1);
    try {
      // C-identical POLLNVAL-in-revents: inputReady.c reports res>0
      // as ready without inspecting revents, so a closed fd answers
      // 1 here — while the wait lane raises BAD_FD for the same fd.
      DeviceErrno.set(DeviceErrno.EINVAL);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, rd, 0L, 0L);
      check("closed.ready-one", rc == Abi.CONTINUE && f.w[0] == 1L,
          "rc=" + rc + " w0=" + f.w[0]);
      check("closed.no-park", f.state != FiberState.BLOCKED && f.blockedOn == null,
          "state=" + f.state);
      check("closed.errno-preserved", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      Fiber g = parkable(s.newFiber(0));
      int raised = FdWaitOps.waitRead(g, rd);
      check("closed.wait-raises", raised == Abi.RAISE, "rc=" + raised);
      check("closed.wait-payload",
          g.raised != null && g.raised.payload() == RtsExceptions.awaitEventBadFd()
              && HsException.USER.equals(g.raised.tag()),
          String.valueOf(g.raised));
      laneEmpty("closed.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void eofReady() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      closeFd(wr);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, rd, 0L, 0L);
      check("eof.ready-one", rc == Abi.CONTINUE && f.w[0] == 1L,
          "rc=" + rc + " w0=" + f.w[0]);
      check("eof.no-park", f.state != FiberState.BLOCKED, "state=" + f.state);
      long got = readFd(rd, 8);
      check("eof.consumes-nothing", got == 0L, "read=" + got);
      laneEmpty("eof.lane-empty");
    } finally {
      closeFd(rd);
      s.shutdown();
    }
  }

  private static void devNullReady() throws Throwable {
    int fd = openRead("/dev/null");
    Scheduler s = new Scheduler(1);
    try {
      // Unpollable-node parity (w274/w300): Linux reports POLLIN
      // (data bit -> native ready 1); Darwin reports POLLNVAL-only,
      // which the tri-state lane disambiguates via select(2): an
      // open /dev/null is select-readable but carries no data, so
      // it answers 0 (hReady002 golden), while a closed fd is
      // select-EBADF and answers 1 (closed.ready-one above).
      boolean darwin = System.getProperty("os.name", "").toLowerCase().contains("mac");
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, fd, 0L, 0L);
      check("devnull.ready-one", rc == Abi.CONTINUE && f.w[0] == (darwin ? 0L : 1L),
          "rc=" + rc + " w0=" + f.w[0]);
      check("devnull.no-park", f.state != FiberState.BLOCKED, "state=" + f.state);
      long got = readFd(fd, 8);
      check("devnull.eof", got == 0L, "read=" + got);
      laneEmpty("devnull.lane-empty");
    } finally {
      closeFd(fd);
      s.shutdown();
    }
  }

  private static void fullPipeWrite() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      nonblock(wr);
      byte[] chunk = new byte[1024];
      int iters = 0;
      while (writeFd(wr, chunk) > 0L && iters++ < 4096) {
        // fill until EAGAIN
      }
      check("full.pipe-filled", iters < 4096, "iters=" + iters);
      DeviceErrno.set(DeviceErrno.EINVAL);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, wr, 1L, 0L);
      check("full.write-zero", rc == Abi.CONTINUE && f.w[0] == 0L,
          "rc=" + rc + " w0=" + f.w[0]);
      check("full.no-park", f.state != FiberState.BLOCKED && f.blockedOn == null,
          "state=" + f.state);
      check("full.errno-preserved", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      long drained = readFd(rd, 1024);
      check("full.oracle-drain", drained == 1024L, "read=" + drained);
      Fiber g = parkable(s.newFiber(0));
      int rc2 = FdWaitOps.fdReadySafe(g, wr, 1L, 0L);
      check("full.write-ready-after-drain", rc2 == Abi.CONTINUE && g.w[0] == 1L,
          "rc=" + rc2 + " w0=" + g.w[0]);
      laneEmpty("full.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void intrProbes() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    int[] q = pipe();
    int closed = q[0];
    closeFd(q[0]);
    closeFd(q[1]);
    try {
      // Probe contract absent signals: every deterministic fd maps
      // to its deciding outcome; INTR arises only from a real EINTR
      // and callers park for re-observation rather than deciding.
      check("intr.stdout-ready",
          FdWaitOps.pollSingle(1, true, 0, false) == FdWaitOps.Probe.READY, "not ready");
      check("intr.empty-wait",
          FdWaitOps.pollSingle(rd, false, 0, false) == FdWaitOps.Probe.WAIT, "decided");
      check("intr.empty-cLiteral-wait",
          FdWaitOps.pollSingle(rd, false, 0, true) == FdWaitOps.Probe.WAIT, "decided");
      check("intr.closed-badfd",
          FdWaitOps.pollSingle(closed, false, 0, false) == FdWaitOps.Probe.BAD_FD, "not bad");
      check("intr.closed-cLiteral-ready",
          FdWaitOps.pollSingle(closed, false, 0, true) == FdWaitOps.Probe.READY, "not ready");
      check("intr.select-empty-wait",
          FdWaitOps.selectFallback(rd, false) == FdWaitOps.Probe.WAIT, "decided");
      check("intr.select-closed-badfd",
          FdWaitOps.selectFallback(closed, false) == FdWaitOps.Probe.BAD_FD, "not bad");
      check("intr.select-huge-badfd",
          FdWaitOps.selectFallback(1024, false) == FdWaitOps.Probe.BAD_FD, "not bad");
    } finally {
      closeFd(rd);
      closeFd(wr);
    }
    laneEmpty("intr.lane-empty");
  }

  private static void intrFlag() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      // A set interrupt flag never surfaces as -1/EINTR through
      // this lane (contrast DevicePoll): EINTR retries internally
      // and the flag passes through untouched.
      DeviceErrno.set(0);
      Thread.currentThread().interrupt();
      try {
        Fiber f = parkable(s.newFiber(0));
        int rc = FdWaitOps.fdReadySafe(f, 1L, 1L, 0L);
        boolean flagAfterWrite = Thread.currentThread().isInterrupted();
        Fiber g = parkable(s.newFiber(0));
        int rc2 = FdWaitOps.fdReadySafe(g, rd, 0L, 0L);
        boolean flagAfterRead = Thread.currentThread().isInterrupted();
        int errno = DeviceErrno.get();
        check("intrflag.normal-answers", rc == Abi.CONTINUE && f.w[0] == 1L
            && rc2 == Abi.CONTINUE && g.w[0] == 0L, "rc=" + rc + "/" + rc2);
        check("intrflag.passes-through", flagAfterWrite && flagAfterRead,
            "write=" + flagAfterWrite + " read=" + flagAfterRead);
        check("intrflag.errno-preserved", errno == 0, "errno=" + errno);
      } finally {
        // Test-only cleanup: consume the flag this check set, so the
        // JVM flag state is pristine for any later check.
        Thread.interrupted();
      }
      check("intrflag.cleanup-restores-clear",
          !Thread.currentThread().isInterrupted(), "flag set");
      laneEmpty("intrflag.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void parkWake() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      f.deviceErrno = 66;
      int rc = FdWaitOps.fdReadySafe(f, rd, 0L, 2000L);
      check("park.read-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("park.token-direction",
          f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_READ,
          String.valueOf(f.waitToken));
      check("park.status-read", threadStatus(f) == ThreadOps.BLOCKED_ON_READ, "status");
      check("park.ready-lane", f.blockedOn == FdWaitOps.READY_LANE,
          String.valueOf(f.blockedOn));
      RootSnapshot.ParkClass pc = null;
      String detail = "";
      try {
        pc = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        detail = String.valueOf(e.getMessage());
      }
      check("park.snapshot-live", pc == RootSnapshot.ParkClass.ALWAYS_LIVE, detail);
      long wrote = writeFd(wr, new byte[] {7});
      check("park.oracle-write", wrote == 1L, "wrote=" + wrote);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("park.wakes-tri-one", ready && f.raised == null && f.w[0] == 1L,
          "state=" + f.state + " w0=" + f.w[0]);
      check("park.errno-untouched", f.deviceErrno == 66, "errno=" + f.deviceErrno);
      boolean unlinked;
      synchronized (RtsLock.LOCK) {
        unlinked = !FdWaitOps.hasWaiter(FdWaitOps.READY_LANE, f, (WaitEdge) f.waitToken)
            && f.waitToken == null && f.blockedOn == null;
      }
      check("park.owner-unlinks", unlinked, "waiter leaked");
      laneEmpty("park.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void timeoutPark() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      // Fixture arm-12 shape at RTS level: a bounded parked wait
      // with no writer expires to 0, errno untouched (C discipline).
      Fiber f = parkable(s.newFiber(0));
      f.deviceErrno = 67;
      DeviceErrno.set(DeviceErrno.EINVAL);
      int rc = FdWaitOps.fdReadySafe(f, rd, 0L, 25L);
      check("timeout.blocks", rc == Abi.BLOCK, "rc=" + rc);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("timeout.expires-zero", ready && f.raised == null && f.w[0] == 0L,
          "state=" + f.state + " w0=" + f.w[0]);
      check("timeout.fiber-errno-untouched", f.deviceErrno == 67, "errno=" + f.deviceErrno);
      check("timeout.host-errno-untouched", DeviceErrno.get() == DeviceErrno.EINVAL,
          "errno=" + DeviceErrno.get());
      laneEmpty("timeout.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void deferredCancel() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      // Plain safe FFI defers async cancel until call return
      // (Strerror precedent): the ready lane never unlinks live.
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.fdReadySafe(f, rd, 0L, 5000L);
      check("defer.blocks", rc == Abi.BLOCK, "rc=" + rc);
      CancelResult cr;
      boolean linked;
      synchronized (RtsLock.LOCK) {
        cr = FdWaitOps.READY_LANE.cancel(f, f.waitToken);
        linked = FdWaitOps.hasWaiter(FdWaitOps.READY_LANE, f, (WaitEdge) f.waitToken);
      }
      check("defer.not-interruptible", cr == CancelResult.NOT_INTERRUPTIBLE
          && linked && f.state == FiberState.BLOCKED, "cr=" + cr);
      long wrote = writeFd(wr, new byte[] {8});
      check("defer.oracle-write", wrote == 1L, "wrote=" + wrote);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("defer.wakes-tri-one", ready && f.w[0] == 1L,
          "state=" + f.state + " w0=" + f.w[0]);
      laneEmpty("defer.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void capacityShared() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      // One shared worker, one shared capacity: 64 ready-lane
      // parks fill it, and a wait-lane 65th faults too.
      List<Fiber> fibers = new ArrayList<>();
      boolean allBlock = true;
      for (int i = 0; i < FdWaitOps.CAPACITY; i++) {
        Fiber f = parkable(s.newFiber(0));
        fibers.add(f);
        if (FdWaitOps.fdReadySafe(f, rd, 0L, 5000L) != Abi.BLOCK) {
          allBlock = false;
        }
      }
      check("cap.sixty-four-park", allBlock, "a fast-path fired");
      Fiber extra = s.newFiber(0);
      int rc = FdWaitOps.waitRead(extra, rd);
      check("cap.sixty-fifth-faults", rc == Abi.FAULT && extra.faultMessage() != null
          && extra.faultMessage().contains("capacity"), "rc=" + rc);
      long wrote = writeFd(wr, new byte[] {1});
      check("cap.oracle-write", wrote == 1L, "wrote=" + wrote);
      boolean allReady = drainUntil(s, () -> {
        for (Fiber f : fibers) {
          if (f.state != FiberState.READY) {
            return false;
          }
        }
        return true;
      });
      boolean allOne = true;
      for (Fiber f : fibers) {
        if (f.w[0] != 1L || f.raised != null) {
          allOne = false;
        }
      }
      check("cap.broadcast-wakes-tri-one", allReady && allOne, "stragglers remain");
      laneEmpty("cap.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void triOwnerApply() {
    Scheduler s = new Scheduler(1);
    try {
      // Tri-state owner delivery needs no lane: the message alone
      // drives w[0] (+ device errno on -1 only).
      Fiber ready = parkable(s.newFiber(0));
      ready.deviceErrno = 71;
      Object readyToken = Fiber.park(ready, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fdready", ready, 11L));
      s.postToOwner(ready, new MessageFdReadyComplete(ready, readyToken, 1, 0));
      s.caps.get(0).drainInbox();
      check("tri.ready-delivers-one",
          ready.state == FiberState.READY && ready.w[0] == 1L && ready.deviceErrno == 71,
          "state=" + ready.state + " w0=" + ready.w[0]);

      Fiber timeout = parkable(s.newFiber(0));
      timeout.deviceErrno = 72;
      Object timeoutToken = Fiber.park(timeout, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fdready", timeout, 12L));
      s.postToOwner(timeout, new MessageFdReadyComplete(timeout, timeoutToken, 0, 0));
      s.caps.get(0).drainInbox();
      check("tri.timeout-delivers-zero",
          timeout.state == FiberState.READY && timeout.w[0] == 0L && timeout.deviceErrno == 72,
          "state=" + timeout.state + " w0=" + timeout.w[0]);

      Fiber failed = parkable(s.newFiber(0));
      Object failedToken = Fiber.park(failed, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fdready", failed, 13L));
      s.postToOwner(
          failed, new MessageFdReadyComplete(failed, failedToken, -1, DeviceErrno.EBADF));
      s.caps.get(0).drainInbox();
      check("tri.failure-delivers-errno",
          failed.state == FiberState.READY && failed.w[0] == -1L
              && failed.deviceErrno == DeviceErrno.EBADF,
          "state=" + failed.state + " w0=" + failed.w[0]);

      // Stale token refuses: no delivery lands.
      Fiber stale = parkable(s.newFiber(0));
      stale.w[0] = 555L;
      Fiber.park(stale, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fdready", stale, 14L));
      s.postToOwner(stale, new MessageFdReadyComplete(stale, new Object(), 1, 0));
      s.caps.get(0).drainInbox();
      check("tri.stale-refuses",
          stale.state == FiberState.BLOCKED && stale.w[0] == 555L,
          "state=" + stale.state + " w0=" + stale.w[0]);

      // DONE refuses without effect.
      Fiber done = parkable(s.newFiber(0));
      Object doneToken = Fiber.park(done, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fdready", done, 15L));
      synchronized (RtsLock.LOCK) {
        done.state = FiberState.DONE;
      }
      done.w[0] = 777L;
      s.postToOwner(done, new MessageFdReadyComplete(done, doneToken, 1, 0));
      s.caps.get(0).drainInbox();
      check("tri.done-refuses",
          done.state == FiberState.DONE && done.w[0] == 777L, "w0=" + done.w[0]);
      laneEmpty("tri.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void failedOwnerConsume() {
    Scheduler s = new Scheduler(1);
    try {
      // On worker death the shared service posts FAILED with
      // producer text to both lanes' waiters; the owner faults the
      // fiber from the message alone, after state/token guards,
      // before enqueue (runOne diverts to DONE).
      Fiber f = parkable(s.newFiber(0));
      Object token = Fiber.park(f, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fd", f, 1L));
      s.postToOwner(
          f, new MessageFdComplete(f, token, MessageFdComplete.Outcome.FAILED, "worker boom"));
      s.caps.get(0).drainInbox();
      check("failed.applies-text",
          "worker boom".equals(f.faultMessage()) && f.state == FiberState.READY,
          "fault=" + f.faultMessage() + " state=" + f.state);
      s.runOne(s.caps.get(0), f);
      check("failed.diverts-done", f.state == FiberState.DONE, "state=" + f.state);

      // Legacy 3-arg shape faults loudly instead of proceeding silently.
      Fiber g = parkable(s.newFiber(0));
      Object tokenG = Fiber.park(g, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fd", g, 2L));
      s.postToOwner(g, new MessageFdComplete(g, tokenG, MessageFdComplete.Outcome.FAILED));
      s.caps.get(0).drainInbox();
      check("failed.legacy-loud",
          g.faultMessage() != null && g.faultMessage().contains("legacy producer")
              && g.state == FiberState.READY,
          "fault=" + g.faultMessage() + " state=" + g.state);

      // Stale token still refuses: no fault lands.
      Fiber h = parkable(s.newFiber(0));
      Fiber.park(h, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fd", h, 3L));
      s.postToOwner(
          h, new MessageFdComplete(h, new Object(), MessageFdComplete.Outcome.FAILED, "stale"));
      s.caps.get(0).drainInbox();
      check("failed.stale-refuses",
          h.faultMessage() == null && h.state == FiberState.BLOCKED,
          "fault=" + h.faultMessage() + " state=" + h.state);

      // Shutdown drain posts CLOSED: an async RESOURCE_CLOSED raise
      // is queued (NioWait close shape), never a fault.
      Fiber c = parkable(s.newFiber(0));
      Object tokenC = Fiber.park(c, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fd", c, 4L));
      s.postToOwner(c, new MessageFdComplete(c, tokenC, MessageFdComplete.Outcome.CLOSED));
      s.caps.get(0).drainInbox();
      List<AsyncReq> pending = c.pendingAsyncSnapshot();
      check("failed.closed-queues-async",
          c.state == FiberState.READY && c.faultMessage() == null && c.raised == null
              && pending.size() == 1
              && HsException.RESOURCE_CLOSED.equals(pending.get(0).exception.tag()),
          "state=" + c.state);

      // DONE refuses without effect.
      Fiber d = parkable(s.newFiber(0));
      Object tokenD = Fiber.park(d, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
              "fd", d, 5L));
      synchronized (RtsLock.LOCK) {
        d.state = FiberState.DONE;
      }
      s.postToOwner(
          d, new MessageFdComplete(d, tokenD, MessageFdComplete.Outcome.FAILED, "late"));
      s.caps.get(0).drainInbox();
      check("failed.done-refuses",
          d.state == FiberState.DONE && d.faultMessage() == null, "fault=" + d.faultMessage());

      // Non-BLOCKED no-ops without effect.
      Fiber n = parkable(s.newFiber(0));
      Object tokenN = new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
          "fd", n, 6L);
      s.postToOwner(
          n, new MessageFdComplete(n, tokenN, MessageFdComplete.Outcome.FAILED, "early"));
      s.caps.get(0).drainInbox();
      check("failed.running-noops",
          n.state == FiberState.RUNNING && n.faultMessage() == null,
          "state=" + n.state);
      laneEmpty("failed.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void snapshotNegativeReady() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.BLOCKED;
        f.blockedOn = FdWaitOps.READY_LANE;
        f.waitToken = null;
      }
      boolean threw = false;
      try {
        parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        threw = String.valueOf(e.getMessage()).contains("unpaired fdwait park");
      }
      check("snapshot.ready-unpaired-throws", threw, "no loud failure");
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        f.blockedOn = null;
      }
      laneEmpty("snapshot.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  public static void main(String[] args) throws Throwable {
    bindTestCalls();
    // coldWarm first: the only test that can observe the cold
    // binding (see the class note); everything after may be warm.
    coldWarm();
    badFdHuge();
    closedFdReadyOne();
    eofReady();
    devNullReady();
    fullPipeWrite();
    intrProbes();
    intrFlag();
    parkWake();
    timeoutPark();
    deferredCancel();
    capacityShared();
    triOwnerApply();
    failedOwnerConsume();
    snapshotNegativeReady();
    if (failed != 0) {
      System.out.println("fdready-cold-checks FAILED " + failed + "/" + total);
      System.exit(1);
    }
    System.out.println("fdready-cold-checks " + total);
  }
}
