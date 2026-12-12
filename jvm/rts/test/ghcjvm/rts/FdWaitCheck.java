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
import java.util.Map;
import java.util.concurrent.locks.LockSupport;

/**
 * fd-wait service checks (Goal 0024 fd-wait row): real-pipe
 * readiness, park/wake, EOF, bad-fd raise (all masks), async
 * cancel, incarnation invalidation, capacity, detach, snapshot
 * and threadstatus arms, scheduler-owned pending, FAILED
 * owner fault consume (producer text, legacy fallback, stale), and
 * the production safe {@code nativeKeventSafe} wait leg (true
 * scheduler park, exact wait token, owner-side completion, malformed
 * and closed refusals with no leaked park or lease).
 *
 * <p>Requires native access ({@code --enable-native-access=
 * ALL-UNNAMED}): the service binds real {@code poll(2)}, and the
 * test builds real pipes via test-only FFM ({@code pipe}/
 * {@code read}/{@code write}/{@code close}/{@code fcntl}).
 * Every test leaves the process-global lane empty; pipe fds are
 * closed and recorded entries forgotten.
 */
public final class FdWaitCheck {
  private FdWaitCheck() {}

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
      throw new IllegalStateException("FdWaitCheck: no libc for test pipe calls");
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
      empty = FdWaitOps.LANE.waiters.isEmpty();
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
   * Lane-free park stand-in: FAILED owner-apply must fault the
   * fiber from the message alone, without touching the global
   * fd lane.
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

  private static void failedOwnerConsume() {
    Scheduler s = new Scheduler(1);
    try {
      // Producer text lands on the owner fiber after valid
      // state/token, before enqueue.
      Fiber f = parkable(s.newFiber(0));
      Object token = Fiber.park(f, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "fd", f, 1L));
      s.postToOwner(
          f, new MessageFdComplete(f, token, MessageFdComplete.Outcome.FAILED, "worker boom"));
      s.caps.get(0).drainInbox();
      check("failed.applies-text",
          "worker boom".equals(f.faultMessage()) && f.state == FiberState.READY,
          "fault=" + f.faultMessage() + " state=" + f.state);
      // runOne diverts a faulted fiber to DONE.
      s.runOne(s.caps.get(0), f);
      check("failed.diverts-done", f.state == FiberState.DONE, "state=" + f.state);
      // Legacy 3-arg shape faults loudly instead of proceeding silently.
      Fiber g = parkable(s.newFiber(0));
      Object tokenG = Fiber.park(g, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "fd", g, 2L));
      s.postToOwner(g, new MessageFdComplete(g, tokenG, MessageFdComplete.Outcome.FAILED));
      s.caps.get(0).drainInbox();
      check("failed.legacy-loud",
          g.faultMessage() != null && g.faultMessage().contains("legacy producer")
              && g.state == FiberState.READY,
          "fault=" + g.faultMessage() + " state=" + g.state);
      // Stale token still refuses: no fault lands.
      Fiber h = parkable(s.newFiber(0));
      Fiber.park(h, new NoLaneBlocker(),
          new WaitEdge(WaitEdge.Kind.FD_READ, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, "fd", h, 3L));
      s.postToOwner(
          h, new MessageFdComplete(h, new Object(), MessageFdComplete.Outcome.FAILED, "stale"));
      s.caps.get(0).drainInbox();
      check("failed.stale-refuses",
          h.faultMessage() == null && h.state == FiberState.BLOCKED,
          "fault=" + h.faultMessage() + " state=" + h.state);
      laneEmpty("failed.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  // ---- tests ------------------------------------------------------------

  private static void inlineFast() throws Throwable {
    Scheduler s = new Scheduler(1);
    try {
      // Cold binding queues off-capability (reviewed correction):
      // the first wait parks even for an always-ready fd, then the
      // worker observes READY. A later wait on the warm binding
      // inlines to CONTINUE without parking.
      Fiber f = parkable(s.newFiber(0));
      int w1 = FdWaitOps.waitWrite(f, 1L);
      if (w1 == Abi.BLOCK) {
        boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
        check("fast.cold-queues-then-ready", ready && f.raised == null,
            "state=" + f.state);
      } else {
        check("fast.cold-or-warm-continues", w1 == Abi.CONTINUE, "rc=" + w1);
      }
      Fiber g = parkable(s.newFiber(0));
      int w2 = FdWaitOps.waitWrite(g, 1L);
      check("fast.warm-stdout-continues", w2 == Abi.CONTINUE, "rc=" + w2);
      check("fast.no-park", g.state != FiberState.BLOCKED && g.blockedOn == null,
          "state=" + g.state);
      laneEmpty("fast.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void badFdSync() throws Throwable {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      int r = FdWaitOps.waitRead(f, 9999L);
      // BAD_FD surfaces as the synchronous awaitEvent raise on both
      // paths: warm raises inline, cold raises at owner apply.
      if (r == Abi.BLOCK) {
        boolean raised = drainUntil(s, () -> f.state == FiberState.READY);
        check("badfd.read-blocks-then-raises", raised, "state=" + f.state);
      } else {
        check("badfd.read-raises", r == Abi.RAISE, "rc=" + r);
      }
      check("badfd.payload", f.raised != null && f.raised.payload() == RtsExceptions.awaitEventBadFd()
          && HsException.USER.equals(f.raised.tag()), String.valueOf(f.raised));
      Fiber g = s.newFiber(0);
      int w = FdWaitOps.waitWrite(g, -5L);
      check("badfd.negative-raises", w == Abi.RAISE, "rc=" + w);
      String top = TopHandler.report("t", RtsExceptions.awaitEventBadFd());
      check("badfd.top-text",
          top.contains("awaitEvent: invalid argument (Bad file descriptor)"), top);
      laneEmpty("badfd.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void parkWakeRead() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, rd);
      check("park.read-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("park.token-direction",
          f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_READ,
          String.valueOf(f.waitToken));
      check("park.status-read", threadStatus(f) == ThreadOps.BLOCKED_ON_READ, "status");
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
      check("park.wakes-ready", ready && f.raised == null,
          "state=" + f.state + " raised=" + f.raised);
      boolean unlinked;
      synchronized (RtsLock.LOCK) {
        unlinked = !FdWaitOps.hasWaiter(FdWaitOps.LANE, f, (WaitEdge) f.waitToken)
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

  private static void eofRead() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      closeFd(wr);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, rd);
      check("eof.hup-continues", rc == Abi.CONTINUE, "rc=" + rc);
      check("eof.no-park", f.state != FiberState.BLOCKED, "state=" + f.state);
      long got = readFd(rd, 8);
      check("eof.consumes-nothing", got == 0L, "read=" + got);
      laneEmpty("eof.lane-empty");
    } finally {
      closeFd(rd);
      s.shutdown();
    }
  }

  private static void devNullRead() throws Throwable {
    int fd = openRead("/dev/null");
    Scheduler s = new Scheduler(1);
    try {
      // Darwin poll(2) reports /dev/null POLLNVAL; fstat says open:
      // READY, matching select(2) and the native oracle (EOF).
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, fd);
      check("devnull.continues", rc == Abi.CONTINUE, "rc=" + rc);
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
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitWrite(f, wr);
      check("full.write-blocks", rc == Abi.BLOCK, "rc=" + rc);
      check("full.status-write", threadStatus(f) == ThreadOps.BLOCKED_ON_WRITE, "status");
      check("full.token-direction",
          f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_WRITE,
          String.valueOf(f.waitToken));
      long drained = readFd(rd, 1024);
      check("full.oracle-drain", drained == 1024L, "read=" + drained);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("full.wakes-ready", ready && f.raised == null, "state=" + f.state);
      laneEmpty("full.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void lateBadFdAllMasks() throws Throwable {
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    String[] names = {"unmasked", "masked-interruptible", "masked-uninterruptible"};
    for (int i = 0; i < masks.length; i++) {
      int[] p = pipe();
      int rd = p[0];
      int wr = p[1];
      Scheduler s = new Scheduler(1);
      try {
        Fiber f = parkable(s.newFiber(0));
        f.mask = masks[i];
        // Record the fd so a close is a lifecycle event (mirror only;
        // the kernel fd stays open: invalidation must come from the
        // epoch, proving the table path rather than POLLNVAL).
        PosixFdTable.noteAlias(rd, rd);
        int rc = FdWaitOps.waitRead(f, rd);
        check("latebadfd." + names[i] + ".blocks", rc == Abi.BLOCK, "rc=" + rc);
        PosixFdTable.noteClosed(rd);
        boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
        check("latebadfd." + names[i] + ".wakes", ready, "state=" + f.state);
        check("latebadfd." + names[i] + ".raise-armed",
            f.raised != null && f.raised.payload() == RtsExceptions.awaitEventBadFd()
                && RaiseResume.isRaiseResume(f.next),
            "raised=" + f.raised);
        s.stepCapability(0);
        check("latebadfd." + names[i] + ".unwinds-sync",
            f.state == FiberState.DONE && f.faultMessage() != null
                && f.faultMessage().contains("uncaught"),
            "state=" + f.state + " fault=" + f.faultMessage());
        laneEmpty("latebadfd." + names[i] + ".lane-empty");
      } finally {
        PosixFdTable.forgetForTest(rd);
        PosixFdTable.forgetForTest(wr);
        closeFd(rd);
        closeFd(wr);
        s.shutdown();
      }
    }
  }

  private static void badFdPendingAsyncRace() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      PosixFdTable.noteAlias(rd, rd);
      int rc = FdWaitOps.waitRead(f, rd);
      check("race.blocks", rc == Abi.BLOCK, "rc=" + rc);
      // A throwTo lands while parked; the fd goes bad before the
      // owner applies either. The committed sync raise must win
      // the first dispatch (skipAsyncPoll once); the pending async
      // must NOT fault "overwrite committed raise".
      f.enqueueAsync(new AsyncReq(0L,
          new HsException(HsException.USER, RtsExceptions.stackOverflow()), "test-throwto", null));
      PosixFdTable.noteClosed(rd);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("race.wakes", ready, "state=" + f.state);
      check("race.skip-armed", f.skipAsyncPoll, "async poll not skipped");
      s.stepCapability(0);
      check("race.sync-wins",
          f.state == FiberState.DONE && f.faultMessage() != null
              && f.faultMessage().contains("uncaught")
              && !f.faultMessage().contains("overwrite"),
          "state=" + f.state + " fault=" + f.faultMessage());
      laneEmpty("race.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void asyncCancel() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, rd);
      check("cancel.blocks", rc == Abi.BLOCK, "rc=" + rc);
      CancelResult cr = f.clearBlockForAsync();
      check("cancel.removed", cr == CancelResult.REMOVED
          && f.state == FiberState.READY && f.blockedOn == null && f.waitToken == null,
          String.valueOf(cr) + " state=" + f.state);
      long wrote = writeFd(wr, new byte[] {9});
      check("cancel.oracle-write", wrote == 1L, "wrote=" + wrote);
      // Quiet window: a resurrection would post within ~2 slices.
      for (int i = 0; i < 400; i++) {
        s.caps.get(0).drainInbox();
        LockSupport.parkNanos(1_000_000L);
      }
      s.caps.get(0).drainInbox();
      check("cancel.no-resurrect", f.state == FiberState.READY && f.raised == null,
          "state=" + f.state);
      laneEmpty("cancel.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void settledCancelLost() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, rd);
      check("lost.blocks", rc == Abi.BLOCK, "rc=" + rc);
      long wrote = writeFd(wr, new byte[] {3});
      check("lost.oracle-write", wrote == 1L, "wrote=" + wrote);
      // Settle without owner apply: spin until the worker marks it.
      boolean settled = false;
      for (int i = 0; i < 3000 && !settled; i++) {
        synchronized (RtsLock.LOCK) {
          for (FdWaitOps.Waiter w : FdWaitOps.LANE.waiters) {
            if (w.fiber == f) {
              settled = w.settled;
            }
          }
        }
        if (!settled) {
          LockSupport.parkNanos(1_000_000L);
        }
      }
      check("lost.settles", settled, "worker never settled");
      CancelResult cr = f.clearBlockForAsync();
      check("lost.cancel-lost", cr == CancelResult.LOST && f.state == FiberState.BLOCKED,
          String.valueOf(cr) + " state=" + f.state);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("lost.wake-applies", ready && f.raised == null, "state=" + f.state);
      laneEmpty("lost.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void incarnationDup2() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    int[] q = pipe();
    int rd2 = q[0];
    int wr2 = q[1];
    Scheduler s = new Scheduler(1);
    try {
      PosixFdTable.noteAlias(rd, rd);
      Fiber f = parkable(s.newFiber(0));
      int rc = FdWaitOps.waitRead(f, rd);
      check("dup2.blocks", rc == Abi.BLOCK, "rc=" + rc);
      // dup2 semantics on the mirror: rd now aliases wr2's pipe
      // (still nonready): the stale wait must invalidate anyway.
      PosixFdTable.noteAlias(rd, wr2);
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("dup2.invalidates", ready && f.raised != null
          && f.raised.payload() == RtsExceptions.awaitEventBadFd(),
          "state=" + f.state + " raised=" + f.raised);
      laneEmpty("dup2.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      PosixFdTable.forgetForTest(rd2);
      PosixFdTable.forgetForTest(wr2);
      closeFd(rd);
      closeFd(wr);
      closeFd(rd2);
      closeFd(wr2);
      s.shutdown();
    }
  }

  private static void capacity() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      List<Fiber> fibers = new ArrayList<>();
      boolean allBlock = true;
      for (int i = 0; i < FdWaitOps.CAPACITY; i++) {
        Fiber f = parkable(s.newFiber(0));
        fibers.add(f);
        if (FdWaitOps.waitRead(f, rd) != Abi.BLOCK) {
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
      check("cap.broadcast-wakes", allReady, "stragglers remain");
      laneEmpty("cap.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
  }

  private static void detach() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s1 = new Scheduler(1);
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber f1 = parkable(s1.newFiber(0));
      Fiber f2 = parkable(s2.newFiber(0));
      int r1 = FdWaitOps.waitRead(f1, rd);
      int r2 = FdWaitOps.waitRead(f2, rd);
      check("detach.both-block", r1 == Abi.BLOCK && r2 == Abi.BLOCK, r1 + "/" + r2);
      s1.shutdown();
      boolean partial;
      synchronized (RtsLock.LOCK) {
        partial = FdWaitOps.LANE.waiters.size() == 1
            && FdWaitOps.LANE.waiters.getFirst().fiber == f2;
      }
      check("detach.drops-only-s1", partial, "lane not per-scheduler detached");
      long wrote = writeFd(wr, new byte[] {5});
      check("detach.oracle-write", wrote == 1L, "wrote=" + wrote);
      boolean ready = drainUntil(s2, () -> f2.state == FiberState.READY);
      check("detach.s2-served", ready, "state=" + f2.state);
      laneEmpty("detach.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s2.shutdown();
    }
  }

  private static void childPending() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    Scheduler other = new Scheduler(1);
    try {
      MVar done = new MVar(new ArrayList<>());
      Fiber root = parkable(s.newFiber(0));
      Fiber child = parkable(s.newFiber(0));
      int took = done.take(root);
      check("child.root-mvar-blocks", took == Abi.BLOCK, "rc=" + took);
      int waited = FdWaitOps.waitRead(child, rd);
      check("child.child-fd-blocks", waited == Abi.BLOCK, "rc=" + waited);
      check("child.pending-holds-root", Main.waitForeignRoot(s, root), "released early");
      check("child.excludes-unrelated",
          !Main.waitForeignRoot(other, s.newFiber(0)), "other scheduler held");
      long wrote = writeFd(wr, new byte[] {6});
      check("child.oracle-write", wrote == 1L, "wrote=" + wrote);
      boolean childReady = drainUntil(s, () -> child.state == FiberState.READY);
      check("child.wakes", childReady, "state=" + child.state);
      child.r[1] = "token-6";
      int put = done.put(child);
      check("child.handoff", put == Abi.CONTINUE, "rc=" + put);
      boolean rootReady = drainUntil(s, () -> root.state == FiberState.READY);
      check("child.root-completes", rootReady && "token-6".equals(root.r[0]),
          "state=" + root.state);
      check("child.releases", !Main.waitForeignRoot(s, root), "stuck pending");
      laneEmpty("child.lane-empty");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
      other.shutdown();
    }
  }

  private static void doneRootReleases() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      Fiber root = s.newFiber(0);
      Fiber child = parkable(s.newFiber(0));
      int waited = FdWaitOps.waitRead(child, rd);
      check("doneroot.child-blocks", waited == Abi.BLOCK, "rc=" + waited);
      synchronized (RtsLock.LOCK) {
        root.state = FiberState.DONE;
      }
      // No writer will ever come: a DONE root must still complete
      // (shutdown detaches the child) rather than wait forever.
      check("doneroot.releases", !Main.waitForeignRoot(s, root), "waits past completion");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
    boolean detached;
    synchronized (RtsLock.LOCK) {
      detached = FdWaitOps.LANE.waiters.isEmpty();
    }
    check("doneroot.shutdown-detaches", detached, "child waiter leaked");
  }

  /**
   * Force-settle one linked waiter without posting (mimics the
   * worker's settle-then-post window deterministically). Package
   * state only; no production hooks.
   */
  private static void forceSettle(Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (FdWaitOps.Waiter w : FdWaitOps.LANE.waiters) {
        if (w.fiber == f && !w.settled) {
          w.settled = true;
          w.outcome = MessageFdComplete.Outcome.READY;
          return;
        }
      }
    }
    throw new IllegalStateException("no unsettled waiter for fiber " + f.id);
  }

  private static void childPendingSettled() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    try {
      MVar done = new MVar(new ArrayList<>());
      Fiber root = parkable(s.newFiber(0));
      Fiber child = parkable(s.newFiber(0));
      int took = done.take(root);
      check("cpset.root-blocks", took == Abi.BLOCK, "rc=" + took);
      int waited = FdWaitOps.waitRead(child, rd);
      check("cpset.child-blocks", waited == Abi.BLOCK, "rc=" + waited);
      forceSettle(child);
      // Completion marked but not yet posted/applied: the idle
      // MVar-blocked root must still see scheduler-owned pending
      // (linkage counts, not settled-ness). Old !settled-only
      // detection releases here and Main would exit nonterminal.
      check("cpset.inflight-holds-root", Main.waitForeignRoot(s, root), "released early");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s.shutdown();
    }
    boolean detached;
    synchronized (RtsLock.LOCK) {
      detached = FdWaitOps.LANE.waiters.isEmpty();
    }
    check("cpset.shutdown-detaches-settled", detached, "settled record leaked");
  }

  private static void detachSettled() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s1 = new Scheduler(1);
    Scheduler s2 = new Scheduler(1);
    try {
      Fiber f1 = parkable(s1.newFiber(0));
      Fiber f2 = parkable(s2.newFiber(0));
      int r1 = FdWaitOps.waitRead(f1, rd);
      int r2 = FdWaitOps.waitRead(f2, rd);
      check("dset.both-block", r1 == Abi.BLOCK && r2 == Abi.BLOCK, r1 + "/" + r2);
      forceSettle(f1);
      forceSettle(f2);
      s1.shutdown();
      // Old detach dropped unsettled only: f1's settled record
      // leaked (its completion refuses DONE, nothing unlinks it).
      boolean partial;
      synchronized (RtsLock.LOCK) {
        partial = FdWaitOps.LANE.waiters.size() == 1
            && FdWaitOps.LANE.waiters.getFirst().fiber == f2;
      }
      check("dset.drops-settled-of-s1", partial, "settled record leaked or s2 harmed");
    } finally {
      closeFd(rd);
      closeFd(wr);
      s2.shutdown();
    }
    boolean empty;
    synchronized (RtsLock.LOCK) {
      empty = FdWaitOps.LANE.waiters.isEmpty();
    }
    check("dset.lane-empty", empty, "leftovers remain");
  }

  private static void snapshotNegative() throws Throwable {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.BLOCKED;
        f.blockedOn = FdWaitOps.LANE;
        f.waitToken = null;
      }
      boolean threw = false;
      try {
        parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        threw = String.valueOf(e.getMessage()).contains("unpaired fdwait park");
      }
      check("snapshot.unpaired-throws", threw, "no loud failure");
      synchronized (RtsLock.LOCK) {
        f.state = FiberState.DONE;
        f.blockedOn = null;
      }
      laneEmpty("snapshot.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  private static void keventRefuses(String name, Runnable action) {
    try {
      action.run();
      check(name, false, "unexpected success");
    } catch (IllegalStateException expected) {
      check(name, expected.getMessage().startsWith("REFUSED:"), expected.toString());
    }
  }

  private static void keventCounts() throws Throwable {
    if (!PosixOpenFlags.isDarwin(System.getProperty("os.name"))) {
      return;
    }
    int fd = FdWaitOps.nativeKqueue();
    check("kqueue open", fd >= 0, "fd=" + fd);
    if (fd < 0) {
      return;
    }
    try (NativeSegment buf = new NativeSegment(32);
         NativeSegment zero = new NativeSegment(16)) {
      Addr nil = Addr.nullAddr();
      Addr ev = buf.addr(0);
      Addr ts = zero.addr(0);
      // A zero timeout polls an empty queue. The former binding skipped
      // nevents, using the timeout pointer as that integer instead.
      int rc = FdWaitOps.nativeKevent(fd, nil, 0, ev, 1, ts);
      check("kevent empty poll", rc == 0, "rc=" + rc);
      keventRefuses("kevent missing count", () -> FdWaitOps.nativeKevent(fd, nil, 0, ev, ts));
      keventRefuses("kevent short output", () -> FdWaitOps.nativeKevent(fd, nil, 0, ev, 2, ts));
      keventRefuses("kevent short changes", () -> FdWaitOps.nativeKevent(fd, ev, 2, ev, 1, ts));
      keventRefuses("kevent short timeout", () -> FdWaitOps.nativeKevent(fd, nil, 0, ev, 1, zero.addr(1)));
      keventRefuses("kevent null output", () -> FdWaitOps.nativeKevent(fd, nil, 0, nil, 1, ts));
      keventRefuses("kevent raw address", () -> FdWaitOps.nativeKevent(fd, nil, 0, Addr.pure(1L), 1, ts));
    } finally {
      closeFd(fd);
    }
  }

  private static void safeLaneEmpty(String name) {
    boolean empty;
    synchronized (RtsLock.LOCK) {
      empty = SafeIoOps.LANE.requests.isEmpty();
    }
    check(name, empty, "global safe-io lane leaked requests");
  }

  /** Safe-kevent refusal shape (SafeIoCheck.faultCase mirror). */
  private static void keventSafeRefuses(String name, Fiber f, int rc, NativeSegment seg) {
    String msg = f.faultMessage();
    check(name + ".fault",
        rc == Abi.FAULT && msg != null && msg.startsWith("REFUSED:"),
        "rc=" + rc + " msg=" + msg);
    check(name + ".no-park",
        f.state != FiberState.BLOCKED && f.blockedOn == null && f.waitToken == null,
        "state=" + f.state + " token=" + f.waitToken);
    if (seg != null) {
      check(name + ".no-lease", NativeOpLease.leasedCount(seg) == 0, "leaked lease");
    }
  }

  /**
   * Production {@code nativeKeventSafe} leg through a true scheduler:
   * the wait parks on the safe-io lane under its exact {@link WaitEdge}
   * token (worker completion alone never wakes it), the owner apply
   * lands {@code w[0]} and releases park + lease, and malformed or
   * closed inputs fault before any park or lease. Darwin only: the
   * leg delegates to the direct kevent syscall inline elsewhere.
   */
  private static void keventSafe() throws Throwable {
    if (!PosixOpenFlags.isDarwin(System.getProperty("os.name"))) {
      return;
    }
    int kq = FdWaitOps.nativeKqueue();
    check("kevents.kqueue-open", kq >= 0, "fd=" + kq);
    if (kq < 0) {
      return;
    }
    Scheduler s = new Scheduler(1);
    NativeSegment ev = new NativeSegment(32);
    NativeSegment ts = new NativeSegment(16);
    NativeSegment evShort = new NativeSegment(16);
    NativeSegment tsShort = new NativeSegment(8);
    NativeSegment evRo = NativeSegment.readOnlyCString(new byte[32]);
    NativeSegment evLifted = new NativeSegment(32);
    try {
      Addr evAddr = ev.addr(0);
      Addr tsAddr = ts.addr(0);
      // (+) Zero-timeout poll of an empty kqueue (no changes registered,
      // zero timespec): parks, then the owner applies result 0.
      Fiber f = parkable(s.newFiber(0));
      f.w[0] = 999L;
      int rc = FdWaitOps.nativeKeventSafe(f, kq, Addr.nullAddr(), 0L, evAddr, 1L, tsAddr);
      check("kevents.blocks", rc == Abi.BLOCK, "rc=" + rc);
      Object token = f.waitToken;
      check("kevents.token-exact",
          token instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_READ && e.waiter == f
              && e.resource == SafeIoOps.LANE && f.blockedOn == SafeIoOps.LANE,
          "token=" + token + " blockedOn=" + f.blockedOn);
      check("kevents.status-read", threadStatus(f) == ThreadOps.BLOCKED_ON_READ, "status");
      boolean linked;
      synchronized (RtsLock.LOCK) {
        linked = token instanceof WaitEdge e2 && SafeIoOps.hasRequest(SafeIoOps.LANE, f, e2);
      }
      check("kevents.lane-linked", linked, "request not linked under the exact token");
      boolean ready = drainUntil(s, () -> f.state == FiberState.READY);
      check("kevents.owner-completes",
          ready && f.raised == null && f.faultMessage() == null, "state=" + f.state);
      check("kevents.owner-result",
          f.w[0] == 0L && f.waitToken == null && f.blockedOn == null, "w0=" + f.w[0]);
      check("kevents.no-lease",
          NativeOpLease.leasedCount(ev) == 0 && NativeOpLease.leasedCount(ts) == 0,
          "leaked lease");
      safeLaneEmpty("kevents.safe-lane-empty");
      laneEmpty("kevents.fd-lane-empty");
      // (+) nevents=0 cannot sleep: the inline direct leg answers 0.
      Fiber g = parkable(s.newFiber(0));
      g.w[0] = 999L;
      int rc0 = FdWaitOps.nativeKeventSafe(g, kq, Addr.nullAddr(), 0L, evAddr, 0L, tsAddr);
      check("kevents.zero-events",
          rc0 == Abi.CONTINUE && g.w[0] == 0L && g.state != FiberState.BLOCKED
              && g.waitToken == null,
          "rc=" + rc0 + " w0=" + g.w[0]);
      // (+) Closed kqueue fd: the worker downcall decides EBADF and the
      // owner lands -1 + errno, with no fault, park or lease left.
      int dead = FdWaitOps.nativeKqueue();
      closeFd(dead);
      Fiber df = parkable(s.newFiber(0));
      df.w[0] = 999L;
      FdWaitOps.nativeKeventSafe(df, dead, Addr.nullAddr(), 0L, evAddr, 1L, tsAddr);
      boolean dready = drainUntil(s, () -> df.state == FiberState.READY);
      check("kevents.closed-ebadf",
          dready && df.w[0] == -1L && df.deviceErrno == DeviceErrno.EBADF
              && df.faultMessage() == null && df.waitToken == null && df.blockedOn == null,
          "state=" + df.state + " w0=" + df.w[0] + " errno=" + df.deviceErrno);
      check("kevents.closed-no-lease", NativeOpLease.leasedCount(ev) == 0, "leaked lease");
      // (-) Malformed shapes fault REFUSED before any park or lease.
      evLifted.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(0L, new NativeSegment.StablePtrCell(
              new StableTable.StablePtr(1L, new Object(), null)))));
      NativeSegment dyingEv = new NativeSegment(32);
      Addr doomedEv = dyingEv.addr(0);
      dyingEv.close();
      NativeSegment dyingTs = new NativeSegment(16);
      Addr doomedTs = dyingTs.addr(0);
      dyingTs.close();
      Fiber c1 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.changes-nonempty", c1,
          FdWaitOps.nativeKeventSafe(c1, kq, evAddr, 0L, evAddr, 1L, tsAddr), ev);
      Fiber n1 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.nchanges-nonzero", n1,
          FdWaitOps.nativeKeventSafe(n1, kq, Addr.nullAddr(), 1L, evAddr, 1L, tsAddr), ev);
      Fiber n2 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-null", n2,
          FdWaitOps.nativeKeventSafe(n2, kq, Addr.nullAddr(), 0L, null, 1L, tsAddr), ev);
      Fiber n3 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-raw", n3,
          FdWaitOps.nativeKeventSafe(n3, kq, Addr.nullAddr(), 0L, Addr.pure(1L), 1L, tsAddr), ev);
      Fiber n4 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-short", n4,
          FdWaitOps.nativeKeventSafe(n4, kq, Addr.nullAddr(), 0L, evShort.addr(0), 1L, tsAddr),
          evShort);
      Fiber n5 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-readonly", n5,
          FdWaitOps.nativeKeventSafe(n5, kq, Addr.nullAddr(), 0L, evRo.addr(0), 1L, tsAddr), evRo);
      Fiber n6 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-lifted", n6,
          FdWaitOps.nativeKeventSafe(n6, kq, Addr.nullAddr(), 0L, evLifted.addr(0), 1L, tsAddr),
          evLifted);
      Fiber n7 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.events-closed", n7,
          FdWaitOps.nativeKeventSafe(n7, kq, Addr.nullAddr(), 0L, doomedEv, 1L, tsAddr), null);
      Fiber n8 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.timespec-raw", n8,
          FdWaitOps.nativeKeventSafe(n8, kq, Addr.nullAddr(), 0L, evAddr, 1L, Addr.pure(1L)), ev);
      Fiber n9 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.timespec-short", n9,
          FdWaitOps.nativeKeventSafe(n9, kq, Addr.nullAddr(), 0L, evAddr, 1L, tsShort.addr(0)),
          ev);
      Fiber n10 = parkable(s.newFiber(0));
      keventSafeRefuses("kevents.timespec-closed", n10,
          FdWaitOps.nativeKeventSafe(n10, kq, Addr.nullAddr(), 0L, evAddr, 1L, doomedTs), ev);
      // (-) Out-of-range lanes keep the inline direct-leg errno shape:
      // CONTINUE with w[0] = -1, never a park.
      Fiber hf = parkable(s.newFiber(0));
      hf.w[0] = 999L;
      int hrc = FdWaitOps.nativeKeventSafe(hf, 1L << 40, Addr.nullAddr(), 0L, evAddr, 1L, tsAddr);
      check("kevents.fd-huge-ebadf",
          hrc == Abi.CONTINUE && hf.w[0] == -1L && hf.state != FiberState.BLOCKED
              && hf.waitToken == null,
          "rc=" + hrc + " w0=" + hf.w[0]);
      Fiber nf = parkable(s.newFiber(0));
      nf.w[0] = 999L;
      int nrc = FdWaitOps.nativeKeventSafe(nf, kq, Addr.nullAddr(), 0L, evAddr,
          Long.MAX_VALUE, tsAddr);
      check("kevents.nevents-huge-ebadf",
          nrc == Abi.CONTINUE && nf.w[0] == -1L && nf.state != FiberState.BLOCKED
              && nf.waitToken == null,
          "rc=" + nrc + " w0=" + nf.w[0]);
      check("kevents.no-lease-final",
          NativeOpLease.leasedCount(ev) == 0 && NativeOpLease.leasedCount(ts) == 0
              && NativeOpLease.leasedCount(evShort) == 0
              && NativeOpLease.leasedCount(evLifted) == 0,
          "leaked lease");
      safeLaneEmpty("kevents.safe-lane-empty-final");
      laneEmpty("kevents.fd-lane-empty-final");
    } finally {
      ev.close();
      ts.close();
      evShort.close();
      tsShort.close();
      // evRo is an auto-arena snapshot and is never closed (SafeIoCheck).
      evLifted.close();
      closeFd(kq);
      s.shutdown();
    }
  }

  public static void main(String[] args) throws Throwable {
    bindTestCalls();
    keventCounts();
    keventSafe();
    inlineFast();
    badFdSync();
    parkWakeRead();
    eofRead();
    devNullRead();
    fullPipeWrite();
    lateBadFdAllMasks();
    badFdPendingAsyncRace();
    asyncCancel();
    settledCancelLost();
    incarnationDup2();
    capacity();
    detach();
    childPending();
    childPendingSettled();
    detachSettled();
    doneRootReleases();
    snapshotNegative();
    failedOwnerConsume();
    if (failed != 0) {
      System.out.println("fdwait-checks FAILED " + failed + "/" + total);
      System.exit(1);
    }
    System.out.println("fdwait-checks " + total);
  }
}
