// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SymbolLookup;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.LockSupport;

/**
 * Safe native I/O checks (Goal 0024 safe-io row): lease registry vs close-hook
 * protocol, structural FAULT shapes, records-dead errno channel, always-queue
 * discipline, worker-downcall errno truth, capacity, 4-worker starvation, and
 * pool-death loudness.
 *
 * <p>Requires native access ({@code --enable-native-access=ALL-UNNAMED}): the
 * workers bind real {@code read(2)}/{@code write(2)}, and the test builds real
 * pipes via test-only FFM ({@code pipe}/{@code read}/{@code write}/{@code
 * close}/{@code open}). Every test leaves the process-global lane empty
 * (explicit {@code detach}; the shutdown wiring is integrator-owned); pipe fds
 * are closed and recorded entries forgotten.
 *
 * <p>Completions are observed in the scheduler inbox directly, never drained:
 * owner-apply is integrator-owned and this slice must not depend on it. Fibers
 * therefore stay BLOCKED after their completion posts; that is expected.
 *
 * <p>The death test runs LAST: the pool is process-global and death is
 * permanent for the JVM.
 */
public final class SafeIoCheck {
  private SafeIoCheck() {}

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

  // ---- test-only FFM pipe plumbing ---------------------------------------

  private static MethodHandle PIPE;
  private static MethodHandle READ;
  private static MethodHandle WRITE;
  private static MethodHandle CLOSE;
  private static MethodHandle OPEN;

  @SuppressWarnings("restricted")
  private static void bindTestCalls() throws Throwable {
    Linker linker = Linker.nativeLinker();
    SymbolLookup lookup = null;
    String won = null;
    for (String[] row : StrerrorOps.LIBRARY_SYMBOL_PAIRS) {
      try {
        lookup = SymbolLookup.libraryLookup(row[0], Arena.global());
        won = row[0];
        break;
      } catch (IllegalArgumentException | UnsatisfiedLinkError | SecurityException e) {
        continue;
      }
    }
    if (lookup == null) {
      throw new IllegalStateException("SafeIoCheck: no libc for test pipe calls");
    }
    PIPE = linker.downcallHandle(
        lookup.findOrThrow("pipe"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.ADDRESS));
    READ = linker.downcallHandle(lookup.findOrThrow("read"),
        FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_LONG));
    WRITE = linker.downcallHandle(lookup.findOrThrow("write"),
        FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_INT, ValueLayout.ADDRESS,
            ValueLayout.JAVA_LONG));
    CLOSE = linker.downcallHandle(
        lookup.findOrThrow("close"), FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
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

  private static byte[] readBytes(int fd, int n) throws Throwable {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment buf = arena.allocate(n);
      long got = (long) READ.invokeExact(fd, buf, (long) n);
      if (got != n) {
        throw new IllegalStateException("short test read " + got + "/" + n);
      }
      byte[] out = new byte[n];
      for (int i = 0; i < n; i++) {
        out[i] = buf.get(ValueLayout.JAVA_BYTE, i);
      }
      return out;
    }
  }

  private static void closeFd(int fd) throws Throwable {
    int rc = (int) CLOSE.invokeExact(fd);
    if (rc != 0) {
      throw new IllegalStateException("close(" + fd + ") rc=" + rc);
    }
  }

  private static int openRead(String path) throws Throwable {
    byte[] bytes = (path + "\0").getBytes(StandardCharsets.UTF_8);
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment name = arena.allocate(bytes.length);
      for (int i = 0; i < bytes.length; i++) {
        name.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
      }
      int fd = (int) OPEN.invokeExact(name, 0);
      if (fd < 0) {
        throw new IllegalStateException("open(" + path + ") failed");
      }
      return fd;
    }
  }

  // ---- helpers ------------------------------------------------------------

  /** Mirror emission: the resume point precedes any parking call. */
  private static Fiber parkable(Fiber f) {
    f.next = ContinueResume.frame();
    return f;
  }

  private static int laneSize() {
    synchronized (RtsLock.LOCK) {
      return SafeIoOps.LANE.requests.size();
    }
  }

  private static void laneEmpty(String name) {
    check(name, laneSize() == 0, "lane=" + laneSize());
  }

  private static int inboxSize(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      return s.caps.get(0).inbox.size();
    }
  }

  private static MessageSafeIoComplete findMsg(Scheduler s, Fiber f) {
    synchronized (RtsLock.LOCK) {
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageSafeIoComplete c && c.target() == f) {
          return c;
        }
      }
      return null;
    }
  }

  private static ArrayList<MessageSafeIoComplete> inboxAll(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      ArrayList<MessageSafeIoComplete> out = new ArrayList<>();
      for (Message m : s.caps.get(0).inbox) {
        if (m instanceof MessageSafeIoComplete c) {
          out.add(c);
        }
      }
      return out;
    }
  }

  private interface Done {
    boolean done();
  }

  /** Bounded wait for an async worker post. */
  private static boolean waitFor(Done d, long timeoutMs) {
    long deadline = System.nanoTime() + timeoutMs * 1_000_000L;
    for (;;) {
      if (d.done()) {
        return true;
      }
      if (System.nanoTime() - deadline >= 0L) {
        return d.done();
      }
      LockSupport.parkNanos(5_000_000L);
    }
  }

  private static byte[] segBytes(NativeSegment seg, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static void segFill(NativeSegment seg, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
  }

  private static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  // ---- lease registry -----------------------------------------------------

  private static void leaseBasics() {
    NativeSegment seg = new NativeSegment(16);
    try {
      Addr buf = seg.addr(0);
      check("lease.zero-fresh", NativeOpLease.leasedCount(seg) == 0, "counted fresh");
      NativeOpLease l1 = NativeOpLease.acquire(1L, buf, 8L);
      check("lease.one", NativeOpLease.leasedCount(seg) == 1, "after first acquire");
      check("lease.shape", l1.fd() == 1L && l1.buf() == buf && l1.count() == 8L, "accessors");
      NativeOpLease l2 = NativeOpLease.acquire(1L, buf, 8L);
      check("lease.two", NativeOpLease.leasedCount(seg) == 2, "after second acquire");
      l1.release();
      check("lease.idempotent-first", NativeOpLease.leasedCount(seg) == 1, "after one release");
      l1.release();
      check("lease.idempotent-repeat", NativeOpLease.leasedCount(seg) == 1, "repeat release moved");
      l2.release();
      check("lease.unregistered", NativeOpLease.leasedCount(seg) == 0, "after full release");
      // Re-acquire after full unregister proves the entry was dropped, not stuck.
      NativeOpLease l3 = NativeOpLease.acquire(1L, buf, 8L);
      check("lease.reacquire", NativeOpLease.leasedCount(seg) == 1, "after re-acquire");
      l3.release();
      check("lease.released-again", NativeOpLease.leasedCount(seg) == 0, "after re-release");
    } finally {
      seg.close();
    }
    check("lease.close-clean", true, "no-throw marker");
  }

  /**
   * The acquire path takes the segment monitor: an acquire racing a held
   * monitor blocks (one side of the frozen protocol, observed live).
   */
  private static void leaseMonitor() throws Throwable {
    NativeSegment seg = new NativeSegment(16);
    try {
      Addr buf = seg.addr(0);
      AtomicBoolean done = new AtomicBoolean(false);
      AtomicReference<Object> outcome = new AtomicReference<>();
      Thread t;
      synchronized (seg) {
        t = new Thread(() -> {
          try {
            outcome.set(NativeOpLease.acquire(1L, buf, 8L));
          } catch (Throwable th) {
            outcome.set(th);
          } finally {
            done.set(true);
          }
        });
        t.setDaemon(true);
        t.start();
        LockSupport.parkNanos(200_000_000L);
        check("lease.monitor-blocks", !done.get(), "acquire slipped a held monitor");
      }
      t.join(5000L);
      check("lease.monitor-proceeds", done.get() && outcome.get() instanceof NativeOpLease,
          String.valueOf(outcome.get()));
      if (outcome.get() instanceof NativeOpLease l) {
        l.release();
      }
      check("lease.monitor-released", NativeOpLease.leasedCount(seg) == 0, "leaked");
    } finally {
      seg.close();
    }
  }

  /**
   * The close-hook protocol, both sides under the segment monitor: the hook
   * consults {@code leasedCount} under the monitor (simulated here; the real
   * hook is integrator-owned). A leaked lease blocks close loudly.
   */
  private static void closeHookProtocol() {
    NativeSegment seg = new NativeSegment(32);
    Addr buf = seg.addr(0);
    NativeOpLease leaked = NativeOpLease.acquire(1L, buf, 8L);
    boolean hookRefused;
    synchronized (seg) {
      hookRefused = NativeOpLease.leasedCount(seg) > 0;
    }
    check("hook.leaked-blocks", hookRefused, "close would slip a live lease");
    leaked.release();
    boolean hookProceeds;
    synchronized (seg) {
      hookProceeds = NativeOpLease.leasedCount(seg) == 0;
    }
    check("hook.proceeds-after-release", hookProceeds, "count stuck");
    seg.close();
    boolean refused = false;
    String detail = "no throw";
    try {
      NativeOpLease.acquire(1L, buf, 8L);
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().startsWith("REFUSED:");
      detail = String.valueOf(e.getMessage());
    }
    check("hook.closed-refuses", refused, detail);
  }

  // ---- message shapes -----------------------------------------------------

  private static void messageShapes() {
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = parkable(s.newFiber(0));
      Object token = new Object();
      boolean nullTarget = false;
      try {
        new MessageSafeIoComplete(null, token, 0L, 0, null);
      } catch (NullPointerException e) {
        nullTarget = true;
      }
      check("msg.null-target-npe", nullTarget, "accepted null target");
      boolean nullToken = false;
      try {
        new MessageSafeIoComplete(f, null, 0L, 0, null);
      } catch (NullPointerException e) {
        nullToken = true;
      }
      check("msg.null-token-npe", nullToken, "accepted null token");
      // Null failure text is the downcall-outcome kind; non-null is internal
      // failure. Both construct; the owner distinguishes (integrator-owned).
      MessageSafeIoComplete downcall = new MessageSafeIoComplete(f, token, 7L, 0, null);
      MessageSafeIoComplete internal = new MessageSafeIoComplete(f, token, -1L, 0, "boom");
      check("msg.kinds", downcall.failureText() == null && "boom".equals(internal.failureText())
          && downcall.result() == 7L && internal.result() == -1L, "kind split");
      laneEmpty("msg.lane-empty");
    } finally {
      s.shutdown();
    }
  }

  // ---- structural faults --------------------------------------------------

  private static void faultCase(String name, Fiber f, int rc, String wantPrefix, NativeSegment seg) {
    String msg = f.faultMessage();
    boolean shape = rc == Abi.FAULT && msg != null && msg.startsWith(wantPrefix);
    check(name + ".fault", shape, "rc=" + rc + " msg=" + msg);
    check(name + ".no-park", f.state != FiberState.BLOCKED && f.blockedOn == null,
        "state=" + f.state);
    if (seg != null) {
      check(name + ".no-lease", NativeOpLease.leasedCount(seg) == 0, "leaked lease");
    }
  }

  private static void structuralFaults() {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Addr base = seg.addr(0);
      Fiber f1 = parkable(s.newFiber(0));
      faultCase("struct.fd-huge", f1, SafeIoOps.readSafe(f1, 1L << 40, base, 8L), "REFUSED:", seg);
      Fiber f2 = parkable(s.newFiber(0));
      faultCase("struct.fd-max", f2, SafeIoOps.writeSafe(f2, Long.MAX_VALUE, base, 8L), "REFUSED:",
          seg);
      Fiber f3 = parkable(s.newFiber(0));
      faultCase("struct.null-buf", f3, SafeIoOps.readSafe(f3, 1L, null, 8L), "REFUSED:", seg);
      Fiber f4 = parkable(s.newFiber(0));
      faultCase(
          "struct.pure", f4, SafeIoOps.readSafe(f4, 1L, Addr.pure(0L), 8L), "REFUSED:", seg);
      Fiber f5 = parkable(s.newFiber(0));
      faultCase("struct.static", f5,
          SafeIoOps.readSafe(f5, 1L, Addr.staticBytes(new byte[] {1}), 1L), "REFUSED:", seg);
      Fiber f6 = parkable(s.newFiber(0));
      faultCase("struct.overrun", f6, SafeIoOps.readSafe(f6, 1L, seg.addr(24), 16L), "REFUSED:",
          seg);
      Fiber f7 = parkable(s.newFiber(0));
      faultCase("struct.count-huge", f7, SafeIoOps.readSafe(f7, 1L, base, Long.MAX_VALUE),
          "REFUSED:", seg);
      Fiber f8 = parkable(s.newFiber(0));
      faultCase("struct.neg-offset", f8, SafeIoOps.readSafe(f8, 1L, seg.addr(8).plus(-16L), 8L),
          "REFUSED:", seg);
      // Closed owner: address taken while open, call after close.
      NativeSegment dying = new NativeSegment(16);
      Addr doomed = dying.addr(0);
      dying.close();
      Fiber f9 = parkable(s.newFiber(0));
      faultCase("struct.closed", f9, SafeIoOps.readSafe(f9, 1L, doomed, 8L), "REFUSED:", null);
      // Lifted-cell intersection refuses; disjoint span acquires.
      NativeSegment lifted = new NativeSegment(32);
      StableTable.StablePtr carrier = new StableTable.StablePtr(1L, new Object(), null);
      lifted.setLiftedCells(
          new NativeSegment.StablePtrCellTable(Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
      Fiber f10 = parkable(s.newFiber(0));
      faultCase("struct.lifted", f10, SafeIoOps.readSafe(f10, 1L, lifted.addr(0), 8L), "REFUSED:",
          lifted);
      NativeOpLease disjoint = NativeOpLease.acquire(1L, lifted.addr(8), 8L);
      check("struct.lifted-disjoint-ok", NativeOpLease.leasedCount(lifted) == 1, "refused disjoint");
      disjoint.release();
      lifted.close();
      // Read-only target refuses on read; the null-fiber entry throws NPE.
      NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {9, 9, 9, 9});
      Fiber f11 = parkable(s.newFiber(0));
      faultCase("struct.readonly-read", f11, SafeIoOps.readSafe(f11, 1L, ro.addr(0), 4L),
          "REFUSED:", ro);
      boolean npe = false;
      try {
        SafeIoOps.readSafe(null, 1L, base, 8L);
      } catch (NullPointerException e) {
        npe = true;
      }
      check("struct.null-fiber-npe", npe, "accepted null fiber");
      laneEmpty("struct.lane-empty");
    } finally {
      seg.close();
      s.shutdown();
    }
  }

  // ---- records-dead errno channel -----------------------------------------

  private static void recordsDead() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      // Mirror-only invalidation: the kernel fd stays open, proving the
      // recorded-bits path rather than a real EBADF.
      PosixFdTable.noteAlias(rd, rd);
      PosixFdTable.noteClosed(rd);
      Fiber f = parkable(s.newFiber(0));
      int rc = SafeIoOps.readSafe(f, rd, seg.addr(0), 8L);
      check("dead.read-continues", rc == Abi.CONTINUE, "rc=" + rc);
      check("dead.read-shape", f.w[0] == -1L && f.deviceErrno == DeviceErrno.EBADF,
          "w0=" + f.w[0] + " errno=" + f.deviceErrno);
      check("dead.read-no-park", f.state != FiberState.BLOCKED && f.blockedOn == null,
          "state=" + f.state);
      Fiber g = parkable(s.newFiber(0));
      int wc = SafeIoOps.writeSafe(g, rd, seg.addr(0), 8L);
      check("dead.write-continues", wc == Abi.CONTINUE, "rc=" + wc);
      check("dead.write-shape", g.w[0] == -1L && g.deviceErrno == DeviceErrno.EBADF,
          "w0=" + g.w[0] + " errno=" + g.deviceErrno);
      // Fd-first order (kernel order): a records-dead fd decides -1 even for
      // a malformed buffer.
      Fiber h = parkable(s.newFiber(0));
      int nc = SafeIoOps.readSafe(h, rd, null, 8L);
      check("dead.fd-first", nc == Abi.CONTINUE && h.w[0] == -1L, "rc=" + nc);
      check("dead.no-lease", NativeOpLease.leasedCount(seg) == 0, "leased on errno path");
      check("dead.host-cell-untouched", DeviceErrno.get() == 0, "host=" + DeviceErrno.get());
      laneEmpty("dead.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      closeFd(rd);
      closeFd(wr);
      seg.close();
      s.shutdown();
    }
  }

  // ---- always-queue discipline --------------------------------------------

  private static void alwaysQueues() throws Throwable {
    int fd = openRead("/dev/null");
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      Fiber f = parkable(s.newFiber(0));
      int rc = SafeIoOps.readSafe(f, fd, seg.addr(0), 8L);
      check("queue.blocks", rc == Abi.BLOCK, "rc=" + rc + " (no inline fast path)");
      check("queue.parked",
          f.state == FiberState.BLOCKED && f.blockedOn == SafeIoOps.LANE
              && f.waitToken instanceof WaitEdge e && e.kind == WaitEdge.Kind.FD_READ
              && e.resource == SafeIoOps.LANE,
          "state=" + f.state + " token=" + f.waitToken);
      check("queue.status", ThreadOps.status(ThreadId.forFiber(f))[0] == ThreadOps.BLOCKED_ON_READ,
          "threadstatus");
      MessageSafeIoComplete c = waitFor(findDone(s, f), 5000L) ? findMsg(s, f) : null;
      check("queue.completes", c != null, "no completion in 5s");
      if (c != null) {
        check("queue.shape", c.result() == 0L && c.errno() == 0 && c.failureText() == null
            && c.token() == f.waitToken, "result=" + c.result());
      }
      check("queue.lease-released", NativeOpLease.leasedCount(seg) == 0, "lease stuck");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("queue.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(fd);
      closeFd(fd);
      seg.close();
      s.shutdown();
    }
  }

  private static Done findDone(Scheduler s, Fiber f) {
    return () -> findMsg(s, f) != null;
  }

  /**
   * Drop this row's observed completions before shutdown. Owner-apply is
   * integrator-owned and this check asserts posted shapes only; the shutdown
   * drain must never see an unconsumed message of this row.
   */
  private static void discardCompletions(Scheduler s) {
    synchronized (RtsLock.LOCK) {
      s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete);
    }
  }

  // ---- worker-downcall errno truth -----------------------------------------

  private static void badfdWorker() {
    int bad = 500000;
    PosixFdTable.forgetForTest(bad);
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(32);
    try {
      // Unknown to the mirror, invalid in the kernel: only the worker
      // downcall can report it.
      Fiber f = parkable(s.newFiber(0));
      int rc = SafeIoOps.readSafe(f, bad, seg.addr(0), 8L);
      check("badfd.read-blocks", rc == Abi.BLOCK, "rc=" + rc);
      MessageSafeIoComplete c = waitFor(findDone(s, f), 5000L) ? findMsg(s, f) : null;
      check("badfd.read-errno", c != null && c.result() == -1L && c.errno() == DeviceErrno.EBADF
          && c.failureText() == null, c == null ? "no completion" : "result=" + c.result()
              + " errno=" + c.errno() + " failure=" + c.failureText());
      Fiber g = parkable(s.newFiber(0));
      int wc = SafeIoOps.writeSafe(g, bad, seg.addr(0), 8L);
      check("badfd.write-blocks", wc == Abi.BLOCK, "rc=" + wc);
      MessageSafeIoComplete d = waitFor(findDone(s, g), 5000L) ? findMsg(s, g) : null;
      check("badfd.write-errno", d != null && d.result() == -1L && d.errno() == DeviceErrno.EBADF
          && d.failureText() == null, d == null ? "no completion" : "result=" + d.result());
      // Negative int32 fds are not structural: they queue and fail in the
      // kernel like any unknown fd.
      PosixFdTable.forgetForTest(-5);
      Fiber h = parkable(s.newFiber(0));
      int nc = SafeIoOps.readSafe(h, -5L, seg.addr(0), 8L);
      check("badfd.neg-blocks", nc == Abi.BLOCK, "rc=" + nc);
      MessageSafeIoComplete e = waitFor(findDone(s, h), 5000L) ? findMsg(s, h) : null;
      check("badfd.neg-errno", e != null && e.result() == -1L && e.failureText() == null,
          e == null ? "no completion" : "result=" + e.result());
      check("badfd.leases-released", NativeOpLease.leasedCount(seg) == 0, "lease stuck");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("badfd.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(bad);
      PosixFdTable.forgetForTest(-5);
      seg.close();
      s.shutdown();
    }
  }

  // ---- pool shape ----------------------------------------------------------

  private static void poolShape() {
    Thread[] workers = SafeIoOps.workersForTest();
    check("pool.count", workers.length == 4, "count=" + workers.length);
    boolean names = workers.length == 4;
    boolean daemons = true;
    boolean alive = true;
    boolean clear = true;
    if (names) {
      boolean[] seen = new boolean[4];
      for (Thread w : workers) {
        daemons &= w.isDaemon();
        alive &= w.isAlive();
        clear &= !w.isInterrupted();
        for (int i = 0; i < 4; i++) {
          if (w.getName().equals("safeio-" + i)) {
            seen[i] = true;
          }
        }
      }
      for (boolean b : seen) {
        names &= b;
      }
    } else {
      daemons = false;
      alive = false;
      clear = false;
    }
    check("pool.names", names, "safeio-0..3");
    check("pool.daemons", daemons, "non-daemon worker");
    check("pool.alive", alive, "dead worker");
    check("pool.uninterrupted", clear, "interrupt flag set");
  }

  // ---- positive round trip -------------------------------------------------

  private static void roundTrip() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(64);
    try {
      byte[] payload = "hello-safeio".getBytes(StandardCharsets.UTF_8);
      segFill(seg, payload);
      Fiber f = parkable(s.newFiber(0));
      int wc = SafeIoOps.writeSafe(f, wr, seg.addr(0), payload.length);
      check("round.write-blocks", wc == Abi.BLOCK, "rc=" + wc);
      check("round.write-edge", f.waitToken instanceof WaitEdge e
          && e.kind == WaitEdge.Kind.FD_WRITE && e.resource == SafeIoOps.LANE,
          String.valueOf(f.waitToken));
      MessageSafeIoComplete c = waitFor(findDone(s, f), 5000L) ? findMsg(s, f) : null;
      check("round.write-count", c != null && c.result() == payload.length
          && c.failureText() == null, c == null ? "no completion" : "result=" + c.result());
      check("round.write-bytes", bytesEqual(readBytes(rd, payload.length), payload), "mismatch");
      byte[] back = "back".getBytes(StandardCharsets.UTF_8);
      long wrote = writeFd(wr, back);
      check("round.oracle-write", wrote == back.length, "wrote=" + wrote);
      Fiber g = parkable(s.newFiber(0));
      int rc = SafeIoOps.readSafe(g, rd, seg.addr(32), back.length);
      check("round.read-blocks", rc == Abi.BLOCK, "rc=" + rc);
      MessageSafeIoComplete d = waitFor(findDone(s, g), 5000L) ? findMsg(s, g) : null;
      check("round.read-count", d != null && d.result() == back.length && d.failureText() == null,
          d == null ? "no completion" : "result=" + d.result());
      byte[] got = new byte[back.length];
      for (int i = 0; i < got.length; i++) {
        got[i] = seg.getByte(32 + i);
      }
      check("round.read-bytes", bytesEqual(got, back), "mismatch");
      check("round.leases-released", NativeOpLease.leasedCount(seg) == 0, "lease stuck");
      // Read-only storage is a legal write source (input-validated).
      NativeSegment ro = NativeSegment.readOnlyCString("ro-src".getBytes(StandardCharsets.UTF_8));
      Fiber h = parkable(s.newFiber(0));
      int rorc = SafeIoOps.writeSafe(h, wr, ro.addr(0), 6L);
      check("round.readonly-write-blocks", rorc == Abi.BLOCK, "rc=" + rorc);
      MessageSafeIoComplete e = waitFor(findDone(s, h), 5000L) ? findMsg(s, h) : null;
      check("round.readonly-write-count", e != null && e.result() == 6L && e.failureText() == null,
          e == null ? "no completion" : "result=" + e.result());
      check("round.readonly-write-bytes",
          bytesEqual(readBytes(rd, 6), "ro-src".getBytes(StandardCharsets.UTF_8)), "mismatch");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("round.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      closeFd(rd);
      closeFd(wr);
      seg.close();
      s.shutdown();
    }
  }

  // ---- capacity -------------------------------------------------------------

  private static void capacity() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    // One shared segment: 64 leases pin one owner; the write end stays open
    // so no worker syscall can return before the EOF drain below.
    NativeSegment seg = new NativeSegment(64);
    try {
      ArrayList<Fiber> fibers = new ArrayList<>();
      boolean allBlock = true;
      for (int i = 0; i < SafeIoOps.CAPACITY; i++) {
        Fiber f = parkable(s.newFiber(0));
        fibers.add(f);
        if (SafeIoOps.readSafe(f, rd, seg.addr(0), 16L) != Abi.BLOCK) {
          allBlock = false;
        }
      }
      check("cap.all-block", allBlock, "a submit skipped the queue");
      check("cap.lane-full", laneSize() == SafeIoOps.CAPACITY, "lane=" + laneSize());
      check("cap.leases", NativeOpLease.leasedCount(seg) == SafeIoOps.CAPACITY,
          "leases=" + NativeOpLease.leasedCount(seg));
      check("cap.status",
          ThreadOps.status(ThreadId.forFiber(fibers.get(0)))[0] == ThreadOps.BLOCKED_ON_READ,
          "threadstatus");
      Fiber extra = parkable(s.newFiber(0));
      int rc = SafeIoOps.readSafe(extra, rd, seg.addr(0), 16L);
      String msg = extra.faultMessage();
      check("cap.full-faults",
          rc == Abi.FAULT && msg != null && msg.contains("capacity"), "rc=" + rc + " msg=" + msg);
      check("cap.full-no-lease", NativeOpLease.leasedCount(seg) == SafeIoOps.CAPACITY,
          "65th submit leaked or pinned");
      // EOF drain: every queued request completes result 0.
      closeFd(wr);
      boolean drained = waitFor(() -> inboxSize(s) == SafeIoOps.CAPACITY, 30000L);
      check("cap.drained", drained, "inbox=" + inboxSize(s));
      boolean shapes = drained;
      if (drained) {
        for (MessageSafeIoComplete c : inboxAll(s)) {
          shapes &= c.result() == 0L && c.errno() == 0 && c.failureText() == null;
        }
      }
      check("cap.shapes", shapes, "non-EOF completion");
      check("cap.leases-released", NativeOpLease.leasedCount(seg) == 0, "lease stuck");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("cap.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      closeFd(rd);
      seg.close();
      s.shutdown();
    }
  }

  // ---- starvation ------------------------------------------------------------

  private static void starvation() throws Throwable {
    int[] a = pipe();
    int rdA = a[0];
    int wrA = a[1];
    int[] b = pipe();
    int rdB = b[0];
    int wrB = b[1];
    Scheduler s = new Scheduler(1);
    NativeSegment segA = new NativeSegment(32);
    NativeSegment segB = new NativeSegment(32);
    try {
      byte[] payload = "star".getBytes(StandardCharsets.UTF_8);
      long wrote = writeFd(wrB, payload);
      check("starve.oracle-write", wrote == payload.length, "wrote=" + wrote);
      // The stuck request occupies one worker in read(2) indefinitely.
      Fiber stuck = parkable(s.newFiber(0));
      int src = SafeIoOps.readSafe(stuck, rdA, segA.addr(0), 8L);
      check("starve.stuck-blocks", src == Abi.BLOCK, "rc=" + src);
      LockSupport.parkNanos(200_000_000L);
      // Uninterruptible park: cancel refuses and the request stays queued.
      CancelResult cr = SafeIoOps.LANE.cancel(stuck, stuck.waitToken);
      check("starve.cancel-refuses", cr == CancelResult.NOT_INTERRUPTIBLE
          && stuck.state == FiberState.BLOCKED && stuck.blockedOn == SafeIoOps.LANE
          && laneSize() == 1, "cancel=" + cr + " state=" + stuck.state);
      Fiber quick = parkable(s.newFiber(0));
      int qrc = SafeIoOps.readSafe(quick, rdB, segB.addr(0), payload.length);
      check("starve.quick-blocks", qrc == Abi.BLOCK, "rc=" + qrc);
      MessageSafeIoComplete q = waitFor(findDone(s, quick), 5000L) ? findMsg(s, quick) : null;
      check("starve.quick-completes",
          q != null && q.result() == payload.length && q.failureText() == null,
          q == null ? "no completion in 5s" : "result=" + q.result());
      if (q != null) {
        byte[] got = new byte[payload.length];
        for (int i = 0; i < got.length; i++) {
          got[i] = segB.getByte(i);
        }
        check("starve.quick-bytes", bytesEqual(got, payload), "mismatch");
      }
      check("starve.stuck-pending", findMsg(s, stuck) == null, "stuck completed early");
      // Release the stuck worker via EOF.
      closeFd(wrA);
      MessageSafeIoComplete done =
          waitFor(findDone(s, stuck), 5000L) ? findMsg(s, stuck) : null;
      check("starve.stuck-eof", done != null && done.result() == 0L && done.failureText() == null,
          done == null ? "no completion" : "result=" + done.result());
      check("starve.leases-released",
          NativeOpLease.leasedCount(segA) == 0 && NativeOpLease.leasedCount(segB) == 0,
          "lease stuck");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("starve.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rdA);
      PosixFdTable.forgetForTest(wrA);
      PosixFdTable.forgetForTest(rdB);
      PosixFdTable.forgetForTest(wrB);
      closeFd(rdA);
      try {
        closeFd(wrA);
      } catch (IllegalStateException alreadyClosed) {
        // Released early for the EOF drain above; nothing to do.
      }
      closeFd(rdB);
      closeFd(wrB);
      segA.close();
      segB.close();
      s.shutdown();
    }
  }

  // ---- death (LAST: the pool is process-global) --------------------------------

  private static void death() throws Throwable {
    int[] p = pipe();
    int rd = p[0];
    int wr = p[1];
    Scheduler s = new Scheduler(1);
    // Six blocked reads against four workers: at most four can be ACTIVE
    // (claimed, in read(2)), so at least two are conclusively QUEUED at death.
    // f0 waits 200ms to guarantee ACTIVE; f1..f5 submit back-to-back with an
    // immediate die to race the poll/claim window (polled-but-unclaimed loses
    // to death and skips; claimed-before-death stays ACTIVE).
    int n = 6;
    NativeSegment[] segs = new NativeSegment[n];
    Fiber[] fibers = new Fiber[n];
    try {
      for (int i = 0; i < n; i++) {
        segs[i] = new NativeSegment(32);
      }
      fibers[0] = parkable(s.newFiber(0));
      int rc0 = SafeIoOps.readSafe(fibers[0], rd, segs[0].addr(0), 8L);
      check("death.blocks", rc0 == Abi.BLOCK, "rc=" + rc0);
      LockSupport.parkNanos(200_000_000L);
      boolean allBlock = true;
      for (int i = 1; i < n; i++) {
        fibers[i] = parkable(s.newFiber(0));
        if (SafeIoOps.readSafe(fibers[i], rd, segs[i].addr(0), 8L) != Abi.BLOCK) {
          allBlock = false;
        }
      }
      check("death.all-block", allBlock, "a submit skipped the queue");
      check("death.lane-queued", laneSize() == n, "lane=" + laneSize());
      SafeIoOps.dieForTest(new IllegalStateException("safeio-check induced death"));
      // Early (writer still open, so ACTIVE cannot complete): QUEUED failed
      // with death text + lease released; ACTIVE silent + lease retained +
      // close-hook refuses. Death posts synchronously, so no wait is needed.
      int earlyFailed = 0;
      int earlySilent = 0;
      boolean shapes = true;
      boolean leases = true;
      boolean hooks = true;
      boolean noEarlyReal = true;
      for (int i = 0; i < n; i++) {
        MessageSafeIoComplete c = findMsg(s, fibers[i]);
        if (c != null) {
          earlyFailed++;
          shapes &= c.failureText() != null
              && c.failureText().contains("worker died")
              && c.token() == fibers[i].waitToken;
          noEarlyReal &= c.result() == -1L && c.errno() == 0;
          leases &= NativeOpLease.leasedCount(segs[i]) == 0;
          boolean hookProceeds;
          synchronized (segs[i]) {
            hookProceeds = NativeOpLease.leasedCount(segs[i]) == 0;
          }
          hooks &= hookProceeds;
        } else {
          earlySilent++;
          leases &= NativeOpLease.leasedCount(segs[i]) == 1;
          boolean hookRefuses;
          synchronized (segs[i]) {
            hookRefuses = NativeOpLease.leasedCount(segs[i]) > 0;
          }
          hooks &= hookRefuses;
          CancelResult cr = SafeIoOps.LANE.cancel(fibers[i], fibers[i].waitToken);
          shapes &= cr == CancelResult.NOT_INTERRUPTIBLE
              && fibers[i].state == FiberState.BLOCKED
              && fibers[i].blockedOn == SafeIoOps.LANE;
        }
      }
      check("death.queued-fail-early", earlyFailed > 0 && earlyFailed < n,
          "failed=" + earlyFailed + " silent=" + earlySilent);
      check("death.inflight-silent",
          earlySilent > 0 && findMsg(s, fibers[0]) == null,
          "f0 early=" + findMsg(s, fibers[0]) + " silent=" + earlySilent);
      check("death.early-shapes", shapes, "shape/cancel mismatch");
      check("death.early-leases", leases, "lease retention/release mismatch");
      check("death.hook-refuses-active", hooks, "hook consult mismatch");
      check("death.no-early-real", noEarlyReal, "early real outcome");
      Fiber g = parkable(s.newFiber(0));
      NativeSegment lateSeg = new NativeSegment(32);
      try {
        int late = SafeIoOps.readSafe(g, rd, lateSeg.addr(0), 8L);
        String msg = g.faultMessage();
        check("death.late-refused",
            late == Abi.FAULT && msg != null && msg.contains("worker dead"),
            "rc=" + late + " msg=" + msg);
        check("death.late-no-lease", NativeOpLease.leasedCount(lateSeg) == 0, "leaked");
      } finally {
        lateSeg.close();
      }
      // Unblock ACTIVE via EOF, then exact-once real settlement.
      closeFd(wr);
      boolean allDone = waitFor(() -> inboxAll(s).size() == n, 10000L);
      check("death.all-settle", allDone, "inbox=" + inboxSize(s) + " want=" + n);
      boolean exact = allDone;
      boolean lateShapes = allDone;
      if (allDone) {
        for (int i = 0; i < n; i++) {
          int count = 0;
          MessageSafeIoComplete only = null;
          for (MessageSafeIoComplete c : inboxAll(s)) {
            if (c.target() == fibers[i]) {
              count++;
              only = c;
            }
          }
          exact &= count == 1;
          if (count == 1) {
            if (only.failureText() != null) {
              lateShapes &= only.failureText().contains("worker died") && only.result() == -1L;
            } else {
              lateShapes &= only.result() == 0L
                  && only.errno() == 0
                  && only.token() == fibers[i].waitToken;
            }
          }
        }
        int deathCount = 0;
        int realCount = 0;
        for (MessageSafeIoComplete c : inboxAll(s)) {
          if (c.failureText() != null) {
            deathCount++;
          } else {
            realCount++;
          }
        }
        exact &= deathCount == earlyFailed && realCount == earlySilent;
      }
      check("death.exact-once", exact, "duplicate or missing");
      check("death.late-shapes", lateShapes, "late shape mismatch");
      boolean allReleased = true;
      for (int i = 0; i < n; i++) {
        allReleased &= NativeOpLease.leasedCount(segs[i]) == 0;
      }
      check("death.leases-released", allReleased, "wedge");
      boolean exited = true;
      for (Thread w : SafeIoOps.workersForTest()) {
        w.join(5000L);
        exited &= !w.isAlive();
      }
      check("death.workers-exit", exited, "stray worker");
      SafeIoOps.detach(s);
      discardCompletions(s);
      laneEmpty("death.lane-empty");
    } finally {
      PosixFdTable.forgetForTest(rd);
      PosixFdTable.forgetForTest(wr);
      closeFd(rd);
      try {
        closeFd(wr);
      } catch (IllegalStateException alreadyClosed) {
        // Released early to unblock the in-flight syscalls; nothing to do.
      }
      for (NativeSegment seg : segs) {
        if (seg != null) {
          seg.close();
        }
      }
      s.shutdown();
    }
  }

  /**
   * Snapshot park classifier: a fiber linked on the admitted lane with its
   * exact token is ALWAYS_LIVE; the same linked shape observed through a
   * forged sibling lane fails the snapshot (lane identity is validated,
   * not merely the fiber/token pair). Synthetic linkage only, mirroring
   * the strerror snapshot pattern; requests are unlinked in {@code finally}
   * so the shared lane is undisturbed, and {@code death()} still runs last.
   */
  private static void snapshotParks() {
    snapshotLinked(SafeIoOps.LANE, "snap.safeio-live", true);
    snapshotLinked(new SafeIoOps.SafeIoLane(), "snap.safeio-forged-lane", false);
  }

  private static void snapshotLinked(SafeIoOps.SafeIoLane lane, String name, boolean expectLive) {
    Scheduler s = new Scheduler(1);
    NativeSegment seg = new NativeSegment(64);
    NativeOpLease lease = null;
    SafeIoOps.Request req = null;
    try {
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      Addr buf = seg.addr(0);
      lease = NativeOpLease.acquire(5L, buf, 16L);
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.FD_READ,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f,
          SafeIoOps.LANE.nextEdge.getAndIncrement());
      req = new SafeIoOps.Request(
          BoundTask.OwnerKind.POOL, f, edge, 5, buf, 16L, false, lease);
      synchronized (RtsLock.LOCK) {
        SafeIoOps.LANE.linking = req;
        try {
          SafeIoOps.LANE.link(f, edge);
        } finally {
          SafeIoOps.LANE.linking = null;
        }
        f.blockedOn = lane;
        f.waitToken = edge;
        f.state = FiberState.BLOCKED;
      }
      RootSnapshot.ParkClass park = null;
      String detail = "";
      try {
        park = parkOf(new RootSnapshot.Builder().addFiber(f).build(), f);
      } catch (RootSnapshot.SnapshotFailedException e) {
        detail = String.valueOf(e.getMessage());
      }
      if (expectLive) {
        check(name, park == RootSnapshot.ParkClass.ALWAYS_LIVE, detail);
      } else {
        check(name + "-refuses",
            park == null && detail.contains("without an active request"), detail);
      }
    } finally {
      if (req != null) {
        synchronized (RtsLock.LOCK) {
          SafeIoOps.LANE.requests.remove(req);
        }
      }
      if (lease != null) {
        lease.release();
      }
      seg.close();
      try {
        s.unbindCarrier(0);
      } catch (RuntimeException ignored) {
        // Never bound.
      }
    }
  }

  private static RootSnapshot.ParkClass parkOf(RootSnapshot snap, Fiber f) {
    for (RootSnapshot.FiberRoots roots : snap.fibers()) {
      if (roots.fiberId == f.id) {
        return roots.park;
      }
    }
    throw new AssertionError("fiber " + f.id + " missing from snapshot");
  }

  public static void main(String[] args) throws Throwable {
    bindTestCalls();
    PosixFdOps.selectNativeProfile();
    leaseBasics();
    leaseMonitor();
    closeHookProtocol();
    messageShapes();
    structuralFaults();
    recordsDead();
    alwaysQueues();
    badfdWorker();
    poolShape();
    roundTrip();
    capacity();
    starvation();
    snapshotParks();
    death();
    if (failed != 0) {
      System.out.println("safeio-checks FAILED " + failed + "/" + total);
      System.exit(1);
    }
    System.out.println("safeio-checks " + total);
  }
}
