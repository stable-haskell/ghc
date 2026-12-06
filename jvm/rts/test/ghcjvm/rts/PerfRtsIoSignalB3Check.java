// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.foreign.ValueLayout;
import java.nio.channels.FileChannel;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 I/O-device/FD/signal/timer hot-path check (P0 {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only the fourteen owned FD/device/signal/timer files
 * change, plus this check): cold error formatting, diagnostic throws, and
 * slow/error arms move verbatim out of the hot entries so every owned method
 * fits C2 {@code FreqInlineSize} (325 B) with zero string concatenation on
 * the hot entries; the fd-1/fd-2 worker write takes the caller slice without
 * a {@code copyOfRange} temporary; the NATIVE payload leg copies with one
 * bulk segment copy instead of a per-byte loop.
 *
 * <p>Pure code motion plus two buffer cuts: same FD/signal/errno contracts,
 * same {@code poll(2)}/{@code select(2)} observation discipline, same
 * lifecycle-epoch invalidation, same self-pipe lifecycle, same timer
 * selection/posting split (INV-RTS-001..004, INV-FFI-001/002,
 * INV-STACK-001..005). No new flags, no benchmark, symbol, or posture
 * special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every owned method stays under C2 {@code FreqInlineSize}
 *   (325 B, real {@code .class} bytes); every hot entry carries zero
 *   string concatenation; the B3 outline shape exists only with the slice
 *   (reflective legs fail pre-slice); the errno get/set fast path allocates
 *   nothing.
 *   <li>positive (+): errno round-trip and constants, fd routing matrix,
 *   write-poll parity, isatty contract, safe-poll split API, live slice
 *   write byte-identity, fd-table lifecycle mirror, timeout FALLBACK gates,
 *   timer wheel/cancel/orphan behavior, and the retained I/O/FD/timer/signal
 *   neighbor checks on all flag modes.
 *   <li>negative (-): closed-fd/negative-fd/huge-fd/null/out-of-range
 *   refusals on every owned entry (route, poll, isatty, write, fd-write,
 *   worker, safe-poll, storage slice, signal install/pipe, timeout entry,
 *   timer arm).
 * </ul>
 *
 * <p>Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-rts-io-signal-b3-cases ok}.
 */
public final class PerfRtsIoSignalB3Check {
  private PerfRtsIoSignalB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  /**
   * Cached allocation bean. Resolved once: a fresh lookup per sample
   * allocates on the calling thread and would swamp the protocol
   * measurement, while the cached read is allocation-free.
   */
  private static final com.sun.management.ThreadMXBean MX =
      (com.sun.management.ThreadMXBean)
          java.lang.management.ManagementFactory.getThreadMXBean();

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void expectRefused(String name, Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      check(name, e.getMessage() != null && e.getMessage().startsWith("REFUSED"),
          "wrong message: " + e.getMessage());
      return;
    } catch (Throwable t) {
      check(name, false, "wrong type: " + t);
      return;
    }
    check(name, false, "did not refuse");
  }

  // ------------------------------------------------------------ scaffolding

  private static final class DummyCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return THUNK_INFO;
    }
  }

  private static final Info THUNK_INFO = Info.thunk(new DummyCode(), 0, "b3-iosig");
  private static final Info CON_INFO = Info.constructor("B3Con", 1, new byte[] {Abi.REP_WORD});

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  private static Con.W1 microsBox(long micros) {
    return new Con.W1(CON_INFO, micros);
  }

  // ------------------------------------------------------------------ driver

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      budgetLegs();
    } catch (Throwable t) {
      check("budget-ran", false, t.toString());
    }
    try {
      concatLegs();
    } catch (Throwable t) {
      check("concat-ran", false, t.toString());
    }
    try {
      shapeLegs();
    } catch (Throwable t) {
      check("shape-ran", false, t.toString());
    }
    try {
      zeroAllocLegs();
    } catch (Throwable t) {
      check("zero-alloc-ran", false, t.toString());
    }
    try {
      positiveLegs();
    } catch (Throwable t) {
      check("positive-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("negative-ran", false, t.toString());
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    System.out.println(passed + " perf-rts-io-signal-b3-cases ok");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfRtsIoSignalB3Check"
        : "FAIL PerfRtsIoSignalB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- regression:
  // C2/Graal inline budgets over real .class bytes

  private static final String[] OWNED = {
    "ghcjvm.rts.DeviceErrno",
    "ghcjvm.rts.DevicePoll",
    "ghcjvm.rts.DeviceTty",
    "ghcjvm.rts.DeviceWorker",
    "ghcjvm.rts.DeviceWrite",
    "ghcjvm.rts.FdReadySafe",
    "ghcjvm.rts.FdRouteWait",
    "ghcjvm.rts.FdWaitOps",
    "ghcjvm.rts.FdWrite",
    "ghcjvm.rts.PosixFdOps",
    "ghcjvm.rts.PosixFdTable",
    "ghcjvm.rts.PosixSignalOps",
    "ghcjvm.rts.TimeoutOps",
    "ghcjvm.rts.TimerService",
  };

  private static byte[] classBytes(Class<?> cls) throws Exception {
    // Binary-name resource path: nested classes live in
    // Outer$Nested.class, so the simple name alone never resolves.
    String resource = cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(resource + " bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  private static void walkClasses(Class<?> cls, List<Class<?>> out, Set<String> seen) {
    if (!seen.add(cls.getName())) {
      return;
    }
    out.add(cls);
    for (Class<?> nested : cls.getDeclaredClasses()) {
      walkClasses(nested, out, seen);
    }
  }

  private static void budgetLegs() throws Exception {
    List<Class<?>> all = new ArrayList<>();
    Set<String> seen = new HashSet<>();
    for (String name : OWNED) {
      walkClasses(Class.forName(name), all, seen);
    }
    int worst = 0;
    String worstAt = "";
    for (Class<?> cls : all) {
      byte[] bytes = classBytes(cls);
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute code)) {
          continue;
        }
        int len = code.codeLength();
        if (len > worst) {
          worst = len;
          worstAt = cls.getName() + "#" + m.methodName().stringValue();
        }
        if (len > 325) {
          check("budget-" + cls.getSimpleName() + "-" + m.methodName().stringValue(),
              false, "len=" + len);
        }
      }
    }
    System.out.println("ok b3-size-worst " + worst + " B at " + worstAt);
    check("budget-all-under-325", worst <= 325, "worst=" + worst + " at " + worstAt);
  }

  /**
   * Hot entries that must carry zero string concatenation (no
   * {@code makeConcat} bootstrap in their own bytecode; refusal text lives
   * in the cold helpers the budget legs above pin by size).
   */
  private static final String[][] CONCAT_FREE = {
    {"ghcjvm.rts.DevicePoll", "ready"},
    {"ghcjvm.rts.DeviceTty", "isatty"},
    {"ghcjvm.rts.DeviceWorker", "write"},
    {"ghcjvm.rts.DeviceWorker", "seekable"},
    {"ghcjvm.rts.DeviceWrite", "write"},
    {"ghcjvm.rts.DeviceWrite", "payload"},
    {"ghcjvm.rts.DeviceWrite", "writeStdout"},
    {"ghcjvm.rts.DeviceWrite", "directWrite1"},
    {"ghcjvm.rts.DeviceWrite", "flushLocked"},
    {"ghcjvm.rts.DeviceWrite", "bufferStdoutLocked"},
    {"ghcjvm.rts.FdReadySafe", "ready"},
    {"ghcjvm.rts.FdReadySafe", "call"},
    {"ghcjvm.rts.FdReadySafe", "submitPoll"},
    {"ghcjvm.rts.FdReadySafe", "tryTake"},
    {"ghcjvm.rts.FdReadySafe", "awaitPermit"},
    {"ghcjvm.rts.FdRouteWait", "route"},
    {"ghcjvm.rts.FdRouteWait", "routeOrSetErrno"},
    {"ghcjvm.rts.FdRouteWait", "driveRoot"},
    {"ghcjvm.rts.FdWrite", "write"},
    {"ghcjvm.rts.PosixFdOps", "read"},
    {"ghcjvm.rts.PosixFdOps", "write"},
    {"ghcjvm.rts.PosixFdOps", "close"},
    {"ghcjvm.rts.PosixFdOps", "dup"},
    {"ghcjvm.rts.PosixFdOps", "dup2"},
    {"ghcjvm.rts.PosixFdOps", "lseek"},
    {"ghcjvm.rts.PosixFdOps", "ftruncate"},
    {"ghcjvm.rts.PosixFdTable", "isKnownClosed"},
    {"ghcjvm.rts.PosixFdTable", "noteClosed"},
    {"ghcjvm.rts.PosixFdTable", "noteAlias"},
    {"ghcjvm.rts.PosixFdTable", "incarnationOf"},
    {"ghcjvm.rts.PosixSignalOps", "install"},
    {"ghcjvm.rts.PosixSignalOps", "pipeReadFd"},
    {"ghcjvm.rts.PosixSignalOps", "pipeWriteFd"},
    {"ghcjvm.rts.PosixSignalOps", "ensureOpenLocked"},
    {"ghcjvm.rts.TimeoutOps", "enterTimeout"},
    {"ghcjvm.rts.TimeoutOps", "arm"},
    {"ghcjvm.rts.TimeoutOps", "completeAndWrap"},
    {"ghcjvm.rts.TimeoutOps", "fireDue"},
    {"ghcjvm.rts.TimeoutOps", "catchTimeout"},
    {"ghcjvm.rts.TimerService", "arm"},
    {"ghcjvm.rts.TimerService", "cancel"},
    {"ghcjvm.rts.TimerService", "fireDue"},
    {"ghcjvm.rts.TimerService", "hasDueFast"},
    {"ghcjvm.rts.TimerService", "refuseForeignCarrier"},
    {"ghcjvm.rts.DeviceErrno", "get"},
    {"ghcjvm.rts.DeviceErrno", "set"},
    {"ghcjvm.rts.DeviceErrno", "carrierCell"},
    {"ghcjvm.rts.FdWaitOps", "waitOn"},
    {"ghcjvm.rts.FdWaitOps", "waitRead"},
    {"ghcjvm.rts.FdWaitOps", "waitWrite"},
    {"ghcjvm.rts.FdWaitOps", "pollReady"},
    {"ghcjvm.rts.FdWaitOps", "fdReadySafe"},
    {"ghcjvm.rts.FdWaitOps", "pollSingle"},
    {"ghcjvm.rts.FdWaitOps", "selectFallback"},
    {"ghcjvm.rts.FdWaitOps", "run"},
  };

  private static void concatLegs() throws Exception {
    for (String[] entry : CONCAT_FREE) {
      Class<?> cls = Class.forName(entry[0]);
      byte[] bytes = classBytes(cls);
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(entry[1])
            || m.code().isEmpty()
            || !(m.code().get() instanceof CodeAttribute code)) {
          continue;
        }
        for (CodeElement e : code.elementList()) {
          if (e instanceof InvokeDynamicInstruction idc
              && idc.bootstrapMethod().methodName().startsWith("makeConcat")) {
            found = true;
          }
        }
      }
      check("concat-free-" + cls.getSimpleName() + "-" + entry[1], !found,
          found ? "makeConcat present" : "");
    }
  }

  // ------------------------------------------- regression: B3 outline shape
  // (all helpers below are new with this slice; reflective legs fail
  // pre-slice)

  private static void present(String name, Class<?> cls, String method, Class<?>... sig) {
    try {
      cls.getDeclaredMethod(method, sig);
      check("shape-" + name, true, "");
    } catch (NoSuchMethodException e) {
      check("shape-" + name, false, "missing " + cls.getSimpleName() + "#" + method);
    }
  }

  private static void shapeLegs() throws Exception {
    Class<?> wait = Class.forName("ghcjvm.rts.FdWaitOps");
    Class<?> sig = Class.forName("ghcjvm.rts.PosixSignalOps");
    Class<?> fd = Class.forName("ghcjvm.rts.PosixFdOps");
    Class<?> binding = Class.forName("ghcjvm.rts.PosixSignalOps$Binding");
    present("wait-block", wait, "blockWaitOn", Fiber.class, int.class, boolean.class);
    present("ready-block", wait, "blockFdReadySafe",
        Fiber.class, int.class, long.class, long.class);
    present("run-snapshot", wait, "snapshotLive");
    present("run-fill", wait, "fillPollSet",
        java.lang.foreign.MemorySegment.class, java.util.ArrayList.class, int.class);
    present("run-timeout", wait, "sliceTimeoutFor",
        java.util.ArrayList.class, int.class, long.class);
    present("run-hits", wait, "dispatchHits",
        java.util.ArrayList.class, int.class, java.lang.foreign.MemorySegment.class);
    present("run-drain", wait, "drainShutdown");
    present("run-slice-err", wait, "handleSliceError",
        java.lang.foreign.MemorySegment.class, java.util.ArrayList.class, int.class);
    present("classify-poll", wait, "classifyPoll",
        int.class, java.lang.foreign.MemorySegment.class,
        java.lang.foreign.MemorySegment.class, int.class, boolean.class, boolean.class);
    present("classify-select", wait, "classifySelect",
        int.class, java.lang.foreign.MemorySegment.class,
        java.lang.foreign.MemorySegment.class, int.class, byte.class, int.class);
    present("poll-loop", wait, "pollReadyLoop",
        int.class, long.class, boolean.class, long.class, long.class);
    present("bind-probe", wait, "tryBindCandidate",
        java.lang.foreign.Linker.class, java.lang.foreign.FunctionDescriptor.class,
        java.lang.foreign.FunctionDescriptor.class, String.class);
    present("sig-restore-failed", sig, "recordRestoreFailed",
        int.class, int.class, java.lang.foreign.MemorySegment.class);
    present("sig-install-errno", sig, "recordInstallErrno",
        int.class, int.class, java.lang.foreign.MemorySegment.class);
    present("sig-out-of-range", sig, "recordOutOfRange", int.class);
    present("sig-bad-spi", sig, "refuseBadSpi", int.class);
    present("sig-close-both", sig, "closeBoth",
        binding, java.lang.foreign.MemorySegment.class, int.class, int.class);
    present("sig-descriptors", sig, "posiDescriptors");
    present("sig-scan-libc", sig, "scanLibc");
    present("sig-resolve-posi", sig, "resolvePosi",
        java.lang.foreign.SymbolLookup.class, String.class);
    present("sig-os-flag", sig, "refuseOsFlag", String.class, String.class);
    present("fd-checked", fd, "refuseCheckedFd", long.class, String.class);
    present("fd-lifted-probe", fd, "probeLifted",
        Class.forName("ghcjvm.rts.Addr"),
        Class.forName("ghcjvm.rts.PosixFdOps$LiftedLabel"),
        Class.forName("ghcjvm.rts.NativeSegment"), long.class, long.class);
    present("fd-whence", fd, "refuseWhence", long.class);
    // The 4-arg slice write exists only with the slice (the old 3-arg
    // entry delegates to it).
    present("worker-slice-write", Class.forName("ghcjvm.rts.DeviceWorker"), "write",
        Class.forName("ghcjvm.rts.DeviceWorker$Lane"),
        java.nio.channels.FileChannel.class, byte[].class, int.class, int.class);
    present("route-bad-dup", Class.forName("ghcjvm.rts.FdRouteWait"), "refuseBadDupTarget",
        long.class);
    present("timer-bad-cap", Class.forName("ghcjvm.rts.TimerService"), "refuseBadCap",
        int.class);
    present("poll-refuse-fd", Class.forName("ghcjvm.rts.DevicePoll"), "refusePollFd", long.class);
    present("fdw-refuse-fd", Class.forName("ghcjvm.rts.FdWrite"), "refuseWriteFd", long.class);
    present("devw-refuse-overrun", Class.forName("ghcjvm.rts.DeviceWrite"),
        "refuseStaticOverrun", long.class, int.class);
  }

  // -------------------------------------------- regression: zero allocation
  // on the errno fast path

  private static void zeroAllocLegs() {
    // Warmup: settle stripe caches and the ThreadLocal cell so the
    // measured windows observe steady-state protocol allocation only.
    for (int i = 0; i < 30_000; i++) {
      DeviceErrno.set(i & 0xFF);
      if (DeviceErrno.get() != (i & 0xFF)) {
        check("zero.errno-roundtrip", false, "i=" + i);
        return;
      }
    }
    DeviceErrno.set(0);
    long tid = Thread.currentThread().threadId();
    long[] deltas = new long[3];
    for (int w = 0; w < 3; w++) {
      long a0 = MX.getThreadAllocatedBytes(tid);
      for (int i = 0; i < 15_000; i++) {
        DeviceErrno.set(i);
        if (DeviceErrno.get() != i) {
          check("zero.errno-final", false, "w=" + w + " i=" + i);
          return;
        }
      }
      deltas[w] = MX.getThreadAllocatedBytes(tid) - a0;
    }
    DeviceErrno.set(0);
    long min = Math.min(deltas[0], Math.min(deltas[1], deltas[2]));
    check("zero.errno-final", true, "");
    check("zero.errno-zero-alloc", min == 0,
        "deltas=" + deltas[0] + "/" + deltas[1] + "/" + deltas[2]);
  }

  // ---------------------------------------------------------------- positive

  private static void positiveLegs() throws Exception {
    // Errno constants and round-trip (unbound carrier: host cell).
    check("pos.errno-ebadf", DeviceErrno.EBADF == 9, "EBADF=" + DeviceErrno.EBADF);
    check("pos.errno-eintr", DeviceErrno.EINTR == 4, "EINTR=" + DeviceErrno.EINTR);
    check("pos.errno-epipe", DeviceErrno.EPIPE == 32, "EPIPE=" + DeviceErrno.EPIPE);
    check("pos.errno-eio", DeviceErrno.EIO == 5, "EIO=" + DeviceErrno.EIO);
    check("pos.errno-einval", DeviceErrno.EINVAL == 22, "EINVAL=" + DeviceErrno.EINVAL);
    check("pos.errno-enxio", DeviceErrno.ENXIO == 6, "ENXIO=" + DeviceErrno.ENXIO);
    check("pos.errno-efbig", DeviceErrno.EFBIG == 27, "EFBIG=" + DeviceErrno.EFBIG);
    check("pos.errno-enospc", DeviceErrno.ENOSPC == 28, "ENOSPC=" + DeviceErrno.ENOSPC);
    check("pos.errno-enotty", DeviceErrno.ENOTTY == 25, "ENOTTY=" + DeviceErrno.ENOTTY);
    boolean mac = System.getProperty("os.name", "").startsWith("Mac");
    check("pos.errno-eagain", DeviceErrno.EAGAIN == (mac ? 35 : 11),
        "EAGAIN=" + DeviceErrno.EAGAIN);
    DeviceErrno.set(4242);
    check("pos.errno-roundtrip", DeviceErrno.get() == 4242, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // Fd routing matrix.
    check("pos.route-stdout",
        FdRouteWait.route(1L, null, null).admitted()
            && FdRouteWait.route(1L, null, null).lane() == FdRouteWait.FdLane.OUT,
        "fd 1 must route OUT");
    check("pos.route-stderr",
        FdRouteWait.route(2L, null, null).admitted()
            && FdRouteWait.route(2L, null, null).lane() == FdRouteWait.FdLane.ERR,
        "fd 2 must route ERR");
    Map<Long, Long> dups = new HashMap<>();
    dups.put(3L, 1L);
    dups.put(4L, 2L);
    check("pos.route-dup-out",
        FdRouteWait.route(3L, dups, null).admitted()
            && FdRouteWait.route(3L, dups, null).lane() == FdRouteWait.FdLane.OUT,
        "admitted dup 3 must route OUT");
    check("pos.route-dup-err",
        FdRouteWait.route(4L, dups, null).admitted()
            && FdRouteWait.route(4L, dups, null).lane() == FdRouteWait.FdLane.ERR,
        "admitted dup 4 must route ERR");
    check("pos.route-reject-zero", !FdRouteWait.route(0L, dups, null).admitted(),
        "fd 0 must reject");
    check("pos.route-reject-neg", !FdRouteWait.route(-1L, dups, null).admitted(),
        "fd -1 must reject");
    check("pos.route-reject-foreign", !FdRouteWait.route(7L, dups, null).admitted(),
        "unadmitted fd 7 must reject");
    Set<Long> closed = new HashSet<>();
    closed.add(3L);
    check("pos.route-closed-dup", !FdRouteWait.route(3L, dups, closed).admitted(),
        "closed dup 3 must reject");
    check("pos.route-closed-std-open-dup",
        FdRouteWait.route(1L, dups, closed).admitted(), "closing dup 3 must not close fd 1");
    FdRouteWait.validateDupMap(dups);
    check("pos.route-validate-ok", true, "");

    // Write-poll parity: fd 1/2 writable answers 1 immediately, errno kept.
    DeviceErrno.set(777);
    check("pos.poll-write-fd1", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L, "write-poll fd 1");
    check("pos.poll-write-fd2", DevicePoll.ready(2L, 1L, 0L, 0L) == 1L, "write-poll fd 2");
    check("pos.poll-preserves-errno", DeviceErrno.get() == 777, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // isatty contract: unknown fds answer 0 with EBADF; std fds answer 0/1.
    DeviceErrno.set(0);
    long tty1 = DeviceTty.isatty(1L);
    check("pos.isatty-fd1-binary", tty1 == 0L || tty1 == 1L, "got=" + tty1);
    if (tty1 == 0L) {
      check("pos.isatty-fd1-errno", DeviceErrno.get() == DeviceErrno.ENOTTY,
          "got=" + DeviceErrno.get());
    }
    DeviceErrno.set(0);
    check("pos.isatty-fd7", DeviceTty.isatty(7L) == 0L, "fd 7 must answer 0");
    check("pos.isatty-fd7-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "got=" + DeviceErrno.get());

    // Safe-poll split API on write-poll fd 1 (immediate, errno untouched).
    DeviceErrno.set(555);
    FdReadySafe.Outcome o = FdReadySafe.call(1L, 1L, 0L, 0L);
    check("pos.safe-call", o.answer() == 1L && o.errno() == 0, String.valueOf(o));
    check("pos.safe-call-errno", DeviceErrno.get() == 555, "got=" + DeviceErrno.get());
    FdReadySafe.PollHandle h = FdReadySafe.submitPoll(1L, 1L, 0L, 0L);
    FdReadySafe.Outcome t = FdReadySafe.tryTake(h);
    if (t == null) {
      t = FdReadySafe.awaitPermit(h);
    }
    check("pos.safe-split", t.answer() == 1L, String.valueOf(t));
    check("pos.safe-ready", FdReadySafe.ready(1L, 1L, 0L, 0L) == 1L, "safe ready fd 1");
    check("pos.safe-ready-errno", DeviceErrno.get() == 555, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // DeviceWrite: zero-count write preserves errno and emits nothing.
    Addr hello = Addr.staticBytes(new byte[] {'B', '3'});
    DeviceErrno.set(31337);
    check("pos.write-zero", DeviceWrite.write(1L, hello, 0L) == 0L, "zero write");
    check("pos.write-zero-errno", DeviceErrno.get() == 31337, "got=" + DeviceErrno.get());
    // One small live write through the coalesced fd-1 sink (accepted
    // count, errno preserved); flushed so no bytes leak into later legs.
    long w = DeviceWrite.write(1L, hello, 2L);
    check("pos.write-live", w == 2L, "w=" + w);
    check("pos.write-live-errno", DeviceErrno.get() == 31337, "got=" + DeviceErrno.get());
    DeviceWrite.flushStdout();
    DeviceErrno.set(0);

    // NATIVE payload leg (bulk segment copy): same accepted count.
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.segment().set(ValueLayout.JAVA_BYTE, 0, (byte) 'N');
      seg.segment().set(ValueLayout.JAVA_BYTE, 1, (byte) 'A');
      seg.segment().set(ValueLayout.JAVA_BYTE, 2, (byte) 'T');
      Addr n = seg.addr(0);
      DeviceErrno.set(0);
      long wn = DeviceWrite.write(1L, n, 3L);
      check("pos.write-native", wn == 3L, "wn=" + wn);
      DeviceWrite.flushStdout();
    }

    // Worker slice write byte-identity through a real temp file channel.
    Path tmp = Files.createTempFile("b3-slice", ".bin");
    try (FileChannel ch = FileChannel.open(
        tmp, StandardOpenOption.WRITE, StandardOpenOption.READ)) {
      byte[] bytes = "hello-world".getBytes(java.nio.charset.StandardCharsets.UTF_8);
      DeviceWorker.WriteOutcome wo =
          DeviceWorker.write(DeviceWorker.Lane.OUT, ch, bytes, 6, 5);
      check("pos.worker-slice", wo.written() == 5 && wo.failure() == null,
          "written=" + wo.written() + " failure=" + wo.failure());
      ch.position(0);
      java.nio.ByteBuffer back = java.nio.ByteBuffer.allocate(5);
      int r = ch.read(back);
      String got = new String(back.array(), java.nio.charset.StandardCharsets.UTF_8);
      check("pos.worker-slice-bytes", r == 5 && got.equals("world"), "r=" + r + " got=" + got);
    } finally {
      Files.deleteIfExists(tmp);
    }

    // Fd table lifecycle mirror on never-real high fd numbers.
    PosixFdTable.noteAlias(9001, 9002);
    check("pos.table-alias-open", !PosixFdTable.isKnownClosed(9001), "9001 must read open");
    long e0 = PosixFdTable.incarnationOf(9001);
    PosixFdTable.noteClosed(9001);
    check("pos.table-closed", PosixFdTable.isKnownClosed(9001), "9001 must read closed");
    check("pos.table-epoch-bumps", PosixFdTable.incarnationOf(9001) != e0, "epoch must move");
    PosixFdTable.noteAlias(9001, 9002);
    check("pos.table-realias-open", !PosixFdTable.isKnownClosed(9001), "re-aliased must reopen");
    PosixFdTable.forgetForTest(9001);
    PosixFdTable.forgetForTest(9002);
    check("pos.table-forget", !PosixFdTable.isKnownClosed(9001)
        && PosixFdTable.incarnationOf(9001) == -1L, "forgotten fd is unknown");

    // pollReady negative-fd leg (C-identical: msecs 0 reports timeout).
    check("pos.pollready-neg", FdWaitOps.pollReady(-1L, 0L, 0L) == 0, "negative fd msecs 0");
    // pollReady huge-fd leg: unrepresentable, EBADF without a syscall.
    DeviceErrno.set(0);
    check("pos.pollready-huge", FdWaitOps.pollReady(1L << 40, 0L, 0L) == -1, "huge fd");
    check("pos.pollready-huge-errno", DeviceErrno.get() == 9, "got=" + DeviceErrno.get());
    // pollReady write-poll fd 1 via the native poll row.
    check("pos.pollready-write", FdWaitOps.pollReady(1L, 1L, 0L) == 1, "write-poll fd 1");
    // selectFallback: write direction on fd 1 is ready; negative is bad.
    check("pos.select-write", FdWaitOps.selectFallback(1, true)
        == FdWaitOps.Probe.READY, "select fd 1 write");
    check("pos.select-neg", FdWaitOps.selectFallback(-1, false)
        == FdWaitOps.Probe.BAD_FD, "select negative fd");

    // Timeout FALLBACK gates (schedulerless).
    Fiber f = bareFiber();
    check("pos.timeout-neg", TimeoutOps.enterTimeout(
        f, microsBox(-5L), new Object(), CON_INFO, CON_INFO, new Object())
        == TimeoutOps.FALLBACK, "negative micros declines");
    Object nothing = new Object();
    int st = TimeoutOps.enterTimeout(f, microsBox(0L), new Object(), CON_INFO, CON_INFO, nothing);
    check("pos.timeout-zero", st == Abi.RETURN && f.r[0] == nothing, "st=" + st);
    f.r[0] = null;
    check("pos.timeout-null-action", TimeoutOps.enterTimeout(
        f, microsBox(1000L), null, CON_INFO, CON_INFO, nothing)
        == TimeoutOps.FALLBACK, "null action declines");
    check("pos.timeout-null-queue", !TimeoutOps.hasDueFast(null), "null queue not due");
    check("pos.timeout-null-message", TimeoutOps.entryForMessage(null) == null,
        "null message");

    // Timer wheel, schedulerless: empty service is quiet; orphan handles
    // cancel LOST; live handles cancel exactly once; link/apply prune.
    TimerService svc = new TimerService(TimerService.Mode.VIRTUAL, null);
    check("pos.timer-empty-due", !svc.hasDueFast(), "empty service not due");
    check("pos.timer-empty-fire", svc.fireDue() == 0, "empty fire is 0");
    check("pos.timer-edges-empty", svc.waitEdges().isEmpty(), "no traced edges");
    svc.advanceVirtual(10);
    check("pos.timer-virtual-now", svc.now() == 10L, "now=" + svc.now());
    Fiber tf = bareFiber();
    WaitEdge oe = new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        svc, tf, 41L);
    TimerService.Handle orphan = new TimerService.Handle(41L, 0L, tf, oe);
    check("pos.timer-orphan-cancel", orphan.cancel(tf, oe) == CancelResult.LOST,
        "orphan cancel is LOST");
    orphan.afterWake(tf, oe);
    check("pos.timer-orphan-afterwake", true, "");
    try {
      orphan.link(tf, oe);
      check("pos.timer-orphan-link", false, "orphan link must refuse");
    } catch (IllegalStateException e) {
      check("pos.timer-orphan-link", true, "");
    }
    WaitEdge le = new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        svc, tf, 42L);
    TimerService.Handle live = new TimerService.Handle(svc, 42L, 500L, tf, le);
    check("pos.timer-cancel-once", svc.cancel(live), "first cancel wins");
    check("pos.timer-cancel-twice", !svc.cancel(live), "second cancel is false");
    check("pos.timer-cancel-exact-token",
        live.cancel(tf, le) == CancelResult.LOST, "settled cancel is LOST");
    check("pos.timer-cancel-foreign",
        live.cancel(bareFiber(), le) == CancelResult.LOST, "foreign fiber is LOST");
    WaitEdge le2 = new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        svc, tf, 43L);
    TimerService.Handle linked = new TimerService.Handle(svc, 43L, 600L, tf, le2);
    linked.link(tf, le2);
    check("pos.timer-link-traced", svc.waitEdges().size() == 1,
        "edges=" + svc.waitEdges().size());
    linked.afterWake(tf, le2);
    check("pos.timer-apply-prunes", svc.waitEdges().isEmpty(), "apply prunes the edge");
    TimerService svc2 = new TimerService(TimerService.Mode.VIRTUAL, null);
    WaitEdge se = new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
        svc2, tf, 44L);
    TimerService.Handle doomed = new TimerService.Handle(svc2, 44L, 700L, tf, se);
    doomed.link(tf, se);
    svc2.shutdown();
    check("pos.timer-shutdown-settles", doomed.cancelled, "shutdown settles the wait");
    check("pos.timer-shutdown-quiet", svc2.fireDue() == 0, "post-shutdown fire is 0");

    // Signal store constants and pure-profile posture.
    check("pos.sig-dfl", SignalHandlerStore.STG_SIG_DFL == -1, "DFL");
    check("pos.sig-ign", SignalHandlerStore.STG_SIG_IGN == -2, "IGN");
    check("pos.sig-err", SignalHandlerStore.STG_SIG_ERR == -3, "ERR");
    int nonblock = PosixSignalOps.oNonblock();
    check("pos.sig-nonblock", nonblock == (mac ? 0x4 : 04000), "O_NONBLOCK=" + nonblock);
    PosixSignalOps.close();
    PosixSignalOps.close();
    check("pos.sig-close-idempotent", PosixSignalOps.isDetached(), "detach latches");
  }

  // ---------------------------------------------------------------- negative

  private static void negativeLegs() {
    // Closed / negative / foreign / unadmitted fd refusals.
    FdRouteWait.FdRoute r0 = FdRouteWait.routeOrSetErrno(0L, null, null);
    check("neg.route-zero", !r0.admitted() && DeviceErrno.get() == DeviceErrno.EBADF,
        "fd 0 must EBADF");
    expectRefused("neg.poll-fd7", () -> DevicePoll.ready(7L, 0L, 0L, 0L));
    expectRefused("neg.poll-write-fd0", () -> DevicePoll.ready(0L, 1L, 0L, 0L));
    expectRefused("neg.poll-read-fd1", () -> DevicePoll.ready(1L, 0L, 0L, 0L));
    check("neg.isatty-fd7", DeviceTty.isatty(7L) == 0L, "fd 7 answers 0");
    check("neg.isatty-fd7-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "got=" + DeviceErrno.get());
    check("neg.write-fd0", DeviceWrite.write(0L, Addr.staticBytes(new byte[] {'x'}), 1L) == -1L,
        "fd 0 write is -1");
    check("neg.write-fd0-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "got=" + DeviceErrno.get());
    check("neg.write-fd7", DeviceWrite.write(7L, Addr.staticBytes(new byte[] {'x'}), 1L) == -1L,
        "fd 7 write is -1");
    Addr hello = Addr.staticBytes(new byte[] {'A', 'B', 'C'});
    expectRefused("neg.write-overrun", () -> DeviceWrite.write(1L, hello, 5L));
    expectRefused("neg.fdw-fd2", () -> FdWrite.write(2L, hello, 1L));
    expectRefused("neg.fdw-nonstatic", () -> FdWrite.write(1L, Addr.pure(0), 1L));
    expectRefused("neg.fdw-overrun", () -> FdWrite.write(1L, hello, 5L));
    try (java.nio.channels.FileChannel ch = FileChannel.open(
        Files.createTempFile("b3-neg", ".bin"),
        StandardOpenOption.WRITE)) {
      try {
        DeviceWorker.write(null, ch, new byte[1]);
        check("neg.worker-null-lane", false, "must refuse");
      } catch (IllegalArgumentException e) {
        check("neg.worker-null-lane", true, "");
      }
      byte[] b = new byte[4];
      expectRefused("neg.worker-bad-slice",
          () -> DeviceWorker.write(DeviceWorker.Lane.OUT, ch, b, 3, 2));
      expectRefused("neg.worker-neg-slice",
          () -> DeviceWorker.write(DeviceWorker.Lane.OUT, ch, b, -1, 1));
    } catch (IllegalStateException e) {
      check("neg.worker-slice-setup", false, e.getMessage());
    } catch (Throwable t) {
      check("neg.worker-slice-setup", false, t.toString());
    }
    expectRefused("neg.worker-null-channel",
        () -> DeviceWorker.write(DeviceWorker.Lane.OUT, null, new byte[1]));
    expectRefused("neg.worker-null-bytes",
        () -> DeviceWorker.write(DeviceWorker.Lane.OUT, null, null));
    expectRefused("neg.seekable-null", () -> DeviceWorker.seekable(null));
    expectRefused("neg.safe-fd7", () -> FdReadySafe.call(7L, 0L, 0L, 0L));
    try {
      FdReadySafe.tryTake(null);
      check("neg.safe-null-handle", false, "must refuse");
    } catch (NullPointerException e) {
      check("neg.safe-null-handle", true, "");
    }
    try {
      FdRouteWait.route(5L, Map.of(5L, 9L), null);
      check("neg.route-bad-dup", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg.route-bad-dup", e.getMessage().equals("dup target is not 1 or 2: 9"),
          e.getMessage());
    }
    try {
      FdRouteWait.validateDupMap(Map.of(1L, 1L));
      check("neg.dupmap-std-key", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg.dupmap-std-key", true, "");
    }
    try {
      FdRouteWait.validateDupMap(Map.of(3L, 3L));
      check("neg.dupmap-bad-target", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg.dupmap-bad-target", true, "");
    }

    // Storage-slice refusals (no syscall, errno untouched).
    DeviceErrno.set(60606);
    expectRefused("neg.slice-null", () -> PosixFdOps.read(3L, null, 1L));
    expectRefused("neg.slice-static", () -> PosixFdOps.read(3L, hello, 1L));
    expectRefused("neg.slice-huge-fd", () -> PosixFdOps.read(1L << 40, null, 1L));
    expectRefused("neg.slice-whence", () -> PosixFdOps.lseek(3L, 0L, 1L << 40));
    expectRefused("neg.slice-close-huge", () -> PosixFdOps.close(1L << 40));
    check("neg.slice-errno-untouched", DeviceErrno.get() == 60606, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr n = seg.addr(0);
      expectRefused("neg.slice-overrun", () -> PosixFdOps.read(3L, n, 9L));
    }

    // Signal pure-profile refusals.
    expectRefused("neg.sig-install-pure", () -> PosixSignalOps.install(2, -1));
    expectRefused("neg.sig-pipe-pure", () -> PosixSignalOps.pipeReadFd());

    // Timeout entry gates (schedulerless).
    Fiber f = bareFiber();
    check("neg.timeout-no-info", TimeoutOps.enterTimeout(
        f, microsBox(1000L), new Object(), CON_INFO, null, new Object())
        == TimeoutOps.FALLBACK, "null Just declines");
    check("neg.timeout-no-nothing-info", TimeoutOps.enterTimeout(
        f, microsBox(0L), new Object(), CON_INFO, CON_INFO, null)
        == TimeoutOps.FALLBACK, "null Nothing declines");
    check("neg.timeout-non-con", TimeoutOps.enterTimeout(
        f, new Object(), new Object(), CON_INFO, CON_INFO, new Object())
        == TimeoutOps.FALLBACK, "non-Con declines");

    // Timer arm gate: null fiber refuses loudly (no scheduler needed).
    TimerService svc = new TimerService(TimerService.Mode.VIRTUAL, null);
    try {
      svc.arm(null, 10L);
      check("neg.timer-null-fiber", false, "must refuse");
    } catch (NullPointerException e) {
      check("neg.timer-null-fiber", true, "");
    }
    TimerService.Handle orphan2 = new TimerService.Handle(
        98L, 0L, bareFiber(),
        new WaitEdge(WaitEdge.Kind.TIMER, WaitEdge.EdgeClass.RESOURCE_TO_WAITER,
            svc, bareFiber(), 98L));
    check("neg.timer-foreign-token",
        orphan2.cancel(bareFiber(), new Object()) == CancelResult.LOST,
        "foreign token is LOST");
  }
}
