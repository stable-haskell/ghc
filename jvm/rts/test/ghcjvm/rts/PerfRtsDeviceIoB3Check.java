// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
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
 * B3 JVM RTS Device &amp; FdWait hot-path check (P0
 * {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only the eight owned Device/FdWait files change,
 * plus this check): cold refusal/diagnostic string builders stay out of the
 * hot entries so every owned method fits C2 {@code FreqInlineSize} (325 B)
 * with zero string concatenation on the hot entries; the STATIC payload leg
 * returns the validated suffix directly (one copy per write instead of
 * two); the buffered native-segment fd-1 sink copies straight into the
 * stdout buffer (no per-piece temporary); the safe-poll {@code ready}
 * entry skips the {@code Outcome}/{@code PollHandle} records.
 *
 * <p>Pure allocation cuts with identical contracts: same errno
 * get/set/preserve rules, same masking behavior (no interrupt API is
 * touched anywhere on these paths), same fd routing and expiry rules, same
 * {@code poll(2)}/{@code select(2)} observation discipline, same refusal
 * classes and byte-identical messages, same coalescing flush/bypass rules
 * (INV-RTS-001..004, INV-FFI-001/002, INV-STACK-001..005). No new flags, no
 * benchmark, symbol, or posture special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every owned method stays under C2 {@code FreqInlineSize}
 *   (325 B, real {@code .class} bytes); every hot entry carries zero
 *   string concatenation; the B3 outline/fusion shape exists only with the
 *   slice (reflective legs fail pre-slice); the errno get/set fast path
 *   allocates nothing;
 *   <li>positive (+): errno constants and fiber/host-cell round-trips,
 *   bound-threads row, write-poll parity with errno preservation, STATIC
 *   suffix-offset and NATIVE accepted counts with errno preservation, the
 *   coalescing gate (buffered issues no native write, bypass stays
 *   direct), the fused native-segment sink, safe-poll split parity,
 *   the fd routing matrix, and native poll/select observations;
 *   <li>negative (-): bad-fd/overrun/closed-owner/wrong-profile/null
 *   refusals on every owned entry with the exact pre-slice classes and
 *   messages, in every mode including ambient {@code allowUserFfi}
 *   (JIT and {@code -Xint}).
 * </ul>
 *
 * <p>General-purpose: synthetic fibers, segments, and small writes only, no
 * workload identity. None of the eight owned files reads
 * {@code ghcjvm.allowUserFfi} (or any flag besides the platform
 * {@code os.name} selection in {@link DeviceErrno}), so every leg below is
 * flag-independent by construction; the {@code ffi} / {@code ffi-xint}
 * lanes of the triad prove the identical verdicts under ambient
 * {@code -Dghcjvm.allowUserFfi=true} instead of the probe mutating global
 * state. Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-rts-device-io-b3-cases ok}.
 */
public final class PerfRtsDeviceIoB3Check {
  private PerfRtsDeviceIoB3Check() {}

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

  private static void expectRefusedMsg(String name, String exact, Runnable r) {
    try {
      r.run();
    } catch (IllegalStateException e) {
      check(name, exact.equals(e.getMessage()), "got: " + e.getMessage());
      return;
    } catch (Throwable t) {
      check(name, false, "wrong type: " + t);
      return;
    }
    check(name, false, "did not refuse");
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  /**
   * Whether the runtime is interpreted ({@code -Xint}): allocation and
   * timing legs skip there (pinned by the default-mode run), mirroring the
   * B3 ThreadOps discipline. Reads only the pre-existing
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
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
    System.out.println("perf-rts-device-io-b3-cases ok: " + passed);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfRtsDeviceIoB3Check"
        : "FAIL PerfRtsDeviceIoB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- regression:
  // C2/Graal inline budgets over real .class bytes

  private static final String[] OWNED = {
    "ghcjvm.rts.DeviceErrno",
    "ghcjvm.rts.DevicePoll",
    "ghcjvm.rts.DeviceThreads",
    "ghcjvm.rts.DeviceWrite",
    "ghcjvm.rts.FdReadySafe",
    "ghcjvm.rts.FdRouteWait",
    "ghcjvm.rts.FdWaitOps",
    "ghcjvm.rts.FdWrite",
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
    {"ghcjvm.rts.DeviceErrno", "get"},
    {"ghcjvm.rts.DeviceErrno", "set"},
    {"ghcjvm.rts.DeviceErrno", "carrierCell"},
    {"ghcjvm.rts.DeviceErrno", "getBound"},
    {"ghcjvm.rts.DeviceErrno", "setBound"},
    {"ghcjvm.rts.DeviceErrno", "swapBound"},
    {"ghcjvm.rts.DeviceErrno", "bindFiber"},
    {"ghcjvm.rts.DeviceErrno", "unbindFiber"},
    {"ghcjvm.rts.DeviceErrno", "pinCarrierCell"},
    {"ghcjvm.rts.DeviceErrno", "pinnedGet"},
    {"ghcjvm.rts.DeviceErrno", "pinnedSet"},
    {"ghcjvm.rts.DeviceErrno", "pinnedGetBound"},
    {"ghcjvm.rts.DeviceErrno", "pinnedSetBound"},
    {"ghcjvm.rts.DevicePoll", "ready"},
    {"ghcjvm.rts.DeviceThreads", "boundThreads"},
    {"ghcjvm.rts.DeviceWrite", "write"},
    {"ghcjvm.rts.DeviceWrite", "payload"},
    {"ghcjvm.rts.DeviceWrite", "writeStdout"},
    {"ghcjvm.rts.DeviceWrite", "writeStdoutNative"},
    {"ghcjvm.rts.DeviceWrite", "directWrite1"},
    {"ghcjvm.rts.DeviceWrite", "flushLocked"},
    {"ghcjvm.rts.DeviceWrite", "bufferStdoutLocked"},
    {"ghcjvm.rts.DeviceWrite", "bufferingStdout"},
    {"ghcjvm.rts.FdReadySafe", "ready"},
    {"ghcjvm.rts.FdReadySafe", "call"},
    {"ghcjvm.rts.FdReadySafe", "submitPoll"},
    {"ghcjvm.rts.FdReadySafe", "tryTake"},
    {"ghcjvm.rts.FdReadySafe", "awaitPermit"},
    {"ghcjvm.rts.FdRouteWait", "route"},
    {"ghcjvm.rts.FdRouteWait", "routeOrSetErrno"},
    {"ghcjvm.rts.FdRouteWait", "driveRoot"},
    {"ghcjvm.rts.FdRouteWait", "isStdWriteFd"},
    {"ghcjvm.rts.FdRouteWait", "workerLane"},
    {"ghcjvm.rts.FdWrite", "write"},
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
      check(name, true, "");
    } catch (NoSuchMethodException e) {
      check(name, false, "missing " + cls.getSimpleName() + "#" + method);
    }
  }

  private static void shapeLegs() throws Exception {
    Class<?> devw = Class.forName("ghcjvm.rts.DeviceWrite");
    // The fused native-segment sink: the buffered entry plus its direct
    // fallback exist only with this slice (the old loop rode per-piece
    // writeStdout calls with a per-piece temporary).
    present("shape-devw-native-direct", devw, "writeStdoutNativeDirect",
        java.lang.foreign.MemorySegment.class, long.class);
    // The I/O hot-path cold outline shape the slice preserves.
    present("shape-poll-refuse-fd", Class.forName("ghcjvm.rts.DevicePoll"), "refusePollFd",
        long.class);
    present("shape-poll-refuse-read", Class.forName("ghcjvm.rts.DevicePoll"), "refusePollRead",
        long.class);
    present("shape-fdw-refuse-fd", Class.forName("ghcjvm.rts.FdWrite"), "refuseWriteFd", long.class);
    present("shape-devw-refuse-overrun", devw, "refuseStaticOverrun", long.class, int.class);
    present("shape-devw-refuse-seg-overrun", devw, "refuseSegmentOverrun", long.class, long.class);
    present("shape-route-bad-dup", Class.forName("ghcjvm.rts.FdRouteWait"), "refuseBadDupTarget",
        long.class);
    Class<?> wait = Class.forName("ghcjvm.rts.FdWaitOps");
    present("shape-wait-block", wait, "blockWaitOn", Fiber.class, int.class, boolean.class);
    present("shape-ready-block", wait, "blockFdReadySafe",
        Fiber.class, int.class, long.class, long.class);
    present("shape-run-snapshot", wait, "snapshotLive");
    present("shape-poll-loop", wait, "pollReadyLoop",
        int.class, long.class, boolean.class, long.class, long.class);
    present("shape-classify-poll", wait, "classifyPoll",
        int.class, java.lang.foreign.MemorySegment.class,
        java.lang.foreign.MemorySegment.class, int.class, boolean.class, boolean.class);
    present("shape-classify-select", wait, "classifySelect",
        int.class, java.lang.foreign.MemorySegment.class,
        java.lang.foreign.MemorySegment.class, int.class, byte.class, int.class);
  }

  // -------------------------------------------- regression: zero allocation
  // on the errno fast path

  private static void zeroAllocLegs() {
    if (interpretedMode()) {
      skip("zero-errno-final", "interpreter allocates; pinned by default mode");
      skip("zero-errno-zero-alloc", "interpreter allocates; pinned by default mode");
      return;
    }
    // Warmup: settle stripe caches and the ThreadLocal cell so the
    // measured windows observe steady-state protocol allocation only.
    for (int i = 0; i < 30_000; i++) {
      DeviceErrno.set(i & 0xFF);
      if (DeviceErrno.get() != (i & 0xFF)) {
        check("zero-errno-roundtrip", false, "i=" + i);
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
          check("zero-errno-final", false, "w=" + w + " i=" + i);
          return;
        }
      }
      deltas[w] = MX.getThreadAllocatedBytes(tid) - a0;
    }
    DeviceErrno.set(0);
    check("zero-errno-final", true, "");
    long min = Math.min(deltas[0], Math.min(deltas[1], deltas[2]));
    check("zero-errno-zero-alloc", min == 0,
        "deltas=" + deltas[0] + "/" + deltas[1] + "/" + deltas[2]);
  }

  // ---------------------------------------------------------------- positive

  private static void positiveLegs() throws Exception {
    // Errno constants and round-trip (unbound carrier: host cell).
    check("pos-errno-ebadf", DeviceErrno.EBADF == 9, "EBADF=" + DeviceErrno.EBADF);
    check("pos-errno-eintr", DeviceErrno.EINTR == 4, "EINTR=" + DeviceErrno.EINTR);
    check("pos-errno-epipe", DeviceErrno.EPIPE == 32, "EPIPE=" + DeviceErrno.EPIPE);
    check("pos-errno-eio", DeviceErrno.EIO == 5, "EIO=" + DeviceErrno.EIO);
    check("pos-errno-einval", DeviceErrno.EINVAL == 22, "EINVAL=" + DeviceErrno.EINVAL);
    check("pos-errno-enxio", DeviceErrno.ENXIO == 6, "ENXIO=" + DeviceErrno.ENXIO);
    check("pos-errno-efbig", DeviceErrno.EFBIG == 27, "EFBIG=" + DeviceErrno.EFBIG);
    check("pos-errno-enospc", DeviceErrno.ENOSPC == 28, "ENOSPC=" + DeviceErrno.ENOSPC);
    check("pos-errno-enotty", DeviceErrno.ENOTTY == 25, "ENOTTY=" + DeviceErrno.ENOTTY);
    boolean mac = System.getProperty("os.name", "").startsWith("Mac");
    check("pos-errno-eagain", DeviceErrno.EAGAIN == (mac ? 35 : 11),
        "EAGAIN=" + DeviceErrno.EAGAIN);
    DeviceErrno.set(4242);
    check("pos-errno-roundtrip", DeviceErrno.get() == 4242, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // Bound fiber cell: the fiber's errno is isolated from the host cell.
    Fiber f = bareFiber();
    DeviceErrno.set(111);
    Fiber prev = DeviceErrno.bindFiber(f);
    check("pos-errno-bind-prev", prev == null, "unbound carrier binds null prev");
    DeviceErrno.set(222);
    check("pos-errno-fiber-cell", DeviceErrno.get() == 222, "got=" + DeviceErrno.get());
    check("pos-errno-fiber-field", f.deviceErrno == 222, "field=" + f.deviceErrno);
    DeviceErrno.unbindFiber(prev);
    check("pos-errno-host-cell", DeviceErrno.get() == 111, "got=" + DeviceErrno.get());
    // Single-probe swap/pin discipline: same cells, one probe.
    Fiber prev2 = DeviceErrno.swapBound(f);
    check("pos-errno-swap-prev", prev2 == null, "swap binds null prev");
    check("pos-errno-swap-cell", DeviceErrno.pinnedGet(DeviceErrno.pinCarrierCell()) == 222,
        "pinned mismatch");
    Object pin = DeviceErrno.pinCarrierCell();
    DeviceErrno.pinnedSet(pin, 333);
    check("pos-errno-pinned-set", DeviceErrno.get() == 333, "got=" + DeviceErrno.get());
    check("pos-errno-pinned-bound", DeviceErrno.pinnedGetBound(pin) == f, "bound drift");
    DeviceErrno.pinnedSetBound(pin, null);
    check("pos-errno-pinned-unbind", DeviceErrno.getBound() == null, "still bound");
    check("pos-errno-pinned-host", DeviceErrno.get() == 111, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // Bound-threads row: the threaded profile.
    check("pos-bound-threads", DeviceThreads.boundThreads(), "must answer true");

    // Write-poll parity: fd 1/2 writable answers 1 immediately, errno kept.
    DeviceErrno.set(777);
    check("pos-poll-write-fd1", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L, "write-poll fd 1");
    check("pos-poll-write-fd2", DevicePoll.ready(2L, 1L, 0L, 0L) == 1L, "write-poll fd 2");
    check("pos-poll-preserves-errno", DeviceErrno.get() == 777, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // DeviceWrite: zero-count write preserves errno and emits nothing.
    Addr hello = Addr.staticBytes(new byte[] {'B', '3'});
    DeviceErrno.set(31337);
    check("pos-write-zero", DeviceWrite.write(1L, hello, 0L) == 0L, "zero write");
    check("pos-write-zero-errno", DeviceErrno.get() == 31337, "got=" + DeviceErrno.get());
    // One small live write through the coalesced fd-1 sink (accepted
    // count, errno preserved); flushed so no bytes leak into later legs.
    long w = DeviceWrite.write(1L, hello, 2L);
    check("pos-write-live", w == 2L, "w=" + w);
    check("pos-write-live-errno", DeviceErrno.get() == 31337, "got=" + DeviceErrno.get());
    DeviceWrite.flushStdout();
    DeviceErrno.set(0);
    // Suffix-offset write (H2a fix H2-1): the count runs from the token,
    // so the fused suffix return keeps the exact accepted prefix.
    Addr off = hello.plus(1L);
    long wo = DeviceWrite.write(1L, off, 1L);
    check("pos-write-suffix", wo == 1L, "wo=" + wo);
    DeviceWrite.flushStdout();

    // NATIVE payload leg (bulk segment copy): same accepted count.
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.segment().set(ValueLayout.JAVA_BYTE, 0, (byte) 'N');
      seg.segment().set(ValueLayout.JAVA_BYTE, 1, (byte) 'A');
      seg.segment().set(ValueLayout.JAVA_BYTE, 2, (byte) 'T');
      Addr n = seg.addr(0);
      DeviceErrno.set(0);
      long wn = DeviceWrite.write(1L, n, 3L);
      check("pos-write-native", wn == 3L, "wn=" + wn);
      DeviceWrite.flushStdout();
      // Fused native-segment sink: buffered, so the full count is
      // accepted with no native write yet.
      DeviceWrite.resetStdoutForTests();
      DeviceWrite.setStdoutBufferForTests(true);
      try {
        long wns = DeviceWrite.writeStdoutNative(seg.segment(), 3L);
        check("pos-write-native-sink", wns == 3L, "wns=" + wns);
        check("pos-write-native-coalesced", DeviceWrite.directWriteCountForTests() == 0L,
            "count=" + DeviceWrite.directWriteCountForTests());
        DeviceWrite.flushStdout();
      } finally {
        DeviceWrite.resetStdoutForTests();
      }
    }

    // Coalescing gate: forced buffering issues no native write for small
    // writes; forced passthrough issues exactly one.
    DeviceWrite.resetStdoutForTests();
    DeviceWrite.setStdoutBufferForTests(true);
    try {
      long wb = DeviceWrite.write(1L, hello, 2L);
      check("pos-coalesce-accepted", wb == 2L, "wb=" + wb);
      check("pos-coalesce-no-native", DeviceWrite.directWriteCountForTests() == 0L,
          "count=" + DeviceWrite.directWriteCountForTests());
      DeviceWrite.flushStdout();
    } finally {
      DeviceWrite.resetStdoutForTests();
    }
    DeviceWrite.setStdoutBufferForTests(false);
    try {
      long wd = DeviceWrite.write(1L, hello, 2L);
      check("pos-passthrough-accepted", wd == 2L, "wd=" + wd);
      check("pos-passthrough-direct", DeviceWrite.directWriteCountForTests() == 1L,
          "count=" + DeviceWrite.directWriteCountForTests());
      DeviceWrite.flushStdout();
    } finally {
      DeviceWrite.resetStdoutForTests();
    }
    DeviceErrno.set(0);

    // FdWrite fd-1 STATIC row: accepted count, errno row records 0.
    long fw = FdWrite.write(1L, hello, 2L);
    check("pos-fdw-live", fw == 2L, "fw=" + fw);
    check("pos-fdw-errno", FdWrite.errno() == 0, "errno=" + FdWrite.errno());

    // Safe-poll split API on write-poll fd 1 (immediate, errno untouched).
    DeviceErrno.set(555);
    FdReadySafe.Outcome o = FdReadySafe.call(1L, 1L, 0L, 0L);
    check("pos-safe-call", o.answer() == 1L && o.errno() == 0, String.valueOf(o));
    check("pos-safe-call-errno", DeviceErrno.get() == 555, "got=" + DeviceErrno.get());
    FdReadySafe.PollHandle h = FdReadySafe.submitPoll(1L, 1L, 0L, 0L);
    FdReadySafe.Outcome t = FdReadySafe.tryTake(h);
    if (t == null) {
      t = FdReadySafe.awaitPermit(h);
    }
    check("pos-safe-split", t.answer() == 1L, String.valueOf(t));
    check("pos-safe-ready", FdReadySafe.ready(1L, 1L, 0L, 0L) == 1L, "safe ready fd 1");
    check("pos-safe-ready-errno", DeviceErrno.get() == 555, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // Fd routing matrix.
    check("pos-route-stdout",
        FdRouteWait.route(1L, null, null).admitted()
            && FdRouteWait.route(1L, null, null).lane() == FdRouteWait.FdLane.OUT,
        "fd 1 must route OUT");
    check("pos-route-stderr",
        FdRouteWait.route(2L, null, null).admitted()
            && FdRouteWait.route(2L, null, null).lane() == FdRouteWait.FdLane.ERR,
        "fd 2 must route ERR");
    Map<Long, Long> dups = new HashMap<>();
    dups.put(3L, 1L);
    dups.put(4L, 2L);
    check("pos-route-dup-out",
        FdRouteWait.route(3L, dups, null).admitted()
            && FdRouteWait.route(3L, dups, null).lane() == FdRouteWait.FdLane.OUT,
        "admitted dup 3 must route OUT");
    check("pos-route-dup-err",
        FdRouteWait.route(4L, dups, null).admitted()
            && FdRouteWait.route(4L, dups, null).lane() == FdRouteWait.FdLane.ERR,
        "admitted dup 4 must route ERR");
    check("pos-route-reject-zero", !FdRouteWait.route(0L, dups, null).admitted(),
        "fd 0 must reject");
    check("pos-route-reject-neg", !FdRouteWait.route(-1L, dups, null).admitted(),
        "fd -1 must reject");
    check("pos-route-reject-foreign", !FdRouteWait.route(7L, dups, null).admitted(),
        "unadmitted fd 7 must reject");
    Set<Long> closed = new HashSet<>();
    closed.add(3L);
    check("pos-route-closed-dup", !FdRouteWait.route(3L, dups, closed).admitted(),
        "closed dup 3 must reject");
    check("pos-route-closed-std-open-dup",
        FdRouteWait.route(1L, dups, closed).admitted(), "closing dup 3 must not close fd 1");
    check("pos-route-worker-out",
        FdRouteWait.workerLane(FdRouteWait.FdLane.OUT) == DeviceWorker.Lane.OUT,
        "OUT must map to the OUT lane");
    check("pos-route-worker-err",
        FdRouteWait.workerLane(FdRouteWait.FdLane.ERR) == DeviceWorker.Lane.ERR,
        "ERR must map to the ERR lane");
    check("pos-route-is-std", FdRouteWait.isStdWriteFd(1L) && FdRouteWait.isStdWriteFd(2L)
        && !FdRouteWait.isStdWriteFd(3L), "std predicate");
    FdRouteWait.validateDupMap(dups);
    check("pos-route-validate-ok", true, "");

    // pollReady negative-fd leg (C-identical: msecs 0 reports timeout).
    check("pos-pollready-neg", FdWaitOps.pollReady(-1L, 0L, 0L) == 0, "negative fd msecs 0");
    // pollReady huge-fd leg: unrepresentable, EBADF without a syscall.
    DeviceErrno.set(0);
    check("pos-pollready-huge", FdWaitOps.pollReady(1L << 40, 0L, 0L) == -1, "huge fd");
    check("pos-pollready-huge-errno", DeviceErrno.get() == 9, "got=" + DeviceErrno.get());
    // pollReady write-poll fd 1 via the native poll row.
    check("pos-pollready-write", FdWaitOps.pollReady(1L, 1L, 0L) == 1, "write-poll fd 1");
    // selectFallback: write direction on fd 1 is ready; negative is bad.
    check("pos-select-write", FdWaitOps.selectFallback(1, true)
        == FdWaitOps.Probe.READY, "select fd 1 write");
    check("pos-select-neg", FdWaitOps.selectFallback(-1, false)
        == FdWaitOps.Probe.BAD_FD, "select negative fd");
  }

  // ---------------------------------------------------------------- negative

  private static void negativeLegs() {
    // Closed / unadmitted fd routing fails closed to EBADF.
    FdRouteWait.FdRoute r0 = FdRouteWait.routeOrSetErrno(0L, null, null);
    check("neg-route-zero", !r0.admitted() && DeviceErrno.get() == DeviceErrno.EBADF,
        "fd 0 must EBADF");
    // Poll direction/fd refusals carry the exact pre-slice messages.
    expectRefusedMsg("neg-poll-fd7", "REFUSED: fdReady fd 7 is not 0, 1 or 2",
        () -> DevicePoll.ready(7L, 0L, 0L, 0L));
    expectRefusedMsg("neg-poll-write-fd0", "REFUSED: fdReady write-poll of fd 0 is not this row",
        () -> DevicePoll.ready(0L, 1L, 0L, 0L));
    expectRefusedMsg("neg-poll-read-fd1", "REFUSED: fdReady read-poll of fd 1 is not this row",
        () -> DevicePoll.ready(1L, 0L, 0L, 0L));
    // Write fd refusals: -1 with EBADF, errno recorded.
    Addr xyz = Addr.staticBytes(new byte[] {'x'});
    check("neg-write-fd0", DeviceWrite.write(0L, xyz, 1L) == -1L, "fd 0 write is -1");
    check("neg-write-fd0-errno", DeviceErrno.get() == DeviceErrno.EBADF,
        "got=" + DeviceErrno.get());
    check("neg-write-fd7", DeviceWrite.write(7L, xyz, 1L) == -1L, "fd 7 write is -1");
    Addr hello = Addr.staticBytes(new byte[] {'A', 'B', 'C'});
    expectRefusedMsg("neg-write-overrun", "REFUSED: write count 5 past payload of 3",
        () -> DeviceWrite.write(1L, hello, 5L));
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr n = seg.addr(0);
      expectRefusedMsg("neg-write-seg-overrun", "REFUSED: write count 9 past segment of 8",
          () -> DeviceWrite.write(1L, n, 9L));
    }
    NativeSegment shut = new NativeSegment(8);
    Addr stale = shut.addr(0);
    shut.close();
    expectRefusedMsg("neg-write-closed-owner",
        "REFUSED: write native Addr owner closed or missing",
        () -> DeviceWrite.write(1L, stale, 1L));
    expectRefusedMsg("neg-write-bad-profile",
        "REFUSED: write address is not a STATIC or NATIVE Addr",
        () -> DeviceWrite.write(1L, Addr.pure(0), 1L));
    // FdWrite row refusals carry the exact pre-slice messages.
    expectRefusedMsg("neg-fdw-fd2", "REFUSED: write fd 2 is not 1",
        () -> FdWrite.write(2L, hello, 1L));
    expectRefusedMsg("neg-fdw-nonstatic", "REFUSED: write address is not a STATIC Addr",
        () -> FdWrite.write(1L, Addr.pure(0), 1L));
    expectRefusedMsg("neg-fdw-overrun", "REFUSED: write count 5 past payload of 3",
        () -> FdWrite.write(1L, hello, 5L));
    // Safe-poll refusals transfer the inline row's faults loudly.
    expectRefused("neg-safe-fd7", () -> FdReadySafe.call(7L, 0L, 0L, 0L));
    expectRefused("neg-safe-ready-fd7", () -> FdReadySafe.ready(7L, 0L, 0L, 0L));
    try {
      FdReadySafe.tryTake(null);
      check("neg-safe-null-handle", false, "must refuse");
    } catch (NullPointerException e) {
      check("neg-safe-null-handle", true, "");
    }
    // Fd routing misconfiguration is loud; unadmitted input fails closed.
    try {
      FdRouteWait.route(5L, Map.of(5L, 9L), null);
      check("neg-route-bad-dup", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-route-bad-dup", "dup target is not 1 or 2: 9".equals(e.getMessage()),
          e.getMessage());
    }
    try {
      FdRouteWait.validateDupMap(Map.of(1L, 1L));
      check("neg-dupmap-std-key", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-dupmap-std-key", true, "");
    }
    try {
      FdRouteWait.validateDupMap(Map.of(3L, 3L));
      check("neg-dupmap-bad-target", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-dupmap-bad-target", true, "");
    }
    Map<Long, Long> nullKey = new HashMap<>();
    nullKey.put(null, 1L);
    try {
      FdRouteWait.validateDupMap(nullKey);
      check("neg-dupmap-null-key", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-dupmap-null-key", true, "");
    }
    try {
      FdRouteWait.workerLane(null);
      check("neg-worker-lane-null", false, "must refuse");
    } catch (IllegalArgumentException e) {
      check("neg-worker-lane-null", true, "");
    }
    // Fd-wait fiber gate: null fibers refuse loudly, never silently.
    try {
      FdWaitOps.waitRead(null, 1L);
      check("neg-wait-null-fiber", false, "must refuse");
    } catch (NullPointerException e) {
      check("neg-wait-null-fiber", "FdWaitOps fiber".equals(e.getMessage()), e.getMessage());
    }
    try {
      FdWaitOps.fdReadySafe(null, 1L, 1L, 0L);
      check("neg-fdready-null-fiber", false, "must refuse");
    } catch (NullPointerException e) {
      check("neg-fdready-null-fiber", "FdWaitOps fiber".equals(e.getMessage()), e.getMessage());
    }
    // Worker slice bounds refuse loudly (no channel is touched first).
    try (FileChannel ch = FileChannel.open(
        Files.createTempFile("b3-neg", ".bin"), StandardOpenOption.WRITE)) {
      byte[] b = new byte[4];
      expectRefused("neg-worker-bad-slice",
          () -> DeviceWorker.write(DeviceWorker.Lane.OUT, ch, b, 3, 2));
    } catch (IllegalStateException e) {
      check("neg-worker-slice-setup", false, e.getMessage());
    } catch (Throwable t) {
      check("neg-worker-slice-setup", false, t.toString());
    }
  }
}
