// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 check for the {@code perf-rts-posix-io-b3} slice (Goal 0005
 * {@code perf-parity-100pct}).
 *
 * <p>High-impact, 100% general-purpose B3 costs removed from the sixteen
 * owned POSIX fd/device/signal/wait sources (INV-QUAL-006: no benchmark,
 * symbol, workload, or posture names anywhere):
 *
 * <ul>
 *   <li>{@link PosixFdOps}: the lifted-cell probe labels are precomputed
 *       enum constants (no per-call {@code "PosixFdOps " + what}
 *       concatenation on the {@code read}/{@code write} entries), and the
 *       probe itself runs only when a lifted table is installed (skipped
 *       calls provably refused nothing: the shared probe returns at its
 *       own identical fast guard).</li>
 *   <li>{@link PosixTermOps}: the six downcall facades reuse one
 *       carrier-thread-local errno capture segment (no per-call confined
 *       arena, mirroring {@link PosixFdOps}); span/output validators take
 *       op/what separately so success paths build no label strings.</li>
 *   <li>{@link PosixFdTable}: one shared box per fd number per mutation
 *       or closed-bit probe (was up to four boxes per close); the
 *       closed-bit read is one fused open-then-seen probe.</li>
 *   <li>{@link DeviceTty}: the production {@code /proc/self/fd} directory
 *       is resolved once (was once per {@code isatty} probe).</li>
 *   <li>{@link PosixStatFieldsOps}: the Darwin-only gate is a reference
 *       comparison against the pinned instance (no per-call name scan).</li>
 *   <li>Anchors (already minimal, pinned only): {@link DeviceErrno}
 *       stripe-cell get/set, {@link DevicePoll#ready} cold refusals,
 *       {@link DeviceWorker} slice writes, {@link DeviceWrite} fd-first
 *       dispatch with cold payload refusals, {@link FdReadySafe#ready}
 *       record-free safe polls, {@link FdRouteWait#route} box-shared dup
 *       routing, {@link FdWrite#write} cold refusals, {@link FdWaitOps}
 *       out-of-line bind/classify phases, {@link PosixSignalOps} recomputed
 *       (never cached) {@code o*} gates, {@link DeviceLocale} six-byte
 *       codeset clone, {@link DeviceThreads} constant row.</li>
 * </ul>
 *
 * <p>Every hot method stays {@code <= 325} B of HotSpot C2 {@code
 * FreqInlineSize} bytecode, measured from the compiled class bytes.
 * Locking, fences, errno get/set/preserve rules, fd routing and expiry,
 * poll/select observation discipline, masking (no interrupt API is touched
 * anywhere on these paths), and refusal classes and messages are unchanged
 * (INV-RTS-001/002/004, INV-FFI-001/002, INV-STACK-001..005). See Note
 * [B3 Posix IO Inline Budget] in {@link PosixFdOps}.
 *
 * <p>INV-QUAL-007 triad mapping (legs live in this harness, asserted by
 * {@code tests/bench/test_perf_rts_posix_io_b3_triad.py}):
 *
 * <ul>
 *   <li>regression: the structural repair-site pins (precomputed labels,
 *       thread-local capture state, split span validators, cold target
 *       refusal, single-box table probes, cached fd-dir path, identity
 *       Darwin gate) and the C2 budget pins (every hot method {@code <=
 *       325} B).</li>
 *   <li>positive (+): errno constants and fiber/host-cell round-trips,
 *       locale bytes, bound-threads row, write-poll parity with errno
 *       preservation, terminal-target rules, fd routing matrix and errno
 *       contract, root-drive classification, table alias/close/epoch
 *       lifecycle, stat field layouts and file-type bits, termios/stat
 *       constants and memory rows, the errno-for mapping, safe-poll
 *       parity, and ns/op timing.</li>
 *   <li>negative (-): null/foreign/mismatched/overrun/closed inputs fail
 *       closed with the exact pre-slice classes and messages, and CLI
 *       misuse is refused.</li>
 * </ul>
 *
 * <p>CLI modes: no arguments run the full suite; one leg-group name runs
 * that group ({@code sizes}, {@code reg}, {@code pos}, {@code neg},
 * {@code timing}); any other argument list is refused with exit code 2.
 * The timing group scales down under {@code -Xint}.
 */
public final class PerfRtsPosixIoB3Check {
  private PerfRtsPosixIoB3Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name);
    }
  }

  private static void expectThrow(String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t));
      return;
    }
    check(name, false);
  }

  private static void expectThrowMsg(
      String name, Class<? extends Throwable> want, String snippet, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t) && t.getMessage() != null && t.getMessage().contains(snippet));
      return;
    }
    check(name, false);
  }

  private static boolean isXint() {
    for (String arg : java.lang.management.ManagementFactory.getRuntimeMXBean()
        .getInputArguments()) {
      if (arg.equals("-Xint")) {
        return true;
      }
    }
    return false;
  }

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + cls.getName());
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes()
              : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + cls.getName() + "#" + name);
    }
    return best;
  }

  public static void main(String[] argv) throws Exception {
    if (argv.length == 0) {
      sizesLeg();
      regLeg();
      posLeg();
      negLeg();
      timingLeg();
    } else if (argv.length == 1) {
      switch (argv[0]) {
        case "sizes" -> sizesLeg();
        case "reg" -> regLeg();
        case "pos" -> posLeg();
        case "neg" -> negLeg();
        case "timing" -> timingLeg();
        default -> {
          System.out.println("usage: PerfRtsPosixIoB3Check [sizes|reg|pos|neg|timing]");
          System.exit(2);
        }
      }
    } else {
      System.out.println("usage: PerfRtsPosixIoB3Check [sizes|reg|pos|neg|timing]");
      System.exit(2);
    }
    if (failures == 0) {
      System.out.println("ok perf-rts-posix-io-b3-triad (" + checks + " checks)");
    }
    System.exit(failures == 0 ? 0 : 1);
  }

  /**
   * Hot fast-path methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes. Cold outlines
   * (refusal builders, slow resize paths, unknown-platform faults) are
   * deliberately excluded: they run once per cold trajectory and must
   * never bloat the hot entries. See Note [B3 Posix IO Inline Budget] in
   * {@link PosixFdOps}.
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.DeviceErrno", "carrierCell", "b3-code-errno-cell"},
    {"ghcjvm.rts.DeviceErrno", "get", "b3-code-errno-get"},
    {"ghcjvm.rts.DeviceErrno", "set", "b3-code-errno-set"},
    {"ghcjvm.rts.DeviceErrno", "getBound", "b3-code-errno-getBound"},
    {"ghcjvm.rts.DeviceErrno", "setBound", "b3-code-errno-setBound"},
    {"ghcjvm.rts.DeviceErrno", "swapBound", "b3-code-errno-swap"},
    {"ghcjvm.rts.DeviceErrno", "bindFiber", "b3-code-errno-bind"},
    {"ghcjvm.rts.DeviceErrno", "unbindFiber", "b3-code-errno-unbind"},
    {"ghcjvm.rts.DeviceErrno", "pinCarrierCell", "b3-code-errno-pin"},
    {"ghcjvm.rts.DeviceErrno", "pinnedGet", "b3-code-errno-pinnedGet"},
    {"ghcjvm.rts.DeviceErrno", "pinnedSet", "b3-code-errno-pinnedSet"},
    {"ghcjvm.rts.DevicePoll", "ready", "b3-code-poll-ready"},
    {"ghcjvm.rts.DevicePoll", "deadlineAfter", "b3-code-poll-deadline"},
    {"ghcjvm.rts.DeviceTty", "isatty", "b3-code-tty-isatty"},
    {"ghcjvm.rts.DeviceTty", "channelFor", "b3-code-tty-channel"},
    {"ghcjvm.rts.DeviceTty", "terminal", "b3-code-tty-terminal"},
    {"ghcjvm.rts.DeviceTty", "procTerminal", "b3-code-tty-proc"},
    {"ghcjvm.rts.DeviceTty", "terminalTarget", "b3-code-tty-target"},
    {"ghcjvm.rts.DeviceWorker", "write", "b3-code-worker-write"},
    {"ghcjvm.rts.DeviceWorker", "seekable", "b3-code-worker-seekable"},
    {"ghcjvm.rts.DeviceWrite", "write", "b3-code-write-entry"},
    {"ghcjvm.rts.DeviceWrite", "errnoFor", "b3-code-write-errnoFor"},
    {"ghcjvm.rts.DeviceWrite", "flushStdout", "b3-code-write-flush"},
    {"ghcjvm.rts.DeviceWrite", "writeStdout", "b3-code-write-stdout"},
    {"ghcjvm.rts.DeviceLocale", "encodingBytes", "b3-code-locale-bytes"},
    {"ghcjvm.rts.DeviceThreads", "boundThreads", "b3-code-threads-row"},
    {"ghcjvm.rts.FdReadySafe", "ready", "b3-code-safe-ready"},
    {"ghcjvm.rts.FdReadySafe", "call", "b3-code-safe-call"},
    {"ghcjvm.rts.FdReadySafe", "submitPoll", "b3-code-safe-submit"},
    {"ghcjvm.rts.FdReadySafe", "tryTake", "b3-code-safe-tryTake"},
    {"ghcjvm.rts.FdReadySafe", "awaitPermit", "b3-code-safe-await"},
    {"ghcjvm.rts.FdRouteWait", "route", "b3-code-route-route"},
    {"ghcjvm.rts.FdRouteWait", "routeOrSetErrno", "b3-code-route-orErrno"},
    {"ghcjvm.rts.FdRouteWait", "driveRoot", "b3-code-route-drive"},
    {"ghcjvm.rts.FdRouteWait", "validateDupMap", "b3-code-route-validate"},
    {"ghcjvm.rts.FdRouteWait", "workerLane", "b3-code-route-lane"},
    {"ghcjvm.rts.FdRouteWait", "isStdWriteFd", "b3-code-route-isStd"},
    {"ghcjvm.rts.FdWrite", "write", "b3-code-fdwrite-entry"},
    {"ghcjvm.rts.PosixFdOps", "checkedFd", "b3-code-fdops-checkedFd"},
    {"ghcjvm.rts.PosixFdOps", "storageSlice", "b3-code-fdops-slice"},
    {"ghcjvm.rts.PosixFdOps", "probeLifted", "b3-code-fdops-probe"},
    {"ghcjvm.rts.PosixFdOps", "handle", "b3-code-fdops-handle"},
    {"ghcjvm.rts.PosixFdOps", "read", "b3-code-fdops-read"},
    {"ghcjvm.rts.PosixFdOps", "write", "b3-code-fdops-write"},
    {"ghcjvm.rts.PosixFdOps", "lseek", "b3-code-fdops-lseek"},
    {"ghcjvm.rts.PosixFdOps", "close", "b3-code-fdops-close"},
    {"ghcjvm.rts.PosixFdTable", "noteClosed", "b3-code-table-close"},
    {"ghcjvm.rts.PosixFdTable", "noteAlias", "b3-code-table-alias"},
    {"ghcjvm.rts.PosixFdTable", "isKnownClosed", "b3-code-table-known"},
    {"ghcjvm.rts.PosixFdTable", "incarnationOf", "b3-code-table-incarn"},
    {"ghcjvm.rts.PosixFdTable", "describeForTest", "b3-code-table-describe"},
    {"ghcjvm.rts.PosixFdTable", "lockFile", "b3-code-table-lock"},
    {"ghcjvm.rts.PosixFdTable", "unlockFile", "b3-code-table-unlock"},
    {"ghcjvm.rts.PosixSignalOps", "oNonblock", "b3-code-sig-nonblock"},
    {"ghcjvm.rts.PosixSignalOps", "oAppend", "b3-code-sig-append"},
    {"ghcjvm.rts.PosixSignalOps", "oCreat", "b3-code-sig-creat"},
    {"ghcjvm.rts.PosixSignalOps", "oTrunc", "b3-code-sig-trunc"},
    {"ghcjvm.rts.PosixSignalOps", "oExcl", "b3-code-sig-excl"},
    {"ghcjvm.rts.PosixSignalOps", "oNoctty", "b3-code-sig-noctty"},
    {"ghcjvm.rts.PosixStatFieldsOps", "statDevice", "b3-code-stat-dev"},
    {"ghcjvm.rts.PosixStatFieldsOps", "statInode", "b3-code-stat-ino"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsDir", "b3-code-stat-isdir"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsReg", "b3-code-stat-isreg"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsChr", "b3-code-stat-ischr"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsBlk", "b3-code-stat-isblk"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsFifo", "b3-code-stat-isfifo"},
    {"ghcjvm.rts.PosixStatFieldsOps", "sIsSock", "b3-code-stat-issock"},
    {"ghcjvm.rts.PosixTermOps", "lflag", "b3-code-term-lflag"},
    {"ghcjvm.rts.PosixTermOps", "pokeLflag", "b3-code-term-poke"},
    {"ghcjvm.rts.PosixTermOps", "ccAddr", "b3-code-term-cc"},
    {"ghcjvm.rts.PosixTermOps", "statSize", "b3-code-term-size"},
    {"ghcjvm.rts.PosixTermOps", "statMode", "b3-code-term-mode"},
    {"ghcjvm.rts.PosixTermOps", "statMtime", "b3-code-term-mtime"},
    {"ghcjvm.rts.PosixTermOps", "sigttou", "b3-code-term-sigttou"},
    {"ghcjvm.rts.PosixTermOps", "sigBlock", "b3-code-term-sigblock"},
    {"ghcjvm.rts.PosixTermOps", "sigSetmask", "b3-code-term-sigsetmask"},
    {"ghcjvm.rts.PosixTermOps", "sizeofTermios", "b3-code-term-sizeofT"},
    {"ghcjvm.rts.PosixTermOps", "sizeofStat", "b3-code-term-sizeofS"},
    {"ghcjvm.rts.PosixTermOps", "bufsiz", "b3-code-term-bufsiz"},
    {"ghcjvm.rts.PosixTermOps", "icanon", "b3-code-term-icanon"},
    {"ghcjvm.rts.PosixTermOps", "echo", "b3-code-term-echo"},
    {"ghcjvm.rts.PosixTermOps", "vmin", "b3-code-term-vmin"},
    {"ghcjvm.rts.PosixTermOps", "vtime", "b3-code-term-vtime"},
    {"ghcjvm.rts.PosixTermOps", "tcsanow", "b3-code-term-tcsanow"},
    {"ghcjvm.rts.PosixTermOps", "fstat", "b3-code-term-fstat"},
    {"ghcjvm.rts.PosixTermOps", "tcgetattr", "b3-code-term-tcget"},
    {"ghcjvm.rts.PosixTermOps", "tcsetattr", "b3-code-term-tcset"},
    {"ghcjvm.rts.PosixTermOps", "sigemptyset", "b3-code-term-sigempty"},
    {"ghcjvm.rts.PosixTermOps", "sigaddset", "b3-code-term-sigadd"},
    {"ghcjvm.rts.PosixTermOps", "sigprocmask", "b3-code-term-sigmask"},
  };

  private static void sizesLeg() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check(entry[2] + "=" + bytes, bytes <= 325);
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("b3-code-budget-all", worst > 0 && worst <= 325);
  }

  // ---- regression: structural repair-site pins ---------------------------

  private static boolean hasMethod(Class<?> cls, String name, Class<?>... params) {
    try {
      cls.getDeclaredMethod(name, params);
      return true;
    } catch (NoSuchMethodException e) {
      return false;
    }
  }

  private static boolean hasField(Class<?> cls, String name) {
    try {
      cls.getDeclaredField(name);
      return true;
    } catch (NoSuchFieldException e) {
      return false;
    }
  }

  private static void regLeg() throws Exception {
    // Precomputed lifted-cell probe labels (absent pre-slice, when the
    // label was concatenated per call).
    Class<?> labels = Class.forName("ghcjvm.rts.PosixFdOps$LiftedLabel");
    Object[] constants = labels.getEnumConstants();
    check("b3-refl-fdops-labels", constants != null && constants.length == 2
        && hasField(labels, "text"));
    // The gated probe takes the resolved segment (absent pre-slice).
    check("b3-refl-fdops-probe-gated",
        hasMethod(PosixFdOps.class, "probeLifted", Addr.class, labels,
            NativeSegment.class, long.class, long.class));
    // Thread-local errno capture state (absent pre-slice, when every
    // facade opened a confined arena per call).
    check("b3-refl-termops-threadlocal", hasField(PosixTermOps.class, "ERRNO_STATE"));
    // Cold read-only-target refusal constructor (absent pre-slice).
    check("b3-refl-termops-cold-target",
        hasMethod(PosixTermOps.class, "coldReadOnlyTarget", String.class, String.class,
            long.class, long.class));
    // Split span validator (absent pre-slice, when the label arrived
    // pre-joined).
    check("b3-refl-termops-spansplit",
        hasMethod(PosixTermOps.class, "requireSpan", NativeSegment.class, long.class,
            long.class, String.class, String.class));
    check("b3-refl-termops-writablesplit",
        hasMethod(PosixTermOps.class, "requireWritableTarget", NativeSegment.class,
            long.class, long.class, Addr.class, String.class, String.class));
    // The fused closed-bit probe dropped the tiny helper (present
    // pre-slice with its second box).
    check("b3-refl-table-fused", !hasMethod(PosixFdTable.class, "touched", int.class));
    // Cached production fd-dir path (absent pre-slice, when every probe
    // rebuilt the path).
    check("b3-refl-tty-procfd", hasField(DeviceTty.class, "PROC_SELF_FD"));
    // The precomputed labels carry byte-identical refusal text (the
    // probe message the gated call passes on a table hit).
    java.lang.reflect.Field textField = labels.getDeclaredField("text");
    textField.setAccessible(true);
    String readText = null;
    String writeText = null;
    for (Object c : constants) {
      String name = ((Enum<?>) c).name();
      Object v = textField.get(c);
      if (name.equals("READ")) {
        readText = (String) v;
      } else if (name.equals("WRITE")) {
        writeText = (String) v;
      }
    }
    check("b3-refl-label-text",
        "PosixFdOps read".equals(readText) && "PosixFdOps write".equals(writeText));
  }

  // ---- positive (+): valid behavior stays green --------------------------

  private static void withOs(String name, String arch, Runnable body) {
    String prevName = System.getProperty("os.name");
    String prevArch = System.getProperty("os.arch");
    System.setProperty("os.name", name);
    System.setProperty("os.arch", arch);
    try {
      body.run();
    } finally {
      if (prevName == null) {
        System.clearProperty("os.name");
      } else {
        System.setProperty("os.name", prevName);
      }
      if (prevArch == null) {
        System.clearProperty("os.arch");
      } else {
        System.setProperty("os.arch", prevArch);
      }
    }
  }

  private static boolean isMacOs() {
    return System.getProperty("os.name", "").startsWith("Mac");
  }

  private static void posLeg() throws Exception {
    posErrno();
    posLocaleThreads();
    posPoll();
    posTty();
    posRoute();
    posDrive();
    posTable();
    posStatFields();
    posTermConsts();
    posTermMem();
    posErrnoFor();
    posSafePoll();
    posBadFdWrites();
    posSignalFlags();
  }

  /** (+): errno constants and fiber/host-cell round-trips. */
  private static void posErrno() {
    check("b3-pos-errno-ebadf", DeviceErrno.EBADF == 9);
    check("b3-pos-errno-eintr", DeviceErrno.EINTR == 4);
    check("b3-pos-errno-epipe", DeviceErrno.EPIPE == 32);
    check("b3-pos-errno-einval", DeviceErrno.EINVAL == 22);
    check("b3-pos-errno-eio", DeviceErrno.EIO == 5);
    // Unbound carrier: host cell round-trips with no fiber.
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-errno-host-clear", DeviceErrno.get() == 0);
    DeviceErrno.set(9);
    check("b3-pos-errno-host-roundtrip", DeviceErrno.get() == 9);
    // Bound fiber: the fiber cell round-trips, the host cell is untouched.
    Fiber f = new Fiber(1000L, 64, false);
    DeviceErrno.setBound(f);
    DeviceErrno.set(22);
    check("b3-pos-errno-fiber-roundtrip", DeviceErrno.get() == 22 && f.deviceErrno == 22);
    Object pin = DeviceErrno.pinCarrierCell();
    check("b3-pos-errno-pinned", DeviceErrno.pinnedGet(pin) == 22);
    DeviceErrno.pinnedSet(pin, 5);
    check("b3-pos-errno-pinned-set", DeviceErrno.get() == 5);
    Fiber prev = DeviceErrno.swapBound(null);
    check("b3-pos-errno-swap", prev == f && DeviceErrno.getBound() == null);
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-errno-restore", DeviceErrno.get() == 0);
  }

  /** (+): locale bytes and the bound-threads row. */
  private static void posLocaleThreads() {
    byte[] codeset = DeviceLocale.encodingBytes();
    check("b3-pos-locale-bytes", codeset.length == 6 && codeset[0] == 'U'
        && codeset[4] == '8' && codeset[5] == 0);
    check("b3-pos-locale-fresh", DeviceLocale.encodingBytes() != DeviceLocale.encodingBytes());
    check("b3-pos-threads-row", DeviceThreads.boundThreads());
  }

  /** (+): write-poll parity on std fds with errno preservation. */
  private static void posPoll() {
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-poll-write1", DevicePoll.ready(1L, 1L, 0L, 0L) == 1L);
    check("b3-pos-poll-write2", DevicePoll.ready(2L, 1L, 0L, 0L) == 1L);
    check("b3-pos-poll-preserve", DeviceErrno.get() == 0);
  }

  /** (+): terminal-target rules and the never-faulting proc probe. */
  private static void posTty() throws Exception {
    check("b3-pos-tty-pts", DeviceTty.terminalTarget("/dev/pts/3"));
    check("b3-pos-tty-tty", DeviceTty.terminalTarget("/dev/tty"));
    check("b3-pos-tty-pipe", !DeviceTty.terminalTarget("pipe:[12345]"));
    check("b3-pos-tty-socket", !DeviceTty.terminalTarget("socket:[99]"));
    check("b3-pos-tty-null", !DeviceTty.terminalTarget("/dev/null"));
    Path fake = Files.createTempDirectory("b3-posix-io-proc");
    try {
      check("b3-pos-tty-fakeroot", DeviceTty.procTerminal(fake, 1L) == null);
    } finally {
      Files.deleteIfExists(fake);
    }
    // The exact per-fd channel identity (never-closed std channels).
    check("b3-pos-tty-channels", DeviceTty.channelFor(0L).isOpen()
        && DeviceTty.channelFor(1L).isOpen() && DeviceTty.channelFor(2L).isOpen());
    // Bad fd answers 0 with EBADF (never a fault).
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-tty-badfd", DeviceTty.isatty(7L) == 0L && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(0);
  }

  /** (+): the fd routing matrix and its errno contract. */
  private static void posRoute() {
    check("b3-pos-route-out",
        FdRouteWait.route(1L, null, null).admitted()
            && FdRouteWait.route(1L, null, null).lane() == FdRouteWait.FdLane.OUT);
    check("b3-pos-route-err",
        FdRouteWait.route(2L, null, null).admitted()
            && FdRouteWait.route(2L, null, null).lane() == FdRouteWait.FdLane.ERR);
    check("b3-pos-route-zero", !FdRouteWait.route(0L, null, null).admitted());
    check("b3-pos-route-other", !FdRouteWait.route(7L, null, null).admitted());
    check("b3-pos-route-isstd",
        FdRouteWait.isStdWriteFd(1L) && FdRouteWait.isStdWriteFd(2L)
            && !FdRouteWait.isStdWriteFd(0L) && !FdRouteWait.isStdWriteFd(5L));
    Map<Long, Long> dups = new HashMap<>();
    dups.put(5L, 1L);
    dups.put(6L, 2L);
    FdRouteWait.validateDupMap(dups);
    check("b3-pos-route-dup-out",
        FdRouteWait.route(5L, dups, null).admitted()
            && FdRouteWait.route(5L, dups, null).lane() == FdRouteWait.FdLane.OUT);
    check("b3-pos-route-dup-err",
        FdRouteWait.route(6L, dups, null).admitted()
            && FdRouteWait.route(6L, dups, null).lane() == FdRouteWait.FdLane.ERR);
    Set<Long> closed = new HashSet<>();
    closed.add(5L);
    check("b3-pos-route-dup-closed", !FdRouteWait.route(5L, dups, closed).admitted());
    Set<Long> closedStd = new HashSet<>();
    closedStd.add(1L);
    check("b3-pos-route-std-closed", !FdRouteWait.route(1L, null, closedStd).admitted());
    check("b3-pos-route-workerlane",
        FdRouteWait.workerLane(FdRouteWait.FdLane.OUT) == DeviceWorker.Lane.OUT
            && FdRouteWait.workerLane(FdRouteWait.FdLane.ERR) == DeviceWorker.Lane.ERR);
    // Errno contract: reject sets EBADF, admit preserves.
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    FdRouteWait.routeOrSetErrno(7L, null, null);
    check("b3-pos-route-errno-set", DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(4);
    FdRouteWait.routeOrSetErrno(2L, null, null);
    check("b3-pos-route-errno-preserve", DeviceErrno.get() == 4);
    DeviceErrno.set(0);
  }

  /** (+): root-drive classification in all four outcomes. */
  private static void posDrive() {
    FdRouteWait.RootWait q = FdRouteWait.driveRoot(() -> false, () -> false, () -> false);
    check("b3-pos-drive-quiescent",
        q.outcome() == FdRouteWait.RootOutcome.QUIESCENT && q.steps() == 0 && !q.more());
    FdRouteWait.RootWait p = FdRouteWait.driveRoot(() -> false, () -> true, () -> false);
    check("b3-pos-drive-pending", p.outcome() == FdRouteWait.RootOutcome.PENDING && p.pending());
    int[] steps = {0};
    FdRouteWait.RootWait g = FdRouteWait.driveRoot(
        () -> {
          steps[0]++;
          return true;
        },
        () -> true, () -> true, 3);
    check("b3-pos-drive-breach",
        g.outcome() == FdRouteWait.RootOutcome.GUARD_BREACH && g.steps() == 3 && g.more());
    RuntimeException boom = new RuntimeException("boom");
    FdRouteWait.RootWait f = FdRouteWait.driveRoot(
        () -> {
          throw boom;
        },
        () -> true, () -> true);
    check("b3-pos-drive-fault",
        f.outcome() == FdRouteWait.RootOutcome.FAULT && f.cause() == boom);
  }

  /** (+): table alias/close/epoch lifecycle with the fused probes. */
  private static void posTable() {
    int fd = 410;
    int from = 411;
    PosixFdTable.forgetForTest(fd);
    PosixFdTable.forgetForTest(from);
    try {
      check("b3-pos-table-unknown", !PosixFdTable.isKnownClosed(fd)
          && PosixFdTable.incarnationOf(fd) == -1L
          && PosixFdTable.describeForTest(fd) == -1L);
      PosixFdTable.noteAlias(fd, from);
      check("b3-pos-table-alias", !PosixFdTable.isKnownClosed(fd)
          && PosixFdTable.describeForTest(fd) == PosixFdTable.describeForTest(from));
      long epoch = PosixFdTable.incarnationOf(fd);
      check("b3-pos-table-epoch", epoch >= 0L);
      PosixFdTable.noteAlias(fd, from);
      check("b3-pos-table-idempotent", PosixFdTable.incarnationOf(fd) == epoch);
      PosixFdTable.noteClosed(fd);
      check("b3-pos-table-closed", PosixFdTable.isKnownClosed(fd)
          && PosixFdTable.describeForTest(fd) == -1L
          && PosixFdTable.incarnationOf(fd) != epoch);
      check("b3-pos-table-source-open", !PosixFdTable.isKnownClosed(from));
    } finally {
      PosixFdTable.forgetForTest(fd);
      PosixFdTable.forgetForTest(from);
    }
    check("b3-pos-table-forgotten", !PosixFdTable.isKnownClosed(fd)
        && PosixFdTable.incarnationOf(fd) == -1L);
  }

  /** (+): stat field layouts and file-type bits. */
  private static void posStatFields() throws Exception {
    // File-type bits are platform-independent pure tests.
    check("b3-pos-st-isdir", PosixStatFieldsOps.sIsDir(0040000) == 1
        && PosixStatFieldsOps.sIsDir(0100000) == 0);
    check("b3-pos-st-isreg", PosixStatFieldsOps.sIsReg(0100000) == 1
        && PosixStatFieldsOps.sIsReg(0040000) == 0);
    check("b3-pos-st-ischr", PosixStatFieldsOps.sIsChr(0020000) == 1);
    check("b3-pos-st-isblk", PosixStatFieldsOps.sIsBlk(0060000) == 1);
    check("b3-pos-st-isfifo", PosixStatFieldsOps.sIsFifo(0010000) == 1);
    check("b3-pos-st-issock", PosixStatFieldsOps.sIsSock(0140000) == 1);
    // Memory rows on the live layout (this host is Darwin or Linux LP64).
    String layout = PosixStatFieldsOps.layoutName();
    int structSize = layout.equals("linux-aarch64") ? 128 : 144;
    try (NativeSegment seg = new NativeSegment(structSize)) {
      seg.setInt(0, 0x01020304);
      seg.setLong(8, 0x1122334455667788L);
      Addr base = seg.addr(0);
      if (layout.startsWith("darwin")) {
        check("b3-pos-st-dev", PosixStatFieldsOps.statDevice(base) == 0x01020304L);
      }
      check("b3-pos-st-ino",
          PosixStatFieldsOps.statInode(base) == 0x1122334455667788L);
    }
    // The Darwin-only gate refuses elsewhere with the exact message.
    withOs("Linux", "amd64", () -> {
      try (NativeSegment seg = new NativeSegment(144)) {
        Addr base = seg.addr(0);
        try {
          PosixStatFieldsOps.statDevice(base);
          check("b3-pos-st-dev-linux", false);
        } catch (IllegalStateException e) {
          check("b3-pos-st-dev-linux",
              e.getMessage() != null && e.getMessage().contains("Darwin64-only"));
        }
      } catch (Exception e) {
        check("b3-pos-st-dev-linux", false);
      }
    });
  }

  /** (+): pinned termios/stat/signal constants on the live layout. */
  private static void posTermConsts() {
    String layout = PosixTermOps.layoutName();
    check("b3-pos-term-sigttou", PosixTermOps.sigttou() == 22);
    if (layout.startsWith("darwin")) {
      check("b3-pos-term-darwin", PosixTermOps.sigBlock() == 1
          && PosixTermOps.sigSetmask() == 3 && PosixTermOps.sizeofTermios() == 72L
          && PosixTermOps.sizeofStat() == 144L && PosixTermOps.sizeofSigset() == 4L
          && PosixTermOps.bufsiz() == 1024L && PosixTermOps.icanon() == 256
          && PosixTermOps.echo() == 8 && PosixTermOps.vmin() == 16
          && PosixTermOps.vtime() == 17 && PosixTermOps.tcsanow() == 0);
    } else {
      check("b3-pos-term-linux", (layout.equals("linux-x86_64") || layout.equals("linux-aarch64"))
          && PosixTermOps.sigBlock() == 0 && PosixTermOps.sigSetmask() == 2
          && PosixTermOps.sizeofTermios() == 60L && PosixTermOps.sizeofSigset() == 128L
          && PosixTermOps.bufsiz() == 8192L && PosixTermOps.icanon() == 2
          && PosixTermOps.echo() == 8 && PosixTermOps.vmin() == 6
          && PosixTermOps.vtime() == 5 && PosixTermOps.tcsanow() == 0);
    }
  }

  /** (+): termios/stat memory rows through live segments. */
  private static void posTermMem() throws Exception {
    int termSize = (int) PosixTermOps.sizeofTermios();
    int statSize = (int) PosixTermOps.sizeofStat();
    try (NativeSegment tios = new NativeSegment(termSize);
        NativeSegment stat = new NativeSegment(statSize)) {
      Addr tbase = tios.addr(0);
      Addr sbase = stat.addr(0);
      // lflag/poke round-trip at the pinned width.
      PosixTermOps.pokeLflag(tbase, 0xA5A5A5A5L);
      long got = PosixTermOps.lflag(tbase);
      if (PosixTermOps.lflagWidth() == 8) {
        check("b3-pos-term-lflag", got == 0xA5A5A5A5L);
      } else {
        check("b3-pos-term-lflag", got == (0xA5A5A5A5L & 0xFFFFFFFFL));
      }
      // c_cc address arithmetic off the same owner.
      Addr cc = PosixTermOps.ccAddr(tbase);
      check("b3-pos-term-cc", cc.owner == (Object) tios
          && cc.token == tbase.token + PosixTermOps.ccOff());
      // stat rows.
      stat.setLong(PosixTermOps.stSizeOff(), -987654321L);
      check("b3-pos-term-stsize",
          PosixTermOps.statSize(sbase) == -987654321L);
      stat.setLong(PosixTermOps.stMtimeOff(), 0x0BADF00DL);
      check("b3-pos-term-stmtime",
          PosixTermOps.statMtime(sbase) == 0x0BADF00DL);
      int mode = PosixTermOps.statMode(sbase);
      check("b3-pos-term-stmode", mode >= 0);
    }
  }

  /** (+): the platform errno mapping for host write failures. */
  private static void posErrnoFor() {
    check("b3-pos-errnofor-pipe",
        DeviceWrite.errnoFor(new java.io.IOException("Broken pipe")) == DeviceErrno.EPIPE);
    check("b3-pos-errnofor-nospc",
        DeviceWrite.errnoFor(new java.io.IOException("No space left on device"))
            == DeviceErrno.ENOSPC);
    check("b3-pos-errnofor-again",
        DeviceWrite.errnoFor(new java.io.IOException("Resource temporarily unavailable"))
            == DeviceErrno.EAGAIN);
    check("b3-pos-errnofor-io",
        DeviceWrite.errnoFor(new java.io.IOException("Input/output error")) == DeviceErrno.EIO);
    check("b3-pos-errnofor-inval",
        DeviceWrite.errnoFor(new java.io.IOException("Invalid argument")) == DeviceErrno.EINVAL);
    check("b3-pos-errnofor-nxio",
        DeviceWrite.errnoFor(new java.io.IOException("No such device or address"))
            == DeviceErrno.ENXIO);
    check("b3-pos-errnofor-fbig",
        DeviceWrite.errnoFor(new java.io.IOException("File too large")) == DeviceErrno.EFBIG);
    check("b3-pos-errnofor-closed",
        DeviceWrite.errnoFor(new java.io.IOException("Stream Closed")) == DeviceErrno.EBADF);
    check("b3-pos-errnofor-unknown",
        DeviceWrite.errnoFor(new java.io.IOException("some strange failure")) == DeviceErrno.EIO);
  }

  /** (+): safe-poll parity without touching the caller errno on success. */
  private static void posSafePoll() {
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-safe-ready", FdReadySafe.ready(1L, 1L, 0L, 0L) == 1L);
    check("b3-pos-safe-preserve", DeviceErrno.get() == 0);
    FdReadySafe.Outcome out = FdReadySafe.call(2L, 1L, 0L, 0L);
    check("b3-pos-safe-call", out.answer() == 1L && out.errno() == 0);
  }

  /** (+): bad-fd writes fail closed with EBADF before touching payloads. */
  private static void posBadFdWrites() {
    DeviceErrno.setBound(null);
    DeviceErrno.set(0);
    check("b3-pos-devicewrite-badfd",
        DeviceWrite.write(0L, null, 1L) == -1L && DeviceErrno.get() == DeviceErrno.EBADF);
    DeviceErrno.set(0);
    check("b3-pos-devicewrite-badfd2",
        DeviceWrite.write(9L, null, 1L) == -1L && DeviceErrno.get() == DeviceErrno.EBADF);
    expectThrowMsg("b3-pos-fdwrite-badfd", IllegalStateException.class, "write fd 2 is not 1",
        () -> FdWrite.write(2L, null, 1L));
    expectThrowMsg("b3-pos-poll-badfd", IllegalStateException.class, "fdReady fd",
        () -> DevicePoll.ready(7L, 0L, 0L, 0L));
    expectThrowMsg("b3-pos-poll-writefd0", IllegalStateException.class, "write-poll of fd 0",
        () -> DevicePoll.ready(0L, 1L, 0L, 0L));
    expectThrowMsg("b3-pos-poll-readfd1", IllegalStateException.class, "read-poll of fd 1",
        () -> DevicePoll.ready(1L, 0L, 0L, 0L));
    DeviceErrno.set(0);
  }

  // ---- negative (-): refusals fail closed --------------------------------

  private static void negLeg() {
    // Null storage on every TermOps facade (before any native transition).
    expectThrowMsg("b3-neg-term-fstat-null", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.fstat(1L, null));
    expectThrowMsg("b3-neg-term-tcget-null", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.tcgetattr(1L, null));
    expectThrowMsg("b3-neg-term-tcset-null", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.tcsetattr(1L, 0L, null));
    expectThrowMsg("b3-neg-term-sigempty-null", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.sigemptyset(null));
    expectThrowMsg("b3-neg-term-sigadd-null", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.sigaddset(null, 1L));
    // Pure-profile downcalls refuse without a libc binding (no native).
    expectThrowMsg("b3-neg-fdops-read-pure", IllegalStateException.class, "native profile",
        () -> PosixFdOps.read(0L, null, 0L));
    expectThrowMsg("b3-neg-fdops-lseek-pure", IllegalStateException.class, "native profile",
        () -> PosixFdOps.lseek(0L, 0L, 0L));
    // Out-of-lane fd refuses at the same native-profile gate (the lane
    // probe runs after the binding probe, so pure profile reports the
    // binding refusal first).
    expectThrowMsg("b3-neg-fdops-fd-lane", IllegalStateException.class, "native profile",
        () -> PosixFdOps.lseek((long) Integer.MAX_VALUE + 1L, 0L, 0L));
    // Null/foreign storage on the stat rows.
    expectThrowMsg("b3-neg-stat-null", IllegalStateException.class, "REFUSED",
        () -> PosixStatFieldsOps.statDevice(null));
    expectThrowMsg("b3-neg-stat-null-ino", IllegalStateException.class, "REFUSED",
        () -> PosixStatFieldsOps.statInode(null));
    expectThrowMsg("b3-neg-term-null-lflag", IllegalStateException.class, "REFUSED",
        () -> PosixTermOps.lflag(null));
    // Unknown platform refuses loudly.
    withOs("Windows", "amd64", () -> {
      try {
        PosixTermOps.layoutName();
        check("b3-neg-term-unknown-os", false);
      } catch (IllegalStateException e) {
        check("b3-neg-term-unknown-os",
            e.getMessage() != null && e.getMessage().contains("no pinned layout"));
      }
      try {
        PosixStatFieldsOps.layoutName();
        check("b3-neg-stat-unknown-os", false);
      } catch (IllegalStateException e) {
        check("b3-neg-stat-unknown-os",
            e.getMessage() != null && e.getMessage().contains("no pinned layout"));
      }
      try {
        PosixSignalOps.oNonblock();
        check("b3-neg-sig-unknown-os", false);
      } catch (IllegalStateException e) {
        check("b3-neg-sig-unknown-os",
            e.getMessage() != null && e.getMessage().contains("O_NONBLOCK"));
      }
    });
    // Worker misuse refuses with the exact pre-slice classes.
    expectThrow("b3-neg-worker-null-lane", IllegalArgumentException.class,
        () -> DeviceWorker.write(null, null, new byte[1]));
    expectThrowMsg("b3-neg-worker-null-bytes", IllegalStateException.class, "null bytes",
        () -> DeviceWorker.write(DeviceWorker.Lane.OUT, null, null));
    expectThrowMsg("b3-neg-worker-bad-slice", IllegalStateException.class, "out-of-range slice",
        () -> DeviceWorker.write(DeviceWorker.Lane.OUT, DeviceTty.channelFor(1L),
            new byte[4], 3, 2));
    expectThrow("b3-neg-worker-null-seek", IllegalStateException.class,
        () -> DeviceWorker.seekable(null));
    // Routing misuse: corrupt admission tables and null lanes.
    Map<Long, Long> badTarget = new HashMap<>();
    badTarget.put(5L, 9L);
    expectThrowMsg("b3-neg-route-bad-target", IllegalArgumentException.class, "not 1 or 2",
        () -> FdRouteWait.route(5L, badTarget, null));
    Map<Long, Long> nullKey = new HashMap<>();
    nullKey.put(null, 1L);
    expectThrow("b3-neg-route-null-key", IllegalArgumentException.class,
        () -> FdRouteWait.validateDupMap(nullKey));
    Map<Long, Long> stdKey = new HashMap<>();
    stdKey.put(1L, 2L);
    expectThrow("b3-neg-route-std-key", IllegalArgumentException.class,
        () -> FdRouteWait.validateDupMap(stdKey));
    Map<Long, Long> negKey = new HashMap<>();
    negKey.put(-4L, 1L);
    expectThrow("b3-neg-route-neg-key", IllegalArgumentException.class,
        () -> FdRouteWait.validateDupMap(negKey));
    expectThrow("b3-neg-route-null-lane", IllegalArgumentException.class,
        () -> FdRouteWait.workerLane(null));
    // Drive misuse.
    expectThrow("b3-neg-drive-null-stepper", NullPointerException.class,
        () -> FdRouteWait.driveRoot(null, () -> false, () -> false));
    expectThrow("b3-neg-drive-null-pending", NullPointerException.class,
        () -> FdRouteWait.driveRoot(() -> false, null, () -> false));
    expectThrow("b3-neg-drive-zero-cap", IllegalArgumentException.class,
        () -> FdRouteWait.driveRoot(() -> false, () -> false, () -> false, 0));
    // Wrong-profile payloads refuse before any write.
    expectThrowMsg("b3-neg-devicewrite-profile", IllegalStateException.class, "REFUSED",
        () -> DeviceWrite.write(1L, new Object(), 5L));
    expectThrowMsg("b3-neg-fdwrite-profile", IllegalStateException.class, "REFUSED",
        () -> FdWrite.write(1L, new Object(), 5L));
    expectThrow("b3-neg-safe-null-handle", NullPointerException.class,
        () -> FdReadySafe.tryTake(null));
    expectThrowMsg("b3-neg-pinned-null", NullPointerException.class, "null",
        () -> DeviceErrno.pinnedGet(null));
  }

  // ---- timing: allocation-free hot loops -----------------------------------

  private static void timingLeg() {
    int iters = isXint() ? 20000 : 200000;
    // Hot route dispatch: all std, no maps, no allocation.
    long start = System.nanoTime();
    int admitted = 0;
    for (int i = 0; i < iters; i++) {
      if (FdRouteWait.route(1L, null, null).admitted()) {
        admitted++;
      }
    }
    long routeNs = System.nanoTime() - start;
    check("b3-timing-route", admitted == iters);
    System.out.println("metric route-ns-per-op=" + (routeNs / iters));
    // Hot errno get/set round-trip on the unbound host cell.
    DeviceErrno.setBound(null);
    start = System.nanoTime();
    int sink = 0;
    for (int i = 0; i < iters; i++) {
      DeviceErrno.set(i & 0xFF);
      sink += DeviceErrno.get();
    }
    long errnoNs = System.nanoTime() - start;
    check("b3-timing-errno", sink >= 0);
    System.out.println("metric errno-ns-per-op=" + (errnoNs / iters));
    DeviceErrno.set(0);
  }

  /** (+): pinned open flags match the live platform. */
  private static void posSignalFlags() {
    if (isMacOs()) {
      check("b3-pos-oflags-mac", PosixSignalOps.oNonblock() == 0x4
          && PosixSignalOps.oAppend() == 8 && PosixSignalOps.oCreat() == 0x200
          && PosixSignalOps.oTrunc() == 0x400 && PosixSignalOps.oExcl() == 0x800
          && PosixSignalOps.oNoctty() == 0x20000);
    } else {
      check("b3-pos-oflags-linux", PosixSignalOps.oNonblock() == 04000
          && PosixSignalOps.oAppend() == 02000 && PosixSignalOps.oCreat() == 0100
          && PosixSignalOps.oTrunc() == 01000 && PosixSignalOps.oExcl() == 0200
          && PosixSignalOps.oNoctty() == 0400);
    }
  }
}
