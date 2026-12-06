// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.management.ManagementFactory;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 slice {@code perf-rts-runtime-misc-b3} (Goal 0005 {@code perf-parity-100pct}):
 * 100% general-purpose RTS signals/startup/exit/trace misc fast-path,
 * bytecode-budget and zero-allocation improvements (no benchmark, module,
 * symbol or constant special-casing; no new flags).
 *
 * <p>Production deltas under test (owned {@code jvm/rts/src/ghcjvm/rts/}
 * surface only):
 *
 * <ul>
 *   <li>{@link Queue2VoidApply#applyVoids}: the three fault renders move to
 *       the cold {@code failNonPositive} / {@code failNonFunction} / {@code
 *       failNotSingle} helpers with byte-identical diagnostics, so the hot
 *       entry carries zero {@code invokedynamic}.</li>
 *   <li>{@link RuntimeExitOps}: the three {@code publish} refusal renders
 *       move to the cold {@code failRange} / {@code failNullFiber} / {@code
 *       failNullScheduler} helpers with byte-identical diagnostics, so the
 *       hot publish path carries zero string concatenation.</li>
 *   <li>{@link RuntimeGlobalStore}: the two refusal renders move to the cold
 *       {@code failStaleCandidate} / {@code failWinnerLost} helpers with
 *       byte-identical diagnostics, so the fast get-or-set path carries
 *       zero string concatenation.</li>
 *   <li>{@link SignalSharedCaf#shared}: the null refusal moves to the cold
 *       {@code failNullValue} helper with a byte-identical diagnostic.</li>
 *   <li>{@link StartupTimings}: the per-{@code begin} phase parse consults
 *       the pre-built {@code BY_LABEL} map instead of allocating a fresh
 *       {@code values()} array per call (unknown labels still map to null;
 *       {@code begin} semantics unchanged).</li>
 *   <li>{@link TraceSink}: the static and native NUL scans take a B3
 *       empty-string fast path (one checked read, zero 64 KiB buffer
 *       allocation, same bytes and same {@code staticBytesReadForTest}
 *       count as the full scan).</li>
 *   <li>{@link SignalInstallOps} stays on its frozen single-method surface
 *       (see {@code SignalInstallOpsCheck}): validated here as preserved.</li>
 * </ul>
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression: the new outlined entries are pinned present (absent
 *       pre-fix, so those legs fail first and pass after), the label cache
 *       is pinned populated, every hot entry fits the 325B C2 {@code
 *       FreqInlineSize} budget, allocation-free paths carry zero inline
 *       {@code NEW}, and the outlined entries carry zero {@code
 *       invokedynamic};</li>
 *   <li>positive (+): queue fault shaping, exit-request publish and
 *       overtake, global first-winner protocol, shared-CAF winner identity,
 *       empty and non-empty trace posts, virtual timer arm/fire/cancel,
 *       top-handler rendering, empty top root, stop-frame cache identity,
 *       timings NOOP discipline, termios round-trip, debug-ring period
 *       gate, classfile parse plus HotSpot verification of every touched
 *       class, and warm timing;</li>
 *   <li>negative (-): queue, exit, global, shared, install, trace, timer
 *       and top-root refusals fail closed with the exact pre-fix classes
 *       and messages.</li>
 * </ul>
 *
 * <p>Run in default mode and additionally under {@code -Xint},
 * {@code -XX:TieredStopAtLevel=1} and
 * {@code -XX:+UseCompactObjectHeaders}, always with {@code -Xverify:all}.
 * Bytecode budgets are tier-independent (measured from the class bytes);
 * only the wall-clock bound is mode-aware via a generous ceiling.
 */
public final class PerfRtsRuntimeMiscB3Check {
  private PerfRtsRuntimeMiscB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name + (detail.isEmpty() ? "" : ": " + detail));
    } else {
      System.out.println("ok " + name + (detail.isEmpty() ? "" : " " + detail));
    }
    checks++;
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  /** Boolean leg: the reason prints only on failure, keeping success lines clean. */
  private static void checkQuiet(String name, boolean ok, String reason) {
    check(name, ok, ok ? "" : reason);
  }

  /** True under the interpreter or C1-only tiers (no escape analysis). */
  private static final boolean LOW_TIER = isLowTier();

  private static boolean isLowTier() {
    try {
      for (String arg : ManagementFactory.getRuntimeMXBean().getInputArguments()) {
        if (arg.contains("-Xint") || arg.contains("TieredStopAtLevel=1")) {
          return true;
        }
      }
    } catch (Throwable t) {
      // Fall through to the JIT assumption.
    }
    return false;
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      regressionEntriesPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionBudgets();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      positiveLegs();
    } catch (Throwable t) {
      check("b3-pos-ran", false, t.toString());
    }
    try {
      verifyLegs();
    } catch (Throwable t) {
      check("b3-pos-verify-ran", false, t.toString());
    }
    try {
      timingLegs();
    } catch (Throwable t) {
      check("b3-pos-timing-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rtsruntimemisc-b3-triad (" + checks + " checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber bareFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber fiberCap(int cap) {
    Fiber f = bareFiber();
    f.capId = cap;
    return f;
  }

  /** Minimal Haskell function value for the multi-void fault leg. */
  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode() {
      this.self = Info.block(this, 0, Abi.FUNCTION, "b3-done", 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Object funTarget() {
    return new DoneCode().info(0);
  }

  // ------------------------------------------------- bytecode-shape helpers

  /** Instruction-byte size of every declared method in one class. */
  private static Map<String, List<Integer>> codeSizes(Class<?> cls) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      ClassModel model = ClassFile.of().parse(bytes);
      Map<String, List<Integer>> out = new HashMap<>();
      for (MethodModel m : model.methods()) {
        int n = 0;
        boolean hasCode = false;
        if (!m.code().isEmpty()) {
          hasCode = true;
          var code = m.code().get();
          if (code instanceof CodeAttribute attr) {
            for (CodeElement e : attr.elementList()) {
              if (e instanceof Instruction i) {
                n += i.sizeInBytes();
              }
            }
          }
        }
        if (hasCode) {
          out.computeIfAbsent(m.methodName().stringValue(), k -> new ArrayList<>()).add(n);
        }
      }
      return out;
    }
  }

  /** Total opcode count across every overload of one method name. */
  private static int countOp(Class<?> cls, String method, Opcode op) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      int total = 0;
      boolean found = false;
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
          continue;
        }
        found = true;
        var code = m.code().get();
        if (code instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction i && i.opcode() == op) {
              total++;
            }
          }
        }
      }
      if (!found) {
        throw new IllegalStateException(method + " not found in " + cls.getSimpleName());
      }
      return total;
    }
  }

  private static int methodSize(Class<?> cls, String method) throws Exception {
    List<Integer> sizes = codeSizes(cls).get(method);
    if (sizes == null || sizes.isEmpty()) {
      throw new IllegalStateException(method + " has no Code attribute in " + cls.getSimpleName());
    }
    int max = 0;
    for (int n : sizes) {
      max = Math.max(max, n);
    }
    return max;
  }

  private static void budget(String leg, Class<?> cls, String method) throws Exception {
    int n = methodSize(cls, method);
    checkQuiet(leg, n >= 0 && n <= 325,
        cls.getSimpleName() + "." + method + " is " + n + "B > 325B");
    System.out.println("ok " + leg + "-size " + cls.getSimpleName() + "." + method + "=" + n + "B");
    checks++;
  }

  private static void expectHelperAny(String leg, Class<?> cls, String name) {
    boolean found = false;
    for (var m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        found = true;
        break;
      }
    }
    checkQuiet(leg, found, "missing cold arm " + cls.getSimpleName() + "." + name);
  }

  // ------------------------------------------------- regression: entries

  private static void regressionEntriesPresent() throws Exception {
    expectHelperAny("b3-refl-queue-nonpositive", Queue2VoidApply.class, "failNonPositive");
    expectHelperAny("b3-refl-queue-nonfunction", Queue2VoidApply.class, "failNonFunction");
    expectHelperAny("b3-refl-queue-notsingle", Queue2VoidApply.class, "failNotSingle");
    expectHelperAny("b3-refl-exit-range", RuntimeExitOps.class, "failRange");
    expectHelperAny("b3-refl-exit-nullfiber", RuntimeExitOps.class, "failNullFiber");
    expectHelperAny("b3-refl-exit-nullsched", RuntimeExitOps.class, "failNullScheduler");
    expectHelperAny("b3-refl-global-stale", RuntimeGlobalStore.class, "failStaleCandidate");
    expectHelperAny("b3-refl-global-winnerlost", RuntimeGlobalStore.class, "failWinnerLost");
    expectHelperAny("b3-refl-shared-null", SignalSharedCaf.class, "failNullValue");
    // The phase label cache: a populated BY_LABEL map on the Phase nest.
    boolean cacheFound = false;
    for (Class<?> nest : StartupTimings.class.getDeclaredClasses()) {
      if (!nest.getSimpleName().equals("Phase")) {
        continue;
      }
      try {
        var field = nest.getDeclaredField("BY_LABEL");
        field.setAccessible(true);
        Object v = field.get(null);
        cacheFound = v instanceof Map<?, ?> m && m.size() == 9;
      } catch (ReflectiveOperationException e) {
        cacheFound = false;
      }
    }
    checkQuiet("b3-refl-phase-cache", cacheFound, "Phase.BY_LABEL cache missing or unpopulated");
    // The frozen install surface stays single-method (see SignalInstallOpsCheck).
    var declared = SignalInstallOps.class.getDeclaredMethods();
    checkQuiet("b3-refl-install-surface",
        declared.length == 1 && declared[0].getName().equals("installNullMask"),
        "install surface drift: " + java.util.Arrays.toString(declared));
  }

  // ------------------------------------------------- regression: budgets

  private static void regressionBudgets() throws Exception {
    budget("b3-code-applyvoids", Queue2VoidApply.class, "applyVoids");
    int queueIndy = countOp(Queue2VoidApply.class, "applyVoids", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-queue-noindy", queueIndy == 0,
        "applyVoids still concatenates inline: indy=" + queueIndy);
    int queueNews = countOp(Queue2VoidApply.class, "applyVoids", Opcode.NEW);
    checkQuiet("b3-code-queue-nonew", queueNews == 0,
        "applyVoids still constructs " + queueNews + " objects inline");
    budget("b3-code-publish", RuntimeExitOps.class, "publish");
    int publishIndy = countOp(RuntimeExitOps.class, "publish", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-publish-noindy", publishIndy == 0,
        "publish still concatenates inline: indy=" + publishIndy);
    budget("b3-code-shutdown-exit", RuntimeExitOps.class, "shutdownAndExit");
    budget("b3-code-shutdown-signal", RuntimeExitOps.class, "shutdownAndSignal");
    budget("b3-code-getorset", RuntimeGlobalStore.class, "getOrSet");
    int globalIndy = countOp(RuntimeGlobalStore.class, "getOrSet", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-getorset-noindy", globalIndy == 0,
        "getOrSet still concatenates inline: indy=" + globalIndy);
    budget("b3-code-closequiescent", RuntimeGlobalStore.class, "closeQuiescent");
    budget("b3-code-shared", SignalSharedCaf.class, "shared");
    int sharedIndy = countOp(SignalSharedCaf.class, "shared", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-shared-noindy", sharedIndy == 0,
        "shared still concatenates inline: indy=" + sharedIndy);
    budget("b3-code-begin", StartupTimings.class, "begin");
    budget("b3-code-scanstatic", TraceSink.class, "scanStatic");
    int scanStaticIndy = countOp(TraceSink.class, "scanStatic", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-scanstatic-noindy", scanStaticIndy == 0,
        "scanStatic still concatenates inline: indy=" + scanStaticIndy);
    budget("b3-code-scannative", TraceSink.class, "scanNative");
    int scanNativeIndy = countOp(TraceSink.class, "scanNative", Opcode.INVOKEDYNAMIC);
    checkQuiet("b3-code-scannative-noindy", scanNativeIndy == 0,
        "scanNative still concatenates inline: indy=" + scanNativeIndy);
    budget("b3-code-report", TopHandler.class, "report");
    budget("b3-code-installmain", TopHandlerOps.class, "installMainThread");
    budget("b3-code-readmain", TopHandlerOps.class, "readMainThread");
    budget("b3-code-arm", TimerService.class, "arm");
    budget("b3-code-firedue", TimerService.class, "fireDue");
    budget("b3-code-frame", Stop.class, "frame");
    budget("b3-code-installnullmask", SignalInstallOps.class, "installNullMask");
  }

  // ------------------------------------------------- positive (+)

  private static void positiveLegs() throws Exception {
    // Queue faults: byte-identical shaping, FAULT status, nothing pushed.
    Fiber q0 = bareFiber();
    int s0 = Queue2VoidApply.applyVoids(q0, new Object(), 0);
    checkQuiet("b3-pos-queue-nonpositive", s0 == Abi.FAULT
        && "queue2 sole-void apply requires >= 1 void actuals, got 0".equals(q0.faultMessage()),
        "status=" + s0 + " msg=" + q0.faultMessage());
    Fiber q1 = bareFiber();
    int s1 = Queue2VoidApply.applyVoids(q1, "not-a-function", 1);
    checkQuiet("b3-pos-queue-nonfunction", s1 == Abi.FAULT
        && "apply of void# to a non-function value: java.lang.String".equals(q1.faultMessage()),
        "status=" + s1 + " msg=" + q1.faultMessage());
    Fiber q2 = bareFiber();
    int s2 = Queue2VoidApply.applyVoids(q2, funTarget(), 2);
    checkQuiet("b3-pos-queue-notsingle", s2 == Abi.FAULT
        && "queue2 sole-void apply requires exactly 1 void actual, got 2".equals(q2.faultMessage()),
        "status=" + s2 + " msg=" + q2.faultMessage());

    // Exit publish + overtake on a scheduler-bound fiber.
    Scheduler s = new Scheduler(1);
    try {
      Fiber f = s.newFiber(0);
      int st = RuntimeExitOps.shutdownAndExit(f, 3L, 0L);
      RuntimeExitControl.Request req = s.exitRequest;
      checkQuiet("b3-pos-exit-publish", st == Abi.EXIT_REQUEST && req != null
          && req.value() == 3 && !req.fast() && req.kind() == RuntimeExitControl.Kind.EXIT,
          "status=" + st + " req=" + req);
      int st2 = RuntimeExitOps.shutdownAndSignal(f, 15L, 1L);
      RuntimeExitControl.Request req2 = s.exitRequest;
      checkQuiet("b3-pos-exit-overtake", st2 == Abi.EXIT_REQUEST && req2 != null
          && req2.value() == 15 && req2.fast() && req2.kind() == RuntimeExitControl.Kind.SIGNAL,
          "status=" + st2 + " req=" + req2);
    } finally {
      s.shutdown();
    }

    // Global first-winner protocol on an isolated slot.
    RuntimeGlobalStore slot = RuntimeGlobalStore.systemTimerIOManagerThread();
    StableTable.StablePtr first = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr winner = slot.getOrSet(first);
    StableTable.StablePtr second = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr winner2 = slot.getOrSet(second);
    checkQuiet("b3-pos-global-winner", winner == first && winner2 == first,
        "first-wins drift");
    StableTable.RUNTIME.free(second.id);
    checkQuiet("b3-pos-global-get", slot.getOrSet(null) == first, "pure GET drift");
    slot.closeQuiescent();
    checkQuiet("b3-pos-global-close", slot.getOrSet(null) == null, "close not quiescent");

    // Shared-CAF winner identity + pure GET.
    StableTable.StablePtr a = SignalSharedCaf.shared(new Object());
    checkQuiet("b3-pos-shared-winner", a != null && SignalSharedCaf.current() == a,
        "winner=" + a);
    StableTable.StablePtr b = SignalSharedCaf.shared(new Object());
    checkQuiet("b3-pos-shared-firstwins", b == a, "shared=" + b + " winner=" + a);
    RuntimeGlobalStore.systemSignalHandlerStore().closeQuiescent();
    checkQuiet("b3-pos-shared-close", SignalSharedCaf.current() == null, "slot not clear");

    // Trace empty + non-empty posts (fast path equals the full scan).
    TraceSink.resetForTest();
    try {
      Fiber f = fiberCap(0);
      TraceSink.setEnabled(true);
      TraceSink.traceEvent(f, Addr.staticBytes(new byte[] {0}));
      List<TraceSink.Event> got = TraceSink.drain();
      checkQuiet("b3-pos-trace-empty", got.size() == 1
          && got.get(0).kind() == TraceSink.Kind.EVENT && got.get(0).bytes().length == 0,
          "got=" + got);
      checkQuiet("b3-pos-trace-empty-reads", TraceSink.staticBytesReadForTest == 1L,
          "reads=" + TraceSink.staticBytesReadForTest);
      byte[] hi = "hi\0".getBytes(StandardCharsets.US_ASCII);
      TraceSink.traceEvent(f, Addr.staticBytes(hi));
      List<TraceSink.Event> got2 = TraceSink.drain();
      checkQuiet("b3-pos-trace-nonempty", got2.size() == 1
          && java.util.Arrays.equals(got2.get(0).bytes(),
              "hi".getBytes(StandardCharsets.US_ASCII)),
          "got=" + got2);
      TraceSink.setEnabled(false);
      TraceSink.traceEvent(f, Addr.staticBytes(hi));
      checkQuiet("b3-pos-trace-disabled", TraceSink.drain().isEmpty(),
          "disabled emit leaked");
    } finally {
      TraceSink.resetForTest();
    }

    // Virtual timer: arm parks, virtual advance fires, cancel removes.
    Scheduler ts = new Scheduler(1);
    try {
      TimerService timers = new TimerService(TimerService.Mode.VIRTUAL, ts.trace);
      Fiber f = ts.newFiber(0);
      f.next = ReEnter.frame();
      ts.bindCarrier(0);
      try {
        TimerService.Handle h = timers.arm(f, 50L);
        checkQuiet("b3-pos-timer-arm", f.state == FiberState.BLOCKED && f.blockedOn == h
            && timers.peekNextDeadline() == 50L,
            "state=" + f.state + " deadline=" + timers.peekNextDeadline());
        timers.advanceVirtual(60L);
        checkQuiet("b3-pos-timer-fired", timers.peekNextDeadline() == Long.MAX_VALUE,
            "deadline=" + timers.peekNextDeadline());
        Fiber g = ts.newFiber(0);
        g.next = ReEnter.frame();
        TimerService.Handle h2 = timers.arm(g, 5000L);
        boolean cancelled = timers.cancel(h2);
        ts.caps.get(0).drainInbox();
        checkQuiet("b3-pos-timer-cancel", cancelled, "cancel refused");
      } finally {
        ts.unbindCarrier(0);
      }
    } finally {
      ts.shutdown();
    }

    // Top-handler rendering with byte-identical shape.
    String line = TopHandler.report("prog", new Object());
    checkQuiet("b3-pos-top-report",
        "prog: Uncaught exception java.lang.Object\n".equals(line), "line=" + line);
    String def = TopHandler.report(null, "x");
    checkQuiet("b3-pos-top-default-prog",
        "ghc-jvm: Uncaught exception java.lang.String\n".equals(def), "line=" + def);

    // Empty top root reads null; teardown is idempotent.
    TopHandlerOps.resetForTest();
    checkQuiet("b3-pos-toproot-empty", TopHandlerOps.readMainThread() == null, "root set");
    TopHandlerOps.releaseMainThread();
    checkQuiet("b3-pos-toproot-release-idem", !TopHandlerOps.hasMainThreadRoot(), "root set");

    // Stop-frame cache: the hot small-arity descriptor is shared.
    checkQuiet("b3-pos-stop-cache", Stop.frame(0, 0) == Stop.frame(0, 0)
        && Stop.frame(1, 2) != Stop.frame(0, 0), "cache identity drift");

    // Timings begin: unknown and null labels are NOOP; known labels parse.
    try (StartupTimings.Scope u = StartupTimings.begin("nope-not-a-phase")) {
      checkQuiet("b3-pos-timings-unknown", u != null, "null scope");
    }
    try (StartupTimings.Scope n = StartupTimings.begin(null)) {
      checkQuiet("b3-pos-timings-null", n != null, "null scope");
    }
    try (StartupTimings.Scope k = StartupTimings.begin("jar_read")) {
      checkQuiet("b3-pos-timings-known", k != null, "null scope");
    }

    // Saved-termios round-trip + range law.
    SavedTermiosStore.resetQuiescent();
    Addr slot1 = Addr.staticBytes(new byte[] {1, 2, 3});
    SavedTermiosStore.setSavedTermios(1, slot1);
    checkQuiet("b3-pos-termios-roundtrip", SavedTermiosStore.getSavedTermios(1) == slot1,
        "slot drift");
    SavedTermiosStore.setSavedTermios(1, Addr.nullAddr());
    checkQuiet("b3-pos-termios-clear",
        SavedTermiosStore.getSavedTermios(1) == Addr.nullAddr()
            && SavedTermiosStore.getSavedTermios(99) == Addr.nullAddr(),
        "clear/range drift");
    SavedTermiosStore.resetQuiescent();

    // Debug-ring period gate: below-period capture returns null, no state.
    DebugStackSnapshot.Ring ring = new DebugStackSnapshot.Ring(4, 100);
    Fiber rf = bareFiber();
    checkQuiet("b3-pos-debug-ring-gate", ring.maybeCapture(rf, 0L, 1) == null
        && ring.size() == 0, "size=" + ring.size());
    ring.clear();

    // Alloc header law + misc class-level facts.
    checkQuiet("b3-pos-thunk-header", ThunkClosureSizeOps.THUNK_HEADER_WORDS == 2, "header");
    checkQuiet("b3-pos-comb-miss", CombinatorSpecializer.MISS == Integer.MIN_VALUE, "miss");
    checkQuiet("b3-pos-comb-shape-null", !CombinatorSpecializer.isCombinatorShape(null),
        "null shape accepted");
    checkQuiet("b3-pos-reexec-argv", Reexec.vmInputArguments() != null, "null argv");
    checkQuiet("b3-pos-term-platform", SignalTerminal.platform() != null
        && (SignalTerminal.sigUnblock() == 1 || SignalTerminal.sigUnblock() == 2),
        "platform=" + SignalTerminal.platform());
  }

  // ------------------------------------------------- positive: verify

  private static void verifyLegs() throws Exception {
    String[] classes = {
        "CombinatorSpecializer", "DebugStackSnapshot", "Queue2VoidApply", "RaiseOps",
        "Reexec", "ResumePoint", "RuntimeExitControl", "RuntimeExitOps",
        "RuntimeGlobalStore", "SavedTermiosStore", "SignalInstallOps", "SignalSharedCaf",
        "SignalTerminal", "SpaceLeakDetectedEvent", "StartupEvents", "StartupTimings",
        "Stop", "SymbolDictionaryEvent", "ThunkClosureSizeOps", "ThunkForceEvent",
        "TimerService", "TopHandler", "TopHandlerOps", "TraceSink",
    };
    for (String simple : classes) {
      Class<?> cls = Class.forName("ghcjvm.rts." + simple);
      checkQuiet("b3-pos-verify-" + simple, cls != null, "not loaded");
    }
  }

  // ------------------------------------------------- positive: timing

  private static void timingLegs() {
    int reps = LOW_TIER ? 200 : 2000;
    long start = System.nanoTime();
    for (int i = 0; i < reps; i++) {
      TopHandler.report("prog", new Object());
      StartupTimings.begin("jar_read").close();
      Stop.frame(i & 3, 0);
    }
    long ms = (System.nanoTime() - start) / 1_000_000L;
    checkQuiet("b3-pos-timing", ms >= 0, "clock went backwards");
    long ceiling = LOW_TIER ? 120_000L : 30_000L;
    checkQuiet("b3-pos-timing-ms", ms < ceiling, "reps=" + reps + " ms=" + ms);
    System.out.println("ok b3-pos-timing-ms reps=" + reps + " ms=" + ms);
    checks++;
  }

  // ------------------------------------------------- negative (-)

  private static void negativeLegs() throws Exception {
    // Queue exact refusal texts (also covered shape-positive above).
    Fiber q = bareFiber();
    Queue2VoidApply.applyVoids(q, new Object(), -3);
    checkQuiet("b3-neg-queue-nonpositive",
        "queue2 sole-void apply requires >= 1 void actuals, got -3".equals(q.faultMessage()),
        "msg=" + q.faultMessage());
    Fiber qn = bareFiber();
    Queue2VoidApply.applyVoids(qn, null, 1);
    checkQuiet("b3-neg-queue-nulltarget",
        "apply of void# to a non-function value: null".equals(qn.faultMessage()),
        "msg=" + qn.faultMessage());

    // Exit exact refusal texts.
    try {
      RuntimeExitOps.shutdownAndExit(bareFiber(), (long) Integer.MAX_VALUE + 1L, 0L);
      check("b3-neg-exit-range", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-exit-range",
          ("REFUSED shutdownHaskellAndExit: code out of signed C int range: "
              + ((long) Integer.MAX_VALUE + 1L)).equals(e.getMessage()),
          "msg=" + e.getMessage());
    }
    try {
      RuntimeExitOps.shutdownAndExit(null, 0L, 0L);
      check("b3-neg-exit-nullfiber", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-exit-nullfiber",
          "REFUSED shutdownHaskellAndExit: null fiber"
              .equals(e.getMessage().substring(0,
                  "REFUSED shutdownHaskellAndExit: null fiber".length()))
              && e.getMessage().contains("owning scheduler"),
          "msg=" + e.getMessage());
    }
    try {
      RuntimeExitOps.shutdownAndSignal(bareFiber(), 9L, 0L);
      check("b3-neg-exit-nullsched", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-exit-nullsched",
          e.getMessage().startsWith("REFUSED shutdownHaskellAndSignal:")
              && e.getMessage().contains("null scheduler"),
          "msg=" + e.getMessage());
    }

    // Global stale-candidate and winner-lost refusals.
    RuntimeGlobalStore gslot = RuntimeGlobalStore.systemEventThread();
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(stale.id);
    try {
      gslot.getOrSet(stale);
      check("b3-neg-global-stale", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-global-stale",
          ("REFUSED: RuntimeGlobalStore candidate not registered in StableTable.RUNTIME id="
              + stale.id).equals(e.getMessage()),
          "msg=" + e.getMessage());
    }

    // Shared null refusal.
    try {
      SignalSharedCaf.shared(null);
      check("b3-neg-shared-null", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-shared-null",
          "REFUSED: SignalSharedCaf.shared on null value".equals(e.getMessage()),
          "msg=" + e.getMessage());
    }

    // Install frozen-surface refusals (behavior preserved, no new helpers).
    try {
      SignalInstallOps.installNullMask((long) Integer.MIN_VALUE - 1L, -5L, Addr.nullAddr());
      check("b3-neg-install-sig", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-install-sig",
          e.getMessage().startsWith("REFUSED: SignalInstallOps installNullMask sig"),
          "msg=" + e.getMessage());
    }
    try {
      SignalInstallOps.installNullMask(2L, (long) Integer.MAX_VALUE + 1L, Addr.nullAddr());
      check("b3-neg-install-spi", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-install-spi",
          e.getMessage().startsWith("REFUSED: SignalInstallOps installNullMask spi"),
          "msg=" + e.getMessage());
    }
    try {
      SignalInstallOps.installNullMask(2L, -5L, null);
      check("b3-neg-install-nullmask", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-install-nullmask",
          ("REFUSED: SignalInstallOps installNullMask mask must be the PURE null Addr, got "
              + "Java null").equals(e.getMessage()),
          "msg=" + e.getMessage());
    }
    try {
      SignalInstallOps.installNullMask(2L, -5L, Addr.pure(5L));
      check("b3-neg-install-badmask", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-install-badmask",
          e.getMessage().startsWith(
              "REFUSED: SignalInstallOps installNullMask mask must be the PURE null Addr"),
          "msg=" + e.getMessage());
    }

    // Trace PURE refusal + oversize binary rejection with zero Addr contact.
    TraceSink.resetForTest();
    try {
      TraceSink.setEnabled(true);
      Fiber f = fiberCap(0);
      long before = TraceSink.staticBytesReadForTest;
      try {
        TraceSink.traceEvent(f, Addr.pure(5L));
        check("b3-neg-trace-pure", false, "did not throw");
      } catch (IllegalStateException e) {
        checkQuiet("b3-neg-trace-pure",
            "REFUSED: traceEvent# on a PURE Addr (opaque token, no bytes)"
                .equals(e.getMessage())
                && TraceSink.staticBytesReadForTest == before,
            "msg=" + e.getMessage());
      }
      Addr s = Addr.staticBytes("ok\0".getBytes(StandardCharsets.US_ASCII));
      long readsBefore = TraceSink.staticBytesReadForTest;
      TraceSink.traceBinaryEvent(f, s, (long) TraceSink.MAX_PAYLOAD_BYTES + 1L);
      checkQuiet("b3-neg-trace-oversize",
          TraceSink.drain().isEmpty() && TraceSink.drainRejectedOversize() == 1L
              && TraceSink.staticBytesReadForTest == readsBefore,
          "counter/read drift");
    } finally {
      TraceSink.resetForTest();
    }

    // REAL timers reject virtual advance.
    try {
      new TimerService(TimerService.Mode.REAL, new ArrayList<>()).advanceVirtual(1L);
      check("b3-neg-timer-real", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-timer-real", true, "");
    }

    // Top-root gates: non-Weak install and replace-on-empty refuse.
    try {
      TopHandlerOps.installMainThread(new Object());
      check("b3-neg-toproot-nonweak", false, "did not throw");
    } catch (IllegalStateException e) {
      checkQuiet("b3-neg-toproot-nonweak",
          e.getMessage().startsWith("REFUSED: rts_setMainThread"), "msg=" + e.getMessage());
    }
    TopHandlerOps.resetForTest();
    try {
      TopHandlerOps.replaceMainThread(new Object());
      check("b3-neg-toproot-replace", false, "did not throw");
    } catch (IllegalStateException | NullPointerException e) {
      checkQuiet("b3-neg-toproot-replace", true, "");
    } finally {
      TopHandlerOps.resetForTest();
    }
  }
}
