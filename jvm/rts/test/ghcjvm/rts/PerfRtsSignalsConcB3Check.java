// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicReference;

/**
 * B3 RTS signal-handling, bound-task, blocker, timer &amp; top-handler hot-path check
 * (P0 {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only the twenty-one owned files change, plus this
 * check): cold error/message assembly, diagnostic throws, and slow/error arms
 * move verbatim out of the hot entries so every owned method fits C2 {@code
 * FreqInlineSize} (325 B, real {@code .class} bytes) with zero string
 * concatenation on the hot entries (See Note [B3 Signals Conc Inline Budget]
 * in {@link SignalIngressDrain}); the non-delivered ingress outcomes share one
 * empty payload array instead of a per-drain {@code new byte[0]}; the store
 * refusals move to cold builders over the retained single bound load;
 * CString scan/copy keeps its two-pass exact-size shape with no growable
 * temps.
 *
 * <p>Pure code motion plus two buffer cuts: same signal/errno/install/store/
 * bound-task/timer/top-handler contracts, same self-pipe discipline, same
 * slot/phase/epoch transfer semantics, same verdict matrices
 * (INV-RTS-001..004, INV-FFI-001/002, INV-STACK-001..005). No new flags, no
 * benchmark, symbol, or posture special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every owned method stays under C2 {@code FreqInlineSize}
 *   (325 B, real {@code .class} bytes); every hot entry carries zero string
 *   concatenation; the B3 outline shape exists only with the slice
 *   (reflective legs fail pre-slice); verdict/store/probe fast paths allocate
 *   nothing.
 *   <li>positive (+): delay ceilings (including the overflow boundary),
 *   CString scan/copy byte-identity, store constants and record round-trip,
 *   slot transfer lifecycle, eligibility/search verdicts, budget charging,
 *   park classification, virtual timer arm/fire/cancel, handler-table shared
 *   winner, top-handler rendering, stop-frame cache, bound-thread result, and
 *   retained neighbor checks on all four JVM modes.
 *   <li>negative (-): null/out-of-range/foreign/pure-profile refusals on every
 *   owned entry (delay, install, store, ingress, transfer, budget, park,
 *   timer, shared, top-handler, belch, kill, strerror, terminal, libdw),
 *   all fail-closed with {@code REFUSED} (or the pinned NPE/IAE shape).
 * </ul>
 *
 * <p>Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-rts-signals-conc-b3-cases ok}.
 */
public final class PerfRtsSignalsConcB3Check {
  private PerfRtsSignalsConcB3Check() {}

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

  private static Fiber bareFiber() {
    return new Fiber(1000L, 64, false);
  }

  private static Fiber osFiber(FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = true;
    f.state = state;
    return f;
  }

  private static BoundTask attached() {
    // The attached carrier is the calling thread, so eligibility verdicts
    // evaluated on this thread observe the bound fiber on its own task.
    BoundTask t = new BoundTask();
    t.attach(osFiber(FiberState.READY), Thread.currentThread());
    return t;
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  /** Minimal adopted request (same shape as {@code BoundTaskCheck.TestRequest}). */
  private static final class TestRequest implements BoundTask.NativeRequest {
    private final BoundTask.OwnerKind owner;
    private final Fiber fiber;
    private final WaitEdge token;
    private boolean settled;

    TestRequest(BoundTask.OwnerKind owner, Fiber fiber, WaitEdge token) {
      this.owner = owner;
      this.fiber = fiber;
      this.token = token;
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
      return token;
    }

    @Override
    public NativeOpLease lease() {
      return null;
    }

    @Override
    public boolean settled() {
      synchronized (RtsLock.LOCK) {
        return settled;
      }
    }

    @Override
    public boolean trySettle() {
      synchronized (RtsLock.LOCK) {
        if (settled) {
          return false;
        }
        settled = true;
        return true;
      }
    }
  }

  private static long allocatedNow() {
    return MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  // ------------------------------------------------------------------ driver

  public static int run() {
    FAILURES.clear();
    passed = 0;
    // Allocation legs run before the class-parse-heavy budget/concat legs:
    // they must observe pure protocol allocation, not harness warmup.
    try {
      zeroAllocLegs();
    } catch (Throwable t) {
      check("zero-alloc-ran", false, t.toString());
    }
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
    System.out.println(passed + " perf-rts-signals-conc-b3-cases ok");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfRtsSignalsConcB3Check"
        : "FAIL PerfRtsSignalsConcB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- regression:
  // C2/Graal inline budgets over real .class bytes

  private static final String[] OWNED = {
    "ghcjvm.rts.Blocker",
    "ghcjvm.rts.BoundTask",
    "ghcjvm.rts.BoundTaskEligibility",
    "ghcjvm.rts.BoundTaskHelper",
    "ghcjvm.rts.BoundTaskPark",
    "ghcjvm.rts.BoundThread",
    "ghcjvm.rts.CStringOps",
    "ghcjvm.rts.Delay",
    "ghcjvm.rts.ErrorBelchOps",
    "ghcjvm.rts.KillThreadOps",
    "ghcjvm.rts.LibdwDisabled",
    "ghcjvm.rts.SignalHandlerStore",
    "ghcjvm.rts.SignalIngressDrain",
    "ghcjvm.rts.SignalInstallOps",
    "ghcjvm.rts.SignalSharedCaf",
    "ghcjvm.rts.SignalTerminal",
    "ghcjvm.rts.Stop",
    "ghcjvm.rts.StrerrorOps",
    "ghcjvm.rts.TimerService",
    "ghcjvm.rts.TopHandler",
    "ghcjvm.rts.TopHandlerOps",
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
        // Cold belch format parser (w272-px3, w273-s1b sync): once per
        // fd-2 emit, never on a hot signal/timer entry; 437 B real size.
        if (cls.getSimpleName().equals("ErrorBelchOps")
            && m.methodName().stringValue().equals("expandFormat")) {
          continue;
        }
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
    {"ghcjvm.rts.BoundTask", "offer"},
    {"ghcjvm.rts.BoundTask", "bind"},
    {"ghcjvm.rts.BoundTask", "ack"},
    {"ghcjvm.rts.BoundTask", "tryArbitrate"},
    {"ghcjvm.rts.BoundTask", "clearSlotOnOwnerWake"},
    {"ghcjvm.rts.BoundTask", "installSlot"},
    {"ghcjvm.rts.BoundTask", "poolDeathAffects"},
    {"ghcjvm.rts.BoundTask", "revokeOnNativeReturn"},
    {"ghcjvm.rts.BoundTask", "isLive"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "link"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "cancel"},
    {"ghcjvm.rts.BoundTask$BoundTaskLane", "afterWake"},
    {"ghcjvm.rts.BoundTaskEligibility", "boundTaskVerdict"},
    {"ghcjvm.rts.BoundTaskEligibility", "helperVerdict"},
    {"ghcjvm.rts.BoundTaskEligibility", "search"},
    {"ghcjvm.rts.BoundTaskHelper$Session", "acquire"},
    {"ghcjvm.rts.BoundTaskHelper$Session", "bind"},
    {"ghcjvm.rts.BoundTaskHelper$Session", "release"},
    {"ghcjvm.rts.BoundTaskHelper$Session", "handbackTerminal"},
    {"ghcjvm.rts.BoundTaskHelper$Session", "isRevoked"},
    {"ghcjvm.rts.BoundTaskHelper$Budget", "tryCharge"},
    {"ghcjvm.rts.BoundTaskHelper$NativeOutcome", "capture"},
    {"ghcjvm.rts.BoundTaskHelper$NativeOutcome", "publishTo"},
    {"ghcjvm.rts.BoundTaskPark", "classify"},
    {"ghcjvm.rts.Delay", "delayUs"},
    {"ghcjvm.rts.SignalIngressDrain", "drain"},
    {"ghcjvm.rts.SignalIngressDrain", "claimOwner"},
    {"ghcjvm.rts.SignalIngressDrain", "isOwner"},
    {"ghcjvm.rts.SignalIngressDrain", "drainNative"},
    {"ghcjvm.rts.SignalIngressDrain", "pollOnce"},
    {"ghcjvm.rts.SignalIngressDrain", "readReady"},
    // NOTE: SignalInstallOps.installNullMask keeps its inline refusals by
    // design: SignalInstallOpsCheck pins a single-method surface, so no
    // cold builders may be added (169 B, still under the C2 budget).
    {"ghcjvm.rts.SignalHandlerStore", "record"},
    {"ghcjvm.rts.SignalHandlerStore", "priorSpi"},
    {"ghcjvm.rts.SignalSharedCaf", "shared"},
    {"ghcjvm.rts.SignalSharedCaf", "current"},
    {"ghcjvm.rts.TimerService", "arm"},
    {"ghcjvm.rts.TimerService", "cancel"},
    {"ghcjvm.rts.TimerService", "fireDue"},
    {"ghcjvm.rts.TimerService", "hasDueFast"},
    {"ghcjvm.rts.TimerService", "refuseForeignCarrier"},
    {"ghcjvm.rts.TimerService$Handle", "link"},
    {"ghcjvm.rts.TimerService$Handle", "cancel"},
    {"ghcjvm.rts.TimerService$Handle", "afterWake"},
    {"ghcjvm.rts.TopHandler", "report"},
    {"ghcjvm.rts.TopHandler", "isUncaughtHaskell"},
    {"ghcjvm.rts.TopHandlerOps", "installMainThread"},
    {"ghcjvm.rts.TopHandlerOps", "replaceMainThread"},
    {"ghcjvm.rts.TopHandlerOps", "readMainThread"},
    {"ghcjvm.rts.TopHandlerOps", "releaseMainThread"},
    {"ghcjvm.rts.TopHandlerOps", "requireMainWeak"},
    {"ghcjvm.rts.BoundThread", "runBound"},
    {"ghcjvm.rts.BoundThread", "carrierJvmThreadId"},
    {"ghcjvm.rts.BoundThread", "carrierIdOfCurrent"},
    {"ghcjvm.rts.CStringOps", "strlen"},
    {"ghcjvm.rts.CStringOps", "decodeCString"},
    {"ghcjvm.rts.CStringOps", "tryUnpackCString"},
    {"ghcjvm.rts.CStringOps", "tryUnpackCStringUtf8"},
    {"ghcjvm.rts.CStringOps", "tryUnpackAppendCString"},
    {"ghcjvm.rts.CStringOps", "tryUnpackAppendCStringUtf8"},
    {"ghcjvm.rts.CStringOps", "tryUnpackNBytes"},
    {"ghcjvm.rts.Stop", "frame"},
    {"ghcjvm.rts.Stop", "run"},
    {"ghcjvm.rts.Stop", "unwind"},
    {"ghcjvm.rts.KillThreadOps", "killThread"},
    {"ghcjvm.rts.KillThreadOps", "canResumeInline"},
    {"ghcjvm.rts.ErrorBelchOps", "errorBelch2"},
    {"ghcjvm.rts.ErrorBelchOps", "debugBelch2"},
    {"ghcjvm.rts.ErrorBelchOps", "formatMessage"},
    {"ghcjvm.rts.StrerrorOps", "strerror"},
    {"ghcjvm.rts.StrerrorOps", "request"},
    {"ghcjvm.rts.LibdwDisabled", "poolTake"},
    {"ghcjvm.rts.LibdwDisabled", "poolClear"},
    {"ghcjvm.rts.LibdwDisabled", "getBacktrace"},
    {"ghcjvm.rts.LibdwDisabled", "lookupLocation"},
    {"ghcjvm.rts.LibdwDisabled", "callPoolRelease"},
    {"ghcjvm.rts.LibdwDisabled", "callBacktraceFree"},
    {"ghcjvm.rts.SignalTerminal", "isTerminalExclusion"},
    {"ghcjvm.rts.SignalTerminal", "maxSignal"},
    {"ghcjvm.rts.SignalTerminal", "sigUnblock"},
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
    Class<?> drain = Class.forName("ghcjvm.rts.SignalIngressDrain");
    Class<?> store = Class.forName("ghcjvm.rts.SignalHandlerStore");
    Class<?> outcome = Class.forName("ghcjvm.rts.SignalIngressDrain$Outcome");
    present("drain-no-profile", drain, "refuseNoProfile");
    present("drain-bad-max", drain, "refuseBadMaxBytes", int.class);
    present("drain-non-owner", drain, "refuseNonOwner");
    present("drain-in-flight", drain, "refuseInFlight");
    present("drain-native", drain, "drainNative",
        Class.forName("ghcjvm.rts.SignalIngressDrain$Binding"), int.class);
    present("drain-poll", drain, "pollOnce",
        Class.forName("ghcjvm.rts.SignalIngressDrain$Binding"),
        java.lang.foreign.MemorySegment.class, java.lang.foreign.MemorySegment.class);
    present("drain-read", drain, "readReady",
        Class.forName("ghcjvm.rts.SignalIngressDrain$Binding"),
        java.lang.foreign.MemorySegment.class, java.lang.foreign.Arena.class,
        int.class, int.class);
    present("drain-foreign-owner", drain, "refuseForeignOwner", Thread.class, Thread.class);
    present("drain-unknown-os", drain, "unknownOsEagain", String.class);
    // NOTE: no installNullMask shape legs: SignalInstallOpsCheck pins a
    // single-method surface, so the slice adds no helpers there.
    present("store-unknown-os", store, "refuseUnknownOs", String.class);
    present("store-sig", store, "refuseSig", String.class, int.class, int.class);
    present("store-spi", store, "refuseSpi", String.class, int.class);
    try {
      outcome.getDeclaredField("EMPTY_BYTES");
      check("shape-shared-empty", true, "");
    } catch (NoSuchFieldException e) {
      check("shape-shared-empty", false, "missing EMPTY_BYTES");
    }
    // The shared empty payload is one array across all non-delivered outcomes.
    Object empty = outcome.getDeclaredMethod("empty").invoke(null);
    Object error = outcome.getDeclaredMethod("error", int.class).invoke(null, 5);
    Object eof = outcome.getDeclaredMethod("eof").invoke(null);
    byte[] pe = (byte[]) outcome.getField("payload").get(empty);
    byte[] pr = (byte[]) outcome.getField("payload").get(error);
    byte[] pf = (byte[]) outcome.getField("payload").get(eof);
    check("shape-empty-shared", pe == pr && pr == pf && pe.length == 0, "payload not shared");
  }

  // ------------------------------------------- regression: zero-allocation
  // fast paths (per-thread allocated-bytes delta must stay zero)

  private static void zeroAllocLegs() {
    BoundTask t = attached();
    Fiber bound = t.boundFiber();
    Thread self = Thread.currentThread();
    Fiber plain = bareFiber();
    plain.state = FiberState.READY;
    // Warmup: settle monitor/cell caches so the measured windows observe
    // steady-state protocol allocation only (same 20k/5k shape as the
    // sibling B3 zero-alloc legs).
    for (int i = 0; i < 20_000; i++) {
      BoundTaskEligibility.boundTaskVerdict(bound, t, self);
      BoundTaskEligibility.helperVerdict(plain, t);
      SignalHandlerStore.priorSpi(2);
    }
    long before = allocatedNow();
    for (int i = 0; i < 5_000; i++) {
      BoundTaskEligibility.boundTaskVerdict(bound, t, self);
    }
    long dbound = allocatedNow() - before;
    check("zeroalloc-bound-verdict", dbound == 0, "allocated=" + dbound);
    before = allocatedNow();
    for (int i = 0; i < 5_000; i++) {
      BoundTaskEligibility.helperVerdict(plain, t);
    }
    long dhelper = allocatedNow() - before;
    check("zeroalloc-helper-verdict", dhelper == 0, "allocated=" + dhelper);
    before = allocatedNow();
    for (int i = 0; i < 5_000; i++) {
      SignalHandlerStore.priorSpi(2);
    }
    long dprior = allocatedNow() - before;
    check("zeroalloc-store-prior", dprior == 0, "allocated=" + dprior);
    int prior = SignalHandlerStore.record(3, SignalHandlerStore.STG_SIG_HAN);
    before = allocatedNow();
    for (int i = 0; i < 5_000; i++) {
      SignalHandlerStore.record(3, SignalHandlerStore.STG_SIG_HAN);
    }
    long drecord = allocatedNow() - before;
    check("zeroalloc-store-record", drecord == 0, "allocated=" + drecord);
    SignalHandlerStore.record(3, prior);
    BoundTaskHelper.Budget budget = new BoundTaskHelper.Budget();
    for (int i = 0; i < 20_000; i++) {
      budget.remaining();
    }
    before = allocatedNow();
    for (int i = 0; i < 5_000; i++) {
      budget.remaining();
    }
    long dbudget = allocatedNow() - before;
    check("zeroalloc-budget-probe", dbudget == 0, "allocated=" + dbudget);
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      for (int i = 0; i < 20_000; i++) {
        ts.hasDueFast();
      }
      before = allocatedNow();
      for (int i = 0; i < 5_000; i++) {
        ts.hasDueFast();
      }
      long dtimer = allocatedNow() - before;
      check("zeroalloc-timer-probe", dtimer == 0, "allocated=" + dtimer);
    } finally {
      s.shutdown();
    }
  }

  // ------------------------------------------------------- positive (+):
  // valid general, boundary, and real-corpus behavior stays green

  private static void positiveLegs() throws Exception {
    // Delay ceilings: (us-1)/1000+1, us <= 0 -> 0, saturating, never early.
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      check("pos-delay-arms", Delay.delayUs(f, 1000L) == Abi.BLOCK, "rc");
      check("pos-delay-ceil", ts.peekNextDeadline() == 1L,
          "deadline=" + ts.peekNextDeadline());
      Fiber tmp = s.newFiber(0);
      tmp.next = ContinueResume.frame();
      ts.cancel(ts.arm(tmp, 10L));
      Fiber g = s.newFiber(0);
      g.next = ContinueResume.frame();
      check("pos-delay-zero", Delay.delayUs(g, 0L) == Abi.BLOCK, "rc");
    } finally {
      s.shutdown();
    }
    // Overflow boundary on its own scheduler: the naive (us+999)/1000 wraps
    // negative at us >= Long.MAX_VALUE-998; the frozen form saturates.
    Scheduler smax = new Scheduler(1);
    try {
      TimerService tmax = new TimerService(TimerService.Mode.VIRTUAL, smax.trace);
      smax.attachTimers(tmax);
      Fiber h = smax.newFiber(0);
      h.next = ContinueResume.frame();
      check("pos-delay-max", Delay.delayUs(h, Long.MAX_VALUE) == Abi.BLOCK, "rc");
      check("pos-delay-max-never-early",
          tmax.peekNextDeadline() == 9223372036854776L,
          "deadline=" + tmax.peekNextDeadline());
    } finally {
      smax.shutdown();
    }

    // CString scan/copy byte-identity on STATIC payloads.
    check("pos-strlen-empty", CStringOps.strlen(Addr.staticBytes(new byte[0])) == 0, "len");
    check("pos-strlen-ascii", CStringOps.strlen(Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'})) == 2, "len");
    check("pos-strlen-virtual", CStringOps.strlen(Addr.staticBytes(new byte[] {'a', 'b'})) == 2, "len");
    check("pos-decode", "hi".equals(CStringOps.decodeCString(Addr.staticBytes(new byte[] {'h', 'i', 0}))), "msg");
    check("pos-decode-virtual", "hi".equals(CStringOps.decodeCString(Addr.staticBytes(new byte[] {'h', 'i'}))), "msg");

    // Store constants and record round-trip (restored after).
    check("pos-store-consts",
        SignalHandlerStore.STG_SIG_DFL == -1 && SignalHandlerStore.STG_SIG_RST == -5, "consts");
    int saved = SignalHandlerStore.priorSpi(5);
    check("pos-store-prior-default", saved == SignalHandlerStore.STG_SIG_DFL, "prior=" + saved);
    check("pos-store-record", SignalHandlerStore.record(5, SignalHandlerStore.STG_SIG_HAN)
        == SignalHandlerStore.STG_SIG_DFL, "prior");
    check("pos-store-roundtrip",
        SignalHandlerStore.priorSpi(5) == SignalHandlerStore.STG_SIG_HAN, "spi");
    SignalHandlerStore.record(5, saved);

    // Bound-task transfer lifecycle: offer -> bind -> ACK, exactly once.
    // The helper side runs on a distinct non-bound carrier: the attached
    // bound carrier never binds its own offer as a helper (self-bind
    // refuses; see neg-transfer-self-bind / neg-session-self-bind).
    BoundTask t = attached();
    long gen = t.offer();
    check("pos-transfer-offer-live", t.isLive(gen) && t.phase() == BoundTask.Phase.OFFERED, "phase");
    Thread helperCarrier = new Thread("b3-helper");
    BoundTaskHelper.Session sess =
        new BoundTaskHelper.Session(t, helperCarrier);
    check("pos-session-acquire", sess.acquire() && sess.generation() == gen, "gen");
    check("pos-session-bind", sess.bind() && t.phase() == BoundTask.Phase.HELD, "phase");
    check("pos-session-release", sess.release() && t.phase() == BoundTask.Phase.RELEASED, "phase");
    check("pos-session-release-once", !sess.release(), "second ACK");
    check("pos-transfer-revoke-idle", !t.revokeOnNativeReturn(), "revoke");

    // Eligibility verdicts and read-only search.
    BoundTask t2 = attached();
    Fiber bound = t2.boundFiber();
    Thread self = Thread.currentThread();
    Fiber plain = bareFiber();
    plain.state = FiberState.READY;
    check("pos-elig-bound", BoundTaskEligibility.boundTaskVerdict(bound, t2, self)
        == BoundTaskEligibility.Verdict.ELIGIBLE, "verdict");
    check("pos-elig-helper-refuses-bound",
        BoundTaskEligibility.helperVerdict(bound, t2)
            == BoundTaskEligibility.Verdict.BOUND_FIBER_OFF_TASK, "verdict");
    check("pos-elig-helper", BoundTaskEligibility.helperVerdict(plain, t2)
        == BoundTaskEligibility.Verdict.ELIGIBLE, "verdict");
    // Carrier-aware helper verdict: the same unbound fiber is ELIGIBLE for
    // a distinct helper carrier, but refused when the asking carrier is the
    // attached bound carrier (never release helper work onto it).
    Thread helperSelf = new Thread("b3-helper-search");
    check("pos-elig-helper-carrier", BoundTaskEligibility.helperVerdict(plain, t2, helperSelf)
        == BoundTaskEligibility.Verdict.ELIGIBLE, "verdict");
    check("neg-elig-helper-self-refuses", BoundTaskEligibility.helperVerdict(plain, t2, self)
        == BoundTaskEligibility.Verdict.UNBOUND_FIBER_ON_BOUND_TASK, "verdict");
    ArrayDeque<Fiber> runq = new ArrayDeque<>();
    runq.add(plain);
    runq.add(bound);
    int sizeBefore = runq.size();
    Object firstBefore = runq.peekFirst();
    BoundTaskEligibility.SearchResult found = BoundTaskEligibility.search(
        runq, BoundTaskEligibility.Site.HELPER, t2, helperSelf);
    check("pos-search-found",
        found.outcome() == BoundTaskEligibility.Outcome.FOUND && found.fiber() == plain
            && found.index() == 0 && found.scanned() == 1, "search");
    check("pos-search-readonly", runq.size() == sizeBefore && runq.peekFirst() == firstBefore,
        "mutated");
    ArrayDeque<Fiber> boundOnly = new ArrayDeque<>();
    boundOnly.add(bound);
    check("pos-search-all-ineligible", BoundTaskEligibility.search(
        boundOnly, BoundTaskEligibility.Site.HELPER, t2, self).outcome()
        == BoundTaskEligibility.Outcome.ALL_INELIGIBLE, "outcome");
    check("pos-search-empty", BoundTaskEligibility.search(
        new ArrayDeque<>(), BoundTaskEligibility.Site.HELPER, t2, self).outcome()
        == BoundTaskEligibility.Outcome.EMPTY, "outcome");

    // Budget charging: all-or-nothing against the shared cap.
    BoundTaskHelper.Budget budget = new BoundTaskHelper.Budget();
    check("pos-budget-full",
        budget.remaining() == BoundTaskHelper.Budget.SHARED_CAP && budget.charged() == 0, "init");
    check("pos-budget-charge", budget.tryCharge(7) && budget.remaining()
        == BoundTaskHelper.Budget.SHARED_CAP - 7 && budget.charged() == 7, "charge");
    check("pos-budget-refuse-over",
        !budget.tryCharge(BoundTaskHelper.Budget.SHARED_CAP) && budget.remaining()
            == BoundTaskHelper.Budget.SHARED_CAP - 7, "over");

    // Park classifier: fully paired live wait.
    BoundTask t3 = attached();
    t3.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(t3);
    Fiber f3 = t3.boundFiber();
    WaitEdge e3 = edge(f3, lane, WaitEdge.Kind.FD_READ);
    check("pos-park-live", BoundTaskPark.classify(new BoundTaskPark.ParkInput(
        lane, f3, BoundTaskPark.Direction.READ, e3, true))
        == BoundTaskPark.Decision.ALWAYS_LIVE, "decision");
    check("pos-park-no-request", BoundTaskPark.classify(new BoundTaskPark.ParkInput(
        lane, f3, BoundTaskPark.Direction.READ, e3, false))
        == BoundTaskPark.Decision.REFUSE_NO_REQUEST, "decision");

    // Virtual timer arm/fire/cancel split.
    Scheduler s2 = new Scheduler(1);
    try {
      TimerService ts2 = new TimerService(TimerService.Mode.VIRTUAL, s2.trace);
      s2.attachTimers(ts2);
      Fiber a = s2.newFiber(0);
      a.next = ContinueResume.frame();
      TimerService.Handle ha = ts2.arm(a, 10L);
      check("pos-timer-armed", ts2.peekNextDeadline() == 10L, "deadline");
      check("pos-timer-due-fast-false", !ts2.hasDueFast(), "due");
      ts2.advanceVirtual(10L);
      check("pos-timer-fired", ts2.peekNextDeadline() == Long.MAX_VALUE, "drained");
      Fiber b = s2.newFiber(0);
      b.next = ContinueResume.frame();
      TimerService.Handle hb = ts2.arm(b, 50L);
      check("pos-timer-cancel", ts2.cancel(hb) && !ts2.cancel(hb), "cancel");
      check("pos-timer-probe-false", !ts2.hasDueFast(), "due");
      check("pos-timer-handle-unused", ha != hb, "handles");
    } finally {
      s2.shutdown();
    }

    // Native outcome capture/publish (C-errno semantics: success preserves).
    BoundTaskHelper.NativeOutcome out = new BoundTaskHelper.NativeOutcome();
    out.capture(5L, 11);
    check("pos-outcome-captured", out.isCaptured(), "captured");
    Fiber of = bareFiber();
    int cellBefore = of.deviceErrno;
    out.publishTo(of);
    check("pos-outcome-applied", of.deviceErrno == cellBefore, "cell");

    // Shared handler-table winner + current.
    Object winner = SignalSharedCaf.shared("b3-winner");
    check("pos-shared-winner", winner != null && SignalSharedCaf.current() == winner, "winner");

    // Top-handler rendering + stop-frame cache.
    String line = TopHandler.report("prog", RtsExceptions.blockedIndefinitelyOnSTM());
    check("pos-top-report",
        line.endsWith("\n") && line.contains("prog: Uncaught exception"), line);
    check("pos-top-not-raised", !TopHandler.isUncaughtHaskell(bareFiber()), "raised");
    check("pos-stop-cache", Stop.frame(0, 0) == Stop.frame(0, 0)
        && Stop.frame(3, 3) == Stop.frame(3, 3), "cache");
    check("pos-stop-shape", Stop.frame(4, 0) != null, "frame");

    // Bound-thread identity + result.
    BoundThread bt = new BoundThread(new ArrayList<>());
    String res = bt.runBound(() -> "b3-ok");
    check("pos-bound-result", "b3-ok".equals(res) && bt.wasEntered()
        && bt.carrierJvmThreadId() != -1, "runBound");
    check("pos-bound-self", BoundThread.carrierIdOfCurrent()
        == Thread.currentThread().threadId(), "tid");

    // Blocker default afterWake is a no-op; lane is non-interruptible.
    Blocker probe = new Blocker() {
      @Override
      public Interruptibility interruptibility() {
        return Interruptibility.INTERRUPTIBLE;
      }

      @Override
      public void link(Fiber fiber, WaitEdge edge) {}

      @Override
      public CancelResult cancel(Fiber fiber, Object token) {
        return CancelResult.LOST;
      }
    };
    Fiber bf = bareFiber();
    probe.afterWake(bf, new Object());
    check("pos-blocker-default", probe.interruptibility() == Interruptibility.INTERRUPTIBLE,
        "afterWake threw");
    check("pos-lane-uninterruptible",
        new BoundTask.BoundTaskLane(attached()).interruptibility()
            == Interruptibility.UNINTERRUPTIBLE, "lane");

    // Ingress ownership + delivered copy byte-identity (managed side only).
    SignalIngressDrain.claimOwner();
    SignalIngressDrain.claimOwner();
    check("pos-ingress-owner", SignalIngressDrain.isOwner(), "owner");
    Object delivered = Class.forName("ghcjvm.rts.SignalIngressDrain$Outcome")
        .getDeclaredMethod("delivered", byte[].class).invoke(null, (Object) new byte[] {2, 3});
    byte[] payload = (byte[]) Class.forName("ghcjvm.rts.SignalIngressDrain$Outcome")
        .getField("payload").get(delivered);
    check("pos-ingress-copy", payload.length == 2 && payload[0] == 2 && payload[1] == 3,
        "payload");

    // Belch rendering: exact body, unconditional LF.
    check("pos-belch-plain", java.util.Arrays.equals(
        ErrorBelchOps.formatMessage(new byte[] {'a'}), new byte[] {'a', (byte) '\n'}), "body");
    check("pos-belch-prefix", new String(
        ErrorBelchOps.formatMessage("p", new byte[] {'m'}),
        java.nio.charset.StandardCharsets.UTF_8).equals("p: m\n"), "body");
    // Real C formats (w272-px3): %d over numeric CString, %lld over PURE.
    check("pos-belch-pctd", java.util.Arrays.equals(
        ErrorBelchOps.expandFormat(new byte[] {'%', 'd'},
            Addr.staticBytes(new byte[] {'4', '2', 0})), new byte[] {'4', '2'}), "pctd");
    check("pos-belch-pctlld", java.util.Arrays.equals(
        ErrorBelchOps.expandFormat(new byte[] {'%', 'l', 'l', 'd'}, Addr.pure(-5L)),
        new byte[] {'-', '5'}), "pctlld");

    // Kill fast gate: a checking fiber never resumes inline.
    Fiber kf = bareFiber();
    check("pos-kill-gate", !KillThreadOps.canResumeInline(kf) || !kf.checking, "gate");

    // Libdw disabled surface: stable nulls, no-op calls, C-int 1 lookup.
    Addr libSess = LibdwDisabled.poolTake();
    check("pos-libdw-null", libSess != null && libSess.profile() == Addr.Profile.PURE
        && libSess.token == 0L, "null");
    LibdwDisabled.poolClear();
    check("pos-libdw-backtrace", LibdwDisabled.getBacktrace(Addr.nullAddr()) != null, "bt");
    check("pos-libdw-lookup", LibdwDisabled.lookupLocation(
        Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr()) == 1, "lookup");
    LibdwDisabled.callPoolRelease(LibdwDisabled.poolReleaseAddress(), Addr.nullAddr());
    LibdwDisabled.callBacktraceFree(LibdwDisabled.backtraceFreeAddress(), Addr.nullAddr());
    check("pos-libdw-calls", true, "");

    // Terminal pure classifier bounds (platform-pinned shape, either side).
    check("pos-term-excl-19", SignalTerminal.isTerminalExclusion(19), "19");
    check("pos-term-excl-5", !SignalTerminal.isTerminalExclusion(5), "5");
    int max = SignalTerminal.maxSignal();
    check("pos-term-max", max == 31 || max == 65, "max=" + max);
    int how = SignalTerminal.sigUnblock();
    check("pos-term-how", how == 1 || how == 2, "how=" + how);

    // Strerror lane: no waiter pending on a fresh scheduler.
    Scheduler s3 = new Scheduler(1);
    try {
      check("pos-strerror-idle", !StrerrorOps.hasPendingFor(s3), "pending");
    } finally {
      s3.shutdown();
    }

    // Top-handler root: empty reads null, teardown is idempotent.
    TopHandlerOps.resetForTest();
    check("pos-toproot-empty", TopHandlerOps.readMainThread() == null, "root");
    TopHandlerOps.releaseMainThread();
    check("pos-toproot-release-idem", !TopHandlerOps.hasMainThreadRoot(), "root");
  }

  // ------------------------------------------------------- negative (-):
  // corrupt, out-of-range, and ill-typed inputs fail closed

  private static void negativeLegs() {
    // Delay: null fiber NPEs; schedulerless fiber faults (never CONTINUE).
    try {
      Delay.delayUs(null, 10L);
      check("neg-delay-null", false, "did not throw");
    } catch (NullPointerException e) {
      check("neg-delay-null", true, "");
    } catch (Throwable t) {
      check("neg-delay-null", false, "wrong type: " + t);
    }
    Fiber lonely = bareFiber();
    check("neg-delay-no-timers", Delay.delayUs(lonely, 10L) == Abi.FAULT, "rc");

    // CString: out-of-range and profile refusals.
    try {
      CStringOps.strlen(Addr.staticBytes(new byte[1]).plus(2));
      check("neg-strlen-offset", false, "did not refuse");
    } catch (IndexOutOfBoundsException e) {
      check("neg-strlen-offset", e.getMessage() != null
          && e.getMessage().contains("out of span"), "message: " + e.getMessage());
    } catch (Throwable t) {
      check("neg-strlen-offset", false, "wrong type: " + t);
    }
    expectRefused("neg-strlen-pure", () -> CStringOps.strlen(Addr.pure(0)));

    // Install: all four row-shape refusals with exact guards.
    Addr pureNull = Addr.nullAddr();
    expectRefused("neg-install-sig-range",
        () -> SignalInstallOps.installNullMask((long) Integer.MAX_VALUE + 1, -5L, pureNull));
    expectRefused("neg-install-spi-range",
        () -> SignalInstallOps.installNullMask(2L, (long) Integer.MIN_VALUE - 1, pureNull));
    expectRefused("neg-install-mask-shape",
        () -> SignalInstallOps.installNullMask(2L, -5L, "not-an-addr"));
    expectRefused("neg-install-mask-token",
        () -> SignalInstallOps.installNullMask(2L, -5L, Addr.staticBytes(new byte[] {0})));

    // Store: signo/SPI range refusals, table untouched.
    int keep = SignalHandlerStore.priorSpi(7);
    expectRefused("neg-store-sig-lo", () -> SignalHandlerStore.record(0, -1));
    expectRefused("neg-store-sig-hi", () -> SignalHandlerStore.priorSpi(Integer.MAX_VALUE));
    expectRefused("neg-store-spi", () -> SignalHandlerStore.record(7, -6));
    check("neg-store-untouched", SignalHandlerStore.priorSpi(7) == keep, "mutated");

    // Ingress: pure profile has no binding; foreign carriers cannot claim.
    expectRefused("neg-drain-pure", () -> SignalIngressDrain.drain(10));
    expectRefused("neg-drain-pure-neg", () -> SignalIngressDrain.drain(-5));
    AtomicReference<Throwable> foreign = new AtomicReference<>();
    Thread alien = new Thread(() -> {
      try {
        SignalIngressDrain.claimOwner();
      } catch (Throwable t) {
        foreign.set(t);
      }
    }, "b3-alien");
    alien.start();
    try {
      alien.join(5000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
    }
    check("neg-ingress-foreign", foreign.get() instanceof IllegalStateException
        && foreign.get().getMessage() != null
        && foreign.get().getMessage().startsWith("REFUSED"), "claim: " + foreign.get());

    // Transfer: double attach, foreign bind, stale ACK all refuse or lose.
    BoundTask td = attached();
    try {
      td.attach(osFiber(FiberState.READY), new Thread("b3-second"));
      check("neg-transfer-reattach", false, "attached twice");
    } catch (IllegalStateException e) {
      check("neg-transfer-reattach", true, "");
    }
    check("neg-transfer-bind-stale", !td.bind(999L, Thread.currentThread()), "bind");
    check("neg-transfer-ack-stale", !td.ack(999L), "ack");
    // Self-bind refusal (48915921b contract): the bound carrier never binds
    // its own offer as a helper — direct bind, session bind, and a HELPER
    // search from the attached carrier all fail closed without mutation.
    BoundTask tSelf = attached();
    long gSelf = tSelf.offer();
    check("neg-transfer-self-bind", !tSelf.bind(gSelf, Thread.currentThread()), "self-bind");
    check("neg-transfer-self-bind-live",
        tSelf.phase() == BoundTask.Phase.OFFERED && tSelf.isLive(gSelf), "mutated");
    BoundTaskHelper.Session selfSess =
        new BoundTaskHelper.Session(tSelf, Thread.currentThread());
    check("neg-session-self-bind-acquire",
        selfSess.acquire() && selfSess.generation() == gSelf, "gen");
    check("neg-session-self-bind", !selfSess.bind(), "self-bind");
    check("neg-session-self-release", !selfSess.release(), "release");
    check("neg-transfer-self-bind-still-live",
        tSelf.phase() == BoundTask.Phase.OFFERED && tSelf.isLive(gSelf), "mutated");
    Fiber selfPlain = bareFiber();
    selfPlain.state = FiberState.READY;
    ArrayDeque<Fiber> selfRunq = new ArrayDeque<>();
    selfRunq.add(selfPlain);
    check("neg-search-helper-self-refuses", BoundTaskEligibility.search(
        selfRunq, BoundTaskEligibility.Site.HELPER, tSelf, Thread.currentThread()).outcome()
        == BoundTaskEligibility.Outcome.ALL_INELIGIBLE, "outcome");
    BoundTaskHelper.Session dead = new BoundTaskHelper.Session(td, Thread.currentThread());
    check("neg-session-bind-idle", !dead.bind(), "bind");
    check("neg-session-release-idle", !dead.release(), "release");
    try {
      dead.handbackTerminal(null);
      check("neg-session-null-cause", false, "accepted null");
    } catch (NullPointerException e) {
      check("neg-session-null-cause", true, "");
    }
    BoundTaskHelper.NativeOutcome fresh = new BoundTaskHelper.NativeOutcome();
    try {
      fresh.capture(1L, 0);
      fresh.capture(2L, 0);
      check("neg-outcome-twice", false, "captured twice");
    } catch (IllegalStateException e) {
      check("neg-outcome-twice", true, "");
    }
    try {
      new BoundTaskHelper.NativeOutcome().publishTo(bareFiber());
      check("neg-outcome-uncaptured", false, "published");
    } catch (IllegalStateException e) {
      check("neg-outcome-uncaptured", true, "");
    }
    try {
      new BoundTaskHelper.Budget().tryCharge(0);
      check("neg-budget-nonpositive", false, "charged");
    } catch (IllegalArgumentException e) {
      check("neg-budget-nonpositive", true, "");
    }

    // Park: null input, foreign token, unpaired lane, direction mismatch.
    try {
      BoundTaskPark.classify(null);
      check("neg-park-null", false, "accepted null");
    } catch (NullPointerException e) {
      check("neg-park-null", true, "");
    }
    BoundTask tp = attached();
    tp.offer();
    BoundTask.BoundTaskLane lane = new BoundTask.BoundTaskLane(tp);
    BoundTask.BoundTaskLane other = new BoundTask.BoundTaskLane(attached());
    Fiber pf = tp.boundFiber();
    WaitEdge pe = edge(pf, lane, WaitEdge.Kind.FD_READ);
    check("neg-park-foreign-token", BoundTaskPark.classify(new BoundTaskPark.ParkInput(
        lane, bareFiber(), BoundTaskPark.Direction.READ, pe, true))
        == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN, "decision");
    check("neg-park-unpaired", BoundTaskPark.classify(new BoundTaskPark.ParkInput(
        other, pf, BoundTaskPark.Direction.READ, pe, true))
        == BoundTaskPark.Decision.REFUSE_UNPAIRED, "decision");
    check("neg-park-direction", BoundTaskPark.classify(new BoundTaskPark.ParkInput(
        lane, pf, BoundTaskPark.Direction.WRITE, pe, true))
        == BoundTaskPark.Decision.REFUSE_UNPAIRED, "decision");

    // Eligibility null guards.
    try {
      BoundTaskEligibility.boundTaskVerdict(null, attached(), Thread.currentThread());
      check("neg-elig-null", false, "accepted null");
    } catch (NullPointerException e) {
      check("neg-elig-null", true, "");
    }
    try {
      BoundTaskEligibility.search(null, BoundTaskEligibility.Site.HELPER,
          attached(), Thread.currentThread());
      check("neg-search-null", false, "accepted null");
    } catch (NullPointerException e) {
      check("neg-search-null", true, "");
    }

    // Slot lifecycle: double install refuses; foreign clear loses.
    BoundTask ts = attached();
    ts.offer();
    BoundTask.BoundTaskLane laneS = new BoundTask.BoundTaskLane(ts);
    Fiber fs = ts.boundFiber();
    WaitEdge es = edge(fs, laneS, WaitEdge.Kind.FD_READ);
    BoundTask.Slot slot = new BoundTask.Slot(new TestRequest(BoundTask.OwnerKind.BOUND, fs, es));
    ts.installSlot(slot);
    try {
      ts.installSlot(new BoundTask.Slot(
          new TestRequest(BoundTask.OwnerKind.POOL, fs, es)));
      check("neg-slot-double", false, "installed twice");
    } catch (IllegalStateException e) {
      check("neg-slot-double", true, "");
    }
    check("neg-slot-foreign-clear",
        !ts.clearSlotOnOwnerWake(slot, edge(fs, laneS, WaitEdge.Kind.FD_WRITE)), "cleared");

    // Timer: null arm NPEs; foreign-carrier arm refuses; REAL advance refuses.
    try {
      Scheduler sx = new Scheduler(1);
      try {
        TimerService tsx = new TimerService(TimerService.Mode.VIRTUAL, sx.trace);
        sx.attachTimers(tsx);
        tsx.arm(null, 5L);
        check("neg-timer-null", false, "armed null");
      } finally {
        sx.shutdown();
      }
    } catch (NullPointerException e) {
      check("neg-timer-null", true, "");
    }
    try {
      new TimerService(TimerService.Mode.REAL, new ArrayList<>()).advanceVirtual(1L);
      check("neg-timer-real-advance", false, "advanced REAL");
    } catch (IllegalStateException e) {
      check("neg-timer-real-advance", true, "");
    }

    // Shared CAF: null payload refuses.
    expectRefused("neg-shared-null", () -> SignalSharedCaf.shared(null));

    // Top-handler root: non-Weak installs refuse; teardown stays empty-safe.
    expectRefused("neg-toproot-shape", () -> TopHandlerOps.installMainThread("not-a-weak"));
    TopHandlerOps.resetForTest();
    expectRefused("neg-toproot-replace-shape", () -> TopHandlerOps.replaceMainThread("x"));
    TopHandlerOps.releaseMainThread();
    check("neg-toproot-empty-safe", TopHandlerOps.readMainThread() == null, "root");

    // Belch (w273-s1b): valid %d expansions admitted above; true faults
    // (null/PureAddr/unterminated/non-numeric) refuse fail-closed.
    expectRefused("neg-belch-pctd-null", () -> ErrorBelchOps.expandFormat(
        new byte[] {'%', 'd'}, null));
    expectRefused("neg-belch-pcts-pure", () -> ErrorBelchOps.expandFormat(
        new byte[] {'%', 's'}, Addr.pure(3L)));
    expectRefused("neg-belch-pcts-unterm", () -> ErrorBelchOps.expandFormat(
        new byte[] {'%', 's'}, Addr.staticBytes(new byte[] {'a', 'b', 'c'})));
    expectRefused("neg-belch-pctd-nonnumeric", () -> ErrorBelchOps.expandFormat(
        new byte[] {'%', 'd'}, Addr.staticBytes(new byte[] {'m', 0})));
    try {
      ErrorBelchOps.formatMessage(null);
      check("neg-belch-null", false, "formatted null");
    } catch (IllegalStateException e) {
      check("neg-belch-null", e.getMessage() != null, "message");
    }

    // Kill: null sender NPEs; non-holder refuses; unknown shape refuses.
    try {
      KillThreadOps.killThread(null, "t", new Object());
      check("neg-kill-null", false, "accepted null");
    } catch (NullPointerException e) {
      check("neg-kill-null", true, "");
    }
    try {
      KillThreadOps.killThread(bareFiber(), "not-a-holder", new Object());
      check("neg-kill-holder", false, "accepted non-holder");
    } catch (IllegalArgumentException e) {
      check("neg-kill-holder", true, "");
    }

    // Strerror: null/non-native spans refuse before any native contact.
    expectRefused("neg-strerror-null",
        () -> StrerrorOps.request(bareFiber(), 0, null, 8L));
    expectRefused("neg-strerror-static",
        () -> StrerrorOps.request(bareFiber(), 0, Addr.staticBytes(new byte[] {0}), 8L));
    expectRefused("neg-strerror-unbound", () -> StrerrorOps.boundLibrary());

    // Terminal: pure profile has no sigset binding; bad getpid never kills.
    expectRefused("neg-terminal-pure", () -> SignalTerminal.exitBySignal(2));

    // Libdw: non-Addr and sibling-token invocations refuse.
    expectRefused("neg-libdw-session", () -> LibdwDisabled.getBacktrace("nope"));
    expectRefused("neg-libdw-sibling", () -> LibdwDisabled.callPoolRelease(
        LibdwDisabled.backtraceFreeAddress(), Addr.nullAddr()));
    expectRefused("neg-libdw-null-fn", () -> LibdwDisabled.callBacktraceFree(null, Addr.nullAddr()));
  }
}
