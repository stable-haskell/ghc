// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 JVM RTS event/IO hot-path check (P0 {@code perf-parity-100pct}).
 *
 * <p>Slice under test (only the nine owned event/IO files change, plus this
 * check): cold refusal/diagnostic string builders stay out of the hot entries
 * so every owned method fits C2 {@code FreqInlineSize} (325 B) with zero
 * string concatenation on the hot entries; the dup-route path shares one
 * {@code Long} boxing between the table get and the closed-set probe; the
 * per-wake/detach unlinks run explicit loops with no capturing
 * {@code removeIf} lambda (one {@code Predicate} alloc per wake otherwise).
 *
 * <p>Pure allocation cuts with identical contracts: same first-winner store
 * mechanics, same fd routing/admit/closed rules, same errno set-on-reject
 * contract, same unlink selectivity, same refusal classes and byte-identical
 * messages, same masking behavior (no interrupt API touched anywhere on
 * these paths; INV-RTS-001..002, INV-STACK-001..005). No new flags, no
 * benchmark, symbol, or posture special-casing (INV-QUAL-006).
 *
 * <p>INV-QUAL-007 mapping (all legs live in this module):
 *
 * <ul>
 *   <li>regression: every owned method stays under C2 {@code FreqInlineSize}
 *   (325 B, real {@code .class} bytes); every hot entry carries zero string
 *   concatenation; the B3 outline/unlink shape exists only with the slice
 *   (reflective legs fail pre-slice); the std-fd probe allocates nothing;
 *   <li>positive (+): fresh-GET nullAddr symmetry on both store families,
 *   first-winner round-trips, the fd routing matrix (std, dup, closed,
 *   per-descriptor close isolation), the root-drive outcome matrix, the
 *   afterWake unlink selectivity, and empty-detach silence;
 *   <li>negative (-): non-stable/non-StablePtr refusals on all four store
 *   legs with the exact pre-slice classes and messages, bad-dup
 *   misconfiguration, bad dup-map keys/targets, null worker lane, and
 *   invalid drive caps, in every mode including ambient {@code allowUserFfi}
 *   (JIT and {@code -Xint}).
 * </ul>
 *
 * <p>General-purpose: synthetic carriers, descriptors, and probes only, no
 * workload identity. None of the nine owned files reads
 * {@code ghcjvm.allowUserFfi} (or any flag), so every leg below is
 * flag-independent by construction; the {@code ffi} / {@code ffi-xint}
 * lanes of the triad prove the identical verdicts under ambient
 * {@code -Dghcjvm.allowUserFfi=true} instead of the probe mutating global
 * state. Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero. Tally: {@code
 * perf-rts-event-io-b3-cases ok}.
 */
public final class PerfRtsEventIoB3Check {
  private PerfRtsEventIoB3Check() {}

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

  private static boolean isNullAddr(Object o) {
    return o instanceof Addr a && a.profile() == Addr.Profile.PURE && a.token == 0L;
  }

  /**
   * Whether the runtime is interpreted ({@code -Xint}): allocation legs skip
   * there (pinned by the default-mode run), mirroring the B3 ThreadOps
   * discipline. Reads only the pre-existing {@code java.vm.info} property
   * (zero flag-sprawl surface).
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
      ownedPresentLeg();
    } catch (Throwable t) {
      check("owned-ran", false, t.toString());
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
    System.out.println("perf-rts-event-io-b3-cases ok: " + passed);
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(n == 0
        ? "PASS PerfRtsEventIoB3Check"
        : "FAIL PerfRtsEventIoB3Check (" + n + " legs)");
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- regression:
  // C2/Graal inline budgets over real .class bytes

  /**
   * Load-bearing references to every owned class: the triad compiles this
   * check alone with {@code --source-path}, so javac emits an owned class
   * only when this check references it. Without this leg the budget and
   * concat oracles below would {@code Class.forName} classes that were
   * never compiled.
   */
  private static void ownedPresentLeg() {
    Class<?>[] owned = {
      DevicePoll.class,
      DeviceWorker.class,
      DeviceWrite.class,
      EventManagerStore.class,
      FdReadySafe.class,
      FdRouteWait.class,
      FdWaitOps.class,
      FdWrite.class,
      IOManagerThreadStore.class,
    };
    check("owned-all-nine", owned.length == 9, "len=" + owned.length);
  }

  private static final String[] OWNED = {
    "ghcjvm.rts.DevicePoll",
    "ghcjvm.rts.DeviceWorker",
    "ghcjvm.rts.DeviceWrite",
    "ghcjvm.rts.EventManagerStore",
    "ghcjvm.rts.FdReadySafe",
    "ghcjvm.rts.FdRouteWait",
    "ghcjvm.rts.FdWaitOps",
    "ghcjvm.rts.FdWrite",
    "ghcjvm.rts.IOManagerThreadStore",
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
    {"ghcjvm.rts.DeviceWorker", "write"},
    {"ghcjvm.rts.DeviceWorker", "seekable"},
    {"ghcjvm.rts.DeviceWrite", "write"},
    {"ghcjvm.rts.DeviceWrite", "writeStdout"},
    {"ghcjvm.rts.EventManagerStore", "getOrSet"},
    {"ghcjvm.rts.EventManagerStore", "getOrSetSystemEventThread"},
    {"ghcjvm.rts.EventManagerStore", "getOrSetSystemTimerThread"},
    {"ghcjvm.rts.EventManagerStore", "getOrSetGHCConcSignalSignalHandlerStore"},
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
    {"ghcjvm.rts.FdWaitOps", "waitOn"},
    {"ghcjvm.rts.FdWaitOps", "waitRead"},
    {"ghcjvm.rts.FdWaitOps", "waitWrite"},
    {"ghcjvm.rts.FdWaitOps", "pollReady"},
    {"ghcjvm.rts.FdWaitOps", "fdReadySafe"},
    {"ghcjvm.rts.FdWaitOps", "run"},
    {"ghcjvm.rts.FdWaitOps", "detach"},
    {"ghcjvm.rts.FdWrite", "write"},
    {"ghcjvm.rts.IOManagerThreadStore", "getOrSet"},
    {"ghcjvm.rts.IOManagerThreadStore", "getOrSetSystemEventThreadIOManagerThreadStore"},
    {"ghcjvm.rts.IOManagerThreadStore", "getOrSetSystemTimerThreadIOManagerThreadStore"},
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
    Class<?> events = Class.forName("ghcjvm.rts.EventManagerStore");
    Class<?> iomgr = Class.forName("ghcjvm.rts.IOManagerThreadStore");
    // The store cold-refusal outline: the hot getOrSet delegates both
    // refusal classes to named helpers (the old inline throws are gone).
    present("shape-event-refuse-addr", events, "refuseNonStableAddr",
        String.class, Addr.class);
    present("shape-event-refuse-ptr", events, "refuseNonStablePtr",
        String.class, Object.class);
    present("shape-iomgr-refuse-addr", iomgr, "refuseNonStableAddr",
        String.class, Addr.class);
    present("shape-iomgr-refuse-ptr", iomgr, "refuseNonStablePtr",
        String.class, Object.class);
    // The shared detach unlink: one lane helper serves both global lanes
    // (the old per-lane removeIf lambdas are gone).
    present("shape-detach-lane", Class.forName("ghcjvm.rts.FdWaitOps"), "detachLane",
        Class.forName("ghcjvm.rts.FdWaitOps$FdWaitLane"), Scheduler.class);
  }

  // -------------------------------------------- regression: zero allocation
  // on the std-fd probe

  private static void zeroAllocLegs() {
    if (interpretedMode()) {
      skip("zero-isstd-final", "interpreter allocates; pinned by default mode");
      skip("zero-isstd-zero-alloc", "interpreter allocates; pinned by default mode");
      return;
    }
    // Warmup: settle caches so the measured windows observe steady-state
    // protocol allocation only.
    for (int i = 0; i < 30_000; i++) {
      if (!FdRouteWait.isStdWriteFd(1L) || FdRouteWait.isStdWriteFd(0L)) {
        check("zero-isstd-roundtrip", false, "i=" + i);
        return;
      }
    }
    long tid = Thread.currentThread().threadId();
    long[] deltas = new long[3];
    boolean steady = true;
    for (int w = 0; w < 3; w++) {
      long a0 = MX.getThreadAllocatedBytes(tid);
      for (int i = 0; i < 15_000; i++) {
        if (!FdRouteWait.isStdWriteFd(1L) || !FdRouteWait.isStdWriteFd(2L)
            || FdRouteWait.isStdWriteFd(3L)) {
          steady = false;
        }
      }
      deltas[w] = MX.getThreadAllocatedBytes(tid) - a0;
    }
    check("zero-isstd-final", steady, "probe drifted");
    long min = Math.min(deltas[0], Math.min(deltas[1], deltas[2]));
    check("zero-isstd-zero-alloc", min == 0,
        "deltas=" + deltas[0] + "/" + deltas[1] + "/" + deltas[2]);
  }

  // ---------------------------------------------------------------- positive

  private static void positiveLegs() throws Exception {
    // Fresh-GET symmetry: null and nullAddr carriers yield nullAddr on all
    // four store legs (fresh JVM: no winner yet).
    check("pos-event-get-null",
        isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)), "must be nullAddr");
    check("pos-timer-get-nulladdr",
        isNullAddr(EventManagerStore.getOrSetSystemTimerThread(Addr.nullAddr())),
        "must be nullAddr");
    check("pos-iomgr-event-get-null",
        isNullAddr(IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null)),
        "must be nullAddr");
    check("pos-iomgr-timer-get-null",
        isNullAddr(
            IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(Addr.nullAddr())),
        "must be nullAddr");

    // First-winner round-trip on the event leg, cleaned up afterwards so
    // the program-wide store is left empty.
    StableTable.StablePtr s1 = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.StablePtr s2 = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("pos-event-set-wins",
          EventManagerStore.getOrSetSystemEventThread(s1) == s1, "winner drift");
      check("pos-event-get-winner",
          EventManagerStore.getOrSetSystemEventThread(null) == s1, "winner drift");
      check("pos-event-loser-keeps-winner",
          EventManagerStore.getOrSetSystemEventThread(s2) == s1, "loser won");
    } finally {
      RuntimeGlobalStore.systemEventThread().closeQuiescent();
      for (StableTable.StablePtr sp : new StableTable.StablePtr[] {s1, s2}) {
        if (StableTable.RUNTIME.contains(sp)) {
          StableTable.RUNTIME.free(sp.id);
        }
      }
    }
    check("pos-event-close-empties",
        isNullAddr(EventManagerStore.getOrSetSystemEventThread(null)), "close leaks");

    // Routing matrix: std, dup, closed, and per-descriptor close isolation.
    check("pos-route-stdout",
        FdRouteWait.route(1L, null, null).admitted()
            && FdRouteWait.route(1L, null, null).lane() == FdRouteWait.FdLane.OUT,
        "fd 1 must route OUT");
    check("pos-route-stderr",
        FdRouteWait.route(2L, null, null).admitted()
            && FdRouteWait.route(2L, null, null).lane() == FdRouteWait.FdLane.ERR,
        "fd 2 must route ERR");
    check("pos-route-reject-zero", !FdRouteWait.route(0L, null, null).admitted(), "fd 0");
    check("pos-route-reject-neg", !FdRouteWait.route(-1L, null, null).admitted(), "fd -1");
    check("pos-route-reject-foreign", !FdRouteWait.route(7L, null, null).admitted(), "fd 7");
    Map<Long, Long> dups = Map.of(3L, 1L, 4L, 2L);
    check("pos-route-dup-out",
        FdRouteWait.route(3L, dups, null).lane() == FdRouteWait.FdLane.OUT, "dup 3");
    check("pos-route-dup-err",
        FdRouteWait.route(4L, dups, null).lane() == FdRouteWait.FdLane.ERR, "dup 4");
    check("pos-route-closed-dup",
        !FdRouteWait.route(3L, dups, Set.of(3L)).admitted(), "closed dup must reject");
    check("pos-route-closed-std-open-dup",
        FdRouteWait.route(3L, dups, Set.of(1L)).admitted()
            && !FdRouteWait.route(1L, dups, Set.of(1L)).admitted(),
        "close is per descriptor");
    check("pos-route-worker-out",
        FdRouteWait.workerLane(FdRouteWait.FdLane.OUT) == DeviceWorker.Lane.OUT, "lane map");
    check("pos-route-worker-err",
        FdRouteWait.workerLane(FdRouteWait.FdLane.ERR) == DeviceWorker.Lane.ERR, "lane map");
    check("pos-route-is-std",
        FdRouteWait.isStdWriteFd(1L) && FdRouteWait.isStdWriteFd(2L)
            && !FdRouteWait.isStdWriteFd(0L) && !FdRouteWait.isStdWriteFd(3L),
        "std predicate drift");
    // routeOrSetErrno: reject sets EBADF, admit preserves.
    DeviceErrno.set(4242);
    FdRouteWait.routeOrSetErrno(7L, null, null);
    check("pos-route-errno-ebadf", DeviceErrno.get() == DeviceErrno.EBADF,
        "got=" + DeviceErrno.get());
    DeviceErrno.set(4242);
    FdRouteWait.routeOrSetErrno(1L, null, null);
    check("pos-route-errno-preserved", DeviceErrno.get() == 4242, "got=" + DeviceErrno.get());
    DeviceErrno.set(0);

    // Root-drive outcome matrix (pure probes, no threads involved).
    FdRouteWait.RootWait q = FdRouteWait.driveRoot(() -> false, () -> false, () -> {
      throw new AssertionError("runnable probed off the boundary");
    }, 8);
    check("pos-drive-quiescent",
        q.outcome() == FdRouteWait.RootOutcome.QUIESCENT && q.steps() == 0 && !q.more(),
        "got " + q.outcome());
    FdRouteWait.RootWait p = FdRouteWait.driveRoot(() -> false, () -> true, () -> {
      throw new AssertionError("runnable probed off the boundary");
    }, 8);
    check("pos-drive-pending",
        p.outcome() == FdRouteWait.RootOutcome.PENDING && p.pending(), "got " + p.outcome());
    int[] steps = {0};
    FdRouteWait.RootWait g = FdRouteWait.driveRoot(
        () -> {
          steps[0]++;
          return true;
        },
        () -> false, () -> true, 4);
    check("pos-drive-breach",
        g.outcome() == FdRouteWait.RootOutcome.GUARD_BREACH && g.steps() == 4 && steps[0] == 4,
        "got " + g.outcome() + " steps=" + g.steps());
    FdRouteWait.RootWait f = FdRouteWait.driveRoot(() -> {
      throw new IllegalStateException("boom");
    }, () -> {
      throw new AssertionError("pending probed after fault");
    }, () -> {
      throw new AssertionError("runnable probed after fault");
    }, 8);
    check("pos-drive-fault",
        f.outcome() == FdRouteWait.RootOutcome.FAULT && f.cause() != null, "got " + f.outcome());

    // afterWake unlink selectivity on a private lane (never the global
    // lanes: the shared worker must not observe synthetic waiters).
    FdWaitOps.FdWaitLane lane = new FdWaitOps.FdWaitLane(false);
    Fiber f1 = bareFiber();
    WaitEdge e1 = new WaitEdge(WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f1, 7L);
    WaitEdge e2 = new WaitEdge(WaitEdge.Kind.FD_WRITE,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f1, 9L);
    FdWaitOps.Waiter w1 = new FdWaitOps.Waiter(lane, f1, e1, 5, false, 0L);
    FdWaitOps.Waiter w2 = new FdWaitOps.Waiter(lane, f1, e2, 6, true, 0L);
    lane.waiters.addLast(w1);
    lane.waiters.addLast(w2);
    lane.afterWake(f1, e1);
    check("pos-afterwake-unlinks-token",
        lane.waiters.size() == 1 && lane.waiters.peekFirst() == w2,
        "size=" + lane.waiters.size());
    lane.afterWake(f1, e2);
    check("pos-afterwake-drains", lane.waiters.isEmpty(), "left=" + lane.waiters.size());
    lane.afterWake(f1, e1);
    check("pos-afterwake-idempotent", lane.waiters.isEmpty(), "must not throw");

    // Empty detach is silent (global lanes carry no waiters here).
    try {
      FdWaitOps.detach(null);
      check("pos-detach-empty", true, "");
    } catch (Throwable t) {
      check("pos-detach-empty", false, t.toString());
    }
  }

  // ---------------------------------------------------------------- negative

  private static void negativeLegs() {
    // Exact pre-slice messages survive the cold outlining.
    expectRefusedMsg("neg-event-pure",
        "REFUSED: getOrSetSystemEventThreadEventManagerStore non-stable carrier PURE/7",
        () -> EventManagerStore.getOrSetSystemEventThread(Addr.pure(7)));
    expectRefused("neg-event-object",
        () -> EventManagerStore.getOrSetSystemTimerThread(new Object()));
    expectRefused("neg-signal-native",
        () -> EventManagerStore.getOrSetGHCConcSignalSignalHandlerStore(
            NativeSegment.readOnlyBytes(new byte[8]).addr(0)));
    expectRefusedMsg("neg-iomgr-pure",
        "REFUSED: getOrSetSystemEventThreadIOManagerThreadStore"
            + " non-stable carrier PURE/9",
        () -> IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(Addr.pure(9)));
    expectRefused("neg-iomgr-object",
        () -> IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(new Object()));
    // Stale and foreign-table candidates refuse without mutating state.
    StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr(new Object());
    StableTable.RUNTIME.free(stale.id);
    expectRefused("neg-event-stale",
        () -> EventManagerStore.getOrSetSystemEventThread(stale));
    StableTable foreign = new StableTable();
    Object foreignPtr = foreign.mkPtr(new Object());
    expectRefused("neg-iomgr-foreign",
        () -> IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(foreignPtr));

    // Routing misconfiguration is loud; bad maps are loud at admission.
    try {
      FdRouteWait.route(9L, Map.of(9L, 7L), null);
      check("neg-route-bad-dup", false, "did not refuse");
    } catch (IllegalArgumentException e) {
      check("neg-route-bad-dup",
          "dup target is not 1 or 2: 7".equals(e.getMessage()), "got: " + e.getMessage());
    } catch (Throwable t) {
      check("neg-route-bad-dup", false, "wrong type: " + t);
    }
    try {
      FdRouteWait.validateDupMap(Map.of(1L, 1L));
      check("neg-dupmap-std-key", false, "did not refuse");
    } catch (IllegalArgumentException e) {
      check("neg-dupmap-std-key", true, "");
    }
    try {
      FdRouteWait.validateDupMap(Map.of(3L, 9L));
      check("neg-dupmap-bad-target", false, "did not refuse");
    } catch (IllegalArgumentException e) {
      check("neg-dupmap-bad-target", true, "");
    }
    try {
      FdRouteWait.workerLane(null);
      check("neg-worker-lane-null", false, "did not refuse");
    } catch (IllegalArgumentException e) {
      check("neg-worker-lane-null", true, "");
    }
    // Invalid drive caps refuse before stepping.
    try {
      FdRouteWait.driveRoot(() -> true, () -> false, () -> false, 0);
      check("neg-drive-zero-cap", false, "did not refuse");
    } catch (IllegalArgumentException e) {
      check("neg-drive-zero-cap", true, "");
    }
    try {
      FdRouteWait.driveRoot(null, () -> false, () -> false, 4);
      check("neg-drive-null-stepper", false, "did not refuse");
    } catch (NullPointerException e) {
      check("neg-drive-null-stepper", true, "");
    }
  }
}
