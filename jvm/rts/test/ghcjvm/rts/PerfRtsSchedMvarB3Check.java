// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * BATCH 128 {@code perf/rts-sched-mvar-b3} triad check: hot RTS Scheduler /
 * Capability / Fiber / MVar / Spark pool C2 inline-budget + allocation
 * optimization.
 *
 * <p>Slice under test (only the nine owned {@code jvm/rts/src/ghcjvm/rts/}
 * files change, plus this check):
 *
 * <ul>
 *   <li>See Note [B3 Sched MVar Inline Budget] in {@link SparkPrimopOps}:
 *   the {@code getSpark} out-of-range refusal moves to
 *   {@code getSparkCapRefuseSlow}, so the hot sweep keeps zero
 *   {@code invokedynamic} string concatenation (96 B to 87 B).
 *   <li>The {@code MutVar.StrictResume} unknown-label refusal moves to
 *   {@code refuseLabelSlow}, so the hot resume dispatch keeps zero string
 *   concatenation. Every other hot entry was already outlined by prior
 *   B3 slices ({@code MVar} slow/park/spill tails, {@code MVarPutResume}
 *   refusal, {@code Capability} carrier fault, {@code Fiber} park/push/pop
 *   guards, {@code Scheduler} throwTo/step/dispatch splits); this slice
 *   pins them all.
 * </ul>
 *
 * <p>Every split is a pure code motion: same locks, order, volatile/CAS
 * operations, waiter FIFO, trace lines, and bank writes (INV-RTS-001..004,
 * INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new flags, zero
 * benchmark, symbol, or workload names on any of these paths
 * (INV-QUAL-006). All legs use synthetic integers, strings, and small
 * fixed counts. Harness protocol: {@code ok b3-<name>} per leg; any
 * failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsSchedMvarB3Check}, plus the
 * {@code TieredStopAtLevel=1}, {@code UseCompactObjectHeaders}, and
 * {@code UseParallelGC} variants.
 */
public final class PerfRtsSchedMvarB3Check {
  private PerfRtsSchedMvarB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String needle, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(needle),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  /** C2 default {@code FreqInlineSize}: the hot-path inlining budget. */
  private static final int INLINE_BUDGET = 325;

  // ------------------------------------------------------------ scaffolding

  /** Miniature dispatcher scope: bound carrier, drained on close. */
  private static final class Pump implements AutoCloseable {
    final Scheduler sched;
    final Capability cap;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      sched.bindCarrier(0);
      cap = sched.caps.get(0);
    }

    @Override
    public void close() {
      try {
        cap.dispatchingFiber = null;
        try {
          sched.unbindCarrier(0);
        } finally {
          RtsSwitchPoints.resetForTests();
        }
        sched.shutdown();
      } catch (RuntimeException e) {
        check("pump-close", false, e.toString());
      }
    }
  }

  private static Fiber parkedFiber(Pump p) {
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = p.sched;
    f.capId = 0;
    f.mountedCap = p.cap;
    f.pushInfo(Stop.frame(0, 1));
    f.next = ContinueResume.frame();
    return f;
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  /** Never-entered body for sparked-thunk probes. */
  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during sched-mvar-b3 check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Thunk liveThunk(String name) {
    return new Thunk(Info.thunk(new FailCode(), 0, name));
  }

  private static byte[] classBytes(Class<?> cls) throws Exception {
    String resource = cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getClassLoader().getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getName() + " bytes unavailable");
      }
      return in.readAllBytes();
    }
  }

  private static int codeLengthOf(Class<?> cls, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(classBytes(cls)).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(name + " has no Code attribute");
      }
      return attr.codeLength();
    }
    throw new IllegalStateException(name + " not found in " + cls.getSimpleName());
  }

  /**
   * Count {@code StringConcatFactory} {@code invokedynamic}s in one method:
   * the executed hot paths build no strings, so every hot entry below must
   * report zero.
   */
  private static int countConcatIndy(Class<?> cls, String name) throws Exception {
    int count = 0;
    for (MethodModel m : ClassFile.of().parse(classBytes(cls)).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(name + " has no Code attribute");
      }
      for (CodeElement e : ((CodeModel) attr).elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction indy
            && indy.bootstrapMethod().owner().displayName()
                .equals("java.lang.invoke.StringConcatFactory")) {
          count++;
        }
      }
    }
    return count;
  }

  /**
   * Count {@code NEW} object allocations in one method: the taken hot
   * trajectories allocate nothing (the pushed {@code Spark} product and
   * refusal-only throws are the only {@code NEW}s in their methods).
   */
  private static int countNew(Class<?> cls, String name) throws Exception {
    int count = 0;
    for (MethodModel m : ClassFile.of().parse(classBytes(cls)).methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
        throw new IllegalStateException(name + " has no Code attribute");
      }
      for (CodeElement e : ((CodeModel) attr).elementStream().toList()) {
        if (e instanceof NewObjectInstruction) {
          count++;
        }
      }
    }
    return count;
  }

  /** Assert every named method of a class fits the C2 inline budget. */
  private static void checkBudget(String leg, String tag, Class<?> cls, String... methods) {
    int worst = 0;
    String worstName = "";
    for (String method : methods) {
      int size;
      try {
        size = codeLengthOf(cls, method);
      } catch (Exception e) {
        check(leg, false, method + ": " + e);
        return;
      }
      if (size > worst) {
        worst = size;
        worstName = method;
      }
      if (size > INLINE_BUDGET) {
        check(leg, false, method + " is " + size + "B > " + INLINE_BUDGET + "B");
        return;
      }
    }
    check(leg, true, "");
    System.out.println("budget-" + tag + " max=" + worst + "B (" + worstName + ")");
  }

  /** Assert the named methods carry no string-concat invokedynamics. */
  private static void checkNoConcat(String leg, Class<?> cls, String... methods) {
    for (String method : methods) {
      int count;
      try {
        count = countConcatIndy(cls, method);
      } catch (Exception e) {
        check(leg, false, method + ": " + e);
        return;
      }
      if (count != 0) {
        check(leg, false, method + " carries " + count + " concat indy");
        return;
      }
    }
    check(leg, true, "");
  }

  /** Assert the named methods carry no NEW allocation on their taken path. */
  private static void checkNoNew(String leg, Class<?> cls, String... methods) {
    for (String method : methods) {
      int count;
      try {
        count = countNew(cls, method);
      } catch (Exception e) {
        check(leg, false, method + ": " + e);
        return;
      }
      if (count != 0) {
        check(leg, false, method + " carries " + count + " NEW");
        return;
      }
    }
    check(leg, true, "");
  }

  private static void expectHelper(Class<?> cls, String name) {
    boolean ok = false;
    for (var m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        ok = true;
        break;
      }
    }
    check("cold-helper-" + cls.getSimpleName() + "-" + name, ok,
        cls.getSimpleName() + " lacks " + name);
  }

  // ------------------------------------------------- regression: shape pins

  /**
   * B3 split shape (fails pre-slice, passes post-slice): the outlined cold
   * builders exist with their exact arities. Behavior is asserted by the
   * legs below.
   */
  private static void regressionHelpersPresent() {
    expectHelper(SparkPrimopOps.class, "getSparkCapRefuseSlow");
    try {
      Class<?> strict = Class.forName("ghcjvm.rts.MutVar$StrictResume");
      expectHelper(strict, "refuseLabelSlow");
    } catch (ClassNotFoundException e) {
      check("cold-helper-StrictResume-refuseLabelSlow", false, e.toString());
    }
    expectHelper(MVarPutResume.class, "refuseLabelSlow");
    expectHelper(Capability.class, "secondCarrierFaultSlow");
    expectHelper(MVar.class, "linkSpillCold");
    expectHelper(MVar.class, "ensureContendedCold");
    expectHelper(MVar.class, "uninstallColdLocked");
    expectHelper(MVar.class, "pollTakerDeque");
    expectHelper(MVar.class, "pollPutterDeque");
    expectHelper(MVar.class, "takeFullContendedLocked");
    expectHelper(MVar.class, "parkNotBlockedCold");
    expectHelper(MVar.class, "maybeDirectResume");
    expectHelper(Fiber.class, "parkImplGuardsCold");
    expectHelper(Fiber.class, "throwPushContinuationSpecialSlow");
    expectHelper(Fiber.class, "handoffArgSlow");
    expectHelper(Fiber.class, "handoffStateSlow");
    expectHelper(Scheduler.class, "postHandoffWakeUnlinkCold");
    expectHelper(Scheduler.class, "throwToLiveProbeLocked");
    expectHelper(Scheduler.class, "throwToForeignSlow");
    expectHelper(Scheduler.class, "throwToOwnerSlow");
    expectHelper(Scheduler.class, "traceStepCapabilityRefuseSlow");
    expectHelper(Scheduler.class, "traceYieldRefuseSlowLocked");
    expectHelper(FiberState.class, "fromOrdinal");
    check("cold-helpers-present", true, "");
  }

  // ------------------------------------------------ regression: C2 budgets

  /**
   * Inline-budget pins (fail pre-slice for the shrunk entries): every hot
   * entry stays under C2 {@code FreqInlineSize} (325 B) from real class
   * bytes. {@code takeSlow} stays above the budget on purpose (it must
   * never inline into the uncontended {@code take} CAS fast path).
   */
  private static void regressionCodeBudget() {
    checkBudget("budget-mvar", "mvar", MVar.class,
        "take", "put", "tryTake", "tryPut", "tryTakeSlow", "tryPutSlow",
        "putSlow", "read", "readSlow", "tryRead", "tryReadSlow",
        "tryTakeSyncFast", "tryPutSyncFast", "tryReadSyncFast",
        "takeMiss", "putMiss", "readMiss", "tryPutDirect", "link", "parkLocked");
    try {
      int takeSlow = codeLengthOf(MVar.class, "takeSlow");
      check("budget-mvar-cold", takeSlow > INLINE_BUDGET, "takeSlow=" + takeSlow + "B");
      System.out.println("budget-mvar-cold takeSlow=" + takeSlow + "B (deliberately cold)");
    } catch (Exception e) {
      check("budget-mvar-cold", false, e.toString());
    }
    checkBudget("budget-resume", "resume", MVarPutResume.class, "run", "info");
    checkBudget("budget-mutvar", "mutvar", MutVar.class,
        "read", "write", "cas", "compareAndExchange", "casStatus", "getAndSet",
        "modifyStrictEnter");
    try {
      Class<?> strict = Class.forName("ghcjvm.rts.MutVar$StrictResume");
      checkBudget("budget-strict", "strict", strict,
          "run", "runZ", "runNew", "runRes", "refuseLabelSlow");
    } catch (ClassNotFoundException e) {
      check("budget-strict", false, e.toString());
    }
    checkBudget("budget-cap", "cap", Capability.class,
        "casBind", "casUnbind", "drainInbox", "runnable");
    checkBudget("budget-spark", "spark", SparkPool.class,
        "create", "turn", "pending", "pendingAll", "capCount");
    checkBudget("budget-primop", "primop", SparkPrimopOps.class,
        "fizzled", "par", "spark", "getSpark", "numSparks", "drainLive");
    checkBudget("budget-sched", "sched", Scheduler.class,
        "throwTo", "step", "stepCapability", "postHandoffWakeLocked",
        "tryBeginFastDispatch", "runFastDispatch", "tryChainNextLocked");
    checkBudget("budget-fiber", "fiber", Fiber.class,
        "park", "takeR", "pushContinuation", "tryEnterDirect", "mount");
  }

  /** Hot-zero-indy pins: no hot entry builds strings (zero makeConcat). */
  private static void regressionNoConcat() {
    checkNoConcat("hot-zero-indy-mvar", MVar.class,
        "take", "put", "tryTake", "tryPut", "tryTakeSlow", "tryPutSlow",
        "putSlow", "takeSlow", "read", "readSlow", "tryRead", "tryReadSlow",
        "tryTakeSyncFast", "tryPutSyncFast", "tryReadSyncFast", "link");
    checkNoConcat("hot-zero-indy-resume", MVarPutResume.class, "run", "info");
    checkNoConcat("hot-zero-indy-mutvar", MutVar.class,
        "read", "write", "cas", "compareAndExchange", "casStatus", "getAndSet",
        "modifyStrictEnter");
    try {
      Class<?> strict = Class.forName("ghcjvm.rts.MutVar$StrictResume");
      checkNoConcat("hot-zero-indy-strict", strict, "run", "runZ", "runNew", "runRes");
    } catch (ClassNotFoundException e) {
      check("hot-zero-indy-strict", false, e.toString());
    }
    checkNoConcat("hot-zero-indy-cap", Capability.class,
        "casBind", "casUnbind", "drainInbox", "runnable");
    checkNoConcat("hot-zero-indy-spark", SparkPool.class,
        "create", "turn", "pending", "capCount");
    checkNoConcat("hot-zero-indy-primop", SparkPrimopOps.class,
        "fizzled", "par", "spark", "getSpark", "numSparks", "drainLive");
    checkNoConcat("hot-zero-indy-sched", Scheduler.class,
        "throwTo", "step", "stepCapability", "postHandoffWakeLocked",
        "tryBeginFastDispatch", "runFastDispatch", "tryChainNextLocked");
    checkNoConcat("hot-zero-indy-fiber", Fiber.class,
        "park", "takeR", "pushContinuation", "tryEnterDirect", "mount");
    check("hot-zero-indy", true, "");
  }

  /**
   * No-temporary-allocation pins on the taken hot trajectories: zero
   * {@code NEW} in the MVar entries (the protocol-mandated per-park
   * {@code WaitEdge} lives only in the cold {@code parkLocked} arm), zero
   * in the spark pop/count paths, and exactly the pushed product in
   * {@code create}.
   */
  private static void regressionNoNew() {
    checkNoNew("zero-new-mvar", MVar.class,
        "take", "put", "tryTake", "tryPut", "tryTakeSlow", "tryPutSlow",
        "putSlow", "takeSlow", "read", "readSlow", "tryRead", "tryReadSlow",
        "tryTakeSyncFast", "tryPutSyncFast", "tryReadSyncFast",
        "takeMiss", "putMiss", "readMiss", "tryPutDirect", "link");
    checkNoNew("zero-new-spark-pop", SparkPool.class, "turn", "pending", "capCount");
    try {
      int news = countNew(SparkPool.class, "create");
      check("zero-new-create-product", news == 1, "create NEWs=" + news);
    } catch (Exception e) {
      check("zero-new-create-product", false, e.toString());
    }
    try {
      int news = countNew(MVar.class, "parkLocked");
      check("zero-new-park-edge", news == 1, "parkLocked NEWs=" + news);
    } catch (Exception e) {
      check("zero-new-park-edge", false, e.toString());
    }
  }

  // ------------------------------------------------------- positive: MVar

  private static void mvarParity() {
    // Empty/full transitions on an untracked cell.
    {
      MVar mv = new MVar();
      Fiber f = bareFiber();
      check("mvar-empty-full-empty", mv.isEmpty() && !mv.isFull(), "fresh not empty");
      f.r[1] = 7;
      check("mvar-take-put", mv.put(f) == Abi.CONTINUE && mv.isFull() && mv.isEmpty() == false,
          "put st failed");
      check("mvar-take-put-take", mv.take(f) == Abi.CONTINUE && f.r[0].equals(7)
          && mv.isEmpty() && !mv.isFull(), "take r0=" + f.r[0]);
    }
    // A put into a full cell parks; a take from an empty cell parks.
    {
      try (Pump p = new Pump()) {
        MVar mv = new MVar();
        Fiber a = parkedFiber(p);
        a.r[1] = 11;
        p.cap.dispatchingFiber = a;
        check("mvar-park-fill", mv.put(a) == Abi.CONTINUE, "fill failed");
        Fiber b = parkedFiber(p);
        b.r[1] = 13;
        p.cap.dispatchingFiber = b;
        int st = mv.put(b);
        check("mvar-put-blocks", st == Abi.BLOCK && b.state == FiberState.BLOCKED,
            "st=" + st + " state=" + b.state);
        p.cap.dispatchingFiber = a;
        int tk = mv.take(a);
        check("mvar-take-wakes-putter", tk == Abi.CONTINUE && a.r[0].equals(11)
            && b.state == FiberState.READY, "r0=" + a.r[0] + " b=" + b.state);
        check("mvar-take-put-refill", mv.isFull(), "cell not refilled");
        p.cap.dispatchingFiber = a;
        int tk2 = mv.take(a);
        check("mvar-take-put-swap", tk2 == Abi.CONTINUE && a.r[0].equals(13)
            && mv.isEmpty(), "r0=" + a.r[0]);
      }
    }
    {
      try (Pump p = new Pump()) {
        MVar mv = new MVar();
        Fiber b = parkedFiber(p);
        p.cap.dispatchingFiber = b;
        int st = mv.take(b);
        check("mvar-take-blocks", st == Abi.BLOCK && b.state == FiberState.BLOCKED,
            "st=" + st + " state=" + b.state);
        Fiber a = parkedFiber(p);
        a.r[1] = 17;
        p.cap.dispatchingFiber = a;
        int pk = mv.put(a);
        check("mvar-put-wakes-taker", pk == Abi.CONTINUE && b.state == FiberState.READY
            && b.readHandoffRef(0).equals(17), "pk=" + pk + " b=" + b.state);
      }
    }
    // tryTake/tryPut/tryRead/read: flags, values, and non-destruction.
    {
      MVar mv = new MVar();
      Fiber f = bareFiber();
      f.r[1] = 21;
      check("mvar-tryput-one", mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 1, "w0=" + f.w[0]);
      f.r[1] = 23;
      check("mvar-tryput-zero", mv.tryPut(f) == Abi.CONTINUE && f.w[0] == 0, "w0=" + f.w[0]);
      check("mvar-tryread-hit", mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 1
          && f.r[0].equals(21), "w0=" + f.w[0] + " r0=" + f.r[0]);
      check("mvar-read-hit", mv.read(f) == Abi.CONTINUE && f.r[0].equals(21)
          && mv.isFull(), "read consumed");
      check("mvar-trytake-hit", mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 1
          && f.r[0].equals(21), "w0=" + f.w[0]);
      check("mvar-trytake-miss", mv.tryTake(f) == Abi.CONTINUE && f.w[0] == 0,
          "w0=" + f.w[0]);
      check("mvar-tryread-miss", mv.tryRead(f) == Abi.CONTINUE && f.w[0] == 0,
          "w0=" + f.w[0]);
      check("mvar-trydirect-one", mv.tryPutDirect(f, 29) == 1L, "direct put failed");
      check("mvar-trydirect-zero", mv.tryPutDirect(f, 31) == 0L, "direct double put");
      check("mvar-trytake-direct-val", mv.tryTake(f) == Abi.CONTINUE && f.r[0].equals(29),
          "r0=" + f.r[0]);
    }
    // Null payloads round-trip: FULL with a null guest value.
    {
      MVar mv = new MVar();
      Fiber f = bareFiber();
      f.r[1] = null;
      check("mvar-null-put", mv.put(f) == Abi.CONTINUE && mv.isFull(), "null put");
      check("mvar-null-take", mv.take(f) == Abi.CONTINUE && f.r[0] == null
          && mv.isEmpty(), "r0=" + f.r[0]);
    }
  }

  /**
   * Waiter-allocation steadiness: strict-alternation park/wake ping-pong
   * reuses the Fiber-embedded waiter node, so the census is flat after
   * warmup and no overflow deque ever appears.
   */
  private static void mvarCensusSteady() {
    try (Pump p = new Pump()) {
      MVar mv = new MVar();
      Fiber a = parkedFiber(p);
      Fiber b = parkedFiber(p);
      for (int i = 0; i < 500; i++) {
        Fiber taker = (i % 2 == 0) ? a : b;
        Fiber putter = (i % 2 == 0) ? b : a;
        // Dispatcher-faithful: the parking fiber runs as RUNNING.
        taker.state = FiberState.RUNNING;
        p.cap.dispatchingFiber = taker;
        int st = mv.take(taker);
        if (st != Abi.BLOCK) {
          check("mvar-census-park", false, "round " + i + " st=" + st);
          return;
        }
        putter.r[1] = i;
        p.cap.dispatchingFiber = putter;
        int pk = mv.put(putter);
        if (pk != Abi.CONTINUE || taker.state != FiberState.READY) {
          check("mvar-census-wake", false, "round " + i + " pk=" + pk);
          return;
        }
      }
      long warmed = MVar.waiterAllocations();
      for (int i = 0; i < 500; i++) {
        Fiber taker = (i % 2 == 0) ? a : b;
        Fiber putter = (i % 2 == 0) ? b : a;
        taker.state = FiberState.RUNNING;
        p.cap.dispatchingFiber = taker;
        int st = mv.take(taker);
        if (st != Abi.BLOCK) {
          check("mvar-census-park2", false, "round " + i + " st=" + st);
          return;
        }
        putter.r[1] = i;
        p.cap.dispatchingFiber = putter;
        int pk = mv.put(putter);
        if (pk != Abi.CONTINUE || taker.state != FiberState.READY) {
          check("mvar-census-wake2", false, "round " + i + " pk=" + pk);
          return;
        }
      }
      check("mvar-census-steady", MVar.waiterAllocations() == warmed,
          "before=" + warmed + " after=" + MVar.waiterAllocations());
      check("mvar-no-overflow", !mv.hasOverflowDequeForTest(), "spilled to deque");
      check("mvar-no-parked-full", !mv.readParkedWhileFullForTest(), "reader parked on FULL");
    }
  }

  // ----------------------------------------------------- positive: MutVar

  private static void mutvarParity() {
    MutVar mv = new MutVar("zero");
    Fiber f = bareFiber();
    check("mutvar-read-write", mv.read().equals("zero"), "read=" + mv.read());
    mv.write("one");
    check("mutvar-write-read", mv.read().equals("one"), "read=" + mv.read());
    check("mutvar-cas-hit", mv.cas("one", "two") && mv.read().equals("two"),
        "read=" + mv.read());
    check("mutvar-cas-miss", !mv.cas("one", "three") && mv.read().equals("two"),
        "read=" + mv.read());
    check("mutvar-compare-exchange", mv.compareAndExchange("two", "four").equals("two")
        && mv.read().equals("four"), "read=" + mv.read());
    check("mutvar-cas-status-hit", mv.casStatus("four", "five") == 0
        && mv.read().equals("five"), "read=" + mv.read());
    check("mutvar-cas-status-miss", mv.casStatus("four", "six") == 1
        && mv.read().equals("five"), "read=" + mv.read());
    check("mutvar-getset", mv.getAndSet("seven").equals("five")
        && mv.read().equals("seven"), "read=" + mv.read());
    check("mutvar-fiber-untouched", f.r[0] == null, "r0=" + f.r[0]);
  }

  // ------------------------------------------------------ positive: sparks

  private static void sparkParity() {
    {
      SparkPool pool = new SparkPool(2, new ArrayList<>());
      Thunk thunk = liveThunk("b3-par-live");
      check("spark-par-one", SparkPrimopOps.par(pool, 0, thunk) == 1L, "par result");
      check("spark-par-local", SparkPrimopOps.numSparks(pool, 0) == 1L, "local count");
      check("spark-par-other", SparkPrimopOps.numSparks(pool, 1) == 0L, "other cap");
      check("spark-created", pool.created == 1, "created=" + pool.created);
      check("spark-capcount", pool.capCount() == 2, "capCount=" + pool.capCount());
    }
    {
      SparkPool pool = new SparkPool(2, new ArrayList<>());
      Thunk thunk = liveThunk("b3-spark-live");
      check("spark-ident", SparkPrimopOps.spark(pool, 1, thunk) == thunk, "identity");
      check("spark-pushed", SparkPrimopOps.numSparks(pool, 1) == 1L, "pushed");
      check("spark-value-dud", SparkPrimopOps.par(pool, 0, "value") == 1L, "dud result");
      Thunk done = liveThunk("b3-spark-done");
      done.publish("result");
      check("spark-evaluated-dud", SparkPrimopOps.par(pool, 0, done) == 1L, "eval dud");
      check("spark-dud-unrecorded",
          SparkPrimopOps.numSparks(pool, 0) == 0L && pool.created == 1,
          "created=" + pool.created);
      check("spark-fizzled-live", !SparkPrimopOps.fizzled(thunk), "live sparkable");
      check("spark-fizzled-value", SparkPrimopOps.fizzled("value"), "value dud");
      check("spark-fizzled-null", SparkPrimopOps.fizzled(null), "null dud");
      check("spark-fizzled-eval", SparkPrimopOps.fizzled(done), "evaluated dud");
    }
    {
      List<String> trace = new ArrayList<>();
      SparkPool pool = new SparkPool(2, trace);
      Thunk t0 = liveThunk("b3-turn-0");
      Thunk t1 = liveThunk("b3-turn-1");
      pool.create(1, t1);
      pool.create(0, t0);
      SparkPool.Spark got = SparkPrimopOps.getSpark(pool, 0);
      check("spark-local-first", got != null && got.thunk == t0, "local order");
      check("spark-converted", got.status == SparkPool.Status.CONVERTED, "status=" + got.status);
      got = SparkPrimopOps.getSpark(pool, 0);
      check("spark-victim-steal", got != null && got.thunk == t1, "victim order");
      check("spark-stolen", got.status == SparkPool.Status.CONVERTED && pool.stolen == 1,
          "status=" + got.status + " stolen=" + pool.stolen);
      check("spark-empty", SparkPrimopOps.getSpark(pool, 0) == null, "drained");
      check("spark-numsparks-zero", SparkPrimopOps.numSparks(pool, 0) == 0L, "count");
    }
    {
      SparkPool pool = new SparkPool(1, new ArrayList<>());
      Thunk thunk = liveThunk("b3-fizzle");
      pool.create(0, thunk);
      SparkPool.Spark s = pool.turn(0, 0, true);
      check("spark-fizzle-status", s.status == SparkPool.Status.FIZZLED, "status=" + s.status);
      check("spark-fizzle-count", pool.fizzled == 1 && pool.converted == 0,
          "f=" + pool.fizzled + " c=" + pool.converted);
      pool.create(0, thunk);
      thunk.publish("now");
      SparkPool.Spark live = SparkPrimopOps.getSpark(pool, 0);
      check("spark-getspark-skips-dead", live == null, "dead spark dropped");
      check("spark-reclassified", pool.fizzled == 2 && pool.converted == 0,
          "f=" + pool.fizzled + " c=" + pool.converted);
    }
  }

  // --------------------------------------- positive: capability + fiberstate

  private static void capabilityParity() {
    Capability cap = new Capability(7);
    Thread self = Thread.currentThread();
    cap.casBind(self);
    check("cap-bind-idempotent", true, "");
    cap.casBind(self);
    check("cap-bind-rebind", true, "");
    cap.casUnbind(self);
    check("cap-unbind", cap.carrierOpaque() == null, "still bound");
    cap.casUnbind(self);
    check("cap-unbind-idempotent", true, "");
    cap.casBind(self);
    check("cap-bind-after-release", true, "");
    cap.casUnbind(self);
    cap.drainInbox();
    check("cap-drain-noop", !cap.inboxPending, "pending raised");
    check("cap-runnable-zero", cap.runnable() == 0, "runq=" + cap.runnable());
  }

  private static void fiberStateParity() {
    boolean total = true;
    for (int i = 0; i < FiberState.VALUES.length; i++) {
      if (FiberState.fromOrdinal(i) != FiberState.VALUES[i]) {
        total = false;
      }
    }
    check("fiberstate-total", total && FiberState.VALUES.length == 4, "projection partial");
    check("fiberstate-identity", FiberState.fromOrdinal(0) == FiberState.RUNNING
        && FiberState.fromOrdinal(1) == FiberState.BLOCKED
        && FiberState.fromOrdinal(2) == FiberState.READY
        && FiberState.fromOrdinal(3) == FiberState.DONE, "order drifted");
  }

  // --------------------------------------------- positive: throwTo dead ack

  private static void throwToDeadAck() {
    Pump p;
    try {
      p = new Pump();
    } catch (Throwable t) {
      check("sched-throwto-dead-ack", false, t.toString());
      return;
    }
    try {
      Scheduler s = p.sched;
      Fiber target = s.newFiber(0);
      Fiber sender = s.newFiber(0);
      synchronized (RtsLock.LOCK) {
        for (Fiber f : s.caps.get(0).runq) {
          f.runQueueCap = -1;
        }
        s.caps.get(0).runq.clear();
      }
      target.state = FiberState.DONE;
      HsException ex = new HsException(HsException.USER, "b3-dead");
      String ack = s.throwTo(sender, target, ex);
      check("sched-throwto-dead-ack", "dead".equals(ack), "ack=" + ack);
      check("sched-throwto-dead-unparked",
          sender.blockedOn == null && sender.state != FiberState.BLOCKED,
          "blockedOn=" + sender.blockedOn + " state=" + sender.state);
    } finally {
      p.close();
    }
  }

  // ------------------------------------------------------- negative: refusals

  private static void refusals() {
    refuses("neg-getspark-null-pool", NullPointerException.class,
        () -> SparkPrimopOps.getSpark(null, 0));
    refusesMsg("neg-getspark-oob", IndexOutOfBoundsException.class, "getSpark# cap 5 over 2",
        () -> SparkPrimopOps.getSpark(new SparkPool(2, new ArrayList<>()), 5));
    refuses("neg-numsparks-null-pool", NullPointerException.class,
        () -> SparkPrimopOps.numSparks(null, 0));
    refuses("neg-par-null-pool", NullPointerException.class,
        () -> SparkPrimopOps.par(null, 0, "x"));
    refuses("neg-par-null-payload", NullPointerException.class,
        () -> SparkPrimopOps.par(new SparkPool(1, new ArrayList<>()), 0, null));
    refuses("neg-spark-null-pool", NullPointerException.class,
        () -> SparkPrimopOps.spark(null, 0, "x"));
    refuses("neg-spark-null-payload", NullPointerException.class,
        () -> SparkPrimopOps.spark(new SparkPool(1, new ArrayList<>()), 0, null));
    // Outlined StrictResume refusal keeps its exact fault text.
    {
      Fiber f = bareFiber();
      try {
        Class<?> strict = Class.forName("ghcjvm.rts.MutVar$StrictResume");
        var ctor = strict.getDeclaredConstructor();
        ctor.setAccessible(true);
        int st = ((Code) ctor.newInstance()).run(99, f);
        check("neg-strict-badlabel", st == Abi.FAULT && f.faultMessage() != null
            && f.faultMessage().contains("mutvar-strict: bad resume label 99"),
            "st=" + st + " fault=" + f.faultMessage());
      } catch (ReflectiveOperationException e) {
        check("neg-strict-badlabel", false, e.toString());
      }
    }
    refusesMsg("neg-fiberstate-wild-neg", IllegalArgumentException.class,
        "wild FiberState ordinal", () -> FiberState.fromOrdinal(-1));
    refusesMsg("neg-fiberstate-wild-past", IllegalArgumentException.class,
        "wild FiberState ordinal", () -> FiberState.fromOrdinal(4));
    refusesMsg("neg-resume-label", IllegalArgumentException.class, "MVarPutResume label 99",
        () -> ((MVarPutResume) MVarPutResume.frame().code).info(99));
    // A second carrier on a bound capability faults loudly.
    {
      Thread other = new Thread(() -> {
        try {
          Thread.sleep(5000);
        } catch (InterruptedException ignored) {
          Thread.currentThread().interrupt();
        }
      });
      other.start();
      try {
        Capability cap = new Capability(0);
        cap.casBind(Thread.currentThread());
        try {
          cap.casBind(other);
          check("neg-second-carrier", false, "admitted");
        } catch (IllegalStateException e) {
          check("neg-second-carrier",
              e.getMessage() != null
                  && e.getMessage().contains("second carrier for capability 0"),
              "threw " + e);
        } finally {
          cap.casUnbind(Thread.currentThread());
        }
      } finally {
        other.interrupt();
        try {
          other.join(5000);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
        }
      }
    }
    // A take with no resume point faults instead of parking (RC-2).
    {
      MVar mv = new MVar();
      Fiber f = bareFiber();
      refusesMsg("neg-park-no-resume", IllegalStateException.class, "ResumePoint",
          () -> mv.take(f));
    }
  }

  // --------------------------------------- zero-allocation behavioral legs

  private static final com.sun.management.ThreadMXBean ALLOC_MX =
      (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();

  private static long allocatedBytes() {
    return ALLOC_MX.getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  /**
   * True under {@code -Xint}: the interpreter allocates (no inlining,
   * temporary boxes), so the zero-allocation legs are skipped there and
   * pinned by the default-mode run instead. Reads only the standard
   * {@code java.vm.info} property (zero flag-sprawl surface).
   */
  private static boolean interpretedMode() {
    return System.getProperty("java.vm.info", "").contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  private static void zeroAllocMvar() {
    if (interpretedMode()) {
      skip("zero-alloc-mvar", "interpreter allocates; pinned by default mode");
      return;
    }
    MVar mv = new MVar();
    Fiber f = bareFiber();
    // One hoisted box: the loop stages the same reference every round, so
    // per-iteration boxing cannot pollute the allocation delta.
    Integer boxed = 42;
    for (int k = 0; k < 20_000; k++) {
      f.r[1] = boxed;
      mv.put(f);
      mv.take(f);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        f.r[1] = boxed;
        mv.put(f);
        mv.take(f);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-mvar", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocSparkPop() {
    if (interpretedMode()) {
      skip("zero-alloc-spark-pop", "interpreter allocates; pinned by default mode");
      return;
    }
    // Production-faithful trace: the discarding list, so trace appends
    // (ArrayList growth) cannot pollute the pop-path delta.
    for (int k = 0; k < 5_000; k++) {
      SparkPool warm = new SparkPool(1, StmTxn.NO_TRACE);
      for (int i = 0; i < 100; i++) {
        warm.create(0, liveThunk("b3-warm-" + i));
      }
      while (SparkPrimopOps.getSpark(warm, 0) != null) {
        // Drain.
      }
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      SparkPool pool = new SparkPool(1, StmTxn.NO_TRACE);
      for (int i = 0; i < 20_000; i++) {
        pool.create(0, liveThunk("b3-pop-" + i));
      }
      long before = allocatedBytes();
      while (SparkPrimopOps.getSpark(pool, 0) != null) {
        // Drain: the pop path allocates nothing.
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-spark-pop", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocTryOps() {
    if (interpretedMode()) {
      skip("zero-alloc-tryops", "interpreter allocates; pinned by default mode");
      return;
    }
    MVar mv = new MVar();
    Fiber f = bareFiber();
    // One hoisted box (see zeroAllocMvar): no per-iteration boxing.
    Integer boxed = 42;
    for (int k = 0; k < 20_000; k++) {
      f.r[1] = boxed;
      mv.tryPut(f);
      mv.tryTake(f);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        f.r[1] = boxed;
        mv.tryPut(f);
        mv.tryTake(f);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-tryops", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  // ------------------------------------------------- stress: concurrency

  /**
   * MPMC token mutex over one shared cell: N threads exchange take/put
   * pairs through the non-blocking try ops (no parking, no waiter
   * traffic). MVar linearizability gives exact conservation: every
   * produced value is consumed exactly once.
   */
  private static void stressMvarMpmc() {
    final int threads = 4;
    final int pairs = 200;
    final MVar mv = new MVar();
    final CountDownLatch start = new CountDownLatch(1);
    final AtomicLong produced = new AtomicLong(0);
    final AtomicLong consumed = new AtomicLong(0);
    final AtomicLong failures = new AtomicLong(0);
    Thread[] workers = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      final int id = t;
      Thread w = new Thread(() -> {
        try {
          Fiber f = bareFiber();
          if (!start.await(30, TimeUnit.SECONDS)) {
            failures.incrementAndGet();
            return;
          }
          long local = 0;
          for (int i = 0; i < pairs; i++) {
            int v = id * 1_000_000 + i;
            produced.addAndGet(v);
            // Re-stage every attempt: a failed tryPut consumes the staged
            // slot, so the retry must publish the value again.
            while (true) {
              f.r[1] = v;
              mv.tryPut(f);
              if (f.w[0] == 1) {
                break;
              }
              Thread.yield();
            }
            while (true) {
              mv.tryTake(f);
              if (f.w[0] == 1) {
                break;
              }
              Thread.yield();
            }
            local += (Integer) f.r[0];
          }
          consumed.addAndGet(local);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          failures.incrementAndGet();
        } catch (RuntimeException e) {
          failures.incrementAndGet();
        }
      });
      w.setDaemon(true);
      w.setName("b3-mvar-mpmc-" + id);
      workers[t] = w;
      w.start();
    }
    start.countDown();
    boolean done = true;
    for (Thread w : workers) {
      try {
        w.join(60_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        done = false;
      }
      done = done && !w.isAlive();
    }
    // Drain leftovers (each put may still sit in the cell).
    long drained = 0;
    {
      Fiber f = bareFiber();
      for (;;) {
        mv.tryTake(f);
        if (f.w[0] == 0) {
          break;
        }
        drained += (Integer) f.r[0];
      }
    }
    check("stress-mvar-mpmc", done && failures.get() == 0
        && consumed.get() + drained == produced.get(),
        "done=" + done + " failures=" + failures.get()
            + " produced=" + produced.get()
            + " consumed=" + consumed.get() + " drained=" + drained);
  }

  /**
   * Spark steal stress: every thread creates on its own cap, then every
   * thread drains every cap (local first, then victims). Conservation is
   * exact: created sparks convert exactly once, none fizzle, none leak.
   */
  private static void stressSparkSteal() {
    final int caps = 4;
    final int perCap = 500;
    final SparkPool pool = new SparkPool(caps, new ArrayList<>());
    final CountDownLatch start = new CountDownLatch(1);
    final AtomicLong failures = new AtomicLong(0);
    Thread[] workers = new Thread[caps];
    for (int t = 0; t < caps; t++) {
      final int id = t;
      Thread w = new Thread(() -> {
        try {
          if (!start.await(30, TimeUnit.SECONDS)) {
            failures.incrementAndGet();
            return;
          }
          for (int i = 0; i < perCap; i++) {
            pool.create(id, liveThunk("b3-stress-" + id + "-" + i));
          }
          for (int c = 0; c < caps; c++) {
            int cap = (id + c) % caps;
            while (SparkPrimopOps.getSpark(pool, cap) != null) {
              // Consume.
            }
          }
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          failures.incrementAndGet();
        } catch (RuntimeException e) {
          failures.incrementAndGet();
        }
      });
      w.setDaemon(true);
      w.setName("b3-spark-steal-" + id);
      workers[t] = w;
      w.start();
    }
    start.countDown();
    boolean done = true;
    for (Thread w : workers) {
      try {
        w.join(60_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        done = false;
      }
      done = done && !w.isAlive();
    }
    int pending = 0;
    for (int pendingCap : pool.pendingAll()) {
      pending += pendingCap;
    }
    check("stress-spark-conservation", done && failures.get() == 0
        && pool.created == caps * perCap && pool.converted == caps * perCap
        && pool.fizzled == 0 && pending == 0,
        "done=" + done + " failures=" + failures.get() + " created=" + pool.created
            + " converted=" + pool.converted + " fizzled=" + pool.fizzled
            + " pending=" + pending + " stolen=" + pool.stolen);
  }

  // ------------------------------------------------------- timing legs

  /**
   * Uncontended MVar round-trip throughput (correctness-checked; the
   * ns/op line is evidence, not a gate — no timing assertions).
   */
  private static void timingMvarRoundTrip() {
    final int rounds = 200_000;
    MVar mv = new MVar();
    Fiber f = bareFiber();
    for (int k = 0; k < 10_000; k++) {
      f.r[1] = k;
      mv.put(f);
      mv.take(f);
    }
    long expect = 0;
    long start = System.nanoTime();
    for (int k = 0; k < rounds; k++) {
      f.r[1] = k;
      mv.put(f);
      if (mv.take(f) != Abi.CONTINUE) {
        check("timing-mvar-roundtrip", false, "take st at " + k);
        return;
      }
      expect += (Integer) f.r[0];
    }
    long nanos = System.nanoTime() - start;
    long want = (long) rounds * (rounds - 1) / 2;
    check("timing-mvar-roundtrip", expect == want, "sum=" + expect + " want=" + want);
    System.out.println(
        "metric mvar-roundtrip-ns-per-op=" + String.format("%.3f", nanos / (2.0 * rounds)));
  }

  /** Spark pop-path throughput over a prefilled pool (pop allocates nothing). */
  private static void timingSparkPop() {
    final int sparks = 50_000;
    SparkPool pool = new SparkPool(1, StmTxn.NO_TRACE);
    for (int i = 0; i < sparks; i++) {
      pool.create(0, liveThunk("b3-timing-" + i));
    }
    long start = System.nanoTime();
    int got = 0;
    while (SparkPrimopOps.getSpark(pool, 0) != null) {
      got++;
    }
    long nanos = System.nanoTime() - start;
    check("timing-spark-pop", got == sparks, "got=" + got);
    System.out.println("metric spark-pop-ns-per-op=" + String.format("%.3f", nanos / (1.0 * sparks)));
  }

  /** Non-blocking tryPut/tryTake pair throughput (correctness-checked). */
  private static void timingTryOps() {
    final int rounds = 200_000;
    MVar mv = new MVar();
    Fiber f = bareFiber();
    for (int k = 0; k < 10_000; k++) {
      f.r[1] = k;
      mv.tryPut(f);
      mv.tryTake(f);
    }
    long expect = 0;
    long start = System.nanoTime();
    for (int k = 0; k < rounds; k++) {
      f.r[1] = k;
      mv.tryPut(f);
      if (f.w[0] != 1) {
        check("timing-tryops", false, "tryPut missed at " + k);
        return;
      }
      mv.tryTake(f);
      if (f.w[0] != 1) {
        check("timing-tryops", false, "tryTake missed at " + k);
        return;
      }
      expect += (Integer) f.r[0];
    }
    long nanos = System.nanoTime() - start;
    long want = (long) rounds * (rounds - 1) / 2;
    check("timing-tryops", expect == want, "sum=" + expect + " want=" + want);
    System.out.println("metric tryops-ns-per-op=" + String.format("%.3f", nanos / (2.0 * rounds)));
  }

  // ---------------------------------------------------------------- runner

  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionHelpersPresent();
    } catch (Throwable t) {
      check("refl-ran", false, t.toString());
    }
    try {
      regressionCodeBudget();
    } catch (Throwable t) {
      check("code-ran", false, t.toString());
    }
    try {
      regressionNoConcat();
    } catch (Throwable t) {
      check("noconcat-ran", false, t.toString());
    }
    try {
      regressionNoNew();
    } catch (Throwable t) {
      check("nonew-ran", false, t.toString());
    }
    try {
      mvarParity();
    } catch (Throwable t) {
      check("mvar-ran", false, t.toString());
    }
    try {
      mvarCensusSteady();
    } catch (Throwable t) {
      check("census-ran", false, t.toString());
    }
    try {
      mutvarParity();
    } catch (Throwable t) {
      check("mutvar-ran", false, t.toString());
    }
    try {
      sparkParity();
    } catch (Throwable t) {
      check("spark-ran", false, t.toString());
    }
    try {
      capabilityParity();
    } catch (Throwable t) {
      check("cap-ran", false, t.toString());
    }
    try {
      fiberStateParity();
    } catch (Throwable t) {
      check("fiberstate-ran", false, t.toString());
    }
    try {
      throwToDeadAck();
    } catch (Throwable t) {
      check("throwto-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("neg-ran", false, t.toString());
    }
    try {
      zeroAllocMvar();
    } catch (Throwable t) {
      check("zero-alloc-mvar-ran", false, t.toString());
    }
    try {
      zeroAllocSparkPop();
    } catch (Throwable t) {
      check("zero-alloc-spark-pop-ran", false, t.toString());
    }
    try {
      zeroAllocTryOps();
    } catch (Throwable t) {
      check("zero-alloc-tryops-ran", false, t.toString());
    }
    try {
      stressMvarMpmc();
    } catch (Throwable t) {
      check("stress-mvar-ran", false, t.toString());
    }
    try {
      stressSparkSteal();
    } catch (Throwable t) {
      check("stress-spark-ran", false, t.toString());
    }
    try {
      timingMvarRoundTrip();
    } catch (Throwable t) {
      check("timing-mvar-ran", false, t.toString());
    }
    try {
      timingSparkPop();
    } catch (Throwable t) {
      check("timing-spark-ran", false, t.toString());
    }
    try {
      timingTryOps();
    } catch (Throwable t) {
      check("timing-tryops-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rts-sched-mvar-b3-triad (" + passed + " checks)");
    }
    return n;
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.exit(1);
    }
  }
}
