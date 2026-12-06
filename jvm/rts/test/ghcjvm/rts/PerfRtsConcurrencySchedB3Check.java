// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.util.ArrayList;
import java.util.List;

/**
 * B3 {@code perf/rts-concurrency-sched-b3} triad check: RTS Blocker, Stack,
 * SparkPool, ForkOps, and ThreadOps fast-path optimization.
 *
 * <p>Slice under test (only the seventeen owned {@code jvm/rts/src/ghcjvm/rts/}
 * files change, plus this check):
 *
 * <ul>
 *   <li>See Note [B3 RTS Concurrency Sched Inline Budget] in {@link ForkOps}:
 *   the {@code spawn}/{@code ownedScheduler} refusal builders move to
 *   {@code refuseNullParent}/{@code refuseNotOwned}/{@code refuseNoScheduler},
 *   {@code ThreadOps.status} moves its null-holder refusal to
 *   {@code refuseNullHolder}, {@code SparkPool.reclassifyFizzled} moves its
 *   non-converted refusal to {@code refuseNotConverted}, and the three
 *   {@code UnboxedRet} count/class refusal concats move to
 *   {@code refuseNoCarrierWords}/{@code refuseNoCarrierTriple}/
 *   {@code refuseNoCarrier}. Hot bodies keep zero {@code invokedynamic}
 *   concats and zero taken-path {@code NEW}s (except the pinned product
 *   allocations: the forked {@code Fiber}, the spark {@code Spark}, the
 *   {@code (status, cap, locked)} triple).
 *   <li>Every other hot entry was already outlined by prior B3 slices and is
 *   pinned here, not touched: {@code Delay.delayUs} refusals,
 *   {@code BoundTaskPark.classify} null input, {@code KillThreadOps}
 *   kill-seam builders, {@code ThreadObserveOps} B3/W34 shape diagnostics,
 *   {@code StackBankPool} release scrub, {@code StackDecodeFacade}
 *   delegation.
 * </ul>
 *
 * <p>Every split is a pure code motion: same locks, order, volatile/CAS
 * operations, waiter FIFO, trace lines, and bank writes (INV-RTS-001..004,
 * INV-RTS-004 JMM ordering, INV-STACK-001..005). Zero new flags, zero
 * benchmark, symbol, or workload names on any of these paths
 * (INV-QUAL-006). All legs use synthetic fibers, integers, thunks, and small
 * fixed counts. Harness protocol: {@code ok b3-<name>} per leg; any
 * failure prints {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsConcurrencySchedB3Check}, plus the
 * {@code TieredStopAtLevel=1}, {@code UseCompactObjectHeaders}, and
 * {@code UseParallelGC} variants.
 */
public final class PerfRtsConcurrencySchedB3Check {
  private PerfRtsConcurrencySchedB3Check() {}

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

  private static final class Pump implements AutoCloseable {
    final Scheduler sched;

    Pump() {
      RtsSwitchPoints.resetForTests();
      sched = new Scheduler(1);
      TimerService timers = new TimerService(TimerService.Mode.VIRTUAL, sched.trace);
      sched.attachTimers(timers);
    }

    Fiber fiber() {
      return sched.newFiber(0);
    }

    Fiber parked() {
      Fiber f = sched.newFiber(0);
      f.next = ContinueResume.frame();
      return f;
    }

    @Override
    public void close() {
      try {
        RtsSwitchPoints.resetForTests();
        sched.shutdown();
      } catch (RuntimeException e) {
        check("pump-close", false, e.toString());
      }
    }
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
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
   * builders exist with their exact names. Behavior is asserted by the
   * legs below.
   */
  private static void regressionHelpersPresent() {
    expectHelper(ForkOps.class, "refuseNullParent");
    expectHelper(ForkOps.class, "refuseNotOwned");
    expectHelper(ForkOps.class, "refuseNoScheduler");
    expectHelper(ThreadOps.class, "refuseNullHolder");
    expectHelper(ThreadOps.class, "noPinnedStatus");
    expectHelper(ThreadOps.class, "unmappedBlockedOn");
    expectHelper(SparkPool.class, "refuseNotConverted");
    expectHelper(UnboxedRet.class, "refuseNoCarrierWords");
    expectHelper(UnboxedRet.class, "refuseNoCarrierTriple");
    expectHelper(UnboxedRet.class, "refuseNoCarrier");
    expectHelper(Delay.class, "rejectNullFiber");
    expectHelper(Delay.class, "faultNoTimers");
    expectHelper(BoundTaskPark.class, "rejectNullInput");
    expectHelper(KillThreadOps.class, "refuseNull");
    expectHelper(KillThreadOps.class, "refuseArg");
    expectHelper(KillThreadOps.class, "refuseState");
    expectHelper(ThreadObserveOps.class, "noScheduler");
    expectHelper(ThreadObserveOps.class, "notThreadId");
    check("cold-helpers-present", true, "");
  }

  // ------------------------------------------------ regression: C2 budgets

  /**
   * Inline-budget pins: every hot entry stays under C2
   * {@code FreqInlineSize} (325 B) from real class bytes.
   * {@code UnboxedRet.fromCarrier} stays above the budget on purpose (the
   * 39-arm ImportBootstrap cold path must never inline into the hot
   * {@code fromBanks} split).
   */
  private static void regressionCodeBudget() {
    checkBudget("budget-fork", "fork", ForkOps.class,
        "fork", "forkOn", "spawn");
    checkBudget("budget-threadops", "threadops", ThreadOps.class,
        "status", "blockedStatus", "detachedStatus");
    checkBudget("budget-spark", "spark", SparkPool.class,
        "create", "turn", "pending", "pendingAll", "capCount",
        "thunksSnapshot", "reclassifyFizzled");
    checkBudget("budget-delay", "delay", Delay.class, "delayUs");
    checkBudget("budget-boundpark", "boundpark", BoundTaskPark.class, "classify");
    checkBudget("budget-resume", "resume", ContinueResume.class,
        "run", "info", "frame", "isContinueResume");
    checkBudget("budget-observe", "observe", ThreadObserveOps.class,
        "listThreads", "unwrapEvaluatedThreadId", "rtsGetThreadId", "cmpThread");
    checkBudget("budget-bank", "bank", StackBankPool.class,
        "acquire", "release", "pooledPairs", "acquireHits", "acquireMisses");
    checkBudget("budget-decode", "decode", StackDecodeFacade.class,
        "getStackFields", "getStackClosure", "getWord",
        "getUnderflowFrameNextChunk", "advanceStackFrameLocation",
        "getSmallBitmap", "getInfoTableAddrs", "getStackInfoTableAddr",
        "getLargeBitmap");
    checkBudget("budget-kill", "kill", KillThreadOps.class,
        "killThread", "canResumeInline");
    checkBudget("budget-unboxed", "unboxed", UnboxedRet.class,
        "fromBanks", "fromBanksWord", "fromBanksRef");
    checkBudget("budget-misc", "misc", CasAnchor.class, "lookup");
    checkBudget("budget-exceptions", "exceptions", RtsExceptions.class,
        "stackOverflow", "blockedIndefinitelyOnSTM", "blockedIndefinitelyOnMVar",
        "nonTermination");
    try {
      int carrier = codeLengthOf(UnboxedRet.class, "fromCarrier");
      check("budget-carrier-cold", carrier > INLINE_BUDGET,
          "fromCarrier=" + carrier + "B");
      System.out.println("budget-carrier max=" + carrier + "B (fromCarrier, deliberately cold)");
    } catch (Exception e) {
      check("budget-carrier-cold", false, e.toString());
    }
  }

  /** Hot entries carry zero string-concat invokedynamics. */
  private static void regressionNoConcat() {
    checkNoConcat("hot-zero-indy-fork", ForkOps.class, "fork", "forkOn", "spawn");
    checkNoConcat("hot-zero-indy-threadops", ThreadOps.class,
        "status", "blockedStatus", "detachedStatus");
    checkNoConcat("hot-zero-indy-spark", SparkPool.class,
        "create", "turn", "pending", "capCount");
    checkNoConcat("hot-zero-indy-delay", Delay.class, "delayUs");
    checkNoConcat("hot-zero-indy-boundpark", BoundTaskPark.class, "classify");
    checkNoConcat("hot-zero-indy-resume", ContinueResume.class,
        "run", "info", "frame", "isContinueResume");
    checkNoConcat("hot-zero-indy-observe", ThreadObserveOps.class,
        "listThreads", "unwrapEvaluatedThreadId", "rtsGetThreadId", "cmpThread");
    checkNoConcat("hot-zero-indy-bank", StackBankPool.class, "acquire", "release");
    checkNoConcat("hot-zero-indy-decode", StackDecodeFacade.class,
        "getStackFields", "getStackClosure", "getWord",
        "getUnderflowFrameNextChunk", "advanceStackFrameLocation",
        "getSmallBitmap", "getInfoTableAddrs", "getStackInfoTableAddr",
        "getLargeBitmap");
    checkNoConcat("hot-zero-indy-kill", KillThreadOps.class, "killThread", "canResumeInline");
    checkNoConcat("hot-zero-indy-unboxed", UnboxedRet.class,
        "fromBanks", "fromBanksWord", "fromBanksRef", "fromCarrier");
  }

  /** Refusal-only hot entries carry zero NEW on their taken path. */
  private static void regressionNoNew() {
    checkNoNew("zero-new-spawn", ForkOps.class, "fork", "forkOn", "spawn");
    checkNoNew("zero-new-classify", BoundTaskPark.class, "classify");
    checkNoNew("zero-new-unwrap", ThreadObserveOps.class, "unwrapEvaluatedThreadId");
    checkNoNew("zero-new-delay", Delay.class, "delayUs");
  }

  // ------------------------------------------------------- positive: fork

  private static void positiveFork() {
    try (Pump p = new Pump()) {
      Fiber parent = p.fiber();
      ThreadId parentTid = ThreadId.forFiber(parent);
      ThreadId child = ForkOps.fork(parent, "action");
      check("fork-handle", child != null && child != parentTid
          && child.fiber != null && child.fiber.scheduler == p.sched,
          "child=" + child);
      check("fork-cap", child != null && child.fiber.capId == parent.capId,
          "cap=" + (child == null ? -1 : child.fiber.capId));
      ThreadId other = ForkOps.fork(parent, "action2");
      check("fork-distinct", other != null && other != child
          && other.fiber != child.fiber, "dup");
      ThreadId on = ForkOps.forkOn(parent, 5L, "action3");
      check("forkon-cap", on != null && on.fiber.capId == 0,
          "cap=" + (on == null ? -1 : on.fiber.capId));
      check("forkon-distinct", on != null && on != child, "dup");
    } catch (Throwable t) {
      check("fork-handle", false, t.toString());
      check("fork-cap", false, t.toString());
      check("fork-distinct", false, t.toString());
      check("forkon-cap", false, t.toString());
      check("forkon-distinct", false, t.toString());
    }
  }

  // ------------------------------------------------- positive: thread status

  private static void positiveThreadStatus() {
    try (Pump p = new Pump()) {
      Fiber running = p.fiber();
      ThreadId holder = ThreadId.forFiber(running);
      int[] triple = ThreadOps.status(holder);
      check("status-running",
          triple[0] == ThreadOps.NOT_BLOCKED && triple[1] == running.capId
              && triple[2] == 0 && triple.length == 3,
          "triple=" + java.util.Arrays.toString(triple));

      Fiber done = p.fiber();
      done.state = FiberState.DONE;
      int[] clean = ThreadOps.status(ThreadId.forFiber(done));
      check("status-done-clean", clean[0] == ThreadOps.FINISHED, "st=" + clean[0]);

      Fiber faulted = p.fiber();
      faulted.fault("b3-boom");
      faulted.state = FiberState.DONE;
      int[] died = ThreadOps.status(ThreadId.forFiber(faulted));
      check("status-done-fault", faulted.state == FiberState.DONE
          && died[0] == ThreadOps.DIED, "st=" + died[0]);

      Fiber mvarWait = p.fiber();
      mvarWait.state = FiberState.BLOCKED;
      mvarWait.blockedOn = new MVar();
      int[] blocked = ThreadOps.status(ThreadId.forFiber(mvarWait));
      check("status-blocked-mvar", blocked[0] == ThreadOps.BLOCKED_ON_MVAR,
          "st=" + blocked[0]);

      Fiber detached = p.fiber();
      detached.state = FiberState.BLOCKED;
      int[] none = ThreadOps.status(ThreadId.forFiber(detached));
      check("status-detached-none", none[0] == ThreadOps.NOT_BLOCKED,
          "st=" + none[0]);

      Fiber edgeWait = p.fiber();
      edgeWait.state = FiberState.BLOCKED;
      MVar mv = new MVar();
      edgeWait.waitToken = new WaitEdge(WaitEdge.Kind.MVAR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, mv, edgeWait, 0);
      int[] edge = ThreadOps.status(ThreadId.forFiber(edgeWait));
      check("status-edge-mvar", edge[0] == ThreadOps.BLOCKED_ON_MVAR,
          "st=" + edge[0]);
    } catch (Throwable t) {
      check("status-running", false, t.toString());
      check("status-done-clean", false, t.toString());
      check("status-done-fault", false, t.toString());
      check("status-blocked-mvar", false, t.toString());
      check("status-detached-none", false, t.toString());
      check("status-edge-mvar", false, t.toString());
    }
  }

  // ------------------------------------------- positive: kill dead target

  private static void positiveKillDead() {
    try (Pump p = new Pump()) {
      Fiber sender = p.fiber();
      // The kill seam requires the sender continuation up front (a BLOCK
      // return must preserve a runnable f.next per INV-STACK-001..004),
      // even when the target turns out dead.
      sender.next = ContinueResume.frame();
      Fiber target = p.fiber();
      target.state = FiberState.DONE;
      ThreadId tid = ThreadId.forFiber(target);
      int st = KillThreadOps.killThread(sender, tid, "b3-killed");
      check("kill-dead-continue", st == Abi.CONTINUE, "st=" + st);
    } catch (Throwable t) {
      check("kill-dead-continue", false, t.toString());
    }
  }

  // ------------------------------------------------------ positive: sparks

  private static void positiveSparks() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    check("spark-capcount", pool.capCount() == 2, "caps=" + pool.capCount());
    Object thunk = new Object();
    SparkPool.Spark s = pool.create(0, thunk);
    check("spark-create", s != null && s.status == SparkPool.Status.CREATED
        && s.thunk == thunk && s.birthCap == 0, "spark=" + s);
    check("spark-pending", pool.pending(0) == 1 && pool.pending(1) == 0,
        "pending=" + pool.pendingAll());
    SparkPool.Spark first = pool.turn(0, 1, false);
    check("spark-local-first", first == s
        && first.status == SparkPool.Status.CONVERTED, "turn=" + first);
    check("spark-convert", pool.converted == 1 && trace.contains("spark-convert"),
        "converted=" + pool.converted);
    Object victimThunk = new Object();
    pool.create(1, victimThunk);
    SparkPool.Spark stolen = pool.turn(0, 1, false);
    // A steal converts (the STOLEN mark is the transient trace event):
    // the victim payload converts exactly once with stolen == 1.
    check("spark-steal", stolen != null && stolen.thunk == victimThunk
        && stolen.status == SparkPool.Status.CONVERTED && pool.stolen == 1
        && trace.contains("spark-steal"),
        "stolen=" + stolen);
    Object dud = new Object();
    pool.create(0, dud);
    SparkPool.Spark fizzled = pool.turn(0, 1, true);
    check("spark-fizzle-status", fizzled != null && fizzled.thunk == dud
        && fizzled.status == SparkPool.Status.FIZZLED && pool.fizzled == 1,
        "fizzled=" + fizzled);
    check("spark-empty", pool.turn(0, 1, false) == null, "drained");
    List<Integer> all = pool.pendingAll();
    check("spark-pendingall", all.equals(List.of(0, 0)), "all=" + all);
    // Reclassify a converted spark after its thunk evaluates (trace-silent).
    SparkPool pool2 = new SparkPool(1, new ArrayList<>());
    pool2.create(0, new Object());
    SparkPool.Spark conv = pool2.turn(0, 0, false);
    int tracesBefore = pool2.converted;
    pool2.reclassifyFizzled(conv);
    check("spark-reclassified", conv.status == SparkPool.Status.FIZZLED
        && pool2.converted == tracesBefore - 1 && pool2.fizzled == 1,
        "conv=" + conv.status);
  }

  // ------------------------------------------------------- positive: delay

  private static void positiveDelay() {
    try (Pump p = new Pump()) {
      TimerService timers = p.sched.timers();
      long now = timers.now();
      Fiber f = p.parked();
      int st = Delay.delayUs(f, 1L);
      Object blocked = f.blockedOn;
      long gotMs = blocked instanceof TimerService.Handle h ? h.deadline - now : Long.MIN_VALUE;
      check("delay-block", st == Abi.BLOCK && f.state == FiberState.BLOCKED, "st=" + st);
      check("delay-deadline", gotMs == 1L, "ms=" + gotMs);
      Fiber zero = p.parked();
      int zst = Delay.delayUs(zero, 0L);
      long znow = timers.now();
      Object zblocked = zero.blockedOn;
      long zms = zblocked instanceof TimerService.Handle h ? h.deadline - znow : Long.MIN_VALUE;
      check("delay-zero", zst == Abi.BLOCK && zms == 0L, "ms=" + zms);
      Fiber sat = p.parked();
      long snow = timers.now();
      Delay.delayUs(sat, Long.MAX_VALUE);
      Object sblocked = sat.blockedOn;
      long sms = sblocked instanceof TimerService.Handle h ? h.deadline - snow : Long.MIN_VALUE;
      check("delay-saturate", sms == 9223372036854776L, "ms=" + sms);
    } catch (Throwable t) {
      check("delay-block", false, t.toString());
      check("delay-deadline", false, t.toString());
      check("delay-zero", false, t.toString());
      check("delay-saturate", false, t.toString());
    }
  }

  // ---------------------------------------------------- positive: boundpark

  private static final class StubLane implements Blocker {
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

  private static void positiveBoundPark() {
    StubLane lane = new StubLane();
    Fiber f = bareFiber();
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 0);
    BoundTaskPark.Decision live = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, edge, true));
    check("boundpark-live", live == BoundTaskPark.Decision.ALWAYS_LIVE, "got=" + live);
    BoundTaskPark.Decision mismatch = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.WRITE, edge, true));
    check("boundpark-dir-mismatch",
        mismatch == BoundTaskPark.Decision.REFUSE_UNPAIRED, "got=" + mismatch);
    BoundTaskPark.Decision noReq = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, edge, false));
    check("boundpark-no-request",
        noReq == BoundTaskPark.Decision.REFUSE_NO_REQUEST, "got=" + noReq);
    Fiber other = bareFiber();
    WaitEdge foreign = new WaitEdge(WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, other, 0);
    BoundTaskPark.Decision foreignTok = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, foreign, true));
    check("boundpark-foreign-token",
        foreignTok == BoundTaskPark.Decision.REFUSE_FOREIGN_TOKEN, "got=" + foreignTok);
    BoundTaskPark.Decision nullTok = BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, null, true));
    check("boundpark-null-token",
        nullTok == BoundTaskPark.Decision.REFUSE_UNPAIRED, "got=" + nullTok);
  }

  // --------------------------------------------------- positive: bank pool

  private static void positiveBankPool() {
    StackBankPool pool = new StackBankPool();
    check("bank-acquire-miss", pool.acquire() == null && pool.acquireMisses() == 1,
        "misses=" + pool.acquireMisses());
    long[] ws = new long[Fiber.INITIAL_BANK_SLOTS];
    Object[] rs = new Object[Fiber.INITIAL_BANK_SLOTS];
    rs[3] = new Object();
    check("bank-release-acquire", pool.release(ws, rs) && pool.pooledPairs() == 1,
        "pairs=" + pool.pooledPairs());
    StackBankPool.BankPair pair = pool.acquire();
    check("bank-roundtrip", pair != null && pair.ws() == ws && pair.rs() == rs
        && pair.rs()[3] == null && pool.acquireHits() == 1,
        "scrubbed=" + (pair != null && pair.rs()[3] == null));
    for (int i = 0; i < StackBankPool.MAX_PAIRS; i++) {
      pool.release(new long[Fiber.INITIAL_BANK_SLOTS],
          new Object[Fiber.INITIAL_BANK_SLOTS]);
    }
    check("bank-full-reject",
        !pool.release(new long[Fiber.INITIAL_BANK_SLOTS],
            new Object[Fiber.INITIAL_BANK_SLOTS])
            && pool.pooledPairs() == StackBankPool.MAX_PAIRS,
        "pairs=" + pool.pooledPairs());
    check("bank-wrong-size-reject",
        !pool.release(new long[8], new Object[8]), "admitted");
  }

  // ---------------------------------------------- positive: resume + observe

  private static void positiveResumeObserve() {
    check("resume-frame", ContinueResume.frame() != null, "null frame");
    check("resume-is-frame", ContinueResume.isContinueResume(ContinueResume.frame())
        && !ContinueResume.isContinueResume(null), "identity");
    check("resume-kind", ContinueResume.frame() != null
        && ContinueResume.frame().kind == Abi.RETURN_POINT, "kind");
    check("resume-info", ContinueResume.frame() != null, "frame");
    try (Pump p = new Pump()) {
      Fiber root = p.fiber();
      ThreadId tid = ThreadId.forFiber(root);
      ThreadId child = ForkOps.fork(root, "listed");
      HsArray census = ThreadObserveOps.listThreads(p.sched);
      boolean seenRoot = false;
      boolean seenChild = false;
      for (int i = 0; i < census.length(); i++) {
        Object got = census.read(i);
        if (got == tid) {
          seenRoot = true;
        }
        if (got == child) {
          seenChild = true;
        }
      }
      check("observe-listthreads", seenRoot && seenChild
          && census.length() >= 2, "len=" + census.length());
      Info tidInfo = Info.constructor("B3.Tid", 1,
          new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
      Con.R1 box = new Con.R1(tidInfo, tid);
      check("observe-unwrap-direct",
          ThreadObserveOps.unwrapEvaluatedThreadId(box) == tid, "drift");
      check("observe-unwrap-miss",
          ThreadObserveOps.unwrapEvaluatedThreadId(new Object()) == null, "admitted");
      check("observe-rtsgetthreadid",
          ThreadObserveOps.rtsGetThreadId(tid) == tid.id, "id");
      ThreadId tid2 = ThreadId.forFiber(child.fiber);
      long cmp = ThreadObserveOps.cmpThread(tid, tid2);
      check("observe-cmpthread",
          cmp == (long) Integer.compare(Long.compare(tid.id, tid2.id), 0),
          "cmp=" + cmp);
      HsArray frozen = ThreadObserveOps.listThreads(root);
      check("observe-listthreads-fiber", frozen.length() >= 2, "len=" + frozen.length());
    } catch (Throwable t) {
      check("observe-listthreads", false, t.toString());
      check("observe-unwrap-direct", false, t.toString());
      check("observe-unwrap-miss", false, t.toString());
      check("observe-rtsgetthreadid", false, t.toString());
      check("observe-cmpthread", false, t.toString());
      check("observe-listthreads-fiber", false, t.toString());
    }
  }

  // ---------------------------------------- positive: unboxed + placeholders

  private static Fiber bank() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  private static void positiveUnboxed() {
    Fiber f = bank();
    f.w[0] = 7L;
    f.w[1] = 8L;
    check("unboxed-ww", UnboxedRet.fromBanks(f, 2, 0, 0) instanceof UnboxedRet.RetWW,
        "missed RetWW");
    Fiber g = bank();
    g.w[0] = 11L;
    g.w[1] = Double.doubleToRawLongBits(2.5);
    UnboxedRet wd = UnboxedRet.fromBanks(g, 2, 0, 1);
    check("unboxed-wd-values",
        wd instanceof UnboxedRet.RetWD rw && rw.w0 == 11L && rw.d0 == 2.5,
        "lane drift");
    Fiber h = bank();
    Object marker = new Object();
    h.r[0] = marker;
    h.r[1] = new Object();
    UnboxedRet rr = UnboxedRet.fromBanks(h, 0, 2, 0);
    check("unboxed-rr",
        rr instanceof UnboxedRet.RetRR rrp && rrp.r0 == marker, "missed RetRR");
    Fiber k = bank();
    k.w[0] = 3L;
    k.w[1] = 4L;
    check("unboxed-fromcarrier",
        UnboxedRet.fromCarrier(UnboxedRet.RetWW.class, k)
            instanceof UnboxedRet.RetWW, "carrier drift");
    check("exceptions-placeholders",
        RtsExceptions.stackOverflow() != null
            && RtsExceptions.blockedIndefinitelyOnSTM() != null
            && RtsExceptions.blockedIndefinitelyOnMVar() != null
            && RtsExceptions.nonTermination() != null
            && RtsExceptions.stackOverflow() == RtsExceptions.stackOverflow(),
        "placeholder drift");
    check("cancelresult-values",
        CancelResult.values().length == 3
            && CancelResult.valueOf("LOST") == CancelResult.LOST,
        "values");
    check("casanchor-lookup", CasAnchor.lookup() != null, "null lookup");
    check("stack-fiber-is-stack", bank() instanceof Stack, "Fiber is not a Stack");
  }

  // ------------------------------------------------------- negative: refuse

  private static void negativeRefusals() {
    refusesMsg("neg-fork-null-parent", IllegalArgumentException.class,
        "fork: null parent", () -> ForkOps.fork(null, "x"));
    refusesMsg("neg-fork-no-scheduler", IllegalArgumentException.class,
        "fork: parent has no scheduler", () -> ForkOps.fork(bareFiber(), "x"));
    try (Pump p = new Pump()) {
      Fiber owned = p.fiber();
      Scheduler foreignSched = new Scheduler(1);
      try {
        refusesMsg("neg-fork-not-owned", IllegalArgumentException.class,
            "fork: parent not owned by scheduler",
            () -> ForkOps.spawn(foreignSched, owned, "x", 0, false));
        refusesMsg("neg-fork-null-sched", IllegalArgumentException.class,
            "fork: parent not owned by scheduler",
            () -> ForkOps.spawn(null, owned, "x", 0, false));
      } finally {
        foreignSched.shutdown();
      }
      refusesMsg("neg-status-null", NullPointerException.class,
          "ThreadOps.status holder", () -> ThreadOps.status(null));
      Fiber wildToken = p.fiber();
      wildToken.state = FiberState.BLOCKED;
      wildToken.waitToken = new Object();
      refusesMsg("neg-status-wild-token", IllegalStateException.class,
          "not a WaitEdge", () -> ThreadOps.status(ThreadId.forFiber(wildToken)));
      Fiber unmapped = p.fiber();
      unmapped.state = FiberState.BLOCKED;
      unmapped.blockedOn = new Object();
      refusesMsg("neg-status-unmapped", IllegalStateException.class,
          "unmapped blockedOn", () -> ThreadOps.status(ThreadId.forFiber(unmapped)));
      Fiber noPin = p.fiber();
      noPin.state = FiberState.BLOCKED;
      StubLane lane = new StubLane();
      noPin.waitToken = new WaitEdge(WaitEdge.Kind.BOUND_PARK,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, noPin, 0);
      refusesMsg("neg-status-boundpark", IllegalStateException.class,
          "no pinned status", () -> ThreadOps.status(ThreadId.forFiber(noPin)));
      Fiber sender = p.fiber();
      ThreadId tid = ThreadId.forFiber(p.fiber());
      refusesMsg("neg-kill-null-sender", NullPointerException.class,
          "killThread#: sender fiber", () -> KillThreadOps.killThread(null, tid, "x"));
      refusesMsg("neg-kill-null-tid", NullPointerException.class,
          "killThread#: ThreadId#", () -> KillThreadOps.killThread(sender, null, "x"));
      refusesMsg("neg-kill-null-ex", NullPointerException.class,
          "killThread#: exception",
          () -> KillThreadOps.killThread(sender, tid, null));
      refusesMsg("neg-kill-forged", IllegalArgumentException.class,
          "not a ThreadId holder",
          () -> KillThreadOps.killThread(sender, "forged", "x"));
      refusesMsg("neg-observe-listthreads-null", NullPointerException.class,
          "listThreads", () -> ThreadObserveOps.listThreads((Scheduler) null));
      refusesMsg("neg-observe-rtsgetthreadid", IllegalArgumentException.class,
          "rtsGetThreadId", () -> ThreadObserveOps.rtsGetThreadId("nope"));
      Info other = Info.constructor("B3.Other", 2,
          new byte[] {Abi.REP_REF}, new String[] {"unlifted"});
      check("neg-observe-unwrap-wrongtag",
          ThreadObserveOps.unwrapEvaluatedThreadId(new Con.R1(other, tid)) == null,
          "admitted");
      refusesMsg("neg-threadid-null", NullPointerException.class,
          "ThreadId.forFiber fiber", () -> ThreadId.forFiber(null));
    }
    refusesMsg("neg-delay-null", NullPointerException.class,
        "delay#: null fiber", () -> Delay.delayUs(null, 1L));
    Fiber schedulerless = bareFiber();
    schedulerless.next = ContinueResume.frame();
    check("neg-delay-no-timers", Delay.delayUs(schedulerless, 1L) == Abi.FAULT,
        "no-timer did not fault");
    refusesMsg("neg-boundpark-null-input", NullPointerException.class,
        "BoundTaskPark.classify input",
        () -> BoundTaskPark.classify(null));
    refusesMsg("neg-parkinput-null-lane", NullPointerException.class,
        "BoundTaskPark.ParkInput lane",
        () -> new BoundTaskPark.ParkInput(
            null, bareFiber(), BoundTaskPark.Direction.READ, null, false));
    SparkPool pool = new SparkPool(1, new ArrayList<>());
    refusesMsg("neg-spark-reclassify-null", IllegalStateException.class,
        "spark is not converted", () -> pool.reclassifyFizzled(null));
    SparkPool.Spark fresh = pool.create(0, new Object());
    refusesMsg("neg-spark-reclassify-created", IllegalStateException.class,
        "spark is not converted", () -> pool.reclassifyFizzled(fresh));
    Fiber banked = bank();
    refusesMsg("neg-unboxed-triple", LinkageError.class,
        "REFUSED: UnboxedRet has no carrier for 5 words, 0 refs, 0 doubles",
        () -> UnboxedRet.fromBanks(banked, 5, 0, 0));
    Fiber banked2 = bank();
    refusesMsg("neg-unboxed-triple-ref", LinkageError.class,
        "REFUSED: UnboxedRet has no carrier for 1 words, 2 refs, 3 doubles",
        () -> UnboxedRet.fromBanks(banked2, 1, 2, 3));
    Fiber banked3 = bank();
    refusesMsg("neg-unboxed-carrier", LinkageError.class,
        "REFUSED: UnboxedRet has no carrier for",
        () -> UnboxedRet.fromCarrier(String.class, banked3));
    try {
      StackDecodeFacade.getStackFields(null);
      check("neg-decode-null-fields", false, "admitted");
    } catch (StackClone.CloneFailedException expected) {
      check("neg-decode-null-fields", true, "");
    }
    try {
      StackDecodeFacade.getWord(null, 0L);
      check("neg-decode-null-word", false, "admitted");
    } catch (StackClone.CloneFailedException expected) {
      check("neg-decode-null-word", true, "");
    }
    try {
      StackDecodeFacade.advanceStackFrameLocation(bareFiber(), null, 0L);
      check("neg-decode-null-advance", false, "admitted");
    } catch (StackClone.CloneFailedException expected) {
      check("neg-decode-null-advance", true, "");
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

  private static void zeroAllocCapCount() {
    if (interpretedMode()) {
      skip("zero-alloc-capcount", "interpreter allocates; pinned by default mode");
      return;
    }
    SparkPool pool = new SparkPool(2, new ArrayList<>());
    for (int k = 0; k < 20_000; k++) {
      pool.capCount();
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        pool.capCount();
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-capcount", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocClassify() {
    if (interpretedMode()) {
      skip("zero-alloc-classify", "interpreter allocates; pinned by default mode");
      return;
    }
    StubLane lane = new StubLane();
    Fiber f = bareFiber();
    WaitEdge edge = new WaitEdge(WaitEdge.Kind.FD_READ,
        WaitEdge.EdgeClass.RESOURCE_TO_WAITER, lane, f, 0);
    BoundTaskPark.ParkInput in = new BoundTaskPark.ParkInput(
        lane, f, BoundTaskPark.Direction.READ, edge, true);
    for (int k = 0; k < 20_000; k++) {
      BoundTaskPark.classify(in);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        BoundTaskPark.classify(in);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-classify", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  private static void zeroAllocUnwrap() {
    if (interpretedMode()) {
      skip("zero-alloc-unwrap", "interpreter allocates; pinned by default mode");
      return;
    }
    Object garbage = new Object();
    for (int k = 0; k < 20_000; k++) {
      ThreadObserveOps.unwrapEvaluatedThreadId(garbage);
    }
    long firstDelta = 0;
    long delta = -1;
    for (int w = 0; w < 3; w++) {
      long before = allocatedBytes();
      for (int k = 0; k < 50_000; k++) {
        ThreadObserveOps.unwrapEvaluatedThreadId(garbage);
      }
      delta = allocatedBytes() - before;
      if (w == 0) {
        firstDelta = delta;
      } else if (delta == 0) {
        break;
      }
    }
    check("zero-alloc-unwrap", delta == 0, "delta=" + delta + " first=" + firstDelta);
  }

  // ------------------------------------------------- timing (evidence only)

  private static void timingLegs() {
    try (Pump p = new Pump()) {
      Fiber parent = p.fiber();
      int rounds = 2_000;
      for (int k = 0; k < 500; k++) {
        ForkOps.fork(parent, "warm");
      }
      long start = System.nanoTime();
      for (int k = 0; k < rounds; k++) {
        ForkOps.fork(parent, "timed");
      }
      long nanos = System.nanoTime() - start;
      System.out.println("metric fork-roundtrip-ns-per-op="
          + String.format("%.3f", nanos / (1.0 * rounds)));

      ThreadId holder = ThreadId.forFiber(parent);
      for (int k = 0; k < 5_000; k++) {
        ThreadOps.status(holder);
      }
      start = System.nanoTime();
      for (int k = 0; k < 50_000; k++) {
        ThreadOps.status(holder);
      }
      nanos = System.nanoTime() - start;
      System.out.println("metric status-triple-ns-per-op="
          + String.format("%.3f", nanos / (1.0 * 50_000)));

      SparkPool pool = new SparkPool(1, new ArrayList<>());
      for (int k = 0; k < rounds; k++) {
        pool.create(0, "timed");
      }
      start = System.nanoTime();
      int drained = 0;
      SparkPool.Spark s;
      while ((s = pool.turn(0, 0, false)) != null) {
        drained++;
      }
      nanos = System.nanoTime() - start;
      System.out.println("metric spark-turn-ns-per-op="
          + String.format("%.3f", nanos / (1.0 * Math.max(1, drained))));
      check("timing-fork", true, "");
      check("timing-status", true, "");
      check("timing-spark-turn", true, "");
    } catch (Throwable t) {
      check("timing-fork", false, t.toString());
      check("timing-status", false, t.toString());
      check("timing-spark-turn", false, t.toString());
    }
  }

  // ------------------------------------------------------------------ main

  /**
   * Runs every leg. Prints {@code perf-rts-concurrency-sched-b3-triad (...)}
   * with the pass count, like the sibling B3 harnesses.
   */
  public static void main(String[] args) {
    regressionHelpersPresent();
    regressionCodeBudget();
    regressionNoConcat();
    regressionNoNew();
    positiveFork();
    positiveThreadStatus();
    positiveKillDead();
    positiveSparks();
    positiveDelay();
    positiveBoundPark();
    positiveBankPool();
    positiveResumeObserve();
    positiveUnboxed();
    negativeRefusals();
    zeroAllocCapCount();
    zeroAllocClassify();
    zeroAllocUnwrap();
    timingLegs();
    System.out.println(
        "perf-rts-concurrency-sched-b3-triad (" + passed + " passed, "
            + FAILURES.size() + " failed)");
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES: " + FAILURES);
      System.exit(1);
    }
  }
}

