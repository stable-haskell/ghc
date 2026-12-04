// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * B3 RTS spark/spec/PAP-specializer/closure-inspect check: cold-path
 * outlining for C2/Graal saturation parity on the {@code par#} / {@code
 * spark#} / {@code getSpark#} / {@code numSparks#} lane, the Tier-2
 * speculation profiler and its {@code invokedynamic} bootstrap, the PAP
 * hot-shape specializer hooks, and the no-force closure inspection ops.
 *
 * <p>See Note [B3 RTS Spark/Spec Inline Budget] in {@link
 * UnpackClosureOps}: the hot {@code unpack} / {@code shapeWords} / {@code
 * unpackThunk} bodies used to exceed C2 {@code FreqInlineSize} (325 B at
 * 484 B / 443 B / 370 B) with the REFUSED diagnostics, overflow guards,
 * and materialization inline. The fix outlines the cold {@code refuse*},
 * {@code shapeMatchesHeap}, {@code conNWords}, {@code isRefShape}, and
 * {@code publishUnpacked*} helpers with identical order, values, faults,
 * and explicit-stack discipline, and answers the pool count
 * allocation-free ({@link SparkPool#capCount}). No benchmark, symbol, or
 * constant special-casing; no new flags; VarHandle/JMM ordering and
 * stack/heap discipline unchanged (INV-RTS-004, INV-STACK-001..005,
 * INV-HEAP-002).
 *
 * <p>INV-QUAL-007 triad mapping:
 * <ul>
 *   <li>regression: the {@code b3-refl-*} legs pin the new cold helpers
 *       (absent pre-fix) and {@link SparkPool#capCount}; the {@code
 *       b3-code-*} legs pin every hot entry at or under 325 B on the real
 *       {@code .class} bytes (pre-fix sources keep the cold arms inline,
 *       so they fail these legs first and pass after); the {@code
 *       b3-noconcat-*} legs pin zero {@code StringConcatFactory}
 *       {@code invokedynamic}s in the outlined hot bodies.</li>
 *   <li>positive (+): spark enqueue/steal/convert/fizzle parity (victim
 *       sweep order, dud rules, {@code capCount} vs snapshot agreement);
 *       speculation accounting trajectories (success/abort/discard,
 *       flip thresholds, settle-freeze, fast/lazy/evaluate equivalence,
 *       bootstrap link); PAP specialization (pre-threshold MISS,
 *       threshold crossing, hidden-class enter parity, per-site MISS on
 *       arity mismatch); closure-inspect facts (layout arithmetic,
 *       guest-pointer set, admitted W1/W2 unpack end-to-end, IPE miss
 *       order).</li>
 *   <li>negative (-): null pools/payloads/fibers, out-of-range
 *       capabilities, unknown slots/sites, malformed carriers (PAP,
 *       non-constructor, legacy, empty, bad tag, heapless,
 *       heap-disagreeing, shape-mismatched), gate-refused thunks, and
 *       bootstrap link faults — all fail closed deterministically, never
 *       throwing past the named fault.</li>
 * </ul>
 *
 * <p>Run in both default mode and with the fastRuntime system property
 * enabled: every leg is mode-aware and the tally line must match in both.
 */
public final class PerfRtsSparkSpecB3Check {
  private PerfRtsSparkSpecB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int TOTAL = 0;

  private static void check(String name, boolean ok, String detail) {
    TOTAL++;
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** C2 default {@code FreqInlineSize}: the hot-path inlining budget. */
  private static final int INLINE_BUDGET = 325;

  public static int run() {
    FAILURES.clear();
    TOTAL = 0;
    try {
      regressionHelpersPresent();
    } catch (Throwable t) {
      check("b3-refl-ran", false, t.toString());
    }
    try {
      regressionCodeBudget();
    } catch (Throwable t) {
      check("b3-code-ran", false, t.toString());
    }
    try {
      regressionNoConcat();
    } catch (Throwable t) {
      check("b3-noconcat-ran", false, t.toString());
    }
    try {
      sparkParity();
    } catch (Throwable t) {
      check("b3-spark-ran", false, t.toString());
    }
    try {
      specParity();
    } catch (Throwable t) {
      check("b3-spec-ran", false, t.toString());
    }
    try {
      papParity();
    } catch (Throwable t) {
      check("b3-pap-ran", false, t.toString());
    }
    try {
      closureParity();
    } catch (Throwable t) {
      check("b3-closure-ran", false, t.toString());
    }
    try {
      refusals();
    } catch (Throwable t) {
      check("b3-neg-ran", false, t.toString());
    }
    int n = FAILURES.size();
    if (n == 0) {
      System.out.println("ok perf-rts-spark-spec-b3-triad (" + TOTAL + " checks)");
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

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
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

  /** Never-entered body for sparked/thunk probes (mirrors the spark seam stub). */
  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during spark-spec-b3 check");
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
   * the executed hot paths below build no strings, so every outlined or
   * allocation-free hot entry must report zero.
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
      for (var e : ((CodeModel) attr).elementStream().toList()) {
        if (e instanceof InvokeDynamicInstruction indy
            && indy.bootstrapMethod().owner().displayName()
                .equals("java.lang.invoke.StringConcatFactory")) {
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
    System.out.println(tag + " max=" + worst + "B (" + worstName + ")");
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

  private static void expectHelper(Class<?> cls, String name) {
    boolean ok = false;
    for (var m : cls.getDeclaredMethods()) {
      if (m.getName().equals(name)) {
        ok = true;
        break;
      }
    }
    check("b3-refl-" + name, ok, cls.getSimpleName() + " lacks " + name);
  }

  // ------------------------------------------------- regression: reflection

  private static void regressionHelpersPresent() {
    expectHelper(SparkPool.class, "capCount");
    expectHelper(UnpackClosureOps.class, "refusePap");
    expectHelper(UnpackClosureOps.class, "refuseNonConstructor");
    expectHelper(UnpackClosureOps.class, "refuseBadKind");
    expectHelper(UnpackClosureOps.class, "refuseLegacy");
    expectHelper(UnpackClosureOps.class, "refuseEmpty");
    expectHelper(UnpackClosureOps.class, "refuseHuge");
    expectHelper(UnpackClosureOps.class, "refuseBadTag");
    expectHelper(UnpackClosureOps.class, "refuseNoHeap");
    expectHelper(UnpackClosureOps.class, "shapeMatchesHeap");
    expectHelper(UnpackClosureOps.class, "refuseHeapDisagree");
    expectHelper(UnpackClosureOps.class, "refuseThunkHuge");
    expectHelper(UnpackClosureOps.class, "refuseThunkAttach");
    expectHelper(UnpackClosureOps.class, "publishUnpackedWords");
    expectHelper(UnpackClosureOps.class, "publishUnpackedThunk");
    expectHelper(UnpackClosureOps.class, "refuseShapeWords");
    expectHelper(UnpackClosureOps.class, "conNWords");
    expectHelper(UnpackClosureOps.class, "refuseShortShape");
    expectHelper(UnpackClosureOps.class, "refuseEmptyShape");
    expectHelper(UnpackClosureOps.class, "refuseRefShape");
    expectHelper(UnpackClosureOps.class, "refuseUnknownShape");
    expectHelper(UnpackClosureOps.class, "isRefShape");
  }

  // ------------------------------------------------------ regression: budget

  private static void regressionCodeBudget() {
    checkBudget("b3-code-spark-budget", "b3-spark", SparkPool.class,
        "create", "turn", "pending", "pendingAll", "thunksSnapshot", "capCount");
    checkBudget("b3-code-primop-budget", "b3-primop", SparkPrimopOps.class,
        "fizzled", "par", "spark", "getSpark", "numSparks", "drainLive");
    checkBudget("b3-code-profiler-budget", "b3-profiler", SpeculationProfiler.class,
        "shouldSpeculate", "recordSuccess", "recordAbort", "recordDiscard",
        "fastPath", "lazyPath", "evaluate", "budgetExhausted", "maybeSettle");
    checkBudget("b3-code-bootstrap-budget", "b3-bootstrap", SpeculativeEvalBootstrap.class,
        "bootstrap", "warmupProbe", "eagerBounded", "lazyAlloc",
        "peekOrAbort", "peekAll", "consumeProbe", "reprobeDue", "flushSyncBatch");
    checkBudget("b3-code-pap-budget", "b3-pap", PapSpecializer.class,
        "observe", "observeTarget", "observeFun", "countHot", "specFor",
        "wordCountOf", "refCountOf", "refAt", "dictionaryOf",
        "tryEnterVoid", "tryEnterVoidKnown", "tryEnterRef", "tryEnterRefKnown",
        "tryEnterWord", "tryEnterWordKnown", "tryEnterRR", "tryEnterRW",
        "tryEnterWR", "tryEnterWW", "usableSite", "dictNeedsObserve", "refused",
        "finishEnter", "isSpecialized",
        "testArityVoid", "testArityRef", "testArityWord",
        "testArityRR", "testArityRW", "testArityWR", "testArityWW");
    checkBudget("b3-code-layout-budget", "b3-layout", ThunkPapLayout.class,
        "isGuestPointer", "ptrCount", "nonptrCount", "widthGateSatisfied",
        "thunkNativeType", "papNativeType", "nativeTypeFor", "offsetsFor",
        "fieldOffsets", "constrTag", "imageTagSlot", "headerWords",
        "dataSizeBytes", "numericBase");
    checkBudget("b3-code-size-budget", "b3-size", ThunkClosureSizeOps.class,
        "thunkSizeWords");
    checkBudget("b3-code-unpack-budget", "b3-unpack", UnpackClosureOps.class,
        "unpack", "unpackThunk", "shapeWords", "conNWords", "laneRefusal",
        "ordinal", "shapeMatchesHeap", "fullWordOffsets",
        "publishUnpackedWords", "publishUnpackedThunk", "isRefShape");
    checkBudget("b3-code-wherefrom-budget", "b3-wherefrom", WhereFromOps.class,
        "whereFrom", "whereFromThunk", "whereFromPap", "lookupAndFill");
  }

  // ----------------------------------------------------- regression: concat

  private static void regressionNoConcat() {
    // The executed hot paths build no strings: outlining moved every
    // diagnostic concat into the cold refuse* arms (getSpark keeps its
    // single out-of-range throw concat on the fault-only branch).
    checkNoConcat("b3-noconcat-spark", SparkPool.class, "create", "turn", "pending", "capCount");
    checkNoConcat("b3-noconcat-primop", SparkPrimopOps.class,
        "fizzled", "par", "spark", "numSparks", "drainLive");
    checkNoConcat("b3-noconcat-size", ThunkClosureSizeOps.class, "thunkSizeWords");
    checkNoConcat("b3-noconcat-unpack", UnpackClosureOps.class,
        "unpack", "unpackThunk", "shapeWords", "conNWords",
        "publishUnpackedWords", "publishUnpackedThunk", "shapeMatchesHeap");
  }

  // ------------------------------------------------------- positive: sparks

  private static void sparkParity() {
    // par# pushes a live thunk locally and always returns 1.
    {
      SparkPool pool = new SparkPool(2, new ArrayList<>());
      Thunk thunk = liveThunk("b3-par-live");
      check("b3-spark-par-one", SparkPrimopOps.par(pool, 0, thunk) == 1L, "par result");
      check("b3-spark-par-local", SparkPrimopOps.numSparks(pool, 0) == 1L, "local count");
      check("b3-spark-par-other", SparkPrimopOps.numSparks(pool, 1) == 0L, "other cap");
      check("b3-spark-created", pool.created == 1, "created=" + pool.created);
      check("b3-spark-capcount", pool.capCount() == 2, "capCount=" + pool.capCount());
      check("b3-spark-capcount-agrees", pool.capCount() == pool.pendingAll().size(),
          "snapshot shape differs");
    }
    // spark# returns its argument identical; duds never push.
    {
      SparkPool pool = new SparkPool(2, new ArrayList<>());
      Thunk thunk = liveThunk("b3-spark-live");
      check("b3-spark-ident", SparkPrimopOps.spark(pool, 1, thunk) == thunk, "identity");
      check("b3-spark-pushed", SparkPrimopOps.numSparks(pool, 1) == 1L, "pushed");
      check("b3-spark-value-dud", SparkPrimopOps.par(pool, 0, "value") == 1L, "dud result");
      Thunk done = liveThunk("b3-spark-done");
      done.publish("result");
      check("b3-spark-evaluated-dud", SparkPrimopOps.par(pool, 0, done) == 1L, "eval dud");
      check("b3-spark-duds-unrecorded",
          SparkPrimopOps.numSparks(pool, 0) == 0L && pool.created == 1,
          "created=" + pool.created);
      check("b3-spark-fizzled-false", !SparkPrimopOps.fizzled(thunk), "live sparkable");
      check("b3-spark-fizzled-value", SparkPrimopOps.fizzled("value"), "value dud");
      check("b3-spark-fizzled-null", SparkPrimopOps.fizzled(null), "null dud");
      check("b3-spark-fizzled-eval", SparkPrimopOps.fizzled(done), "evaluated dud");
    }
    // turn: convert, fizzle, and the cross-cap victim sweep order.
    {
      List<String> trace = new ArrayList<>();
      SparkPool pool = new SparkPool(2, trace);
      Thunk t0 = liveThunk("b3-turn-0");
      Thunk t1 = liveThunk("b3-turn-1");
      pool.create(1, t1);
      pool.create(0, t0);
      SparkPool.Spark got = SparkPrimopOps.getSpark(pool, 0);
      check("b3-spark-local-first", got != null && got.thunk == t0, "local order");
      check("b3-spark-converted", got.status == SparkPool.Status.CONVERTED, "status=" + got.status);
      got = SparkPrimopOps.getSpark(pool, 0);
      check("b3-spark-victim-sweep", got != null && got.thunk == t1, "victim order");
      // The steal is recorded in the counter and trace; the Spark itself is
      // re-marked CONVERTED by the turn tail (matches the retained seam).
      check("b3-spark-stolen",
          got.status == SparkPool.Status.CONVERTED && pool.stolen == 1
              && trace.contains("spark-steal"),
          "status=" + got.status + " stolen=" + pool.stolen);
      check("b3-spark-empty", SparkPrimopOps.getSpark(pool, 0) == null, "drained");
      check("b3-spark-numsparks-zero", SparkPrimopOps.numSparks(pool, 0) == 0L, "count");
    }
    // Turn-time fizzle: an evaluated-before-convert spark is discarded.
    {
      SparkPool pool = new SparkPool(1, new ArrayList<>());
      Thunk thunk = liveThunk("b3-fizzle");
      pool.create(0, thunk);
      SparkPool.Spark s = pool.turn(0, 0, true);
      check("b3-spark-fizzle-status", s.status == SparkPool.Status.FIZZLED, "status=" + s.status);
      check("b3-spark-fizzle-count", pool.fizzled == 1 && pool.converted == 0,
          "f=" + pool.fizzled + " c=" + pool.converted);
      pool.create(0, thunk);
      thunk.publish("now");
      SparkPool.Spark live = SparkPrimopOps.getSpark(pool, 0);
      check("b3-spark-getspark-skips-dead", live == null, "dead spark dropped");
      check("b3-spark-reclassified", pool.fizzled == 2 && pool.converted == 0,
          "f=" + pool.fizzled + " c=" + pool.converted);
    }
  }

  // ------------------------------------------------------------ positive: spec

  private static void specParity() {
    SpeculationProfiler.reset();
    // Success accounting with no flip on a clean site.
    {
      String key = "b3-spec-clean";
      for (int i = 0; i < 64; i++) {
        SpeculationProfiler.recordSuccess(key);
      }
      check("b3-spec-success-count", SpeculationProfiler.successes(key) == 64, "successes");
      check("b3-spec-clean-schemes", SpeculationProfiler.shouldSpeculate(key), "still speculates");
      check("b3-spec-clean-settled", SpeculationProfiler.isSettledFast(key), "settled fast");
      check("b3-spec-force-rate", SpeculationProfiler.forceRate(key) == 1.0d, "force rate");
      check("b3-spec-abort-rate", SpeculationProfiler.abortRate(key) == 0.0d, "abort rate");
    }
    // Nine aborts in nine attempts trips the 12.5% latch permanently.
    {
      String key = "b3-spec-abort";
      for (int i = 0; i < 9; i++) {
        SpeculationProfiler.recordAbort(key);
      }
      check("b3-spec-abort-flip", !SpeculationProfiler.shouldSpeculate(key), "flipped lazy");
      check("b3-spec-abort-count", SpeculationProfiler.aborts(key) == 9, "aborts");
      SpeculationProfiler.recordSuccess(key);
      check("b3-spec-flip-sticky", !SpeculationProfiler.shouldSpeculate(key), "stays lazy");
    }
    // Eight aborts under sixty successes stay speculative (8/68 <= 1/8).
    {
      String key = "b3-spec-mixed";
      for (int i = 0; i < 8; i++) {
        SpeculationProfiler.recordAbort(key);
      }
      for (int i = 0; i < 60; i++) {
        SpeculationProfiler.recordSuccess(key);
      }
      check("b3-spec-mixed-schemes", SpeculationProfiler.shouldSpeculate(key), "no flip");
    }
    // Discards flip a never-forced site (0/8 forced < 7/8).
    {
      String key = "b3-spec-discard";
      for (int i = 0; i < 8; i++) {
        SpeculationProfiler.recordDiscard(key);
      }
      check("b3-spec-discard-flip", !SpeculationProfiler.shouldSpeculate(key), "discard flip");
      check("b3-spec-discards", SpeculationProfiler.discards(key) == 8, "discard count");
    }
    // Fast/lazy/evaluate equivalence through one registered site.
    {
      String key = "b3-spec-eval";
      int slot = SpeculationProfiler.registerSpeculativeSite(key, () -> 42, () -> -1);
      check("b3-spec-slot", slot == SpeculationProfiler.slotFor(key), "slot roundtrip");
      check("b3-spec-fast", SpeculationProfiler.fastPath(slot).equals(42), "fast value");
      check("b3-spec-lazy", SpeculationProfiler.lazyPath(slot).equals(-1), "lazy value");
      try {
        check("b3-spec-evaluate", SpeculationProfiler.evaluate(key).equals(42), "evaluate");
      } catch (Throwable t) {
        check("b3-spec-evaluate", false, t.toString());
      }
      check("b3-spec-settarget-zero", SpeculationProfiler.setTargetCount(key) == 0, "no flips");
    }
    // A throwing fast body reverts to the lazy factory with an abort counted.
    {
      String key = "b3-spec-revert";
      RuntimeException boom = new ArithmeticException("div by zero");
      SpeculationProfiler.registerSpeculativeSite(key, () -> {
        throw boom;
      }, () -> "lazy");
      int slot = SpeculationProfiler.slotFor(key);
      check("b3-spec-revert-value", SpeculationProfiler.fastPath(slot).equals("lazy"), "reverted");
      check("b3-spec-revert-abort", SpeculationProfiler.aborts(key) == 1, "abort counted");
    }
    // Budget corners and the unknown-site contract.
    check("b3-spec-budget-under", !SpeculationProfiler.budgetExhausted(15), "15 < 16");
    check("b3-spec-budget-at", SpeculationProfiler.budgetExhausted(16), "16 >= 16");
    check("b3-spec-fresh-schemes", SpeculationProfiler.shouldSpeculate("b3-spec-never-seen"),
        "fresh optimistic");
    check("b3-spec-fresh-rate", SpeculationProfiler.forceRate("b3-spec-never-seen") == 1.0d,
        "fresh rate");
    // Bootstrap link: the allowlisted ()Object site resolves and evaluates.
    {
      String key = "b3-spec-boot";
      int slot = SpeculationProfiler.registerSpeculativeSite(key, () -> 7, () -> -7);
      try {
        var site = SpeculativeEvalBootstrap.bootstrap(
            MethodHandles.lookup(), "spec", SpeculativeEvalBootstrap.CALLSITE_TYPE, slot);
        check("b3-spec-boot-link", site != null, "linked");
        check("b3-spec-boot-desc",
            SpeculativeEvalBootstrap.BOOTSTRAP_DESC.startsWith(
                "(Ljava/lang/invoke/MethodHandles$Lookup;")
                && SpeculativeEvalBootstrap.BOOTSTRAP_DESC.endsWith(
                    ")Ljava/lang/invoke/CallSite;"),
            SpeculativeEvalBootstrap.BOOTSTRAP_DESC);
        check("b3-spec-boot-allowed",
            SpeculativeEvalBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrap"), "allowlist");
        check("b3-spec-boot-eval", site.getTarget().invoke().equals(7), "callsite value");
      } catch (Throwable t) {
        check("b3-spec-boot-link", false, t.toString());
      }
    }
    // v2 pure helpers: re-probe period, capture peeks, and the sync ring.
    check("b3-spec-reprobe-zero", !SpeculativeEvalBootstrap.reprobeDue(0), "0 never due");
    check("b3-spec-reprobe-hit", SpeculativeEvalBootstrap.reprobeDue(1024), "period due");
    check("b3-spec-reprobe-miss", !SpeculativeEvalBootstrap.reprobeDue(1025), "off period");
    check("b3-spec-peek-ident",
        SpeculativeEvalBootstrap.peekOrAbort("plain").equals("plain"), "non-thunk ident");
    {
      Con elem = Con.make(Info.constructor("b3.pk", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"}), new long[] {3}, new Object[0]);
      Thunk settled = liveThunk("b3-settled");
      settled.publish(elem);
      Object peeked = null;
      try {
        peeked = SpeculativeEvalBootstrap.peekOrAbort(settled);
      } catch (Throwable t) {
        check("b3-spec-peek-settled", false, t.toString());
      }
      check("b3-spec-peek-settled", peeked == elem, "settled unwraps");
      boolean aborted = false;
      try {
        SpeculativeEvalBootstrap.peekOrAbort(liveThunk("b3-outer"));
      } catch (SpeculationProfiler.SpeculativeAbort a) {
        aborted = true;
      } catch (Throwable t) {
        check("b3-spec-peek-abort", false, t.toString());
      }
      check("b3-spec-peek-abort", aborted, "outer thunk aborts");
    }
    check("b3-spec-sync-empty", SpeculativeEvalBootstrap.flushSyncBatch() == 0, "ring drains 0");
    // Snapshot determinism and the reset affordance.
    {
      Map<String, String> snap = SpeculationProfiler.snapshot();
      check("b3-spec-snapshot", snap.containsKey("b3-spec-clean"), "snapshot has clean site");
      SpeculationProfiler.reset();
      check("b3-spec-reset", SpeculationProfiler.attempts("b3-spec-clean") == 0, "reset clears");
      SpeculativeEvalBootstrap.v2Reset();
    }
  }

  // -------------------------------------------------- positive: PAP specializer

  private static void papParity() {
    PapSpecializer.resetForTests();
    // Pre-threshold observations miss with no hidden class.
    Info cold = funInfo("b3-pap-cold", 0, 0, 1);
    Pap coldPap = new Pap.C0(cold, 1);
    {
      Fiber f = fiber();
      int st = PapSpecializer.tryEnterVoidKnown(f, coldPap, 0, 0);
      check("b3-pap-cold-miss", st == PapSpecializer.MISS, "status=" + st);
      check("b3-pap-cold-count", PapSpecializer.countFor(cold, 0, 0, null) == 1L, "counted once");
      check("b3-pap-cold-unspec", !PapSpecializer.isSpecialized(cold, 0, 0), "not specialized");
    }
    // observeFun trajectory and the target dispatch.
    Info counted = funInfo("b3-pap-counted", 0, 0, 1);
    PapSpecializer.observeFun(counted);
    PapSpecializer.observeFun(counted);
    PapSpecializer.observeFun(counted);
    check("b3-pap-count-trajectory", PapSpecializer.countFor(counted, 0, 0, null) == 3L,
        "three observations");
    PapSpecializer.observeTarget(counted);
    check("b3-pap-target-fun", PapSpecializer.countFor(counted, 0, 0, null) == 4L, "target feeds");
    PapSpecializer.observeTarget("not-a-pap-or-fun");
    check("b3-pap-target-noop", true, "");
    // Threshold crossing synthesizes the hidden class; the hot enter then
    // runs the register-install tail with Apply-identical discipline.
    Info hot = funInfo("b3-pap-hot", 0, 0, 1);
    Pap hotPap = new Pap.C0(hot, 1);
    check("b3-pap-dictless", PapSpecializer.dictionaryOf(hotPap) == null, "no dictionary");
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD; i++) {
      PapSpecializer.observe(hotPap);
    }
    check("b3-pap-hot-spec", PapSpecializer.isSpecialized(hot, 0, 0), "specialized at 512");
    {
      Fiber f = fiber();
      long fuelBefore = f.fuel;
      int st = PapSpecializer.tryEnterVoidKnown(f, hotPap, 0, 0);
      check("b3-pap-hot-enter", st == Abi.CONTINUE, "status=" + st);
      check("b3-pap-hot-next", f.next == hot, "next=fun");
      check("b3-pap-hot-fuel",
          f.fuel == (FAST_RUNTIME ? fuelBefore - 1 : fuelBefore), "fuel=" + f.fuel);
      check("b3-pap-hot-hits", PapSpecializer.specializedHits() >= 1L, "hit counted");
    }
    // The precomputed-image twin agrees without re-reading the capture.
    {
      Fiber f = fiber();
      int st = PapSpecializer.tryEnterVoid(f, hotPap);
      check("b3-pap-twin-agrees", st == Abi.CONTINUE, "status=" + st);
    }
    // Arity/shape mismatch declines to MISS on every other site.
    {
      Fiber f = fiber();
      Object arg = new Object();
      check("b3-pap-ref-miss",
          PapSpecializer.tryEnterRefKnown(f, hotPap, arg, 0, 0) == PapSpecializer.MISS,
          "ref arity mismatch");
      check("b3-pap-word-miss",
          PapSpecializer.tryEnterWordKnown(f, hotPap, 7L, 0, 0) == PapSpecializer.MISS,
          "word arity mismatch");
      check("b3-pap-rr-miss",
          PapSpecializer.tryEnterRR(f, hotPap, arg, arg) == PapSpecializer.MISS, "rr arity");
      check("b3-pap-rw-miss",
          PapSpecializer.tryEnterRW(f, hotPap, arg, 7L) == PapSpecializer.MISS, "rw arity");
      check("b3-pap-wr-miss",
          PapSpecializer.tryEnterWR(f, hotPap, 7L, arg) == PapSpecializer.MISS, "wr arity");
      check("b3-pap-ww-miss",
          PapSpecializer.tryEnterWW(f, hotPap, 7L, 8L) == PapSpecializer.MISS, "ww arity");
    }
    // Site-name mapping and the guard-chain test predicates.
    check("b3-pap-site-void", PapSpecializer.siteForFastName("fastVoid") == 0, "void site");
    check("b3-pap-site-rr", PapSpecializer.siteForFastName("fastRR") == 3, "rr site");
    check("b3-pap-site-bad", PapSpecializer.siteForFastName("bogus") == -1, "unknown site");
    {
      Fiber f = fiber();
      check("b3-pap-guard-void", PapSpecializer.testArityVoid(f, hotPap, null, 1), "void guard");
      check("b3-pap-guard-ref", PapSpecializer.testArityRef(f, hotPap, new Object(), null, 1),
          "ref guard");
      check("b3-pap-guard-word", PapSpecializer.testArityWord(f, hotPap, 1L, null, 1),
          "word guard");
      check("b3-pap-guard-arity", !PapSpecializer.testArityVoid(f, hotPap, null, 2),
          "arity guard declines");
      check("b3-pap-guard-nopap", !PapSpecializer.testArityVoid(f, "x", null, 1),
          "non-pap declines");
    }
    PapSpecializer.resetForTests();
    check("b3-pap-reset", !PapSpecializer.isSpecialized(hot, 0, 0), "reset drops specs");
  }

  // -------------------------------------------- positive: closure inspection

  /**
   * Attach the heap record to one manifest descriptor EXACTLY as the {@link
   * Linker} does (mirrors the retained unpack seam): pinned counts, offsets,
   * native type, zero-based tag, and the canonical image. Fails loud when
   * the shape cannot carry a record.
   */
  private static void linkExact(Info info) {
    int ptrs = 0;
    int fields = info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        ptrs++;
      }
    }
    int payloadWords = HeapClosureOps.constructorSizeWords(info) - HeapClosureOps.HEADER_WORDS;
    int nonptrWords = payloadWords - ptrs;
    int[] offsets = HeapClosureOps.fieldOffsets(info);
    int nativeType = Info.constrNativeType(ptrs, nonptrWords);
    int zeroTag = info.tag - 1;
    StackDecodeItbl.ImagePair image;
    try {
      image = StackDecodeItbl.imageForConstructor(info, ptrs, nonptrWords, zeroTag, nativeType);
    } catch (StackClone.CloneFailedException e) {
      throw new AssertionError("linkExact refused: " + e.getMessage());
    }
    info.attachHeapInfo(new Info.HeapInfo(
        image.structAddr, image.keyAddr, nativeType, zeroTag, ptrs, nonptrWords, offsets));
  }

  private static void closureParity() {
    // Pure carrier facts: geometry, tags, widths, and the guest-pointer set.
    check("b3-layout-offsets",
        java.util.Arrays.equals(ThunkPapLayout.offsetsFor(2, 1), new int[] {0, 8, 16}),
        "refs-first stride");
    check("b3-layout-datasize", ThunkPapLayout.dataSizeBytes(1, 1) == 32, "2+1+1 words");
    check("b3-layout-numericbase", ThunkPapLayout.numericBase(2) == 32, "base past zeros");
    check("b3-layout-tags",
        ThunkPapLayout.thunkNativeType(1, 0) == ThunkPapLayout.TAG_THUNK_1_0
            && ThunkPapLayout.thunkNativeType(0, 2) == ThunkPapLayout.TAG_THUNK_0_2
            && ThunkPapLayout.thunkNativeType(2, 2) == ThunkPapLayout.TAG_THUNK
            && ThunkPapLayout.papNativeType() == ThunkPapLayout.TAG_PAP
            && ThunkPapLayout.nativeTypeFor(Abi.THUNK, 1, 1) == ThunkPapLayout.TAG_THUNK_1_1
            && ThunkPapLayout.nativeTypeFor(Abi.PAP, 9, 9) == ThunkPapLayout.TAG_PAP,
        "pinned native types");
    check("b3-layout-headers",
        ThunkPapLayout.headerWords(Abi.CONSTRUCTOR) == 1
            && ThunkPapLayout.headerWords(Abi.THUNK) == 2
            && ThunkPapLayout.constrTag(Abi.THUNK) == ThunkPapLayout.NON_CONSTRUCTOR_TAG
            && ThunkPapLayout.imageTagSlot(Abi.PAP) == ThunkPapLayout.IMAGE_TAG_SLOT
            && ThunkPapLayout.widthGateSatisfied(0, false)
            && !ThunkPapLayout.widthGateSatisfied(2, false)
            && ThunkPapLayout.widthGateSatisfied(2, true),
        "headers and gates");
    {
      Con elem = Con.make(Info.constructor("b3.gp", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"}), new long[] {5}, new Object[0]);
      Info fun = funInfo("b3.gpf", 0, 0, 1);
      Pap pap = new Pap.C0(fun, 1);
      Thunk thunk = liveThunk("b3.gpt");
      check("b3-layout-guestset",
          ThunkPapLayout.isGuestPointer(elem) && ThunkPapLayout.isGuestPointer(pap)
              && ThunkPapLayout.isGuestPointer(thunk)
              && ThunkPapLayout.isGuestPointer(new HsArray(0))
              && ThunkPapLayout.isGuestPointer(new ByteArray(8))
              && !ThunkPapLayout.isGuestPointer("lifted-string")
              && !ThunkPapLayout.isGuestPointer(null)
              && !ThunkPapLayout.isGuestPointer(new Object()),
          "exact pointer set");
      check("b3-layout-ptrcount",
          ThunkPapLayout.ptrCount(new Object[] {elem, "nope", pap}) == 2, "classified count");
      check("b3-layout-nonptr", ThunkPapLayout.nonptrCount(3) == 3, "word count");
    }
    // Admitted W1 unpack end-to-end through the outlined publish path.
    {
      Info info = Info.constructor("b3.u1", 1,
          new byte[] {Abi.REP_WORD}, new String[] {"word"});
      linkExact(info);
      Con con = Con.make(info, new long[] {0x1122334455667788L}, new Object[0]);
      Fiber f = fiber();
      f.w[0] = 0x5A5AL;
      f.r[0] = con;
      int st = UnpackClosureOps.unpack(f, con);
      check("b3-unpack-w1-status", st == Abi.RETURN, "status=" + st);
      check("b3-unpack-w1-struct", f.r[0] == info.heapInfo().structAddr(), "struct publish");
      ByteArray bytes = (ByteArray) f.r[1];
      check("b3-unpack-w1-ordinal", bytes.readInt64(0) != 0L, "stable ordinal");
      check("b3-unpack-w1-word", bytes.readInt64(8) == 0x1122334455667788L, "payload word");
      check("b3-unpack-w1-array", f.r[2] instanceof HsArray, "empty payload array");
      check("b3-unpack-w1-cleared", f.r[3] == null, "stale lanes cleared");
    }
    // Admitted W2 unpack: two full-word lanes in field order.
    {
      Info info = Info.constructor("b3.u2", 2,
          new byte[] {Abi.REP_INT, Abi.REP_DOUBLE}, new String[] {"int", "double"});
      linkExact(info);
      Con con = Con.make(info, new long[] {7L, Double.doubleToLongBits(0.5)}, new Object[0]);
      Fiber f = fiber();
      int st = UnpackClosureOps.unpack(f, con);
      ByteArray bytes = (ByteArray) f.r[1];
      check("b3-unpack-w2",
          st == Abi.RETURN && bytes.readInt64(8) == 7L
              && bytes.readInt64(16) == Double.doubleToLongBits(0.5),
          "status=" + st);
    }
    // whereFrom# miss order: linked but IPE-unpublished key misses cleanly
    // with the buffer untouched, even when the buffer itself is null.
    {
      Info info = Info.constructor("b3.wf", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"});
      linkExact(info);
      Con con = Con.make(info, new long[] {9L}, new Object[0]);
      Fiber miss = fiber();
      int st = WhereFromOps.whereFrom(miss, con, null);
      check("b3-wherefrom-miss", st == Abi.RETURN && miss.w[0] == 0, "status=" + st);
      try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
        out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
        Addr outBuf = out.addr(0);
        Fiber f = fiber();
        f.w[0] = 0x5A5AL;
        int st2 = WhereFromOps.whereFrom(f, con, outBuf);
        check("b3-wherefrom-miss-buffer",
            st2 == Abi.RETURN && f.w[0] == 0
                && outBuf.readInt64OffAt(0) == 0x5A5A5A5A5A5A5A5AL,
            "status=" + st2);
        check("b3-wherefrom-clears", f.r[0] == null, "reference lanes cleared");
      }
    }
    // whereFrom# over a PAP publishes the shared canonical entry and hits.
    {
      Info fun = funInfo("b3.wfp", 0, 0, 1);
      Pap pap = new Pap.C0(fun, 1);
      try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
        out.fill(0, IpeOps.ENT_BYTES, (byte) 0x00);
        Fiber f = fiber();
        int st = WhereFromOps.whereFrom(f, pap, out.addr(0));
        check("b3-wherefrom-pap", st == Abi.RETURN && f.w[0] == 1, "status=" + st);
      }
    }
  }

  // ------------------------------------------------------- negative: refusals

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      check(name, false, "admitted");
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        check(name, true, "");
      } else {
        check(name, false, "wrong fault: " + failure);
      }
    }
  }

  private static void expectFault(String name, Fiber f, Object closure, String needle) {
    f.w[0] = 0x5A5AL;
    Object sentinel = new Object();
    f.r[0] = sentinel;
    int st = UnpackClosureOps.unpack(f, closure);
    check(name,
        st == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains(needle)
            && f.w[0] == 0x5A5AL && f.r[0] == sentinel,
        "status=" + st + " fault=" + f.faultMessage());
  }

  private static void refusals() {
    // Null carriers and out-of-range capabilities fail loud.
    refuses("b3-neg-unpack-null-fiber", () -> UnpackClosureOps.unpack(null, "x"),
        NullPointerException.class);
    refuses("b3-neg-wherefrom-null-fiber",
        () -> WhereFromOps.whereFrom(null, "x", Addr.pure(0L)), NullPointerException.class);
    refuses("b3-neg-par-null-pool", () -> SparkPrimopOps.par(null, 0, "x"),
        NullPointerException.class);
    refuses("b3-neg-par-null-payload",
        () -> SparkPrimopOps.par(new SparkPool(1, new ArrayList<>()), 0, null),
        NullPointerException.class);
    refuses("b3-neg-spark-null-pool", () -> SparkPrimopOps.spark(null, 0, "x"),
        NullPointerException.class);
    refuses("b3-neg-spark-null-payload",
        () -> SparkPrimopOps.spark(new SparkPool(1, new ArrayList<>()), 0, null),
        NullPointerException.class);
    refuses("b3-neg-getspark-null-pool", () -> SparkPrimopOps.getSpark(null, 0),
        NullPointerException.class);
    refuses("b3-neg-numsparks-null-pool", () -> SparkPrimopOps.numSparks(null, 0),
        NullPointerException.class);
    refuses("b3-neg-getspark-oob-cap",
        () -> SparkPrimopOps.getSpark(new SparkPool(2, new ArrayList<>()), 9),
        IndexOutOfBoundsException.class);
    refuses("b3-neg-numsparks-oob-cap",
        () -> SparkPrimopOps.numSparks(new SparkPool(2, new ArrayList<>()), 9),
        IndexOutOfBoundsException.class);
    // A live payload with a bad capability still reaches the pool lane.
    refuses("b3-neg-par-live-bad-cap",
        () -> SparkPrimopOps.par(new SparkPool(2, new ArrayList<>()), 9, liveThunk("b3-badcap")),
        IndexOutOfBoundsException.class);
    // Speculation: unknown slots, unregistered sites, and hostile captures.
    refuses("b3-neg-spec-slot", () -> SpeculationProfiler.callSiteForSlot(999999),
        IllegalArgumentException.class);
    refuses("b3-neg-spec-eval", () -> SpeculationProfiler.evaluate("b3-spec-never-registered"),
        IllegalStateException.class);
    refuses("b3-neg-boot-slot", () -> SpeculativeEvalBootstrap.bootstrap(
        MethodHandles.lookup(), "spec", SpeculativeEvalBootstrap.CALLSITE_TYPE, 999999),
        BootstrapMethodError.class);
    refuses("b3-neg-boot-type", () -> SpeculativeEvalBootstrap.bootstrap(
        MethodHandles.lookup(), "spec", MethodType.methodType(int.class), 0),
        BootstrapMethodError.class);
    refuses("b3-neg-v2stats", () -> SpeculativeEvalBootstrap.v2Stats(
        PerfRtsSparkSpecB3Check.class, 424242), IllegalStateException.class);
    refuses("b3-neg-layout-null-refs", () -> ThunkPapLayout.ptrCount(null),
        NullPointerException.class);
    refuses("b3-neg-layout-neg-words", () -> ThunkPapLayout.nonptrCount(-1),
        IllegalArgumentException.class);
    refuses("b3-neg-layout-neg-offsets", () -> ThunkPapLayout.offsetsFor(-1, 0),
        IllegalArgumentException.class);
    refuses("b3-neg-layout-huge-data",
        () -> ThunkPapLayout.dataSizeBytes(Integer.MAX_VALUE / 8, 1),
        IllegalArgumentException.class);
    refuses("b3-neg-layout-bad-kind", () -> ThunkPapLayout.nativeTypeFor(999, 0, 0),
        IllegalArgumentException.class);
    refuses("b3-neg-layout-pap-offsets", () -> ThunkPapLayout.fieldOffsets(Abi.PAP, 0, 0),
        IllegalArgumentException.class);
    refuses("b3-neg-layout-pap-header", () -> ThunkPapLayout.headerWords(Abi.PAP),
        IllegalArgumentException.class);
    // closureSize#: null and gate-refused carriers map to IllegalStateException.
    refuses("b3-neg-size-null", () -> ThunkClosureSizeOps.thunkSizeWords(null),
        IllegalStateException.class);
    try {
      ThunkClosureSizeOps.thunkSizeWords(null);
      check("b3-neg-size-null-text", false, "admitted");
    } catch (IllegalStateException e) {
      check("b3-neg-size-null-text",
          e.getMessage() != null && e.getMessage().contains("closureSize#"), e.getMessage());
    }
    try {
      ThunkClosureSizeOps.thunkSizeWords(liveThunk("b3-untrusted"));
      check("b3-neg-size-gate", false, "admitted");
    } catch (IllegalStateException e) {
      check("b3-neg-size-gate",
          e.getMessage() != null && e.getMessage().contains("closureSize#"), e.getMessage());
    }
    // unpackClosure#: every malformed carrier refuses with a named fault and
    // preserves both banks.
    {
      Fiber f = fiber();
      Info fun = funInfo("b3.neg", 0, 0, 1);
      expectFault("b3-neg-unpack-pap", f, new Pap.C0(fun, 1), "unpackClosure#");
      expectFault("b3-neg-unpack-noncon", f, "not-a-constructor", "unpackClosure#");
      Info legacy = Info.constructor("b3.legacy", 1, new byte[] {Abi.REP_INT});
      expectFault("b3-neg-unpack-legacy", f,
          Con.make(legacy, new long[] {1L}, new Object[0]), "legacy");
      Info empty = Info.constructor("b3.empty", 1, new byte[0], new String[0]);
      expectFault("b3-neg-unpack-empty", f,
          Con.make(empty, new long[0], new Object[0]), "empty");
      Info badTag = Info.constructor("b3.badtag", 0,
          new byte[] {Abi.REP_INT}, new String[] {"int"});
      expectFault("b3-neg-unpack-badtag", f,
          Con.make(badTag, new long[] {1L}, new Object[0]), "non-positive tag");
      Info heapless = Info.constructor("b3.heapless", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"});
      expectFault("b3-neg-unpack-noheap", f,
          Con.make(heapless, new long[] {1L}, new Object[0]), "heap metadata");
      // A heap record disagreeing with the admitted shape refuses loudly.
      // The image is built for the true shape; the attached record lies
      // about the non-pointer count (single attach: re-attaching is refused).
      Info drift = Info.constructor("b3.drift", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"});
      int driftType = Info.constrNativeType(0, 1);
      StackDecodeItbl.ImagePair driftImage;
      try {
        driftImage = StackDecodeItbl.imageForConstructor(drift, 0, 1, 0, driftType);
      } catch (StackClone.CloneFailedException e) {
        throw new AssertionError("drift image refused: " + e.getMessage());
      }
      drift.attachHeapInfo(new Info.HeapInfo(driftImage.structAddr, driftImage.keyAddr,
          driftType, 0, 0, 2, new int[] {0}));
      expectFault("b3-neg-unpack-disagree", f,
          Con.make(drift, new long[] {1L}, new Object[0]), "disagrees");
      // Descriptor/carrier shape mismatch and reference carriers refuse.
      // Con.make dispatches on the actual lane counts, so a one-word
      // carrier over a two-field descriptor reaches the mismatch arm.
      Info w2 = Info.constructor("b3.w2n", 2,
          new byte[] {Abi.REP_INT, Abi.REP_INT}, new String[] {"int", "int"});
      linkExact(w2);
      expectFault("b3-neg-unpack-mismatch", f,
          Con.make(w2, new long[] {1L}, new Object[0]), "mismatch");
      expectFault("b3-neg-unpack-refshape", f,
          Con.make(Info.constructor("b3.r1n", 1,
              new byte[] {Abi.REP_REF}, new String[] {"lifted"}),
              new long[0], new Object[] {new Object()}),
          "pointer");
      // An untrusted thunk refuses at the gate with the exact primop needle.
      Fiber tf = fiber();
      tf.w[0] = 0x5A5AL;
      int st = UnpackClosureOps.unpack(tf, liveThunk("b3-ungated"));
      check("b3-neg-unpack-thunk-gate",
          st == Abi.FAULT && tf.faultMessage() != null
              && tf.faultMessage().contains("unpackClosure#") && tf.w[0] == 0x5A5AL,
          "status=" + st + " fault=" + tf.faultMessage());
    }
    // whereFrom# refuses unsupported carriers with named faults, never throws.
    {
      Fiber f = fiber();
      int st = WhereFromOps.whereFrom(f, "not-a-closure", null);
      check("b3-neg-wherefrom-noncon",
          st == Abi.FAULT && f.faultMessage() != null
              && f.faultMessage().contains("REFUSED"),
          "status=" + st);
      Info heapless = Info.constructor("b3.wfheapless", 1,
          new byte[] {Abi.REP_INT}, new String[] {"int"});
      int st2 = WhereFromOps.whereFrom(f, Con.make(heapless, new long[] {1L}, new Object[0]),
          null);
      check("b3-neg-wherefrom-noheap",
          st2 == Abi.FAULT && f.faultMessage() != null
              && f.faultMessage().contains("heap info"),
          "status=" + st2);
    }
  }
}
