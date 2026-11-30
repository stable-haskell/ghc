// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.SpeculationProfiler;
import ghcjvm.rts.SpeculativeEvalBootstrap;
import ghcjvm.rts.SpeculativeEvalBootstrap.ProbeBox;
import ghcjvm.rts.Thunk;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentLinkedQueue;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicIntegerArray;

/**
 * Wave 41 iso-w41-07 qualification (PRD section 7): JIT-adaptive
 * {@code invokedynamic} + {@code MutableCallSite} fault-reverting
 * optimistic {@code let} evaluation v2.
 *
 * <p>Mandatory INV-QUAL-007 triad, one leg per section:
 * <ol>
 *   <li><b>Regression leg:</b> {@code const 42 (1 `div` 0) == 42} and
 *   {@code let x = error "boom" in 42 == 42} — a faulting fast path
 *   allocates the unevaluated {@code Thunk} fallback, never forces it,
 *   and reverts the site cleanly (guards C-10/C-12).</li>
 *   <li><b>Positive (+) leg:</b> strictly consumed bindings pass the
 *   {@code N = 16} warmup probe, flip to {@code $specFast} through a
 *   batched {@code MutableCallSite.syncAll}, eliminate thunk allocation
 *   in steady state, and stay semantically exact.</li>
 *   <li><b>Negative (-) leg:</b> unused bindings (0% consumption),
 *   throwing/div-by-zero bindings, outer-thunk encounters during
 *   {@code specFast} (C-11), and concurrent multi-thread warmup/revert
 *   races all fail closed to {@code $specLazy} with zero crashes, zero
 *   forced bottoms, and zero lost updates.</li>
 * </ol>
 *
 * <p>See Note [SpeculativeEvalBootstrap v2 Fault-Reverting Optimistic Eval].
 * <p>See Note [OptimisticEval v2 Dynamic-Remainder Analysis].
 */
public final class Wave41OptimisticEvalV2Check {
  private Wave41OptimisticEvalV2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    SpeculativeEvalBootstrap.v2Reset();
    w41BottomForced = 0;
    // WO-W41-07-GATE: mode-agnostic. Gate-off (the default) fails closed
    // like Wave 32E (no v2 site links, general signatures refused) and
    // still pins the analysis + half-pair contracts. Gate-on runs the full
    // v2 + / - / regression triad below.
    if (!SpeculativeEvalBootstrap.optimisticEvalV2Enabled()) {
      gateOffFailClosed();
      positiveAnalysis();
      negativeHalfPairFailClosed();
      negativeAnalysis();
      return FAILURES.size();
    }
    regressionDivZero();
    regressionErrorBoom();
    regressionFuelBounce();
    positiveWarmupToFast();
    positiveGeneralSignature();
    positiveAnalysis();
    negativeZeroConsumption();
    negativeAbortStormLifecycle();
    negativeOuterThunk();
    negativeHalfPairFailClosed();
    negativeConcurrency();
    negativeBatching();
    negativeAnalysis();
    return FAILURES.size();
  }

  /**
   * Regression: gate-off fails closed. A v2 host pair never links without
   * {@code -Dghcjvm.codegen.optimisticEvalV2=true}: the ()Object site falls
   * through to the Wave 32E path (unknown slot), the general capture
   * signature is refused, and no v2 site registers.
   */
  private static void gateOffFailClosed() {
    try {
      v2Site(101, MT_VOID_OBJECT);
      check("w41-07: gate-off refuses the v2 pair", false, "linked without the flag");
    } catch (BootstrapMethodError expected) {
      String msg = String.valueOf(expected.getMessage());
      check("w41-07: gate-off refuses the v2 pair",
          msg.contains("unknown speculation slot"), msg);
    } catch (Throwable t) {
      check("w41-07: gate-off refuses the v2 pair", false, "wrong fault: " + t);
    }
    try {
      v2Site(107, MethodType.methodType(Object.class, String.class, long.class));
      check("w41-07: gate-off refuses general capture signatures", false,
          "linked without the flag");
    } catch (BootstrapMethodError expected) {
      String msg = String.valueOf(expected.getMessage());
      check("w41-07: gate-off refuses general capture signatures",
          msg.contains("()Object"), msg);
    } catch (Throwable t) {
      check("w41-07: gate-off refuses general capture signatures", false,
          "wrong fault: " + t);
    }
    try {
      SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 101);
      check("w41-07: gate-off registers no v2 site", false, "site exists without the flag");
    } catch (IllegalStateException expected) {
      check("w41-07: gate-off registers no v2 site", true, "");
    } catch (Throwable t) {
      check("w41-07: gate-off registers no v2 site", false, "wrong fault: " + t);
    }
    check("w41-07: gate-off default is off",
        !SpeculativeEvalBootstrap.optimisticEvalV2Enabled(), "gate on without the flag");
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-optimistic-eval-v2-checks ok (gate="
        + (SpeculativeEvalBootstrap.optimisticEvalV2Enabled() ? "on" : "off") + ")");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // -------------------------------------------------- bottom machinery

  private static int w41BottomForced = 0;

  private static final class BottomCode extends Code {
    final Info self = Info.thunk(this, 0, "w41Bottom");

    @Override
    public int run(int label, Fiber f) {
      w41BottomForced++;
      throw new AssertionError("w41: bottom thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk bottomThunk() {
    return new Thunk(new BottomCode().self, new long[0], new Object[0]);
  }

  // -------------------------------------------------- v2 host helpers
  //
  // Each leg owns one site id; the compiler-emitted pair the bootstrap
  // resolves through the test-class lookup.

  private static final AtomicInteger W41_FAST_101 = new AtomicInteger();
  private static final AtomicInteger W41_LAZY_101 = new AtomicInteger();

  /** Regression: guarded-div bottom (1 `div` 0 under a dropped binding). */
  public static Object b101$specFast() {
    throw new ArithmeticException("/ by zero");
  }

  /** Regression: allocate-only fallback for site 101 (never entered). */
  public static Object b101$specLazy() {
    W41_LAZY_101.incrementAndGet();
    return bottomThunk();
  }

  private static final AtomicInteger W41_LAZY_102 = new AtomicInteger();

  /** Regression: pure-bottom fast fault (error "boom"). */
  public static Object b102$specFast() {
    throw new RuntimeException("boom");
  }

  /** Regression: allocate-only fallback for site 102 (never entered). */
  public static Object b102$specLazy() {
    W41_LAZY_102.incrementAndGet();
    return bottomThunk();
  }

  private static final AtomicInteger W41_LAZY_103 = new AtomicInteger();

  /** Regression: fuel-bounce fault (bounded eager budget exhausted). */
  public static Object b103$specFast() {
    throw new SpeculationProfiler.SpeculativeAbort("w41-bounce");
  }

  /** Regression: allocate-only fallback for site 103 (never entered). */
  public static Object b103$specLazy() {
    W41_LAZY_103.incrementAndGet();
    return bottomThunk();
  }

  private static final AtomicInteger W41_FAST_104 = new AtomicInteger();
  private static final AtomicInteger W41_LAZY_104 = new AtomicInteger();

  /** Positive: dynamically total site (divisor non-zero at runtime). */
  public static Object b104$specFast() {
    W41_FAST_104.incrementAndGet();
    return Con.ofWord1(1, 7L);
  }

  /** Positive: lazy twin of site 104 (same value, counted). */
  public static Object b104$specLazy() {
    W41_LAZY_104.incrementAndGet();
    return Con.ofWord1(1, 7L);
  }

  private static final AtomicInteger W41_FAST_105 = new AtomicInteger();
  private static final AtomicInteger W41_LAZY_105 = new AtomicInteger();

  /** Negative: unused-binding fast twin (must never run post-decision). */
  public static Object b105$specFast() {
    W41_FAST_105.incrementAndGet();
    return Con.ofWord1(1, 1L);
  }

  /** Negative: unused-binding lazy twin. */
  public static Object b105$specLazy() {
    W41_LAZY_105.incrementAndGet();
    return Con.ofWord1(1, 1L);
  }

  private static final AtomicInteger W41_FAST_106 = new AtomicInteger();
  private static final AtomicInteger W41_LAZY_106 = new AtomicInteger();

  /** Negative: abort-storm fast twin (always faults). */
  public static Object b106$specFast() {
    W41_FAST_106.incrementAndGet();
    throw new ArithmeticException("always faults");
  }

  /** Negative: abort-storm allocate-only fallback (never entered). */
  public static Object b106$specLazy() {
    W41_LAZY_106.incrementAndGet();
    return bottomThunk();
  }

  private static final AtomicInteger W41_LAZY_109 = new AtomicInteger();

  /** Negative: outer-thunk fast twin (echoes a clean capture). */
  public static Object b109$specFast(Object x) {
    return x;
  }

  /** Negative: outer-thunk allocate-only fallback (never entered). */
  public static Object b109$specLazy(Object x) {
    W41_LAZY_109.incrementAndGet();
    return bottomThunk();
  }

  /** Negative: half-present pair (fast without lazy) fails closed. */
  public static Object b108$specFast() {
    return Con.ofWord1(1, 3L);
  }

  /** Positive: general capture signature fast twin. */
  public static Object b107$specFast(String s, long w) {
    return Con.ofWord1(1, w);
  }

  /** Positive: general capture signature lazy twin. */
  public static Object b107$specLazy(String s, long w) {
    return Con.ofWord1(1, w);
  }

  private static final AtomicInteger W41_RACE = new AtomicInteger();

  /** Negative: racy fast twin (every third attempt faults). */
  public static Object b110$specFast() {
    int n = W41_RACE.incrementAndGet();
    if (n % 3 == 0) {
      throw new ArithmeticException("racy fault");
    }
    return Con.ofWord1(1, 1L);
  }

  /** Negative: racy lazy twin (exact fallback value). */
  public static Object b110$specLazy() {
    return Con.ofWord1(1, 2L);
  }

  // -------------------------------------------------- regression leg
  //
  // const 42 (1 `div` 0) == 42: the faulting fast path allocates the
  // unevaluated Thunk fallback and never forces it; the site reverts.

  private static CallSite v2Site(int siteId, MethodType type) throws Exception {
    return SpeculativeEvalBootstrap.bootstrap(
        MethodHandles.lookup(), "spec", type, siteId);
  }

  private static final MethodType MT_VOID_OBJECT = MethodType.methodType(Object.class);

  private static void regressionDivZero() {
    try {
      w41BottomForced = 0;
      W41_LAZY_101.set(0);
      CallSite cs = v2Site(101, MT_VOID_OBJECT);
      List<ProbeBox> boxes = new ArrayList<>();
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox box)) {
          check("w41-07: regression div-zero warmup allocates probes", false,
              "round " + i + ": " + r);
          return;
        }
        boxes.add(box);
      }
      check("w41-07: regression div-zero warmup allocates 16 probes", true, "");
      // const drops every probe: nothing is ever consumed or forced.
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 101);
      check("w41-07: regression const 42 (1 div 0) reverts to lazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 1
              && st.forced() == 0,
          String.valueOf(st));
      for (int i = 1; i < boxes.size(); i++) {
        if (boxes.get(0).payload() == boxes.get(i).payload()) {
          check("w41-07: regression div-zero fallbacks are distinct thunks", false,
              "aliased at " + i);
          return;
        }
        if (!(boxes.get(i).payload() instanceof Thunk)) {
          check("w41-07: regression div-zero fallback is an unevaluated Thunk", false,
              String.valueOf(boxes.get(i).payload()));
          return;
        }
      }
      check("w41-07: regression div-zero fallbacks are distinct unevaluated Thunks", true, "");
      for (int i = 0; i < 10; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof ProbeBox || !(r instanceof Thunk)) {
          check("w41-07: regression reverted site allocates lazy directly", false,
              String.valueOf(r));
          return;
        }
      }
      check("w41-07: regression reverted site allocates lazy directly", true, "");
      check("w41-07: regression div-zero never forces the fallback (bottom intact)",
          w41BottomForced == 0 && W41_LAZY_101.get() == 26,
          "forced=" + w41BottomForced + " lazy=" + W41_LAZY_101);
    } catch (Throwable t) {
      check("w41-07: regression div-zero", false, "leaked: " + t);
    }
  }

  private static void regressionErrorBoom() {
    try {
      w41BottomForced = 0;
      W41_LAZY_102.set(0);
      CallSite cs = v2Site(102, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox)) {
          check("w41-07: regression error-boom warmup allocates probes", false,
              "round " + i);
          return;
        }
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 102);
      check("w41-07: regression let x = error boom in 42 reverts to lazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 1
              && W41_LAZY_102.get() == 16,
          String.valueOf(st) + " lazy=" + W41_LAZY_102);
      check("w41-07: regression error-boom never forces the fallback",
          w41BottomForced == 0, "forced=" + w41BottomForced);
    } catch (Throwable t) {
      check("w41-07: regression error-boom", false, "leaked: " + t);
    }
  }

  private static void regressionFuelBounce() {
    try {
      w41BottomForced = 0;
      W41_LAZY_103.set(0);
      CallSite cs = v2Site(103, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox box) || !(box.payload() instanceof Thunk)) {
          check("w41-07: regression fuel-bounce allocates lazy probes", false,
              "round " + i);
          return;
        }
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 103);
      check("w41-07: regression divergent let (fuel bounce) reverts to lazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 1
              && st.aborts() == 0,
          String.valueOf(st));
      check("w41-07: regression fuel-bounce never forces the fallback",
          w41BottomForced == 0 && W41_LAZY_103.get() == 16,
          "forced=" + w41BottomForced + " lazy=" + W41_LAZY_103);
    } catch (Throwable t) {
      check("w41-07: regression fuel-bounce", false, "leaked: " + t);
    }
  }

  // -------------------------------------------------- JSTG scaffolding
  // (mirrors the Wave 32E check so shapes stay comparable).

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new java.util.LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Constructor boxCtor() {
    return new Constructor(conIdent("u", "W41", "Box"), null, 1, 1, INT, null);
  }

  private static OptimisticEval.Ctx tierCtx(
      String self, Set<String> available, Set<String> evaluated,
      Map<String, Boolean> refOf, Map<String, Constructor> ctors) {
    return new OptimisticEval.Ctx(self, available, evaluated, refOf,
        k -> null, ctors, k -> null, Set.of(), self + "-site");
  }

  // -------------------------------------------------- positive (+) leg
  //
  // Strictly consumed bindings pass N = 16 warmup sampling, flip to
  // $specFast through a batched syncAll, and stop allocating thunks.

  private static long conWord(Object c) {
    if (!(c instanceof Con con)) {
      throw new AssertionError("expected Con, got " + c);
    }
    return con.word(0);
  }

  private static void positiveWarmupToFast() {
    try {
      W41_FAST_104.set(0);
      W41_LAZY_104.set(0);
      CallSite cs = v2Site(104, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox box)) {
          check("w41-07: positive warmup allocates probes", false, "round " + i);
          return;
        }
        // The binding is strictly consumed downstream: sample it.
        Object payload = SpeculativeEvalBootstrap.consumeProbe(box);
        if (conWord(payload) != 7L) {
          check("w41-07: positive warmup probes carry exact values", false,
              "round " + i);
          return;
        }
      }
      check("w41-07: positive warmup probes carry exact values", true, "");
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 104);
      check("w41-07: positive 16/16 consumed flips to $specFast",
          st.state() == SpeculativeEvalBootstrap.ST_FAST
              && st.targetChanges() == 1
              && st.allocated() == 16
              && st.forced() == 16
              && st.aborts() == 0,
          String.valueOf(st));
      for (int i = 0; i < 200; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof ProbeBox || conWord(r) != 7L) {
          check("w41-07: positive steady-state fast values stay exact", false,
              "round " + i + ": " + r);
          return;
        }
      }
      check("w41-07: positive steady-state fast values stay exact", true, "");
      SpeculativeEvalBootstrap.V2Stats after =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 104);
      check("w41-07: positive committed site eliminates thunk allocation",
          W41_FAST_104.get() == 200 && W41_LAZY_104.get() == 16
              && after.evals() == 200 && after.targetChanges() == 1,
          "fast=" + W41_FAST_104 + " lazy=" + W41_LAZY_104 + " " + after);
    } catch (Throwable t) {
      check("w41-07: positive warmup-to-fast", false, "leaked: " + t);
    }
  }

  private static void positiveGeneralSignature() {
    try {
      MethodType general = MethodType.methodType(Object.class, String.class, long.class);
      CallSite cs = v2Site(107, general);
      Object r = cs.getTarget().invoke("k", 3L);
      if (!(r instanceof ProbeBox box)) {
        check("w41-07: positive general capture signature links", false,
            String.valueOf(r));
        return;
      }
      check("w41-07: positive general capture signature links", true, "");
      Object payload = SpeculativeEvalBootstrap.consumeProbe(box);
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 107);
      check("w41-07: positive general signature samples one probe",
          conWord(payload) == 3L && st.allocated() == 1 && st.forced() == 1
              && st.state() == SpeculativeEvalBootstrap.ST_WARMUP,
          String.valueOf(st));
    } catch (Throwable t) {
      check("w41-07: positive general signature", false, "leaked: " + t);
    }
  }

  private static void positiveAnalysis() {
    try {
      Map<String, Constructor> ctors = Map.of(boxCtor().id().key(), boxCtor());
      OptimisticEval.Ctx empty = tierCtx("self", Set.of(), Set.of(), Map.of(), ctors);
      check("w41-07: positive v2 constants mirror the runtime",
          OptimisticEval.V2_WARMUP_SAMPLES
                  == SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES
              && OptimisticEval.V2_EAGER_BUDGET == SpeculativeEvalBootstrap.EAGER_BUDGET
              && OptimisticEval.V2_ABORT_FLIP_NUM == SpeculativeEvalBootstrap.ABORT_FLIP_NUM
              && OptimisticEval.V2_ABORT_FLIP_DEN == SpeculativeEvalBootstrap.ABORT_FLIP_DEN
              && OptimisticEval.V2_NODE_BUDGET == SpeculativeEvalBootstrap.EAGER_BUDGET,
          "budgets drifted");
      // Guarded division: statically doubted, dynamically total.
      Expr divZero = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))),
          List.of(Rep.INT), null);
      OptimisticEval.V2Result divVerdict = OptimisticEval.classifyV2(divZero, empty);
      check("w41-07: positive v2 admits guarded div (dynamic remainder)",
          divVerdict.admit() && divVerdict.reason().startsWith("v2:"),
          String.valueOf(divVerdict));
      // Pure bottom: reverts to the lazy Thunk at runtime.
      Ident payload = lid("e");
      Expr raise = new OpE(primop("raise#"),
          List.of(new VarArg(payload)), List.of(Rep.LIFTED), null);
      OptimisticEval.Ctx raiseCtx = tierCtx("self", Set.of(payload.key()), Set.of(),
          Map.of(payload.key(), true), ctors);
      check("w41-07: positive v2 admits raise# over available payload",
          OptimisticEval.classifyV2(raise, raiseCtx).admit(), "rejected pure bottom");
      // Unproven-divisor division: admitted (reverts on zero at runtime).
      Ident divisor = lid("d");
      Expr dynDiv = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("10")), new VarArg(divisor)), List.of(Rep.INT), null);
      OptimisticEval.Ctx dynCtx = tierCtx("self", Set.of(divisor.key()), Set.of(),
          Map.of(divisor.key(), false), ctors);
      check("w41-07: positive v2 admits div by unproven divisor",
          OptimisticEval.classifyV2(dynDiv, dynCtx).admit(), "rejected dynamic div");
      // Case on not-yet-proven input with total alternatives.
      Ident scrut = lid("u");
      Expr onUnproven = new CaseE(new App(scrut, List.of()),
          localBinder(lid("w41b"), LIFTED), new AltType("alg", 0, null, null),
          List.of(
              new Alt("data", conIdent("u", "W41", "Box"), null,
                  List.of(localBinder(lid("w41f"), INT)), new LitE(intLit("5"))),
              new Alt("default", null, null, List.of(), new LitE(intLit("6")))));
      OptimisticEval.Ctx caseCtx = tierCtx("self", Set.of(scrut.key()), Set.of(),
          Map.of(scrut.key(), true), ctors);
      check("w41-07: positive v2 admits case on unproven input",
          OptimisticEval.classifyV2(onUnproven, caseCtx).admit(), "rejected dynamic case");
      check("w41-07: positive v2 denylist names effect primops",
          OptimisticEval.isV2BannedPrimop("readMVar#")
              && OptimisticEval.isV2BannedPrimop("writeMutVar#")
              && OptimisticEval.isV2BannedPrimop("raiseIO#")
              && !OptimisticEval.isV2BannedPrimop("+#")
              && !OptimisticEval.isV2BannedPrimop(null),
          "denylist gap");
    } catch (Throwable t) {
      check("w41-07: positive analysis", false, String.valueOf(t));
    }
  }

  // -------------------------------------------------- negative (-) leg
  //
  // Unused, throwing, outer-thunk, half-linked, and racing sites all fail
  // closed to $specLazy: zero crashes, zero forced bottoms, zero lost
  // updates, and batched (never per-site) syncAll transitions.

  private static void negativeZeroConsumption() {
    try {
      W41_FAST_105.set(0);
      W41_LAZY_105.set(0);
      CallSite cs = v2Site(105, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox)) {
          check("w41-07: negative zero-consumption warmup allocates probes", false,
              "round " + i);
          return;
        }
        // Dropped: 0% consumption.
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 105);
      check("w41-07: negative 0%-consumed site flips to $specLazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 1
              && st.forced() == 0
              && W41_FAST_105.get() == 0,
          String.valueOf(st) + " fast=" + W41_FAST_105);
      for (int i = 0; i < 50; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof ProbeBox || conWord(r) != 1L) {
          check("w41-07: negative lazy site stays lazy (zero wasted work)", false,
              "round " + i);
          return;
        }
      }
      check("w41-07: negative lazy site stays lazy (zero wasted work)",
          W41_FAST_105.get() == 0 && W41_LAZY_105.get() == 66,
          "fast=" + W41_FAST_105 + " lazy=" + W41_LAZY_105);
    } catch (Throwable t) {
      check("w41-07: negative zero-consumption", false, "leaked: " + t);
    }
  }

  private static void negativeAbortStormLifecycle() {
    try {
      w41BottomForced = 0;
      W41_FAST_106.set(0);
      W41_LAZY_106.set(0);
      CallSite cs = v2Site(106, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof ProbeBox box)) {
          check("w41-07: negative abort-storm warmup allocates probes", false,
              "round " + i);
          return;
        }
        SpeculativeEvalBootstrap.consumeProbe(box);
      }
      SpeculativeEvalBootstrap.V2Stats decided =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 106);
      if (decided.state() != SpeculativeEvalBootstrap.ST_FAST) {
        check("w41-07: negative abort-storm commits fast while consumed", false,
            String.valueOf(decided));
        return;
      }
      for (int i = 0; i < 5; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof ProbeBox || !(r instanceof Thunk)) {
          check("w41-07: negative eager fault reverts allocate-only", false,
              "round " + i + ": " + r);
          return;
        }
      }
      check("w41-07: negative eager fault reverts allocate-only", true, "");
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 106);
      check("w41-07: negative abort storm flips permanently lazy (2% ceiling)",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 2
              && st.aborts() == 1
              && w41BottomForced == 0,
          String.valueOf(st) + " forced=" + w41BottomForced);
      for (int i = 0; i < 20; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof Thunk)) {
          check("w41-07: negative flipped site wastes zero speculation", false,
              "round " + i);
          return;
        }
      }
      check("w41-07: negative flipped site wastes zero speculation",
          W41_FAST_106.get() == 1 && W41_LAZY_106.get() == 41 && w41BottomForced == 0,
          "fast=" + W41_FAST_106 + " lazy=" + W41_LAZY_106
              + " forced=" + w41BottomForced);
    } catch (Throwable t) {
      check("w41-07: negative abort-storm", false, "leaked: " + t);
    }
  }

  private static void negativeOuterThunk() {
    try {
      w41BottomForced = 0;
      W41_LAZY_109.set(0);
      MethodType oneArg = MethodType.methodType(Object.class, Object.class);
      CallSite cs = v2Site(109, oneArg);
      Con clean = Con.ofWord1(1, 5L);
      check("w41-07: negative peek passes settled values through",
          SpeculativeEvalBootstrap.peekOrAbort(clean) == clean
              && "v".equals(SpeculativeEvalBootstrap.peekOrAbort("v")),
          "peek altered a clean capture");
      Thunk outer = bottomThunk();
      boolean aborted = false;
      try {
        SpeculativeEvalBootstrap.peekOrAbort(outer);
      } catch (SpeculationProfiler.SpeculativeAbort e) {
        aborted = true;
      }
      check("w41-07: negative outer-thunk encounter aborts unforced (C-11)",
          aborted && w41BottomForced == 0, "aborted=" + aborted);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke((Object) "v");
        if (!(r instanceof ProbeBox box)) {
          check("w41-07: negative outer-thunk warmup allocates probes", false,
              "round " + i);
          return;
        }
        SpeculativeEvalBootstrap.consumeProbe(box);
      }
      SpeculativeEvalBootstrap.V2Stats decided =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 109);
      if (decided.state() != SpeculativeEvalBootstrap.ST_FAST) {
        check("w41-07: negative outer-thunk site commits fast on clean input", false,
            String.valueOf(decided));
        return;
      }
      Object r = cs.getTarget().invoke((Object) outer);
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 109);
      check("w41-07: negative outer thunk reverts allocate-only, never claimed",
          r instanceof Thunk && r != outer
              && w41BottomForced == 0
              && st.outerThunkAborts() == 1
              && st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 2,
          "r=" + r + " " + st + " forced=" + w41BottomForced);
    } catch (Throwable t) {
      check("w41-07: negative outer-thunk", false, "leaked: " + t);
    }
  }

  private static void negativeHalfPairFailClosed() {
    try {
      v2Site(108, MT_VOID_OBJECT);
      check("w41-07: negative half-present pair fails closed", false, "linked");
    } catch (BootstrapMethodError expected) {
      check("w41-07: negative half-present pair fails closed", true, "");
    } catch (Throwable t) {
      check("w41-07: negative half-present pair fails closed", false, "leaked: " + t);
    }
  }

  private static void negativeConcurrency() {
    try {
      W41_RACE.set(0);
      CallSite cs = v2Site(110, MT_VOID_OBJECT);
      int threads = 8;
      int rounds = 250;
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(threads);
      ConcurrentLinkedQueue<String> failures = new ConcurrentLinkedQueue<>();
      AtomicInteger consumed = new AtomicInteger();
      for (int t = 0; t < threads; t++) {
        Thread worker = new Thread(() -> {
          try {
            start.await();
            int mine = 0;
            for (int i = 0; i < rounds; i++) {
              Object r;
              try {
                r = cs.getTarget().invoke();
              } catch (Throwable th) {
                failures.add("leaked: " + th);
                return;
              }
              if (r instanceof ProbeBox box) {
                SpeculativeEvalBootstrap.consumeProbe(box);
                mine++;
                if (!(box.payload() instanceof Con)) {
                  failures.add("non-Con payload: " + box.payload());
                  return;
                }
              } else if (r instanceof Con) {
                long w = ((Con) r).word(0);
                if (w != 1L && w != 2L) {
                  failures.add("bad value: " + w);
                  return;
                }
              } else {
                failures.add("bad result: " + r);
                return;
              }
            }
            consumed.addAndGet(mine);
          } catch (Throwable th) {
            failures.add("worker: " + th);
          } finally {
            done.countDown();
          }
        });
        worker.setDaemon(true);
        worker.start();
      }
      start.countDown();
      done.await();
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalV2Check.class, 110);
      check("w41-07: negative race: zero crashes, exact values",
          failures.isEmpty(), String.valueOf(failures));
      check("w41-07: negative race: single decision, at most two flips, no lost updates",
          st.allocated() >= 16
              && st.targetChanges() >= 1
              && st.targetChanges() <= 2
              && st.forced() == consumed.get()
              && st.forced() <= st.allocated(),
          String.valueOf(st) + " consumed=" + consumed);
    } catch (Throwable t) {
      check("w41-07: negative concurrency", false, "leaked: " + t);
    }
  }

  private static final AtomicIntegerArray W41_BATCH_FAST = new AtomicIntegerArray(10);
  private static final AtomicIntegerArray W41_BATCH_LAZY = new AtomicIntegerArray(10);

  public static Object b200$specFast() {
    W41_BATCH_FAST.incrementAndGet(0);
    return Con.ofWord1(1, 200L);
  }

  public static Object b200$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(0);
    return Con.ofWord1(1, 200L);
  }

  public static Object b201$specFast() {
    W41_BATCH_FAST.incrementAndGet(1);
    return Con.ofWord1(1, 201L);
  }

  public static Object b201$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(1);
    return Con.ofWord1(1, 201L);
  }

  public static Object b202$specFast() {
    W41_BATCH_FAST.incrementAndGet(2);
    return Con.ofWord1(1, 202L);
  }

  public static Object b202$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(2);
    return Con.ofWord1(1, 202L);
  }

  public static Object b203$specFast() {
    W41_BATCH_FAST.incrementAndGet(3);
    return Con.ofWord1(1, 203L);
  }

  public static Object b203$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(3);
    return Con.ofWord1(1, 203L);
  }

  public static Object b204$specFast() {
    W41_BATCH_FAST.incrementAndGet(4);
    return Con.ofWord1(1, 204L);
  }

  public static Object b204$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(4);
    return Con.ofWord1(1, 204L);
  }

  public static Object b205$specFast() {
    W41_BATCH_FAST.incrementAndGet(5);
    return Con.ofWord1(1, 205L);
  }

  public static Object b205$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(5);
    return Con.ofWord1(1, 205L);
  }

  public static Object b206$specFast() {
    W41_BATCH_FAST.incrementAndGet(6);
    return Con.ofWord1(1, 206L);
  }

  public static Object b206$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(6);
    return Con.ofWord1(1, 206L);
  }

  public static Object b207$specFast() {
    W41_BATCH_FAST.incrementAndGet(7);
    return Con.ofWord1(1, 207L);
  }

  public static Object b207$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(7);
    return Con.ofWord1(1, 207L);
  }

  public static Object b208$specFast() {
    W41_BATCH_FAST.incrementAndGet(8);
    return Con.ofWord1(1, 208L);
  }

  public static Object b208$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(8);
    return Con.ofWord1(1, 208L);
  }

  public static Object b209$specFast() {
    W41_BATCH_FAST.incrementAndGet(9);
    return Con.ofWord1(1, 209L);
  }

  public static Object b209$specLazy() {
    W41_BATCH_LAZY.incrementAndGet(9);
    return Con.ofWord1(1, 209L);
  }

  private static void negativeBatching() {
    try {
      SpeculativeEvalBootstrap.flushSyncBatch();
      int batchesBefore = SpeculativeEvalBootstrap.syncBatches();
      List<CallSite> sites = new ArrayList<>();
      for (int s = 0; s < 10; s++) {
        sites.add(v2Site(200 + s, MT_VOID_OBJECT));
      }
      for (int s = 0; s < 10; s++) {
        CallSite cs = sites.get(s);
        for (int i = 0; i < 16; i++) {
          Object r = cs.getTarget().invoke();
          if (!(r instanceof ProbeBox box)) {
            check("w41-07: negative batching warmup allocates probes", false,
                "site " + s + " round " + i);
            return;
          }
          if (s % 2 == 0) {
            long w = conWord(SpeculativeEvalBootstrap.consumeProbe(box));
            if (w != 200L + s) {
              check("w41-07: negative batching probes carry exact values", false,
                  "site " + s);
              return;
            }
          }
        }
      }
      boolean statesOk = true;
      StringBuilder detail = new StringBuilder();
      for (int s = 0; s < 10; s++) {
        SpeculativeEvalBootstrap.V2Stats st = SpeculativeEvalBootstrap.v2Stats(
            Wave41OptimisticEvalV2Check.class, 200 + s);
        int want = s % 2 == 0
            ? SpeculativeEvalBootstrap.ST_FAST
            : SpeculativeEvalBootstrap.ST_LAZY;
        if (st.state() != want || st.targetChanges() != 1) {
          statesOk = false;
          detail.append(s).append("=").append(st).append("; ");
        }
      }
      check("w41-07: negative batching decides every site exactly once", statesOk,
          detail.toString());
      int drained = SpeculativeEvalBootstrap.flushSyncBatch();
      int batches = SpeculativeEvalBootstrap.syncBatches() - batchesBefore;
      check("w41-07: negative batching uses one syncAll for ten flips (M-05)",
          drained == 10 && batches == 1,
          "drained=" + drained + " batches=" + batches);
      boolean routesOk = true;
      for (int s = 0; s < 10; s++) {
        for (int i = 0; i < 20; i++) {
          Object r = sites.get(s).getTarget().invoke();
          if (r instanceof ProbeBox || conWord(r) != 200L + s) {
            routesOk = false;
          }
        }
      }
      check("w41-07: negative batching routes every post-flip call exactly", routesOk
          && W41_BATCH_FAST.get(0) == 20 && W41_BATCH_FAST.get(1) == 0
          && W41_BATCH_LAZY.get(0) == 16 && W41_BATCH_LAZY.get(1) == 36,
          "fast0=" + W41_BATCH_FAST.get(0) + " fast1=" + W41_BATCH_FAST.get(1)
              + " lazy0=" + W41_BATCH_LAZY.get(0) + " lazy1=" + W41_BATCH_LAZY.get(1));
    } catch (Throwable t) {
      check("w41-07: negative batching", false, "leaked: " + t);
    }
  }

  private static void negativeAnalysis() {
    try {
      Map<String, Constructor> ctors = Map.of(boxCtor().id().key(), boxCtor());
      OptimisticEval.Ctx empty = tierCtx("self", Set.of(), Set.of(), Map.of(), ctors);
      // Saturated calls are doubted: effect/doubt stays lazy.
      Expr call = new App(gid("u", "W41", "f"), List.of(new LitArg(intLit("1"))));
      OptimisticEval.V2Result callVerdict = OptimisticEval.classifyV2(call, empty);
      check("w41-07: negative v2 rejects saturated calls",
          !callVerdict.admit() && callVerdict.reason().startsWith("v2:"),
          String.valueOf(callVerdict));
      // Ticks are observable effects.
      Expr tick = new TickE("tick",
          new ConE(conIdent("u", "W41", "Box"), List.of(new LitArg(intLit("1"))), List.of(INT)));
      check("w41-07: negative v2 rejects ticks",
          !OptimisticEval.classifyV2(tick, empty).admit(), "admitted a tick");
      // Self-reference is recursion, never speculative.
      Ident selfId = lid("v2self");
      Expr self = new App(selfId, List.of());
      OptimisticEval.Ctx selfCtx =
          tierCtx(selfId.key(), Set.of(), Set.of(), Map.of(), ctors);
      OptimisticEval.V2Result selfVerdict = OptimisticEval.classifyV2(self, selfCtx);
      check("w41-07: negative v2 rejects self-reference",
          !selfVerdict.admit() && selfVerdict.reason().equals("v2:self-reference"),
          String.valueOf(selfVerdict));
      // Effect primops stay lazy even when Tier-3 would otherwise admit.
      Ident cell = lid("c");
      Expr mvar = new OpE(primop("readMVar#"),
          List.of(new VarArg(cell)), List.of(Rep.LIFTED), null);
      OptimisticEval.Ctx cellCtx = tierCtx("self", Set.of(cell.key()), Set.of(),
          Map.of(cell.key(), true), ctors);
      OptimisticEval.V2Result mvarVerdict = OptimisticEval.classifyV2(mvar, cellCtx);
      check("w41-07: negative v2 rejects effect primops",
          !mvarVerdict.admit() && mvarVerdict.reason().startsWith("v2:effectful-primop"),
          String.valueOf(mvarVerdict));
      // Statically total trees stay on the Tier-1 path (v2 is the remainder).
      Expr total = new ConE(conIdent("u", "W41", "Box"),
          List.of(new LitArg(intLit("1"))), List.of(INT));
      OptimisticEval.V2Result totalVerdict = OptimisticEval.classifyV2(total, empty);
      check("w41-07: negative v2 defers statically total trees to Tier-1",
          !totalVerdict.admit() && totalVerdict.reason().equals("v2:static-total"),
          String.valueOf(totalVerdict));
      // Past V2 fuel (16): stays lazy.
      Expr deep = new LitE(intLit("0"));
      for (int i = 0; i < 40; i++) {
        Ident b = lid("db" + i);
        deep = new LetE(false, false,
            List.of(new Bind(localBinder(b, LIFTED),
                new ghcjvm.compiler.Jstg.ConRhs("none", conIdent("u", "W41", "Box"),
                    List.of(new LitArg(intLit("1"))), List.of()))),
            deep);
      }
      check("w41-07: negative v2 rejects trees past 16 fuel steps",
          !OptimisticEval.classifyV2(deep, empty).admit(), "admitted fuel-buster");
      // Master switch off: v2 stays off.
      String prop = "ghcjvm.optimisticEval";
      String prev = System.getProperty(prop);
      System.setProperty(prop, "false");
      try {
        OptimisticEval.V2Result off =
            OptimisticEval.classifyV2(total, empty);
        check("w41-07: negative v2 honors the master switch",
            !off.admit() && off.reason().equals("v2:disabled"), String.valueOf(off));
      } finally {
        if (prev == null) {
          System.clearProperty(prop);
        } else {
          System.setProperty(prop, prev);
        }
      }
    } catch (Throwable t) {
      check("w41-07: negative analysis", false, String.valueOf(t));
    }
  }
}
