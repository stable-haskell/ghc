// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 41 {@code iso-w41-07} gate check (WO-W41-07-GATE): the
 * {@code -Dghcjvm.codegen.optimisticEvalV2=true} kill switch routing hot
 * {@code eval} callsites through the {@code SpeculativeEvalBootstrap} v2
 * fast path.
 *
 * <p>See Note [SpeculativeEvalBootstrap v2 Fault-Reverting Optimistic Eval]
 * in {@link SpeculativeEvalBootstrap}.
 *
 * <p>Covers the mandatory INV-QUAL-007 {@code +} / {@code -} / regression
 * test triad in one file:
 *
 * <ul>
 *   <li>regression leg: {@link SpeculativeEvalBootstrap#optimisticEvalV2Enabled}
 *       mirrors the sysprop exactly; gate-off (the default) fails closed to
 *       the exact Wave 32E behavior (general capture signatures are refused,
 *       no v2 site is registered) with zero overhead;</li>
 *   <li>positive (+) leg: gate-on links the {@code b<site>$spec*} pair,
 *       passes the {@code N = 16} warmup probe, commits to {@code $specFast},
 *       and evaluates thunks/WHNF/evaluated closures with bit-exact
 *       values;</li>
 *   <li>negative (-) leg: gate-on throwing / bottom-raising / outer-thunk /
 *       blackholed captures abort to the allocate-only {@code $specLazy}
 *       fallback without entering it, with zero forced bottoms and zero
 *       corrupted state.</li>
 * </ul>
 *
 * <p>Mode-agnostic: green with and without
 * {@code -Dghcjvm.codegen.optimisticEvalV2=true}. Gate-on legs run only when
 * the process opted in; gate-off asserts the fail-closed legacy path.
 */
public final class Wave41OptimisticEvalGateCheck {
  private Wave41OptimisticEvalGateCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** True when this JVM opted into the W41-07 v2 path at process start. */
  private static final boolean GATE = SpeculativeEvalBootstrap.optimisticEvalV2Enabled();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    SpeculativeEvalBootstrap.v2Reset();
    gateWiringConstants();
    if (GATE) {
      positiveWarmupToFastExact();
      positiveWhnfPassthrough();
      negativeThrowingAbort();
      negativeBottomAbort();
      negativeOuterThunkAbort();
    } else {
      regressionGateOffFailClosed();
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-optimistic-eval-gate-checks ok (gate=" + (GATE ? "on" : "off") + ")");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // -------------------------------------------------- bottom machinery

  private static int gateBottomForced = 0;

  private static final class BottomCode extends Code {
    final Info self = Info.thunk(this, 0, "w41gateBottom");

    @Override
    public int run(int label, Fiber f) {
      gateBottomForced++;
      throw new AssertionError("w41gate: bottom thunk forced");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk bottomThunk() {
    return new Thunk(new BottomCode().self, new long[0], new Object[0]);
  }

  private static Thunk unevaluatedThunk(String name) {
    return Thunk.of0(Info.thunk(new BottomCode(), 0, name));
  }

  // -------------------------------------------------- v2 host helpers
  //
  // Each leg owns one site id; the compiler-emitted pair the bootstrap
  // resolves through this class's lookup.

  private static final AtomicInteger GATE_FAST_301 = new AtomicInteger();
  private static final AtomicInteger GATE_LAZY_301 = new AtomicInteger();

  /** Positive: dynamically total site (exact value on both twins). */
  public static Object b301$specFast() {
    GATE_FAST_301.incrementAndGet();
    return Con.ofWord1(1, 42L);
  }

  /** Positive: lazy twin of site 301 (same value, counted). */
  public static Object b301$specLazy() {
    GATE_LAZY_301.incrementAndGet();
    return Con.ofWord1(1, 42L);
  }

  /** Positive: WHNF echo twin (returns the peeked capture). */
  public static Object b302$specFast(Object x) {
    return x;
  }

  /** Positive: WHNF echo lazy twin (same value, counted). */
  public static Object b302$specLazy(Object x) {
    return x;
  }

  /** Negative: throwing fast twin (div-by-zero shape). */
  public static Object b303$specFast() {
    throw new ArithmeticException("/ by zero");
  }

  /** Negative: allocate-only fallback for site 303 (never entered). */
  public static Object b303$specLazy() {
    return bottomThunk();
  }

  private static final AtomicInteger GATE_LAZY_304 = new AtomicInteger();

  /** Negative: pure-bottom fast twin (error "boom" shape). */
  public static Object b304$specFast() {
    throw new RuntimeException("boom");
  }

  /** Negative: allocate-only fallback for site 304 (never entered). */
  public static Object b304$specLazy() {
    GATE_LAZY_304.incrementAndGet();
    return bottomThunk();
  }

  /** Negative: outer-thunk echo twin (only runs on clean captures). */
  public static Object b305$specFast(Object x) {
    return x;
  }

  /** Negative: allocate-only fallback for site 305 (never entered). */
  public static Object b305$specLazy(Object x) {
    return bottomThunk();
  }

  private static CallSite gateSite(int siteId, MethodType type) {
    return SpeculativeEvalBootstrap.bootstrap(
        MethodHandles.lookup(), "spec", type, siteId);
  }

  private static final MethodType MT_VOID_OBJECT = MethodType.methodType(Object.class);
  private static final MethodType MT_OBJECT_OBJECT =
      MethodType.methodType(Object.class, Object.class);

  private static long conWord(Object c) {
    if (!(c instanceof Con con)) {
      throw new AssertionError("expected Con, got " + c);
    }
    return con.word(0);
  }

  // -------------------------------------------------- regression leg
  //
  // The gate mirrors the sysprop; the safety constants keep their
  // carbon#high values (N = 16 warmup, 14/16 force floor, 16 fuel,
  // 1/50 abort ceiling).

  private static void gateWiringConstants() {
    check("w41gate: gate mirrors -Dghcjvm.codegen.optimisticEvalV2",
        GATE == Boolean.getBoolean("ghcjvm.codegen.optimisticEvalV2"),
        "enabled=" + GATE);
    check("w41gate: v2 safety constants keep carbon#high values",
        SpeculativeEvalBootstrap.WARMUP_PROBE_SAMPLES == 16
            && SpeculativeEvalBootstrap.WARMUP_FORCE_MIN == 14
            && SpeculativeEvalBootstrap.EAGER_BUDGET == 16
            && SpeculativeEvalBootstrap.ABORT_FLIP_NUM == 1
            && SpeculativeEvalBootstrap.ABORT_FLIP_DEN == 50
            && SpeculativeEvalBootstrap.REPROBE_PERIOD == 1024
            && SpeculativeEvalBootstrap.ST_WARMUP == 0
            && SpeculativeEvalBootstrap.ST_FAST == 1
            && SpeculativeEvalBootstrap.ST_LAZY == 2,
        "constants drifted");
  }

  /**
   * Regression: gate-off (the default) fails closed. A production-shaped
   * v2 host (general capture signature) is refused exactly like the Wave
   * 32E path refuses non-{@code ()Object} types, and no v2 site is
   * registered — the treatment arm can only link with the flag on.
   */
  private static void regressionGateOffFailClosed() {
    try {
      gateSite(301, MT_OBJECT_OBJECT);
      check("w41gate: regression gate-off refuses the v2 pair", false,
          "general signature linked with the gate off");
    } catch (BootstrapMethodError expected) {
      check("w41gate: regression gate-off refuses the v2 pair",
          expected.getMessage() != null && expected.getMessage().contains("()Object"),
          String.valueOf(expected.getMessage()));
    } catch (Throwable t) {
      check("w41gate: regression gate-off refuses the v2 pair", false,
          "wrong fault: " + t);
    }
    try {
      SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 301);
      check("w41gate: regression gate-off registers no v2 site", false,
          "v2 site exists with the gate off");
    } catch (IllegalStateException expected) {
      check("w41gate: regression gate-off registers no v2 site", true, "");
    } catch (Throwable t) {
      check("w41gate: regression gate-off registers no v2 site", false,
          "wrong fault: " + t);
    }
    check("w41gate: regression default is off",
        !GATE && !SpeculativeEvalBootstrap.optimisticEvalV2Enabled(), "gate on without the flag");
  }

  // -------------------------------------------------- positive (+) leg

  private static void positiveWarmupToFastExact() {
    try {
      GATE_FAST_301.set(0);
      GATE_LAZY_301.set(0);
      gateBottomForced = 0;
      CallSite cs = gateSite(301, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox box)) {
          check("w41gate: positive warmup allocates probes", false, "round " + i);
          return;
        }
        Object payload = SpeculativeEvalBootstrap.consumeProbe(box);
        if (conWord(payload) != 42L) {
          check("w41gate: positive warmup probes carry exact values", false,
              "round " + i);
          return;
        }
      }
      check("w41gate: positive warmup probes carry exact values", true, "");
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 301);
      check("w41gate: positive 16/16 consumed flips to $specFast",
          st.state() == SpeculativeEvalBootstrap.ST_FAST
              && st.targetChanges() == 1
              && st.allocated() == 16
              && st.forced() == 16
              && st.aborts() == 0,
          String.valueOf(st));
      for (int i = 0; i < 64; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof SpeculativeEvalBootstrap.ProbeBox || conWord(r) != 42L) {
          check("w41gate: positive steady-state fast values stay exact", false,
              "round " + i + ": " + r);
          return;
        }
      }
      check("w41gate: positive steady-state fast values stay exact", true, "");
      SpeculativeEvalBootstrap.V2Stats after =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 301);
      check("w41gate: positive committed site evaluates thunks exactly",
          GATE_FAST_301.get() == 64 && GATE_LAZY_301.get() == 16
              && after.evals() == 64 && after.targetChanges() == 1
              && gateBottomForced == 0,
          "fast=" + GATE_FAST_301 + " lazy=" + GATE_LAZY_301 + " " + after);
    } catch (Throwable t) {
      check("w41gate: positive warmup-to-fast", false, "leaked: " + t);
    }
  }

  /**
   * Positive: WHNF and evaluated closures flow through the fast path
   * untouched. {@code peekOrAbort} is the identity on non-thunks, and a
   * committed echo site evaluates clean captures exactly.
   */
  private static void positiveWhnfPassthrough() {
    try {
      Con whnf = Con.ofWord1(1, 7L);
      check("w41gate: positive peek passes WHNF through",
          SpeculativeEvalBootstrap.peekOrAbort(whnf) == whnf
              && SpeculativeEvalBootstrap.peekOrAbort(42L).equals(42L),
          "peek mutated a settled value");
      CallSite cs = gateSite(302, MT_OBJECT_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke((Object) Con.ofWord1(1, 9L));
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox box)) {
          check("w41gate: positive echo warmup allocates probes", false, "round " + i);
          return;
        }
        if (conWord(SpeculativeEvalBootstrap.consumeProbe(box)) != 9L) {
          check("w41gate: positive echo probes carry exact values", false, "round " + i);
          return;
        }
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 302);
      check("w41gate: positive echo site commits to fast",
          st.state() == SpeculativeEvalBootstrap.ST_FAST, String.valueOf(st));
      Object r = cs.getTarget().invoke((Object) Con.ofWord1(2, 11L));
      check("w41gate: positive echo evaluates WHNF captures exactly",
          !(r instanceof SpeculativeEvalBootstrap.ProbeBox) && conWord(r) == 11L,
          String.valueOf(r));
    } catch (Throwable t) {
      check("w41gate: positive WHNF passthrough", false, "leaked: " + t);
    }
  }

  // -------------------------------------------------- negative (-) leg

  private static void negativeThrowingAbort() {
    try {
      gateBottomForced = 0;
      CallSite cs = gateSite(303, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox box)
            || !(box.payload() instanceof Thunk)) {
          check("w41gate: negative throwing warmup allocates lazy probes", false,
              "round " + i);
          return;
        }
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 303);
      check("w41gate: negative throwing site reverts to lazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && st.targetChanges() == 1
              && st.forced() == 0,
          String.valueOf(st));
      for (int i = 0; i < 8; i++) {
        Object r = cs.getTarget().invoke();
        if (r instanceof SpeculativeEvalBootstrap.ProbeBox || !(r instanceof Thunk)) {
          check("w41gate: negative reverted site allocates lazy directly", false,
              String.valueOf(r));
          return;
        }
      }
      check("w41gate: negative reverted site allocates lazy directly", true, "");
      check("w41gate: negative throwing fallback never forces the bottom",
          gateBottomForced == 0, "forced=" + gateBottomForced);
    } catch (Throwable t) {
      check("w41gate: negative throwing abort", false, "leaked: " + t);
    }
  }

  private static void negativeBottomAbort() {
    try {
      gateBottomForced = 0;
      GATE_LAZY_304.set(0);
      CallSite cs = gateSite(304, MT_VOID_OBJECT);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke();
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox)) {
          check("w41gate: negative bottom warmup allocates probes", false, "round " + i);
          return;
        }
      }
      SpeculativeEvalBootstrap.V2Stats st =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 304);
      check("w41gate: negative error-boom site reverts to lazy",
          st.state() == SpeculativeEvalBootstrap.ST_LAZY
              && GATE_LAZY_304.get() == 16
              && gateBottomForced == 0,
          String.valueOf(st) + " lazy=" + GATE_LAZY_304);
    } catch (Throwable t) {
      check("w41gate: negative bottom abort", false, "leaked: " + t);
    }
  }

  /**
   * Negative: outer-thunk and blackholed captures abort the eager path
   * (C-11) and allocate the unevaluated fallback without entering it.
   */
  private static void negativeOuterThunkAbort() {
    try {
      gateBottomForced = 0;
      CallSite cs = gateSite(305, MT_OBJECT_OBJECT);
      Con clean = Con.ofWord1(1, 5L);
      for (int i = 0; i < 16; i++) {
        Object r = cs.getTarget().invoke((Object) clean);
        if (!(r instanceof SpeculativeEvalBootstrap.ProbeBox box)) {
          check("w41gate: negative outer-thunk warmup allocates probes", false,
              "round " + i);
          return;
        }
        SpeculativeEvalBootstrap.consumeProbe(box);
      }
      SpeculativeEvalBootstrap.V2Stats committed =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 305);
      if (committed.state() != SpeculativeEvalBootstrap.ST_FAST) {
        check("w41gate: negative outer-thunk site commits to fast first", false,
            String.valueOf(committed));
        return;
      }
      check("w41gate: negative outer-thunk site commits to fast first", true, "");
      // Pad with clean fast evals so the two planted aborts stay under the
      // 1/50 flip ceiling (2/102 < 2%): the site must count them and keep
      // evaluating exactly instead of flipping or corrupting.
      for (int i = 0; i < 100; i++) {
        Object r = cs.getTarget().invoke((Object) Con.ofWord1(1, 5L));
        if (r instanceof SpeculativeEvalBootstrap.ProbeBox || conWord(r) != 5L) {
          check("w41gate: negative pre-abort fast evals stay exact", false,
              "round " + i);
          return;
        }
      }
      Thunk outer = unevaluatedThunk("w41gate-outer");
      Object r1 = cs.getTarget().invoke((Object) outer);
      check("w41gate: negative unevaluated capture aborts to lazy",
          r1 instanceof Thunk && !(r1 instanceof SpeculativeEvalBootstrap.ProbeBox)
              && gateBottomForced == 0,
          String.valueOf(r1));
      Thunk blackholed = unevaluatedThunk("w41gate-blackholed");
      if (!blackholed.tryClaimForTest()) {
        check("w41gate: negative blackhole setup claims", false, "claim failed");
        return;
      }
      Object r2 = cs.getTarget().invoke((Object) blackholed);
      check("w41gate: negative blackholed capture aborts to lazy",
          r2 instanceof Thunk && gateBottomForced == 0, String.valueOf(r2));
      SpeculativeEvalBootstrap.V2Stats after =
          SpeculativeEvalBootstrap.v2Stats(Wave41OptimisticEvalGateCheck.class, 305);
      check("w41gate: negative outer-thunk aborts counted, state uncorrupted",
          after.state() == SpeculativeEvalBootstrap.ST_FAST
              && after.outerThunkAborts() == 2 && after.aborts() == 2
              && after.evals() == 102 && after.targetChanges() == 1
              && gateBottomForced == 0,
          String.valueOf(after));
    } catch (Throwable t) {
      check("w41gate: negative outer-thunk abort", false, "leaked: " + t);
    }
  }
}
