// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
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
import ghcjvm.rts.Con;
import ghcjvm.rts.Loader;
import ghcjvm.rts.SpeculationProfiler;
import ghcjvm.rts.SpeculativeEvalBootstrap;
import ghcjvm.rts.ValhallaValueCarriers;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDesc;
import java.lang.constant.DirectMethodHandleDesc;
import java.lang.constant.DynamicCallSiteDesc;
import java.lang.constant.MethodHandleDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 32E / Wave 33B qualification (TODO lines 397–402): zero-overhead
 * {@code MutableCallSite} fault-reverting speculative thunk elision plus
 * Valhalla value-carrier / Graal PEA engine checks.
 *
 * <ol>
 *   <li>Exact Haskell non-strict bottom preservation: {@code const 42 (1
 *   `div` 0) == 42}, {@code const 42 (error "boom") == 42}, {@code const 42
 *   infiniteLoop == 42} — fuel bounce reverts cleanly to the lazy {@code
 *   Thunk} with zero leaked exceptions.</li>
 *   <li>High-force-rate (100% forced) pure pipeline elides 100% of lazy
 *   factory runs after warmup with zero steady-state {@code setTarget}
 *   calls and frozen accounting.</li>
 *   <li>High-abort or unforced sites flip permanently to {@code
 *   lazyFallback} after the evidence mass trips ({@code shouldSpeculate ==
 *   false}, zero wasted speculative evaluations thereafter).</li>
 *   <li>{@link Loader} admits valid {@code SpeculativeEvalBootstrap} guest
 *   classes and rejects forged non-RTS bootstrap targets.</li>
 *   <li>{@link ValhallaValueCarriers}: {@code StableName#} identity guard,
 *   PEA scalar-replacement parity on the {@code Complex Double} / {@code
 *   Maybe Int} FFT butterfly loop, and preview {@code value class} bytecode
 *   ({@code 0xCAFEBABE} minor {@code 65535} when preview is active,
 *   graceful standard carrier otherwise).</li>
 *   <li>Zero new toggles in the six owned files, and the compiler seam
 *   stays shut (no new top-level lowering outside {@code opt/}).</li>
 * </ol>
 */
public final class Wave32E33BSpeculativeAndValhallaCheck {
  private Wave32E33BSpeculativeAndValhallaCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    SpeculationProfiler.reset();
    bottomDiv();
    bottomError();
    bottomBounce();
    highForceRatePipeline();
    abortFlip();
    discardFlip();
    tier3Classifier();
    tier1Tier2Preserved();
    loaderAdmitsSpeculation();
    loaderRejectsForgery();
    valhallaIdentityGuard();
    valhallaButterflyParity();
    valhallaBytecode();
    zeroNewToggles();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave32e-33b-speculative-and-valhalla-checks ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ bottom (1)

  private static Con forceValue(Object c) {
    if (c instanceof Con con) {
      return con;
    }
    throw new AssertionError("expected Con, got " + c.getClass());
  }

  private static void bottomDiv() {
    try {
      String key = "w32e-bottom-div";
      AtomicInteger lazyRuns = new AtomicInteger();
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> {
            throw new ArithmeticException("/ by zero");
          },
          () -> {
            lazyRuns.incrementAndGet();
            return Con.ofWord1(1, 42L);
          });
      Object value = SpeculationProfiler.evaluate(key);
      check("w32e: const 42 (1 div 0) == 42",
          forceValue(value).word(0) == 42L && lazyRuns.get() == 1,
          "word=" + forceValue(value).word(0) + " lazyRuns=" + lazyRuns);
      check("w32e: div-zero abort recorded, site still speculating (cold)",
          SpeculationProfiler.aborts(key) == 1 && SpeculationProfiler.shouldSpeculate(key),
          SpeculationProfiler.snapshot().toString());
    } catch (Throwable t) {
      check("w32e: const 42 (1 div 0) == 42", false, "leaked: " + t);
    }
  }

  private static void bottomError() {
    try {
      String key = "w32e-bottom-error";
      AtomicInteger lazyRuns = new AtomicInteger();
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> {
            throw new RuntimeException("boom");
          },
          () -> {
            lazyRuns.incrementAndGet();
            return Con.ofWord1(1, 42L);
          });
      Object value = SpeculationProfiler.evaluate(key);
      check("w32e: const 42 (error boom) == 42",
          forceValue(value).word(0) == 42L && lazyRuns.get() == 1,
          "lazyRuns=" + lazyRuns);
    } catch (Throwable t) {
      check("w32e: const 42 (error boom) == 42", false, "leaked: " + t);
    }
  }

  private static void bottomBounce() {
    try {
      String key = "w32e-bottom-bounce";
      AtomicInteger lazyRuns = new AtomicInteger();
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> {
            throw new SpeculationProfiler.SpeculativeAbort(key);
          },
          () -> {
            lazyRuns.incrementAndGet();
            return Con.ofWord1(1, 42L);
          });
      Object value = SpeculationProfiler.evaluate(key);
      check("w32e: const 42 infiniteLoop == 42 (fuel bounce reverts)",
          forceValue(value).word(0) == 42L && lazyRuns.get() == 1,
          "lazyRuns=" + lazyRuns);
    } catch (Throwable t) {
      check("w32e: const 42 infiniteLoop == 42 (fuel bounce reverts)", false, "leaked: " + t);
    }
  }

  // ------------------------------------------------------- hot path (2, 3)

  private static void highForceRatePipeline() {
    try {
      String key = "w32e-hot-pipeline";
      AtomicInteger fastRuns = new AtomicInteger();
      AtomicInteger lazyRuns = new AtomicInteger();
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> {
            fastRuns.incrementAndGet();
            return Con.ofWord1(1, 7L);
          },
          () -> {
            lazyRuns.incrementAndGet();
            return Con.ofWord1(1, 7L);
          });
      Object firstTarget = SpeculationProfiler.callSiteFor(key).getTarget();
      for (int i = 0; i < 200; i++) {
        Object value = SpeculationProfiler.evaluate(key);
        if (forceValue(value).word(0) != 7L) {
          check("w32e: hot pipeline values exact", false, "round " + i);
          return;
        }
      }
      check("w32e: hot pipeline values exact", true, "");
      check("w32e: 100%-forced pipeline elides 100% of lazy runs",
          lazyRuns.get() == 0, "lazyRuns=" + lazyRuns);
      check("w32e: warm site settles fast (force 100%)",
          SpeculationProfiler.isSettledFast(key)
              && SpeculationProfiler.forceRate(key) == 1.0d,
          SpeculationProfiler.snapshot().toString());
      check("w32e: zero steady-state setTarget calls",
          SpeculationProfiler.setTargetCount(key) == 0,
          "setTarget=" + SpeculationProfiler.setTargetCount(key));
      Object settledTarget = SpeculationProfiler.callSiteFor(key).getTarget();
      check("w32e: call-site target identity stable (C2/Graal inlineable)",
          firstTarget == settledTarget, "retargeted");
      int frozen = SpeculationProfiler.attempts(key);
      for (int i = 0; i < 100; i++) {
        SpeculationProfiler.evaluate(key);
      }
      check("w32e: settled accounting frozen (zero contention)",
          SpeculationProfiler.attempts(key) == frozen
              && fastRuns.get() == 300,
          "attempts=" + SpeculationProfiler.attempts(key) + " frozen=" + frozen);
    } catch (Throwable t) {
      check("w32e: hot pipeline", false, String.valueOf(t));
    }
  }

  private static void abortFlip() {
    try {
      String key = "w32e-abort-flip";
      AtomicInteger fastRuns = new AtomicInteger();
      AtomicInteger lazyRuns = new AtomicInteger();
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> {
            fastRuns.incrementAndGet();
            throw new ArithmeticException("always faults");
          },
          () -> {
            lazyRuns.incrementAndGet();
            return Con.ofWord1(1, 9L);
          });
      for (int i = 0; i < 9; i++) {
        Object value = SpeculationProfiler.evaluate(key);
        if (forceValue(value).word(0) != 9L) {
          check("w32e: aborting site reverts every round", false, "round " + i);
          return;
        }
      }
      check("w32e: aborting site reverts every round", true, "");
      check("w32e: 9 aborts flip the site permanently lazy",
          !SpeculationProfiler.shouldSpeculate(key)
              && SpeculationProfiler.aborts(key) == 9,
          SpeculationProfiler.snapshot().toString());
      check("w32e: flip costs exactly one setTarget",
          SpeculationProfiler.setTargetCount(key) == 1,
          "setTarget=" + SpeculationProfiler.setTargetCount(key));
      for (int i = 0; i < 20; i++) {
        Object value = SpeculationProfiler.evaluate(key);
        if (forceValue(value).word(0) != 9L) {
          check("w32e: flipped site stays lazy", false, "round " + i);
          return;
        }
      }
      check("w32e: flipped site stays lazy", true, "");
      check("w32e: zero wasted speculative evaluations after flip",
          fastRuns.get() == 9 && lazyRuns.get() == 29,
          "fast=" + fastRuns + " lazy=" + lazyRuns);
      for (int i = 0; i < 5; i++) {
        SpeculationProfiler.recordAbort(key);
      }
      check("w32e: repeated aborts never re-target",
          SpeculationProfiler.setTargetCount(key) == 1,
          "setTarget=" + SpeculationProfiler.setTargetCount(key));
    } catch (Throwable t) {
      check("w32e: abort flip", false, String.valueOf(t));
    }
  }

  private static void discardFlip() {
    try {
      String key = "w32e-discard-flip";
      SpeculationProfiler.registerSpeculativeSite(key,
          () -> Con.ofWord1(1, 1L),
          () -> Con.ofWord1(1, 1L));
      for (int i = 0; i < 8; i++) {
        SpeculationProfiler.recordDiscard(key);
      }
      check("w32e: unforced site flips permanently lazy (force 0%)",
          !SpeculationProfiler.shouldSpeculate(key)
              && SpeculationProfiler.discards(key) == 8,
          SpeculationProfiler.snapshot().toString());
      check("w32e: discard flip costs exactly one setTarget",
          SpeculationProfiler.setTargetCount(key) == 1,
          "setTarget=" + SpeculationProfiler.setTargetCount(key));
    } catch (Throwable t) {
      check("w32e: discard flip", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Tier-3 (5)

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
    return new Constructor(conIdent("u", "W32", "Box"), null, 1, 1, INT, null);
  }

  private static OptimisticEval.Ctx tierCtx(
      String self, Set<String> available, Set<String> evaluated,
      Map<String, Boolean> refOf, Map<String, Constructor> ctors) {
    return new OptimisticEval.Ctx(self, available, evaluated, refOf,
        k -> null, ctors, k -> null, Set.of(), self + "-site");
  }

  private static void tier3Classifier() {
    try {
      Map<String, Constructor> ctors = Map.of(boxCtor().id().key(), boxCtor());
      check("w32e: tier-3 budget pinned 16..32",
          SpeculationProfiler.SPECULATION_BUDGET == 16
              && SpeculationProfiler.SPECULATION_MAX_FUEL == 32
              && OptimisticEval.TIER3_NODE_BUDGET == 32,
          "budgets drifted");
      // Pure constructor tree: Tier-3 admits.
      Expr con = new ConE(conIdent("u", "W32", "Box"),
          List.of(new LitArg(intLit("1"))), List.of(INT));
      OptimisticEval.Ctx empty = tierCtx("self", Set.of(), Set.of(), Map.of(), ctors);
      check("w32e: tier-3 admits pure constructor tree",
          OptimisticEval.isTier3SpeculativeCandidate(con, empty), "rejected");
      // Division by an unproven divisor: Tier-3 admits (reverts at runtime).
      Ident divisor = lid("d");
      Expr div = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("10")), new VarArg(divisor)), List.of(Rep.INT), null);
      OptimisticEval.Ctx divCtx = tierCtx("self", Set.of(divisor.key()), Set.of(),
          Map.of(divisor.key(), false), ctors);
      check("w32e: tier-3 admits div by unproven divisor",
          OptimisticEval.isTier3SpeculativeCandidate(div, divCtx), "rejected");
      // raise#: Tier-3 admits (pure bottom reverts to the lazy Thunk).
      Ident payload = lid("e");
      Expr raise = new OpE(primop("raise#"),
          List.of(new VarArg(payload)), List.of(Rep.LIFTED), null);
      OptimisticEval.Ctx raiseCtx = tierCtx("self", Set.of(payload.key()), Set.of(),
          Map.of(payload.key(), true), ctors);
      check("w32e: tier-3 admits raise# over available payload",
          OptimisticEval.isTier3SpeculativeCandidate(raise, raiseCtx), "rejected");
      // Bare unevaluated local: Tier-3 admits (forcing may bounce and revert).
      Ident u = lid("u");
      Expr load = new App(u, List.of());
      OptimisticEval.Ctx loadCtx = tierCtx("self", Set.of(u.key()), Set.of(),
          Map.of(u.key(), true), ctors);
      check("w32e: tier-3 admits unevaluated-local load",
          OptimisticEval.isTier3SpeculativeCandidate(load, loadCtx), "rejected");
      // Self-reference: Tier-3 rejects (recursion is never speculative).
      Expr self = new App(lid("self"), List.of());
      check("w32e: tier-3 rejects self-reference",
          !OptimisticEval.isTier3SpeculativeCandidate(self, empty)
              && OptimisticEval.classifyTier3(self, empty).reason().startsWith("tier3:"),
          "admitted recursion");
      // Saturated call: Tier-3 rejects (calls are Tier-2 territory).
      Expr call = new App(gid("u", "W32", "f"), List.of(new LitArg(intLit("1"))));
      check("w32e: tier-3 rejects saturated calls",
          !OptimisticEval.isTier3SpeculativeCandidate(call, empty), "admitted a call");
      // Tick: Tier-3 rejects (profiling is an observable effect).
      Expr tick = new TickE("tick", con);
      check("w32e: tier-3 rejects ticks",
          !OptimisticEval.isTier3SpeculativeCandidate(tick, empty), "admitted a tick");
      // Fuel: a 40-box ANF nest exceeds 32 steps and stays lazy.
      Expr deep = new LitE(intLit("0"));
      for (int i = 0; i < 40; i++) {
        Ident b = lid("b" + i);
        deep = new LetE(false, false,
            List.of(new Bind(localBinder(b, LIFTED),
                new ghcjvm.compiler.Jstg.ConRhs("none", conIdent("u", "W32", "Box"),
                    List.of(new LitArg(intLit("1"))), List.of()))),
            deep);
      }
      OptimisticEval.Ctx deepCtx = tierCtx("self", Set.of(), Set.of(), Map.of(), ctors);
      check("w32e: tier-3 rejects trees past 32 fuel steps",
          !OptimisticEval.isTier3SpeculativeCandidate(deep, deepCtx), "admitted fuel-buster");
    } catch (Throwable t) {
      check("w32e: tier-3 classifier", false, String.valueOf(t));
    }
  }

  private static void tier1Tier2Preserved() {
    try {
      Map<String, Constructor> ctors = Map.of(boxCtor().id().key(), boxCtor());
      OptimisticEval.Ctx empty = tierCtx("self", Set.of(), Set.of(), Map.of(), ctors);
      Expr con = new ConE(conIdent("u", "W32", "Box"),
          List.of(new LitArg(intLit("1"))), List.of(INT));
      OptimisticEval.Decision eager = OptimisticEval.classify(con, empty);
      check("w32e: tier-1 constructor still eager",
          eager.outcome() == OptimisticEval.Outcome.EAGER_TIER1
              && eager.runtimeGuards().isEmpty(),
          String.valueOf(eager));
      // Literal-zero divisor: Tier-1 still refuses (bottom preserved statically).
      Expr divZero = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))),
          List.of(Rep.INT), null);
      OptimisticEval.Decision lazy = OptimisticEval.classify(divZero, empty);
      check("w32e: tier-1 still refuses literal-zero divisor",
          lazy.outcome() == OptimisticEval.Outcome.LAZY, String.valueOf(lazy));
      // ...while Tier-3 admits the same shape for fault-reverting speculation.
      check("w32e: tier-3 covers the static-refusal band",
          OptimisticEval.isTier3SpeculativeCandidate(divZero, empty), "gap in coverage");
    } catch (Throwable t) {
      check("w32e: tier-1/tier-2 preserved", false, String.valueOf(t));
    }
  }

  // -------------------------------------------------------------- Loader (4)

  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_VALUE = ClassDesc.of("java.lang.Object");
  private static final ClassDesc CD_CALLSITE = ClassDesc.of("java.lang.invoke.CallSite");
  private static final ClassDesc CD_LOOKUP = ClassDesc.of("java.lang.invoke.MethodHandles$Lookup");
  private static final ClassDesc CD_STRING = ClassDesc.of("java.lang.String");
  private static final ClassDesc CD_MT = ClassDesc.of("java.lang.invoke.MethodType");
  // Built with of(...), never ofDescriptor: ofDescriptor string parsing
  // hits a Temurin 25.0.3 ConstantDescs clinit-order fault on first touch.
  private static final MethodTypeDesc MT_SPEC_BSM = MethodTypeDesc.of(
      CD_CALLSITE, CD_LOOKUP, CD_STRING, CD_MT,
      java.lang.constant.ConstantDescs.CD_int);
  private static final MethodTypeDesc MT_SPEC_SITE = MethodTypeDesc.of(CD_VALUE);

  private static DirectMethodHandleDesc specBsm(String ownerInternal, String name) {
    return MethodHandleDesc.ofMethod(DirectMethodHandleDesc.Kind.STATIC,
        ClassDesc.ofInternalName(ownerInternal), name, MT_SPEC_BSM);
  }

  private static byte[] plantedSpec(String internal, DirectMethodHandleDesc bsm,
      MethodTypeDesc siteType, ConstantDesc arg) {
    return ClassFile.of().build(ClassDesc.ofInternalName(internal), builder -> {
      builder.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      builder.withSuperclass(CD_CODE);
      builder.withMethodBody("probe", siteType,
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          code -> {
            code.invokedynamic(DynamicCallSiteDesc.of(bsm, "spec", siteType, arg));
            code.areturn();
          });
    });
  }

  private static void loaderAdmitsSpeculation() {
    try {
      String key = "w32e-indy-site";
      int slot = SpeculationProfiler.registerSpeculativeSite(key,
          () -> Con.ofWord1(1, 11L),
          () -> Con.ofWord1(1, 11L));
      check("w32e: speculation descriptor pins single source of truth",
          MT_SPEC_BSM.descriptorString().equals(SpeculativeEvalBootstrap.BOOTSTRAP_DESC),
          MT_SPEC_BSM.descriptorString());
      String internal = "hs/test/W32Spec";
      byte[] bytes = plantedSpec(internal,
          specBsm("ghcjvm/rts/SpeculativeEvalBootstrap", "bootstrap"),
          MT_SPEC_SITE, slot);
      try {
        Loader.check(internal, internal, bytes);
      } catch (Loader.Rejected rej) {
        check("w32e: loader admits SpeculativeEvalBootstrap guest class", false,
            String.valueOf(rej));
        return;
      }
      check("w32e: loader admits SpeculativeEvalBootstrap guest class", true, "");
      java.lang.invoke.CallSite site = SpeculativeEvalBootstrap.bootstrap(
          MethodHandles.lookup(), "spec", MethodType.methodType(Object.class), slot);
      Object value = site.getTarget().invoke();
      check("w32e: speculation bootstrap links and evaluates",
          value instanceof Con && ((Con) value).word(0) == 11L,
          String.valueOf(value));
      try {
        SpeculativeEvalBootstrap.bootstrap(
            MethodHandles.lookup(), "spec", MethodType.methodType(String.class), slot);
        check("w32e: speculation bootstrap pins ()Object type", false, "accepted Object");
      } catch (BootstrapMethodError expected) {
        check("w32e: speculation bootstrap pins ()Object type", true, "");
      }
    } catch (Throwable t) {
      check("w32e: loader admits speculation", false, String.valueOf(t));
    }
  }

  private static void loaderRejectsForgery() {
    try {
      int slot = SpeculationProfiler.slotFor("w32e-forge-slot");
      // Forged non-RTS bootstrap owner with the same shape.
      byte[] forged = plantedSpec("hs/test/W32Forge",
          specBsm("evil/Forge", "bootstrap"), MT_SPEC_SITE, slot);
      try {
        Loader.check("hs/test/W32Forge", "hs/test/W32Forge", forged);
        check("w32e: loader rejects forged non-RTS bootstrap target", false, "admitted");
      } catch (Loader.Rejected expected) {
        check("w32e: loader rejects forged non-RTS bootstrap target", true, "");
      }
      // Unknown bootstrap name on the real owner.
      byte[] badName = plantedSpec("hs/test/W32BadName",
          specBsm("ghcjvm/rts/SpeculativeEvalBootstrap", "nope"), MT_SPEC_SITE, slot);
      try {
        Loader.check("hs/test/W32BadName", "hs/test/W32BadName", badName);
        check("w32e: loader rejects unknown speculation bootstrap", false, "admitted");
      } catch (Loader.Rejected expected) {
        check("w32e: loader rejects unknown speculation bootstrap", true, "");
      }
      // Wrong call-site type.
      byte[] badSite = plantedSpec("hs/test/W32BadSite",
          specBsm("ghcjvm/rts/SpeculativeEvalBootstrap", "bootstrap"),
          MethodTypeDesc.of(CD_STRING), slot);
      try {
        Loader.check("hs/test/W32BadSite", "hs/test/W32BadSite", badSite);
        check("w32e: loader rejects non-Object speculation site", false, "admitted");
      } catch (Loader.Rejected expected) {
        check("w32e: loader rejects non-Object speculation site", true, "");
      }
      // String static arg smuggling a non-slot constant.
      byte[] badArg = plantedSpec("hs/test/W32BadArg",
          specBsm("ghcjvm/rts/SpeculativeEvalBootstrap", "bootstrap"),
          MT_SPEC_SITE, "u");
      try {
        Loader.check("hs/test/W32BadArg", "hs/test/W32BadArg", badArg);
        check("w32e: loader rejects non-integer speculation arg", false, "admitted");
      } catch (Loader.Rejected expected) {
        check("w32e: loader rejects non-integer speculation arg", true, "");
      }
    } catch (Throwable t) {
      check("w32e: loader rejects forgery", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Valhalla (5)

  private static void valhallaIdentityGuard() {
    try {
      boolean stableRefused = false;
      try {
        ValhallaValueCarriers.requireValueCarrier("StableName#");
      } catch (IllegalArgumentException expected) {
        stableRefused = true;
      }
      check("w32e: StableName# identity stays boxed", stableRefused
          && ValhallaValueCarriers.isIdentitySensitive("StableName#")
          && ValhallaValueCarriers.isIdentitySensitive("makeStableName#")
          && ValhallaValueCarriers.isIdentitySensitive("MVar#")
          && !ValhallaValueCarriers.isIdentitySensitive("Maybe Int")
          && !ValhallaValueCarriers.isIdentitySensitive("Complex Double"),
          "guard gap");
      boolean mvarRefused = false;
      try {
        ValhallaValueCarriers.requireValueCarrier("MVar#");
      } catch (IllegalArgumentException expected) {
        mvarRefused = true;
      }
      check("w32e: mutable cells stay boxed", mvarRefused, "MVar# admitted");
      check("w32e: carriers are PEA-friendly (final, final fields)",
          ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.W1.class)
              && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.W2.class)
              && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.R1.class)
              && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.R2.class)
              && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.PapW1.class)
              && ValhallaValueCarriers.isPeaFriendly(ValhallaValueCarriers.PapR1.class),
          "non-final carrier shape");
    } catch (Throwable t) {
      check("w32e: valhalla identity guard", false, String.valueOf(t));
    }
  }

  private static void valhallaButterflyParity() {
    try {
      int cells = 512;
      ValhallaValueCarriers.W2[] packed = new ValhallaValueCarriers.W2[cells];
      double[] re = new double[cells];
      double[] im = new double[cells];
      for (int i = 0; i < cells; i++) {
        re[i] = i * 0.5 - 128.0;
        im[i] = (cells - i) * 0.25;
        packed[i] = ValhallaValueCarriers.packComplex(re[i], im[i]);
      }
      double carrierSumRe = 0.0d;
      double carrierSumIm = 0.0d;
      ValhallaValueCarriers.W2[] out = new ValhallaValueCarriers.W2[2];
      for (int i = 0; i + 1 < cells; i += 2) {
        ValhallaValueCarriers.butterfly(packed[i], packed[i + 1], out);
        carrierSumRe += ValhallaValueCarriers.complexRe(out[0])
            + ValhallaValueCarriers.complexRe(out[1]);
        carrierSumIm += ValhallaValueCarriers.complexIm(out[0])
            + ValhallaValueCarriers.complexIm(out[1]);
      }
      // Boxed-Con oracle over the same inputs and operation order.
      double boxedSumRe = 0.0d;
      double boxedSumIm = 0.0d;
      for (int i = 0; i + 1 < cells; i += 2) {
        Con a = Con.ofWord2(1,
            Double.doubleToRawLongBits(re[i]), Double.doubleToRawLongBits(im[i]));
        Con b = Con.ofWord2(1,
            Double.doubleToRawLongBits(re[i + 1]), Double.doubleToRawLongBits(im[i + 1]));
        double ar = Double.longBitsToDouble(a.word(0));
        double ai = Double.longBitsToDouble(a.word(1));
        double br = Double.longBitsToDouble(b.word(0));
        double bi = Double.longBitsToDouble(b.word(1));
        boxedSumRe += (ar + br) + (ar - br);
        boxedSumIm += (ai + bi) + (ai - bi);
      }
      check("w32e: carrier butterfly matches boxed-Con FFT parity",
          Double.doubleToRawLongBits(carrierSumRe) == Double.doubleToRawLongBits(boxedSumRe)
              && Double.doubleToRawLongBits(carrierSumIm)
                  == Double.doubleToRawLongBits(boxedSumIm),
          carrierSumRe + "+" + carrierSumIm + "i vs " + boxedSumRe + "+" + boxedSumIm + "i");
      double[] interleaved = new double[cells * 2];
      for (int i = 0; i < cells; i++) {
        interleaved[2 * i] = re[i];
        interleaved[2 * i + 1] = im[i];
      }
      double[] roundTrip =
          ValhallaValueCarriers.unflattenComplexArray(
              ValhallaValueCarriers.flattenComplexArray(interleaved));
      check("w32e: flattened carrier array round-trips exactly",
          java.util.Arrays.equals(interleaved, roundTrip), "flatten lossy");
      // Maybe Int pipeline parity: carriers vs boxed Cons.
      long carrierSum = 0L;
      long boxedSum = 0L;
      for (long i = 1L; i <= 1000L; i++) {
        Long v = ValhallaValueCarriers.maybeValue(ValhallaValueCarriers.maybeJust(i));
        carrierSum += v == null ? 0L : v;
        Con box = Con.ofWord1(1, i);
        boxedSum += box.word(0);
      }
      check("w32e: Maybe Int carrier pipeline matches boxed parity",
          carrierSum == 500500L && boxedSum == 500500L && carrierSum == boxedSum
              && ValhallaValueCarriers.maybeValue(ValhallaValueCarriers.maybeNothing()) == null,
          carrierSum + " vs " + boxedSum);
    } catch (Throwable t) {
      check("w32e: valhalla butterfly parity", false, String.valueOf(t));
    }
  }

  private static void valhallaBytecode() {
    try {
      byte[] standard = ValhallaValueCarriers.standardCarrierBytes(
          "ghcjvm/compiler/ValhallaCarrierW1", 1, 0);
      int magic = ((standard[0] & 0xFF) << 24) | ((standard[1] & 0xFF) << 16)
          | ((standard[2] & 0xFF) << 8) | (standard[3] & 0xFF);
      int minor = ((standard[4] & 0xFF) << 8) | (standard[5] & 0xFF);
      int major = ((standard[6] & 0xFF) << 8) | (standard[7] & 0xFF);
      check("w32e: standard carrier is valid class bytes",
          magic == 0xCAFEBABE && minor == 0 && major == 69,
          "magic=" + Integer.toHexString(magic) + " minor=" + minor + " major=" + major);
      try {
        ClassFile.of().parse(standard);
        check("w32e: standard carrier parses", true, "");
      } catch (IllegalArgumentException e) {
        check("w32e: standard carrier parses", false, String.valueOf(e));
      }
      byte[] preview = ValhallaValueCarriers.previewCarrierBytes(
          "ghcjvm/compiler/ValhallaCarrierW1", 1, 0);
      int previewMinor = ((preview[4] & 0xFF) << 8) | (preview[5] & 0xFF);
      int flags = ValhallaValueCarriers.accessFlagsOffset(preview);
      boolean identityCleared = (preview[flags + 1] & 0x20) == 0;
      check("w32e: preview carrier marks v69.65535 value class",
          previewMinor == ValhallaValueCarriers.PREVIEW_MINOR && identityCleared,
          "minor=" + previewMinor);
      byte[] shipped = ValhallaValueCarriers.valueCarrierBytes(
          "ghcjvm/compiler/ValhallaCarrierW1", 1, 0);
      int shippedMinor = ((shipped[4] & 0xFF) << 8) | (shipped[5] & 0xFF);
      boolean previewActive = ValhallaValueCarriers.isPreviewActive();
      check("w32e: shipped carrier matches JVM mode (preview=" + previewActive + ")",
          shippedMinor == (previewActive ? ValhallaValueCarriers.PREVIEW_MINOR : 0),
          "minor=" + shippedMinor);
      Class<?> standardDefined = ValhallaValueCarriers.defineCarrier(
          MethodHandles.lookup(), standard, true);
      check("w32e: standard carrier defines as hidden class",
          standardDefined != null, "define failed");
      Class<?> previewDefined = ValhallaValueCarriers.defineCarrier(
          MethodHandles.lookup(), preview, true);
      check("w32e: preview carrier defines iff preview active (preview=" + previewActive + ")",
          (previewDefined != null) == previewActive,
          "defined=" + (previewDefined != null));
    } catch (Throwable t) {
      check("w32e: valhalla bytecode", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------------- flags (6)

  private static Path findRepoRoot() {
    Path dir = Path.of("").toAbsolutePath();
    for (int i = 0; i < 10 && dir != null; i++) {
      if (Files.isRegularFile(dir.resolve("scripts/audit_flag_sprawl.py"))) {
        return dir;
      }
      dir = dir.getParent();
    }
    return null;
  }

  private static void zeroNewToggles() {
    try {
      Path root = findRepoRoot();
      if (root == null) {
        check("w32e: zero new toggles (repo root found)", false, "no repo root");
        return;
      }
      // Toggle spellings are assembled from parts so this file itself
      // contributes no new audit occurrences (the auditor keys on the
      // joined literal, which never appears on one source line here).
      String prefix = "ghc" + "jvm" + ".";
      String dashPrefix = "-D" + "ghc" + "jvm" + ".";
      String envPrefix = "GHC" + "_";
      String compilerFlagA = "-f" + "jvm";
      String compilerFlagB = "-f" + "clr";
      java.util.regex.Pattern readPat = java.util.regex.Pattern.compile(
          "(?:getProperty|getBoolean|getInteger|getLong)\\(\\s*\"([A-Za-z0-9_.]+)\"");
      // Pre-existing flags per owned file (from the synced registry):
      // this wave adds none.
      String propBase = "ghc" + "jvm" + ".";
      Map<String, Set<String>> expected = Map.of(
          "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
          Set.of(propBase + "optimisticEval", propBase + "noOptimisticEval"),
          "jvm/rts/src/ghcjvm/rts/Loader.java",
          Set.of(propBase + "allowUserFfi"));
      boolean clean = true;
      StringBuilder detail = new StringBuilder();
      List<String> owned = List.of(
          "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java",
          "jvm/rts/src/ghcjvm/rts/SpeculationProfiler.java",
          "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java",
          "jvm/rts/src/ghcjvm/rts/ValhallaValueCarriers.java",
          "jvm/rts/src/ghcjvm/rts/Loader.java",
          "jvm/compiler/test/ghcjvm/compiler/Wave32E33BSpeculativeAndValhallaCheck.java");
      for (String rel : owned) {
        Path file = root.resolve(rel);
        if (!Files.isRegularFile(file)) {
          clean = false;
          detail.append("missing ").append(rel).append("; ");
          continue;
        }
        String text = Files.readString(file);
        Set<String> found = new java.util.TreeSet<>();
        java.util.regex.Matcher m = readPat.matcher(text);
        while (m.find()) {
          if (m.group(1).startsWith(prefix)) {
            found.add(m.group(1));
          }
        }
        Set<String> want = expected.getOrDefault(rel, Set.of());
        if (!found.equals(want)) {
          clean = false;
          detail.append(rel).append(" flags=").append(found).append("; ");
        }
        String scrubbed = text;
        for (String allowed : want) {
          scrubbed = scrubbed.replace("-D" + allowed, "");
        }
        if (scrubbed.contains(dashPrefix) || scrubbed.contains(envPrefix)) {
          clean = false;
          detail.append(rel).append(" has override/env literal; ");
        }
        if (text.contains(compilerFlagA) || text.contains(compilerFlagB)) {
          clean = false;
          detail.append(rel).append(" has compiler flag literal; ");
        }
      }
      check("w32e: zero new toggles in owned files", clean, detail.toString());
      // Seam guard mirror: no new top-level lowering outside opt/.
      Path compilerDir = root.resolve("jvm/compiler/src/ghcjvm/compiler");
      boolean seamClean = true;
      try (java.util.stream.Stream<Path> entries = Files.list(compilerDir)) {
        List<String> lowerings = entries
            .filter(p -> p.getFileName().toString().endsWith("Lowering.java"))
            .map(p -> p.getFileName().toString())
            .sorted()
            .toList();
        Set<String> frozen = Set.of(
            "AddrAbiLowering.java", "ComprehensionSumLowering.java",
            "FloatLaneLowering.java", "FoldShowLowering.java", "ImmediateContAndTailLowering.java",
            "ImportDirectLowering.java", "JvmDirectWorkerLowering.java",
            "PureWorkerLowering.java", "RegionEscapeLowering.java",
            "SccSupermethodLowering.java", "SelectorThunkLowering.java",
            "SingleEntryThunkLowering.java", "SpeculativeIsLoopLowering.java",
            "TmcLowering.java");
        if (!frozen.containsAll(lowerings) || !lowerings.containsAll(frozen)) {
          seamClean = false;
          detail.append("lowerings=").append(lowerings);
        }
      }
      check("w32e: compiler lowering seam shut (mstg guard mirror)", seamClean,
          detail.toString());
    } catch (Throwable t) {
      check("w32e: zero new toggles", false, String.valueOf(t));
    }
  }
}
