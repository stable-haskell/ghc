// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for perf(parity-100pct) constructors B3: general
// single-pass censuses and fast exits plus safe constructor-of-scrutinee
// and multi-hop wrapper/forwarder generalization across
// ConstructorSpecializePass, GrinPointsToEvalDevirtPass,
// SmallWrapperInlinePass, and ForwarderCallThroughPass. Every document
// below is a hand-built JSTG shape with local binder keys; no workload,
// benchmark, module, or symbol is recognized anywhere in these
// expectations.
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.SmallWrapperInlinePass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * {@code perf-constructors-b3} check: B3 census/fast-exit and safe
 * constructor/multi-hop generalization.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a wrapper-to-wrapper chain collapses in one sweep;
 *       a chained collapse stops at a scrutinizing worker, keeping the
 *       fused worker call (the {@code PapForwardSplicePass}
 *       default-pipeline shape); a tick-wrapped known-constructor
 *       scrutinee devirtualizes with its ticks preserved in order (and
 *       the nested case over the case binder follows through the tick);
 *       a {@code poly} single-default satellite inlines and reduces;
 *       application-free and case/let-free documents return identically
 *       from the fused census paths.</li>
 *   <li>Positive ({@code +}): forwarder chains still collapse through
 *       the fused census; a tick-wrapped delegation link still collapses
 *       with its tick preserved; tick-free devirtualization keeps
 *       executing; alg satellites still reduce and the wired
 *       {@code "default"} pipeline carries the poly satellite end to end
 *       with byte-identical execution.</li>
 *   <li>Negative ({@code -}): tick-wrapped forwarder bodies never
 *       register; mutual wrapper chains terminate with the back edge
 *       intact and bounded sites; a nested undersaturated call keeps the
 *       call; ticked unknown scrutinees never devirtualize; used
 *       {@code poly} binders never reduce; the copy budget still refuses
 *       the float; {@code "none"} stays the identical document.</li>
 * </ul>
 */
public final class PerfConstructorsB3Check {
  private PerfConstructorsB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionWrapperChainCollapse();
    regressionChainedCollapseStopsAtScrutiny();
    regressionGrinTickedDevirt();
    regressionPolySatellite();
    regressionFastExitIdentity();
    positiveForwarderCensusStillCollapses();
    positiveTickedDelegationChainCollapses();
    positiveGrinTickFreeParity();
    positiveConstructorAlgAndDefaultPipeline();
    negativeForwarderTickRefused();
    negativeWrapperMutualCycle();
    negativeNestedUndersaturatedKept();
    negativeGrinUnknownTicked();
    negativePolyUsedBinderAndCopyBudget();
    negativeNoneIsIdentity();
    testForNamesWired();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-constructors-b3-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok c3: " : "FAIL c3: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ---------------------------------------------------------- identifiers

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident extId(String unit, String module, String name) {
    return topId(unit, module, name);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType polyAlt() {
    return new AltType("poly", 0, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Ident boxId(String module) {
    return conIdent("u", module, "Box");
  }

  private static Constructor boxCtor(String module) {
    return new Constructor(boxId(module), null, 1, 1, INT, null);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression for Note [Chained wrapper collapse]: {@code w1} delegates
   * to the registered wrapper {@code w2}, and the call site collapses
   * both hops in one sweep. Pre-fix the copy kept the inner call.
   */
  private static void regressionWrapperChainCollapse() {
    String module = "C3Chain";
    Ident w2 = topId("u", module, "w2");
    Ident w1 = topId("u", module, "w1");
    Ident go = topId("u", module, "go");
    Ident x = lid("c3c-x");
    Ident y = lid("c3c-y");
    Ident a = lid("c3c-a");
    Bind w2B = new Bind(tb(w2, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
            INT, false));
    Bind w1B = new Bind(tb(w1, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(y, INT)),
            new App(w2, List.of(new VarArg(y))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(w1, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(w2B, w1B, goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("chain registers both wrappers", matched == 3L, "matched=" + matched);
    check("chain collapses both hops", countFunTargets(post, w1.key()) == 0
        && countFunTargets(post, w2.key()) == 0
        && countFunTargets(pre, w1.key()) == 1
        && countFunTargets(pre, w2.key()) == 1,
        "inner call must not survive the sweep");
    check("chain exposes the primop inline", rewrote == 3L
        && countPrimopTargets(post, "+#") >= 3, "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, module);
      Compiled postC = compileDoc(post, module);
      checkLoader(preC, "c3-chain-pre");
      checkLoader(postC, "c3-chain-post");
      Info preGo = linkInts(preC, module, "go", 1);
      Info postGo = linkInts(postC, module, "go", 1);
      check("chain pre/post agree", runInts(preGo, 21L) == 42L
          && runInts(postGo, 21L) == 42L,
          "pre=" + runInts(preGo, 21L) + " post=" + runInts(postGo, 21L));
    } catch (Throwable e) {
      check("chain end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Regression for Note [Tick-transparent scrutinee devirtualization]:
   * the outer case over a tick-wrapped known constructor devirtualizes
   * with its ticks preserved in order, and the nested case over the case
   * binder follows through the tick to a bare constructor.
   */
  private static void regressionGrinTickedDevirt() {
    String module = "C3GrinTick";
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    Ident t = topId("u", module, "t");
    Ident two = topId("u", module, "two");
    Ident go = topId("u", module, "go");
    Ident u = lid("c3g-u");
    Ident cb = lid("c3g-cb");
    Ident cb2 = lid("c3g-cb2");
    Ident p = lid("c3g-p");
    Ident q = lid("c3g-q");
    Expr inner = new CaseE(new App(cb, List.of()), lb(cb2, LIFTED), algAlt(),
        List.of(
            new Alt("data", boxId(module), null, List.of(lb(q, INT)),
                new OpE(primop("+#"), List.of(new VarArg(q), new VarArg(u)), INT, null)),
            new Alt("default", null, null, List.of(), new App(two, List.of()))));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(u, INT)),
            new CaseE(new TickE("scc", new App(t, List.of())), lb(cb, LIFTED), algAlt(),
                List.of(
                    new Alt("data", boxId(module), null, List.of(lb(p, LIFTED)), inner),
                    new Alt("default", null, null, List.of(), new App(two, List.of())))),
            INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(t, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("7"))), List.of())),
            new Bind(tb(two, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("0"))), List.of())),
            goB))),
        ctors, Map.of(), Map.of(),
        new Interface("d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, GrinPointsToEvalDevirtPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).counters()
        .getOrDefault("rewrote/" + GrinPointsToEvalDevirtPass.CASE_KNOWN_CON, 0L);
    check("ticked outer and inner cases devirtualize", rewrote == 2L,
        "rewrote=" + rewrote);
    Bind postGo = topBind(post, go.key());
    boolean outerTickedCon = false;
    boolean innerBareCon = false;
    if (postGo != null && postGo.rhs() instanceof Closure c
        && c.body() instanceof CaseE outer && outer.scrut() instanceof TickE tick
        && tick.body() instanceof ConE
        && outer.alts().get(0).rhs() instanceof CaseE nested
        && nested.scrut() instanceof ConE) {
      outerTickedCon = "scc".equals(tick.tick());
      innerBareCon = true;
    }
    check("ticked outer scrutinee keeps its tick over a ConE", outerTickedCon,
        "tick lost or reordered");
    check("ticked inner scrutinee is a bare ConE", innerBareCon,
        "nested propagation must not re-emit the tick");
  }

  /**
   * Regression: a {@code poly} single-default satellite inlines into the
   * scrutinee and reduces. Pre-fix {@code replaceScrutinee} accepted
   * only {@code alg} cases, so the satellite stayed a thunk.
   */
  private static void regressionPolySatellite() {
    String module = "C3PolySat";
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    Ident go = topId("u", module, "go");
    Ident u = lid("c3p-u");
    Ident x = lid("c3p-x");
    Ident b = lid("c3p-b");
    Expr arm = new OpE(primop("+#"), List.of(new VarArg(u), new VarArg(u)), INT, null);
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)),
            new LetE(false, false,
                List.of(new Bind(lb(x, LIFTED),
                    new ConRhs("none", boxId(module),
                        List.of(new LitArg(intLit("7"))), List.of()))),
                new CaseE(new App(x, List.of()), lb(b, LIFTED), polyAlt(),
                    List.of(new Alt("default", null, null, List.of(), arm)))),
            INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(goB))),
        ctors, Map.of(), Map.of(),
        new Interface("e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    Bind postGo = topBind(post, go.key());
    boolean reduced = postGo != null && postGo.rhs() instanceof Closure c
        && c.body() instanceof OpE;
    check("poly satellite inlines into the scrutinee", reduced,
        "case did not reduce to the arm body");
    try {
      Compiled preC = compileDoc(pre, module);
      Compiled postC = compileDoc(post, module);
      checkLoader(preC, "c3-polysat-pre");
      checkLoader(postC, "c3-polysat-post");
      Info preGo = linkInts(preC, module, "go", 1);
      Info postGoI = linkInts(postC, module, "go", 1);
      check("poly satellite pre/post agree", runInts(preGo, 21L) == 42L
          && runInts(postGoI, 21L) == 42L,
          "pre=" + runInts(preGo, 21L) + " post=" + runInts(postGoI, 21L));
    } catch (Throwable e) {
      check("poly satellite end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Regression for the fused census paths: documents with no applicable
   * shape return identically (no allocation churn, zero rewrite stats).
   */
  private static void regressionFastExitIdentity() {
    String module = "C3Fast";
    Ident box = topId("u", module, "box");
    Ident go = topId("u", module, "go");
    Ident h = extId("imp", "ImpLib", "h");
    Ident u = lid("c3f-u");
    Ident a = lid("c3f-a");
    // Application-free: a constructor plus a primop-only entry.
    Doc appFree = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(box, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("7"))), List.of())),
            new Bind(tb(go, INT),
                new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)),
                    new OpE(primop("+#"), List.of(new VarArg(u), new VarArg(u)), INT, null),
                    INT, false))))),
        Map.of(boxId(module).key(), boxCtor(module)), Map.of(), Map.of(),
        new Interface("f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3f3", Map.of()));
    JstgVerify.verify(appFree);
    OptCtx fwdCtx = new OptCtx(true, 4);
    Doc fwdPost = JstgOpt.run(appFree, ForwarderCallThroughPass.NAME, fwdCtx);
    check("forwarder fast exit is identity", fwdPost == appFree
        && fwdCtx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "application-free document must return identically");
    // Call-site-free wrapper shape: a thunk over an external call can
    // never register (thunks are excluded), so the census stays empty.
    Doc thunkSite = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(go, INT),
                new Closure("updatable", "none", List.of(), List.of(),
                    new App(h, List.of(new LitArg(intLit("1")))), INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("03c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(thunkSite);
    OptCtx swiCtx = new OptCtx(true, 4);
    Doc swiPost = JstgOpt.run(thunkSite, SmallWrapperInlinePass.NAME, swiCtx);
    check("wrapper empty census is identity", swiPost == thunkSite
        && swiCtx.statsFor(SmallWrapperInlinePass.NAME).rewrittenSites() == 0L,
        "wrapper-free document must return identically");
    // Case-free for the GRIN candidate scan and the constructor census.
    Doc caseFree = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(go, INT),
                new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
                    new App(h, List.of(new VarArg(a))), INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("13c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(caseFree);
    OptCtx grinCtx = new OptCtx(true, 4);
    Doc grinPost = JstgOpt.run(caseFree, GrinPointsToEvalDevirtPass.NAME, grinCtx);
    check("grin candidate fast exit is identity", grinPost == caseFree
        && grinCtx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites() == 0L,
        "case-free document must return identically");
    OptCtx csCtx = new OptCtx(true, 4);
    Doc csPost = JstgOpt.run(caseFree, ConstructorSpecializePass.NAME, csCtx);
    check("constructor census skip is identity", csPost == caseFree
        && csCtx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() == 0L,
        "case/let-free body must keep its input");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a two-hop forwarder chain still collapses
   * through the fused census walk, retargeting every hop body and the
   * entry site to the external terminus.
   */
  private static void positiveForwarderCensusStillCollapses() {
    String module = "C3Fwd";
    Ident h = extId("imp", "ImpLib", "h");
    Ident g = topId("u", module, "g");
    Ident f = topId("u", module, "f");
    Ident go = topId("u", module, "go");
    Ident x = lid("c3n-x");
    Ident y = lid("c3n-y");
    Ident a = lid("c3n-a");
    Ident v = lid("c3n-v");
    Bind gB = new Bind(tb(g, INT),
        new Closure("reentrant", "dont-care", List.of(), List.of(lb(x, INT)),
            new App(h, List.of(new VarArg(x))), INT, false));
    Bind fB = new Bind(tb(f, INT),
        new Closure("reentrant", "dont-care", List.of(), List.of(lb(y, INT)),
            new App(g, List.of(new VarArg(y))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new CaseE(new App(f, List.of(new VarArg(a))), lb(v, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(f, List.of(new VarArg(v)))))),
            INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(gB, fB, goB))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("23c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("census collapse retargets every hop", countFunTargets(post, f.key()) == 0
        && countFunTargets(post, g.key()) == 0
        && countFunTargets(post, h.key()) == 4,
        "f=" + countFunTargets(post, f.key()) + " g=" + countFunTargets(post, g.key())
            + " h=" + countFunTargets(post, h.key()));
    check("census collapse keeps the forwarder bindings",
        hasTopBind(post, "f") && hasTopBind(post, "g"),
        "forwarder bindings stay for interface references");
  }

  /**
   * Positive ({@code +}): the tick-free twin of the ticked devirt leg
   * keeps executing bit-identically through the pass.
   */
  private static void positiveGrinTickFreeParity() {
    String module = "C3GrinFree";
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    Ident t = topId("u", module, "t");
    Ident two = topId("u", module, "two");
    Ident go = topId("u", module, "go");
    Ident u = lid("c3q-u");
    Ident cb = lid("c3q-cb");
    Ident p = lid("c3q-p");
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)),
            new CaseE(new App(t, List.of()), lb(cb, LIFTED), algAlt(),
                List.of(
                    new Alt("data", boxId(module), null, List.of(lb(p, INT)),
                        new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(u)), INT, null)),
                    new Alt("default", null, null, List.of(), new App(two, List.of())))),
            INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(t, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("7"))), List.of())),
            new Bind(tb(two, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("0"))), List.of())),
            goB))),
        ctors, Map.of(), Map.of(),
        new Interface("33c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, GrinPointsToEvalDevirtPass.NAME, ctx);
    JstgVerify.verify(post);
    Bind postGo = topBind(post, go.key());
    check("tick-free devirt keeps the case", postGo != null
        && postGo.rhs() instanceof Closure c && c.body() instanceof CaseE ce
        && ce.scrut() instanceof ConE,
        "scrutinee must be a direct ConE");
    try {
      Compiled preC = compileDoc(pre, module);
      Compiled postC = compileDoc(post, module);
      checkLoader(preC, "c3-grinfree-pre");
      checkLoader(postC, "c3-grinfree-post");
      Info preGo = linkInts(preC, module, "go", 1);
      Info postGoI = linkInts(postC, module, "go", 1);
      check("tick-free pre/post agree", runInts(preGo, 35L) == 42L
          && runInts(postGoI, 35L) == 42L,
          "pre=" + runInts(preGo, 35L) + " post=" + runInts(postGoI, 35L));
    } catch (Throwable e) {
      check("tick-free end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): an {@code alg} satellite still reduces through
   * the pass, and the wired {@code "default"} pipeline carries the
   * {@code poly} satellite end to end with byte-identical execution.
   */
  private static void positiveConstructorAlgAndDefaultPipeline() {
    String module = "C3AlgSat";
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    Ident go = topId("u", module, "go");
    Ident u = lid("c3s-u");
    Ident x = lid("c3s-x");
    Ident b = lid("c3s-b");
    Ident f = lid("c3s-f");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(x, LIFTED),
            new ConRhs("none", boxId(module),
                List.of(new LitArg(intLit("7"))), List.of()))),
        new CaseE(new App(x, List.of()), lb(b, LIFTED), algAlt(),
            List.of(new Alt("data", boxId(module), null, List.of(lb(f, INT)),
                new OpE(primop("+#"), List.of(new VarArg(f), new VarArg(u)), INT, null)))));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(goB))),
        ctors, Map.of(), Map.of(),
        new Interface("43c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    Bind postGo = topBind(post, go.key());
    check("alg satellite reduces", postGo != null && postGo.rhs() instanceof Closure c
        && c.body() instanceof OpE,
        "satellite plus con-reduce must expose the primop");
    try {
      Compiled preC = compileDoc(pre, module);
      Compiled postC = compileDoc(post, module);
      checkLoader(preC, "c3-algsat-pre");
      checkLoader(postC, "c3-algsat-post");
      Info preGo = linkInts(preC, module, "go", 1);
      Info postGoI = linkInts(postC, module, "go", 1);
      check("alg pre/post agree", runInts(preGo, 35L) == 42L
          && runInts(postGoI, 35L) == 42L,
          "pre=" + runInts(preGo, 35L) + " post=" + runInts(postGoI, 35L));
    } catch (Throwable e) {
      check("alg end-to-end exec", false, String.valueOf(e));
    }
    // The poly-satellite document through the wired default pipeline.
    String pmod = "C3PolyDef";
    Map<String, Constructor> pctors = Map.of(boxId(pmod).key(), boxCtor(pmod));
    Ident pgo = topId("u", pmod, "go");
    Ident pu = lid("c3d-u");
    Ident px = lid("c3d-x");
    Ident pb = lid("c3d-b");
    Expr parm = new OpE(primop("+#"), List.of(new VarArg(pu), new VarArg(pu)), INT, null);
    Bind pgoB = new Bind(tb(pgo, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(pu, INT)),
            new LetE(false, false,
                List.of(new Bind(lb(px, LIFTED),
                    new ConRhs("none", boxId(pmod),
                        List.of(new LitArg(intLit("7"))), List.of()))),
                new CaseE(new App(px, List.of()), lb(pb, LIFTED), polyAlt(),
                    List.of(new Alt("default", null, null, List.of(), parm)))),
            INT, false));
    Doc ppre = new Doc("u", pmod, List.of(),
        List.of(new BindGroup(false, List.of(pgoB))),
        pctors, Map.of(), Map.of(),
        new Interface("53c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(ppre);
    Doc ppost;
    try {
      ppost = JstgOpt.run(ppre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("default pipeline runs", true, "");
    JstgVerify.verify(ppost);
    check("default pipeline carries the poly satellite",
        countAppsOf(ppost, px.key()) == 0, "satellite use must not survive default");
    try {
      Compiled preC = compileDoc(ppre, pmod);
      Compiled postC = compileDoc(ppost, pmod);
      checkLoader(preC, "c3-polydef-pre");
      checkLoader(postC, "c3-polydef-post");
      Info preGo = linkInts(preC, pmod, "go", 1);
      Info postGoI = linkInts(postC, pmod, "go", 1);
      check("default pre/post agree", runInts(preGo, 21L) == 42L
          && runInts(postGoI, 21L) == 42L,
          "pre=" + runInts(preGo, 21L) + " post=" + runInts(postGoI, 21L));
    } catch (Throwable e) {
      check("default end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): a tick-wrapped forwarder body never registers,
   * so the site keeps the local call. Guards the census refactor: the
   * tick refusal is a retained contract, not an accident of the old walk
   * order.
   */
  private static void negativeForwarderTickRefused() {
    String module = "C3FwdTick";
    Ident g = extId("imp", "ImpLib", "g");
    Ident t = topId("u", module, "t");
    Ident go = topId("u", module, "go");
    Ident x = lid("c3t-x");
    Ident a = lid("c3t-a");
    Bind tB = new Bind(tb(t, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new TickE("prof", new App(g, List.of(new VarArg(x)))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(t, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(tB, goB))),
        Map.of(), Map.of(),
        Map.of(g.key(), new External(g, 1, "function", "other", INT, false)),
        new Interface("63c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    check("ticked forwarder never registers", post == pre
        && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
        "tick-wrapped bodies must fail closed");
  }

  /**
   * Negative ({@code -}): mutually delegating wrappers terminate with
   * the back edge intact instead of ping-ponging until a budget trips.
   */
  private static void negativeWrapperMutualCycle() {
    String module = "C3Mutual";
    Ident w1 = topId("u", module, "w1");
    Ident w2 = topId("u", module, "w2");
    Ident go = topId("u", module, "go");
    Ident x = lid("c3m-x");
    Ident y = lid("c3m-y");
    Ident a = lid("c3m-a");
    Bind w1B = new Bind(tb(w1, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(w2, List.of(new VarArg(x))), INT, false));
    Bind w2B = new Bind(tb(w2, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(y, INT)),
            new App(w1, List.of(new VarArg(y))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(w1, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(w1B, w2B, goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("73c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("mutual wrappers terminate with the back edge", rewrote <= 8L
        && countFunTargets(post, w1.key()) + countFunTargets(post, w2.key()) >= 1L,
        "rewrote=" + rewrote);
  }

  /**
   * Regression for the delegation-shape gate in Note [Chained wrapper
   * collapse] in {@link SmallWrapperInlinePass}: {@code w1} delegates to
   * the scrutinizing worker {@code w2} (a case-dispatching body), and the
   * go-site call collapses only the forwarding hop in one sweep. The
   * first hop still inlines (the saturated beta-redex registration
   * proved, scrutiny or not), but the re-drive keeps the nested
   * saturated call to the worker, so the fused call shape survives for
   * downstream passes (the {@code PapForwardSplicePass} default-pipeline
   * shape). Pre-fix the re-drive collapsed the worker too and no
   * {@code w2} call survived. {@code go 21 = (21 +# 21) +# 21 = 63}.
   */
  private static void regressionChainedCollapseStopsAtScrutiny() {
    String module = "C3ScrutStop";
    Ident w2 = topId("u", module, "w2");
    Ident w1 = topId("u", module, "w1");
    Ident go = topId("u", module, "go");
    Ident p = lid("c3s-p");
    Ident q = lid("c3s-q");
    Ident y = lid("c3s-y");
    Ident a = lid("c3s-a");
    Ident s = lid("c3s-s");
    Bind w2B = new Bind(tb(w2, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(q)), INT, null),
                lb(s, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(q)), INT, null)))),
            INT, false));
    Bind w1B = new Bind(tb(w1, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(y, INT)),
            new App(w2, List.of(new VarArg(y), new VarArg(y))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(w1, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(w2B, w1B, goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("chain stops at the scrutinizing worker", matched == 3L, "matched=" + matched);
    check("chain keeps the fused worker call", countFunTargets(post, w1.key()) == 0
        && countFunTargets(post, w2.key()) == 1
        && countFunTargets(pre, w1.key()) == 1
        && countFunTargets(pre, w2.key()) == 1,
        "worker call must survive the sweep exactly once");
    check("chain duplicates no control flow", rewrote == 2L
        && countPrimopTargets(post, "+#") == 4, "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, module);
      Compiled postC = compileDoc(post, module);
      checkLoader(preC, "c3-scrut-pre");
      checkLoader(postC, "c3-scrut-post");
      Info preGo = linkInts(preC, module, "go", 1);
      Info postGo = linkInts(postC, module, "go", 1);
      check("scrutiny chain pre/post agree", runInts(preGo, 21L) == 63L
          && runInts(postGo, 21L) == 63L,
          "pre=" + runInts(preGo, 21L) + " post=" + runInts(postGo, 21L));
    } catch (Throwable e) {
      check("scrutiny chain end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a tick-wrapped delegation link still collapses
   * through the re-drive in one sweep, with its tick preserved exactly
   * once around the fused cascade (the ticked-variant shape in Note
   * [Chained wrapper collapse]). {@code go 21 = 21 +# 21 = 42}.
   */
  private static void positiveTickedDelegationChainCollapses() {
    String module = "C3TickChain";
    Ident w2 = topId("u", module, "w2");
    Ident w1 = topId("u", module, "w1");
    Ident go = topId("u", module, "go");
    Ident x = lid("c3t-x");
    Ident y = lid("c3t-y");
    Ident a = lid("c3t-a");
    Bind w2B = new Bind(tb(w2, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
            INT, false));
    Bind w1B = new Bind(tb(w1, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(y, INT)),
            new TickE("scc", new App(w2, List.of(new VarArg(y)))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(w1, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(w2B, w1B, goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("ticked delegation collapses both hops", matched == 3L
        && countFunTargets(post, w1.key()) == 0
        && countFunTargets(post, w2.key()) == 0,
        "matched=" + matched);
    check("ticked delegation keeps its tick", rewrote == 3L
        && "scc".equals(topBodyTick(post, go.key())),
        "rewrote=" + rewrote);
    // Shape-only: Admission refuses non-prof cost-centre ticks at
    // compile time, so like the ticked devirtualization leg above this
    // leg pins collapse plus tick preservation with verification on
    // both sides, and no execution.
  }

  /**
   * Negative ({@code -}): a nested undersaturated call inside a re-driven
   * copy keeps the call. The saturation gate holds hop by hop, so a
   * partial application never beta-reduces transitively. Shape-only: the
   * surviving program is PAP-valued, as before.
   */
  private static void negativeNestedUndersaturatedKept() {
    String module = "C3UnderSat";
    Ident w2 = topId("u", module, "w2");
    Ident w1 = topId("u", module, "w1");
    Ident go = topId("u", module, "go");
    Ident p = lid("c3u-p");
    Ident q = lid("c3u-q");
    Ident y = lid("c3u-y");
    Ident a = lid("c3u-a");
    Bind w2B = new Bind(tb(w2, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)),
            new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(q)), INT, null),
            INT, false));
    Bind w1B = new Bind(tb(w1, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(y, INT)),
            new App(w2, List.of(new VarArg(y))), INT, false));
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new App(w1, List.of(new VarArg(a))), INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(w2B, w1B, goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3d3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SmallWrapperInlinePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("matched/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    long rewrote = ctx.statsFor(SmallWrapperInlinePass.NAME).counters()
        .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
    check("nested undersaturated call keeps the call", countFunTargets(post, w1.key()) == 0
        && countFunTargets(pre, w2.key()) == 1
        && countFunTargets(post, w2.key()) == 2,
        "partial application must survive");
    check("nested undersaturated rewrites once", matched == 3L && rewrote == 1L,
        "matched=" + matched + " rewrote=" + rewrote);
  }

  /**
   * Negative ({@code -}): a tick-wrapped unknown scrutinee never
   * devirtualizes, even though the tick peeler runs first.
   */
  private static void negativeGrinUnknownTicked() {
    String module = "C3GrinUnk";
    Ident go = topId("u", module, "go");
    Ident u = lid("c3u-u");
    Ident b = lid("c3u-b");
    Bind goB = new Bind(tb(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, LIFTED)),
            new CaseE(new TickE("scc", new App(u, List.of())), lb(b, LIFTED), algAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new LitE(intLit("0"))))),
            INT, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(goB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("83c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, GrinPointsToEvalDevirtPass.NAME, ctx);
    check("ticked unknown never devirtualizes", post == pre
        && ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites() == 0L,
        "unknown scrutinees stay opaque under ticks");
  }

  /**
   * Negative ({@code -}): a used {@code poly} binder never reduces, and
   * an over-budget case-float still refuses with the document unchanged.
   */
  private static void negativePolyUsedBinderAndCopyBudget() {
    String module = "C3PolyNeg";
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    Ident t = topId("u", module, "t");
    Ident go = topId("u", module, "go");
    Ident dum = lid("c3n-dum");
    Ident b = lid("c3n-b");
    Bind goB = new Bind(tb(go, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(dum, LIFTED)),
            new CaseE(new App(t, List.of()), lb(b, LIFTED), polyAlt(),
                List.of(new Alt("default", null, null, List.of(), new App(b, List.of())))),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(t, LIFTED),
                new ConRhs("none", boxId(module),
                    List.of(new LitArg(intLit("7"))), List.of())),
            goB))),
        ctors, Map.of(), Map.of(),
        new Interface("93c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    check("used poly binder never reduces", post == pre
        && ctx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() == 0L,
        "a used binder must keep its case");
    // Copy budget: three outer arms over a four-arm inner case is twelve
    // copies, past the eight-copy budget, so the float refuses.
    String fmod = "C3CopyBudget";
    Ident w = lid("c3k-w");
    Ident go2 = topId("u", fmod, "go2");
    Ident e = lid("c3k-e");
    Ident ob = lid("c3k-ob");
    Ident ib = lid("c3k-ib");
    List<Alt> innerAlts = new ArrayList<>();
    for (int i = 0; i < 4; i++) {
      Ident ci = conIdent("u", fmod, "C" + i);
      innerAlts.add(new Alt("data", ci, null, List.of(),
          new ConE(boxId(fmod), List.of(new LitArg(intLit("1"))), List.of(INT))));
    }
    Map<String, Constructor> fctors = new LinkedHashMap<>();
    fctors.put(boxId(fmod).key(), boxCtor(fmod));
    for (int i = 0; i < 4; i++) {
      Ident ci = conIdent("u", fmod, "C" + i);
      fctors.put(ci.key(), new Constructor(ci, null, i, 0, List.of(), null));
    }
    Ident o0 = conIdent("u", fmod, "O0");
    Ident o1 = conIdent("u", fmod, "O1");
    Ident o2 = conIdent("u", fmod, "O2");
    fctors.put(o0.key(), new Constructor(o0, null, 10, 0, List.of(), null));
    fctors.put(o1.key(), new Constructor(o1, null, 11, 0, List.of(), null));
    fctors.put(o2.key(), new Constructor(o2, null, 12, 0, List.of(), null));
    Expr innerCase = new CaseE(new App(w, List.of()), lb(ib, LIFTED), algAlt(),
        List.copyOf(innerAlts));
    List<Alt> outerAlts = List.of(
        new Alt("data", o0, null, List.of(), innerCase),
        new Alt("data", o1, null, List.of(), innerCase),
        new Alt("data", o2, null, List.of(), innerCase));
    Bind go2B = new Bind(tb(go2, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(e, LIFTED), lb(w, LIFTED)),
            new CaseE(innerCase, lb(ob, LIFTED), algAlt(), outerAlts),
            LIFTED, false));
    Doc fpre = new Doc("u", fmod, List.of(),
        List.of(new BindGroup(false, List.of(go2B))),
        Map.copyOf(fctors), Map.of(), Map.of(),
        new Interface("a3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(fpre);
    OptCtx fctx = new OptCtx(true, 4);
    Doc fpost = JstgOpt.run(fpre, ConstructorSpecializePass.NAME, fctx);
    check("copy budget refuses the float", fpost == fpre
        && fctx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() == 0L,
        "twelve copies must fail closed");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    String module = "C3None";
    Ident go = topId("u", module, "go");
    Ident a = lid("c3z-a");
    Ident h = extId("imp", "ImpLib", "h");
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(go, INT),
                new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
                    new App(h, List.of(new VarArg(a))), INT, false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("b3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** The four pass names resolve through the driver to the wired passes. */
  private static void testForNamesWired() {
    check("fornames resolve",
        JstgOpt.forName("constructor-specialize") instanceof ConstructorSpecializePass
            && JstgOpt.forName("grin-points-to-eval-devirt")
                instanceof GrinPointsToEvalDevirtPass
            && JstgOpt.forName("small-wrapper-inline") instanceof SmallWrapperInlinePass
            && JstgOpt.forName("forwarder-call-through")
                instanceof ForwarderCallThroughPass,
        "all four pass names must resolve");
  }

  // ------------------------------------------------------------ inspection

  private static Bind topBind(Doc doc, String key) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.binder().id().key().equals(key)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  /** Tick name directly wrapping the named top-level binding's body, or null. */
  private static String topBodyTick(Doc doc, String key) {
    Bind b = topBind(doc, key);
    if (b != null && b.rhs() instanceof Closure cl && cl.body() instanceof TickE t) {
      return t.tick();
    }
    return null;
  }

  private static boolean hasTopBind(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static int countFunTargets(Doc doc, String key) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          n += countInBind(b, key);
        }
      }
    }
    return n;
  }

  private static int countInBind(Bind b, String key) {
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      return countInExpr(cl.body(), key);
    }
    return 0;
  }

  private static int countInExpr(Expr e, String key) {
    if (e instanceof App a) {
      return a.fun().key().equals(key) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = c.scrut() == null ? 0 : countInExpr(c.scrut(), key);
      for (Alt alt : c.alts()) {
        n += countInExpr(alt.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += countInBind(b, key);
      }
      return n + countInExpr(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countInExpr(t.body(), key);
    }
    return 0;
  }

  private static int countAppsOf(Doc doc, String key) {
    return countFunTargets(doc, key);
  }

  private static int countPrimopTargets(Doc doc, String name) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n += countPrimopInExpr(cl.body(), name);
          }
        }
      }
    }
    return n;
  }

  private static int countPrimopInExpr(Expr e, String name) {
    if (e instanceof OpE o) {
      return name.equals(o.op().name()) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = c.scrut() == null ? 0 : countPrimopInExpr(c.scrut(), name);
      for (Alt alt : c.alts()) {
        n += countPrimopInExpr(alt.rhs(), name);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countPrimopInExpr(cl.body(), name);
        }
      }
      return n + countPrimopInExpr(l.body(), name);
    }
    if (e instanceof TickE t) {
      return countPrimopInExpr(t.body(), name);
    }
    return 0;
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
      return;
    }
    check("loader-" + what, true, "");
  }

  private static Info linkInts(Compiled c, String module, String entry, int arity)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    List<String> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add("int");
    }
    return new Linker(files).link(module, entry, arity, args, List.of("int"));
  }

  private static long runInts(Info entry, long... words) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
