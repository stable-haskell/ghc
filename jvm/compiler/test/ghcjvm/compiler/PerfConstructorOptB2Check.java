// SPDX-License-Identifier: Apache-2.0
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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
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
 * Perf-parity B2 check: general JSTG constructor specialization, forwarder
 * call-through, and demand thunk elision
 * ({@code constructor-specialize}, {@code forwarder-call-through},
 * {@code demand-thunk-elision}, {@code grin-points-to-eval-devirt}).
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a three-hop forwarder chain collapses every site to
 *       the external terminus; a {@code poly} single-default case over a
 *       known boxed constructor reduces; a strict-argument thunk used in
 *       one arm of a multi-arm case is forced at that arm's call site
 *       (thunk bind dropped); and a nested case over a case binder whose
 *       scrutinee devirtualized to a known constructor devirtualizes too
 *       (worker/wrapper unpacking and projection forwarding).</li>
 *   <li>Positive ({@code +}): a mixed-representation constructor reduces
 *       under a {@code poly} case; a diverging strict-argument thunk used
 *       in one arm is forced locally with the other arms untouched;
 *       under-saturated forwarder sites (partial applications) keep the
 *       local call while saturated sites collapse; every rewritten module
 *       passes {@link Loader#check} with byte-identical linked
 *       evaluation.</li>
 *   <li>Negative ({@code -}): a bottom thunk at a lazy position is never
 *       speculatively forced; an unknown (formal) scrutinee never
 *       devirtualizes, even nested; a mismatched data arm stays opaque; a
 *       satellite captured by a closure is never inlined; and a
 *       {@code poly} case whose binder is used never reduces.</li>
 * </ul>
 */
public final class PerfConstructorOptB2Check {
  private PerfConstructorOptB2Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionForwarderThreeHop();
    regressionForwarderNestedScope();
    regressionPolyConReduce();
    regressionStrictArgArm();
    regressionGrinCaseBinder();
    positiveMixedRepAndDivergentArm();
    positivePapBypassed();
    negativeBottomLazyStays();
    negativeGrinUnknownAndMismatch();
    negativeEscapedSatelliteAndUsedBinder();
    testForNamesWired();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-constructor-opt-b2-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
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

  /** One forwarder chain link: {@code self x = target x}. */
  private static Closure linkTo(Ident x, Ident target) {
    return new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(target, List.of(new VarArg(x))),
        INT, false);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType polyAlt() {
    return new AltType("poly", 0, null, null);
  }

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  // ------------------------------------------------------------- forwarder

  /**
   * Callee library: {@code h x = x +# 1} on unboxed ints, keyed by the
   * exact import identity so cross-module resolution matches on both sides.
   */
  private static Doc buildIncCalleeDoc(Ident h) {
    String unit = "imp";
    String mod = "ImpLib";
    Ident x = lid("x");
    Expr body = new OpE(primop("+#"),
        List.of(new VarArg(x), new VarArg(x)), INT, null);
    Bind hb = new Bind(new Binder(h, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            body, INT, false));
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(hb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Regression: the three-hop chain {@code f x = g1 x}, {@code g1 x = g2
   * x}, {@code g2 x = h x} ({@code h} external) collapses every saturated
   * site -- both chain-link bodies and both entry call sites -- to the
   * external terminus, while all three forwarder bindings stay in place.
   */
  private static void regressionForwarderThreeHop() {
    String unit = "main";
    String mod = "B2Chain";
    Ident h = extId("imp", "ImpLib", "h");
    Ident g2 = topId(unit, mod, "g2");
    Ident g1 = topId(unit, mod, "g1");
    Ident f = topId(unit, mod, "f");
    Ident bench = topId(unit, mod, "bench");
    Ident x = lid("x");
    Ident a = lid("a");
    Ident w = lid("w");
    Ident v = lid("v");
    Expr inner = new App(f, List.of(new VarArg(a)));
    Expr nested = new LetE(false, false,
        List.of(new Bind(new Binder(w, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), inner, INT, false))),
        new App(f, List.of(new VarArg(w))));
    Expr benchBody = new CaseE(new App(f, List.of(new VarArg(a))),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), nested)));
    // The chain links: f x = g1 x, g1 x = g2 x, g2 x = h x.
    List<Bind> binds = List.of(
        new Bind(new Binder(g2, INT, true), linkTo(x, h)),
        new Bind(new Binder(g1, INT, true), linkTo(x, g2)),
        new Bind(new Binder(f, INT, true), linkTo(x, g1)),
        new Bind(new Binder(bench, INT, true), new Closure("reentrant", "none",
            List.of(), List.of(new Binder(a, INT, false)), benchBody, INT, false)));
    Map<String, External> exts =
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false));
    Doc pre = new Doc(unit, mod, List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), exts,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("matched/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    long rewrote = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    check("b2: three-hop registers every chain link", matched == 3L, "matched=" + matched);
    check("b2: three-hop collapses links and sites", rewrote == 5L, "rewrote=" + rewrote);
    check("b2: three-hop keeps every forwarder binding",
        hasTopBind(post, "f") && hasTopBind(post, "g1") && hasTopBind(post, "g2")
            && hasTopBind(post, "bench"),
        "a binding was dropped");
    check("b2: three-hop retargets every site to the terminus",
        countFunTargets(post, h.key()) == 6
            && countFunTargets(post, topKey(unit, mod, "f")) == 0
            && countFunTargets(post, topKey(unit, mod, "g1")) == 0
            && countFunTargets(post, topKey(unit, mod, "g2")) == 0,
        "chain sites not fully retargeted");
    try {
      Compiled preC = compileDoc(pre, "ImpLib", buildIncCalleeDoc(h));
      Compiled postC = compileDoc(post, "ImpLib", buildIncCalleeDoc(h));
      checkLoader(preC, "b2-threehop-pre");
      checkLoader(postC, "b2-threehop-post");
      // bench(21): w = f(21) = 42, then f(w) = 84.
      long preV = runEntry1(preC, preC.callee(), mod, "bench", 21L);
      long postV = runEntry1(postC, postC.callee(), mod, "bench", 21L);
      check("b2: three-hop pre executes", preV == 84L, "got " + preV);
      check("b2: three-hop parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("b2: three-hop end-to-end", false, String.valueOf(e));
    }
  }

  /**
   * Regression for Note [Progressive non-recursive shadowing]: in the
   * non-recursive group {@code let u = f a, sh = ...} the earlier
   * right-hand side sees the outer forwarder {@code f} (the later
   * same-keyed bind is invisible to it), so the {@code u} site collapses
   * to the external target while the body call keeps the local shadow.
   * The old all-up-front discipline suppressed the {@code u} rewrite.
   */
  private static void regressionForwarderNestedScope() {
    String unit = "main";
    String mod = "B2Scope";
    Ident e = extId("imp", "ImpLib", "e");
    Ident f = topId(unit, mod, "f");
    Ident go = topId(unit, mod, "go");
    Ident x = lid("x");
    Ident a = lid("a");
    Ident u = lid("u");
    Ident v = lid("v");
    // sh reuses the forwarder key (nested shadowing bind, like the
    // shadowing case-binder precedent); it is a plain strict function.
    Closure fwd = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, INT, false)), new App(e, List.of(new VarArg(x))),
        INT, false);
    Closure shCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
        INT, false);
    Bind uBind = new Bind(new Binder(u, INT, false),
        new Closure("updatable", "none", List.of(a), List.of(),
            new App(f, List.of(new VarArg(a))), INT, false));
    // A local binder sharing the forwarder key: same scope key (so it
    // shadows), but a local identity (so code generation treats it as a
    // nested closure, like the shadowing case-binder precedent).
    Ident shId = new Ident(f.key(), "binding", null, null, "v", "f", null, 50);
    Bind shBind = new Bind(new Binder(shId, INT, false), shCl);
    Expr body = new CaseE(new App(u, List.of()), new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(f, List.of(new VarArg(a))))));
    Bind goBind = new Bind(new Binder(go, INT, true), new Closure("reentrant", "none",
        List.of(), List.of(new Binder(a, INT, false)),
        new LetE(false, false, List.of(uBind, shBind), body), INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(f, INT, true), fwd), goBind))),
        Map.of(), Map.of(),
        Map.of(e.key(), new External(e, 1, "function", "other", INT, false)),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: progressive scope collapses the early rhs",
        countFunTargets(post, e.key()) == 2, "early rhs not retargeted");
    check("b2: progressive scope keeps the shadowed body call",
        countFunTargets(post, f.key()) == 1, "shadowed call must stay local");
    // No execution leg: the nested bind deliberately reuses the top-level
    // forwarder key (that is what shadowing means here), and Codegen keys
    // emitted methods by binder key, so the duplicate-key document is a
    // scope/optimizer fixture only. Runtime parity for the same pass and
    // mechanism is pinned by the three-hop leg above.
  }

  // ---------------------------------------------------------- constructor

  private static Ident pairCId(String module) {
    return conIdent("u", module, "PairC");
  }

  private static Constructor pairCCtor(String module) {
    return new Constructor(pairCId(module), null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED),
        null);
  }

  /**
   * Regression for Note [Poly single-default con-reduce]: {@code case (Con
   * PairC ..) of _ -> E} reduces to {@code E} when the binder is unused.
   * The old {@code alg}-only gate left every {@code poly} case untouched.
   */
  private static void regressionPolyConReduce() {
    String module = "B2Poly";
    Map<String, Constructor> ctors =
        Map.of(intBoxId().key(), intBoxCtor(), pairCId(module).key(), pairCCtor(module));
    Ident one = topId("u", module, "one");
    Ident two = topId("u", module, "two");
    Ident run = topId("u", module, "run");
    Ident z = lid("b2p-z");
    Ident b = lid("b2p-b");
    Expr scrut = new ConE(pairCId(module),
        List.of(new VarArg(one), new VarArg(two)),
        List.of(LIFTED, LIFTED));
    Expr rhs = new ConE(intBoxId(), List.of(new LitArg(intLit("9"))), List.of(INT));
    Bind runBind = new Bind(new Binder(run, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(z, LIFTED, false)),
            new CaseE(scrut, new Binder(b, LIFTED, false), polyAlt(),
                List.of(new Alt("default", null, null, List.of(), rhs))),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(one, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))),
                    List.of())),
            new Bind(new Binder(two, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))),
                    List.of())),
            runBind))),
        ctors, Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(ConstructorSpecializePass.NAME).counters()
        .getOrDefault("rewrote/" + ConstructorSpecializePass.CON_REDUCE, 0L);
    check("b2: poly single-default reduces", rewrote >= 1L, "rewrote=" + rewrote);
    Bind postRun = topBind(post, run.key());
    check("b2: poly case disappears",
        postRun != null && postRun.rhs() instanceof Closure c && c.body() instanceof ConE,
        "case not reduced");
    try {
      Compiled preC = compileLifted(pre);
      Compiled postC = compileLifted(post);
      checkLoader(preC, "b2-poly-pre");
      checkLoader(postC, "b2-poly-post");
      long preV = runLifted(preC, module, "run", intCon(0));
      long postV = runLifted(postC, module, "run", intCon(0));
      check("b2: poly pre evaluates", preV == 9L, "got=" + preV);
      check("b2: poly parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("b2: poly end-to-end", false, String.valueOf(e));
    }
  }

  // -------------------------------------------------------------- demand

  private static Ident t1Id(String module) {
    return conIdent("u", module, "T1");
  }

  private static Ident t2Id(String module) {
    return conIdent("u", module, "T2");
  }

  private static Ident fId(String module) {
    return conIdent("u", module, "F");
  }

  private static Map<String, Constructor> boolCtors(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId().key(), intBoxCtor());
    ctors.put(t1Id(module).key(), new Constructor(t1Id(module), null, 1, 0, List.of(), null));
    ctors.put(t2Id(module).key(), new Constructor(t2Id(module), null, 2, 0, List.of(), null));
    ctors.put(fId(module).key(), new Constructor(fId(module), null, 3, 0, List.of(), null));
    return Map.copyOf(ctors);
  }

  private static Con nullaryCon(String tycon, int tag) {
    return Con.make(Info.constructor(tycon, tag, new byte[0]), new long[0], new Object[0]);
  }

  /**
   * Regression for Note [Arm-position strict calls]: a single-use thunk at
   * a strict argument position inside one arm of a multi-arm case is forced
   * at that arm's call site and the {@code let} disappears. The old spine
   * gate admitted only spine positions, so every arm use stayed a thunk.
   */
  private static void regressionStrictArgArm() {
    String module = "B2Arm";
    Map<String, Constructor> ctors = boolCtors(module);
    Ident f = topId("u", module, "forceFirst");
    Ident run = topId("u", module, "run");
    Ident x = lid("b2a-x");
    Ident xb = lid("b2a-xb");
    Ident t = lid("b2a-t");
    Ident z = lid("b2a-z");
    Ident w = lid("b2a-w");
    Ident wb = lid("b2a-wb");
    // forceFirst x = case x of { _ -> x }: entry-strict in x.
    Bind fBind = new Bind(new Binder(f, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, LIFTED, false)),
            new CaseE(new App(x, List.of()), new Binder(xb, LIFTED, false), algAlt(),
                List.of(new Alt("default", null, null, List.of(), new App(x, List.of())))),
            LIFTED, false));
    Expr armT1 = new App(f, List.of(new VarArg(t)));
    Expr armT2 = new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT));
    Expr armF = new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT));
    Expr dispatch = new CaseE(new App(w, List.of()), new Binder(wb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", t1Id(module), null, List.of(), armT1),
            new Alt("data", t2Id(module), null, List.of(), armT2),
            new Alt("data", fId(module), null, List.of(), armF)));
    Bind runBind = new Bind(new Binder(run, LIFTED, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(z, LIFTED, false), new Binder(w, LIFTED, false)),
            new LetE(false, false,
                List.of(new Bind(new Binder(t, LIFTED, false),
                    new Closure("updatable", "none", List.of(), List.of(),
                        new ConE(intBoxId(), List.of(new LitArg(intLit("5"))),
                            List.of(INT)),
                        LIFTED, false))),
                dispatch),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(fBind, runBind))),
        ctors, Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandThunkElisionPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(DemandThunkElisionPass.NAME).counters()
        .getOrDefault("rewrote/" + DemandThunkElisionPass.STRICT_CALL_ARG, 0L);
    check("b2: arm-position strict call rewrites", rewrote >= 1L, "rewrote=" + rewrote);
    Bind postRun = topBind(post, run.key());
    check("b2: arm-position strict call drops the thunk",
        postRun != null && postRun.rhs() instanceof Closure c && !hasUpdatableBind(c.body(),
            t.key()),
        "t still updatable");
    try {
      Compiled preC = compileLifted(pre);
      Compiled postC = compileLifted(post);
      checkLoader(preC, "b2-arm-pre");
      checkLoader(postC, "b2-arm-post");
      Info preInfo = linkLifted(preC, module, "run", 2);
      Info postInfo = linkLifted(postC, module, "run", 2);
      long preT1 = runLifted2(preInfo, intCon(0), nullaryCon("T1", 1));
      long postT1 = runLifted2(postInfo, intCon(0), nullaryCon("T1", 1));
      long preF = runLifted2(preInfo, intCon(0), nullaryCon("F", 3));
      long postF = runLifted2(postInfo, intCon(0), nullaryCon("F", 3));
      check("b2: arm pre evaluates the strict arm", preT1 == 5L, "got=" + preT1);
      check("b2: arm pre evaluates the lazy arm", preF == 0L, "got=" + preF);
      check("b2: arm parity on both arms", postT1 == preT1 && postF == preF,
          "postT1=" + postT1 + " postF=" + postF);
    } catch (Throwable e) {
      check("b2: arm end-to-end", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- grin

  private static Doc grinDoc(String module, List<Bind> binds,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)),
        ctors, Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  private static Bind conBind(Ident id, Ident con, List<Arg> args) {
    return new Bind(new Binder(id, LIFTED, true),
        new ConRhs("none", con, args, List.of()));
  }

  /**
   * Regression for Note [Case-binder known-value propagation]: the outer
   * case over a known constructor devirtualizes, and the nested case over
   * the case binder devirtualizes too -- the worker/wrapper unpacking and
   * projection-forwarding direction. Before, the binder stayed shadowed
   * (unknown) and the inner site never rewrote.
   */
  private static void regressionGrinCaseBinder() {
    String module = "B2Grin";
    Map<String, Constructor> ctors =
        Map.of(intBoxId().key(), intBoxCtor(), pairCId(module).key(), pairCCtor(module));
    Ident one = topId("u", module, "one");
    Ident two = topId("u", module, "two");
    Ident t = topId("u", module, "t");
    Ident run = topId("u", module, "run");
    Ident dum = lid("b2g-dum");
    Ident a = lid("b2g-a");
    Ident b = lid("b2g-b");
    Ident cb = lid("b2g-cb");
    Ident p = lid("b2g-p");
    Ident q = lid("b2g-q");
    Ident cb2 = lid("b2g-cb2");
    // The nested case goes over the outer case binder: pre-pass the binder
    // is shadowed (unknown), post-devirt it names the known pair.
    Expr inner = new CaseE(new App(cb, List.of()), new Binder(cb2, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", pairCId(module), null,
                List.of(new Binder(p, LIFTED, false), new Binder(q, LIFTED, false)),
                new App(p, List.of())),
            new Alt("default", null, null, List.of(), new App(two, List.of()))));
    Bind runBind = new Bind(new Binder(run, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(dum, LIFTED, false)),
            new CaseE(new App(t, List.of()), new Binder(cb, LIFTED, false), algAlt(),
                List.of(
                    new Alt("data", pairCId(module), null,
                        List.of(new Binder(a, LIFTED, false), new Binder(b, LIFTED, false)),
                        inner),
                    new Alt("default", null, null, List.of(), new App(two, List.of())))),
            LIFTED, false));
    Doc pre = grinDoc(module,
        List.of(
            new Bind(new Binder(one, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))),
                    List.of())),
            new Bind(new Binder(two, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))),
                    List.of())),
            conBind(t, pairCId(module), List.of(new VarArg(one), new VarArg(two))),
            runBind),
        ctors);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx();
    Doc post = JstgOpt.runPasses(pre, List.of(new GrinPointsToEvalDevirtPass()), ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).counters()
        .getOrDefault("rewrote/" + GrinPointsToEvalDevirtPass.CASE_KNOWN_CON, 0L);
    check("b2: grin devirtualizes outer and inner cases", rewrote == 2L,
        "rewrote=" + rewrote);
    Bind postRun = topBind(post, run.key());
    boolean innerIsCon = false;
    if (postRun != null && postRun.rhs() instanceof Closure c
        && c.body() instanceof CaseE outer && outer.scrut() instanceof ConE
        && outer.alts().get(0).rhs() instanceof CaseE nested
        && nested.scrut() instanceof ConE) {
      innerIsCon = true;
    }
    check("b2: grin nested scrutinee is a direct ConE", innerIsCon, "no nested ConE");
    try {
      Compiled preC = compileLifted(pre);
      Compiled postC = compileLifted(post);
      checkLoader(preC, "b2-grin-pre");
      checkLoader(postC, "b2-grin-post");
      long preV = runLifted(preC, module, "run", intCon(0));
      long postV = runLifted(postC, module, "run", intCon(0));
      check("b2: grin pre evaluates", preV == 1L, "got=" + preV);
      check("b2: grin parity", postV == preV, "pre=" + preV + " post=" + postV);
    } catch (Throwable e) {
      check("b2: grin end-to-end", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------ positive

  /**
   * Positive ({@code +}): a mixed-representation constructor reduces under
   * a {@code poly} case; a diverging strict-argument thunk used in one arm
   * of a multi-arm case is forced locally at that arm (the other arms
   * never touch it); an under-saturated forwarder site keeps the local
   * call while the saturated site collapses.
   */
  private static void positiveMixedRepAndDivergentArm() {
    // Mixed-rep constructor: one lifted field plus one unboxed-int field.
    String module = "B2Mix";
    Ident pairM = conIdent("u", module, "PairM");
    Constructor pairMCtor =
        new Constructor(pairM, null, 4, 2, List.of(Rep.LIFTED, Rep.INT), null);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId().key(), intBoxCtor());
    ctors.put(pairM.key(), pairMCtor);
    Ident one = topId("u", module, "one");
    Ident run = topId("u", module, "run");
    Ident z = lid("b2m-z");
    Ident b = lid("b2m-b");
    Expr scrut = new ConE(pairM,
        List.of(new VarArg(one), new LitArg(intLit("7"))), List.of(LIFTED, INT));
    Expr rhs = new ConE(intBoxId(), List.of(new LitArg(intLit("9"))), List.of(INT));
    Bind runBind = new Bind(new Binder(run, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(z, LIFTED, false)),
            new CaseE(scrut, new Binder(b, LIFTED, false), polyAlt(),
                List.of(new Alt("default", null, null, List.of(), rhs))),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(one, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))),
                    List.of())),
            runBind))),
        Map.copyOf(ctors), Map.of(), Map.of(),
        new Interface("11111111111111111111111111111111", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: positive mixed-rep poly reduces",
        ctx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() >= 1L,
        ctx.statsFor(ConstructorSpecializePass.NAME).toString());
    try {
      Compiled preC = compileLifted(pre);
      Compiled postC = compileLifted(post);
      checkLoader(preC, "b2-mix-pre");
      checkLoader(postC, "b2-mix-post");
      long postV = runLifted(postC, module, "run", intCon(0));
      check("b2: positive mixed-rep evaluates", postV == 9L, "got=" + postV);
    } catch (Throwable e) {
      check("b2: positive mixed-rep end-to-end", false, String.valueOf(e));
    }

    // Diverging strict argument used in exactly one arm: forced locally,
    // sibling arms untouched and still lazy.
    String dmod = "B2Div";
    Map<String, Constructor> dctors = boolCtors(dmod);
    Ident f = topId("u", dmod, "forceFirst");
    Ident loopF = topId("u", dmod, "loopForever");
    Ident drun = topId("u", dmod, "run");
    Ident x = lid("b2d-x");
    Ident xb = lid("b2d-xb");
    Ident w = lid("b2d-w");
    Ident t = lid("b2d-t");
    Ident zz = lid("b2d-z");
    Ident ww = lid("b2d-w");
    Ident wb = lid("b2d-wb");
    Bind loopBind = new Bind(new Binder(loopF, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(w, LIFTED, false)),
            new App(loopF, List.of(new VarArg(w))), LIFTED, false));
    Bind fBind = new Bind(new Binder(f, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, LIFTED, false)),
            new CaseE(new App(x, List.of()), new Binder(xb, LIFTED, false), algAlt(),
                List.of(new Alt("default", null, null, List.of(), new App(x, List.of())))),
            LIFTED, false));
    Expr dispatch = new CaseE(new App(ww, List.of()), new Binder(wb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", t1Id(dmod), null, List.of(),
                new App(f, List.of(new VarArg(t)))),
            new Alt("data", t2Id(dmod), null, List.of(),
                new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT))),
            new Alt("data", fId(dmod), null, List.of(),
                new ConE(intBoxId(), List.of(new LitArg(intLit("0"))), List.of(INT)))));
    Bind drunBind = new Bind(new Binder(drun, LIFTED, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(zz, LIFTED, false), new Binder(ww, LIFTED, false)),
            new LetE(false, false,
                List.of(new Bind(new Binder(t, LIFTED, false),
                    new Closure("updatable", "none", List.of(zz), List.of(),
                        new App(loopF, List.of(new VarArg(zz))), LIFTED, false))),
                dispatch),
            LIFTED, false));
    Doc dpre = new Doc("u", dmod, List.of(),
        List.of(new BindGroup(true, List.of(loopBind, fBind, drunBind))),
        dctors, Map.of(), Map.of(),
        new Interface("22222222222222222222222222222222", Map.of()));
    JstgVerify.verify(dpre);
    OptCtx dctx = new OptCtx(true, 4);
    Doc dpost = JstgOpt.run(dpre, DemandThunkElisionPass.NAME, dctx);
    JstgVerify.verify(dpost);
    check("b2: positive divergent arm-position strict call rewrites",
        dctx.statsFor(DemandThunkElisionPass.NAME).counters()
            .getOrDefault("rewrote/" + DemandThunkElisionPass.STRICT_CALL_ARG, 0L) >= 1L,
        dctx.statsFor(DemandThunkElisionPass.NAME).toString());
    try {
      Compiled dpreC = compileLifted(dpre);
      Compiled dpostC = compileLifted(dpost);
      checkLoader(dpreC, "b2-div-pre");
      checkLoader(dpostC, "b2-div-post");
      // Only the untouched arms run: T2 and F never force the loop.
      Info dpostInfo = linkLifted(dpostC, dmod, "run", 2);
      long vT2 = runLifted2(dpostInfo, intCon(0), nullaryCon("T2", 2));
      long vF = runLifted2(dpostInfo, intCon(0), nullaryCon("F", 3));
      check("b2: positive divergent sibling arms stay lazy", vT2 == 0L && vF == 0L,
          "vT2=" + vT2 + " vF=" + vF);
    } catch (Throwable e) {
      check("b2: positive divergent end-to-end", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): an under-saturated forwarder site (a partial
   * application) keeps the local call while the saturated site collapses.
   */
  private static void positivePapBypassed() {
    String unit = "main";
    String mod = "B2Pap";
    Ident k = extId("imp", "ImpLib", "k2");
    Ident h = topId(unit, mod, "h");
    Ident go = topId(unit, mod, "go");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident a = lid("a");
    Ident v = lid("v");
    Closure hCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new App(k, List.of(new VarArg(x), new VarArg(y))), INT, false);
    Expr under = new App(h, List.of(new VarArg(a)));
    Expr full = new App(h, List.of(new VarArg(a), new VarArg(a)));
    Expr body = new CaseE(under, new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), full)));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(h, INT, true), hCl),
            new Bind(new Binder(go, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k.key(), new External(k, 2, "function", "other", INT, false)),
        new Interface("33333333333333333333333333333333", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: positive saturated site collapses", countFunTargets(post, k.key()) == 2,
        "saturated site must collapse");
    check("b2: positive pap site keeps the local call",
        countFunTargets(post, h.key()) == 1, "pap site must not collapse");
  }

  // ------------------------------------------------------------ negative

  /**
   * Negative ({@code -}): a bottom thunk at a lazy position is never
   * speculatively forced, even when it sits in a case arm: the document
   * is unchanged and the untaken arms still evaluate without divergence.
   */
  private static void negativeBottomLazyStays() {
    String module = "B2Bot";
    Map<String, Constructor> ctors = boolCtors(module);
    Ident loopF = topId("u", module, "loopForever");
    Ident g = topId("u", module, "constOne");
    Ident run = topId("u", module, "run");
    Ident w = lid("b2b-w");
    Ident x = lid("b2b-x");
    Ident t = lid("b2b-t");
    Ident z = lid("b2b-z");
    Ident ww = lid("b2b-ww");
    Ident wb = lid("b2b-wb");
    Bind loopBind = new Bind(new Binder(loopF, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(w, LIFTED, false)),
            new App(loopF, List.of(new VarArg(w))), LIFTED, false));
    Bind gBind = new Bind(new Binder(g, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, LIFTED, false)),
            new ConE(intBoxId(), List.of(new LitArg(intLit("1"))), List.of(INT)),
            LIFTED, false));
    Expr dispatch = new CaseE(new App(ww, List.of()), new Binder(wb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", t1Id(module), null, List.of(),
                new App(g, List.of(new VarArg(t)))),
            new Alt("data", fId(module), null, List.of(),
                new ConE(intBoxId(), List.of(new LitArg(intLit("7"))), List.of(INT)))));
    Bind runBind = new Bind(new Binder(run, LIFTED, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(z, LIFTED, false), new Binder(ww, LIFTED, false)),
            new LetE(false, false,
                List.of(new Bind(new Binder(t, LIFTED, false),
                    new Closure("updatable", "none", List.of(z), List.of(),
                        new App(loopF, List.of(new VarArg(z))), LIFTED, false))),
                dispatch),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(loopBind, gBind, runBind))),
        ctors, Map.of(), Map.of(),
        new Interface("44444444444444444444444444444444", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandThunkElisionPass.NAME, ctx);
    check("b2: negative lazy bottom never rewrites", post == pre, "document changed");
    check("b2: negative lazy bottom records nothing",
        ctx.statsFor(DemandThunkElisionPass.NAME).matchedSites() == 0
            && ctx.statsFor(DemandThunkElisionPass.NAME).rewrittenSites() == 0,
        ctx.statsFor(DemandThunkElisionPass.NAME).toString());
    try {
      Compiled preC = compileLifted(pre);
      checkLoader(preC, "b2-bottom-pre");
      Info info = linkLifted(preC, module, "run", 2);
      long v = runLifted2(info, intCon(0), nullaryCon("F", 3));
      check("b2: negative lazy bottom returns without forcing", v == 7L, "got=" + v);
    } catch (Throwable e) {
      check("b2: negative lazy bottom end-to-end", false, String.valueOf(e));
    }
  }

  /**
   * Negative ({@code -}): an unknown (formal) scrutinee never
   * devirtualizes, even for a nested case over its case binder; a
   * mismatched data arm stays opaque while the matching arm still
   * devirtualizes.
   */
  private static void negativeGrinUnknownAndMismatch() {
    String module = "B2GrinNeg";
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId().key(), intBoxCtor());
    ctors.put(pairCId(module).key(), pairCCtor(module));
    Ident nilC = conIdent("u", module, "NilC");
    ctors.put(nilC.key(), new Constructor(nilC, null, 1, 0, List.of(), null));
    Ident one = topId("u", module, "one");
    Ident two = topId("u", module, "two");
    Ident t = topId("u", module, "t");
    Ident runU = topId("u", module, "runU");
    Ident runM = topId("u", module, "runM");
    Ident v = lid("b2n-v");
    Ident a = lid("b2n-a");
    Ident b = lid("b2n-b");
    Ident cb = lid("b2n-cb");
    Ident p = lid("b2n-p");
    Ident q = lid("b2n-q");
    Ident cb2 = lid("b2n-cb2");
    Expr nestedUnknown = new CaseE(new App(cb, List.of()), new Binder(cb2, LIFTED, false),
        algAlt(),
        List.of(
            new Alt("data", pairCId(module), null,
                List.of(new Binder(p, LIFTED, false), new Binder(q, LIFTED, false)),
                new App(p, List.of())),
            new Alt("default", null, null, List.of(), new App(two, List.of()))));
    Bind runUBind = new Bind(new Binder(runU, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(v, LIFTED, false)),
            new CaseE(new App(v, List.of()), new Binder(cb, LIFTED, false), algAlt(),
                List.of(
                    new Alt("data", pairCId(module), null,
                        List.of(new Binder(a, LIFTED, false), new Binder(b, LIFTED, false)),
                        nestedUnknown),
                    new Alt("default", null, null, List.of(), new App(two, List.of())))),
            LIFTED, false));
    // Mismatched NilC arm: its nested case over the binder stays a call.
    Expr nestedMismatch = new CaseE(new App(cb, List.of()), new Binder(cb2, LIFTED, false),
        algAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(one, List.of()))));
    Bind runMBind = new Bind(new Binder(runM, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(v, LIFTED, false)),
            new CaseE(new App(t, List.of()), new Binder(cb, LIFTED, false), algAlt(),
                List.of(
                    new Alt("data", nilC, null, List.of(), nestedMismatch),
                    new Alt("data", pairCId(module), null,
                        List.of(new Binder(a, LIFTED, false), new Binder(b, LIFTED, false)),
                        new App(a, List.of())),
                    new Alt("default", null, null, List.of(), new App(two, List.of())))),
            LIFTED, false));
    Doc pre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(one, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))),
                    List.of())),
            new Bind(new Binder(two, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))),
                    List.of())),
            conBind(t, pairCId(module), List.of(new VarArg(one), new VarArg(two))),
            runUBind, runMBind))),
        Map.copyOf(ctors), Map.of(), Map.of(),
        new Interface("55555555555555555555555555555555", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx();
    Doc post = JstgOpt.runPasses(pre, List.of(new GrinPointsToEvalDevirtPass()), ctx);
    JstgVerify.verify(post);
    check("b2: negative unknown outer never devirtualizes",
        noConScrutinee(post, runU.key()), "unknown flow devirtualized");
    check("b2: negative mismatch arm keeps its nested call",
        nestedCallKept(post, runM.key(), nilC.key()), "mismatched arm rewritten");
    check("b2: negative matching arm still devirtualizes",
        outerConScrutinee(post, runM.key()), "matching arm missed");
    try {
      Compiled postC = compileLifted(post);
      checkLoader(postC, "b2-grinneg-post");
    } catch (Throwable e) {
      check("b2: negative grin end-to-end", false, String.valueOf(e));
    }
  }

  /**
   * Negative ({@code -}): a constructor satellite captured by a nested
   * closure is never inlined (the single scrutinee use plus the capture
   * forbid it), and a {@code poly} case whose binder is used never
   * reduces. Both documents are returned identically with zero rewrites.
   */
  private static void negativeEscapedSatelliteAndUsedBinder() {
    String module = "B2Neg";
    Map<String, Constructor> ctors =
        Map.of(intBoxId().key(), intBoxCtor(), pairCId(module).key(), pairCCtor(module));
    Ident one = topId("u", module, "one");
    Ident two = topId("u", module, "two");
    Ident runS = topId("u", module, "runS");
    Ident c = lid("b2s-c");
    Ident mk = lid("b2s-mk");
    Ident w = lid("b2s-w");
    Ident z = lid("b2s-z");
    Ident cb = lid("b2s-cb");
    Ident a = lid("b2s-a");
    Ident b = lid("b2s-b");
    Bind satBind = new Bind(new Binder(c, LIFTED, false),
        new ConRhs("none", pairCId(module), List.of(new VarArg(one), new VarArg(two)),
            List.of()));
    Bind mkBind = new Bind(new Binder(mk, LIFTED, false),
        new Closure("reentrant", "none", List.of(c), List.of(new Binder(w, LIFTED, false)),
            new App(c, List.of()), LIFTED, false));
    Expr scrutinee = new CaseE(new App(c, List.of()), new Binder(cb, LIFTED, false), algAlt(),
        List.of(
            new Alt("data", pairCId(module), null,
                List.of(new Binder(a, LIFTED, false), new Binder(b, LIFTED, false)),
                new App(a, List.of())),
            new Alt("default", null, null, List.of(), new App(mk,
                List.of(new VarArg(z))))));
    // Recursive group: the sibling capture is scope-legal, and the
    // recursive group itself vetoes the satellite rule (fail closed).
    Bind runSBind = new Bind(new Binder(runS, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(z, LIFTED, false)),
            new LetE(false, true, List.of(satBind, mkBind), scrutinee), LIFTED, false));
    Doc spre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(one, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))),
                    List.of())),
            new Bind(new Binder(two, LIFTED, true),
                new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))),
                    List.of())),
            runSBind))),
        ctors, Map.of(), Map.of(),
        new Interface("66666666666666666666666666666666", Map.of()));
    JstgVerify.verify(spre);
    OptCtx sctx = new OptCtx(true, 4);
    Doc spost = JstgOpt.run(spre, ConstructorSpecializePass.NAME, sctx);
    check("b2: negative escaped satellite never inlines", spost == spre,
        "captured satellite rewritten");
    check("b2: negative escaped satellite records nothing",
        sctx.statsFor(ConstructorSpecializePass.NAME).matchedSites() == 0
            && sctx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() == 0,
        sctx.statsFor(ConstructorSpecializePass.NAME).toString());

    Ident runU = topId("u", module, "runU");
    Ident uu = lid("b2s-uu");
    Ident uz = lid("b2s-uz");
    Ident g = topId("u", module, "g");
    Ident gx = lid("b2s-gx");
    Bind gBind = new Bind(new Binder(g, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(gx, LIFTED, false)),
            new App(gx, List.of()), LIFTED, false));
    // The used binder is the case binder: it must resolve to the outer key.
    Expr usedRhs = new App(g, List.of(new VarArg(uu)));
    Bind runUBind = new Bind(new Binder(runU, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(uz, LIFTED, false)),
            new CaseE(
                new ConE(pairCId(module),
                    List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))),
                    List.of(LIFTED, LIFTED)),
                new Binder(uu, LIFTED, false), polyAlt(),
                List.of(new Alt("default", null, null, List.of(), usedRhs))),
            LIFTED, false));
    Doc upre = new Doc("u", module, List.of(),
        List.of(new BindGroup(false, List.of(gBind, runUBind))),
        ctors, Map.of(), Map.of(),
        new Interface("77777777777777777777777777777777", Map.of()));
    JstgVerify.verify(upre);
    OptCtx uctx = new OptCtx(true, 4);
    Doc upost = JstgOpt.run(upre, ConstructorSpecializePass.NAME, uctx);
    check("b2: negative used poly binder never reduces", upost == upre,
        "used-binder case rewritten");
    check("b2: negative used poly binder records nothing",
        uctx.statsFor(ConstructorSpecializePass.NAME).matchedSites() == 0
            && uctx.statsFor(ConstructorSpecializePass.NAME).rewrittenSites() == 0,
        uctx.statsFor(ConstructorSpecializePass.NAME).toString());
  }

  // ------------------------------------------------------------ inspection

  private static String topKey(String unit, String module, String name) {
    return topId(unit, module, name).key();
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

  private static Bind topBind(Doc doc, String key) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(key)) {
            return b;
          }
        }
      }
    }
    return null;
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
      int n = countInExpr(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countInExpr(a.rhs(), key);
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
    return 0;
  }

  /** Every {@code LetE} bind under {@code e}, including nested closures. */
  private static void collectBinds(Expr e, List<Bind> out) {
    if (e == null) {
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b);
        if (b.rhs() instanceof Closure c) {
          collectBinds(c.body(), out);
        }
      }
      collectBinds(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectBinds(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectBinds(a.rhs(), out);
      }
    }
  }

  private static boolean hasUpdatableBind(Expr e, String key) {
    List<Bind> binds = new ArrayList<>();
    collectBinds(e, binds);
    for (Bind b : binds) {
      if (b.binder().id().key().equals(key) && b.rhs() instanceof Closure c
          && "updatable".equals(c.update())) {
        return true;
      }
    }
    return false;
  }

  /** True when no case scrutinee under the entry is a direct {@code ConE}. */
  private static boolean noConScrutinee(Doc doc, String entryKey) {
    Bind top = topBind(doc, entryKey);
    if (top == null || !(top.rhs() instanceof Closure c)) {
      return false;
    }
    return !containsConScrutinee(c.body());
  }

  private static boolean containsConScrutinee(Expr e) {
    if (e instanceof CaseE c) {
      if (c.scrut() instanceof ConE) {
        return true;
      }
      if (containsConScrutinee(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (containsConScrutinee(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && containsConScrutinee(cl.body())) {
          return true;
        }
      }
      return containsConScrutinee(l.body());
    }
    return false;
  }

  /**
   * True when the data arm naming {@code conKey} under the entry still
   * cases over a plain entering call (the mismatched arm stayed opaque).
   */
  private static boolean nestedCallKept(Doc doc, String entryKey, String conKey) {
    Bind top = topBind(doc, entryKey);
    if (top == null || !(top.rhs() instanceof Closure c)) {
      return false;
    }
    return armKeepsCall(c.body(), conKey);
  }

  private static boolean armKeepsCall(Expr e, String conKey) {
    if (e instanceof CaseE c) {
      for (Alt a : c.alts()) {
        if ("data".equals(a.c()) && a.con() != null && a.con().key().equals(conKey)
            && a.rhs() instanceof CaseE nested && nested.scrut() instanceof App s
            && s.args().isEmpty()) {
          return true;
        }
        if (armKeepsCall(a.rhs(), conKey)) {
          return true;
        }
      }
      return armKeepsCall(c.scrut(), conKey);
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && armKeepsCall(cl.body(), conKey)) {
          return true;
        }
      }
      return armKeepsCall(l.body(), conKey);
    }
    return false;
  }

  /** True when the entry body is a case over a direct {@code ConE}. */
  private static boolean outerConScrutinee(Doc doc, String entryKey) {
    Bind top = topBind(doc, entryKey);
    return top != null && top.rhs() instanceof Closure c && c.body() instanceof CaseE k
        && k.scrut() instanceof ConE;
  }

  /** The four pass names resolve through the driver to the wired passes. */
  private static void testForNamesWired() {
    check("b2: forname constructor-specialize",
        JstgOpt.forName("constructor-specialize") instanceof ConstructorSpecializePass,
        "must resolve to ConstructorSpecializePass");
    check("b2: forname forwarder-call-through",
        JstgOpt.forName("forwarder-call-through") instanceof ForwarderCallThroughPass,
        "must resolve to ForwarderCallThroughPass");
    check("b2: forname demand-thunk-elision",
        JstgOpt.forName("demand-thunk-elision") instanceof DemandThunkElisionPass,
        "must resolve to DemandThunkElisionPass");
    check("b2: forname grin-points-to-eval-devirt",
        JstgOpt.forName("grin-points-to-eval-devirt") instanceof GrinPointsToEvalDevirtPass,
        "must resolve to GrinPointsToEvalDevirtPass");
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order,
      Compiled callee) {
    Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {
      this(cg, bytes, order, null);
    }
  }

  private static Compiled compileDoc(Doc doc, String calleeMod, Doc calleeDoc)
      throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(calleeMod, calleeDoc);
    units.put(doc.module(), doc);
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
    Compiled caller = new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
    // Compile the callee library against the same closed unit set.
    Map<String, Admission.Verdict> calVerdicts = new LinkedHashMap<>();
    for (Item item : calleeDoc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          Admission.Verdict v = admission.admitBind(calleeDoc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          calVerdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen calCg = new Codegen(admission, calleeDoc, calVerdicts);
    return new Compiled(caller.cg(), caller.bytes(), caller.order(),
        new Compiled(calCg, calCg.compile(), new ArrayList<>(calVerdicts.values())));
  }

  private static Compiled compileLifted(Doc doc) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(doc.module(), doc);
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
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private static void putFiles(Map<String, byte[]> files, Compiled c) throws Exception {
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
  }

  private static long runEntry1(Compiled caller, Compiled callee, String module,
      String entry, long arg0) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    putFiles(files, caller);
    putFiles(files, callee);
    Info info = new Linker(files).link(module, entry, 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static Info linkLifted(Compiled c, String module, String entry, int arity)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    putFiles(files, c);
    List<String> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      args.add("lifted");
    }
    return new Linker(files).link(module, entry, arity, args, List.of("lifted"));
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static Con intCon(long v) {
    return Con.make(Info.constructor("I#", 1, new byte[] {Abi.REP_INT}), new long[] {v},
        new Object[0]);
  }

  private static long runLifted(Compiled c, String module, String entry, Object arg0)
      throws Exception {
    Info info = linkLifted(c, module, entry, 1);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = arg0;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }

  private static long runLifted2(Info info, Object arg0, Object arg1) throws Exception {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 2));
    f.r[0] = arg0;
    f.r[1] = arg1;
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }
}
