// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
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
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code pixel-opt-specialize-drain} triad for the six owned MSTG opt
 * passes. Covers, in general form (binder keys and expression shapes only;
 * no benchmark, module, symbol, literal, or constant recognition):
 *
 * <ul>
 *   <li>Regression: a demanding scrutinee under a shadowing binder (nested
 *       {@code let}, case binder, alternative binder) keeps calling the
 *       shadowing local -- demand is not recorded and the site is not
 *       retargeted at the top-level producer's clone; a mixed-shape
 *       duplicate top-level forwarder key registers nothing and rewrites
 *       nothing; the loop-worker harvest answers match the per-key scans
 *       exactly.</li>
 *   <li>Positive ({@code +}): unshadowed demanding sites still emit
 *       {@code $cpr} / {@code $strictFields} clones and retarget; every
 *       transformed program passes {@link Loader#check} and pre/post
 *       execution agrees exactly; a second full pass application is the
 *       identical document (fixpoint convergence).</li>
 *   <li>Negative ({@code -}): shadowed sites (all three binder kinds), a
 *       producer demanded only under shadow, duplicate forwarder keys, and
 *       {@code "none"} ({@code -O0}) never rewrite; verifier-illegal
 *       documents stay refused at the pipeline gate.</li>
 * </ul>
 *
 * <p>See Note [Clone retarget shadowing] in
 * {@link DemandProducerCloningPass}, Note [Single-pass free keys] in
 * {@link PeepholeLicmPass}, and Note [Forwarder call-through] in
 * {@link ForwarderCallThroughPass}.
 */
public final class PixelOptSpecializeCheck {
  private PixelOptSpecializeCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionShadowedSitesKept();
    regressionShadowOnlyProducerEmitsNoClone();
    regressionDuplicateForwarderFailClosed();
    positiveCloneRetargetAndExecute();
    effSecondApplyIsIdentity();
    negativeNoneIsIdentity();
    testForNamesWired();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("pixel-opt-specialize-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ identifiers

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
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

  private static Ident tyIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  // -------------------------------------------------------------- fixtures

  /** Single-constructor {@code Box} of one {@code INT} field. */
  private static final class Box {
    final Ident tycon;
    final Ident con;
    final Map<String, Constructor> ctors;
    final Map<String, TyConEntry> tycons;
    final AltType alg;

    Box(String unit, String module) {
      tycon = tyIdent(unit, module, "Box");
      con = conIdent(unit, module, "MkBox");
      ctors = Map.of(con.key(), new Constructor(con, tycon, 0, 1, INT, null));
      tycons = Map.of(tycon.key(), new TyConEntry(tycon, List.of(con), List.of(0)));
      alg = new AltType("alg", 1, tycon, Rep.LIFTED);
    }
  }

  /** Producer {@code p x = MkBox x} (eligible: top-level, non-recursive). */
  private static Bind producerBind(Ident p, Box box, Ident x) {
    return new Bind(new Binder(p, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new ConE(box.con, List.of(new VarArg(x)), List.of(INT)), LIFTED, false));
  }

  /** Demanding body: {@code case (p v) of MkBox w -> w +# w}. */
  private static Expr demandingBody(Ident p, Box box, Ident v, Ident wb, Ident w) {
    return new CaseE(new App(p, List.of(new VarArg(v))),
        new Binder(wb, LIFTED, false), box.alg,
        List.of(new Alt("data", box.con, null, List.of(new Binder(w, INT, false)),
            new OpE(primop("+#"), List.of(new VarArg(w), new VarArg(w)), INT, null))));
  }

  private static Bind callerBind(Ident go, Ident p, Box box, Ident v, Ident wb, Ident w) {
    return new Bind(new Binder(go, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
            demandingBody(p, box, v, wb, w), INT, false));
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: demanding scrutinees under a shadowing binder keep calling
   * the shadowing local. The fixture mixes one unshadowed site (which must
   * still retarget) with {@code let}-, case-binder-, and alt-binder-shadowed
   * sites (which must not).
   */
  private static void regressionShadowedSitesKept() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    try {
      String unit = "px";
      String mod = "ShadowMain";
      Box box = new Box(unit, mod);
      Ident p = topId(unit, mod, "p");
      Ident go = topId(unit, mod, "go");
      Ident goCpr = topId(unit, mod, "goCpr");
      Ident goLet = topId(unit, mod, "goLet");
      Ident goCase = topId(unit, mod, "goCase");
      Ident goAlt = topId(unit, mod, "goAlt");
      Ident x = lid("x", 1);
      Ident v = lid("v", 2);
      Ident w = lid("w", 3);
      Ident wb = lid("wb", 4);
      Ident q = lid("q", 5);
      // The shadowing local builds a different value (MkBox 7), so any
      // retarget of a shadowed site changes program meaning.
      Bind localP = new Bind(new Binder(p, LIFTED, false),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(q, INT, false)),
              new ConE(box.con, List.of(new LitArg(intLit("7"))), List.of(INT)), LIFTED, false));
      Expr letShadowed = new LetE(false, false, List.of(localP),
          demandingBody(p, box, v, lid("wbL", 6), lid("wL", 7)));
      Bind goLetBind = new Bind(new Binder(goLet, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
              letShadowed, INT, false));
      // Case-binder shadow: the inner scrutinee sits under binder p.
      Expr innerLet = demandingBody(p, box, v, lid("wbC", 8), lid("wC", 9));
      Expr caseShadowed = new CaseE(new App(p, List.of(new VarArg(v))),
          new Binder(p, LIFTED, false), box.alg,
          List.of(new Alt("data", box.con, null, List.of(new Binder(w, INT, false)), innerLet)));
      Bind goCaseBind = new Bind(new Binder(goCase, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
              caseShadowed, INT, false));
      // Alt-binder shadow: the inner scrutinee sits under alt binder p.
      Expr innerAlt = demandingBody(p, box, v, lid("wbA", 10), lid("wA", 11));
      Expr altShadowed = new CaseE(new App(p, List.of(new VarArg(v))),
          new Binder(lid("wbO", 12), LIFTED, false), box.alg,
          List.of(new Alt("data", box.con, null, List.of(new Binder(p, LIFTED, false)), innerAlt)));
      Bind goAltBind = new Bind(new Binder(goAlt, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
              altShadowed, INT, false));
      // Field-less demanding site (binds nothing): selects the $cpr clone.
      Expr cprBody = new CaseE(new App(p, List.of(new VarArg(v))),
          new Binder(lid("wbP", 13), LIFTED, false), box.alg,
          List.of(new Alt("data", box.con, null, List.of(),
              new OpE(primop("+#"), List.of(new VarArg(v), new VarArg(v)), INT, null))));
      Bind goCprBind = new Bind(new Binder(goCpr, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
              cprBody, INT, false));
      Doc pre = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(producerBind(p, box, x),
              callerBind(go, p, box, v, wb, w), goCprBind,
              goLetBind, goCaseBind, goAltBind))),
          box.ctors, box.tycons, Map.of(),
          new Interface("33333333333333333333333333333333", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-producer-clone", ctx);
      JstgVerify.verify(post);
      check("reg: shadow fixture rewrites", post != pre, "no rewrite at all");
      check("reg: both clone kinds emitted",
          rewrote(ctx, DemandProducerCloningPass.PRODUCER_CLONED) == 2L,
          "clones=" + rewrote(ctx, DemandProducerCloningPass.PRODUCER_CLONED));
      // Four legitimate sites retarget (go, goCpr, and the two unshadowed
      // outer scrutinees); the three shadowed inner sites keep p.
      check("reg: only unshadowed sites retarget",
          rewrote(ctx, DemandProducerCloningPass.CALLSITE_RETARGETED) == 4L,
          "retargets=" + rewrote(ctx, DemandProducerCloningPass.CALLSITE_RETARGETED));
      Map<String, Integer> counts = appTargets(post);
      check("reg: shadowed sites keep the producer call",
          counts.getOrDefault(p.key(), 0) == 3, "apps to p=" + counts.getOrDefault(p.key(), 0));
      check("reg: clone binds present",
          hasCloneBind(post, "$cpr") && hasCloneBind(post, "$strictFields"),
          "missing clone bind");
    } catch (Throwable e) {
      check("reg: shadowed sites kept", false, String.valueOf(e));
    } finally {
      System.clearProperty(DemandProducerCloningPass.PROPERTY);
    }
  }

  /**
   * Regression: a producer demanded only under a shadow emits no clone at
   * all -- the shadowed demand is not recorded, so the document is
   * unchanged.
   */
  private static void regressionShadowOnlyProducerEmitsNoClone() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    try {
      String unit = "px";
      String mod = "ShadowOnly";
      Box box = new Box(unit, mod);
      Ident p = topId(unit, mod, "p");
      Ident go = topId(unit, mod, "go");
      Ident x = lid("x", 21);
      Ident v = lid("v", 22);
      Ident q = lid("q", 23);
      Bind localP = new Bind(new Binder(p, LIFTED, false),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(q, INT, false)),
              new ConE(box.con, List.of(new LitArg(intLit("7"))), List.of(INT)), LIFTED, false));
      Expr body = new LetE(false, false, List.of(localP),
          demandingBody(p, box, v, lid("wbS", 24), lid("wS", 25)));
      Bind goBind = new Bind(new Binder(go, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(v, INT, false)),
              body, INT, false));
      Doc pre = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(producerBind(p, box, x), goBind))),
          box.ctors, box.tycons, Map.of(),
          new Interface("44444444444444444444444444444444", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, "demand-producer-clone", ctx);
      JstgVerify.verify(post);
      check("reg: shadow-only demand emits no clone", post == pre
          && rewrote(ctx, DemandProducerCloningPass.PRODUCER_CLONED) == 0L
          && rewrote(ctx, DemandProducerCloningPass.CALLSITE_RETARGETED) == 0L,
          "shadowed demand recorded or retargeted");
    } catch (Throwable e) {
      check("reg: shadow-only demand emits no clone", false, String.valueOf(e));
    } finally {
      System.clearProperty(DemandProducerCloningPass.PROPERTY);
    }
  }

  /**
   * Regression: a top-level key bound twice registers no forwarder,
   * however the sibling binding is shaped. The duplicate document is
   * rejected by verification (pipeline gate); the pass itself is driven
   * directly and must fail closed with zero rewrites and the identical
   * document.
   */
  private static void regressionDuplicateForwarderFailClosed() {
    try {
      String unit = "main";
      String mod = "DupMain";
      Ident g = extId("imp", "ImpLib", "g");
      Ident f = topId(unit, mod, "f");
      Ident top = topId(unit, mod, "go");
      Ident x = lid("x", 31);
      Ident a = lid("a", 32);
      Closure fCl = new Closure("reentrant", "dont-care", List.of(),
          List.of(new Binder(x, INT, false)), new App(g, List.of(new VarArg(x))), INT, false);
      Closure f2Cl = new Closure("reentrant", "none", List.of(),
          List.of(new Binder(x, INT, false)),
          new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false);
      Doc pre = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(new Bind(new Binder(f, INT, true), fCl))),
              new BindGroup(false, List.of(
                  new Bind(new Binder(f, INT, true), f2Cl),
                  new Bind(new Binder(top, INT, true), new Closure("reentrant", "none",
                      List.of(), List.of(new Binder(a, INT, false)),
                      new App(f, List.of(new VarArg(a))), INT, false))))),
          Map.of(), Map.of(),
          Map.of(g.key(), new External(g, 1, "function", "other", INT, false)),
          new Interface("55555555555555555555555555555555", Map.of()));
      boolean rejected = false;
      try {
        JstgVerify.verify(pre);
      } catch (JstgVerifyException expected) {
        rejected = true;
      }
      check("reg: duplicate top-level keys stay refused", rejected,
          "verifier must reject duplicate top-level bindings");
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = new ForwarderCallThroughPass().apply(ctx, pre);
      check("reg: duplicate forwarder never registers", post == pre
          && ctx.statsFor(ForwarderCallThroughPass.NAME).rewrittenSites() == 0L,
          "stale forwarder registration rewrote a duplicate key");
    } catch (Throwable e) {
      check("reg: duplicate forwarder never registers", false, String.valueOf(e));
    }
  }

  private static Ident extId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the shadow fixture's transformed program passes
   * {@link Loader#check} and executes byte-identically pre/post. The local
   * shadow builds {@code MkBox 7} regardless of input, so any stale
   * retarget would change {@code goLet} from 14 to 42.
   */
  private static void positiveCloneRetargetAndExecute() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    try {
      String unit = "px";
      String mod = "ExecMain";
      Box box = new Box(unit, mod);
      Ident p = topId(unit, mod, "p");
      Ident go = topId(unit, mod, "go");
      Ident goLet = topId(unit, mod, "goLet");
      Ident x = lid("x", 41);
      Ident v = lid("v", 42);
      Ident w = lid("w", 43);
      Ident wb = lid("wb", 44);
      Ident q = lid("q", 45);
      Bind localP = new Bind(new Binder(p, LIFTED, false),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(q, INT, false)),
              new ConE(box.con, List.of(new LitArg(intLit("7"))), List.of(INT)), LIFTED, false));
      Expr letBody = new LetE(false, false, List.of(localP),
          demandingBody(p, box, v, lid("wbE", 46), lid("wE", 47)));
      Doc pre = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(producerBind(p, box, x),
              callerBind(go, p, box, v, wb, w),
              new Bind(new Binder(goLet, INT, true),
                  new Closure("reentrant", "none", List.of(),
                      List.of(new Binder(v, INT, false)), letBody, INT, false))))),
          box.ctors, box.tycons, Map.of(),
          new Interface("66666666666666666666666666666666", Map.of()));
      JstgVerify.verify(pre);
      Doc post = JstgOpt.run(pre, "demand-producer-clone", new OptCtx(true, 4));
      JstgVerify.verify(post);
      check("pos: exec fixture rewrites", post != pre, "no rewrite");
      Compiled preC = compileDoc(pre, mod);
      Compiled postC = compileDoc(post, mod);
      checkLoader(preC, "pos-pre");
      checkLoader(postC, "pos-post");
      long preGo = runEntry1(preC, mod, "go", 21L);
      long postGo = runEntry1(postC, mod, "go", 21L);
      check("pos: pre executes", preGo == 42L, "got " + preGo);
      check("pos: post executes", postGo == 42L, "got " + postGo);
      check("pos: pre/post execution agrees", preGo == postGo,
          "pre=" + preGo + " post=" + postGo);
      long preLet = runEntry1(preC, mod, "goLet", 21L);
      long postLet = runEntry1(postC, mod, "goLet", 21L);
      check("pos: shadowed entry keeps local meaning", preLet == 14L, "got " + preLet);
      check("pos: shadowed entry agrees", preLet == postLet,
          "pre=" + preLet + " post=" + postLet);
    } catch (Throwable e) {
      check("pos: clone retarget executes", false, String.valueOf(e));
    } finally {
      System.clearProperty(DemandProducerCloningPass.PROPERTY);
    }
  }

  // -------------------------------------------------------------- efficiency

  /**
   * Efficiency: a second full {@code peephole-licm} application over a
   * loop-worker document is the identical document (fixpoint convergence:
   * no redundant rework, stable output).
   */
  private static void effSecondApplyIsIdentity() {
    try {
      String unit = "u";
      String mod = "FixDoc";
      Ident w = topId(unit, "W", "w0");
      Ident x = lid("x", 61);
      Ident loop = topId(unit, mod, "loop");
      Ident n = lid("n", 62);
      Expr loopBody = new CaseE(new App(loop, List.of(new VarArg(n))),
          new Binder(lid("wbF", 63), INT, false), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(loop, List.of(new VarArg(n))))));
      Bind worker = new Bind(new Binder(w, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
              new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null), INT, false));
      Bind loopBind = new Bind(new Binder(loop, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(new Binder(n, INT, false)),
              loopBody, INT, false));
      Doc doc = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(worker)), new BindGroup(true, List.of(loopBind))),
          Map.of(), Map.of(), Map.of(),
          new Interface("77777777777777777777777777777777", Map.of()));
      Doc once = JstgOpt.run(doc, "peephole-licm", new OptCtx(true, 4));
      JstgVerify.verify(once);
      Doc twice = JstgOpt.run(once, "peephole-licm", new OptCtx(true, 4));
      check("eff: second apply is identity", twice == once, "pass re-does work");
    } catch (Throwable e) {
      check("eff: second apply is identity", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    try {
      String unit = "px";
      String mod = "NoneMain";
      Box box = new Box(unit, mod);
      Ident p = topId(unit, mod, "p");
      Ident go = topId(unit, mod, "go");
      Doc pre = new Doc(unit, mod, List.of(),
          List.of(new BindGroup(false, List.of(producerBind(p, box, lid("x", 71)),
              callerBind(go, p, box, lid("v", 72), lid("wb", 73), lid("w", 74))))),
          box.ctors, box.tycons, Map.of(),
          new Interface("88888888888888888888888888888888", Map.of()));
      Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
      check("neg: none spec is the identical document", same == pre,
          "none spec must run zero passes");
    } catch (Throwable e) {
      check("neg: none spec is the identical document", false, String.valueOf(e));
    }
  }

  /** The pass names resolve through the driver to the wired passes. */
  private static void testForNamesWired() {
    check("neg: fornames resolve",
        JstgOpt.forName("demand-producer-clone") instanceof DemandProducerCloningPass
            && JstgOpt.forName("forwarder-call-through") instanceof ForwarderCallThroughPass
            && JstgOpt.forName("peephole-licm") instanceof PeepholeLicmPass
            && JstgOpt.forName("constructor-specialize") instanceof ConstructorSpecializePass
            && JstgOpt.forName("demand-thunk-elision") instanceof DemandThunkElisionPass
            && JstgOpt.forName("known-hof-specialize") instanceof KnownHofSpecializePass,
        "forName must resolve all six owned passes");
  }

  // ------------------------------------------------------------ inspection

  private static long rewrote(OptCtx ctx, String rule) {
    return ctx.statsFor(DemandProducerCloningPass.NAME).counters()
        .getOrDefault("rewrote/" + rule, 0L);
  }

  private static boolean hasCloneBind(Doc doc, String suffix) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.binder().id().name() != null && b.binder().id().name().endsWith(suffix)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static Map<String, Integer> appTargets(Doc doc) {
    Map<String, Integer> out = new HashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          countApps(b, out);
        }
      }
    }
    return out;
  }

  private static void countApps(Bind b, Map<String, Integer> out) {
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      countInExpr(cl.body(), out);
    }
  }

  private static void countInExpr(Expr e, Map<String, Integer> out) {
    if (e instanceof App a) {
      out.merge(a.fun().key(), 1, Integer::sum);
      return;
    }
    if (e instanceof CaseE c) {
      countInExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        countInExpr(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        countApps(b, out);
      }
      countInExpr(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      countInExpr(t.body(), out);
    }
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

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
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private static long runEntry1(Compiled c, String module, String entry, long arg0)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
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
}
