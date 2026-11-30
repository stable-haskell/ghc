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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.StagedPapCompletePass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * rem-p2-perf-sub2x check: {@link StagedPapCompletePass} completes
 * let-staged partial applications into saturated direct calls of the known
 * same-document callee, wired in the {@code "default"} pipeline between
 * {@code demand-thunk-elision} and {@code closure-env-slim}.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a ternary-shape staging ({@code p = add2 a} with a
 *       binary callee) completes at every saturated site (exactly three
 *       rewrites on the fixture: case scrutinee, nested scrutinee,
 *       nested arm), the staging binding disappears, and the output
 *       verifies.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline
 *       completes the staging end to end, both classes pass {@link
 *       Loader#check}, and pre/post execution agrees exactly
 *       ({@code run 21 7 5 = 47}); a two-partial ternary callee completes
 *       too ({@code run2 3 4 5 = 35}).</li>
 *   <li>Negative ({@code -}): under/over-saturated completions, external
 *       or dead-end or constructor callees, jumped-to stagings, value
 *       uses, shadowed callee or partial keys, tick crossings, recursive
 *       groups, and no-escape groups never rewrite, and {@code "none"}
 *       ({@code -O0}) returns the document identically.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 * See Note [Staged PAP completion] in {@link StagedPapCompletePass}.
 */
public final class StagedPapCompleteCheck {
  private StagedPapCompleteCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionStagedPapCompletes();
    positiveDefaultWiredEndToEnd();
    positiveArityThree();
    negativeUndersaturatedSiteKept();
    negativeOversaturatedSiteKept();
    negativeExternalCalleeKept();
    negativeDeadEndCalleeKept();
    negativeJumpedToKept();
    negativeValueUseKept();
    negativeShadowedPartialKept();
    negativeShadowedCalleeKept();
    negativeEnclosingFormalCalleeKept();
    negativeTickCrossingKept();
    negativeRecGroupKept();
    negativeNoEscapeKept();
    negativeConstructorCalleeKept();
    negativeNoneIsIdentity();
    testForNameWired();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("staged-pap-complete-cases ok");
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
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident extId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  // ------------------------------------------------------------ documents

  /**
   * Arity-two callee plus entry with a three-site staging fan: the case
   * scrutinee, the nested scrutinee, and the nested arm each complete.
   * {@code run 21 7 5 = (21+5)+21 = 47}.
   */
  private static Doc buildArityTwoDoc(Ident add2) {
    String unit = "main";
    String mod = "PapMain";
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident v = lid("v", 4);
    Ident w = lid("w", 5);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Bind add2Bind = new Bind(new Binder(add2, INT, true), add2Cl);
    Expr innerRhs = new App(p, List.of(new VarArg(w)));
    Expr inner = new CaseE(new App(p, List.of(new VarArg(c))),
        new Binder(w, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), innerRhs)));
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), inner))));
    Bind runBind = new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
        List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false),
            new Binder(c, INT, false)),
        body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(add2Bind, runBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Ternary callee staged over two partial arguments:
   * {@code run2 a b c = let p = comb3 a b in p c} where
   * {@code comb3 x y z = case add2 x y of s { _ -> mul2 s z }}.
   * The case composition keeps every closure tail in application
   * position (no nested heap thunk with an unlifted result).
   * {@code run2 3 4 5 = (3+4)*5 = 35}.
   */
  private static Doc buildArityThreeDoc(Ident comb3) {
    String unit = "main";
    String mod = "PapThree";
    Ident add2 = topId(unit, mod, "add2");
    Ident mul2 = topId(unit, mod, "mul2");
    Ident run2 = topId(unit, mod, "run2");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Ident z = lid("z", 13);
    Ident s = lid("s", 14);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Closure mul2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("*#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Closure comb3Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false),
            new Binder(z, INT, false)),
        new CaseE(new App(add2, List.of(new VarArg(x), new VarArg(y))),
            new Binder(s, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(mul2, List.of(new VarArg(s), new VarArg(z)))))),
        INT, false);
    Bind comb3Bind = new Bind(new Binder(comb3, INT, true), comb3Cl);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a, b), List.of(),
            new App(comb3, List.of(new VarArg(a), new VarArg(b))), INT, false))),
        new App(p, List.of(new VarArg(c))));
    Bind runBind = new Bind(new Binder(run2, INT, true), new Closure("reentrant", "none",
        List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false),
            new Binder(c, INT, false)),
        body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(mul2, INT, true), mul2Cl),
            comb3Bind, runBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  // ------------------------------------------------------------- regression

  /** Regression: one staging, three saturated sites, all complete. */
  private static void regressionStagedPapCompletes() {
    Ident add2 = topId("main", "PapMain", "add2");
    Doc pre = buildArityTwoDoc(add2);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(StagedPapCompletePass.NAME).counters()
        .getOrDefault("matched/" + StagedPapCompletePass.PAP_COMPLETE, 0L);
    long rewrote = ctx.statsFor(StagedPapCompletePass.NAME).counters()
        .getOrDefault("rewrote/" + StagedPapCompletePass.PAP_COMPLETE, 0L);
    check("spc: regression registers exactly one staging", matched == 1L,
        "matched=" + matched);
    check("spc: regression completes every saturated site", rewrote == 3L,
        "rewrote=" + rewrote);
    check("spc: regression drops the staging binding",
        countFunTargets(post, lid("p", 10).key()) == 0,
        "staging target still referenced");
    check("spc: regression retargets every site",
        countFunTargets(post, add2.key()) == 3,
        "call sites not fully completed to the callee");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline completes
   * the staging end to end with byte-identical execution
   * ({@code run 21 7 5 = 47}).
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident add2 = topId("main", "PapMain", "add2");
    Doc pre = buildArityTwoDoc(add2);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("spc: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("spc: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("spc: default pipeline completes the staging",
        countFunTargets(post, lid("p", 10).key()) == 0
            && countFunTargets(post, add2.key()) == 3,
        "default output staging not completed");
    try {
      Compiled preC = compileDoc(pre, "main", "PapMain");
      Compiled postC = compileDoc(post, "main", "PapMain");
      checkLoader(preC, "spc-pre");
      checkLoader(postC, "spc-post");
      long preVal = runEntry3(preC, "PapMain", "run", 21L, 7L, 5L);
      long postVal = runEntry3(postC, "PapMain", "run", 21L, 7L, 5L);
      check("spc: pre-pipeline executes", preVal == 47L, "got " + preVal);
      check("spc: post-pipeline executes", postVal == 47L, "got " + postVal);
      check("spc: pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("spc: end-to-end exec", false, String.valueOf(e));
    }
  }

  /** Positive ({@code +}): a two-partial ternary staging completes. */
  private static void positiveArityThree() {
    Ident comb3 = topId("main", "PapThree", "comb3");
    Doc pre = buildArityThreeDoc(comb3);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    check("spc: arity-three completes",
        countFunTargets(post, lid("p", 10).key()) == 0
            && countFunTargets(post, comb3.key()) == 1,
        "ternary staging not completed");
    try {
      Compiled preC = compileDoc(pre, "main", "PapThree");
      Compiled postC = compileDoc(post, "main", "PapThree");
      checkLoader(preC, "spc3-pre");
      checkLoader(postC, "spc3-post");
      long preVal = runEntry3(preC, "PapThree", "run2", 3L, 4L, 5L);
      long postVal = runEntry3(postC, "PapThree", "run2", 3L, 4L, 5L);
      check("spc: ternary pre/post agree", preVal == 35L && postVal == 35L,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("spc: ternary end-to-end exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- negative

  /** Negative ({@code -}): an under-saturated completion keeps the staging. */
  private static void negativeUndersaturatedSiteKept() {
    String unit = "main";
    String mod = "PapUnder";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident v = lid("v", 2);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    // Staging over a binary callee used as a bare value: no completion.
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of()), new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(p, List.of())))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: under-saturated site keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "value-position staging must keep sharing");
  }

  /** Negative ({@code -}): an over-saturated completion keeps the staging. */
  private static void negativeOversaturatedSiteKept() {
    String unit = "main";
    String mod = "PapOver";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident v = lid("v", 4);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b), new VarArg(c))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(p, List.of())))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false),
                    new Binder(c, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: over-saturated site keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "over-saturated completion must keep the generic apply");
  }

  /** Negative ({@code -}): an external callee never completes. */
  private static void negativeExternalCalleeKept() {
    String unit = "main";
    String mod = "PapExt";
    Ident ext = extId("imp", "ImpLib", "k2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(ext, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(p, List.of())))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(),
        Map.of(ext.key(), new ghcjvm.compiler.Jstg.External(ext, 2, "function", "other",
            INT, false)),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: external callee never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "external arity is not proved by a same-document binding");
  }

  /** Negative ({@code -}): a dead-end callee never completes. */
  private static void negativeDeadEndCalleeKept() {
    String unit = "main";
    String mod = "PapDead";
    Ident k2 = topId(unit, mod, "k2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure deadCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, true);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(k2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(p, List.of())))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(k2, INT, true), deadCl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: dead-end callee never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "dead code must gain no new direct call sites");
  }

  /** Negative ({@code -}): a jumped-to staging never completes. */
  private static void negativeJumpedToKept() {
    String unit = "main";
    String mod = "PapJump";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("jumped-to", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), new App(p, List.of())))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("11111111111111111111111111111111", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: jumped-to staging never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "control flow must stay exactly as joined");
  }

  /** Negative ({@code -}): a constructor-argument value use keeps the staging. */
  private static void negativeValueUseKept() {
    String unit = "main";
    String mod = "PapVal";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    // The constructor box below captures the staging as data: completing
    // the call site must not drop a live data use.
    Ident box = topId(unit, mod, "Box");
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new ConE(box, List.of(new VarArg(p)),
                    List.of(List.of(Rep.LIFTED)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("22222222222222222222222222222222", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: value use keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "a data use must keep the shared staging");
  }

  /** Negative ({@code -}): a shadowed partial-argument key keeps the staging. */
  private static void negativeShadowedPartialKept() {
    String unit = "main";
    String mod = "PapShP";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    // The nested binder reuses the partial key, so the spliced reference
    // would resolve to the wrong binding.
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(a, INT, false),
                new Closure("updatable", "none", List.of(b),
                    List.of(),
                    new OpE(primop("+#"),
                        List.of(new VarArg(b), new VarArg(b)), INT, null),
                    INT, false))),
            new CaseE(new App(p, List.of(new VarArg(b))),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(), new App(p, List.of()))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("33333333333333333333333333333333", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: shadowed partial keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "a shadowed partial would resolve to the wrong binding");
  }

  /** Negative ({@code -}): a shadowed callee key keeps the staging. */
  private static void negativeShadowedCalleeKept() {
    String unit = "main";
    String mod = "PapShF";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    // A nested binder reusing the callee key would steal the completed
    // call: the saturated site below sits under the shadow, so the whole
    // staging keeps its sharing. The shadow reuses the exact callee key
    // with a local identity, which is legal shadowing.
    Ident add2Shadow = new Ident(add2.key(), "binding", null, null, "v", "add2", null, 999);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new LetE(false, false,
            List.of(new Bind(new Binder(add2Shadow, INT, false),
                new Closure("updatable", "none", List.of(b), List.of(),
                    new App(add2, List.of(new VarArg(b))), INT, false))),
            new CaseE(new App(add2Shadow, List.of()),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(p, List.of(new VarArg(b))))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("44444444444444444444444444444444", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: shadowed callee keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "a shadowed callee would resolve the completed call wrongly");
  }

  /**
   * Negative ({@code -}): a formal reusing the callee key keeps the
   * staging. The staging right-hand side applies the enclosing formal (a
   * function-valued parameter), not the same-keyed top-level function, so
   * completing to the top-level callee would resolve wrongly.
   */
  private static void negativeEnclosingFormalCalleeKept() {
    String unit = "main";
    String mod = "PapFormal";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident formalShadow =
        new Ident(add2.key(), "binding", null, null, "v", "add2", null, 999);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(formalShadow), List.of(),
            new App(add2, List.of(new VarArg(formalShadow))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of(new VarArg(b)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(),
                List.of(new Binder(formalShadow, INT, false),
                    new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("99999999999999999999999999999999", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: enclosing formal callee keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "an enclosing formal must not resolve to the top-level callee");
  }

  /** Negative ({@code -}): a tick between staging and site keeps the staging. */
  private static void negativeTickCrossingKept() {
    String unit = "main";
    String mod = "PapTick";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new TickE("scc",
            new CaseE(new App(p, List.of(new VarArg(b))),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(p, List.of(new VarArg(b))))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("55555555555555555555555555555555", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: tick crossing keeps the staging", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "cost attribution must not move across ticks");
  }

  /** Negative ({@code -}): a recursive group never completes. */
  private static void negativeRecGroupKept() {
    String unit = "main";
    String mod = "PapRec";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(false, true,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of(new VarArg(b)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("66666666666666666666666666666666", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: rec group never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "recursive knots must stay exactly as tied");
  }

  /** Negative ({@code -}): a no-escape group never completes. */
  private static void negativeNoEscapeKept() {
    String unit = "main";
    String mod = "PapNoEsc";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Expr body = new LetE(true, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of(new VarArg(b)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(add2, INT, true), add2Cl),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("77777777777777777777777777777777", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: no-escape group never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "join-point regions must stay exactly as joined");
  }

  /** Negative ({@code -}): a constructor callee never completes. */
  private static void negativeConstructorCalleeKept() {
    String unit = "main";
    String mod = "PapCon";
    Ident mk = topId(unit, mod, "Mk");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Rhs mkRhs = new ConRhs("none", mk, List.of(), List.of());
    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(p, INT, false), new Closure("updatable", "none",
            List.of(a), List.of(), new App(mk, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            new Binder(v, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of(new VarArg(b)))))));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(mk, INT, true), mkRhs),
            new Bind(new Binder(run, INT, true), new Closure("reentrant", "none",
                List.of(), List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
                body, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("88888888888888888888888888888888", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    check("spc: constructor callee never completes", post == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "data constructors are not functions");
  }

  /** Negative ({@code -}): {@code "none"} ({@code -O0}) is the identical document. */
  private static void negativeNoneIsIdentity() {
    Ident add2 = topId("main", "PapMain", "add2");
    Doc pre = buildArityTwoDoc(add2);
    OptCtx ctx = new OptCtx(true, 4);
    Doc same = JstgOpt.run(pre, "none", ctx);
    check("spc: none spec is the identical document", same == pre
        && ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 0L,
        "O0 must run zero passes");
    check("spc: forname resolves",
        JstgOpt.forName("staged-pap-complete") instanceof StagedPapCompletePass,
        "pass name not wired");
  }

  private static void testForNameWired() {
    check("spc: pass name stable",
        StagedPapCompletePass.NAME.equals("staged-pap-complete")
            && StagedPapCompletePass.PAP_COMPLETE.equals("pap-complete"),
        "rule names drifted");
  }

  // ------------------------------------------------------- counting helpers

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
    if (e instanceof TickE t) {
      return countInExpr(t.body(), key);
    }
    return 0;
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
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

  private static long runEntry3(
      Compiled caller, String module, String entry, long a0, long a1, long a2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 3,
        List.of("int", "int", "int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.w[2] = a2;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
