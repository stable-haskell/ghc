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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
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
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Batch 38 Slot 1B check for {@link PeepholeLicmPass} rule
 * {@code licm-prim-guard}: 1-iteration unswitching of a loop-invariant
 * multi-arm {@code prim} guard (the canonical shape is GHC's
 * {@code remInt#} divisor guard inside a {@code filter}-style worker).
 *
 * <p>Positive legs build synthetic filter loops over unboxed {@code Int#}
 * and {@code Word#} divisors, run the real pass, and assert the rewrite
 * fires exactly once, the unswitched {@code *_hot} clone exists in post
 * only, the post tree still verifies, the loader accepts the compiled
 * classes, and pre/post executions agree on hot, cold, and 0-iteration
 * inputs with per-iteration fuel overhead bounded by one loop-transition
 * grant (a {@code case} on an unboxed local costs no fuel, so no
 * reduction is measurable here; program-level wins are pinned by the
 * triad's wheel-sieve1/bernoulli NoFib legs).
 *
 * <p>Negative legs assert the rule stays silent on shapes it must refuse:
 * a boxed ({@code alg}) guard, a single-arm guard, a loop-variant divisor,
 * a guard on a spine-bound element, and a guard whose hot arm never drives
 * the loop. Every negative tree still verifies before and after the pass.
 */
public final class Wave38BPrimGuardCheck {
  private Wave38BPrimGuardCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    testIntGuardUnswitch();
    testWordGuardUnswitch();
    testNegativeGuards();
    System.out.println("Wave38BPrimGuardCheck PASSED (" + passed + " checks)");
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void testIntGuardUnswitch() throws Exception {
    Doc pre = buildFilterDoc("W38BPrimGuardInt", false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w38b-int-guard-fired", rewrites(ctx, "licm-prim-guard") == 1,
        "expected exactly 1 licm-prim-guard rewrite, got "
            + rewrites(ctx, "licm-prim-guard"));

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "int-pre");
    checkLoader(postC, "int-post");

    // 200 elements, divisor 7: multiples dropped, 200 - 28 = 172 kept.
    RunResult preRes = runEntry2(preC, pre.module(), "runFilter", 200L, 7L, 1_000_000);
    RunResult postRes = runEntry2(postC, post.module(), "runFilter", 200L, 7L, 1_000_000);
    check("w38b-int-exec-pre", preRes.value() == 172L, "pre got " + preRes.value());
    check("w38b-int-exec-post", postRes.value() == 172L, "post got " + postRes.value());
    // Regression pin: the unswitched clone exists in post only. The pass
    // names it `<loop>_hot_licm<n>` (see PeepholeLicmPass.freshLocal), so
    // the pre-fix tree can never contain the marker.
    check("w38b-int-clone-absent-pre", !pre.toString().contains("_hot_licm"),
        "pre must not contain a hot-loop clone");
    check("w38b-int-clone-present-post", post.toString().contains("_hot_licm"),
        "post must contain the unswitched go_hot clone");
    // No-pessimization bound: a `case` dispatch on an unboxed local costs
    // no fuel, so no per-iteration fuel reduction is measurable on this
    // fixture (pre runs the whole 200-element loop on 2 ticks); the
    // rule's wins materialize downstream and on real programs (see the
    // triad's wheel-sieve1/bernoulli NoFib legs). The clone may add one
    // loop-transition grant per iteration, never O(N) extra work, so the
    // bound fails closed on duplication pathology. yields==0 keeps both
    // fuel readings exact (no quantum-refill wrap-around).
    check("w38b-int-no-yield", preRes.yields() == 0L && postRes.yields() == 0L,
        "fuel readings must be exact: pre yields=" + preRes.yields()
            + " post yields=" + postRes.yields());
    check("w38b-int-fuel-bounded",
        postRes.fuelUsed() <= preRes.fuelUsed() + 4L * 200L,
        "clone must add at most one loop-transition grant per iteration: pre="
            + preRes.fuelUsed() + " post=" + postRes.fuelUsed());

    // Cold arms preserved: divisor -1 drops everything, divisor 0 takes the
    // sentinel arm, and the empty list never touches the guard.
    RunResult preNeg = runEntry2(preC, pre.module(), "runFilter", 50L, -1L, 1_000_000);
    RunResult postNeg = runEntry2(postC, post.module(), "runFilter", 50L, -1L, 1_000_000);
    check("w38b-int-cold-neg1", preNeg.value() == 0L && postNeg.value() == 0L,
        "divisor -1 must drop all: pre=" + preNeg.value() + " post=" + postNeg.value());
    RunResult preZero = runEntry2(preC, pre.module(), "runFilter", 50L, 0L, 1_000_000);
    RunResult postZero = runEntry2(postC, post.module(), "runFilter", 50L, 0L, 1_000_000);
    check("w38b-int-cold-zero", preZero.value() == -777L && postZero.value() == -777L,
        "divisor 0 must take the cold sentinel: pre=" + preZero.value()
            + " post=" + postZero.value());
    RunResult preEmpty = runEntry2(preC, pre.module(), "runFilter", 0L, 0L, 100_000);
    RunResult postEmpty = runEntry2(postC, post.module(), "runFilter", 0L, 0L, 100_000);
    check("w38b-int-lazy0", preEmpty.value() == 0L && postEmpty.value() == 0L,
        "empty list must return 0 without touching the guard: pre="
            + preEmpty.value() + " post=" + postEmpty.value());
  }

  private static void testWordGuardUnswitch() throws Exception {
    Doc pre = buildFilterDoc("W38BPrimGuardWord", true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w38b-word-guard-fired", rewrites(ctx, "licm-prim-guard") == 1,
        "expected exactly 1 licm-prim-guard rewrite on Word#, got "
            + rewrites(ctx, "licm-prim-guard"));

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "word-pre");
    checkLoader(postC, "word-post");

    RunResult preRes = runEntry2(preC, pre.module(), "runFilter", 200L, 7L, 1_000_000,
        "word");
    RunResult postRes = runEntry2(postC, post.module(), "runFilter", 200L, 7L, 1_000_000,
        "word");
    check("w38b-word-exec", preRes.value() == 172L && postRes.value() == 172L,
        "word loop must count 172 kept: pre=" + preRes.value()
            + " post=" + postRes.value());
    check("w38b-word-clone-absent-pre", !pre.toString().contains("_hot_licm"),
        "pre must not contain a hot-loop clone");
    check("w38b-word-clone-present-post", post.toString().contains("_hot_licm"),
        "post must contain the unswitched go_hot clone");
    check("w38b-word-no-yield", preRes.yields() == 0L && postRes.yields() == 0L,
        "fuel readings must be exact: pre yields=" + preRes.yields()
            + " post yields=" + postRes.yields());
    check("w38b-word-fuel-bounded",
        postRes.fuelUsed() <= preRes.fuelUsed() + 4L * 200L,
        "clone must add at most one loop-transition grant per iteration: pre="
            + preRes.fuelUsed() + " post=" + postRes.fuelUsed());
  }

  /**
   * Filter loop with a loop-invariant unboxed divisor guard.
   *
   * <p>{@code go acc ds d = case ds of { Nil -> acc; Cons y ys ->
   * case y of { Box iv -> case d of { cold1 -> go acc ys d;
   * cold0 -> sentinel; default -> case rem iv w of { 0 -> go acc ys w;
   * default -> go (acc+1) ys w } } } }}, where {@code w} is the guard
   * binder. The {@code word} flag selects the {@code Word#} spelling
   * ({@code remWord#}, word literals, {@code plusWord#}); otherwise the
   * {@code Int#} spelling ({@code remInt#}, int literals, {@code +#}).
   * The divisor-0 cold arm returns a sentinel ({@code negateInt# 777} /
   * {@code 777##}) instead of raising, so pre/post executions stay
   * comparable; the rule preserves arm bodies verbatim either way.
   */
  private static Doc buildFilterDoc(String mod, boolean word) {
    List<Rep> scalar = word ? WORD : INT;
    String remOp = word ? "remWord#" : "remInt#";
    String plusOp = word ? "plusWord#" : "+#";
    String minusOp = word ? "minusWord#" : "-#";
    String leOp = word ? "leWord#" : "<=#";
    String litTy = word ? "word" : "int";

    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Ident nilCon = conIdent(mod, "Nil");
    Ident consCon = conIdent(mod, "Cons");
    Ident listTy = tyconIdent(mod, "ListTy");
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, scalar, null));
    cons.put(nilCon.key(), new Constructor(nilCon, listTy, 1, 0, List.of(), null));
    cons.put(consCon.key(), new Constructor(consCon, listTy, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    tycons.put(listTy.key(), new TyConEntry(listTy, List.of(nilCon, consCon), List.of(1, 2)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    AltType listAlt = new AltType("alg", 0, listTy, null);
    AltType scalarAlt = new AltType("prim", 0, null, scalar.get(0));
    // Comparisons (`<=#`, `leWord#`) return `Int#` in both modes.
    AltType cmpAlt = new AltType("prim", 0, null, Rep.INT);

    Ident lenRaw = lid("lenRaw", 1);
    Ident dRaw = lid("dRaw", 2);
    Ident nilVal = lid("nilVal", 3);
    Ident builtList = lid("builtList", 4);
    Ident mk = lid("mk", 5);
    Ident k = lid("k", 6);
    Ident rest = lid("rest", 7);
    Ident elem = lid("elem", 8);
    Ident xs = lid("xs", 9);
    Ident go = lid("go", 10);
    Ident acc = lid("acc", 11);
    Ident ds = lid("ds", 12);
    Ident d = lid("d", 13);
    Ident y = lid("y", 14);
    Ident ys = lid("ys", 15);
    Ident cbList = lid("cbList", 16);
    Ident cbY = lid("cbY", 17);
    Ident iv = lid("iv", 18);
    Ident w = lid("w", 19);
    Ident acc1 = lid("acc1", 20);
    Ident k1 = lid("k1", 21);
    Ident kw = lid("kw", 22);

    // List builder mk(k, rest): if k <= 0 then rest else mk(k-1, Cons (Box k) rest).
    Expr mkStep = new CaseE(
        new OpE(primop(minusOp), List.of(new VarArg(k), new LitArg(numLit(litTy, "1"))),
            scalar, null),
        new Binder(k1, scalar, false), scalarAlt,
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(elem, LIFTED, false),
                    new ghcjvm.compiler.Jstg.ConRhs("none", boxCon, List.of(new VarArg(k)),
                        List.of()))),
                new LetE(false, false,
                    List.of(new Bind(new Binder(xs, LIFTED, false),
                        new ghcjvm.compiler.Jstg.ConRhs("none", consCon,
                            List.of(new VarArg(elem), new VarArg(rest)), List.of()))),
                    new App(mk, List.of(new VarArg(k1), new VarArg(xs))))))));
    Expr mkBody = new CaseE(
        new OpE(primop(leOp), List.of(new VarArg(k), new LitArg(numLit(litTy, "0"))),
            INT, null),
        new Binder(kw, INT, false), cmpAlt,
        List.of(
            new Alt("lit", null, numLit("int", "1"), List.of(), new App(rest, List.of())),
            new Alt("default", null, null, List.of(), mkStep)));
    Closure mkCl = new Closure("reentrant", "none", List.of(mk),
        List.of(new Binder(k, scalar, false), new Binder(rest, LIFTED, false)),
        mkBody, LIFTED, false);

    // Cold divisor-0 arm: a pure sentinel (stays comparable pre/post, and the
    // rule preserves arm bodies verbatim in either case).
    Expr coldZero = word
        ? new OpE(primop(plusOp),
            List.of(new LitArg(numLit(litTy, "777")), new VarArg(acc)), scalar, null)
        : new OpE(primop("negateInt#"), List.of(new LitArg(numLit(litTy, "777"))),
            INT, null);

    // Hot step: case rem iv w of { 0 -> drop; default -> count++ }.
    Expr hotStep = new CaseE(
        new OpE(primop(remOp), List.of(new VarArg(iv), new VarArg(w)), scalar, null),
        new Binder(lid("r", 31), scalar, false), scalarAlt,
        List.of(
            new Alt("lit", null, numLit(litTy, "0"), List.of(),
                new App(go, List.of(new VarArg(acc), new VarArg(ys), new VarArg(w)))),
            new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop(plusOp),
                        List.of(new VarArg(acc), new LitArg(numLit(litTy, "1"))),
                        scalar, null),
                    new Binder(acc1, scalar, false), scalarAlt,
                    List.of(new Alt("default", null, null, List.of(),
                        new App(go, List.of(new VarArg(acc1), new VarArg(ys),
                            new VarArg(w)))))))));

    // The loop-invariant guard under test.
    Expr guard = new CaseE(new App(d, List.of()), new Binder(w, scalar, false), scalarAlt,
        List.of(
            new Alt("lit", null, numLit(litTy, word ? "9" : "-1"), List.of(),
                new App(go, List.of(new VarArg(acc), new VarArg(ys), new VarArg(d)))),
            new Alt("lit", null, numLit(litTy, "0"), List.of(), coldZero),
            new Alt("default", null, null, List.of(), hotStep)));

    Expr forceY = new CaseE(new App(y, List.of()), new Binder(cbY, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(iv, scalar, false)), guard)));
    Expr goBody = new CaseE(new App(ds, List.of()), new Binder(cbList, LIFTED, false), listAlt,
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(acc, List.of())),
            new Alt("data", consCon, null,
                List.of(new Binder(y, LIFTED, false), new Binder(ys, LIFTED, false)), forceY)));
    Closure goCl = new Closure("reentrant", "none", List.of(go),
        List.of(new Binder(acc, scalar, false), new Binder(ds, LIFTED, false),
            new Binder(d, scalar, false)),
        goBody, scalar, false);

    Expr runGo = new LetE(false, true,
        List.of(new Bind(new Binder(go, scalar, false), goCl)),
        new App(go, List.of(new LitArg(numLit(litTy, "0")), new VarArg(builtList),
            new VarArg(dRaw))));
    Expr buildAndRun = new LetE(false, false,
        List.of(new Bind(new Binder(nilVal, LIFTED, false),
            new ghcjvm.compiler.Jstg.ConRhs("none", nilCon, List.of(), List.of()))),
        new LetE(false, true,
            List.of(new Bind(new Binder(mk, LIFTED, false), mkCl)),
            new CaseE(new App(mk, List.of(new VarArg(lenRaw), new VarArg(nilVal))),
                new Binder(builtList, LIFTED, false), listAlt,
                List.of(new Alt("default", null, null, List.of(), runGo)))));
    Bind top = new Bind(topBinder("w38b", mod, "runFilter", scalar),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(lenRaw, scalar, false), new Binder(dRaw, scalar, false)),
            buildAndRun, scalar, false));
    return new Doc("w38b", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  /**
   * Negative fixtures: shapes the rule must refuse.
   *
   * <ul>
   *   <li>{@code alg-guard}: the guard discriminates a boxed value
   *       ({@code alg} alternative type) — forcing it has strictness
   *       effects, so only unboxed guards unswitch;</li>
   *   <li>{@code single-arm}: a lone {@code default} arm is not a guard
   *       with cold paths;</li>
   *   <li>{@code variant-divisor}: a self-call passes {@code d+#1},
   *       so the scrutinee is not loop-invariant;</li>
   *   <li>{@code element-guard}: the guard scrutinizes a spine-bound
   *       element, which varies per iteration;</li>
   *   <li>{@code cold-loop}: the hot arm never mentions the loop binder,
   *       so there is no per-iteration saving to specialize.</li>
   * </ul>
   */
  private static void testNegativeGuards() throws Exception {
    String[] names = {"alg-guard", "single-arm", "variant-divisor", "element-guard", "cold-loop"};
    for (String name : names) {
      Doc neg = buildNegativeDoc(name);
      JstgVerify.verify(neg);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(neg, PeepholeLicmPass.NAME, ctx);
      JstgVerify.verify(post);
      check("w38b-neg-no-prim-guard-" + name, rewrites(ctx, "licm-prim-guard") == 0,
          "licm-prim-guard must stay silent on " + name);
    }
    // The variant-divisor loop still computes: pre/post executions agree.
    Doc variant = buildNegativeDoc("variant-divisor");
    Compiled preC = compileDoc(variant);
    Doc variantPost = JstgOpt.run(variant, PeepholeLicmPass.NAME, new OptCtx(true, 4));
    Compiled postC = compileDoc(variantPost);
    checkLoader(preC, "neg-variant-pre");
    checkLoader(postC, "neg-variant-post");
    RunResult preRes = runEntry2(preC, variant.module(), "runNeg", 20L, 3L, 1_000_000);
    RunResult postRes = runEntry2(postC, variantPost.module(), "runNeg", 20L, 3L, 1_000_000);
    check("w38b-neg-variant-exec", preRes.value() == postRes.value(),
        "variant loop must compute identically: pre=" + preRes.value()
            + " post=" + postRes.value());
  }

  private static Doc buildNegativeDoc(String name) {
    String mod = "W38BNeg" + name.replace("-", "");
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Ident nilCon = conIdent(mod, "Nil");
    Ident consCon = conIdent(mod, "Cons");
    Ident listTy = tyconIdent(mod, "ListTy");
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, INT, null));
    cons.put(nilCon.key(), new Constructor(nilCon, listTy, 1, 0, List.of(), null));
    cons.put(consCon.key(), new Constructor(consCon, listTy, 2, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    tycons.put(listTy.key(), new TyConEntry(listTy, List.of(nilCon, consCon), List.of(1, 2)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    AltType listAlt = new AltType("alg", 0, listTy, null);

    Ident nRaw = lid("nRaw", 1);
    Ident dRaw = lid("dRaw", 2);
    Ident go = lid("go", 3);
    Ident i = lid("i", 4);
    Ident n = lid("n", 5);
    Ident dd = lid("dd", 6);
    Ident cb = lid("cb", 7);
    Ident iv = lid("iv", 8);
    Ident w = lid("w", 9);
    Ident i1 = lid("i1", 10);
    Ident acc = lid("acc", 11);

    // Loop: go i n dd = case >=# i n of { 1 -> exit-value; default -> guard };
    // the guard shape varies per fixture below. Entry runNeg(n, dd) = go 0 n dd.
    // Base step used by several fixtures: i1 = i+#1, then self-call.
    Expr bumpAndGo = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(numLit("int", "1"))),
            INT, null),
        new Binder(i1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(i1), new VarArg(n), new VarArg(dd))))));
    // A well-typed value exit (unboxed int), for arms that must not drive the loop.
    Expr loopExit = new OpE(primop("+#"), List.of(new VarArg(i), new VarArg(n)), INT, null);

    Expr guard;
    switch (name) {
      case "alg-guard" -> {
        // Boxed guard with a default arm: forcing a box has strictness
        // effects, so only unboxed guards unswitch. The loop carries a
        // loop-invariant box db (never updated by self-calls).
        Ident db = lid("db", 15);
        Ident db0 = lid("db0", 16);
        Expr bumpDb = new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(numLit("int", "1"))),
                INT, null),
            new Binder(i1, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(go, List.of(new VarArg(i1), new VarArg(n), new VarArg(dd),
                    new VarArg(db))))));
        Expr boxGuard = new CaseE(new App(db, List.of()), new Binder(cb, LIFTED, false),
            boxAlt,
            List.of(
                new Alt("data", boxCon, null, List.of(new Binder(iv, INT, false)), bumpDb),
                new Alt("default", null, null, List.of(), loopExit)));
        Expr goBodyBox = new CaseE(
            new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
            new Binder(cb, INT, false), primAlt(),
            List.of(
                new Alt("lit", null, numLit("int", "1"), List.of(), loopExit),
                new Alt("default", null, null, List.of(), boxGuard)));
        Closure goBox = new Closure("reentrant", "none", List.of(go),
            List.of(new Binder(i, INT, false), new Binder(n, INT, false),
                new Binder(dd, INT, false), new Binder(db, LIFTED, false)),
            goBodyBox, INT, false);
        Expr runGoBox = new LetE(false, true,
            List.of(new Bind(new Binder(go, INT, false), goBox)),
            new LetE(false, false,
                List.of(new Bind(new Binder(db0, LIFTED, false),
                    new ghcjvm.compiler.Jstg.ConRhs("none", boxCon,
                        List.of(new VarArg(dRaw)), List.of()))),
                new App(go, List.of(new LitArg(numLit("int", "0")), new VarArg(nRaw),
                    new VarArg(dRaw), new VarArg(db0)))));
        Bind topBox = new Bind(topBinder("w38b", mod, "runNeg", INT),
            new Closure("reentrant", "none", List.of(),
                List.of(new Binder(nRaw, INT, false), new Binder(dRaw, INT, false)),
                runGoBox, INT, false));
        return new Doc("w38b", mod, List.of(),
            List.of(new BindGroup(false, List.of(topBox))), cons, tycons, Map.of(),
            new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
      }
      case "single-arm" -> {
        guard = new CaseE(new App(dd, List.of()), new Binder(w, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), bumpAndGo)));
      }
      case "variant-divisor", "cold-loop" -> {
        // variant-divisor: hot arm updates the divisor (d+#1), so dd varies.
        // cold-loop: hot arm returns without driving the loop.
        Ident d1 = lid("d1", 12);
        Expr updD = new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(dd), new LitArg(numLit("int", "1"))),
                INT, null),
            new Binder(d1, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(go, List.of(new VarArg(i1), new VarArg(n), new VarArg(d1))))));
        Expr hotArm = name.equals("variant-divisor")
            ? new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(numLit("int", "1"))),
                    INT, null),
                new Binder(i1, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(), updD)))
            : loopExit;
        guard = new CaseE(new App(dd, List.of()), new Binder(w, INT, false), primAlt(),
            List.of(
                new Alt("lit", null, numLit("int", "-1"), List.of(),
                    new App(go, List.of(new VarArg(i), new VarArg(n), new VarArg(dd)))),
                new Alt("default", null, null, List.of(), hotArm)));
      }
      case "element-guard" -> {
        // Guard scrutinizes a per-iteration-varying accumulator y (the shape
        // a spine-bound element takes after unboxing): every self-call
        // passes y+#1, so invariance fails and the guard must stay put.
        Ident y = lid("y", 13);
        Ident y1 = lid("y1", 14);
        Expr bumpBoth = new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(y), new LitArg(numLit("int", "1"))),
                INT, null),
            new Binder(y1, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), bumpAndGoY(go, i1, i, n,
                dd, y1, numLit("int", "1")))));
        Expr elemGuard = new CaseE(new App(y, List.of()), new Binder(w, INT, false),
            primAlt(),
            List.of(
                new Alt("lit", null, numLit("int", "-1"), List.of(), bumpBoth),
                new Alt("default", null, null, List.of(), bumpBoth)));
        Expr goBodyElem = new CaseE(
            new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
            new Binder(cb, INT, false), primAlt(),
            List.of(
                new Alt("lit", null, numLit("int", "1"), List.of(), loopExit),
                new Alt("default", null, null, List.of(), elemGuard)));
        Closure goCl = new Closure("reentrant", "none", List.of(go),
            List.of(new Binder(i, INT, false), new Binder(n, INT, false),
                new Binder(dd, INT, false), new Binder(y, INT, false)),
            goBodyElem, INT, false);
        Expr runGoY = new LetE(false, true,
            List.of(new Bind(new Binder(go, INT, false), goCl)),
            new App(go, List.of(new LitArg(numLit("int", "0")), new VarArg(nRaw),
                new VarArg(dRaw), new VarArg(dRaw))));
        Bind topY = new Bind(topBinder("w38b", mod, "runNeg", INT),
            new Closure("reentrant", "none", List.of(),
                List.of(new Binder(nRaw, INT, false), new Binder(dRaw, INT, false)),
                runGoY, INT, false));
        return new Doc("w38b", mod, List.of(),
            List.of(new BindGroup(false, List.of(topY))), cons, tycons, Map.of(),
            new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
      }
      default -> throw new IllegalArgumentException("unknown negative: " + name);
    }

    Expr goBody = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), INT, null),
        new Binder(cb, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, numLit("int", "1"), List.of(), loopExit),
            new Alt("default", null, null, List.of(), guard)));
    Closure goCl = new Closure("reentrant", "none", List.of(go),
        List.of(new Binder(i, INT, false), new Binder(n, INT, false),
            new Binder(dd, INT, false)),
        goBody, INT, false);
    return finishNegDoc(mod, cons, tycons, go, goCl, nRaw, dRaw);
  }

  private static Doc finishNegDoc(String mod, Map<String, Constructor> cons,
      Map<String, TyConEntry> tycons, Ident go, Closure goCl, Ident nRaw, Ident dRaw) {
    Expr runGo = new LetE(false, true,
        List.of(new Bind(new Binder(go, INT, false), goCl)),
        new App(go, List.of(new LitArg(numLit("int", "0")), new VarArg(nRaw),
            new VarArg(dRaw))));
    Bind top = new Bind(topBinder("w38b", mod, "runNeg", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(nRaw, INT, false), new Binder(dRaw, INT, false)),
            runGo, INT, false));
    return new Doc("w38b", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /** Bump {@code i} then tail-call 4-formal {@code go} with the given {@code y}. */
  private static Expr bumpAndGoY(Ident go, Ident i1, Ident i, Ident n, Ident dd,
      Ident yVal, Lit one) {
    return new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(one)), INT, null),
        new Binder(i1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(i1), new VarArg(n), new VarArg(dd),
                new VarArg(yVal))))));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}
  private record RunResult(long value, long fuelUsed, long yields) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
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

  private static RunResult runEntry2(
      Compiled c, String module, String entry, long arg0, long arg1, int fuel) throws Exception {
    return runEntry2(c, module, entry, arg0, arg1, fuel, "int");
  }

  private static RunResult runEntry2(
      Compiled c, String module, String entry, long arg0, long arg1, int fuel,
      String scalarTy) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2, List.of(scalarTy, scalarTy),
        List.of(scalarTy));
    Fiber f = new Fiber(fuel, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.w[1] = arg1;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new RunResult(f.w[0], (long) fuel - f.fuel, f.yields);
  }

  private static Ident gid(String unit, String module, String name) {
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

  private static Binder topBinder(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "w38b");
    return new Ident(Json.render(m), "constructor", "w38b", module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "w38b");
    return new Ident(Json.render(m), "tycon", "w38b", module, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }
}
