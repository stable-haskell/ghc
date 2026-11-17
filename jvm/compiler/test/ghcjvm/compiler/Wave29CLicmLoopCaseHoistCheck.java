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
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.LabelTarget;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 29C check for {@link PeepholeLicmPass}:
 * <ol>
 *   <li>{@code licm-header-case}: hoists unconditional single-constructor
 *       {@code CaseE} on a loop-invariant thunk out of an immediately-entered
 *       {@code LetE} {@code rec} loop.</li>
 *   <li>{@code licm-branch-case}: specializes a 1-iteration unswitched inner
 *       loop when the continuation arm forces a loop-invariant single-constructor
 *       thunk, collapsing per-iteration {@code Dispatcher} bounces into an
 *       in-method JVM {@code goto} loop while preserving 0-iteration laziness.</li>
 *   <li>Negative guards: loop-variant argument scrutiny and non-entered
 *       recursive closures are never hoisted.</li>
 * </ol>
 */
public final class Wave29CLicmLoopCaseHoistCheck {
  private Wave29CLicmLoopCaseHoistCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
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
    testHeaderAndBranchLoopHoist();
    testZeroIterationLazinessPreserved();
    testSpineUnpackLoopUnswitch();
    testNegativeGuards();
    testShadowedFieldNotCaptured();
    System.out.println("Wave29CLicmLoopCaseHoistCheck PASSED (" + passed + " checks)");
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void testHeaderAndBranchLoopHoist() throws Exception {
    Doc pre = buildBenchLoopDoc(false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);

    long headerRewrites = rewrites(ctx, "licm-header-case");
    long branchRewrites = rewrites(ctx, "licm-branch-case");
    long caseFolds = rewrites(ctx, "case-con-fold");
    check("w29c-header-hoist-fired", headerRewrites == 1,
        "expected 1 licm-header-case rewrite, got " + headerRewrites);
    check("w29c-branch-unswitch-fired", branchRewrites == 1,
        "expected 1 licm-branch-case rewrite, got " + branchRewrites);
    check("w29c-inner-seed-folded", caseFolds >= 1,
        "expected >= 1 evaluated-scrutinee case-con-fold in hot loop, got " + caseFolds);

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "benchloop-pre");
    checkLoader(postC, "benchloop-post");
    int preBackBranches = countBackwardBranches(preC.bytes());
    int postBackBranches = countBackwardBranches(postC.bytes());
    check("w29c-post-has-in-method-loop", postBackBranches > preBackBranches,
        "expected post bytecode to gain in-method backward loop branch: pre="
            + preBackBranches + " post=" + postBackBranches);

    // Execute 5,000 iterations with fuel=1_000_000 (no fuel resets):
    // Unoptimized enters 3 blocks/continuations per iteration (~15,000 fuel ticks).
    // Optimized forces calls & seed once, then runs iterations 1..4999 in a single
    // in-method JVM goto loop (~5,000 fuel ticks, zero continuation pushes/pops)!
    long expected = 5000L * 7L + (4999L * 5000L) / 2L;
    RunResult preRes = runEntry2(preC, pre.module(), "benchLoop", 5000L, 7L, 1_000_000);
    RunResult postRes = runEntry2(postC, post.module(), "benchLoop", 5000L, 7L, 1_000_000);
    check("w29c-exec-pre-value", preRes.value() == expected,
        "expected " + expected + ", got " + preRes.value());
    check("w29c-exec-post-value", postRes.value() == expected,
        "expected " + expected + ", got " + postRes.value());
    check("w29c-fuel-ticks-collapsed",
        postRes.fuelUsed() > 0 && preRes.fuelUsed() >= 2L * postRes.fuelUsed(),
        "expected >= 2x fewer block/fuel ticks after hoisting+unswitching: pre="
            + preRes.fuelUsed() + " post=" + postRes.fuelUsed());
  }

  private static void testZeroIterationLazinessPreserved() throws Exception {
    // When calls == 0, seedThunk performs quotInt#(1#, 0#) if forced!
    // Unswitching 1 iteration must NEVER hoist seedThunk above the >=# guard.
    Doc pre = buildBenchLoopDoc(true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w29c-laziness-rewrites-fired",
        rewrites(ctx, "licm-header-case") == 1
            && rewrites(ctx, "licm-branch-case") == 1,
        "both rewrites must still fire on guarded loop");

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "lazy0-pre");
    checkLoader(postC, "lazy0-post");

    RunResult preZero = runEntry2(preC, pre.module(), "benchLoop", 0L, 0L, 500);
    RunResult postZero = runEntry2(postC, post.module(), "benchLoop", 0L, 0L, 500);
    check("w29c-lazy0-pre", preZero.value() == 0L, "pre 0-iter returned " + preZero.value());
    check("w29c-lazy0-post", postZero.value() == 0L, "post 0-iter returned " + postZero.value());
  }

  private static void testSpineUnpackLoopUnswitch() throws Exception {
    // Models thunk-sieve / higher-order-pap:
    // outer case unpacks list spine (Nil / Cons y ys), second case unpacks y (Box ipv#),
    // third case forces loop-invariant p (Box x#).
    Doc pre = buildSpineLoopDoc(false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    check("w29d-spine-unswitch-fired",
        rewrites(ctx, "licm-branch-case") == 1 && rewrites(ctx, "case-con-fold") >= 1,
        "expected depth-2 spine unswitch + fold, got branch="
            + rewrites(ctx, "licm-branch-case") + " fold=" + rewrites(ctx, "case-con-fold"));
    long liftedLoops = ctx.statsFor("lambda-lift").counters().getOrDefault("rewrote/reentrant-loop", 0L);
    check("w29d-spine-hot-lambda-lifted", liftedLoops >= 1,
        "expected unswitched go_hot to cascade into lambda-lift, got " + liftedLoops);

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "spine-pre");
    checkLoader(postC, "spine-post");
    // 200-element list: sum_{k=1..200} (k + 11) = 200*201/2 + 2200 = 22300
    RunResult preRes = runEntry2(preC, pre.module(), "spineSum", 200L, 11L, 1_000_000);
    RunResult postRes = runEntry2(postC, post.module(), "spineSum", 200L, 11L, 1_000_000);
    check("w29d-spine-pre-val", preRes.value() == 22300L, "got " + preRes.value());
    check("w29d-spine-post-val", postRes.value() == 22300L, "got " + postRes.value());
    check("w29d-spine-fuel-reduced", postRes.fuelUsed() < preRes.fuelUsed(),
        "expected fewer fuel ticks on spine loop: pre=" + preRes.fuelUsed() + " post=" + postRes.fuelUsed());

    // 0-element Nil list must NEVER force bomb pThunk (quotInt# 1# 0#)!
    Doc lazyPre = buildSpineLoopDoc(true);
    Doc lazyPost = JstgOpt.run(lazyPre, "default", new OptCtx(true, 4));
    Compiled lazyPostC = compileDoc(lazyPost);
    checkLoader(lazyPostC, "spine-lazy0-post");
    RunResult lazyZero = runEntry2(lazyPostC, lazyPost.module(), "spineSum", 0L, 0L, 100_000);
    check("w29d-spine-lazy0", lazyZero.value() == 0L, "expected 0 on Nil, got " + lazyZero.value());
  }

  private static Doc buildSpineLoopDoc(boolean pBomb) {
    String mod = pBomb ? "W29DSpineLazy" : "W29DSpineHot";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Ident nilCon = conIdent(mod, "Nil");
    Ident consCon = conIdent(mod, "Cons");
    Ident listTy = tyconIdent(mod, "ListTy");
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, INT, null));
    cons.put(nilCon.key(), new Constructor(nilCon, listTy, 1, 0, List.of(), null));
    cons.put(consCon.key(), new Constructor(consCon, listTy, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    tycons.put(listTy.key(), new TyConEntry(listTy, List.of(nilCon, consCon), List.of(1, 2)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    AltType listAlt = new AltType("alg", 0, listTy, null);

    Ident lenRaw = lid("lenRaw", 1);
    Ident pRaw = lid("pRaw", 2);
    Ident p = lid("p", 3);
    Ident pTmp = lid("pTmp", 4);
    Ident mk = lid("mk", 5);
    Ident k = lid("k", 6);
    Ident kw = lid("kw", 7);
    Ident k1 = lid("k1", 8);
    Ident rest = lid("rest", 9);
    Ident elem = lid("elem", 10);
    Ident xs = lid("xs", 11);
    Ident go = lid("go", 12);
    Ident acc = lid("acc", 13);
    Ident ds = lid("ds", 14);
    Ident cbList = lid("cbList", 15);
    Ident y = lid("y", 16);
    Ident ys = lid("ys", 17);
    Ident cbY = lid("cbY", 18);
    Ident ipv = lid("ipv", 19);
    Ident cbP = lid("cbP", 20);
    Ident px = lid("px", 21);
    Ident t1 = lid("t1", 22);
    Ident acc1 = lid("acc1", 23);

    Expr pOp = pBomb
        ? new OpE(primop("quotInt#"), List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))), INT, null)
        : new OpE(primop("+#"), List.of(new VarArg(pRaw), new LitArg(intLit("0"))), INT, null);
    Closure pThunk = new Closure("updatable", "none", pBomb ? List.of() : List.of(pRaw), List.of(),
        new CaseE(pOp, new Binder(pTmp, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new ConE(boxCon, List.of(new VarArg(pTmp)), List.of(INT))))),
        LIFTED, false);

    // Strict list builder mk(k, rest): if k <=# 0 then rest else mk(k-1, Cons (Box k) rest)
    Expr mkStep = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(k), new LitArg(intLit("1"))), INT, null),
        new Binder(k1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(new Binder(elem, LIFTED, false),
                    new ghcjvm.compiler.Jstg.ConRhs("none", boxCon, List.of(new VarArg(k)), List.of()))),
                new LetE(false, false,
                    List.of(new Bind(new Binder(xs, LIFTED, false),
                        new ghcjvm.compiler.Jstg.ConRhs("none", consCon,
                            List.of(new VarArg(elem), new VarArg(rest)), List.of()))),
                    new App(mk, List.of(new VarArg(k1), new VarArg(xs))))))));
    Expr mkBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(k), new LitArg(intLit("0"))), INT, null),
        new Binder(kw, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(rest, List.of())),
            new Alt("default", null, null, List.of(), mkStep)));
    Closure mkCl = new Closure("reentrant", "none", List.of(mk),
        List.of(new Binder(k, INT, false), new Binder(rest, LIFTED, false)),
        mkBody, LIFTED, false);

    // Consumer go(acc#, ds): case ds of Nil -> acc#; Cons y ys -> case y of Box ipv# -> case p of Box px# -> ...
    Expr addStep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(ipv), new VarArg(px)), INT, null),
        new Binder(t1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(t1)), INT, null),
                new Binder(acc1, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(acc1), new VarArg(ys)))))))));
    Expr forceP = new CaseE(new App(p, List.of()), new Binder(cbP, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(px, INT, false)), addStep)));
    Expr forceY = new CaseE(new App(y, List.of()), new Binder(cbY, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(ipv, INT, false)), forceP)));
    Expr goBody = new CaseE(new App(ds, List.of()), new Binder(cbList, LIFTED, false), listAlt,
        List.of(
            new Alt("data", nilCon, null, List.of(), new App(acc, List.of())),
            new Alt("data", consCon, null,
                List.of(new Binder(y, LIFTED, false), new Binder(ys, LIFTED, false)), forceY)));
    Closure goCl = new Closure("reentrant", "none", List.of(go, p),
        List.of(new Binder(acc, INT, false), new Binder(ds, LIFTED, false)),
        goBody, INT, false);

    Ident nilVal = lid("nilVal", 24);
    Ident builtList = lid("builtList", 25);
    Expr runGo = new LetE(false, true,
        List.of(new Bind(new Binder(go, INT, false), goCl)),
        new App(go, List.of(new LitArg(intLit("0")), new VarArg(builtList))));
    Expr buildAndRun = new LetE(false, false,
        List.of(new Bind(new Binder(nilVal, LIFTED, false),
            new ghcjvm.compiler.Jstg.ConRhs("none", nilCon, List.of(), List.of()))),
        new LetE(false, true,
            List.of(new Bind(new Binder(mk, LIFTED, false), mkCl)),
            new CaseE(new App(mk, List.of(new VarArg(lenRaw), new VarArg(nilVal))),
                new Binder(builtList, LIFTED, false), listAlt,
                List.of(new Alt("default", null, null, List.of(), runGo)))));
    Expr fullBody = new LetE(false, false,
        List.of(new Bind(new Binder(p, LIFTED, false), pThunk)), buildAndRun);

    Bind top = new Bind(topBinder("w29c", mod, "spineSum", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(lenRaw, INT, false), new Binder(pRaw, INT, false)),
            fullBody, INT, false));
    return new Doc("w29c", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  private static void testNegativeGuards() throws Exception {
    Doc neg = buildNegativeGuardsDoc();
    JstgVerify.verify(neg);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(neg, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w29c-neg-no-header-hoist",
        rewrites(ctx, "licm-header-case") == 0,
        "loop-variant arg / non-entered let must not trigger licm-header-case");
    check("w29c-neg-no-branch-unswitch",
        rewrites(ctx, "licm-branch-case") == 0,
        "loop-variant arg must not trigger licm-branch-case");

    Compiled postC = compileDoc(post);
    checkLoader(postC, "neg-post");
    RunResult res = runEntry2(postC, post.module(), "negLoop", 10L, 5L, 500);
    check("w29c-neg-exec", res.value() == 15L, "expected 10 + 5 = 15, got " + res.value());
  }

  /**
   * Adversarial shadowing test:
   * {@code case v of Box b -> case (999# +# 0#) of b -> case v of Box z -> z}
   * where the middle {@code CaseE} re-binds the exact same local {@code Ident}
   * {@code b} (same {@code (name, ord)}) as the outer field binder!
   * {@code killShadowed} MUST evict {@code v -> Box(b)} so the inner {@code case v}
   * does NOT capture {@code 999#} instead of the true outer field {@code arg0}.
   */
  private static void testShadowedFieldNotCaptured() throws Exception {
    String mod = "W29CShadow";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);

    Ident xRaw = lid("xRaw", 1);
    Ident dummy = lid("dummy", 2);
    Ident v = lid("v", 3);
    Ident vTmp = lid("vTmp", 4);
    Ident cb1 = lid("cb1", 5);
    Ident bShadow = lid("bShadow", 6);
    Ident cb2 = lid("cb2", 7);
    Ident z = lid("z", 8);

    Closure vThunk = new Closure("updatable", "none", List.of(xRaw), List.of(),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(xRaw), new LitArg(intLit("0"))), INT, null),
            new Binder(vTmp, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new ConE(boxCon, List.of(new VarArg(vTmp)), List.of(INT))))),
        LIFTED, false);

    // Inner case v of Box z -> z + bShadow (where bShadow was shadowed to 999!)
    Ident sumOut = lid("sumOut", 9);
    Expr innerCaseV = new CaseE(new App(v, List.of()), new Binder(cb2, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(z, INT, false)),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(z), new VarArg(bShadow)), INT, null),
                new Binder(sumOut, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(), new App(sumOut, List.of())))))));

    // Middle case shadows bShadow := 999 + dummy
    Expr middleShadow = new CaseE(
        new OpE(primop("+#"), List.of(new LitArg(intLit("999")), new VarArg(dummy)), INT, null),
        new Binder(bShadow, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), innerCaseV)));

    // Outer case binds bShadow := xRaw
    Expr outerCaseV = new CaseE(new App(v, List.of()), new Binder(cb1, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(bShadow, INT, false)), middleShadow)));

    Expr body = new LetE(false, false,
        List.of(new Bind(new Binder(v, LIFTED, false), vThunk)), outerCaseV);
    Bind top = new Bind(topBinder("w29c", mod, "shadowCheck", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(xRaw, INT, false), new Binder(dummy, INT, false)),
            body, INT, false));
    Doc pre = new Doc("w29c", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));

    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w29c-shadow-did-not-fold",
        rewrites(ctx, "case-con-fold") == 0,
        "shadowed field binder must evict ConInfo instead of capturing inner binder");
    Compiled postC = compileDoc(post);
    checkLoader(postC, "shadow-post");
    // True result is z (42) + shadowed bShadow (999 + 1 = 1000) = 1042 (NOT 1000 + 1000 = 2000!)
    RunResult res = runEntry2(postC, post.module(), "shadowCheck", 42L, 1L, 10_000);
    check("w29c-shadow-exec", res.value() == 1042L,
        "expected 42 + 1000 = 1042 without variable capture, got " + res.value());
  }

  /**
   * Builds:
   * <pre>
   * benchLoop(callsRaw#, seedRaw#) =
   *   let calls = thunk(\ -> case callsRaw# +# 0# of c# -> Box c#) in
   *   let seed  = thunk(\ -> case (bomb ? quotInt# 1# 0# : seedRaw# +# 0#) of s# -> Box s#) in
   *   let-no-escape rec wgo(acc#, i#) =
   *     case calls of cb1 { Box y# ->
   *       case >=# i# y# of wt {
   *         1 -> acc#;
   *         default ->
   *           case seed of cb2 { Box s# ->
   *             case +# acc# s# of acc1# ->
   *             case +# acc1# i# of acc2# ->
   *             case +# i# 1# of i1# ->
   *             wgo acc2# i1#
   *           }
   *       }
   *     }
   *   in wgo 0# 0#
   * </pre>
   */
  private static Doc buildBenchLoopDoc(boolean seedBomb) {
    String mod = seedBomb ? "W29CLazy" : "W29CHot";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);

    Ident callsRaw = lid("callsRaw", 1);
    Ident seedRaw = lid("seedRaw", 2);
    Ident calls = lid("calls", 3);
    Ident seed = lid("seed", 4);
    Ident cTmp = lid("cTmp", 5);
    Ident sTmp = lid("sTmp", 6);
    Ident wgo = lid("wgo", 7);
    Ident acc = lid("acc", 8);
    Ident i = lid("i", 9);
    Ident cb1 = lid("cb1", 10);
    Ident y = lid("y", 11);
    Ident wt = lid("wt", 12);
    Ident cb2 = lid("cb2", 13);
    Ident s = lid("s", 14);
    Ident acc1 = lid("acc1", 15);
    Ident acc2 = lid("acc2", 16);
    Ident i1 = lid("i1", 17);

    Expr callsBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(callsRaw), new LitArg(intLit("0"))), INT, null),
        new Binder(cTmp, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(cTmp)), List.of(INT)))));
    Closure callsThunk = new Closure("updatable", "none", List.of(callsRaw), List.of(),
        callsBody, LIFTED, false);

    Expr seedOp = seedBomb
        ? new OpE(primop("quotInt#"), List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))), INT, null)
        : new OpE(primop("+#"), List.of(new VarArg(seedRaw), new LitArg(intLit("0"))), INT, null);
    List<Ident> seedFree = seedBomb ? List.of() : List.of(seedRaw);
    Expr seedBody = new CaseE(
        seedOp,
        new Binder(sTmp, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(sTmp)), List.of(INT)))));
    Closure seedThunk = new Closure("updatable", "none", seedFree, List.of(),
        seedBody, LIFTED, false);

    Expr step =
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(s)), INT, null),
            new Binder(acc1, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc1), new VarArg(i)), INT, null),
                    new Binder(acc2, INT, false), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
                            new Binder(i1, INT, false), primAlt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(wgo, List.of(new VarArg(acc2), new VarArg(i1))))))))))));

    Expr contArm = new CaseE(new App(seed, List.of()), new Binder(cb2, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(s, INT, false)), step)));

    Expr guard = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(y)), INT, null),
        new Binder(wt, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), contArm)));

    Expr wgoBody = new CaseE(new App(calls, List.of()), new Binder(cb1, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(y, INT, false)), guard)));

    Closure wgoCl = new Closure("jumped-to", "none", List.of(wgo, calls, seed),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)),
        wgoBody, INT, false);

    Expr loopLet = new LetE(true, true,
        List.of(new Bind(new Binder(wgo, INT, false), wgoCl)),
        new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("0")))));
    Expr withSeed = new LetE(false, false,
        List.of(new Bind(new Binder(seed, LIFTED, false), seedThunk)), loopLet);
    Expr withCalls = new LetE(false, false,
        List.of(new Bind(new Binder(calls, LIFTED, false), callsThunk)), withSeed);

    Bind top = new Bind(topBinder("w29c", mod, "benchLoop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(callsRaw, INT, false), new Binder(seedRaw, INT, false)),
            withCalls, INT, false));
    return new Doc("w29c", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /**
   * Builds negative cases:
   * 1) A recursive loop whose header scrutinizes its OWN boxed loop-variant
   *    argument {@code boxArg} (must NOT hoist {@code boxArg}!).
   * 2) A non-immediately-entered {@code LetE} {@code rec} function {@code unusedFn}
   *    returned only indirectly / not entered as {@code unusedFn(...)} at {@code LetE.body()}.
   */
  private static Doc buildNegativeGuardsDoc() {
    String mod = "W29CNeg";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);

    Ident startRaw = lid("startRaw", 1);
    Ident countRaw = lid("countRaw", 2);
    Ident initBox = lid("initBox", 3);
    Ident wgo = lid("wgo", 4);
    Ident boxArg = lid("boxArg", 5);
    Ident i = lid("i", 6);
    Ident cb = lid("cb", 7);
    Ident a = lid("a", 8);
    Ident wt = lid("wt", 9);
    Ident a1 = lid("a1", 10);
    Ident i1 = lid("i1", 11);
    Ident nextBox = lid("nextBox", 12);

    Expr nextIter =
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("1"))), INT, null),
            new Binder(a1, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
                    new Binder(i1, INT, false), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new LetE(false, false,
                            List.of(new Bind(new Binder(nextBox, LIFTED, false),
                                new ghcjvm.compiler.Jstg.ConRhs("none", boxCon, List.of(new VarArg(a1)), List.of()))),
                            new App(wgo, List.of(new VarArg(nextBox), new VarArg(i1))))))))));

    Expr guard = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(countRaw)), INT, null),
        new Binder(wt, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), nextIter)));

    Expr wgoBody = new CaseE(new App(boxArg, List.of()), new Binder(cb, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(a, INT, false)), guard)));

    Closure wgoCl = new Closure("jumped-to", "none", List.of(wgo, countRaw),
        List.of(new Binder(boxArg, LIFTED, false), new Binder(i, INT, false)),
        wgoBody, INT, false);

    Expr loopLet = new LetE(true, true,
        List.of(new Bind(new Binder(wgo, INT, false), wgoCl)),
        new App(wgo, List.of(new VarArg(initBox), new LitArg(intLit("0")))));
    Expr outer = new LetE(false, false,
        List.of(new Bind(new Binder(initBox, LIFTED, false),
            new ghcjvm.compiler.Jstg.ConRhs("none", boxCon, List.of(new VarArg(startRaw)), List.of()))),
        loopLet);

    Bind top = new Bind(topBinder("w29c", mod, "negLoop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(startRaw, INT, false), new Binder(countRaw, INT, false)),
            outer, INT, false));
    return new Doc("w29c", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static int countBackwardBranches(byte[] bytes) {
    int count = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      java.util.Set<java.lang.classfile.Label> seenLabels = new java.util.HashSet<>();
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof LabelTarget lt) {
          seenLabels.add(lt.label());
        } else if (el instanceof BranchInstruction bi && seenLabels.contains(bi.target())) {
          count++;
        }
      }
    }
    return count;
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}
  private record RunResult(long value, long fuelUsed) {}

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
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2, List.of("int", "int"), List.of("int"));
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
    return new RunResult(f.w[0], (long) fuel - f.fuel);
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
    m.put("unit", "w29c");
    return new Ident(Json.render(m), "constructor", "w29c", module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "w29c");
    return new Ident(Json.render(m), "tycon", "w29c", module, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }
}
