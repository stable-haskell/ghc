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
import ghcjvm.compiler.opt.LambdaLiftPass;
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
 * Wave 30A check: {@code PeepholeLicmPass} {@code LetE}-spine unswitching,
 * non-tail loop-header hoisting, and {@code LambdaLiftPass}
 * {@code reentrant-local-fn} lifts.
 */
public final class Wave30AOptSpineAndLiftCheck {
  private Wave30AOptSpineAndLiftCheck() {}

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
    testLetSpineUnswitch();
    testNonTailHeaderHoist();
    testLocalFnLift();
    testEscapingGuard();
    System.out.println("Wave30AOptSpineAndLiftCheck PASSED (" + passed + " checks)");
  }

  private static long rewrites(OptCtx ctx, String pass, String rule) {
    return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  private static void testLetSpineUnswitch() throws Exception {
    Doc pre = buildLetSpineLoopDoc(false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    check("w30a-lete-spine-unswitch-fired",
        rewrites(ctx, PeepholeLicmPass.NAME, "licm-branch-case") == 1,
        "expected 1 LetE-spine licm-branch-case, got "
            + rewrites(ctx, PeepholeLicmPass.NAME, "licm-branch-case"));
    check("w30a-lete-spine-header-fired",
        rewrites(ctx, PeepholeLicmPass.NAME, "licm-header-case") == 1,
        "expected 1 header hoist, got "
            + rewrites(ctx, PeepholeLicmPass.NAME, "licm-header-case"));
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "lete-spine-pre");
    checkLoader(postC, "lete-spine-post");
    long expected = 5000L * 7L + (4999L * 5000L) / 2L;
    RunResult preRes = runEntry2(preC, pre.module(), "benchLoopLet", 5000L, 7L, 1_000_000);
    RunResult postRes = runEntry2(postC, post.module(), "benchLoopLet", 5000L, 7L, 1_000_000);
    check("w30a-lete-exec-pre", preRes.value() == expected,
        "expected " + expected + ", got " + preRes.value());
    check("w30a-lete-exec-post", postRes.value() == expected,
        "expected " + expected + ", got " + postRes.value());
    check("w30a-lete-fuel-reduced", postRes.fuelUsed() < preRes.fuelUsed(),
        "expected fewer fuel ticks: pre=" + preRes.fuelUsed() + " post=" + postRes.fuelUsed());
    Doc lazyPre = buildLetSpineLoopDoc(true);
    Doc lazyPost = JstgOpt.run(lazyPre, "default", new OptCtx(true, 4));
    Compiled lazyPostC = compileDoc(lazyPost);
    checkLoader(lazyPostC, "lete-spine-lazy0-post");
    RunResult lazyZero = runEntry2(lazyPostC, lazyPost.module(), "benchLoopLet", 0L, 0L, 500);
    check("w30a-lete-lazy0", lazyZero.value() == 0L,
        "expected 0 on 0-iter with bomb seed, got " + lazyZero.value());
  }

  private static void testNonTailHeaderHoist() throws Exception {
    Doc pre = buildNonTailLoopDoc(false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w30a-nontail-header-fired",
        rewrites(ctx, PeepholeLicmPass.NAME, "licm-header-case") == 1,
        "expected 1 non-tail header hoist, got "
            + rewrites(ctx, PeepholeLicmPass.NAME, "licm-header-case"));
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "nontail-pre");
    checkLoader(postC, "nontail-post");
    long expected = 5000L * 7L + (4999L * 5000L) / 2L;
    RunResult preRes = runEntry2(preC, pre.module(), "benchLoopNT", 5000L, 7L, 1_000_000);
    RunResult postRes = runEntry2(postC, post.module(), "benchLoopNT", 5000L, 7L, 1_000_000);
    check("w30a-nontail-exec-pre", preRes.value() == expected,
        "expected " + expected + ", got " + preRes.value());
    check("w30a-nontail-exec-post", postRes.value() == expected,
        "expected " + expected + ", got " + postRes.value());
    Doc guardedPre = buildNonTailLoopDoc(true);
    JstgVerify.verify(guardedPre);
    OptCtx guardedCtx = new OptCtx(true, 4);
    Doc guardedPost = JstgOpt.run(guardedPre, PeepholeLicmPass.NAME, guardedCtx);
    JstgVerify.verify(guardedPost);
    check("w30a-nontail-noescape-no-hoist",
        rewrites(guardedCtx, PeepholeLicmPass.NAME, "licm-header-case") == 0,
        "noEscape CaseE-body loop must not hoist");
  }

  private static void testLocalFnLift() throws Exception {
    Doc pre = buildLocalFnDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "lambda-lift", ctx);
    JstgVerify.verify(post);
    check("w30a-localfn-lift-fired",
        rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn") == 1,
        "expected 1 reentrant-local-fn, got "
            + rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn"));
    check("w30a-localfn-legacy-key-quiet",
        rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 0,
        "nonrec lift must not use the legacy reentrant-loop key");
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "localfn-pre");
    checkLoader(postC, "localfn-post");
    RunResult preRes = runEntry2(preC, pre.module(), "applyAdd", 10L, 7L, 10_000);
    RunResult postRes = runEntry2(postC, post.module(), "applyAdd", 10L, 7L, 10_000);
    check("w30a-localfn-exec-pre", preRes.value() == 24L, "got " + preRes.value());
    check("w30a-localfn-exec-post", postRes.value() == 24L, "got " + postRes.value());
    check("w30a-localfn-floated-top",
        countTopLevel(post) == countTopLevel(pre) + 1,
        "expected exactly one floated top-level binding");
  }

  private static void testEscapingGuard() throws Exception {
    Doc pre = buildEscapingDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "lambda-lift", ctx);
    JstgVerify.verify(post);
    check("w30a-escape-no-lift",
        rewrites(ctx, LambdaLiftPass.NAME, "reentrant-local-fn") == 0
            && rewrites(ctx, LambdaLiftPass.NAME, "reentrant-loop") == 0,
        "escaping closure must not lift");
    Compiled postC = compileDoc(post);
    checkLoader(postC, "escape-post");
    RunResult res = runEntry2(postC, post.module(), "escAdd", 10L, 7L, 10_000);
    check("w30a-escape-exec", res.value() == 17L, "expected 10 + 7 = 17, got " + res.value());
  }

  private static Doc buildLetSpineLoopDoc(boolean seedBomb) {
    String mod = seedBomb ? "W30ALazy" : "W30AHot";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    Ident callsRaw = lid("callsRaw", 101);
    Ident seedRaw = lid("seedRaw", 102);
    Ident calls = lid("calls", 103);
    Ident seed = lid("seed", 104);
    Ident cTmp = lid("cTmp", 105);
    Ident sTmp = lid("sTmp", 106);
    Ident wgo = lid("wgo", 107);
    Ident acc = lid("acc", 108);
    Ident i = lid("i", 109);
    Ident cb1 = lid("cb1", 110);
    Ident y = lid("y", 111);
    Ident wt = lid("wt", 112);
    Ident cb2 = lid("cb2", 113);
    Ident s = lid("s", 114);
    Ident tmpBox = lid("tmpBox", 115);
    Ident cbTmp = lid("cbTmp", 116);
    Ident t = lid("t", 117);
    Ident acc1 = lid("acc1", 118);
    Ident acc2 = lid("acc2", 119);
    Ident z = lid("z", 120);
    Ident acc3 = lid("acc3", 121);
    Ident i1 = lid("i1", 122);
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
    Expr seedBody = new CaseE(seedOp, new Binder(sTmp, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(sTmp)), List.of(INT)))));
    Closure seedThunk = new Closure("updatable", "none", seedFree, List.of(),
        seedBody, LIFTED, false);
    Expr recCall = new App(wgo, List.of(new VarArg(acc3), new VarArg(i1)));
    Expr padded = recCall;
    for (int k = 0; k < 45; k++) {
      Ident pk = lid("pad" + k, 1000 + k);
      padded = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit("0"))), INT, null),
          new Binder(pk, INT, false), primAlt(),
          List.of(new Alt("default", null, null, List.of(), padded)));
    }
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(s)), INT, null),
        new Binder(acc1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc1), new VarArg(i)), INT, null),
                new Binder(acc2, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(new OpE(primop("-#"), List.of(new VarArg(t), new VarArg(i)), INT, null),
                        new Binder(z, INT, false), primAlt(),
                        List.of(new Alt("default", null, null, List.of(),
                            new CaseE(new OpE(primop("+#"), List.of(new VarArg(acc2), new VarArg(z)), INT, null),
                                new Binder(acc3, INT, false), primAlt(),
                                List.of(new Alt("default", null, null, List.of(),
                                    new CaseE(new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))), INT, null),
                                        new Binder(i1, INT, false), primAlt(),
                                        List.of(new Alt("default", null, null, List.of(), padded)))))))))))))));
    Expr useTmp = new CaseE(new App(tmpBox, List.of()), new Binder(cbTmp, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(t, INT, false)), step)));
    Expr contArm = new CaseE(new App(seed, List.of()), new Binder(cb2, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(s, INT, false)), useTmp)));
    Expr spineLet = new LetE(false, false,
        List.of(new Bind(new Binder(tmpBox, LIFTED, false),
            new ghcjvm.compiler.Jstg.ConRhs("none", boxCon, List.of(new VarArg(i)), List.of()))),
        contArm);
    Expr guard = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(y)), INT, null),
        new Binder(wt, INT, false), primAlt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(), spineLet)));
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
    Bind top = new Bind(topBinder("w30a", mod, "benchLoopLet", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(callsRaw, INT, false), new Binder(seedRaw, INT, false)),
            withCalls, INT, false));
    return new Doc("w30a", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  private static Doc buildNonTailLoopDoc(boolean useNoEscape) {
    String mod = useNoEscape ? "W30ANTGuard" : "W30ANTHot";
    Ident boxCon = conIdent(mod, "Box");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    Ident callsRaw = lid("callsRaw", 201);
    Ident seedRaw = lid("seedRaw", 202);
    Ident calls = lid("calls", 203);
    Ident seed = lid("seed", 204);
    Ident cTmp = lid("cTmp", 205);
    Ident sTmp = lid("sTmp", 206);
    Ident wgo = lid("wgo", 207);
    Ident acc = lid("acc", 208);
    Ident i = lid("i", 209);
    Ident cb1 = lid("cb1", 210);
    Ident y = lid("y", 211);
    Ident wt = lid("wt", 212);
    Ident cb2 = lid("cb2", 213);
    Ident s = lid("s", 214);
    Ident acc1 = lid("acc1", 215);
    Ident acc2 = lid("acc2", 216);
    Ident i1 = lid("i1", 217);
    Ident outerW = lid("outerW", 218);
    Expr callsBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(callsRaw), new LitArg(intLit("0"))), INT, null),
        new Binder(cTmp, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(cTmp)), List.of(INT)))));
    Closure callsThunk = new Closure("updatable", "none", List.of(callsRaw), List.of(),
        callsBody, LIFTED, false);
    Expr seedBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(seedRaw), new LitArg(intLit("0"))), INT, null),
        new Binder(sTmp, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(sTmp)), List.of(INT)))));
    Closure seedThunk = new Closure("updatable", "none", List.of(seedRaw), List.of(),
        seedBody, LIFTED, false);
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(s)), INT, null),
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
    Closure wgoCl = new Closure("reentrant", "none", List.of(wgo, calls, seed),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)),
        wgoBody, INT, false);
    Expr entryCall = new App(wgo, List.of(new LitArg(intLit("0")), new LitArg(intLit("0"))));
    Expr loopBody = new CaseE(entryCall, new Binder(outerW, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(outerW, List.of()))));
    Expr loopLet = new LetE(useNoEscape, true,
        List.of(new Bind(new Binder(wgo, INT, false), wgoCl)), loopBody);
    Expr withSeed = new LetE(false, false,
        List.of(new Bind(new Binder(seed, LIFTED, false), seedThunk)), loopLet);
    Expr withCalls = new LetE(false, false,
        List.of(new Bind(new Binder(calls, LIFTED, false), callsThunk)), withSeed);
    Bind top = new Bind(topBinder("w30a", mod, "benchLoopNT", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(callsRaw, INT, false), new Binder(seedRaw, INT, false)),
            withCalls, INT, false));
    return new Doc("w30a", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("gggggggggggggggggggggggggggggggg", Map.of()));
  }

  private static Doc buildLocalFnDoc() {
    String mod = "W30ALocalFn";
    Ident x = lid("x", 301);
    Ident y = lid("y", 302);
    Ident f = lid("f", 303);
    Ident a = lid("a", 304);
    Ident tAdd = lid("tAdd", 305);
    Ident t1 = lid("t1", 306);
    Ident cb1 = lid("cb1", 308);
    Ident cb2 = lid("cb2", 309);
    Expr fBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(y)), INT, null),
        new Binder(tAdd, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(tAdd, List.of()))));
    Closure fCl = new Closure("reentrant", "none", List.of(y),
        List.of(new Binder(a, INT, false)), fBody, INT, false);
    Expr second = new CaseE(new App(f, List.of(new VarArg(t1))), new Binder(cb2, INT, false),
        primAlt(), List.of(new Alt("default", null, null, List.of(), new App(cb2, List.of()))));
    Expr forceT1 = new CaseE(new App(cb1, List.of()), new Binder(t1, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), second)));
    Expr first = new CaseE(new App(f, List.of(new VarArg(x))), new Binder(cb1, INT, false),
        primAlt(), List.of(new Alt("default", null, null, List.of(), forceT1)));
    Expr body = new LetE(false, false, List.of(new Bind(new Binder(f, INT, false), fCl)), first);
    Bind top = new Bind(topBinder("w30a", mod, "applyAdd", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
            body, INT, false));
    return new Doc("w30a", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh", Map.of()));
  }

  private static Doc buildEscapingDoc() {
    String mod = "W30AEscape";
    Ident wrapCon = conIdent(mod, "Wrap");
    Ident boxTy = tyconIdent(mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(wrapCon.key(),
        new Constructor(wrapCon, boxTy, 1, 1, LIFTED, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(wrapCon), List.of(1)));
    AltType wrapAlt = new AltType("alg", 0, boxTy, null);
    Ident x = lid("x", 401);
    Ident y = lid("y", 402);
    Ident f = lid("f", 403);
    Ident a = lid("a", 404);
    Ident tAdd = lid("tAdd", 405);
    Ident w = lid("w", 406);
    Ident cbW = lid("cbW", 407);
    Ident g = lid("g", 408);
    Ident cbG = lid("cbG", 410);
    Expr fBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(y)), INT, null),
        new Binder(tAdd, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(tAdd, List.of()))));
    Closure fCl = new Closure("reentrant", "none", List.of(y),
        List.of(new Binder(a, INT, false)), fBody, INT, false);
    Expr callG = new CaseE(new App(g, List.of(new VarArg(x))), new Binder(cbG, INT, false),
        primAlt(), List.of(new Alt("default", null, null, List.of(), new App(cbG, List.of()))));
    Expr unpack = new CaseE(new App(w, List.of()), new Binder(cbW, LIFTED, false), wrapAlt,
        List.of(new Alt("data", wrapCon, null, List.of(new Binder(g, LIFTED, false)), callG)));
    // Escaping fun-value binder carries LIFTED (the stored value is the Pap itself).
    Expr body = new LetE(false, false, List.of(new Bind(new Binder(f, LIFTED, false), fCl)),
        new LetE(false, false,
            List.of(new Bind(new Binder(w, LIFTED, false),
                new ghcjvm.compiler.Jstg.ConRhs("none", wrapCon, List.of(new VarArg(f)), List.of()))),
            unpack));
    Bind top = new Bind(topBinder("w30a", mod, "escAdd", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(y, INT, false)),
            body, INT, false));
    return new Doc("w30a", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii", Map.of()));
  }

  private static int countTopLevel(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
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
    m.put("unit", "w30a");
    return new Ident(Json.render(m), "constructor", "w30a", module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "w30a");
    return new Ident(Json.render(m), "tycon", "w30a", module, "t", name, null, -1);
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
