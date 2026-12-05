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
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.ClosureEnvSlimPass;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.CountedArrayLoopPass;
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.EnumFoldFusionPass;
import ghcjvm.compiler.opt.FoldCasePass;
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.IntWordConstFoldPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.LambdaLiftPass;
import ghcjvm.compiler.opt.LoopBodyNormalizePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PapForwardSplicePass;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import ghcjvm.compiler.opt.SaturatedTailCallPass;
import ghcjvm.compiler.opt.SmallWrapperInlinePass;
import ghcjvm.compiler.opt.StagedPapCompletePass;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(compiler-opt-pass-b3)} acceptance check.
 *
 * <p>Covers the remaining B3 optimizer throughput slice: lazy unchanged
 * prefix-copies, pre-sized scratch collections, fused walks, and hoisted
 * probes across the twenty JstgOpt passes, while every rewrite decision
 * stays byte-identical:
 *
 * <ul>
 *   <li>regression: the fused single-constructor walk still drops the
 *       dead default arm, and the shared document scope still collapses
 *       the forwarder call site. These legs pin the exact decisions the
 *       fused/shared shapes must preserve.</li>
 *   <li>positive (+): the folded entry still folds end to end; the
 *       forwarder still retargets; the trigger-free document runs all
 *       twenty passes with zero rewrites and identical output; the
 *       real-corpus pipeline verifies clean with live rewrite stats; the
 *       folded entry compiles, Loader-verifies, and executes to its
 *       expected value both before and after the pass.</li>
 *   <li>negative (-): the single-constructor vetoes still fail closed
 *       (uncovered and sub-saturated shapes keep the document), and
 *       every pass leaves the trigger-free document untouched.</li>
 * </ul>
 *
 * <p>Gate 1 (regression + positive, fold-case): a covered
 * single-constructor case drops its default arm (fused coverage/drop
 * walk); an uncovered shape keeps the document.
 *
 * <p>Gate 2 (regression + positive, forwarder): a single-hop forwarder
 * collapses the call site through the shared document scope; a
 * shadowed shape keeps the call.
 *
 * <p>Gate 3 (negative, refusals): the identity document
 * ({@code bench = \a -> a}) runs all twenty passes with zero rewrites,
 * unchanged text, and the identical reference.
 *
 * <p>Gate 4 (positive, real corpus): the {@code bytearray-compare-copy}
 * {@code Main} document runs the full default pipeline, verifies clean,
 * and keeps rewriting.
 *
 * <p>Gate 5 (positive, backend + execution): the case-of-literal entry
 * compiles pre/post pass, Loader-verifies both, and executes to 12 on
 * input 7 in both.
 */
public final class PerfCompilerOptPassB3Check {
  private PerfCompilerOptPassB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1FoldCaseFused();
      gate2ForwarderSharedScope();
      gate3NoTriggerRefusals();
      gate4CorpusPipeline();
      gate5ExecParity();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfCompilerOptPassB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfCompilerOptPassB3Check PASSED");
    }
  }

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ scaffold

  private static final String UNIT = "popb3";
  private static final String MODULE = "Popb3Check";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int uqSeq = 0;

  private static Ident uq(String base) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", base + "_" + (uqSeq++));
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v",
        base + "_" + (uqSeq - 1), null, 0);
  }

  private static Ident voidIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Prim");
    m.put("name", "void#");
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Prim",
        "v", "void#", null, -1);
  }

  private static Binder topBinder(String name, List<Rep> reps) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Binder(new Ident(Json.render(m), "binding", UNIT, MODULE, "v",
        name, null, -1), reps, true);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static OpE op(String name, List<Arg> args, List<Rep> reps) {
    return new OpE(primop(name), List.copyOf(args), List.copyOf(reps), null);
  }

  private static VarArg var(Ident id) {
    return new VarArg(id);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static Binder binderOf(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static final Ident SOLO_CON = conIdent("GHC.Internal.Types", "MkSolo#");
  private static final Ident SOLO_TY = tyconIdent("GHC.Internal.Types", "Tuple");

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
  }

  private static Doc freshDoc(List<Bind> entries) {
    Ident st = voidIdent();
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(), "tuple"));
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, entries)),
        cons, Map.of(), Map.of(st.key(), new External(st, 0, "", "", List.of(), false)),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static Doc freshSoloDoc(List<Bind> entries) {
    Doc base = freshDoc(entries);
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(SOLO_TY.key(), new TyConEntry(SOLO_TY, List.of(SOLO_CON), List.of(1)));
    return new Doc(base.unit(), base.module(), base.requires(), base.bindings(),
        base.constructors(), tycons, base.externals(), base.iface());
  }

  private static AltType soloAlt() {
    return new AltType("alg", 1, SOLO_TY, Rep.LIFTED);
  }

  private static Expr topBody(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  private static Expr bodyOf(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(name) && b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  // ------------------------------------------------------------ Gate 1
  // Regression + positive: the fused single-constructor walk still drops
  // the dead default arm; uncovered shapes keep the document.

  private static void gate1FoldCaseFused() throws Exception {
    Ident t = uq("t");
    Binder mk = topBinder("mk", LIFTED);
    Alt dataArm = new Alt("data", SOLO_CON, null, List.of(), new LitE(numLit("int", "9")));
    Expr body = new CaseE(new App(mk.id(), List.of()), binderOf(t, LIFTED), soloAlt(),
        List.of(dataArm, defaultAlt(new LitE(numLit("int", "8")))));
    Bind thunk = new Bind(mk,
        new Closure("reentrant", "none", List.of(), List.of(), new LitE(numLit("int", "0")),
            LIFTED, false));
    Bind bench = new Bind(topBinder("bench", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(), body, LIFTED, false));
    Doc pre = freshSoloDoc(List.of(thunk, bench));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long fired = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.SINGLE_CON, 0L);
    check(fired == 1, "b3.singlecon-fires", "rewrote=" + fired);
    Expr got = bodyOf(post, "bench");
    check(got instanceof CaseE gc && gc.alts().size() == 1
        && "data".equals(gc.alts().get(0).c()),
        "b3.singlecon-default-dropped");

    // Negative: a two-constructor tycon leaves the default arm alone.
    Ident pairTy = tyconIdent("GHC.Internal.Types", "Pair2");
    Ident conA = conIdent("GHC.Internal.Types", "MkA");
    Ident conB = conIdent("GHC.Internal.Types", "MkB");
    AltType pairAlt = new AltType("alg", 2, pairTy, Rep.LIFTED);
    Expr body2 = new CaseE(new App(mk.id(), List.of()), binderOf(t, LIFTED), pairAlt,
        List.of(new Alt("data", conA, null, List.of(), new LitE(numLit("int", "9"))),
            defaultAlt(new LitE(numLit("int", "8")))));
    Bind bench2 = new Bind(topBinder("bench2", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(), body2, LIFTED, false));
    Doc base = freshDoc(List.of(thunk, bench2));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(pairTy.key(),
        new TyConEntry(pairTy, List.of(conA, conB), List.of(0, 1)));
    Map<String, Constructor> cons2 = new LinkedHashMap<>(base.constructors());
    cons2.put(conA.key(), new Constructor(conA, pairTy, 0, 0, List.of(), "tuple"));
    cons2.put(conB.key(), new Constructor(conB, pairTy, 1, 0, List.of(), "tuple"));
    Doc pre2 = new Doc(base.unit(), base.module(), base.requires(), base.bindings(),
        cons2, tycons, base.externals(), base.iface());
    JstgVerify.verify(pre2);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc post2 = JstgOpt.run(pre2, FoldCasePass.NAME, ctx2);
    JstgVerify.verify(post2);
    check(post2 == pre2, "b3.singlecon-uncovered-identical");
    check(ctx2.statsFor(FoldCasePass.NAME).rewrittenSites() == 0,
        "b3.singlecon-uncovered-zero");
  }

  // ------------------------------------------------------------ Gate 2
  // Regression + positive: the shared document scope still collapses the
  // single-hop forwarder call site; shadowed shapes keep the call.

  private static void gate2ForwarderSharedScope() throws Exception {
    Map<String, Object> gm = new LinkedHashMap<>();
    gm.put("entity", "external");
    gm.put("module", MODULE);
    gm.put("name", "extg");
    gm.put("ns", "v");
    gm.put("unit", UNIT);
    Ident g = new Ident(Json.render(gm), "external", UNIT, MODULE, "v", "extg", null, -1);
    Ident x = uq("x");
    Ident a = uq("a");
    Bind fwd = new Bind(topBinder("fwd", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(x, LIFTED)),
            new App(g, List.of(var(x))), LIFTED, false));
    Bind bench = new Bind(topBinder("bench", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, LIFTED)),
            new App(topBinder("fwd", LIFTED).id(), List.of(var(a))), LIFTED, false));
    Doc base = freshDoc(List.of(fwd, bench));
    Map<String, External> externals = new LinkedHashMap<>(base.externals());
    externals.put(g.key(), new External(g, 1, "", "", LIFTED, false));
    Doc pre = new Doc(base.unit(), base.module(), base.requires(), base.bindings(),
        base.constructors(), base.tycons(), externals, base.iface());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
    JstgVerify.verify(post);
    long fired = ctx.statsFor(ForwarderCallThroughPass.NAME).counters()
        .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
    check(fired == 1, "b3.forward-fires", "rewrote=" + fired);
    Expr got = bodyOf(post, "bench");
    check(got instanceof App ga && ga.fun().key().equals(g.key()),
        "b3.forward-retargeted");

    // Negative: a shadowed call site keeps the local call.
    Ident fwdKey = topBinder("fwd", LIFTED).id();
    Bind shadow = new Bind(topBinder("shadow", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, LIFTED)),
            new LetE(false, false,
                List.of(new Bind(binderOf(fwdKey, LIFTED),
                    new Closure("reentrant", "none", List.of(), List.of(),
                        new LitE(numLit("int", "1")), LIFTED, false))),
                new App(fwdKey, List.of(var(a)))),
            LIFTED, false));
    Doc pre2 = freshDoc(List.of(fwd, shadow));
    Map<String, External> externals2 = new LinkedHashMap<>(pre2.externals());
    externals2.put(g.key(), new External(g, 1, "", "", LIFTED, false));
    Doc pre2e = new Doc(pre2.unit(), pre2.module(), pre2.requires(), pre2.bindings(),
        pre2.constructors(), pre2.tycons(), externals2, pre2.iface());
    JstgVerify.verify(pre2e);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc post2 = JstgOpt.run(pre2e, ForwarderCallThroughPass.NAME, ctx2);
    JstgVerify.verify(post2);
    Expr got2 = bodyOf(post2, "shadow");
    check(got2 instanceof LetE, "b3.forward-shadow-kept");
  }

  // ------------------------------------------------------------ Gate 3
  // Negative: every owned pass leaves the trigger-free document alone.

  private static final List<String> OWNED_PASSES = List.of(
      CharBuilderSinkPass.NAME,
      ClosureEnvSlimPass.NAME,
      ConstructorSpecializePass.NAME,
      CountedArrayLoopPass.NAME,
      DemandProducerCloningPass.NAME,
      EnumFoldFusionPass.NAME,
      FoldCasePass.NAME,
      ForwarderCallThroughPass.NAME,
      GrinPointsToEvalDevirtPass.NAME,
      IntWordConstFoldPass.NAME,
      KnownHofSpecializePass.NAME,
      LambdaLiftPass.NAME,
      LoopBodyNormalizePass.NAME,
      PapForwardSplicePass.NAME,
      PeepholeLicmPass.NAME,
      ResultWrappedTmcPass.NAME,
      SaturatedTailCallPass.NAME,
      SmallWrapperInlinePass.NAME,
      StagedPapCompletePass.NAME,
      StreamFoldFusionPass.NAME);

  private static void gate3NoTriggerRefusals() throws Exception {
    Ident a = uq("a");
    Doc pre = freshDoc(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, INT)),
            new App(a, List.of()), INT, false))));
    JstgVerify.verify(pre);
    String before = Writer.write(pre);
    for (String pass : OWNED_PASSES) {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, pass, ctx);
      JstgVerify.verify(post);
      check(ctx.statsFor(pass).rewrittenSites() == 0,
          "b3.neg-" + pass + "-zero",
          "rewrote=" + ctx.statsFor(pass).rewrittenSites());
      check(Writer.write(post).equals(before), "b3.neg-" + pass + "-unchanged");
      check(post == pre, "b3.neg-" + pass + "-identical");
    }
  }

  // ------------------------------------------------------------ Gate 4
  // Positive: the real-corpus pipeline verifies clean and keeps folding.

  private static void gate4CorpusPipeline() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(main, "default", ctx);
    JstgVerify.verify(post);
    System.out.println("info b3.corpus totalRewrites=" + ctx.totalRewrites());
    check(ctx.totalRewrites() > 0, "b3.corpus-rewrites-nonzero",
        "total=" + ctx.totalRewrites());
  }

  // ------------------------------------------------------------ Gate 5
  // Positive: folded entry compiles, Loader-verifies, and executes.

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict verdict = admission.admitBind(doc, b);
          if (verdict.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + verdict.refusal());
          }
          verdicts.put(verdict.id().key(), verdict);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static long runEntryInts(Compiled c, String module, String entry, long[] args)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    List<String> argReps = new ArrayList<>();
    for (int i = 0; i < args.length; i++) {
      argReps.add("int");
    }
    Info info = new Linker(files).link(module, entry, args.length, argReps, List.of("int"));
    Fiber f = new Fiber(50_000, 1 << 20, false);
    if (!f.reserve(8, 16)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < args.length && i < 4; i++) {
      f.w[i] = args[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static void gate5ExecParity() throws Exception {
    Ident a = uq("a");
    Ident t = uq("t");
    Expr scrut = op("+#", List.of(new LitArg(numLit("int", "2")),
        new LitArg(numLit("int", "3"))), INT);
    Expr armRhs = op("+#", List.of(var(t), var(a)), INT);
    Expr body = new CaseE(scrut, binderOf(t, INT), primAlt(),
        List.of(defaultAlt(armRhs)));
    Doc pre = freshDoc(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, INT)),
            body, INT, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, IntWordConstFoldPass.NAME, ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    try {
      Loader.check(preC.cg().className, preC.cg().className, preC.bytes());
      ok("b3.exec-pre-loader");
    } catch (Throwable th) {
      check(false, "b3.exec-pre-loader", String.valueOf(th));
    }
    try {
      Loader.check(postC.cg().className, postC.cg().className, postC.bytes());
      ok("b3.exec-post-loader");
    } catch (Throwable th) {
      check(false, "b3.exec-post-loader", String.valueOf(th));
    }
    long preRes = runEntryInts(preC, MODULE, "bench", new long[] {7});
    long postRes = runEntryInts(postC, MODULE, "bench", new long[] {7});
    check(preRes == 12, "b3.exec-pre", "got " + preRes);
    check(postRes == 12, "b3.exec-post", "got " + postRes);
    check(preRes == postRes, "b3.exec-agree");
  }
}
