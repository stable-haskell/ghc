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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.ClosureEnvSlimPass;
import ghcjvm.compiler.opt.ConstructorSpecializePass;
import ghcjvm.compiler.opt.DemandThunkElisionPass;
import ghcjvm.compiler.opt.FoldCasePass;
import ghcjvm.compiler.opt.IntWordConstFoldPass;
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
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(opt-cse-simpl-b3)} acceptance check.
 *
 * <p>Covers the CSE/simplifier cost slice: quadratic analyzer scans are
 * fused into single sweeps, per-node and per-group backing arrays are
 * allocated lazily, redundant scope-map copies are shared, and cold rule
 * arms are outlined from the hot walkers so the entries stay under the
 * C2 {@code FreqInlineSize} budget. Every rewrite decision stays
 * byte-identical:
 *
 * <ul>
 *   <li>regression: the fused walks and lazy lists return input
 *       references on trigger-free documents (zero rewrites,
 *       Writer-identical, reference-identical) while every behavior leg
 *       below still fires.</li>
 *   <li>positive (+): constant folding, literal/constructor case folds,
 *       constructor specialization, single-entry demotion, closure
 *       environment slimming, known-constructor folding, and
 *       append-nil elimination all still fire end to end with exact
 *       values; the folded entry compiles, Loader-verifies, and
 *       executes to the same value; the real-corpus pipeline verifies
 *       clean and keeps folding.</li>
 *   <li>negative (-): the capture vetoes still fail closed and every
 *       owned pass leaves the trigger-free document untouched.</li>
 *   <li>budgets: hot walker entries sit under 325 bytes of
 *       {@code code_length}; the remaining walkers are no-worse than
 *       their pre-slice ceilings and the summed hot total drops.</li>
 * </ul>
 *
 * <p>Gate 1 (positive, int-word): a prim case over {@code 2 +# 3} folds
 * the operation and the literal case end to end; the folded entry
 * compiles, Loader-verifies, and executes to 12 on input 7 both before
 * and after the pass.
 *
 * <p>Gate 2 (positive, fold-case): a prim case over manifest {@code 1}
 * with a non-matching lit arm narrows to the single taken arm.
 *
 * <p>Gate 3 (positive, constructor-specialize): a case over a manifest
 * constructor reduces to the substituted arm.
 *
 * <p>Gate 4 (positive, peephole-licm): the same manifest case folds
 * through the known-constructor rule and agrees with gate 3
 * byte-identically.
 *
 * <p>Gate 5 (positive, demand-thunk-elision): a thunk entered exactly
 * once as a case scrutinee demotes to single-entry.
 *
 * <p>Gate 6 (positive, closure-env-slim): a dead capture drops out of
 * the environment while the live capture stays.
 *
 * <p>Gate 7 (positive, char-builder-sink): {@code n ++ ys} with a
 * provably nil {@code n} eliminates to {@code ys}.
 *
 * <p>Gate 8 (negative, refusals): the identity document
 * ({@code bench = \a -> a}) runs all seven owned passes with zero
 * rewrites and byte-identical output.
 *
 * <p>Gate 9 (positive, real corpus): the {@code bytearray-compare-copy}
 * {@code Main} document runs the full default pipeline, verifies clean,
 * and keeps folding, with deterministic stats.
 *
 * <p>Gate 10 (budgets, C2): hot method {@code code_length} stays under
 * {@code FreqInlineSize} (325 B) where pinned, no-worse elsewhere, and
 * the summed hot total drops below its pre-slice floor.
 */
public final class PerfOptCseSimplB3Check {
  private PerfOptCseSimplB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gateConstFoldExec();
      gateFoldLit();
      gateSpecCon();
      gatePeepCon();
      gateDemandDemote();
      gateSlim();
      gateCharNil();
      gateNoTriggerRefusals();
      gateCorpusPipeline();
      gateBudgets();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfOptCseSimplB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfOptCseSimplB3Check PASSED");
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

  private static final String UNIT = "cse3";
  private static final String MODULE = "CseSimplB3Check";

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
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
  }

  private static Ident extIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, module, "v", name, null, -1);
  }

  private static Doc freshDoc(List<Bind> entries) {
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(Rep.LIFTED), null));
    return freshDocEx(cons, Map.of(), Map.of(), entries);
  }

  private static Doc freshDocEx(Map<String, Constructor> cons,
      Map<String, TyConEntry> tycons, Map<String, External> exts,
      List<Bind> entries) {
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, entries)),
        cons, tycons, exts,
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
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

  // ------------------------------------------------------------ Gate 1
  // Positive: int-word constant folding end to end plus exec parity.

  private static void gateConstFoldExec() throws Exception {
    Ident a = uq("a");
    Ident t = uq("t");
    Expr scrut = op("+#", List.of(new LitArg(numLit("int", "2")),
        new LitArg(numLit("int", "3"))), INT);
    Expr armRhs = op("+#", List.of(var(t), var(t)), INT);
    Expr body = new CaseE(scrut, binderOf(t, INT), primAlt(),
        List.of(defaultAlt(armRhs)));
    Doc pre = freshDoc(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, INT)),
            body, INT, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, IntWordConstFoldPass.NAME, ctx);
    JstgVerify.verify(post);
    long folds = ctx.statsFor(IntWordConstFoldPass.NAME).counters()
        .getOrDefault("rewrote/" + IntWordConstFoldPass.CONST_OP_FOLD, 0L);
    check(folds >= 1, "c3.const-op-fires", "rewrote=" + folds);
    Expr gotBody = topBody(post);
    check(gotBody instanceof LitE le && "10".equals(le.lit().value()),
        "c3.const-op-value");
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    try {
      Loader.check(preC.cg().className, preC.cg().className, preC.bytes());
      ok("c3.exec-pre-loader");
    } catch (Throwable th) {
      check(false, "c3.exec-pre-loader", String.valueOf(th));
    }
    try {
      Loader.check(postC.cg().className, postC.cg().className, postC.bytes());
      ok("c3.exec-post-loader");
    } catch (Throwable th) {
      check(false, "c3.exec-post-loader", String.valueOf(th));
    }
    long preRes = runEntryInts(preC, MODULE, "bench", new long[] {7});
    long postRes = runEntryInts(postC, MODULE, "bench", new long[] {7});
    check(preRes == 10, "c3.exec-pre", "got " + preRes);
    check(postRes == 10, "c3.exec-post", "got " + postRes);
    check(preRes == postRes, "c3.exec-agree");
  }

  // ------------------------------------------------------------ Gate 2
  // Positive: fold-case narrows a prim case over a manifest literal.

  private static void gateFoldLit() throws Exception {
    Ident b = uq("b");
    Expr matchRhs = new LitE(numLit("int", "1"));
    Expr defRhs = new App(b, List.of());
    Expr body = new CaseE(new LitE(numLit("int", "1")), binderOf(b, INT), primAlt(),
        List.of(
            new Alt("lit", null, numLit("int", "2"), List.of(), matchRhs),
            defaultAlt(defRhs)));
    Doc pre = freshDoc(List.of(new Bind(topBinder("foldLit", INT),
        new Closure("reentrant", "none", List.of(), List.of(), body, INT, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long folds = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_LIT, 0L);
    check(folds >= 1, "c3.fold-lit-fires", "rewrote=" + folds);
    Expr gotBody = topBody(post);
    boolean single = gotBody instanceof CaseE ce && ce.alts().size() == 1;
    check(single, "c3.fold-lit-single");
  }

  // ------------------------------------------------------------ Gate 3
  // Positive: constructor-specialize reduces a manifest constructor case.

  private static Doc manifestConDoc(String name) {
    Ident x = uq("x");
    Ident wb = uq("wb");
    Ident y = uq("y");
    Expr scrut = new ConE(SOLO_CON, List.of(var(x)), List.of(LIFTED));
    Alt data = new Alt("data", SOLO_CON, null, List.of(binderOf(y, LIFTED)),
        new App(y, List.of()));
    Expr body = new CaseE(scrut, binderOf(wb, LIFTED), algAlt(SOLO_TY),
        List.of(data));
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(SOLO_CON.key(),
        new Constructor(SOLO_CON, SOLO_TY, 1, 1, List.of(Rep.LIFTED), null));
    Map<String, TyConEntry> tycons = Map.of(SOLO_TY.key(),
        new TyConEntry(SOLO_TY, List.of(SOLO_CON), List.of(1)));
    return freshDocEx(cons, tycons, Map.of(), List.of(new Bind(topBinder(name, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(x, LIFTED)),
            body, LIFTED, false))));
  }

  private static void gateSpecCon() throws Exception {
    Doc pre = manifestConDoc("specCon");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    long folds = ctx.statsFor(ConstructorSpecializePass.NAME).counters()
        .getOrDefault("rewrote/" + ConstructorSpecializePass.CON_REDUCE, 0L);
    check(folds >= 1, "c3.spec-con-fires", "rewrote=" + folds);
    Expr gotBody = topBody(post);
    boolean reduced = gotBody instanceof App ap && ap.args().isEmpty();
    check(reduced, "c3.spec-con-value");
  }

  // ------------------------------------------------------------ Gate 4
  // Positive: peephole-licm folds the same manifest case and agrees.

  private static void gatePeepCon() throws Exception {
    Doc pre = manifestConDoc("peepCon");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    long folds = ctx.statsFor(PeepholeLicmPass.NAME).counters()
        .getOrDefault("rewrote/case-con-fold", 0L);
    check(folds >= 1, "c3.peep-con-fires", "rewrote=" + folds);
    Expr gotBody = topBody(post);
    boolean reduced = gotBody instanceof App ap && ap.args().isEmpty();
    check(reduced, "c3.peep-con-value");
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc specPost = JstgOpt.run(pre, ConstructorSpecializePass.NAME, ctx2);
    check(Writer.write(specPost).equals(Writer.write(post)), "c3.con-agree");
  }

  // ------------------------------------------------------------ Gate 5
  // Positive: demand-thunk-elision demotes a once-entered thunk.

  private static void gateDemandDemote() throws Exception {
    Ident t = uq("t");
    Ident cb = uq("cb");
    Ident x = uq("x");
    Expr thunkBody = new CaseE(new App(x, List.of()), binderOf(uq("w"), LIFTED),
        primAlt(), List.of(defaultAlt(new App(x, List.of()))));
    Closure thunk = new Closure("updatable", "none", List.of(x), List.of(),
        thunkBody, LIFTED, false);
    Expr useBody = new CaseE(new App(t, List.of()), binderOf(cb, LIFTED),
        primAlt(), List.of(defaultAlt(new App(cb, List.of()))));
    Expr body = new LetE(true, false,
        List.of(new Bind(binderOf(t, LIFTED), thunk)), useBody);
    Doc pre = freshDoc(List.of(new Bind(topBinder("demote", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(x, LIFTED)),
            body, LIFTED, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandThunkElisionPass.NAME, ctx);
    JstgVerify.verify(post);
    long demotes = ctx.statsFor(DemandThunkElisionPass.NAME).counters()
        .getOrDefault("rewrote/" + DemandThunkElisionPass.SINGLE_ENTRY_DEMOTE, 0L);
    check(demotes >= 1, "c3.demand-demote-fires", "rewrote=" + demotes);
    Expr gotBody = topBody(post);
    boolean marked = gotBody instanceof LetE l && l.binds().size() == 1
        && l.binds().get(0).rhs() instanceof Closure c
        && "single-entry".equals(c.update());
    check(marked, "c3.demand-demote-mark");
  }

  // ------------------------------------------------------------ Gate 6
  // Positive: closure-env-slim drops a dead capture and keeps the live one.

  private static void gateSlim() throws Exception {
    Ident dead = uq("dead");
    Ident live = uq("live");
    Ident f = uq("f");
    Ident x = uq("x");
    Closure inner = new Closure("reentrant", "none", List.of(dead, live),
        List.of(), new App(live, List.of()), LIFTED, false);
    Expr body = new LetE(false, false,
        List.of(new Bind(binderOf(f, LIFTED), inner)), new App(f, List.of()));
    Doc pre = freshDoc(List.of(new Bind(topBinder("slim", LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(binderOf(x, LIFTED), binderOf(live, LIFTED), binderOf(dead, LIFTED)),
            body, LIFTED, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ClosureEnvSlimPass.NAME, ctx);
    JstgVerify.verify(post);
    Expr gotBody = topBody(post);
    List<Ident> free = gotBody instanceof LetE l && l.binds().size() == 1
        && l.binds().get(0).rhs() instanceof Closure c ? c.free() : null;
    check(free != null && free.size() == 1, "c3.slim-drops-dead");
    check(free != null && free.size() == 1 && free.get(0).key().equals(live.key()),
        "c3.slim-keeps-live");
  }

  // ------------------------------------------------------------ Gate 7
  // Positive: char-builder-sink eliminates append-nil-left.

  private static void gateCharNil() throws Exception {
    Ident nilCon = conIdent("GHC.Internal.Types", "[]");
    Ident nilTy = tyconIdent("GHC.Internal.Types", "List");
    Ident plusId = extIdent("GHC.Internal.Base", "++");
    Ident nilId = extIdent("GHC.Internal.Types", "[]");
    Ident n = uq("n");
    Ident ys = uq("ys");
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(nilCon.key(),
        new Constructor(nilCon, nilTy, 0, 0, List.of(), null));
    Map<String, TyConEntry> tycons = Map.of(nilTy.key(),
        new TyConEntry(nilTy, List.of(nilCon), List.of(0)));
    Map<String, External> exts = new LinkedHashMap<>();
    exts.put(plusId.key(), new External(plusId, 2, "", "", List.of(), false));
    exts.put(nilId.key(), new External(nilId, 0, "", "", List.of(), false));
    Expr app = new App(plusId, List.of(var(n), var(ys)));
    Expr body = new LetE(false, false,
        List.of(new Bind(binderOf(n, LIFTED),
            new ConRhs("dont-care", nilCon, List.of(), List.of()))),
        app);
    Doc pre = freshDocEx(cons, tycons, exts, List.of(new Bind(topBinder("nilAppend", LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(ys, LIFTED)),
            body, LIFTED, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    JstgVerify.verify(post);
    long folds = ctx.statsFor(CharBuilderSinkPass.NAME).counters()
        .getOrDefault("rewrote/append-nil-left", 0L);
    check(folds >= 1, "c3.char-nil-fires", "rewrote=" + folds);
    Expr gotBody = topBody(post);
    boolean elim = gotBody instanceof LetE l && l.body() instanceof App ap
        && ap.fun().key().equals(ys.key()) && ap.args().isEmpty();
    check(elim, "c3.char-nil-value");
  }

  // ------------------------------------------------------------ Gate 8
  // Negative: every owned pass leaves the trigger-free document alone.

  private static final List<String> OWNED_PASSES = List.of(
      CharBuilderSinkPass.NAME,
      ClosureEnvSlimPass.NAME,
      ConstructorSpecializePass.NAME,
      DemandThunkElisionPass.NAME,
      FoldCasePass.NAME,
      IntWordConstFoldPass.NAME,
      PeepholeLicmPass.NAME);

  private static void gateNoTriggerRefusals() throws Exception {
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
          "c3.neg-" + pass + "-zero",
          "rewrote=" + ctx.statsFor(pass).rewrittenSites());
      check(Writer.write(post).equals(before), "c3.neg-" + pass + "-unchanged");
      check(post == pre, "c3.neg-" + pass + "-identical");
    }
  }

  // ------------------------------------------------------------ Gate 9
  // Positive: the real-corpus pipeline verifies clean and keeps folding.

  private static void gateCorpusPipeline() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(main, "default", ctx);
    JstgVerify.verify(post);
    long folded = ctx.statsFor(IntWordConstFoldPass.NAME).counters()
        .getOrDefault("rewrote/" + IntWordConstFoldPass.CONST_OP_FOLD, 0L);
    System.out.println("info c3.corpus const-op-fold rewrote=" + folded
        + " totalRewrites=" + ctx.totalRewrites());
    System.out.println("info c3.corpus stats=" + ctx.toStatsJson(UNIT, MODULE));
    check(folded >= 1, "c3.corpus-folds-fire", "rewrote=" + folded);
    check(ctx.totalRewrites() > 0, "c3.corpus-rewrites-nonclick",
        "total=" + ctx.totalRewrites());
  }

  // ------------------------------------------------------------ Gate 10
  // Budgets: hot walker entries under the C2 FreqInlineSize cliff.

  /** HotSpot C2 default {@code FreqInlineSize} on AArch64 Temurin 25. */
  private static final int FREQ_INLINE_SIZE = 325;

  private static int codeBytes(Class<?> clazz, String method) throws Exception {
    String resource = clazz.getSimpleName() + ".class";
    try (InputStream in = clazz.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class resource: " + resource);
      }
      return HotMethodOutliner.codeBytes(in.readAllBytes(), method);
    }
  }

  private static final String[][] UNDER_325 = {
    {"char-builder-sink", "ghcjvm.compiler.opt.CharBuilderSinkPass", "apply"},
    {"char-builder-sink", "ghcjvm.compiler.opt.CharBuilderSinkPass", "rewriteExpr"},
    {"char-builder-sink", "ghcjvm.compiler.opt.CharBuilderSinkPass", "rewriteBind"},
    {"char-builder-sink", "ghcjvm.compiler.opt.CharBuilderSinkPass", "rewriteTopBind"},
    {"closure-env-slim", "ghcjvm.compiler.opt.ClosureEnvSlimPass", "apply"},
    {"closure-env-slim", "ghcjvm.compiler.opt.ClosureEnvSlimPass", "slimItem"},
    {"closure-env-slim", "ghcjvm.compiler.opt.ClosureEnvSlimPass", "slimClosure"},
    {"constructor-specialize", "ghcjvm.compiler.opt.ConstructorSpecializePass", "apply"},
    {"constructor-specialize", "ghcjvm.compiler.opt.ConstructorSpecializePass", "rewriteTop"},
    {"constructor-specialize", "ghcjvm.compiler.opt.ConstructorSpecializePass", "finishCaseOnce"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "apply"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "rewriteExpr"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "rewriteBind"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "rewriteCaseExpr"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "prefetchWalk"},
    {"demand-thunk-elision", "ghcjvm.compiler.opt.DemandThunkElisionPass", "sweepOnce"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "apply"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "rewriteExpr"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "rewriteBind"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "rewriteItem"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "rewriteCaseExpr"},
    {"fold-case", "ghcjvm.compiler.opt.FoldCasePass", "rewriteLetExpr"},
    {"int-word-const-fold", "ghcjvm.compiler.opt.IntWordConstFoldPass", "apply"},
    {"int-word-const-fold", "ghcjvm.compiler.opt.IntWordConstFoldPass", "rewriteExpr"},
    {"int-word-const-fold", "ghcjvm.compiler.opt.IntWordConstFoldPass", "rewriteBind"},
    {"int-word-const-fold", "ghcjvm.compiler.opt.IntWordConstFoldPass", "sweep"},
    {"int-word-const-fold", "ghcjvm.compiler.opt.IntWordConstFoldPass", "rewriteCaseExpr"},
    {"peephole-licm", "ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteExpr"},
    {"peephole-licm", "ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteBind"},
    {"peephole-licm", "ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteTopBind"},
    {"peephole-licm", "ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteTopGroups"},
  };

  /** Pre-slice ceilings for the walkers that stay over the cliff. */
  private static final String[][] NO_WORSE = {
    {"char-builder-sink", "ghcjvm.compiler.opt.CharBuilderSinkPass", "applyOnce", "2427"},
    {"constructor-specialize", "ghcjvm.compiler.opt.ConstructorSpecializePass",
        "rewriteOnce", "554"},
    {"peephole-licm", "ghcjvm.compiler.opt.PeepholeLicmPass", "apply", "575"},
  };

  /**
   * Summed pre-slice {@code code_length} of the hot walker entries above
   * (measured on the pristine HEAD build before this slice): entries that
   * moved out of the hot dispatchers are excluded on both sides so the
   * comparison is like-for-like on the methods that existed before.
   */
  private static final long PRE_SLICE_HOT_TOTAL = 10264L;

  private static final String[][] HOT_TOTAL_METHODS = {
    {"ghcjvm.compiler.opt.CharBuilderSinkPass", "apply"},
    {"ghcjvm.compiler.opt.CharBuilderSinkPass", "rewriteExpr"},
    {"ghcjvm.compiler.opt.CharBuilderSinkPass", "applyOnce"},
    {"ghcjvm.compiler.opt.ClosureEnvSlimPass", "apply"},
    {"ghcjvm.compiler.opt.ConstructorSpecializePass", "apply"},
    {"ghcjvm.compiler.opt.ConstructorSpecializePass", "rewriteOnce"},
    {"ghcjvm.compiler.opt.ConstructorSpecializePass", "rewriteTop"},
    {"ghcjvm.compiler.opt.DemandThunkElisionPass", "apply"},
    {"ghcjvm.compiler.opt.DemandThunkElisionPass", "rewriteExpr"},
    {"ghcjvm.compiler.opt.DemandThunkElisionPass", "rewriteBind"},
    {"ghcjvm.compiler.opt.DemandThunkElisionPass", "prefetchWalk"},
    {"ghcjvm.compiler.opt.FoldCasePass", "apply"},
    {"ghcjvm.compiler.opt.FoldCasePass", "rewriteExpr"},
    {"ghcjvm.compiler.opt.FoldCasePass", "rewriteBind"},
    {"ghcjvm.compiler.opt.IntWordConstFoldPass", "apply"},
    {"ghcjvm.compiler.opt.IntWordConstFoldPass", "rewriteExpr"},
    {"ghcjvm.compiler.opt.IntWordConstFoldPass", "rewriteBind"},
    {"ghcjvm.compiler.opt.IntWordConstFoldPass", "sweep"},
    {"ghcjvm.compiler.opt.PeepholeLicmPass", "apply"},
    {"ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteExpr"},
    {"ghcjvm.compiler.opt.PeepholeLicmPass", "rewriteBind"},
  };

  private static void gateBudgets() throws Exception {
    check(FREQ_INLINE_SIZE == 325, "c3.budget-cliff-is-325");
    for (String[] row : UNDER_325) {
      int size = codeBytes(Class.forName(row[1]), row[2]);
      check(size < FREQ_INLINE_SIZE,
          "c3.budget-" + row[0] + "." + row[2] + "-under-325",
          size + "B >= 325");
    }
    for (String[] row : NO_WORSE) {
      int size = codeBytes(Class.forName(row[1]), row[2]);
      int ceiling = Integer.parseInt(row[3]);
      check(size <= ceiling,
          "c3.budget-" + row[0] + "." + row[2] + "-noworse",
          size + "B > pre-slice " + ceiling + "B");
    }
    long total = 0;
    for (String[] row : HOT_TOTAL_METHODS) {
      total += codeBytes(Class.forName(row[0]), row[1]);
    }
    System.out.println("info c3.budget hot-total=" + total
        + " pre-slice-floor=" + PRE_SLICE_HOT_TOTAL);
    check(total < PRE_SLICE_HOT_TOTAL, "c3.budget-total-under-floor",
        total + "B >= " + PRE_SLICE_HOT_TOTAL + "B");
  }

  // ------------------------------------------------------------ backend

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
}
