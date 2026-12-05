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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.ClosureEnvSlimPass;
import ghcjvm.compiler.opt.CountedArrayLoopPass;
import ghcjvm.compiler.opt.EnumFoldFusionPass;
import ghcjvm.compiler.opt.IntWordConstFoldPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import ghcjvm.compiler.opt.SaturatedTailCallPass;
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
 * Lane {@code perf(opt-passes-b3)} acceptance check.
 *
 * <p>Covers the B3 optimizer cost slice with a complete
 * {@code +}/{@code -}/regression triad. The slice removes redundant
 * compiler work — fused single-pass substitution, skipped re-sweeps and
 * pre-scans, lazy per-node lists, shared use histograms — while every
 * rewrite decision stays byte-identical:
 *
 * <ul>
 *   <li>regression: the single-walk {@code Substitution} returns the
 *       input expression identically when the substitution key is absent
 *       (the old two-walk version always rebuilt). The
 *       {@code b3.subst-identity-*} legs fail on the pre-slice passes
 *       and pass after; every behavior leg below passes on both.</li>
 *   <li>positive (+): substitution still fires and still refuses capture
 *       exactly as before; a {@code case}-of-literal still folds through
 *       the direct substitution path; a trigger-free document runs every
 *       owned pass with zero rewrites and byte-identical output; the
 *       real-corpus pipeline verifies clean with live rewrite stats; the
 *       folded entry compiles, Loader-verifies, and executes to its
 *       expected value both before and after the pass.</li>
 *   <li>negative (-): the capture veto still fails closed (null) instead
 *       of miscompiling, and every owned pass leaves the trigger-free
 *       document untouched.</li>
 * </ul>
 *
 * <p>Gate 1 (regression + positive, substitution): absent keys return the
 * identical reference (fails pre-slice); present keys substitute; capture
 * vetoes return null; the end-to-end case fold still fires.
 *
 * <p>Gate 2 (negative, refusals): the identity document
 * ({@code bench = \a -> a}) runs all ten owned passes with zero rewrites
 * and Writer-identical output.
 *
 * <p>Gate 3 (positive, real corpus): the {@code bytearray-compare-copy}
 * {@code Main} document runs the full default pipeline, verifies clean,
 * and keeps folding (constant masks), with deterministic stats.
 *
 * <p>Gate 4 (positive, backend + execution): the case-of-literal entry
 * compiles pre/post pass, Loader-verifies both, and executes to 12 on
 * input 7 in both.
 */
public final class PerfOptPassesB3Check {
  private PerfOptPassesB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1Substitution();
      gate2NoTriggerRefusals();
      gate3CorpusPipeline();
      gate4ExecParity();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfOptPassesB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfOptPassesB3Check PASSED");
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

  // ------------------------------------------------------------ Gate 1
  // Regression + positive: single-walk substitution decisions.

  /**
   * Invoke the package-private {@code Substitution.apply} reflectively:
   * the check lives in {@code ghcjvm.compiler} while the substitution
   * core is package-private in {@code ghcjvm.compiler.opt}, and widening
   * its visibility is out of scope. Reflection keeps the production API
   * untouched.
   */
  private static Expr substApply(Map<String, Arg> sub, Expr e) throws Exception {
    Class<?> cls = Class.forName("ghcjvm.compiler.opt.Substitution");
    java.lang.reflect.Method m =
        cls.getDeclaredMethod("apply", Map.class, Expr.class);
    m.setAccessible(true);
    return (Expr) m.invoke(null, sub, e);
  }

  private static void gate1Substitution() throws Exception {
    Ident f = uq("f");
    Ident x = uq("x");
    Ident absent = uq("absent");
    Expr rhs = new App(f, List.of(var(x)));

    // Absent keys return the identical reference (single-walk identity).
    // Fails on the pre-slice two-walk version, which always rebuilt.
    Expr litOut = substApply(Map.of(absent.key(), new LitArg(numLit("int", "1"))), rhs);
    check(litOut == rhs, "b3.subst-identity-absent-lit");
    Ident y = uq("y");
    Expr varOut = substApply(Map.of(absent.key(), new VarArg(y)), rhs);
    check(varOut == rhs, "b3.subst-identity-absent-var");

    // Present keys still substitute (behavior pin, green pre and post).
    Ident g = uq("g");
    Ident k = uq("k");
    Ident v = uq("v");
    Expr use = new App(g, List.of(var(k)));
    Expr fired = substApply(Map.of(k.key(), new VarArg(v)), use);
    check(fired instanceof App fa && fa.fun().key().equals(g.key())
        && fa.args().size() == 1 && fa.args().get(0) instanceof VarArg fv
        && fv.id().key().equals(v.key()),
        "b3.subst-fire-present");

    // Capture vetoes still fail closed with null (behavior pin).
    Ident r = uq("r");
    Ident cb = uq("cap");
    Expr capBody = new CaseE(new App(f, List.of()), binderOf(cb, LIFTED), primAlt(),
        List.of(defaultAlt(new App(r, List.of()))));
    Expr vetoed = substApply(Map.of(r.key(), new VarArg(cb)), capBody);
    check(vetoed == null, "b3.subst-capture-veto");

    // End-to-end case-of-literal fold through the direct substitution
    // path (behavior pin, green pre and post).
    Ident b = uq("b");
    Expr litRhs = new LitE(numLit("int", "9"));
    Expr foldBody = new CaseE(new LitE(numLit("int", "1")), binderOf(b, INT),
        primAlt(), List.of(defaultAlt(litRhs)));
    Doc pre = freshDoc(List.of(new Bind(topBinder("foldAbsent", INT),
        new Closure("reentrant", "none", List.of(), List.of(), foldBody, INT, false))));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, IntWordConstFoldPass.NAME, ctx);
    JstgVerify.verify(post);
    long primFolds = ctx.statsFor(IntWordConstFoldPass.NAME).counters()
        .getOrDefault("rewrote/" + IntWordConstFoldPass.PRIM_LIT_CASE, 0L);
    check(primFolds == 1, "b3.fold-absent-fires", "rewrote=" + primFolds);
    Expr gotBody = topBody(post);
    check(gotBody instanceof LitE le && "9".equals(le.lit().value()),
        "b3.fold-absent-value");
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

  // ------------------------------------------------------------ Gate 2
  // Negative: every owned pass leaves the trigger-free document alone.

  private static final List<String> OWNED_PASSES = List.of(
      CharBuilderSinkPass.NAME,
      ClosureEnvSlimPass.NAME,
      CountedArrayLoopPass.NAME,
      EnumFoldFusionPass.NAME,
      IntWordConstFoldPass.NAME,
      PeepholeLicmPass.NAME,
      ResultWrappedTmcPass.NAME,
      SaturatedTailCallPass.NAME,
      StagedPapCompletePass.NAME,
      StreamFoldFusionPass.NAME);

  private static void gate2NoTriggerRefusals() throws Exception {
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

  // ------------------------------------------------------------ Gate 3
  // Positive: the real-corpus pipeline verifies clean and keeps folding.

  private static void gate3CorpusPipeline() throws Exception {
    Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(main, "default", ctx);
    JstgVerify.verify(post);
    long folded = ctx.statsFor(IntWordConstFoldPass.NAME).counters()
        .getOrDefault("rewrote/" + IntWordConstFoldPass.CONST_OP_FOLD, 0L);
    System.out.println("info b3.corpus const-op-fold rewrote=" + folded
        + " totalRewrites=" + ctx.totalRewrites());
    System.out.println("info b3.corpus stats=" + ctx.toStatsJson(UNIT, MODULE));
    check(folded >= 1, "b3.corpus-folds-fire", "rewrote=" + folded);
    check(ctx.totalRewrites() > 0, "b3.corpus-rewrites-nonclick",
        "total=" + ctx.totalRewrites());
  }

  // ------------------------------------------------------------ Gate 4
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

  private static void gate4ExecParity() throws Exception {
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
