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
import ghcjvm.compiler.opt.IntWordConstFoldPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.JstgVerifyException;
import ghcjvm.compiler.opt.LambdaLiftPass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PapForwardSplicePass;
import ghcjvm.compiler.opt.SaturatedTailCallPass;
import ghcjvm.compiler.opt.StagedPapCompletePass;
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
import java.util.Set;

/**
 * Lane {@code perf(opt-lambda-verify-b3)} acceptance check.
 *
 * <p>Covers the B3 optimizer cost slice over the lambda-lift, staged-PAP,
 * saturated-tail-call, substitution, verification, facts-carry, and
 * stats-context paths: redundant compiler work removed while every
 * rewrite and refusal decision stays byte-identical:
 *
 * <ul>
 *   <li>{@code Substitution} skips binder accumulation entirely for
 *       literal-only maps (Note [Bound-free substitution fast
 *       path]);</li>
 *   <li>{@code JstgVerify} shares one working scope map per
 *       {@code CaseE}/{@code LetE} instead of copying per alternative
 *       and group, fails fast on the first uncaptured reference, and
 *       builds failure text only on failing paths (Notes [Copy-free
 *       verifier scopes] and [Cold verifier diagnostics]);</li>
 *   <li>{@code LambdaLiftPass} threads one shared scope map plus one
 *       shared local-function set through the lift, saturation, and
 *       call-rewrite descents (Note [Depth-counted lift scopes]);</li>
 *   <li>{@code PapForwardSplicePass} and {@code
 *       StagedPapCompletePass} share scope sets, tick paths, closure
 *       stacks, and probe sets across their rewrite, search, and
 *       mention walks (Notes [Shared working scopes in
 *       pap-forward-splice] and [Shared working scopes in
 *       staged-pap-complete]);</li>
 *   <li>{@code SaturatedTailCallPass} shares one shadow set across
 *       its site rewrite (Note [Shared shadow set in
 *       saturated-tail-call rewrite]);</li>
 *   <li>{@code JstgOpt} files the empty facts intake directly when the
 *       input filed none and keeps pre/post-pass attribution in cold
 *       static gates (Notes [Facts-carry fast path] and [Outlined
 *       lint gates]);</li>
 *   <li>{@code OptCtx} keeps one counter row per pass instead of three
 *       parallel maps (Note [Single-row pass counters]).</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping:
 *
 * <ul>
 *   <li>regression: the new remediation members (bound-set fast path,
 *       depth-counted scope helpers, shared-scope helpers, facts fast
 *       path, outlined lint gates, cold diagnostic builders,
 *       single-row counters) fail first on the pre-slice passes and
 *       pass after.</li>
 *   <li>positive (+): substitution still fires and still refuses
 *       capture; every owned pass still fires on its eligible shape
 *       and every rewritten document verifies; the real-corpus
 *       default pipeline verifies clean and is deterministic; the
 *       staged-PAP pre/post pair Loader-verifies and executes to the
 *       same value.</li>
 *   <li>negative (-): the trigger-free document runs all four owned
 *       passes with zero rewrites and byte-identical output; the
 *       capture veto and the uncaptured-free refusal still fail
 *       closed; {@code "none"} stays identity.</li>
 * </ul>
 */
public final class PerfOptLambdaVerifyB3Check {
  private PerfOptLambdaVerifyB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1Reflection();
      gate2Substitution();
      gate3PassFires();
      gate4NoTriggerRefusals();
      gate5CorpusPipeline();
      gate6ExecParity();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfOptLambdaVerifyB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfOptLambdaVerifyB3Check PASSED");
    }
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

  private static final String UNIT = "plvb3";
  private static final String MODULE = "Plvb3Check";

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

  private static Ident topId(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, MODULE, "v", name, null, -1);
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

  private static Binder topBinder(String name, List<Rep> reps) {
    return new Binder(topId(name), reps, true);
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

  private static Doc docWith(List<Bind> binds, Map<String, External> externals) {
    return new Doc(UNIT, MODULE, List.of(), List.of(new BindGroup(false, binds)),
        Map.of(), Map.of(), externals,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static int countTopBinds(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
  }

  private static int countFunTargets(Doc doc, String key) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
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

  // ------------------------------------------------------------ Gate 1
  // Regression: the new remediation members exist (fail pre-slice).

  private static void gate1Reflection() throws Exception {
    Class<?> subst = Class.forName("ghcjvm.compiler.opt.Substitution");
    try {
      subst.getDeclaredMethod("boundSetFor", Set.class);
      check(true, "b3.subst-bound-pool");
    } catch (NoSuchMethodException e) {
      check(false, "b3.subst-bound-pool", "bound-free fast path missing");
    }
    try {
      subst.getDeclaredMethod("boundAdd", Set.class, String.class);
      check(true, "b3.subst-bound-add");
    } catch (NoSuchMethodException e) {
      check(false, "b3.subst-bound-add", "null-guarded bound add missing");
    }
    Class<?> lift = Class.forName("ghcjvm.compiler.opt.LambdaLiftPass");
    String[] liftMembers = {"scopePush", "scopePop", "fnsHide", "fnsRestore"};
    Class<?>[][] liftSigs = {
        {Map.class, String.class, Binder.class},
        {Map.class, String.class, Binder.class, boolean.class},
        {Set.class, String.class},
        {Set.class, String.class, boolean.class}};
    for (int i = 0; i < liftMembers.length; i++) {
      try {
        lift.getDeclaredMethod(liftMembers[i], liftSigs[i]);
        check(true, "b3.lift-" + liftMembers[i]);
      } catch (NoSuchMethodException e) {
        check(false, "b3.lift-" + liftMembers[i], "depth-counted scope helper missing");
      }
    }
    String[] sharedPasses = {
        "ghcjvm.compiler.opt.PapForwardSplicePass",
        "ghcjvm.compiler.opt.StagedPapCompletePass",
        "ghcjvm.compiler.opt.SaturatedTailCallPass"};
    String[] sharedShort = {"b3.pap", "b3.staged", "b3.sattail"};
    String[] sharedMembers = {"scopeAdd", "scopePushBinds", "scopePushBinderKeys"};
    Class<?>[][] sharedSigs = {
        {Set.class, String.class},
        {Set.class, List.class},
        {Set.class, List.class}};
    for (int p = 0; p < sharedPasses.length; p++) {
      Class<?> cls = Class.forName(sharedPasses[p]);
      for (int i = 0; i < sharedMembers.length; i++) {
        try {
          cls.getDeclaredMethod(sharedMembers[i], sharedSigs[i]);
          check(true, sharedShort[p] + "-" + sharedMembers[i]);
        } catch (NoSuchMethodException e) {
          check(false, sharedShort[p] + "-" + sharedMembers[i],
              "shared working-scope helper missing");
        }
      }
    }
    Class<?> jstgOpt = Class.forName("ghcjvm.compiler.opt.JstgOpt");
    try {
      jstgOpt.getDeclaredMethod("carryEmpty",
          ghcjvm.compiler.Jstg.Doc.class, ghcjvm.compiler.Jstg.Doc.class);
      check(true, "b3.opt-carry-empty");
    } catch (NoSuchMethodException e) {
      check(false, "b3.opt-carry-empty", "facts-carry fast path missing");
    }
    try {
      jstgOpt.getDeclaredMethod("verifyBeforePasses", List.class,
          ghcjvm.compiler.Jstg.Doc.class);
      check(true, "b3.opt-verify-before");
    } catch (NoSuchMethodException e) {
      check(false, "b3.opt-verify-before", "outlined lint gate missing");
    }
    try {
      Class<?> pass = Class.forName("ghcjvm.compiler.opt.JstgPass");
      jstgOpt.getDeclaredMethod("verifyAfterPass", pass,
          ghcjvm.compiler.Jstg.Doc.class);
      check(true, "b3.opt-verify-after");
    } catch (NoSuchMethodException | ClassNotFoundException e) {
      check(false, "b3.opt-verify-after", "outlined lint gate missing");
    }
    Class<?> checker = Class.forName("ghcjvm.compiler.opt.JstgVerify$Checker");
    try {
      checker.getDeclaredMethod("needVarBound", String.class, Map.class);
      check(true, "b3.verify-need-var");
    } catch (NoSuchMethodException e) {
      check(false, "b3.verify-need-var", "cold bound probe missing");
    }
    try {
      checker.getDeclaredMethod("needFunBound", String.class, Map.class);
      check(true, "b3.verify-need-fun");
    } catch (NoSuchMethodException e) {
      check(false, "b3.verify-need-fun", "cold bound probe missing");
    }
    try {
      checker.getDeclaredMethod("coldUnboundVar", String.class);
      check(true, "b3.verify-cold-var");
    } catch (NoSuchMethodException e) {
      check(false, "b3.verify-cold-var", "cold diagnostic builder missing");
    }
    try {
      checker.getDeclaredMethod("coldUnboundFun", String.class);
      check(true, "b3.verify-cold-fun");
    } catch (NoSuchMethodException e) {
      check(false, "b3.verify-cold-fun", "cold diagnostic builder missing");
    }
    try {
      Class.forName("ghcjvm.compiler.opt.OptCtx$Row");
      check(true, "b3.optctx-row");
    } catch (ClassNotFoundException e) {
      check(false, "b3.optctx-row", "single-row counters missing");
    }
    try {
      Class<?> ctx = Class.forName("ghcjvm.compiler.opt.OptCtx");
      ctx.getDeclaredField("MATCHED_PREFIX");
      ctx.getDeclaredField("REWROTE_PREFIX");
      ctx.getDeclaredField("HEX");
      check(true, "b3.optctx-consts");
    } catch (NoSuchFieldException e) {
      check(false, "b3.optctx-consts", "hoisted counter constants missing");
    }
  }

  // ------------------------------------------------------------ Gate 2
  // Positive + regression: substitution decisions are unchanged.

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

  private static void gate2Substitution() throws Exception {
    Ident f = uq("f");
    Ident x = uq("x");
    Ident absent = uq("absent");
    Expr rhs = new App(f, List.of(var(x)));

    // Absent keys return the identical reference (single-walk identity,
    // now also covering the bound-free fast path for literal-only maps).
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
  }

  // ------------------------------------------------------------ Gate 3
  // Positive: every owned pass still fires on its eligible shape.

  private static void gate3PassFires() {
    gate3LambdaLift();
    gate3PapForwardSplice();
    gate3StagedPapComplete();
    gate3SaturatedTailCall();
  }

  /** Eligible lift: a local reentrant loop capturing one outer variable. */
  private static void gate3LambdaLift() {
    Ident t = uq("t");
    Ident x = uq("x");
    Ident f = uq("f");
    Closure fCl = new Closure("reentrant", "none", List.of(t), List.of(binderOf(x, INT)),
        op("+#", List.of(var(x), var(t)), INT), INT, false);
    Doc pre = docWith(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(t, INT)),
            new LetE(false, false, List.of(new Bind(new Binder(f, INT, false), fCl)),
                new App(f, List.of(new LitArg(numLit("int", "7"))))),
            INT, false))),
        Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LambdaLiftPass.NAME, ctx);
    JstgVerify.verify(post);
    check(countTopBinds(post) == countTopBinds(pre) + 1, "b3.lift-floats",
        "top binds " + countTopBinds(pre) + " -> " + countTopBinds(post));
    check(ctx.statsFor(LambdaLiftPass.NAME).rewrittenSites() == 1, "b3.lift-rewrites-once",
        "rewrote=" + ctx.statsFor(LambdaLiftPass.NAME).rewrittenSites());
  }

  /** Eligible forward splice: a let-staged unknown-callee application. */
  private static void gate3PapForwardSplice() {
    Ident z = uq("z");
    Ident f = uq("f");
    Ident e = extId("ext-unit", "ExtMod", "extPlus");
    Closure fCl = new Closure("reentrant", "none", List.of(), List.of(),
        new App(e, List.of(new LitArg(numLit("int", "1")))), INT, false);
    Doc pre = docWith(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(z, INT)),
            new LetE(false, false, List.of(new Bind(new Binder(f, INT, false), fCl)),
                new App(f, List.of(new LitArg(numLit("int", "5"))))),
            INT, false))),
        Map.of(e.key(), new External(e, 0, "", "", List.of(), false)));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(PapForwardSplicePass.NAME).rewrittenSites() == 1,
        "b3.pap-rewrites-once",
        "rewrote=" + ctx.statsFor(PapForwardSplicePass.NAME).rewrittenSites());
    check(countFunTargets(post, f.key()) == 0, "b3.pap-drops-staging");
    check(countFunTargets(post, e.key()) == 1, "b3.pap-fuses-call");
  }

  /** Eligible staged completion: a let-staged known-arity application. */
  private static void gate3StagedPapComplete() {
    Doc pre = stagedDoc("comb");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites() == 1,
        "b3.spc-rewrites-once",
        "rewrote=" + ctx.statsFor(StagedPapCompletePass.NAME).rewrittenSites());
    check(countFunTargets(post, topId("comb").key()) == 1, "b3.spc-completes-call");
    check(countFunTargets(post, lastStagingKey) == 0, "b3.spc-drops-staging");
  }

  /** Key of the staging binder in the last {@link #stagedDoc} build. */
  private static String lastStagingKey;

  /** Known-arity staging document shared by the fire and exec gates. */
  private static Doc stagedDoc(String callee) {
    Ident x = uq("x");
    Ident y = uq("y");
    Ident z = uq("z");
    Ident p = uq("p");
    lastStagingKey = p.key();
    Ident calleeId = topId(callee);
    Closure calleeCl = new Closure("reentrant", "none", List.of(),
        List.of(binderOf(x, INT), binderOf(y, INT)),
        op("+#", List.of(var(x), var(y)), INT), INT, false);
    // Updatable, like every real frontend staging thunk (Admission
    // refuses reentrant let-bound closures).
    Closure stageCl = new Closure("updatable", "none", List.of(z), List.of(),
        new App(calleeId, List.of(var(z))), INT, false);
    Bind entry = new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(z, INT)),
            new LetE(false, false, List.of(new Bind(new Binder(p, INT, false), stageCl)),
                new App(p, List.of(new LitArg(numLit("int", "3"))))),
            INT, false));
    return docWith(List.of(new Bind(new Binder(calleeId, INT, true), calleeCl), entry),
        Map.of());
  }

  /** Eligible tail call: a saturated call to a module-local forwarder. */
  private static void gate3SaturatedTailCall() {
    Ident x = uq("x");
    Ident v = uq("v");
    Ident e = extId("ext-unit", "ExtMod", "extApply");
    Closure wCl = new Closure("reentrant", "none", List.of(), List.of(binderOf(x, INT)),
        new App(e, List.of(var(x))), INT, false);
    Doc pre = docWith(List.of(
        new Bind(topBinder("wrap", INT), wCl),
        new Bind(topBinder("bench", INT),
            new Closure("reentrant", "none", List.of(), List.of(binderOf(v, INT)),
                new App(topId("wrap"), List.of(var(v))), INT, false))),
        Map.of(e.key(), new External(e, 0, "", "", List.of(), false)));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    check(ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 1,
        "b3.stc-rewrites-once",
        "rewrote=" + ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites());
    check(countFunTargets(post, topId("wrap").key()) == 0, "b3.stc-retargets");
    // The wrapper body itself still names the terminus, plus the one
    // retargeted site.
    check(countFunTargets(post, e.key()) == 2, "b3.stc-terminus",
        "terminus sites=" + countFunTargets(post, e.key()));
  }

  // ------------------------------------------------------------ Gate 4
  // Negative: every owned pass leaves the trigger-free document alone,
  // and refusals still fail closed.

  private static final List<String> OWNED_PASSES = List.of(
      LambdaLiftPass.NAME,
      PapForwardSplicePass.NAME,
      SaturatedTailCallPass.NAME,
      StagedPapCompletePass.NAME);

  private static void gate4NoTriggerRefusals() throws Exception {
    Ident a = uq("a");
    Doc pre = docWith(List.of(new Bind(topBinder("bench", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, INT)),
            new App(a, List.of()), INT, false))),
        Map.of());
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
    check(JstgOpt.run(pre, "none", new OptCtx(true, 4)) == pre, "b3.neg-none-identical");

    // The capture veto still fails closed with null.
    Ident f = uq("f");
    Ident r = uq("r");
    Ident cb = uq("cap");
    Expr capBody = new CaseE(new App(f, List.of()), binderOf(cb, LIFTED), primAlt(),
        List.of(defaultAlt(new App(r, List.of()))));
    check(substApply(Map.of(r.key(), new VarArg(cb)), capBody) == null,
        "b3.neg-subst-capture-veto");

    // An uncaptured outer local still fails verification closed.
    Ident h = uq("h");
    Closure inner = new Closure("reentrant", "none", List.of(), List.of(),
        new App(a, List.of()), INT, false);
    Doc bad = docWith(List.of(new Bind(topBinder("bad", INT),
        new Closure("reentrant", "none", List.of(), List.of(binderOf(a, INT)),
            new LetE(false, false, List.of(new Bind(new Binder(h, INT, false), inner)),
                new App(h, List.of())),
            INT, false))),
        Map.of());
    try {
      JstgVerify.verify(bad);
      check(false, "b3.neg-uncaptured-refuses", "verification passed an uncaptured free");
    } catch (JstgVerifyException ex) {
      check(ex.getMessage() != null && ex.getMessage().contains("free"),
          "b3.neg-uncaptured-refuses", String.valueOf(ex.getMessage()));
      check(ex.path() != null && !ex.path().isEmpty(), "b3.neg-uncaptured-path",
          String.valueOf(ex.path()));
    }
  }

  // ------------------------------------------------------------ Gate 5
  // Positive: the real-corpus pipeline verifies clean and is stable.

  private static void gate5CorpusPipeline() throws Exception {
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
    check(ctx.totalRewrites() > 0, "b3.corpus-rewrites-nonzero",
        "total=" + ctx.totalRewrites());
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc post2 = JstgOpt.run(main, "default", ctx2);
    JstgVerify.verify(post2);
    check(Writer.write(post).equals(Writer.write(post2)), "b3.corpus-deterministic");
  }

  // ------------------------------------------------------------ Gate 6
  // Positive: the staged completion compiles and executes identically.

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

  private static void gate6ExecParity() throws Exception {
    Doc pre = stagedDoc("run2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    try {
      Loader.check(preC.cg().className, preC.cg().className, preC.bytes());
      check(true, "b3.exec-pre-loader");
    } catch (Throwable th) {
      check(false, "b3.exec-pre-loader", String.valueOf(th));
    }
    try {
      Loader.check(postC.cg().className, postC.cg().className, postC.bytes());
      check(true, "b3.exec-post-loader");
    } catch (Throwable th) {
      check(false, "b3.exec-post-loader", String.valueOf(th));
    }
    // Entry ignores nothing: bench z completes F z 3, so 7 -> 10 both ways.
    long preRes = runEntryInts(preC, MODULE, "bench", new long[] {7});
    long postRes = runEntryInts(postC, MODULE, "bench", new long[] {7});
    check(preRes == 10, "b3.exec-pre", "got " + preRes);
    check(postRes == 10, "b3.exec-post", "got " + postRes);
    check(preRes == postRes, "b3.exec-agree");
  }
}
