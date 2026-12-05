// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the tail-loop-b3 optimization slice
// (perf-parity-100pct): transparent-frame and known-value admissions across
// the same four general JSTG passes as the b2 slice -- FoldCasePass
// ("fold-case": case over a manifest constructor, ticked value folding,
// single-constructor dead-arm elimination), LoopBodyNormalizePass
// ("loop-body-normalize": tick-through let flattening and case-of-let
// floating), TailLoopPass ("tail-loop": constructor-arm settling for
// floated manifest-constructor arms), and SaturatedTailCallPass
// ("saturated-tail-call": tick-peeled and single-arm forcing-case framed
// wrappers retargeted to an external terminus). No workload, module,
// symbol, literal, or constant is recognized anywhere in these
// expectations. See Note [Fold case] in FoldCasePass, Note [Loop body
// normalize] in LoopBodyNormalizePass, Note [Tail loop] in TailLoopPass,
// and Note [Saturated tail call] in SaturatedTailCallPass.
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
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.FoldCasePass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.LoopBodyNormalizePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.SaturatedTailCallPass;
import ghcjvm.compiler.opt.TailLoopPass;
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
 * {@code PerfTailLoopFoldB3Check}: the {@code +} / {@code -} / regression
 * triad for the tail-loop-b3 admissions.
 *
 * <ul>
 *   <li>Regression: each new admission fires on its canonical shape
 *       (constructor fold with field substitution, single-constructor
 *       default elimination, constructor settle, ticked folds, framed
 *       and ticked wrappers, tick-through normalization), bindings stay,
 *       outputs verify, every class passes {@link Loader#check}, folded
 *       classes are byte-compact, and live execution agrees pre/post.</li>
 *   <li>Positive ({@code +}): three-level nested tail loops collapse,
 *       three-argument framed wrappers retarget, strict constructor
 *       fields and lazy boxed arms fold, the wired {@code "default"}
 *       pipeline carries the b3 rewrites end to end, and the committed
 *       b2 triad still passes under the b3 code.</li>
 *   <li>Negative ({@code -}): stuck constructor dispatches,
 *       arity-mismatched arms, multi-constructor types, prim-typed
 *       constructor scrutinees, forcing frames over non-formals,
 *       multi-arm frames, formal-callee frames, capture-hazard and
 *       shadowed sites, off-arity sites, and malformed JSTG never
 *       rewrite unsafely and refuse fail-closed.</li>
 * </ul>
 */
public final class PerfTailLoopFoldB3Check {
  private PerfTailLoopFoldB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /**
   * Run one ticked leg with the pre-existing profiling-attribution gate
   * armed, so the producer's {@code prof} ticks admit exactly as under
   * the driver's {@code -prof -fprof-auto} path. The passes never
   * consult the gate (only Admission and Codegen do), and it is always
   * cleared afterwards, so every other leg runs gate-free.
   */
  private static void withProfGate(Runnable leg) {
    System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    try {
      leg.run();
    } finally {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionConFold();
    regressionSingleCon();
    regressionConSettle();
    regressionTickWrapper();
    regressionUnboxWrapper();
    withProfGate(PerfTailLoopFoldB3Check::regressionTickNormalize);
    withProfGate(PerfTailLoopFoldB3Check::regressionTickedFold);
    positiveNestedTailLoops();
    withProfGate(PerfTailLoopFoldB3Check::positiveMultiArgSaturated);
    positiveStrictLazyArms();
    positiveDefaultWiredB3();
    positiveExistingChecks();
    negativeConStays();
    negativeFrameStays();
    negativeTickedStays();
    negativeNoneIsIdentityB3();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-tail-loop-fold-b3-cases ok");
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

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private static Lit num(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Constructor boxCon2(String unit, String module, String con, String ty,
      List<Rep> fields) {
    return new Constructor(conIdent(unit, module, con), tyconIdent(unit, module, ty), 0,
        fields.size(), fields, null);
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: a case over a manifest two-field constructor resolves
   * to its taken data arm with the fields substituted.
   * {@code grab p q = case (Mk p q) of { Mk a b -> a +# b; _ -> 0# }}
   * becomes {@code p +# q}.
   */
  private static void regressionConFold() {
    Ident mk = conIdent("bt3", "B3Con", "Mk");
    Doc pre = conFoldDoc("bt3", "B3Con", "grab", mk, null);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_CON, 0L);
    check("bt3: regression constructor fold resolves the taken arm", rewrote == 1L,
        "rewrote=" + rewrote);
    check("bt3: regression constructor fold eliminates the dispatch", caseAlts(post, "grab") == -1
        && topIsOp(post, "grab"),
        "the substituted body must carry no case");
    try {
      Compiled preC = compileDoc(pre, "bt3", "B3Con");
      Compiled postC = compileDoc(post, "bt3", "B3Con");
      checkLoader(preC, "bt3-con-pre");
      checkLoader(postC, "bt3-con-post");
      check("bt3: regression folded constructor is byte-compact",
          postC.bytes().length <= preC.bytes().length,
          "pre=" + preC.bytes().length + " post=" + postC.bytes().length);
      Info preInfo = new Linker(filesOf(preC)).link("B3Con", "grab", 2,
          List.of("int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("B3Con", "grab", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{3L, 4L}, {0L, 0L}, {-5L, 9L}, {100L, -100L}}) {
        long want = pair[0] + pair[1];
        if (runInts(preInfo, pair[0], pair[1]) != want
            || runInts(postInfo, pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      check("bt3: regression constructor fold pre/post agree", exact,
          "grab must add its fields on every edge");
    } catch (Throwable e) {
      check("bt3: regression constructor fold exec", false, String.valueOf(e));
    }
  }

  /** Shared two-field constructor-fold document. */
  private static Doc conFoldDoc(
      String unit, String module, String entry, Ident mk, Map<String, TyConEntry> tycons) {
    Ident f = topId(unit, module, entry);
    Ident p = lid("cp", 1);
    Ident q = lid("cq", 2);
    Ident wb = lid("cwb", 3);
    Ident a = lid("ca", 4);
    Ident b = lid("cb", 5);
    Constructor desc = new Constructor(mk, null, 0, 2, List.of(Rep.INT, Rep.INT), null);
    Expr scrut = new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT));
    Expr body = new CaseE(scrut, lb(wb, LIFTED), algAlt(null),
        List.of(new Alt("data", mk, null, List.of(lb(a, INT), lb(b, INT)),
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(p), new LitArg(num("0"))), INT, null))));
    Bind fb = new Bind(tb(f, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body, INT,
            false));
    return new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(fb))), Map.of(mk.key(), desc),
        tycons == null ? Map.of() : tycons, Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  /**
   * Regression: a case on a single-constructor type drops its dead
   * default arm. {@code first p q = case (mk p q) of { MkPair a b ->
   * a; _ -> 99# }} keeps only the covering data arm.
   */
  private static void regressionSingleCon() {
    String unit = "bt3";
    String module = "B3Single";
    Ident mk = conIdent(unit, module, "MkPair");
    Ident ty = tyconIdent(unit, module, "Pair");
    Ident first = topId(unit, module, "first");
    Ident mkTop = topId(unit, module, "mk");
    Ident p = lid("sp", 1);
    Ident q = lid("sq", 2);
    Ident wb = lid("swb", 3);
    Ident a = lid("sa", 4);
    Ident b = lid("sb", 5);
    Constructor desc = boxCon2(unit, module, "MkPair", "Pair", List.of(Rep.INT, Rep.INT));
    Map<String, TyConEntry> tycons =
        Map.of(ty.key(), new TyConEntry(ty, List.of(mk), List.of(0)));
    Bind mkB = new Bind(tb(mkTop, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)),
            new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT)),
            LIFTED, false));
    Expr scrut = new App(mkTop, List.of(new VarArg(p), new VarArg(q)));
    Expr body = new CaseE(scrut, lb(wb, LIFTED), algAlt(ty),
        List.of(new Alt("data", mk, null, List.of(lb(a, INT), lb(b, INT)),
            new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(), new LitE(num("99")))));
    Bind firstB = new Bind(tb(first, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body, INT,
            false));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(mkB, firstB))),
        Map.of(mk.key(), desc), tycons, Map.of(),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.SINGLE_CON, 0L);
    check("bt3: regression single-constructor drops the dead default", rewrote == 1L,
        "rewrote=" + rewrote);
    check("bt3: regression single-constructor keeps one arm", caseAlts(post, "first") == 1,
        "alts=" + caseAlts(post, "first"));
    try {
      Compiled preC = compileDoc(pre, unit, module);
      Compiled postC = compileDoc(post, unit, module);
      checkLoader(preC, "bt3-single-pre");
      checkLoader(postC, "bt3-single-post");
      check("bt3: regression single-constructor narrows the dispatch",
          hasDataOnly(post, "first"),
          "the dead default must be gone and the covering arm must stay");
      Info preInfo = new Linker(filesOf(preC)).link(module, "first", 2,
          List.of("int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link(module, "first", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{3L, 4L}, {0L, 0L}, {-5L, 9L}}) {
        if (runInts(preInfo, pair[0], pair[1]) != pair[0]
            || runInts(postInfo, pair[0], pair[1]) != pair[0]) {
          exact = false;
        }
      }
      check("bt3: regression single-constructor pre/post agree", exact,
          "first must project its first field on every edge");
    } catch (Throwable e) {
      check("bt3: regression single-constructor exec", false, String.valueOf(e));
    }
  }

  /**
   * Regression: floated constructor arms settle to their taken arm.
   * {@code pick s p q}: the inner prim dispatch selects one of three
   * manifest pair values, and every moved {@code MkPair} dispatch over
   * the binder-free summing body settles to the bare body.
   */
  private static void regressionConSettle() {
    String unit = "bt3";
    String module = "B3Settle";
    Ident mk = conIdent(unit, module, "MkPair");
    Ident ty = tyconIdent(unit, module, "Pair");
    Ident pick = topId(unit, module, "pick");
    Ident s = lid("ts", 1);
    Ident p = lid("tp", 2);
    Ident q = lid("tq", 3);
    Ident t = lid("tt", 4);
    Ident r = lid("tr", 5);
    Ident a = lid("ta", 6);
    Ident b = lid("tb2", 7);
    Constructor desc = boxCon2(unit, module, "MkPair", "Pair", List.of(Rep.INT, Rep.INT));
    Map<String, TyConEntry> tycons =
        Map.of(ty.key(), new TyConEntry(ty, List.of(mk), List.of(0)));
    List<Alt> innerArms = List.of(
        new Alt("lit", null, num("0"), List.of(),
            new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT))),
        new Alt("lit", null, num("1"), List.of(),
            new ConE(mk, List.of(new VarArg(q), new VarArg(q)), List.of(INT, INT))),
        new Alt("default", null, null, List.of(),
            new ConE(mk, List.of(new VarArg(p), new VarArg(p)), List.of(INT, INT))));
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(), innerArms);
    Expr sum = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null);
    Expr body = new CaseE(inner, lb(r, LIFTED), algAlt(ty),
        List.of(new Alt("data", mk, null, List.of(lb(a, INT), lb(b, INT)), sum),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    Bind pickB = new Bind(tb(pick, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(s, INT), lb(p, INT), lb(q, INT)), body, INT, false));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(pickB))),
        Map.of(mk.key(), desc), tycons, Map.of(),
        new Interface("d4d4d4d4d4d4d4d4d4d4d4d4d4d4d4d4", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long settled = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_CON_SETTLE, 0L);
    check("bt3: regression constructor arms settle", settled == 3L, "settled=" + settled);
    check("bt3: regression settled arms carry no dispatch", settledArmCases(post, "pick") == 0,
        "every floated arm must be the bare summing body");
    try {
      Compiled preC = compileDoc(pre, unit, module);
      Compiled postC = compileDoc(post, unit, module);
      checkLoader(preC, "bt3-csettle-pre");
      checkLoader(postC, "bt3-csettle-post");
      Info preInfo = new Linker(filesOf(preC)).link(module, "pick", 3,
          List.of("int", "int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link(module, "pick", 3,
          List.of("int", "int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] triple : new long[][] {{0L, 3L, 4L}, {1L, 3L, 4L}, {2L, 3L, 4L},
          {0L, 0L, 0L}, {7L, -2L, 5L}}) {
        long want = triple[0] == 0L ? triple[1] + triple[2]
            : triple[0] == 1L ? triple[2] + triple[2] : triple[1] + triple[1];
        if (runInts(preInfo, triple[0], triple[1], triple[2]) != want
            || runInts(postInfo, triple[0], triple[1], triple[2]) != want) {
          exact = false;
        }
      }
      check("bt3: regression settled tower pre/post agree", exact,
          "pick must match the nested-dispatch values on every edge");
    } catch (Throwable e) {
      check("bt3: regression settled tower exec", false, String.valueOf(e));
    }
  }

  /**
   * Regression: a tick-wrapped redirection retargets with its ticks.
   * {@code tw a b = tick "bt3w" (k2 b a)} collapses the saturated site
   * to {@code tick "bt3w" (k2 q p)}.
   */
  private static void regressionTickWrapper() {
    Ident k2 = extId("imp", "B3Lib", "k2");
    String unit = "bt3";
    String module = "B3TickWrap";
    Ident tw = topId(unit, module, "tw");
    Ident bench = topId(unit, module, "bench");
    Ident a = lid("wa", 1);
    Ident b = lid("wb", 2);
    Ident p = lid("wp", 3);
    Ident q = lid("wq", 4);
    Closure twCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT)),
        new TickE("bt3w", new App(k2, List.of(new VarArg(b), new VarArg(a)))), INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(p, INT), lb(q, INT)),
        new App(tw, List.of(new VarArg(p), new VarArg(q))), INT, false);
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(tw, INT), twCl),
            new Bind(tb(bench, INT), benchCl)))),
        Map.of(), Map.of(), Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
        new Interface("e5e5e5e5e5e5e5e5e5e5e5e5e5e5e5e5", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    check("bt3: regression ticked wrapper retargets", rewrote == 1L, "rewrote=" + rewrote);
    check("bt3: regression ticked wrapper keeps its entry", hasTopBind(post, "tw")
        && hasTopBind(post, "bench"), "wrapper or entry binding dropped");
    check("bt3: regression ticked wrapper site retargeted",
        countFunTargets(post, tw.key()) == 0 && countFunTargets(post, k2.key()) == 2,
        "site must name the terminus under its tick");
    check("bt3: regression retargeted site keeps its tick", siteIsTicked(post, "bench", k2.key()),
        "the peeled tick must re-wrap the retargeted site");
  }

  /**
   * Regression: a single-arm unboxing wrapper retargets with its case.
   * {@code uw x y = case x of { MkU v -> k2 v y }} rebuilds the case
   * around the retargeted call with the actual scrutinee.
   */
  private static void regressionUnboxWrapper() {
    Ident k2 = extId("imp", "B3Lib", "k2");
    String unit = "bt3";
    String module = "B3UnboxWrap";
    Ident mk = conIdent(unit, module, "MkU");
    Ident ty = tyconIdent(unit, module, "U");
    Ident uw = topId(unit, module, "uw");
    Ident run = topId(unit, module, "run");
    Ident x = lid("ux", 1);
    Ident y = lid("uy", 2);
    Ident cb = lid("ucb", 3);
    Ident v = lid("uv", 4);
    Ident p = lid("up", 5);
    Ident w = lid("uw2", 6);
    Constructor desc = boxCon2(unit, module, "MkU", "U", List.of(Rep.INT));
    Map<String, TyConEntry> tycons = Map.of(ty.key(), new TyConEntry(ty, List.of(mk), List.of(0)));
    Expr frame = new CaseE(new App(x, List.of()), lb(cb, LIFTED), algAlt(ty),
        List.of(new Alt("data", mk, null, List.of(lb(v, INT)),
            new App(k2, List.of(new VarArg(v), new VarArg(y))))));
    Closure uwCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, LIFTED), lb(y, INT)), frame, INT, false);
    Closure runCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(p, LIFTED), lb(w, INT)),
        new App(uw, List.of(new VarArg(p), new VarArg(w))), INT, false);
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(uw, INT), uwCl),
            new Bind(tb(run, INT), runCl)))),
        Map.of(mk.key(), desc), tycons,
        Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
        new Interface("f6f6f6f6f6f6f6f6f6f6f6f6f6f6f6f6", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    check("bt3: regression unboxing wrapper retargets", rewrote == 1L, "rewrote=" + rewrote);
    check("bt3: regression unboxing site rebuilt the case",
        countFunTargets(post, uw.key()) == 0 && countFunTargets(post, k2.key()) == 2
            && siteIsCased(post, "run", k2.key()),
        "site must scrutinize the actual under the rebuilt case");
    Doc callee = buildK2CalleeB3(k2);
    try {
      Compiled preC = compileDoc2(pre, module, callee, "B3Lib");
      Compiled postC = compileDoc2(post, module, callee, "B3Lib");
      Compiled calC = compileDoc(callee, "imp", "B3Lib");
      checkLoader(preC, "bt3-unbox-pre");
      checkLoader(postC, "bt3-unbox-post");
      checkLoader(calC, "bt3-unbox-cal");
    } catch (Throwable e) {
      check("bt3: regression unboxing wrapper compiles", false, String.valueOf(e));
    }
  }

  /**
   * Regression: tick-wrapped groups still merge and float.
   * {@code flat a}: an {@code add} group around a ticked {@code inc}
   * group merges into one group with the tick re-wrapped outside, and
   * {@code cole} floats the case out of its ticked let scrutinee.
   * Strict unboxed values sequence through function calls and case
   * binders, never through heap thunks.
   */
  private static void regressionTickNormalize() {
    String unit = "bt3";
    String module = "B3TickNorm";
    Ident flat = topId(unit, module, "flat");
    Ident cole = topId(unit, module, "cole");
    Ident a = lid("na", 1);
    Ident add = lid("nadd", 21);
    Ident inc = lid("ninc", 22);
    Ident fp1 = lid("nq1", 10);
    Ident fp2 = lid("nq2", 11);
    Ident fz = lid("nz", 12);
    Ident t1 = lid("nt1", 13);
    Ident t2 = lid("nt2", 14);
    Expr flatInner = new CaseE(new App(inc, List.of(new VarArg(a))), lb(t1, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new App(inc, List.of(new VarArg(t1))), lb(t2, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(add, List.of(new VarArg(t1), new VarArg(t2)))))))));
    Expr flatBody = new LetE(false, false, List.of(new Bind(lb(add, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(fp1, INT), lb(fp2, INT)),
            new OpE(primop("+#"), List.of(new VarArg(fp1), new VarArg(fp2)), INT, null), INT,
            false))),
        new TickE("prof", new LetE(false, false, List.of(new Bind(lb(inc, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(fz, INT)),
                new OpE(primop("+#"), List.of(new VarArg(fz), new LitArg(num("1"))), INT, null),
                INT, false))),
            flatInner)));
    Ident s2 = lid("ns", 4);
    Ident a2 = lid("na2", 5);
    Ident rr = lid("nr", 6);
    Ident plus = lid("nplus", 7);
    Ident p1 = lid("np1", 8);
    Ident p2 = lid("np2", 9);
    Expr coleScrut = new TickE("prof", new LetE(false, false, List.of(new Bind(lb(plus, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p1, INT), lb(p2, INT)),
            new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(p2)), INT, null), INT,
            false))),
        new App(plus, List.of(new VarArg(a2), new VarArg(s2)))));
    Expr coleBody = new CaseE(coleScrut, lb(rr, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(rr), new LitArg(num("10"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(rr), new LitArg(num("20"))), INT, null))));
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(flat, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), flatBody, INT, false)),
            new Bind(tb(cole, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(s2, INT), lb(a2, INT)), coleBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("g7g7g7g7g7g7g7g7g7g7g7g7g7g7g7g7", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    long flatN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
    long letN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.CASE_OF_LET, 0L);
    check("bt3: regression ticked groups merge and float", flatN == 1L && letN == 1L,
        "flat=" + flatN + " cole=" + letN);
    // Reader V6.5 allows exactly one bind per non-recursive let, so the
    // floated nest is nested singletons, never one merged group.
    check("bt3: regression merged ticked group holds both bindings",
        tickedLetGroupSize(post, "flat") == 1 && nestedSingleLets(post, "flat"),
        "the floated nest must be single-bind lets holding both bindings");
    check("bt3: regression floated ticked scrutinee keeps its tick",
        floatedScrutIsTicked(post, "cole"), "the moved scrutinee must keep its tick");
    try {
      Compiled preC = compileDoc(pre, unit, module);
      Compiled postC = compileDoc(post, unit, module);
      checkLoader(preC, "bt3-tnorm-pre");
      checkLoader(postC, "bt3-tnorm-post");
      Info preFlat = new Linker(filesOf(preC)).link(module, "flat", 1, List.of("int"),
          List.of("int"));
      Info postFlat = new Linker(filesOf(postC)).link(module, "flat", 1, List.of("int"),
          List.of("int"));
      Info preCole = new Linker(filesOf(preC)).link(module, "cole", 2,
          List.of("int", "int"), List.of("int"));
      Info postCole = new Linker(filesOf(postC)).link(module, "cole", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long w : new long[] {0L, 10L, -4L, 100L}) {
        if (runInts(preFlat, w) != 2L * w + 3L || runInts(postFlat, w) != 2L * w + 3L) {
          exact = false;
        }
      }
      for (long[] pair : new long[][] {{2L, 3L}, {0L, 0L}, {-2L, 2L}, {5L, -5L}}) {
        long want = pair[0] + pair[1] + (pair[0] + pair[1] == 0L ? 10L : 20L);
        if (runInts(preCole, pair[0], pair[1]) != want
            || runInts(postCole, pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      check("bt3: regression ticked bodies pre/post agree", exact,
          "flat and cole must match on every edge");
    } catch (Throwable e) {
      check("bt3: regression ticked bodies exec", false, String.valueOf(e));
    }
  }

  /**
   * Regression: a manifest literal behind ticks folds with the ticks
   * re-wrapped outside. {@code seven u = case (tick "f1" 7#) of { 5# ->
   * u +# 1#; 7# -> u +# 2#; _ -> u }} narrows to the single taken arm
   * under its tick.
   */
  private static void regressionTickedFold() {
    Ident seven = topId("bt3", "B3TickFold", "seven");
    Ident u = lid("fu", 1);
    Ident wb = lid("fwb", 2);
    Expr scrut = new TickE("prof", new LitE(num("7")));
    Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("5"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(u), new LitArg(num("1"))), INT, null)),
            new Alt("lit", null, num("7"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(u), new LitArg(num("2"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(u), new LitArg(num("0"))), INT,
                    null))));
    Bind sevenB = new Bind(tb(seven, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT, false));
    Doc pre = new Doc("bt3", "B3TickFold", List.of(),
        List.of(new BindGroup(false, List.of(sevenB))), Map.of(), Map.of(), Map.of(),
        new Interface("h8h8h8h8h8h8h8h8h8h8h8h8h8h8h8h8", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_LIT, 0L);
    check("bt3: regression ticked literal folds", rewrote == 1L, "rewrote=" + rewrote);
    check("bt3: regression ticked fold narrows under its tick",
        tickedCaseAlts(post, "seven") == 1, "tick must wrap the single taken arm");
    try {
      Compiled preC = compileDoc(pre, "bt3", "B3TickFold");
      Compiled postC = compileDoc(post, "bt3", "B3TickFold");
      checkLoader(preC, "bt3-tfold-pre");
      checkLoader(postC, "bt3-tfold-post");
      check("bt3: regression ticked fold is byte-compact",
          postC.bytes().length <= preC.bytes().length,
          "pre=" + preC.bytes().length + " post=" + postC.bytes().length);
      Info preInfo = new Linker(filesOf(preC)).link("B3TickFold", "seven", 1, List.of("int"),
          List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("B3TickFold", "seven", 1, List.of("int"),
          List.of("int"));
      boolean exact = true;
      for (long w : new long[] {0L, 1L, -1L, 5L, Long.MAX_VALUE}) {
        if (runInts(preInfo, w) != w + 2L || runInts(postInfo, w) != w + 2L) {
          exact = false;
        }
      }
      check("bt3: regression ticked fold pre/post agree", exact,
          "seven must add two on every edge");
    } catch (Throwable e) {
      check("bt3: regression ticked fold exec", false, String.valueOf(e));
    }
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a three-level nested dispatch tower collapses
   * level by level in one traversal: the middle float fires on the
   * rewritten scrutinee, then the outer float fires on the result.
   */
  private static void positiveNestedTailLoops() {
    Ident pick = topId("bt3", "B3Nest", "pick");
    Ident s = lid("ns", 1);
    Ident v = lid("nv", 2);
    Ident t1 = lid("nt1", 3);
    Ident t2 = lid("nt2", 4);
    Ident r = lid("nr", 5);
    Expr level3 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t1, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("1"))), INT, null))));
    Expr level2 = new CaseE(level3, lb(t2, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("10"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("20"))), INT, null))));
    Expr body = new CaseE(level2, lb(r, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("100"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("200"))), INT, null))));
    Bind pickB = new Bind(tb(pick, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body, INT,
            false));
    Doc pre = new Doc("bt3", "B3Nest", List.of(),
        List.of(new BindGroup(false, List.of(pickB))), Map.of(), Map.of(), Map.of(),
        new Interface("i9i9i9i9i9i9i9i9i9i9i9i9i9i9i9i9", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_OF_CASE, 0L);
    check("bt3: positive nested tower floats twice", rewrote == 2L, "rewrote=" + rewrote);
    check("bt3: positive nested floated scrutinee is direct", floatedShape(post, "pick"),
        "outer scrutinee must be the arithmetic step after the floats");
    try {
      Compiled preC = compileDoc(pre, "bt3", "B3Nest");
      Compiled postC = compileDoc(post, "bt3", "B3Nest");
      checkLoader(preC, "bt3-nest-pre");
      checkLoader(postC, "bt3-nest-post");
      Info preInfo = new Linker(filesOf(preC)).link("B3Nest", "pick", 2,
          List.of("int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("B3Nest", "pick", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{0L, 5L}, {1L, 5L}, {0L, 0L}, {-1L, -1L}, {7L, -3L},
          {0L, -10L}, {3L, 100L}}) {
        if (runInts(preInfo, pair[0], pair[1]) != runInts(postInfo, pair[0], pair[1])) {
          exact = false;
        }
      }
      check("bt3: positive nested tower pre/post agree", exact,
          "pick must match the triple-dispatch values on every edge");
    } catch (Throwable e) {
      check("bt3: positive nested tower exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a three-argument framed wrapper retargets.
   * {@code w a b c = tick "w3" (case a of _ -> k3 c b a)} collapses
   * the saturated site to the ticked direct call.
   */
  private static void positiveMultiArgSaturated() {
    Ident k3 = extId("imp", "B3Lib", "k3");
    String unit = "bt3";
    String module = "B3Multi";
    Ident w = topId(unit, module, "w");
    Ident bench = topId(unit, module, "bench");
    Ident a = lid("ma", 1);
    Ident b = lid("mb", 2);
    Ident c = lid("mc", 3);
    Ident wb = lid("mwb", 4);
    Ident p = lid("mp", 5);
    Ident q = lid("mq", 6);
    Ident r = lid("mr", 7);
    Expr frame = new CaseE(new App(a, List.of()), lb(wb, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(k3, List.of(new VarArg(c), new VarArg(b), new VarArg(a))))));
    Closure wCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT), lb(c, INT)), new TickE("prof", frame), INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(p, INT), lb(q, INT), lb(r, INT)),
        new App(w, List.of(new VarArg(p), new VarArg(q), new VarArg(r))), INT, false);
    Doc pre = new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(w, INT), wCl),
            new Bind(tb(bench, INT), benchCl)))),
        Map.of(), Map.of(), Map.of(k3.key(), new External(k3, 3, "function", "other", INT, false)),
        new Interface("j0j0j0j0j0j0j0j0j0j0j0j0j0j0j0j0", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    check("bt3: positive three-argument framed wrapper retargets", rewrote == 1L,
        "rewrote=" + rewrote);
    check("bt3: positive framed site names the terminus under its frame",
        countFunTargets(post, w.key()) == 0 && countFunTargets(post, k3.key()) == 2,
        "the framed site must collapse to the terminus");
    Doc callee = buildK3Callee(k3);
    try {
      Compiled preC = compileDoc2(pre, module, callee, "B3Lib");
      Compiled postC = compileDoc2(post, module, callee, "B3Lib");
      Compiled calC = compileDoc(callee, "imp", "B3Lib");
      checkLoader(preC, "bt3-multi-pre");
      checkLoader(postC, "bt3-multi-post");
      checkLoader(calC, "bt3-multi-cal");
      boolean exact = true;
      for (long[] triple : new long[][] {{1L, 2L, 3L}, {0L, 0L, 0L}, {-1L, 5L, -5L},
          {10L, 20L, 30L}}) {
        long want = triple[0] + triple[1] + triple[2];
        if (runEntry3(preC, calC, module, "bench", triple[0], triple[1], triple[2]) != want
            || runEntry3(postC, calC, module, "bench", triple[0], triple[1], triple[2]) != want) {
          exact = false;
        }
      }
      check("bt3: positive framed wrapper pre/post agree", exact,
          "bench must add its three arguments on every edge");
    } catch (Throwable e) {
      check("bt3: positive framed wrapper exec", false, String.valueOf(e));
    }
  }

  /**
   * Callee library: {@code k3 x y z = (x +# y) +# z} on unboxed ints.
   */
  private static Doc buildK3Callee(Ident k3) {
    Ident x = lid("kx", 1);
    Ident y = lid("ky", 2);
    Ident z = lid("kz", 3);
    Ident t1 = lid("kt", 4);
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        lb(t1, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(z)), INT, null))));
    Bind kb = new Bind(new Binder(k3, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(y, INT, false),
                new Binder(z, INT, false)),
            body, INT, false));
    return new Doc("imp", "B3Lib", List.of(), List.of(new BindGroup(false, List.of(kb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("k1k1k1k1k1k1k1k1k1k1k1k1k1k1k1k1", Map.of()));
  }

  /**
   * Positive ({@code +}): strict constructor fields fold with live
   * execution, and a lazy boxed-arm dispatch folds with loader-checked
   * bytecode. {@code grab3} sums three strict fields; {@code swap}
   * rebuilds the swapped pair.
   */
  private static void positiveStrictLazyArms() {
    String unit = "bt3";
    String module = "B3StrictLazy";
    Ident mk3 = conIdent(unit, module, "Mk3");
    Ident ty3 = tyconIdent(unit, module, "T3");
    Ident grab3 = topId(unit, module, "grab3");
    Ident p = lid("gp", 1);
    Ident q = lid("gq", 2);
    Ident rr = lid("gr", 3);
    Ident wb = lid("gwb", 4);
    Ident a = lid("ga", 5);
    Ident b = lid("gb", 6);
    Ident cc = lid("gc", 7);
    Constructor desc3 =
        boxCon2(unit, module, "Mk3", "T3", List.of(Rep.INT, Rep.INT, Rep.INT));
    Map<String, TyConEntry> tycons =
        Map.of(ty3.key(), new TyConEntry(ty3, List.of(mk3), List.of(0)));
    Ident s1 = lid("gs1", 16);
    Ident s2 = lid("gs2", 17);
    Expr scrut3 = new ConE(mk3, List.of(new VarArg(p), new VarArg(q), new VarArg(rr)),
        List.of(INT, INT, INT));
    Expr sum3 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null),
        lb(s1, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(s1), new VarArg(cc)), INT, null),
                lb(s2, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(s2, List.of())))))));
    Expr body3 = new CaseE(scrut3, lb(wb, LIFTED), algAlt(ty3),
        List.of(new Alt("data", mk3, null, List.of(lb(a, INT), lb(b, INT), lb(cc, INT)), sum3),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    Bind grabB = new Bind(tb(grab3, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(p, INT), lb(q, INT), lb(rr, INT)), body3, INT, false));
    Ident swap = topId(unit, module, "swap");
    Ident x = lid("xp", 11);
    Ident y = lid("xq", 12);
    Ident xw = lid("xwb", 13);
    Ident xa = lid("xa", 14);
    Ident xb = lid("xb", 15);
    Ident mk2 = conIdent(unit, module, "Mk2");
    Ident ty2 = tyconIdent(unit, module, "T2");
    Constructor desc2 = boxCon2(unit, module, "Mk2", "T2", List.of(Rep.INT, Rep.INT));
    Expr scrut2 = new ConE(mk2, List.of(new VarArg(x), new VarArg(y)), List.of(INT, INT));
    Expr body2 = new CaseE(scrut2, lb(xw, LIFTED), algAlt(ty2),
        List.of(new Alt("data", mk2, null, List.of(lb(xa, INT), lb(xb, INT)),
            new ConE(mk2, List.of(new VarArg(xb), new VarArg(xa)), List.of(INT, INT))),
            new Alt("default", null, null, List.of(),
                new ConE(mk2, List.of(new VarArg(x), new VarArg(y)), List.of(INT, INT)))));
    Bind swapB = new Bind(tb(swap, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT), lb(y, INT)), body2,
            LIFTED, false));
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(mk3.key(), desc3);
    cons.put(mk2.key(), desc2);
    Map<String, TyConEntry> tys = new LinkedHashMap<>();
    tys.put(ty3.key(), new TyConEntry(ty3, List.of(mk3), List.of(0)));
    tys.put(ty2.key(), new TyConEntry(ty2, List.of(mk2), List.of(0)));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(grabB, swapB))),
        cons, tys, Map.of(),
        new Interface("l2l2l2l2l2l2l2l2l2l2l2l2l2l2l2l2", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_CON, 0L);
    check("bt3: positive strict and lazy arms fold", rewrote == 2L, "rewrote=" + rewrote);
    try {
      Compiled preC = compileDoc(pre, unit, module);
      Compiled postC = compileDoc(post, unit, module);
      checkLoader(preC, "bt3-sl-pre");
      checkLoader(postC, "bt3-sl-post");
      check("bt3: positive strict and lazy arms are byte-compact",
          postC.bytes().length <= preC.bytes().length,
          "pre=" + preC.bytes().length + " post=" + postC.bytes().length);
      Info preInfo = new Linker(filesOf(preC)).link(module, "grab3", 3,
          List.of("int", "int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link(module, "grab3", 3,
          List.of("int", "int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] triple : new long[][] {{1L, 2L, 3L}, {0L, 0L, 0L}, {-1L, -2L, 7L}}) {
        long want = triple[0] + triple[1] + triple[2];
        if (runInts(preInfo, triple[0], triple[1], triple[2]) != want
            || runInts(postInfo, triple[0], triple[1], triple[2]) != want) {
          exact = false;
        }
      }
      check("bt3: positive strict fields pre/post agree", exact,
          "grab3 must sum its three fields on every edge");
    } catch (Throwable e) {
      check("bt3: positive strict fields exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries
   * the constructor fold and the framed retarget end to end with
   * byte-identical execution.
   */
  private static void positiveDefaultWiredB3() {
    Ident k2 = extId("imp", "B3Lib", "k2");
    String unit = "bt3";
    String module = "B3Wired";
    Ident mk = conIdent(unit, module, "Mk");
    Doc grabDoc = conFoldDoc(unit, module, "grab", mk, null);
    Ident fw = topId(unit, module, "fw");
    Ident bench = topId(unit, module, "bench");
    Ident a = lid("da", 11);
    Ident b = lid("db", 12);
    Ident cb = lid("dcb", 13);
    Ident p = lid("dp", 14);
    Ident q = lid("dq", 15);
    Expr frame = new CaseE(new App(a, List.of()), lb(cb, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(k2, List.of(new VarArg(b), new VarArg(a))))));
    Closure fwCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT)), frame, INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(p, INT), lb(q, INT)),
        new App(fw, List.of(new VarArg(p), new VarArg(q))), INT, false);
    List<Bind> binds = new ArrayList<>();
    for (Item item : grabDoc.bindings()) {
      if (item instanceof BindGroup g) {
        binds.addAll(g.binds());
      }
    }
    binds.add(new Bind(tb(fw, INT), fwCl));
    binds.add(new Bind(tb(bench, INT), benchCl));
    Map<String, External> externals = new LinkedHashMap<>();
    externals.put(k2.key(), new External(k2, 2, "function", "other", INT, false));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.copyOf(binds))),
        grabDoc.constructors(), Map.of(), externals,
        new Interface("m3m3m3m3m3m3m3m3m3m3m3m3m3m3m3m3", Map.of()));
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("bt3: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("bt3: default pipeline runs", true, "");
    JstgVerify.verify(post);
    OptCtx ctx = new OptCtx(true, 4);
    JstgOpt.run(pre, "default", ctx);
    long satN = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    // The constructor dispatch folds end to end (an earlier constructor
    // stage may reduce it before fold-case sees it; the standalone leg
    // pins the fold-case rule itself).
    check("bt3: default pipeline carries the b3 rewrites",
        topIsOp(post, "grab") && satN == 1L,
        "grab must lose its dispatch and the framed site must retarget, sat=" + satN);
    Doc callee = buildK2CalleeB3(k2);
    try {
      Compiled preC = compileDoc2(pre, module, callee, "B3Lib");
      Compiled postC = compileDoc2(post, module, callee, "B3Lib");
      Compiled calC = compileDoc(callee, "imp", "B3Lib");
      checkLoader(preC, "bt3-def-pre");
      checkLoader(postC, "bt3-def-post");
      checkLoader(calC, "bt3-def-cal");
      Info preGrab = new Linker(filesOf(preC)).link(module, "grab", 2,
          List.of("int", "int"), List.of("int"));
      Info postGrab = new Linker(filesOf(postC)).link(module, "grab", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{3L, 4L}, {0L, 0L}}) {
        long want = pair[0] + pair[1];
        if (runInts(preGrab, pair[0], pair[1]) != want
            || runInts(postGrab, pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      long preBench = runEntry2(preC, calC, module, "bench", 3L, 4L);
      long postBench = runEntry2(postC, calC, module, "bench", 3L, 4L);
      check("bt3: default pre/post agree", exact && preBench == 7L && postBench == 7L,
          "grab and bench must match");
    } catch (Throwable e) {
      check("bt3: default end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Callee library: {@code k2 x y = x +# y} on unboxed ints.
   */
  private static Doc buildK2CalleeB3(Ident k2) {
    Ident x = lid("kx", 1);
    Ident y = lid("ky", 2);
    Expr body = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null);
    Bind kb = new Bind(new Binder(k2, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(y, INT, false)), body, INT, false));
    return new Doc("imp", "B3Lib", List.of(), List.of(new BindGroup(false, List.of(kb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("n4n4n4n4n4n4n4n4n4n4n4n4n4n4n4n4", Map.of()));
  }

  /**
   * Positive ({@code +}): the committed b2 triad still passes under the
   * b3 pass code, so no b2 admission changed meaning.
   */
  private static void positiveExistingChecks() {
    int failures = TailLoopOptCheck.run();
    check("bt3: existing b2 triad still passes", failures == 0, "failures=" + failures);
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): constructor shapes that must never fold keep
   * their shape: a stuck dispatch with no matching arm and no default,
   * an arity-mismatched data arm, a multi-constructor type, and a
   * prim-typed constructor scrutinee.
   */
  private static void negativeConStays() {
    String unit = "bt3";
    String module = "B3NegC";
    Ident mk = conIdent(unit, module, "Mk");
    Ident other = conIdent(unit, module, "Other");
    Constructor desc = new Constructor(mk, null, 0, 2, List.of(Rep.INT, Rep.INT), null);
    Map<String, Doc> docs = new LinkedHashMap<>();
    // Stuck: no matching arm and no default.
    docs.put("stuck", conDoc(unit, module, "stuck", mk, desc, null,
        List.of(new Alt("data", other, null, List.of(lb(lid("oa", 41), INT)),
            new LitE(num("1"))))));
    // Arity mismatch: three binders over two fields.
    Ident wa = lid("wa", 42);
    Ident wb2 = lid("wb2", 43);
    Ident wc = lid("wc", 44);
    docs.put("arity", conDoc(unit, module, "arity", mk, desc, null,
        List.of(new Alt("data", mk, null, List.of(lb(wa, INT), lb(wb2, INT), lb(wc, INT)),
            new OpE(primop("+#"), List.of(new VarArg(wa), new VarArg(wb2)), INT, null)))));
    // Multi-constructor type keeps its default: the scrutinee is a call,
    // so the constructor fold cannot fire and the single-constructor
    // rule refuses the two-constructor entry.
    docs.put("multi", multiConDoc(unit, module));
    // Prim-typed constructor scrutinee keeps its shape.
    docs.put("primcon", primConDoc(unit, module, mk, desc));
    for (Map.Entry<String, Doc> e : docs.entrySet()) {
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(e.getValue(), FoldCasePass.NAME, ctx);
      check("bt3: negative constructor shape keeps its shape: " + e.getKey(),
          post == e.getValue() && ctx.statsFor(FoldCasePass.NAME).rewrittenSites() == 0L,
          "fold must fail closed");
    }
  }

  /** One-entry constructor-scrutinee document over formals. */
  private static Doc conDoc(String unit, String module, String entry, Ident mk,
      Constructor desc, Map<String, TyConEntry> tycons, List<Alt> alts) {
    Ident f = topId(unit, module, entry);
    Ident p = lid("zp", 1);
    Ident q = lid("zq", 2);
    Ident wb = lid("zwb", 3);
    Expr scrut = new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT));
    Expr body = new CaseE(scrut, lb(wb, LIFTED), algAlt(null), alts);
    Bind fb = new Bind(tb(f, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body, INT,
            false));
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(mk.key(), desc);
    if (tycons != null) {
      for (Alt a : alts) {
        if ("data".equals(a.c()) && a.con() != null && !a.con().key().equals(mk.key())) {
          cons.put(a.con().key(),
              new Constructor(a.con(), null, 1, 1, List.of(Rep.INT), null));
        }
      }
    }
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(fb))), cons,
        tycons == null ? Map.of() : tycons, Map.of(),
        new Interface("o5o5o5o5o5o5o5o5o5o5o5o5o5o5o5o5", Map.of()));
  }

  /** Two-constructor dispatch over a call scrutinee keeps its default. */
  private static Doc multiConDoc(String unit, String module) {
    Ident tyM = tyconIdent(unit, module, "Multi");
    Ident mkA = conIdent(unit, module, "MkA");
    Ident mkB = conIdent(unit, module, "MkB");
    Ident f = topId(unit, module, "multi");
    Ident mk = topId(unit, module, "mk");
    Ident p = lid("qp", 46);
    Ident wb = lid("qwb", 47);
    Ident qa = lid("qa", 45);
    Map<String, Constructor> cons = new LinkedHashMap<>();
    cons.put(mkA.key(), new Constructor(mkA, tyM, 0, 1, List.of(Rep.INT), null));
    cons.put(mkB.key(), new Constructor(mkB, tyM, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tycons =
        Map.of(tyM.key(), new TyConEntry(tyM, List.of(mkA, mkB), List.of(0, 1)));
    Bind mkB2 = new Bind(tb(mk, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT)),
            new ConE(mkA, List.of(new VarArg(p)), List.of(INT)), LIFTED, false));
    Expr body = new CaseE(new App(mk, List.of(new VarArg(p))), lb(wb, LIFTED), algAlt(tyM),
        List.of(new Alt("data", mkA, null, List.of(lb(qa, INT)), new LitE(num("1"))),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    Bind fb = new Bind(tb(f, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT)), body, INT, false));
    Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(mkB2, fb))),
        cons, tycons, Map.of(),
        new Interface("o5o5o5o5o5o5o5o5o5o5o5o5o5o5o5o6", Map.of()));
    JstgVerify.verify(pre);
    return pre;
  }

  /** Constructor scrutinee under a prim alternative type. */
  private static Doc primConDoc(String unit, String module, Ident mk, Constructor desc) {
    Ident f = topId(unit, module, "primcon");
    Ident p = lid("yp", 1);
    Ident q = lid("yq", 2);
    Ident wb = lid("ywb", 3);
    Expr scrut = new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT));
    Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("1"), List.of(), new LitE(num("1"))),
            new Alt("default", null, null, List.of(), new LitE(num("0")))));
    Bind fb = new Bind(tb(f, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body, INT,
            false));
    return new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(fb))),
        Map.of(mk.key(), desc), Map.of(), Map.of(),
        new Interface("p6p6p6p6p6p6p6p6p6p6p6p6p6p6p6p6", Map.of()));
  }

  /**
   * Negative ({@code -}): forcing-frame shapes that must never
   * retarget keep their calls: a framed wrapper ending at a local
   * terminus, a multi-arm forcing case, a formal-callee frame, a
   * capture-hazard site, and an off-arity framed site.
   */
  private static void negativeFrameStays() {
    Ident k2 = extId("imp", "B3Lib", "k2");
    // Framed wrapper ending at a local terminus registers nowhere.
    {
      String unit = "bt3";
      String module = "B3NegF1";
      Ident wl = topId(unit, module, "wl");
      Ident helper = topId(unit, module, "helper");
      Ident x = lid("fa", 1);
      Ident y = lid("fb", 2);
      Ident cb = lid("fcb", 3);
      Bind helperB = new Bind(tb(helper, INT),
          new Closure("reentrant", "none", List.of(), List.of(lb(x, INT), lb(y, INT)),
              new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null), INT,
              false));
      Expr frame = new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(helper, List.of(new VarArg(x), new VarArg(y))))));
      Bind wlB = new Bind(tb(wl, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(x, INT), lb(y, INT)), frame, INT, false));
      Doc pre = new Doc(unit, module, List.of(),
          List.of(new BindGroup(false, List.of(wlB, helperB))), Map.of(), Map.of(), Map.of(),
          new Interface("q7q7q7q7q7q7q7q7q7q7q7q7q7q7q7q7", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      check("bt3: negative framed local-terminus wrapper keeps its shape", post == pre
          && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
          "a frame ending at a local must fail closed");
    }
    // Multi-arm forcing case never admits.
    {
      String unit = "bt3";
      String module = "B3NegF2";
      Ident wm = topId(unit, module, "wm");
      Ident x = lid("ga", 1);
      Ident y = lid("gb", 2);
      Ident cb = lid("gcb", 3);
      Expr frame = new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(k2, List.of(new VarArg(x), new VarArg(y)))),
              new Alt("default", null, null, List.of(),
                  new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null))));
      Bind wmB = new Bind(tb(wm, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(x, INT), lb(y, INT)), frame, INT, false));
      Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(wmB))),
          Map.of(), Map.of(),
          Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
          new Interface("r8r8r8r8r8r8r8r8r8r8r8r8r8r8r8r8", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      check("bt3: negative multi-arm frame never admits", post == pre
          && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
          "a two-arm case is not a transparent frame");
    }
    // Formal-callee frame never admits.
    {
      String unit = "bt3";
      String module = "B3NegF3";
      Ident wf = topId(unit, module, "wf");
      Ident x = lid("ha", 1);
      Ident y = lid("hb", 2);
      Ident cb = lid("hcb", 3);
      Expr frame = new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(x, List.of(new VarArg(y))))));
      Bind wfB = new Bind(tb(wf, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(x, INT), lb(y, INT)), frame, INT, false));
      Doc pre = new Doc(unit, module, List.of(), List.of(new BindGroup(false, List.of(wfB))),
          Map.of(), Map.of(), Map.of(),
          new Interface("s9s9s9s9s9s9s9s9s9s9s9s9s9s9s9s9", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      check("bt3: negative formal-callee frame never admits", post == pre
          && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
          "a frame calling its own formal must fail closed");
    }
    // Capture-hazard site keeps its call while the clean site retargets.
    {
      String unit = "bt3";
      String module = "B3NegF4";
      Ident mk = conIdent(unit, module, "MkU");
      Ident ty = tyconIdent(unit, module, "U");
      Ident uw = topId(unit, module, "uw");
      Ident run = topId(unit, module, "run");
      Ident run2 = topId(unit, module, "run2");
      Ident x = lid("ia", 1);
      Ident y = lid("ib", 2);
      Ident cb = lid("icb", 3);
      Ident v = lid("iv", 4);
      Constructor desc = boxCon2(unit, module, "MkU", "U", List.of(Rep.INT));
      Map<String, TyConEntry> tycons =
          Map.of(ty.key(), new TyConEntry(ty, List.of(mk), List.of(0)));
      Expr frame = new CaseE(new App(x, List.of()), lb(cb, LIFTED), algAlt(ty),
          List.of(new Alt("data", mk, null, List.of(lb(v, INT)),
              new App(k2, List.of(new VarArg(v), new VarArg(y))))));
      Bind uwB = new Bind(tb(uw, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(x, LIFTED), lb(y, INT)), frame, INT, false));
      // Hazard: the actual for the second formal shares the arm binder key.
      Ident hw = lid("iw0", 7);
      Bind runB = new Bind(tb(run, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(v, LIFTED), lb(hw, INT)),
          new App(uw, List.of(new VarArg(hw), new VarArg(v))), INT, false));
      Ident p = lid("ip", 5);
      Ident w = lid("iw", 6);
      Bind run2B = new Bind(tb(run2, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(p, LIFTED), lb(w, INT)),
          new App(uw, List.of(new VarArg(p), new VarArg(w))), INT, false));
      Doc pre = new Doc(unit, module, List.of(),
          List.of(new BindGroup(false, List.of(uwB, runB, run2B))), Map.of(mk.key(), desc),
          tycons, Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
          new Interface("t0t0t0t0t0t0t0t0t0t0t0t0t0t0t0t0", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      JstgVerify.verify(post);
      check("bt3: negative capture-hazard site keeps its call",
          countFunTargets(post, uw.key()) == 1 && countFunTargets(post, k2.key()) == 2,
          "only the clean site may retarget");
    }
    // Off-arity framed site keeps its call.
    {
      String unit = "bt3";
      String module = "B3NegF5";
      Ident uw = topId(unit, module, "uw");
      Ident run = topId(unit, module, "run");
      Ident x = lid("ja", 1);
      Ident y = lid("jb", 2);
      Ident cb = lid("jcb", 3);
      Ident p = lid("jp", 4);
      Expr frame = new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(),
              new App(k2, List.of(new VarArg(x), new VarArg(y))))));
      Bind uwB = new Bind(tb(uw, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(x, INT), lb(y, INT)), frame, INT, false));
      Bind runB = new Bind(tb(run, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(p, INT)), new App(uw, List.of(new VarArg(p))), INT, false));
      Doc pre = new Doc(unit, module, List.of(),
          List.of(new BindGroup(false, List.of(uwB, runB))), Map.of(), Map.of(),
          Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
          new Interface("u1u1u1u1u1u1u1u1u1u1u1u1u1u1u1u1", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      check("bt3: negative off-arity framed site keeps its call", post == pre
          && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
          "an under-saturated framed site must fail closed");
    }
    // Malformed JSTG refuses fail-closed at the verify gate.
    {
      Ident bad = topId("bt3", "B3NegF6", "bad");
      Ident ghost = lid("ghost", 99);
      Ident a = lid("ka", 1);
      Bind badB = new Bind(tb(bad, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(a, INT)), new App(ghost, List.of(new VarArg(a))), INT, false));
      Doc malformed = new Doc("bt3", "B3NegF6", List.of(),
          List.of(new BindGroup(false, List.of(badB))), Map.of(), Map.of(), Map.of(),
          new Interface("v2v2v2v2v2v2v2v2v2v2v2v2v2v2v2v2", Map.of()));
      boolean refused = false;
      try {
        JstgVerify.verify(malformed);
      } catch (Exception e) {
        refused = true;
      }
      check("bt3: negative malformed document refuses fail-closed", refused,
          "an unbound callee must not verify");
    }
  }

  /**
   * Negative ({@code -}): ticked shapes that must never fold keep their
   * shape: a ticked non-value scrutinee, and a ticked constructor under
   * a prim dispatch. A shadowed framed site keeps its call while its
   * sibling retargets, and a non-tail framed site inside a nested
   * closure retargets with the same guards.
   */
  private static void negativeTickedStays() {
    // Ticked arithmetic scrutinee never folds.
    {
      Ident f = topId("bt3", "B3NegT", "f");
      Ident s = lid("la", 1);
      Ident wb = lid("lwb", 2);
      Expr scrut = new TickE("t9",
          new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null));
      Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
          List.of(new Alt("lit", null, num("0"), List.of(), new LitE(num("1"))),
              new Alt("default", null, null, List.of(), new LitE(num("2")))));
      Doc pre = new Doc("bt3", "B3NegT", List.of(),
          List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
              new Closure("reentrant", "none", List.of(), List.of(lb(s, INT)), body, INT,
                  false))))),
          Map.of(), Map.of(), Map.of(),
          new Interface("w3w3w3w3w3w3w3w3w3w3w3w3w3w3w3w3", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
      check("bt3: negative ticked non-value never folds", post == pre
          && ctx.statsFor(FoldCasePass.NAME).rewrittenSites() == 0L,
          "a ticked computation is not a manifest value");
    }
    // Ticked constructor under a prim dispatch never folds.
    {
      Ident f = topId("bt3", "B3NegT2", "f");
      Ident mk = conIdent("bt3", "B3NegT2", "Mk");
      Ident p = lid("ma2", 1);
      Ident q = lid("mq2", 2);
      Ident wb = lid("mwb2", 3);
      Constructor desc = new Constructor(mk, null, 0, 2, List.of(Rep.INT, Rep.INT), null);
      Expr scrut = new TickE("t8",
          new ConE(mk, List.of(new VarArg(p), new VarArg(q)), List.of(INT, INT)));
      Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
          List.of(new Alt("lit", null, num("1"), List.of(), new LitE(num("1"))),
              new Alt("default", null, null, List.of(), new LitE(num("0")))));
      Doc pre = new Doc("bt3", "B3NegT2", List.of(),
          List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
              new Closure("reentrant", "none", List.of(), List.of(lb(p, INT), lb(q, INT)), body,
                  INT, false))))),
          Map.of(mk.key(), desc), Map.of(), Map.of(),
          new Interface("x4x4x4x4x4x4x4x4x4x4x4x4x4x4x4x4", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
      check("bt3: negative ticked constructor under prim never folds", post == pre
          && ctx.statsFor(FoldCasePass.NAME).rewrittenSites() == 0L,
          "a prim dispatch over a constructor keeps its shape");
    }
    // Shadowed framed site keeps its call while the sibling retargets.
    {
      Ident k2 = extId("imp", "B3Lib", "k2");
      String unit = "bt3";
      String module = "B3NegT3";
      Ident fw = topId(unit, module, "fw");
      Ident top = topId(unit, module, "top");
      Ident x = lid("oa", 1);
      Ident y = lid("ob", 2);
      Ident cb = lid("ocb", 3);
      Ident pa = lid("opa", 4);
      Ident qa = lid("oqa", 5);
      Bind fwB = new Bind(tb(fw, INT),
          new Closure("reentrant", "none", List.of(), List.of(lb(x, INT), lb(y, INT)),
              new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
                  List.of(new Alt("default", null, null, List.of(),
                      new App(k2, List.of(new VarArg(x), new VarArg(y)))))),
              INT, false));
      Expr shadowed = new App(fw, List.of(new VarArg(qa), new VarArg(pa)));
      Expr shBody = new CaseE(new App(fw, List.of(new VarArg(pa), new VarArg(qa))),
          tb(fw, INT), primAlt(), List.of(new Alt("default", null, null, List.of(), shadowed)));
      Bind topB = new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(pa, INT), lb(qa, INT)), shBody, INT, false));
      Doc pre = new Doc(unit, module, List.of(),
          List.of(new BindGroup(false, List.of(fwB, topB))), Map.of(), Map.of(),
          Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
          new Interface("y5y5y5y5y5y5y5y5y5y5y5y5y5y5y5y5", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      JstgVerify.verify(post);
      check("bt3: negative shadowed framed site keeps its call",
          countFunTargets(post, fw.key()) == 1 && countFunTargets(post, k2.key()) == 2,
          "the shadowed site must not retarget while the outer site does");
    }
    // Non-tail framed site inside a nested closure retargets soundly.
    {
      Ident k2 = extId("imp", "B3Lib", "k2");
      String unit = "bt3";
      String module = "B3NegT4";
      Ident fw = topId(unit, module, "fw");
      Ident esc = topId(unit, module, "esc");
      Ident x = lid("pa2", 1);
      Ident y = lid("pb2", 2);
      Ident cb = lid("pcb2", 3);
      Ident a = lid("pd2", 4);
      Ident b = lid("pe2", 5);
      Ident h = lid("ph2", 6);
      Ident z = lid("pz2", 7);
      Bind fwB = new Bind(tb(fw, INT),
          new Closure("reentrant", "none", List.of(), List.of(lb(x, INT), lb(y, INT)),
              new CaseE(new App(x, List.of()), lb(cb, INT), primAlt(),
                  List.of(new Alt("default", null, null, List.of(),
                      new App(k2, List.of(new VarArg(x), new VarArg(y)))))),
              INT, false));
      Closure hCl = new Closure("reentrant", "none", List.of(b), List.of(lb(z, INT)),
          new App(fw, List.of(new VarArg(z), new VarArg(b))), INT, false);
      Expr escBody = new LetE(false, false, List.of(new Bind(lb(h, INT), hCl)),
          new App(h, List.of(new VarArg(a))));
      Bind escB = new Bind(tb(esc, INT), new Closure("reentrant", "none", List.of(),
          List.of(lb(a, INT), lb(b, INT)), escBody, INT, false));
      Doc pre = new Doc(unit, module, List.of(),
          List.of(new BindGroup(false, List.of(fwB, escB))), Map.of(), Map.of(),
          Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
          new Interface("z6z6z6z6z6z6z6z6z6z6z6z6z6z6z6z6", Map.of()));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
      JstgVerify.verify(post);
      long rewrote = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
          .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
      check("bt3: non-tail framed site retargets under the same guards",
          rewrote == 1L && countFunTargets(post, fw.key()) == 0,
          "nested non-tail sites obey the same rewrite");
    }
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentityB3() {
    Doc pre = conFoldDoc("bt3", "B3None", "grab",
        conIdent("bt3", "B3None", "Mk"), null);
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("bt3: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  // ------------------------------------------------------------ inspection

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
      int n = c.scrut() == null ? 0 : countInExpr(c.scrut(), key);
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

  private static CaseE topCase(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c) {
            return c;
          }
        }
      }
    }
    return null;
  }

  private static int caseAlts(Doc doc, String name) {
    CaseE c = topCase(doc, name);
    return c == null ? -1 : c.alts().size();
  }

  private static boolean topIsOp(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof OpE) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /** True when the named top case keeps a data arm and has no default arm. */
  private static boolean hasDataOnly(Doc doc, String name) {
    CaseE c = topCase(doc, name);
    if (c == null) {
      return false;
    }
    boolean data = false;
    for (Alt a : c.alts()) {
      if ("default".equals(a.c())) {
        return false;
      }
      if ("data".equals(a.c())) {
        data = true;
      }
    }
    return data;
  }

  private static int tickedCaseAlts(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof TickE t && t.body() instanceof CaseE c) {
            return c.alts().size();
          }
        }
      }
    }
    return -1;
  }

  private static int tickedLetGroupSize(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof TickE t && t.body() instanceof LetE merged) {
            return merged.binds().size();
          }
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl2
              && cl2.body() instanceof LetE single) {
            return single.binds().size();
          }
        }
      }
    }
    return -1;
  }

  /**
   * True when the named binding's body is the V6.5-compliant floated
   * nest: the peeled ticks re-wrap a single-bind let holding the second
   * single-bind let.
   */
  private static boolean nestedSingleLets(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof TickE t && t.body() instanceof LetE outer
              && outer.binds().size() == 1 && outer.body() instanceof LetE inner
              && inner.binds().size() == 1) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean floatedScrutIsTicked(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof LetE l && l.body() instanceof CaseE c
              && c.scrut() instanceof TickE) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static boolean floatedShape(Doc doc, String name) {
    CaseE c = topCase(doc, name);
    return c != null && !(c.scrut() instanceof CaseE);
  }

  /**
   * Count the nested {@code case} expressions surviving in the arms of
   * the named binding's outermost case (-1 when the shape is absent).
   */
  private static int settledArmCases(Doc doc, String name) {
    CaseE c = topCase(doc, name);
    if (c == null) {
      return -1;
    }
    int n = 0;
    for (Alt a : c.alts()) {
      n += countCases(a.rhs());
    }
    return n;
  }

  private static int countCases(Expr e) {
    if (e instanceof CaseE c) {
      int n = 1 + countCases(c.scrut());
      for (Alt a : c.alts()) {
        n += countCases(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countCases(cl.body());
        }
      }
      return n + countCases(l.body());
    }
    if (e instanceof TickE t) {
      return countCases(t.body());
    }
    return 0;
  }

  /** True when the caller's body is a tick wrapping a call to the target. */
  private static boolean siteIsTicked(Doc doc, String caller, String target) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (caller.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof TickE t && t.body() instanceof App a
              && a.fun().key().equals(target)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  /** True when the caller's body is a single-arm case over a call to the target. */
  private static boolean siteIsCased(Doc doc, String caller, String target) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (caller.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c && c.alts().size() == 1
              && c.alts().get(0).rhs() instanceof App a && a.fun().key().equals(target)) {
            return true;
          }
        }
      }
    }
    return false;
  }

  // ---------------------------------------------------------------- compile

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  /**
   * Compile one module of a two-module program: both documents are
   * admitted together so cross-unit external calls resolve, then only
   * {@code doc} is code-generated.
   */
  private static Compiled compileDoc2(
      Doc doc, String module, Doc other, String otherModule) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(otherModule, other);
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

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
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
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
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
      return;
    }
    check("loader-" + what, true, "");
  }

  private static Map<String, byte[]> filesOf(Compiled c) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long runInts(Info entry, long... words) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    f.fuel = 1L << 55;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.pushInfo(Stop.frame(1, 0));
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long runEntry2(
      Compiled caller, Compiled callee, String module, String entry, long arg0, long arg1)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    files.put(callee.cg().className + ".class", callee.bytes());
    files.put(callee.cg().className + ".link.json",
        callee.cg().manifest(callee.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2, List.of("int", "int"), List.of("int"));
    return runInts(info, arg0, arg1);
  }

  private static long runEntry3(
      Compiled caller, Compiled callee, String module, String entry, long arg0, long arg1,
      long arg2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    files.put(callee.cg().className + ".class", callee.bytes());
    files.put(callee.cg().className + ".link.json",
        callee.cg().manifest(callee.order()).getBytes(StandardCharsets.UTF_8));
    Info info =
        new Linker(files).link(module, entry, 3, List.of("int", "int", "int"), List.of("int"));
    return runInts(info, arg0, arg1, arg2);
  }
}
