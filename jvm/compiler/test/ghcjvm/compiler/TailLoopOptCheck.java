// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the tail-loop-b2 optimization slice
// (perf-parity-100pct): four general JSTG passes, each keyed only on
// binding shapes, saturation, alternative kinds, literal equality, and
// expression shapes -- FoldCasePass ("fold-case": case over a manifest
// literal, unreachable-arm pruning, identical-arm collapse),
// LoopBodyNormalizePass ("loop-body-normalize": plain-let flattening and
// case-of-let floating), TailLoopPass ("tail-loop": copy-budgeted
// case-of-case floating with manifest-literal arm settling), and
// SaturatedTailCallPass ("saturated-tail-call": permuted tail-call
// retargeting to an external terminus). No workload, module, symbol,
// literal, or constant is recognized anywhere in these expectations.
// See Note [Fold case] in FoldCasePass, Note [Loop body normalize] in
// LoopBodyNormalizePass, Note [Tail loop] in TailLoopPass, and Note
// [Saturated tail call] in SaturatedTailCallPass.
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
 * {@code TailLoopOptCheck}: the {@code +} / {@code -} / regression triad
 * for the four tail-loop-b2 passes.
 *
 * <ul>
 *   <li>Regression: each pass fires on its canonical shape (manifest
 *       literal dispatch, permuted wrapper retargeting, nested dispatch
 *       floating, nested-let merging), bindings stay, outputs verify,
 *       and every class passes {@link Loader#check}.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline
 *       carries the rewrites end to end with byte-identical execution on
 *       the unboxed lane, and every pass name resolves via
 *       {@link JstgOpt#forName}.</li>
 *   <li>Negative ({@code -}): stuck dispatches, binder-reading arms,
 *       thunks, off-arity sites, self-recursion, cycles, local termini,
 *       shadowed keys, oversized nests, capture hazards, ticks,
 *       join-point and recursive groups, colliding keys, scope-dependent
 *       nests, and {@code "none"} never rewrite (fail closed).</li>
 * </ul>
 */
public final class TailLoopOptCheck {
  private TailLoopOptCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionFoldCaseLit();
    regressionDefaultFirstLitSurvives();
    regressionSaturatedPermuted();
    regressionTailLoopFloat();
    regressionLoopBodyFlatten();
    regressionCopyBudgetFloat();
    regressionSettleLit();
    regressionUnioStays();
    regressionStaleFreeStays();
    positiveFoldCaseExec();
    positiveDedupGeneral();
    positiveSameRhsGeneral();
    positiveSaturatedExec();
    positiveTailLoopExec();
    positiveNormalizeExec();
    positiveSettleExec();
    positiveMixedWrapper();
    positiveStaleFreeSurgical();
    positiveDefaultWired();
    negativeFoldCaseStays();
    negativeFoldCaseOrphanStays();
    negativeSettleOrphanStays();
    negativeSaturatedStays();
    negativeTailLoopStays();
    negativeNormalizeStays();
    negativeSettleStays();
    negativeFormalTargetStays();
    negativeStaleFreeStays();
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
    System.out.println("tail-loop-opt-cases ok");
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

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static Lit num(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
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

  // ------------------------------------------------------------- regression

  /**
   * Regression: a manifest-literal dispatch resolves to its taken arm.
   * {@code seven u = case 7# of { 5# -> u+#1#; 7# -> u+#2#; _ -> u }}
   * keeps only the {@code 7#} arm.
   */
  private static void regressionFoldCaseLit() {
    Ident seven = topId("tlo", "TloFold", "seven");
    Ident u = lid("fu", 1);
    Ident wb = lid("fwb", 2);
    Expr rhs5 = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("1"))), INT, null);
    Expr rhs7 = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("2"))), INT, null);
    Expr body = new CaseE(new LitE(num("7")), lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("5"), List.of(), rhs5),
            new Alt("lit", null, num("7"), List.of(), rhs7),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(u), new LitArg(num("0"))), INT, null))));
    Bind sevenB = new Bind(tb(seven, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT, false));
    Doc pre = new Doc("tlo", "TloFold", List.of(),
        List.of(new BindGroup(false, List.of(sevenB))), Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_LIT, 0L);
    check("tlo: regression fold-case resolves the manifest literal", rewrote == 1L,
        "rewrote=" + rewrote);
    check("tlo: regression fold-case keeps one arm", caseAlts(post, "seven") == 1,
        "alts=" + caseAlts(post, "seven"));
    check("tlo: regression fold-case keeps the entry", hasTopBind(post, "seven"),
        "entry binding dropped");
  }

  /**
   * Regression: a {@code default}-first dispatch keeps its live later
   * {@code lit} arms. The backend compiles {@code default} as the
   * catch-all fallthrough (literal arms test first), so dropping a
   * later arm deletes live code; the old positional rule did exactly
   * that on frontend-emitted {@code default}-first prim cases.
   */
  private static void regressionDefaultFirstLitSurvives() {
    Ident pick = topId("tlo", "TloFoldD", "pick");
    Ident u = lid("du", 1);
    Ident wb = lid("dwb", 2);
    Expr scrut = new OpE(primop(">=#"),
        List.of(new VarArg(u), new LitArg(num("0"))), INT, null);
    Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"),
                List.of(new VarArg(u), new LitArg(num("0"))), INT, null)),
            new Alt("lit", null, num("1"), List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(u), new LitArg(num("1"))), INT, null))));
    Doc pre = new Doc("tlo", "TloFoldD", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.DEDUP_ARM, 0L);
    check("tlo: regression default-first case keeps its live lit arm", post == pre
        && rewrote == 0L && caseAlts(post, "pick") == 2,
        "default-first dispatch must keep both arms");
  }

  /**
   * Callee library: {@code k2 x y = x +# y} on unboxed ints.
   */
  private static Doc buildK2Callee(Ident k2) {
    Ident x = lid("kx", 1);
    Ident y = lid("ky", 2);
    Expr body = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null);
    Bind kb = new Bind(new Binder(k2, INT, true),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, INT, false), new Binder(y, INT, false)), body, INT, false));
    return new Doc("imp", "TloLib", List.of(), List.of(new BindGroup(false, List.of(kb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /**
   * Caller: {@code swap2 a b = k2 b a} (permuted tail wrapper over an
   * external) with one saturated site in {@code bench}.
   */
  private static Doc buildSwapCaller(Ident k2) {
    String unit = "tlo";
    String mod = "TloMain";
    Ident swap2 = topId(unit, mod, "swap2");
    Ident bench = topId(unit, mod, "bench");
    Ident a = lid("sa", 1);
    Ident b = lid("sb", 2);
    Ident p = lid("sp", 3);
    Ident q = lid("sq", 4);
    Closure swapCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
        new App(k2, List.of(new VarArg(b), new VarArg(a))), INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(p, INT, false), new Binder(q, INT, false)),
        new App(swap2, List.of(new VarArg(p), new VarArg(q))), INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(new Binder(swap2, INT, true), swapCl),
            new Bind(new Binder(bench, INT, true), benchCl)))),
        Map.of(), Map.of(),
        Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  /** Regression: the permuted wrapper retargets to the external terminus. */
  private static void regressionSaturatedPermuted() {
    Ident k2 = extId("imp", "TloLib", "k2");
    Ident swap2 = topId("tlo", "TloMain", "swap2");
    Doc pre = buildSwapCaller(k2);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    check("tlo: regression saturated-tail-call retargets the permuted site", rewrote == 1L,
        "rewrote=" + rewrote);
    check("tlo: regression wrapper binding stays", hasTopBind(post, "swap2")
        && hasTopBind(post, "bench"), "wrapper or entry binding dropped");
    check("tlo: regression every wrapper site retargeted",
        countFunTargets(post, swap2.key()) == 0 && countFunTargets(pre, swap2.key()) == 1,
        "permuted site kept the wrapper call");
    check("tlo: regression terminus gains the site",
        countFunTargets(post, k2.key()) == 2 && countFunTargets(pre, k2.key()) == 1,
        "terminus must carry the wrapper body plus the retargeted site");
  }

  /**
   * Regression: a directly nested dispatch floats out.
   * {@code pick s v = case (case s +# 0# of { 0# -> v +# 0#; _ -> v +# 1# })
   * of { 0# -> r +# 10#; _ -> r +# 20# }} floats once.
   */
  private static void regressionTailLoopFloat() {
    Ident pick = topId("tlo", "TloLoop", "pick");
    Ident s = lid("ps", 1);
    Ident v = lid("pv", 2);
    Ident t = lid("pt", 3);
    Ident r = lid("pr", 4);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("1"))), INT, null))));
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("10"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("20"))), INT, null))));
    Bind pickB = new Bind(tb(pick, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body, INT,
            false));
    Doc pre = new Doc("tlo", "TloLoop", List.of(),
        List.of(new BindGroup(false, List.of(pickB))), Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_OF_CASE, 0L);
    check("tlo: regression tail-loop floats the nested dispatch", rewrote == 1L,
        "rewrote=" + rewrote);
    check("tlo: regression floated scrutinee is direct", floatedShape(post, "pick"),
        "outer scrutinee must be the arithmetic step after the float");
  }

  /**
   * Regression: a directly nested plain {@code let} floats into a
   * sibling single-bind nest under its parent. {@code flat a = let x =
   * a +# 1# in let y = a +# 2# in x +# y} keeps both bindings in nested
   * singletons computing {@code 2 * a + 3}: the wire format (Reader
   * V6.5) allows exactly one bind per non-recursive let, so no
   * multi-bind group is ever built.
   */
  private static void regressionLoopBodyFlatten() {
    Ident flat = topId("tlo", "TloNorm", "flat");
    Ident a = lid("na", 1);
    Ident x = lid("nx", 2);
    Ident y = lid("ny", 3);
    Expr xRhs = new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("1"))), INT, null);
    Expr yRhs = new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("2"))), INT, null);
    Expr body = new LetE(false, false, List.of(new Bind(lb(x, INT),
            new Closure("updatable", "none", List.of(a), List.of(), xRhs, INT, false))),
        new LetE(false, false, List.of(new Bind(lb(y, INT),
            new Closure("updatable", "none", List.of(a), List.of(), yRhs, INT, false))),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null)));
    Bind flatB = new Bind(tb(flat, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)), body, INT, false));
    Doc pre = new Doc("tlo", "TloNorm", List.of(),
        List.of(new BindGroup(false, List.of(flatB))), Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
    check("tlo: regression loop-body-normalize merges the nested lets", rewrote == 1L,
        "rewrote=" + rewrote);
    check("tlo: regression merged group holds both bindings",
        letGroupSize(post, "flat") == 1 && nestedSingleLets(post, "flat"),
        "the floated nest must be single-bind lets holding both bindings: size="
            + letGroupSize(post, "flat"));
  }

  /**
   * Regression: a stale stored free keeps its nest. The inner thunk
   * claims the outer binder in its capture list but never reads it (an
   * earlier pass dropped the use); merging would orphan the stored
   * free, so the nest keeps its shape and still verifies. Before the
   * stored-free gate this failed closed-ward: verify rejected the
   * merged document with an uncaptured outer local.
   */
  private static void regressionStaleFreeStays() {
    Ident f = topId("tlo", "TloStale", "f");
    Ident g = topId("imp", "Lib", "g");
    Ident h = topId("imp", "Lib", "h");
    Ident x = lid("za", 30);
    Ident a = lid("zb", 31);
    Ident b = lid("zc", 32);
    Expr body = new LetE(false, false, List.of(new Bind(lb(a, INT),
            new Closure("updatable", "none", List.of(x), List.of(),
                new App(g, List.of(new VarArg(x))), INT, false))),
        new LetE(false, false, List.of(new Bind(lb(b, INT),
            // Stale by construction: free names the outer binder, but the
            // body never reads it.
            new Closure("updatable", "none", List.of(a), List.of(),
                new App(h, List.of()), INT, false))),
            new App(b, List.of())));
    Doc pre = new Doc("tlo", "TloStale", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(g.key(), new External(g, 1, "function", "other", INT, false),
            h.key(), new External(h, 0, "function", "other", INT, false)),
        new Interface("c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    check("tlo: regression stale stored free keeps its nest", post == pre
        && ctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "a stale free must fail the merge closed");
  }

  /**
   * Regression: a five-arm prim tower floats under the copy budget.
   * {@code pick5 s v = case (case s of { 0#..3#,_ }) of { _ -> r }} has
   * five copies (5 inner, 1 outer), inside the budget the old per-arm
   * caps refused.
   */
  private static void regressionCopyBudgetFloat() {
    Ident pick5 = topId("tlo", "TloCopy", "pick5");
    Ident s = lid("bs", 1);
    Ident v = lid("bv", 2);
    Ident t = lid("bt", 3);
    Ident r = lid("br", 4);
    List<Alt> arms = new ArrayList<>();
    arms.add(new Alt("lit", null, num("0"), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null)));
    arms.add(new Alt("lit", null, num("1"), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("1"))), INT, null)));
    arms.add(new Alt("lit", null, num("2"), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("2"))), INT, null)));
    arms.add(new Alt("lit", null, num("3"), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("3"))), INT, null)));
    arms.add(new Alt("default", null, null, List.of(),
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("4"))), INT, null)));
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(), List.copyOf(arms));
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("0"))), INT, null))));
    Bind pickB = new Bind(tb(pick5, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body, INT,
            false));
    Doc pre = new Doc("tlo", "TloCopy", List.of(),
        List.of(new BindGroup(false, List.of(pickB))), Map.of(), Map.of(), Map.of(),
        new Interface("uuuuuuuuuuuuuuuuuuuuuuuuuuuuuuuu", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_OF_CASE, 0L);
    check("tlo: regression copy budget floats the five-arm tower", rewrote == 1L,
        "rewrote=" + rewrote);
    check("tlo: regression five-arm scrutinee is direct", floatedShape(post, "pick5"),
        "outer scrutinee must be the arithmetic step after the float");
  }

  /**
   * Regression: floated literal arms settle to their taken arm.
   * {@code pick s v = case (case s of { 0# -> 1#; 1# -> 2#; _ -> 3# }) of
   * { _ -> v +# 100# }} floats, and every moved {@code case <lit>} over
   * the binder-free body settles to the body itself: no nested dispatch
   * survives on any arm.
   */
  private static void regressionSettleLit() {
    Ident pick = topId("tlo", "TloSettle", "pick");
    Ident s = lid("ds", 1);
    Ident v = lid("dv", 2);
    Ident t = lid("dt", 3);
    Ident r = lid("dr", 4);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(), new LitE(num("1"))),
            new Alt("lit", null, num("1"), List.of(), new LitE(num("2"))),
            new Alt("default", null, null, List.of(), new LitE(num("3")))));
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("100"))), INT, null))));
    Bind pickB = new Bind(tb(pick, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body, INT,
            false));
    Doc pre = new Doc("tlo", "TloSettle", List.of(),
        List.of(new BindGroup(false, List.of(pickB))), Map.of(), Map.of(), Map.of(),
        new Interface("vvvvvvvvvvvvvvvvvvvvvvvvvvvvvvvv", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long settled = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_LIT_SETTLE, 0L);
    check("tlo: regression literal arms settle", settled == 3L, "settled=" + settled);
    check("tlo: regression settled arms carry no dispatch", settledArmCases(post, "pick") == 0,
        "every floated arm must be the bare body");
  }

  /**
   * Regression: the {@code unIO} formal-callee pair keeps its shape.
   * {@code unIO1 = \ds -> ds} calls its own formal, so it is not a
   * redirection; {@code unIO = \eta -> unIO1 eta} must not retarget its
   * site to the bare formal (which no call site can see). Before the
   * formal-target refusal this failed closed-ward: verify rejected the
   * rewritten document with an uncaptured local.
   */
  private static void regressionUnioStays() {
    Ident unIO = topId("tlo", "TloUnio", "unIO");
    Ident unIO1 = topId("tlo", "TloUnio", "unIO1");
    Ident run = topId("tlo", "TloUnio", "run");
    Ident eta = lid("ue", 1);
    Ident ds = lid("uds", 2);
    Ident x = lid("ux", 3);
    Bind unIO1B = new Bind(tb(unIO1, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(ds, INT)), new App(ds, List.of()), INT, false));
    Bind unIOB = new Bind(tb(unIO, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(eta, INT)), new App(unIO1, List.of(new VarArg(eta))), INT, false));
    Bind runB = new Bind(tb(run, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT)), new App(unIO, List.of(new VarArg(x))), INT, false));
    Doc pre = new Doc("tlo", "TloUnio", List.of(),
        List.of(new BindGroup(false, List.of(unIO1B, unIOB, runB))),
        Map.of(), Map.of(), Map.of(),
        new Interface("f0f0f0f0f0f0f0f0f0f0f0f0f0f0f0f0", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    check("tlo: regression formal-callee pair keeps its shape", post == pre
        && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
        "the unIO pair must never retarget");
  }

  // --------------------------------------------------------------- positive

  /** Positive ({@code +}): the folded dispatch executes exactly. */
  private static void positiveFoldCaseExec() {
    Ident seven = topId("tlo", "TloFoldX", "seven");
    Ident u = lid("eu", 1);
    Ident wb = lid("ewb", 2);
    Expr rhs5 = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("1"))), INT, null);
    Expr rhs7 = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("2"))), INT, null);
    Expr body = new CaseE(new LitE(num("7")), lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("5"), List.of(), rhs5),
            new Alt("lit", null, num("7"), List.of(), rhs7),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(u), new LitArg(num("0"))), INT, null))));
    Doc pre = new Doc("tlo", "TloFoldX", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(seven, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    try {
      Compiled preC = compileDoc(pre, "tlo", "TloFoldX");
      Compiled postC = compileDoc(post, "tlo", "TloFoldX");
      checkLoader(preC, "tlo-fold-pre");
      checkLoader(postC, "tlo-fold-post");
      Info preInfo = new Linker(filesOf(preC)).link("TloFoldX", "seven", 1, List.of("int"),
          List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("TloFoldX", "seven", 1, List.of("int"),
          List.of("int"));
      boolean exact = true;
      for (long w : new long[] {0L, 1L, -1L, 5L, Long.MAX_VALUE, Long.MIN_VALUE}) {
        if (runInts(preInfo, w) != w + 2L || runInts(postInfo, w) != w + 2L) {
          exact = false;
        }
      }
      check("tlo: positive folded dispatch pre/post agree", exact,
          "seven must add two on every edge");
    } catch (Throwable e) {
      check("tlo: positive folded dispatch exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): duplicate {@code lit} arms collapse to the
   * first while a {@code default}-first dispatch keeps its live later
   * arms; the second {@code default} drops.
   */
  private static void positiveDedupGeneral() {
    Ident pick = topId("tlo", "TloDedup", "pick");
    Ident u = lid("eu2", 1);
    Ident wb = lid("ewb2", 2);
    Expr scrut = new OpE(primop(">=#"),
        List.of(new VarArg(u), new LitArg(num("0"))), INT, null);
    Expr defRhs = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("0"))), INT, null);
    Expr litRhs = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("1"))), INT, null);
    Expr dupRhs = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("2"))), INT, null);
    Expr def2Rhs = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("3"))), INT, null);
    Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), defRhs),
            new Alt("lit", null, num("1"), List.of(), litRhs),
            new Alt("lit", null, num("1"), List.of(), dupRhs),
            new Alt("default", null, null, List.of(), def2Rhs)));
    Doc pre = new Doc("tlo", "TloDedup", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dededeadddededeadddededeadddeded", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.DEDUP_ARM, 0L);
    CaseE kept = topCase(post, "pick");
    boolean shape = kept != null && kept.alts().size() == 2
        && "default".equals(kept.alts().get(0).c())
        && kept.alts().get(0).rhs() == defRhs
        && "lit".equals(kept.alts().get(1).c())
        && kept.alts().get(1).rhs() == litRhs;
    check("tlo: positive duplicate arms collapse", rewrote == 1L && shape,
        "duplicate lit and second default must drop, live arms stay");
  }

  /**
   * Positive ({@code +}): arms with structurally identical right-hand
   * sides collapse to one {@code default} arm over the same scrutinee.
   */
  private static void positiveSameRhsGeneral() {
    Ident pick = topId("tlo", "TloSame", "pick");
    Ident u = lid("eu3", 1);
    Ident wb = lid("ewb3", 2);
    Expr scrut = new OpE(primop(">=#"),
        List.of(new VarArg(u), new LitArg(num("0"))), INT, null);
    Expr same = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("9"))), INT, null);
    Expr body = new CaseE(scrut, lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("1"), List.of(), same),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"),
                    List.of(new VarArg(u), new LitArg(num("9"))), INT, null))));
    Doc pre = new Doc("tlo", "TloSame", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.SAME_RHS, 0L);
    CaseE kept = topCase(post, "pick");
    boolean shape = kept != null && kept.alts().size() == 1
        && "default".equals(kept.alts().get(0).c())
        && kept.alts().get(0).rhs() == same;
    check("tlo: positive identical arms collapse", rewrote == 1L && shape,
        "equal arms must collapse to one default arm");
  }

  /** Positive ({@code +}): the retargeted wrapper executes exactly. */
  private static void positiveSaturatedExec() {
    Ident k2 = extId("imp", "TloLib", "k2");
    Doc callee = buildK2Callee(k2);
    Doc pre = buildSwapCaller(k2);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    try {
      Compiled preC = compileDoc2(pre, "TloMain", callee, "TloLib");
      Compiled postC = compileDoc2(post, "TloMain", callee, "TloLib");
      Compiled calC = compileDoc(callee, "imp", "TloLib");
      checkLoader(preC, "tlo-sat-pre");
      checkLoader(postC, "tlo-sat-post");
      checkLoader(calC, "tlo-sat-cal");
      boolean exact = true;
      for (long[] pair : new long[][] {{3L, 4L}, {0L, 0L}, {-5L, 9L}, {Long.MAX_VALUE, 1L}}) {
        long want = pair[0] + pair[1];
        if (runEntry2(preC, calC, "TloMain", "bench", pair[0], pair[1]) != want
            || runEntry2(postC, calC, "TloMain", "bench", pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      check("tlo: positive permuted wrapper pre/post agree", exact,
          "bench must add its two arguments on every edge");
    } catch (Throwable e) {
      check("tlo: positive permuted wrapper exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the floated dispatch executes exactly.
   * {@code pick s v}: inner {@code v} (or {@code v +# 1#}) selected on
   * {@code s}, outer adds ten on zero else twenty.
   */
  private static void positiveTailLoopExec() {
    Ident pick = topId("tlo", "TloLoopX", "pick");
    Ident s = lid("xs", 1);
    Ident v = lid("xv", 2);
    Ident t = lid("xt", 3);
    Ident r = lid("xr", 4);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("1"))), INT, null))));
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("10"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("20"))), INT, null))));
    Doc pre = new Doc("tlo", "TloLoopX", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body,
                INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("gggggggggggggggggggggggggggggggg", Map.of()));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    try {
      Compiled preC = compileDoc(pre, "tlo", "TloLoopX");
      Compiled postC = compileDoc(post, "tlo", "TloLoopX");
      checkLoader(preC, "tlo-loop-pre");
      checkLoader(postC, "tlo-loop-post");
      Info preInfo = new Linker(filesOf(preC)).link("TloLoopX", "pick", 2,
          List.of("int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("TloLoopX", "pick", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{0L, 5L}, {1L, 5L}, {0L, 0L}, {-1L, -1L}, {7L, -3L}}) {
        long innerV = pair[1] + (pair[0] == 0L ? 0L : 1L);
        long want = innerV + (innerV == 0L ? 10L : 20L);
        if (runInts(preInfo, pair[0], pair[1]) != want
            || runInts(postInfo, pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      check("tlo: positive floated dispatch pre/post agree", exact,
          "pick must match the nested-dispatch values on every edge");
    } catch (Throwable e) {
      check("tlo: positive floated dispatch exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): merged lets and the floated case execute
   * exactly. {@code flat a = 2 * a + 3} via let-bound {@code add} and
   * {@code inc} functions sequenced through case binders; {@code cole s
   * a} adds twenty (or ten on a zero sum) over the applied sum. Strict
   * unboxed values are never let-bound (a heap thunk cannot carry a
   * non-lifted result): intermediates sequence through function calls
   * and case binders, exactly as the producer emits them.
   */
  private static void positiveNormalizeExec() {
    Ident flat = topId("tlo", "TloNormX", "flat");
    Ident cole = topId("tlo", "TloNormX", "cole");
    Ident add = lid("cadd", 21);
    Ident inc = lid("cinc", 22);
    Ident plus = lid("cplus", 23);
    Ident a = lid("ca", 1);
    Ident s2 = lid("cs", 4);
    Ident a2 = lid("ca2", 5);
    Ident rr = lid("cr", 7);
    Ident p1 = lid("cq1", 10);
    Ident p2 = lid("cq2", 11);
    Ident z = lid("cz", 12);
    Ident t1 = lid("ct1", 13);
    Ident t2 = lid("ct2", 14);
    Expr flatBody = new LetE(false, false, List.of(new Bind(lb(add, INT),
            new Closure("reentrant", "none", List.of(),
                List.of(lb(p1, INT), lb(p2, INT)),
                new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(p2)), INT, null), INT,
                false))),
        new LetE(false, false, List.of(new Bind(lb(inc, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(z, INT)),
                new OpE(primop("+#"), List.of(new VarArg(z), new LitArg(num("1"))), INT, null),
                INT, false))),
            new CaseE(new App(inc, List.of(new VarArg(a))), lb(t1, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(new App(inc, List.of(new VarArg(t1))), lb(t2, INT), primAlt(),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(add, List.of(new VarArg(t1), new VarArg(t2)))))))))));
    Expr coleScrut = new LetE(false, false, List.of(new Bind(lb(plus, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(p1, INT), lb(p2, INT)),
                new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(p2)), INT, null), INT,
                false))),
        new App(plus, List.of(new VarArg(a2), new VarArg(s2))));
    Expr coleBody = new CaseE(coleScrut, lb(rr, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(rr), new LitArg(num("10"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(rr), new LitArg(num("20"))), INT,
                    null))));
    Doc pre = new Doc("tlo", "TloNormX", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(flat, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), flatBody, INT, false)),
            new Bind(tb(cole, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(s2, INT), lb(a2, INT)), coleBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    long flatN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
    long letN = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.CASE_OF_LET, 0L);
    check("tlo: positive normalize merges and floats", flatN == 1L && letN == 1L,
        "flat=" + flatN + " cole=" + letN);
    try {
      Compiled preC = compileDoc(pre, "tlo", "TloNormX");
      Compiled postC = compileDoc(post, "tlo", "TloNormX");
      checkLoader(preC, "tlo-norm-pre");
      checkLoader(postC, "tlo-norm-post");
      Info preFlat = new Linker(filesOf(preC)).link("TloNormX", "flat", 1, List.of("int"),
          List.of("int"));
      Info postFlat = new Linker(filesOf(postC)).link("TloNormX", "flat", 1, List.of("int"),
          List.of("int"));
      Info preCole = new Linker(filesOf(preC)).link("TloNormX", "cole", 2,
          List.of("int", "int"), List.of("int"));
      Info postCole = new Linker(filesOf(postC)).link("TloNormX", "cole", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long w : new long[] {0L, 10L, -4L, 100L}) {
        if (runInts(preFlat, w) != 2L * w + 3L || runInts(postFlat, w) != 2L * w + 3L) {
          exact = false;
        }
      }
      for (long[] pair : new long[][] {{2L, 3L}, {0L, 0L}, {-2L, 2L}, {5L, -5L}}) {
        long sum = pair[0] + pair[1];
        long want = sum + (sum == 0L ? 10L : 20L);
        if (runInts(preCole, pair[0], pair[1]) != want
            || runInts(postCole, pair[0], pair[1]) != want) {
          exact = false;
        }
      }
      check("tlo: positive normalized bodies pre/post agree", exact,
          "flat and cole must match on every edge");
    } catch (Throwable e) {
      check("tlo: positive normalized bodies exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries
   * the permuted retarget and the nested-dispatch float end to end with
   * byte-identical execution.
   */
  private static void positiveDefaultWired() {
    Ident k2 = extId("imp", "TloLib", "k2");
    Doc callee = buildK2Callee(k2);
    Doc pre = buildSwapCaller(k2);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("tlo: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("tlo: default pipeline runs", true, "");
    JstgVerify.verify(post);
    OptCtx ctx = new OptCtx(true, 4);
    JstgOpt.run(pre, "default", ctx);
    long satN = ctx.statsFor(SaturatedTailCallPass.NAME).counters()
        .getOrDefault("rewrote/" + SaturatedTailCallPass.SAT_TAIL_CALL, 0L);
    check("tlo: default pipeline carries the permuted retarget", satN == 1L, "sat=" + satN);
    try {
      Compiled preC = compileDoc2(pre, "TloMain", callee, "TloLib");
      Compiled postC = compileDoc2(post, "TloMain", callee, "TloLib");
      Compiled calC = compileDoc(callee, "imp", "TloLib");
      checkLoader(preC, "tlo-def-pre");
      checkLoader(postC, "tlo-def-post");
      checkLoader(calC, "tlo-def-cal");
      long preVal = runEntry2(preC, calC, "TloMain", "bench", 3L, 4L);
      long postVal = runEntry2(postC, calC, "TloMain", "bench", 3L, 4L);
      check("tlo: default pre/post agree", preVal == 7L && postVal == 7L,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("tlo: default end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): the settled tower executes exactly.
   * {@code pick s v}: every arm settles to {@code v +# 100#}, so pre and
   * post agree at {@code v + 100} on every edge.
   */
  private static void positiveSettleExec() {
    Ident pick = topId("tlo", "TloSettleX", "pick");
    Ident s = lid("es", 1);
    Ident v = lid("ev", 2);
    Ident t = lid("et", 3);
    Ident r = lid("er", 4);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(), new LitE(num("1"))),
            new Alt("lit", null, num("1"), List.of(), new LitE(num("2"))),
            new Alt("default", null, null, List.of(), new LitE(num("3")))));
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("100"))), INT, null))));
    Doc pre = new Doc("tlo", "TloSettleX", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), body,
                INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("wwwwwwwwwwwwwwwwwwwwwwwwwwwwwwww", Map.of()));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    try {
      Compiled preC = compileDoc(pre, "tlo", "TloSettleX");
      Compiled postC = compileDoc(post, "tlo", "TloSettleX");
      checkLoader(preC, "tlo-settle-pre");
      checkLoader(postC, "tlo-settle-post");
      Info preInfo = new Linker(filesOf(preC)).link("TloSettleX", "pick", 2,
          List.of("int", "int"), List.of("int"));
      Info postInfo = new Linker(filesOf(postC)).link("TloSettleX", "pick", 2,
          List.of("int", "int"), List.of("int"));
      boolean exact = true;
      for (long[] pair : new long[][] {{0L, 0L}, {1L, 7L}, {2L, -3L}, {5L, 0L}, {-1L, -1L}}) {
        if (runInts(preInfo, pair[0], pair[1]) != pair[1] + 100L
            || runInts(postInfo, pair[0], pair[1]) != pair[1] + 100L) {
          exact = false;
        }
      }
      check("tlo: positive settled tower pre/post agree", exact,
          "pick must add one hundred on every edge");
    } catch (Throwable e) {
      check("tlo: positive settled tower exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a valid wrapper still retargets next to
   * formal-callee siblings that stay. {@code fwd} redirects to the
   * external {@code k}; {@code ap = \f x -> f x} applies its own formal
   * and keeps every site.
   */
  private static void positiveMixedWrapper() {
    Ident fwd = topId("tlo", "TloMix", "fwd");
    Ident ap = topId("tlo", "TloMix", "ap");
    Ident run = topId("tlo", "TloMix", "run");
    Ident run2 = topId("tlo", "TloMix", "run2");
    Ident k = topId("imp", "Lib", "k");
    Ident a = lid("ma", 1);
    Ident b = lid("mb", 2);
    Ident f = lid("mf", 3);
    Ident y = lid("my", 4);
    Ident p = lid("mp", 5);
    Ident q = lid("mq", 6);
    Ident u = lid("mu", 7);
    Bind fwdB = new Bind(tb(fwd, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT)),
        new App(k, List.of(new VarArg(a), new VarArg(b))), INT, false));
    Bind apB = new Bind(tb(ap, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(f, INT), lb(y, INT)),
        new App(f, List.of(new VarArg(y))), INT, false));
    Bind runB = new Bind(tb(run, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(p, INT), lb(q, INT)),
        new App(fwd, List.of(new VarArg(p), new VarArg(q))), INT, false));
    Bind run2B = new Bind(tb(run2, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(u, INT)), new App(ap, List.of(new VarArg(u), new VarArg(u))), INT,
            false));
    Doc pre = new Doc("tlo", "TloMix", List.of(),
        List.of(new BindGroup(false, List.of(fwdB, apB, runB, run2B))),
        Map.of(), Map.of(), Map.of(k.key(), new External(k, 2, "function", "other", INT, false)),
        new Interface("e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1e1", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    check("tlo: positive valid wrapper retargets next to formal callees",
        countFunTargets(post, fwd.key()) == 0 && countFunTargets(post, k.key()) == 2
            && countFunTargets(post, ap.key()) == 1,
        "fwd collapses to k while ap keeps its site");
  }

  /**
   * Positive ({@code +}): the stale-free gate is surgical. A stale
   * nest keeps its shape while a clean nest in the same closure still
   * merges, so valid normalization is never lost to the new refusal.
   */
  private static void positiveStaleFreeSurgical() {
    Ident f = topId("tlo", "TloSurg", "f");
    Ident g = topId("imp", "Lib", "g");
    Ident h = topId("imp", "Lib", "h");
    Ident g2 = topId("imp", "Lib", "g2");
    Ident h2 = topId("imp", "Lib", "h2");
    Ident x = lid("ya", 40);
    Ident a = lid("yb", 41);
    Ident b = lid("yc", 42);
    Ident c = lid("yd", 43);
    Ident d = lid("ye", 44);
    Expr cleanInner = new LetE(false, false, List.of(new Bind(lb(d, INT),
            new Closure("updatable", "none", List.of(x), List.of(),
                new App(h2, List.of(new VarArg(x))), INT, false))),
        new App(d, List.of()));
    Expr cleanNest = new LetE(false, false, List.of(new Bind(lb(c, INT),
            new Closure("updatable", "none", List.of(x), List.of(),
                new App(g2, List.of(new VarArg(x))), INT, false))),
        cleanInner);
    Expr staleNest = new LetE(false, false, List.of(new Bind(lb(a, INT),
            new Closure("updatable", "none", List.of(x), List.of(),
                new App(g, List.of(new VarArg(x))), INT, false))),
        new LetE(false, false, List.of(new Bind(lb(b, INT),
            new Closure("updatable", "none", List.of(a), List.of(),
                new App(h, List.of()), INT, false))),
            cleanNest));
    Doc pre = new Doc("tlo", "TloSurg", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)), staleNest, INT,
                false))))),
        Map.of(), Map.of(),
        Map.of(g.key(), new External(g, 1, "function", "other", INT, false),
            h.key(), new External(h, 0, "function", "other", INT, false),
            g2.key(), new External(g2, 1, "function", "other", INT, false),
            h2.key(), new External(h2, 1, "function", "other", INT, false)),
        new Interface("d4d4d4d4d4d4d4d4d4d4d4d4d4d4d4d4", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(LoopBodyNormalizePass.NAME).counters()
        .getOrDefault("rewrote/" + LoopBodyNormalizePass.LET_FLATTEN, 0L);
    check("tlo: positive stale-free gate stays surgical", rewrote == 2L
        && storedFree(post, "f", "yb") == 1,
        "the clean nests merge while the stale free keeps its nest");
  }

  // --------------------------------------------------------------- negative

  /** Negative ({@code -}): stuck and binder-reading cases keep shape. */
  private static void negativeFoldCaseStays() {
    Ident stuck = topId("tlo", "TloNegF", "stuck");
    Ident use = topId("tlo", "TloNegF", "use");
    Ident s = lid("fs", 1);
    Ident r = lid("fr", 2);
    Ident wb = lid("fwb", 3);
    Ident q = lid("fq", 4);
    Expr stuckBody = new CaseE(new LitE(num("7")), lb(r, INT), primAlt(),
        List.of(new Alt("lit", null, num("5"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("1"))), INT, null))));
    Ident c1 = conIdent("tlo", "TloNegF", "C1");
    Ident c2 = conIdent("tlo", "TloNegF", "C2");
    Ident mk = conIdent("tlo", "TloNegF", "Mk");
    Expr armRhs = new ConE(mk, List.of(new VarArg(q)), List.<List<Rep>>of());
    Expr useBody = new CaseE(new App(s, List.of()), lb(wb, List.of(Rep.LIFTED)), algAlt(),
        List.of(new Alt("data", c1, null, List.of(lb(q, List.of(Rep.LIFTED))), armRhs),
            new Alt("data", c2, null, List.of(lb(q, List.of(Rep.LIFTED))), armRhs)));
    Doc pre = new Doc("tlo", "TloNegF", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(stuck, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(s, INT)), stuckBody, INT, false)),
            new Bind(new Binder(use, List.of(Rep.LIFTED), true),
                new Closure("reentrant", "none", List.of(), List.of(lb(s, List.of(Rep.LIFTED))),
                    useBody, List.of(Rep.LIFTED), false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    check("tlo: negative stuck and binder-reading cases never rewrite", post == pre
        && ctx.statsFor(FoldCasePass.NAME).rewrittenSites() == 0L,
        "stuck dispatch and binder-reading arms must fail closed");
  }

  /**
   * Negative ({@code -}): a literal fold that would orphan a surviving
   * stored free keeps its case. The taken default arm's nested closure
   * over-approximates its capture list with the case binder; dropping
   * the dispatch would delete that binder, so the fold fails closed.
   */
  private static void negativeFoldCaseOrphanStays() {
    Ident f = topId("tlo", "TloNegO", "f");
    Ident h = topId("imp", "Lib", "h");
    Ident u = lid("ou", 1);
    Ident wb = lid("owb", 2);
    Ident sat = lid("osat", 4);
    Ident y = lid("oy", 5);
    Rhs satRhs = new Closure("reentrant", "none", List.of(wb), List.of(lb(y, INT)),
        new App(h, List.of(new VarArg(y))), INT, false);
    Expr rhsDef = new LetE(false, false, List.of(new Bind(lb(sat, INT), satRhs)),
        new App(sat, List.of(new VarArg(u))));
    Expr rhs2 = new OpE(primop("+#"),
        List.of(new VarArg(u), new LitArg(num("4"))), INT, null);
    Expr body = new CaseE(new LitE(num("1")), lb(wb, INT), primAlt(),
        List.of(new Alt("lit", null, num("2"), List.of(), rhs2),
            new Alt("default", null, null, List.of(), rhsDef)));
    Doc pre = new Doc("tlo", "TloNegO", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(u, INT)), body, INT,
                false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, FoldCasePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(FoldCasePass.NAME).counters()
        .getOrDefault("rewrote/" + FoldCasePass.FOLD_LIT, 0L);
    check("tlo: negative orphaned stored free keeps its case", post == pre
        && rewrote == 0L && caseAlts(post, "f") == 2,
        "a fold that orphans a stored free must fail closed");
  }

  /**
   * Negative ({@code -}): a literal settle that would orphan a surviving
   * stored free keeps the moved dispatch. The settled arm's nested
   * closure over-approximates its capture list with the moved case
   * binder; settling to the bare arm would delete that binder, so the
   * settle fails closed while the float still fires around it.
   */
  private static void negativeSettleOrphanStays() {
    Ident pick = topId("tlo", "TloNegT", "pick");
    Ident h = topId("imp", "Lib", "h");
    Ident s = lid("tu", 1);
    Ident t = lid("tt", 2);
    Ident r = lid("tr", 3);
    Ident sat = lid("tsat", 5);
    Ident y = lid("ty", 6);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(), new LitE(num("5")))));
    Rhs satRhs = new Closure("reentrant", "none", List.of(r), List.of(lb(y, INT)),
        new App(h, List.of(new VarArg(y))), INT, false);
    Expr rhs5 = new LetE(false, false, List.of(new Bind(lb(sat, INT), satRhs)),
        new App(sat, List.of(new VarArg(s))));
    Expr rhsDef = new OpE(primop("+#"),
        List.of(new VarArg(s), new LitArg(num("4"))), INT, null);
    Expr body = new CaseE(inner, lb(r, INT), primAlt(),
        List.of(new Alt("lit", null, num("5"), List.of(), rhs5),
            new Alt("default", null, null, List.of(), rhsDef)));
    Doc pre = new Doc("tlo", "TloNegT", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(pick, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT)), body, INT,
                false))))),
        Map.of(), Map.of(),
        Map.of(h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("abababababababababababababababab", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, TailLoopPass.NAME, ctx);
    JstgVerify.verify(post);
    long floated = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_OF_CASE, 0L);
    long settled = ctx.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_LIT_SETTLE, 0L);
    CaseE outer = topCase(post, "pick");
    boolean kept = outer != null && outer.alts().size() == 1
        && outer.alts().get(0).rhs() instanceof CaseE moved
        && moved.alts().size() == 2;
    check("tlo: negative orphaned settle keeps its dispatch", floated == 1L
        && settled == 0L && kept,
        "a settle that orphans a stored free must fail closed");
  }

  /** Negative ({@code -}): non-wrapper callees and shapes never rewrite. */
  private static void negativeSaturatedStays() {
    // Thunk (zero formals) keeps sharing.
    Ident k2 = extId("imp", "TloLib", "k2");
    Ident t = topId("tlo", "TloNegS", "t");
    Ident top = topId("tlo", "TloNegS", "top");
    Ident a = lid("ga", 1);
    Ident v = lid("gv", 2);
    Closure tCl = new Closure("updatable", "none", List.of(), List.of(),
        new App(k2, List.of(new LitArg(num("1")), new LitArg(num("2")))), INT, false);
    Expr topBody = new CaseE(new App(t, List.of()), lb(v, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Doc thunkDoc = new Doc("tlo", "TloNegS", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(t, INT), tCl),
            new Bind(tb(top, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(a, INT)), topBody, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
        new Interface("jjjjjjjjjjjjjjjjjjjjjjjjjjjjjjjj", Map.of()));
    JstgVerify.verify(thunkDoc);
    OptCtx ctxT = new OptCtx(true, 4);
    Doc postT = JstgOpt.run(thunkDoc, SaturatedTailCallPass.NAME, ctxT);
    check("tlo: negative thunk keeps sharing", postT == thunkDoc
        && ctxT.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
        "nullary thunk must never register");

    // Under-saturated site, self-recursion, cycle, and local terminus.
    Ident w2 = topId("tlo", "TloNegS2", "w2");
    Ident go = topId("tlo", "TloNegS2", "go");
    Ident h = topId("tlo", "TloNegS2", "h");
    Ident f = topId("tlo", "TloNegS2", "f");
    Ident g = topId("tlo", "TloNegS2", "g");
    Ident x = lid("hx", 1);
    Ident yy = lid("hy", 2);
    Ident p = lid("hp", 3);
    Bind w2B = new Bind(tb(w2, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(yy, INT)),
        new App(k2, List.of(new VarArg(x), new VarArg(yy))), INT, false));
    Expr under = new App(w2, List.of(new VarArg(p)));
    Bind goB = new Bind(tb(go, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(p, INT)),
        new CaseE(under, lb(lid("hcb", 4), INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(), under))),
        INT, false));
    Bind hB = new Bind(new Binder(h, INT, true),
        new Closure("reentrant", "once", List.of(), List.of(lb(x, INT)),
            new App(h, List.of(new VarArg(x))), INT, false));
    Bind fB = new Bind(new Binder(f, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(g, List.of(new VarArg(x))), INT, false));
    Bind gB = new Bind(new Binder(g, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(f, List.of(new VarArg(x))), INT, false));
    Ident hh = topId("tlo", "TloNegS2", "hh");
    Bind hhB = new Bind(new Binder(hh, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(h, List.of(new VarArg(x))), INT, false));
    Doc restDoc = new Doc("tlo", "TloNegS2", List.of(),
        List.of(new BindGroup(false, List.of(w2B, goB, hB, fB, gB, hhB))), Map.of(), Map.of(),
        Map.of(k2.key(), new External(k2, 2, "function", "other", INT, false)),
        new Interface("kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk", Map.of()));
    JstgVerify.verify(restDoc);
    OptCtx ctxR = new OptCtx(true, 4);
    Doc postR = JstgOpt.run(restDoc, SaturatedTailCallPass.NAME, ctxR);
    check("tlo: negative arity/recursion/cycle/local-terminus never rewrite", postR == restDoc
        && ctxR.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
        "off-arity and cyclic shapes must fail closed");

    // Shadowed wrapper key: the shadowed site keeps its call.
    Ident w = topId("tlo", "TloNegS3", "w");
    Ident kk = extId("imp", "TloLib", "k");
    Ident tp = topId("tlo", "TloNegS3", "top");
    Ident xa = lid("sxa", 1);
    Ident pa = lid("spa", 2);
    Bind wB = new Bind(new Binder(w, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(xa, INT, false)),
            new App(kk, List.of(new VarArg(xa))), INT, false));
    Expr shadowed = new App(w, List.of(new VarArg(pa)));
    Expr shBody = new CaseE(new App(w, List.of(new VarArg(pa))),
        new Binder(w, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(), shadowed)));
    Doc shadowDoc = new Doc("tlo", "TloNegS3", List.of(),
        List.of(new BindGroup(false, List.of(wB,
            new Bind(new Binder(tp, INT, true), new Closure("reentrant", "none", List.of(),
                List.of(new Binder(pa, INT, false)), shBody, INT, false))))),
        Map.of(), Map.of(),
        Map.of(kk.key(), new External(kk, 1, "function", "other", INT, false)),
        new Interface("llllllllllllllllllllllllllllllll", Map.of()));
    JstgVerify.verify(shadowDoc);
    OptCtx ctxS = new OptCtx(true, 4);
    Doc postS = JstgOpt.run(shadowDoc, SaturatedTailCallPass.NAME, ctxS);
    check("tlo: negative shadowed wrapper site keeps the call",
        countFunTargets(postS, w.key()) == 1 && countFunTargets(shadowDoc, w.key()) == 2,
        "shadowed site must not retarget while the outer site does");

    // Shadowed terminus key: the site under the shadow keeps its call.
    Ident w4 = topId("tlo", "TloNegS4", "w4");
    Ident k4 = extId("imp", "TloLib", "k4");
    Ident tp4 = topId("tlo", "TloNegS4", "top");
    Ident x4 = lid("txa", 1);
    Ident p4 = lid("tpa", 2);
    Ident v4 = lid("tv4", 3);
    Bind w4B = new Bind(new Binder(w4, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x4, INT, false)),
            new App(k4, List.of(new VarArg(x4))), INT, false));
    Expr innerSite = new App(w4, List.of(new VarArg(v4)));
    Expr nest = new LetE(false, false,
        List.of(new Bind(new Binder(k4, INT, false),
            new Closure("updatable", "none", List.of(p4), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(p4), new LitArg(num("1"))), INT, null),
                INT, false))),
        innerSite);
    Expr outerBody = new CaseE(new App(w4, List.of(new VarArg(p4))), lb(v4, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), nest)));
    Doc termDoc = new Doc("tlo", "TloNegS4", List.of(),
        List.of(new BindGroup(false, List.of(w4B,
            new Bind(new Binder(tp4, INT, true), new Closure("reentrant", "none", List.of(),
                List.of(new Binder(p4, INT, false)), outerBody, INT, false))))),
        Map.of(), Map.of(),
        Map.of(k4.key(), new External(k4, 1, "function", "other", INT, false)),
        new Interface("mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm", Map.of()));
    JstgVerify.verify(termDoc);
    OptCtx ctx4 = new OptCtx(true, 4);
    Doc post4 = JstgOpt.run(termDoc, SaturatedTailCallPass.NAME, ctx4);
    check("tlo: negative shadowed terminus site keeps the call",
        countFunTargets(post4, w4.key()) == 1 && countFunTargets(post4, k4.key()) == 2,
        "terminus-shadowed site must not retarget while the outer site does");
  }

  /** Negative ({@code -}): oversized, capturing, and ticked nests never float. */
  private static void negativeTailLoopStays() {
    // Oversized outer dispatch (five arms) keeps its shape.
    Ident big = topId("tlo", "TloNegL", "big");
    Ident s = lid("ls", 1);
    Ident v = lid("lv", 2);
    Ident t = lid("lt", 3);
    Ident r = lid("lr", 4);
    Expr inner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("1"))), INT, null))));
    List<Alt> five = new ArrayList<>();
    for (int i = 1; i <= 4; i++) {
      five.add(new Alt("lit", null, num(String.valueOf(i)), List.of(),
          new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("1"))), INT, null)));
    }
    five.add(new Alt("default", null, null, List.of(),
        new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(num("2"))), INT, null)));
    Expr bigBody = new CaseE(inner, lb(r, INT), primAlt(), List.copyOf(five));
    Doc bigDoc = new Doc("tlo", "TloNegL", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(big, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), bigBody,
                INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("nnnnnnnnnnnnnnnnnnnnnnnnnnnnnnnn", Map.of()));
    JstgVerify.verify(bigDoc);
    OptCtx ctxB = new OptCtx(true, 4);
    Doc postB = JstgOpt.run(bigDoc, TailLoopPass.NAME, ctxB);
    check("tlo: negative oversized nest never floats", postB == bigDoc
        && ctxB.statsFor(TailLoopPass.NAME).rewrittenSites() == 0L,
        "five-arm outer dispatch must fail closed");

    // Capture hazard: the outer alternative reads the shadowed key, so the
    // float would rebind it under the inner binders.
    Ident cap = topId("tlo", "TloNegL2", "cap");
    Ident ls = lid("qs", 1);
    Ident shared = lid("shared", 9);
    Ident lr = lid("qr", 4);
    Ident qc1 = conIdent("tlo", "TloNegL2", "Q1");
    Ident qc2 = conIdent("tlo", "TloNegL2", "Q2");
    Expr capInner = new CaseE(new App(ls, List.of()), lb(lid("qw", 5), List.of(Rep.LIFTED)),
        algAlt(),
        List.of(new Alt("data", qc1, null, List.of(lb(shared, List.of(Rep.LIFTED))),
                new App(shared, List.of())),
            new Alt("data", qc2, null, List.of(lb(shared, List.of(Rep.LIFTED))),
                new App(shared, List.of()))));
    Expr capBody = new CaseE(capInner, lb(lr, List.of(Rep.LIFTED)), algAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(shared, List.of()))));
    Doc capDoc = new Doc("tlo", "TloNegL2", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(
            new Binder(cap, List.of(Rep.LIFTED), true),
            new Closure("reentrant", "none", List.of(),
                List.of(lb(ls, List.of(Rep.LIFTED)), lb(shared, List.of(Rep.LIFTED))), capBody,
                List.of(Rep.LIFTED), false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("oooooooooooooooooooooooooooooooo", Map.of()));
    JstgVerify.verify(capDoc);
    OptCtx ctxC = new OptCtx(true, 4);
    Doc postC = JstgOpt.run(capDoc, TailLoopPass.NAME, ctxC);
    check("tlo: negative capturing nest never floats", postC == capDoc
        && ctxC.statsFor(TailLoopPass.NAME).rewrittenSites() == 0L,
        "capture hazard must fail closed");

    // Tick between the cases: the shape is not a direct nest.
    Ident tk = topId("tlo", "TloNegL3", "tk");
    Ident ts = lid("zs", 1);
    Ident tv = lid("zv", 2);
    Ident tt = lid("zt", 3);
    Ident tr = lid("zr", 4);
    Expr tkInner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(ts), new LitArg(num("0"))), INT, null),
        lb(tt, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(tv), new LitArg(num("0"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(tv), new LitArg(num("1"))), INT, null))));
    Expr tkBody = new CaseE(new TickE("tick", tkInner), lb(tr, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(tr), new LitArg(num("3"))), INT, null))));
    Doc tkDoc = new Doc("tlo", "TloNegL3", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(tk, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(ts, INT), lb(tv, INT)), tkBody,
                INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("pppppppppppppppppppppppppppppppp", Map.of()));
    JstgVerify.verify(tkDoc);
    OptCtx ctxK = new OptCtx(true, 4);
    Doc postK = JstgOpt.run(tkDoc, TailLoopPass.NAME, ctxK);
    check("tlo: negative ticked nest never floats", postK == tkDoc
        && ctxK.statsFor(TailLoopPass.NAME).rewrittenSites() == 0L,
        "tick-crossing nest must fail closed");
  }

  /** Negative ({@code -}): guarded group shapes keep their nests. */
  private static void negativeNormalizeStays() {
    // Recursive group never merges.
    Ident rec = topId("tlo", "TloNegN", "rec");
    Ident a = lid("wa", 1);
    Ident xx = lid("wx", 2);
    Ident yy = lid("wy", 3);
    Bind self = new Bind(lb(xx, INT), new Closure("updatable", "none", List.of(xx), List.of(),
        new App(xx, List.of()), INT, false));
    Bind inner = new Bind(lb(yy, INT), new Closure("updatable", "none", List.of(a), List.of(),
        new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(num("2"))), INT, null), INT,
        false));
    Expr recBody = new LetE(true, true, List.of(self),
        new LetE(false, false, List.of(inner),
            new CaseE(new App(xx, List.of()), lb(lid("wcb", 4), INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new OpE(primop("+#"),
                        List.of(new VarArg(yy), new LitArg(num("0"))), INT, null))))));
    Doc recDoc = new Doc("tlo", "TloNegN", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(rec, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)), recBody, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("qqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq", Map.of()));
    JstgVerify.verify(recDoc);
    OptCtx ctxR = new OptCtx(true, 4);
    Doc postR = JstgOpt.run(recDoc, LoopBodyNormalizePass.NAME, ctxR);
    check("tlo: negative recursive nest never merges", postR == recDoc
        && ctxR.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "recursive group must fail closed");

    // Join-point group never merges.
    Ident jp = topId("tlo", "TloNegN2", "jp");
    Ident ja = lid("ja", 1);
    Ident jx = lid("jx", 2);
    Ident jy = lid("jy", 3);
    Expr jpBody = new LetE(true, false, List.of(new Bind(lb(jx, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(ja, INT)),
                new OpE(primop("+#"), List.of(new VarArg(ja), new LitArg(num("1"))), INT, null),
                INT, false))),
        new LetE(false, false, List.of(new Bind(lb(jy, INT),
            new Closure("updatable", "none", List.of(ja), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(ja), new LitArg(num("2"))), INT, null),
                INT, false))),
            new App(jx, List.of(new VarArg(jy)))));
    Doc jpDoc = new Doc("tlo", "TloNegN2", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(jp, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(ja, INT)), jpBody, INT,
                false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("rrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrr", Map.of()));
    JstgVerify.verify(jpDoc);
    OptCtx ctxJ = new OptCtx(true, 4);
    Doc postJ = JstgOpt.run(jpDoc, LoopBodyNormalizePass.NAME, ctxJ);
    check("tlo: negative join-point nest never merges", postJ == jpDoc
        && ctxJ.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "no-escape group must fail closed");

    // Colliding keys and scope-dependent inner sides never merge.
    Ident kc = topId("tlo", "TloNegN3", "kc");
    Ident kd = topId("tlo", "TloNegN3", "kd");
    Ident ka = lid("ua", 1);
    Ident kx = lid("ux", 2);
    Ident ky = lid("uy", 3);
    Expr kcBody = new LetE(false, false, List.of(new Bind(lb(kx, INT),
            new Closure("updatable", "none", List.of(ka), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(ka), new LitArg(num("1"))), INT, null),
                INT, false))),
        new LetE(false, false, List.of(new Bind(lb(kx, INT),
            new Closure("updatable", "none", List.of(ka), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(ka), new LitArg(num("2"))), INT, null),
                INT, false))),
            new OpE(primop("+#"), List.of(new VarArg(kx), new LitArg(num("0"))), INT, null)));
    Expr kdBody = new LetE(false, false, List.of(new Bind(lb(kx, INT),
            new Closure("updatable", "none", List.of(ka), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(ka), new LitArg(num("1"))), INT, null),
                INT, false))),
        new LetE(false, false, List.of(new Bind(lb(ky, INT),
            new Closure("updatable", "none", List.of(kx), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(kx), new LitArg(num("1"))), INT, null),
                INT, false))),
            new OpE(primop("+#"), List.of(new VarArg(ky), new LitArg(num("0"))), INT, null)));
    Doc keyDoc = new Doc("tlo", "TloNegN3", List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(kc, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(ka, INT)), kcBody, INT, false)),
            new Bind(tb(kd, INT), new Closure("reentrant", "none", List.of(),
                List.of(lb(ka, INT)), kdBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("ssssssssssssssssssssssssssssssss", Map.of()));
    JstgVerify.verify(keyDoc);
    OptCtx ctxK = new OptCtx(true, 4);
    Doc postK = JstgOpt.run(keyDoc, LoopBodyNormalizePass.NAME, ctxK);
    check("tlo: negative colliding and scope-dependent nests never merge", postK == keyDoc
        && ctxK.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "key collision and scope dependence must fail closed");

    // Case-of-let whose alternative reads the moved binding never floats.
    Ident cl = topId("tlo", "TloNegN4", "cl");
    Ident ca = lid("va", 1);
    Ident cs = lid("vs", 2);
    Ident shared = lid("vshared", 9);
    Ident cr = lid("vr", 4);
    Expr clScrut = new LetE(false, false, List.of(new Bind(lb(shared, INT),
            new Closure("updatable", "none", List.of(ca, cs), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(ca), new VarArg(cs)), INT, null), INT,
                false))),
        new OpE(primop("+#"), List.of(new VarArg(shared), new LitArg(num("0"))), INT, null));
    Expr clBody = new CaseE(clScrut, lb(cr, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(shared), new VarArg(cr)), INT, null))));
    Doc clDoc = new Doc("tlo", "TloNegN4", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(cl, INT),
            new Closure("reentrant", "none", List.of(),
                List.of(lb(ca, INT), lb(cs, INT), lb(shared, INT)), clBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("tttttttttttttttttttttttttttttttt", Map.of()));
    JstgVerify.verify(clDoc);
    OptCtx ctxC = new OptCtx(true, 4);
    Doc postC = JstgOpt.run(clDoc, LoopBodyNormalizePass.NAME, ctxC);
    check("tlo: negative alt-reading case-of-let never floats", postC == clDoc
        && ctxC.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "alternative reading the moved binding must fail closed");
  }

  /**
   * Negative ({@code -}): settle refusals keep their shape. A nine-copy
   * tower never floats; a stuck literal dispatch keeps its moved case;
   * a tower with no literal arms never settles.
   */
  private static void negativeSettleStays() {
    // Nine copies (9 inner, 1 outer) exceed the budget: identity.
    Ident big = topId("tlo", "TloNegS", "big");
    Ident s = lid("ks", 1);
    Ident v = lid("kv", 2);
    Ident t = lid("kt", 3);
    Ident r = lid("kr", 4);
    List<Alt> arms = new ArrayList<>();
    for (int i = 0; i < 8; i++) {
      arms.add(new Alt("lit", null, num(String.valueOf(i)), List.of(), new LitE(num("9"))));
    }
    arms.add(new Alt("default", null, null, List.of(), new LitE(num("9"))));
    Expr bigInner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new LitArg(num("0"))), INT, null),
        lb(t, INT), primAlt(), List.copyOf(arms));
    Expr bigBody = new CaseE(bigInner, lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(num("0"))), INT, null))));
    Doc bigDoc = new Doc("tlo", "TloNegS", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(big, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(s, INT), lb(v, INT)), bigBody,
                INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx", Map.of()));
    JstgVerify.verify(bigDoc);
    OptCtx ctxB = new OptCtx(true, 4);
    Doc postB = JstgOpt.run(bigDoc, TailLoopPass.NAME, ctxB);
    check("tlo: negative nine-copy tower never floats", postB == bigDoc
        && ctxB.statsFor(TailLoopPass.NAME).rewrittenSites() == 0L,
        "nine copies exceed the budget and must fail closed");

    // Stuck literal: the outer has no matching arm and no default, so the
    // float still fires but the moved case stays.
    Ident stuck = topId("tlo", "TloNegS2", "stuck");
    Ident ss = lid("js", 1);
    Ident vv = lid("jv", 2);
    Ident tt = lid("jt", 3);
    Ident rr = lid("jr", 4);
    Expr stuckInner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(ss), new LitArg(num("0"))), INT, null),
        lb(tt, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(), new LitE(num("1"))),
            new Alt("default", null, null, List.of(), new LitE(num("2")))));
    Expr stuckBody = new CaseE(stuckInner, lb(rr, INT), primAlt(),
        List.of(new Alt("lit", null, num("99"), List.of(),
            new OpE(primop("+#"), List.of(new VarArg(vv), new LitArg(num("0"))), INT, null))));
    Doc stuckDoc = new Doc("tlo", "TloNegS2", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(stuck, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(ss, INT), lb(vv, INT)),
                stuckBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy", Map.of()));
    JstgVerify.verify(stuckDoc);
    OptCtx ctxS = new OptCtx(true, 4);
    Doc postS = JstgOpt.run(stuckDoc, TailLoopPass.NAME, ctxS);
    long stuckFloat = ctxS.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_OF_CASE, 0L);
    long stuckSettle = ctxS.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("rewrote/" + TailLoopPass.CASE_LIT_SETTLE, 0L);
    check("tlo: negative stuck literal keeps the moved case",
        stuckFloat == 1L && stuckSettle == 0L && settledArmCases(postS, "stuck") == 2,
        "float=" + stuckFloat + " settle=" + stuckSettle);

    // No literal arms: the float fires but nothing settles.
    Ident plain = topId("tlo", "TloNegS3", "plain");
    Ident ps = lid("qs2", 1);
    Ident pv = lid("qv2", 2);
    Ident pt = lid("qt2", 3);
    Ident pr = lid("qr2", 4);
    Expr plainInner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(ps), new LitArg(num("0"))), INT, null),
        lb(pt, INT), primAlt(),
        List.of(new Alt("lit", null, num("0"), List.of(),
                new OpE(primop("+#"), List.of(new VarArg(pv), new LitArg(num("1"))), INT, null)),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(pv), new LitArg(num("2"))), INT, null))));
    Expr plainBody = new CaseE(plainInner, lb(pr, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(pr), new LitArg(num("0"))), INT, null))));
    Doc plainDoc = new Doc("tlo", "TloNegS3", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(plain, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(ps, INT), lb(pv, INT)),
                plainBody, INT, false))))),
        Map.of(), Map.of(), Map.of(),
        new Interface("zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz", Map.of()));
    JstgVerify.verify(plainDoc);
    OptCtx ctxP = new OptCtx(true, 4);
    Doc postP = JstgOpt.run(plainDoc, TailLoopPass.NAME, ctxP);
    long plainMatched = ctxP.statsFor(TailLoopPass.NAME).counters()
        .getOrDefault("matched/" + TailLoopPass.CASE_LIT_SETTLE, 0L);
    check("tlo: negative non-literal tower never settles", plainMatched == 0L,
        "settle must only match manifest-literal arms");
    JstgVerify.verify(postP);
  }

  /**
   * Negative ({@code -}): formal callees never register. The
   * {@code unIO} pair and the applied-formal {@code ap} keep every
   * binding and site with zero rewrites.
   */
  private static void negativeFormalTargetStays() {
    Ident unIO = topId("tlo", "TloNegF", "unIO");
    Ident unIO1 = topId("tlo", "TloNegF", "unIO1");
    Ident ap = topId("tlo", "TloNegF", "ap");
    Ident run = topId("tlo", "TloNegF", "run");
    Ident run2 = topId("tlo", "TloNegF", "run2");
    Ident eta = lid("ne", 1);
    Ident ds = lid("nds", 2);
    Ident f = lid("nf", 3);
    Ident y = lid("ny", 4);
    Ident x = lid("nx", 5);
    Ident u = lid("nu", 6);
    Bind unIO1B = new Bind(tb(unIO1, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(ds, INT)), new App(ds, List.of()), INT, false));
    Bind unIOB = new Bind(tb(unIO, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(eta, INT)), new App(unIO1, List.of(new VarArg(eta))), INT, false));
    Bind apB = new Bind(tb(ap, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(f, INT), lb(y, INT)), new App(f, List.of(new VarArg(y))), INT, false));
    Bind runB = new Bind(tb(run, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT)), new App(unIO, List.of(new VarArg(x))), INT, false));
    Bind run2B = new Bind(tb(run2, INT), new Closure("reentrant", "none", List.of(),
        List.of(lb(u, INT)), new App(ap, List.of(new VarArg(u), new VarArg(u))), INT,
            false));
    Doc pre = new Doc("tlo", "TloNegF", List.of(),
        List.of(new BindGroup(false, List.of(unIO1B, unIOB, apB, runB, run2B))),
        Map.of(), Map.of(), Map.of(),
        new Interface("d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2d2", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, SaturatedTailCallPass.NAME, ctx);
    JstgVerify.verify(post);
    check("tlo: negative formal callees never register", post == pre
        && ctx.statsFor(SaturatedTailCallPass.NAME).rewrittenSites() == 0L,
        "no formal-target wrapper may retarget");
  }

  /**
   * Negative ({@code -}): a stale free on a function nest keeps its
   * shape. The inner function claims the outer binder in its capture
   * list but never reads it; the merge refuses and the document still
   * verifies.
   */
  private static void negativeStaleFreeStays() {
    Ident f = topId("tlo", "TloNegSt", "f");
    Ident g = topId("imp", "Lib", "g");
    Ident h = topId("imp", "Lib", "h");
    Ident x = lid("wa", 50);
    Ident a = lid("wb", 51);
    Ident fn = lid("wc", 52);
    Ident y = lid("wd", 53);
    Expr body = new LetE(false, false, List.of(new Bind(lb(a, INT),
            new Closure("updatable", "none", List.of(x), List.of(),
                new App(g, List.of(new VarArg(x))), INT, false))),
        new LetE(false, false, List.of(new Bind(lb(fn, INT),
            // Stale by construction: free names the outer binder, but
            // the function body only reads its formal.
            new Closure("reentrant", "none", List.of(a), List.of(lb(y, INT)),
                new App(h, List.of(new VarArg(y))), INT, false))),
            new App(fn, List.of(new VarArg(x)))));
    Doc pre = new Doc("tlo", "TloNegSt", List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f, INT),
            new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)), body, INT, false))))),
        Map.of(), Map.of(), Map.of(g.key(), new External(g, 1, "function", "other", INT, false),
            h.key(), new External(h, 1, "function", "other", INT, false)),
        new Interface("e5e5e5e5e5e5e5e5e5e5e5e5e5e5e5e5", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, LoopBodyNormalizePass.NAME, ctx);
    JstgVerify.verify(post);
    check("tlo: negative stale free on functions keeps its nest", post == pre
        && ctx.statsFor(LoopBodyNormalizePass.NAME).rewrittenSites() == 0L,
        "a stale function free must fail the merge closed");
  }

  /** Negative ({@code -}): {@code "none"} runs zero passes identically. */
  private static void negativeNoneIsIdentity() {
    Ident k2 = extId("imp", "TloLib", "k2");
    Doc pre = buildSwapCaller(k2);
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("tlo: none spec is the identical document", same == pre,
        "none spec must run zero passes");
  }

  /** Every new pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("tlo: forname resolves fold-case",
        JstgOpt.forName("fold-case") instanceof FoldCasePass,
        "forName(fold-case) must resolve to FoldCasePass");
    check("tlo: forname resolves loop-body-normalize",
        JstgOpt.forName("loop-body-normalize") instanceof LoopBodyNormalizePass,
        "forName(loop-body-normalize) must resolve to LoopBodyNormalizePass");
    check("tlo: forname resolves tail-loop",
        JstgOpt.forName("tail-loop") instanceof TailLoopPass,
        "forName(tail-loop) must resolve to TailLoopPass");
    check("tlo: forname resolves saturated-tail-call",
        JstgOpt.forName("saturated-tail-call") instanceof SaturatedTailCallPass,
        "forName(saturated-tail-call) must resolve to SaturatedTailCallPass");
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
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c) {
            return c.alts().size();
          }
        }
      }
    }
    return -1;
  }

  /**
   * Count the stored capture-list entries naming {@code bindName} in
   * the named top binding's subtree (-1 when the shape is absent).
   */
  private static int storedFree(Doc doc, String topName, String bindName) {
    String want = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          String found = findBindKey(b, bindName);
          if (found != null) {
            want = found;
          }
        }
      }
    }
    if (want == null) {
      return -1;
    }
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (topName.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() != null) {
            n += countStoredFree(cl.body(), want);
          }
        }
      }
    }
    return n;
  }

  private static String findBindKey(Bind b, String bindName) {
    if (bindName.equals(b.binder().id().name())) {
      return b.binder().id().key();
    }
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      return findBindKeyIn(cl.body(), bindName);
    }
    return null;
  }

  private static String findBindKeyIn(Expr e, String bindName) {
    if (e instanceof CaseE c) {
      String found = findBindKeyIn(c.scrut(), bindName);
      if (found != null) {
        return found;
      }
      for (Alt a : c.alts()) {
        found = findBindKeyIn(a.rhs(), bindName);
        if (found != null) {
          return found;
        }
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        String found = findBindKey(b, bindName);
        if (found != null) {
          return found;
        }
      }
      return findBindKeyIn(l.body(), bindName);
    } else if (e instanceof TickE t) {
      return findBindKeyIn(t.body(), bindName);
    }
    return null;
  }

  private static int countStoredFree(Expr e, String want) {
    int n = 0;
    if (e instanceof CaseE c) {
      n += countStoredFree(c.scrut(), want);
      for (Alt a : c.alts()) {
        n += countStoredFree(a.rhs(), want);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl) {
          for (var id : cl.free()) {
            if (id != null && want.equals(id.key())) {
              n++;
            }
          }
          if (cl.body() != null) {
            n += countStoredFree(cl.body(), want);
          }
        }
      }
      n += countStoredFree(l.body(), want);
    } else if (e instanceof TickE t) {
      n += countStoredFree(t.body(), want);
    }
    return n;
  }

  private static boolean floatedShape(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c) {
            return !(c.scrut() instanceof CaseE);
          }
        }
      }
    }
    return false;
  }

  /**
   * Count the nested {@code case} expressions surviving in the arms of
   * the named binding's outermost case (-1 when the shape is absent).
   */
  private static int settledArmCases(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof CaseE c) {
            int n = 0;
            for (Alt a : c.alts()) {
              n += countCases(a.rhs());
            }
            return n;
          }
        }
      }
    }
    return -1;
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

  private static int letGroupSize(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof LetE l) {
            return l.binds().size();
          }
        }
      }
    }
    return -1;
  }

  /**
   * True when the named binding's body is the V6.5-compliant floated
   * nest: a single-bind let holding a second single-bind let.
   */
  private static boolean nestedSingleLets(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (name.equals(b.binder().id().name()) && b.rhs() instanceof Closure cl
              && cl.body() instanceof LetE outer && outer.binds().size() == 1
              && outer.body() instanceof LetE inner && inner.binds().size() == 1) {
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
            throw new IllegalStateException("refused " + b.binder().id() + ": " + v.refusal());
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
}
