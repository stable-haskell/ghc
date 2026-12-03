// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for general staged-PAP forward splice (Note
// [Pap-forward splice] in PapForwardSplicePass): a let-staged partial
// application whose only use forwards extra arguments splices the staged
// arguments into the forwarding call, for any callee including external
// imports whose arity the document does not prove.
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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PapForwardSplicePass;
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
 * {@code PapForwardSplicePass} check: staged-PAP forward splice.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a staged external import applied through a nested
 *       wrapper (the staged-predicate shape: the staging lives in an
 *       enclosing loop while its single forwarding use lives inside the
 *       wrapper passed to the consumer) splices exactly
 *       once, the staging binding disappears, the wrapper capture list is
 *       repaired exactly, the output verifies, and {@link
 *       StagedPapCompletePass} alone leaves the same document unchanged
 *       (external callee plus nested-closure use: both vetoes hold); a
 *       two-level worker nest (middle closure capturing the staging over
 *       the inner forwarding use) splices with both capture lists repaired
 *       exactly and identical execution.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline carries
 *       the splice end to end with byte-identical execution ({@code entry
 *       10 20 5 = 35}); a local ternary staging splices through its nested
 *       wrapper with exact capture repair and identical execution; the
 *       production {@code "current"} cost-centre spelling splices exactly
 *       once with the staging dropped.</li>
 *   <li>Negative ({@code -}): multi-use fans, value uses, bare enters,
 *       self-staging cycles, callee self-reference, shadowed staged keys,
 *       tick crossings, recursive and no-escape groups, jumped-to
 *       stagings, top-level staging members, dead-end local callees,
 *       known-arity mismatches, non-application right-hand sides,
 *       constructor callees, and {@code "none"} ({@code -O0}) never rewrite
 *       (fail closed).</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, benchmark, module, symbol, literal,
 * or constant is recognized anywhere in these expectations.
 * See Note [Pap-forward splice] in {@link PapForwardSplicePass}.
 */
public final class PapForwardSpliceCheck {
  private PapForwardSpliceCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionExternalChainSplices();
    regressionTwoLevelRepairSplices();
    positiveCurrentCcsSplices();
    positiveDefaultWiredEndToEnd();
    positiveLocalNestedExec();
    negativeMultiUseFanKept();
    negativeValueUseKept();
    negativeBareEnterKept();
    negativeSelfPapCycleKept();
    negativeCalleeSelfKept();
    negativeShadowedPargKept();
    negativeShadowedCalleeKept();
    negativeTickCrossingKept();
    negativeRecGroupKept();
    negativeNoEscapeKept();
    negativeJumpedToKept();
    negativeTopLevelStagingKept();
    negativeDeadEndLocalKept();
    negativeKnownArityMismatchKept();
    negativeMalformedConRhsKept();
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
    System.out.println("pap-forward-splice-cases ok");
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

  // ------------------------------------------------------------ documents

  /**
   * Staged external import through a nested predicate wrapper:
   * {@code entry d b v = let p = extAdd d in let pred = \x -> p x b in
   * pred v}. The single forwarding use lives inside the nested wrapper,
   * and the callee arity is proved by no same-document binding.
   */
  private static Doc buildExternalChainDoc(Ident extAdd) {
    return buildExternalChainDoc(extAdd, "none");
  }

  /**
   * External-chain fixture with a caller-chosen staging cost centre: the
   * frontend emits {@code "current"} on every closure of real documents,
   * so the {@code "current"} spelling pins the production shape.
   */
  private static Doc buildExternalChainDoc(Ident extAdd, String stagingCcs) {
    String unit = "main";
    String mod = "PapFwdExt";
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", stagingCcs, List.of(p, b), List.of(lb(x, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(b))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", stagingCcs, List.of(d), List.of(),
                new App(extAdd, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(entryBind))),
        Map.of(), Map.of(),
        Map.of(extAdd.key(), new ghcjvm.compiler.Jstg.External(extAdd, 3, "function", "other",
            INT, false)),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  /**
   * Staged local ternary callee through a nested wrapper:
   * {@code add3 x y z = (x +# y) +# z};
   * {@code entry d b v = let p = add3 d in let pred = \x -> p x b in
   * pred v}. {@code entry 10 20 5 = 35}.
   */
  private static Doc buildLocalNestedDoc(Ident add3) {
    String unit = "main";
    String mod = "PapFwdLocal";
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(b))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /** Count {@code App} nodes whose callee key equals {@code key}. */
  private static int countFunTargets(Doc doc, String key) {
    int[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n[0] += countIn(cl.body(), key);
          }
        }
      }
    }
    return n[0];
  }

  private static int countIn(Expr e, String key) {
    if (e == null) {
      return 0;
    }
    if (e instanceof App a) {
      return a.fun().key().equals(key) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = countIn(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countIn(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countIn(cl.body(), key);
        }
      }
      return n + countIn(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countIn(t.body(), key);
    }
    return 0;
  }

  /** Free-variable keys of the {@code pred} wrapper closure. */
  private static List<String> wrapperFreeKeys(Doc doc, String wrapper, int ord) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          List<String> found = freeIn(b.rhs(), wrapper, ord);
          if (found != null) {
            return found;
          }
        }
      }
    }
    return List.of();
  }

  private static List<String> freeIn(Rhs rhs, String wrapper, int ord) {
    if (rhs instanceof Closure cl && cl.body() != null) {
      return freeInExpr(cl.body(), wrapper, ord);
    }
    return null;
  }

  private static List<String> freeInExpr(Expr e, String wrapper, int ord) {
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.binder().id().name().equals(wrapper) && b.binder().id().ord() == ord
            && b.rhs() instanceof Closure inner) {
          List<String> keys = new ArrayList<>();
          for (Ident f : inner.free()) {
            keys.add(f.key());
          }
          return keys;
        }
        List<String> found = freeIn(b.rhs(), wrapper, ord);
        if (found != null) {
          return found;
        }
      }
      return freeInExpr(l.body(), wrapper, ord);
    }
    if (e instanceof CaseE c) {
      List<String> found = freeInExpr(c.scrut(), wrapper, ord);
      if (found != null) {
        return found;
      }
      for (Alt a : c.alts()) {
        found = freeInExpr(a.rhs(), wrapper, ord);
        if (found != null) {
          return found;
        }
      }
      return null;
    }
    if (e instanceof TickE t) {
      return freeInExpr(t.body(), wrapper, ord);
    }
    return null;
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: a staged external import applied through a nested wrapper
   * splices exactly once. The staging binding disappears, the wrapper
   * capture list is repaired exactly (staging key out, staged-argument key
   * in, external callee uncaptured), and the output verifies.
   */
  private static void regressionExternalChainSplices() {
    Ident extAdd = extId("ext", "ExtLib", "extAdd");
    Doc pre = buildExternalChainDoc(extAdd);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("matched/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    check("pfs: regression registers the staging", matched == 1L, "matched=" + matched);
    check("pfs: regression splices exactly once", rewrote == 1L, "rewrote=" + rewrote);
    check("pfs: regression drops the staging binding",
        countFunTargets(post, lid("p", 10).key()) == 0,
        "staging target still referenced");
    check("pfs: regression routes the fused call to the import",
        countFunTargets(post, extAdd.key()) == 1,
        "fused import call missing");
    List<String> free = wrapperFreeKeys(post, "pred", 11);
    check("pfs: regression repairs the wrapper capture list",
        free.size() == 2 && free.contains(lid("d", 1).key())
            && free.contains(lid("b", 2).key()),
        "free=" + free);
    // The complement pass provably cannot fire here (external callee whose
    // arity no same-document binding proves, forwarding use inside a nested
    // closure body): the hole this pass fills.
    OptCtx staged = new OptCtx(true, 4);
    JstgOpt.run(pre, StagedPapCompletePass.NAME, staged);
    long stagedRewrote = staged.statsFor(StagedPapCompletePass.NAME).counters()
        .getOrDefault("rewrote/" + StagedPapCompletePass.PAP_COMPLETE, 0L);
    check("pfs: staged-pap-complete alone leaves the chain", stagedRewrote == 0L,
        "stagedRewrote=" + stagedRewrote);
  }

  /**
   * Positive ({@code +}): the production cost-centre spelling splices.
   * The frontend emits {@code "current"} on every closure of real
   * documents ({@code "none"}/{@code "dont-care"} occur only in
   * synthesized fixtures), so this leg pins the shape the pass must fire
   * on in production: same external chain, {@code "current"} staging.
   */
  private static void positiveCurrentCcsSplices() {
    Ident extAdd = extId("ext", "ExtLib", "extAdd");
    Doc pre = buildExternalChainDoc(extAdd, "current");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("matched/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    check("pfs: current cost centre registers", matched == 1L, "matched=" + matched);
    check("pfs: current cost centre splices", rewrote == 1L, "rewrote=" + rewrote);
    check("pfs: current cost centre drops the staging",
        countFunTargets(post, lid("p", 10).key()) == 0,
        "staging target still referenced");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries the
   * splice end to end with byte-identical execution
   * ({@code entry 10 20 5 = 35}).
   */
  private static void positiveDefaultWiredEndToEnd() {
    Ident add3 = topId("main", "PapFwdLocal", "add3");
    Doc pre = buildLocalNestedDoc(add3);
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("pfs: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("pfs: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("pfs: default pipeline splices the staging",
        countFunTargets(post, lid("p", 10).key()) == 0
            && countFunTargets(post, add3.key()) == 1,
        "default output still stages the partial application");
    try {
      Compiled preC = compileDoc(pre, "main", "PapFwdLocal");
      Compiled postC = compileDoc(post, "main", "PapFwdLocal");
      checkLoader(preC, "pfs-pre");
      checkLoader(postC, "pfs-post");
      long preVal = runEntry3(preC, "PapFwdLocal", "entry", 10L, 20L, 5L);
      long postVal = runEntry3(postC, "PapFwdLocal", "entry", 10L, 20L, 5L);
      check("pfs: pre-pipeline executes", preVal == 35L, "got " + preVal);
      check("pfs: post-pipeline executes", postVal == 35L, "got " + postVal);
      check("pfs: pre/post agree", preVal == postVal, "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("pfs: end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Two-level worker nest: the middle closure captures the staging over an
   * inner worker holding the single forwarding use (the real
   * sum/product/maximum/minimum worker shape from base library output).
   * {@code entry d b v = let p = add3 d in let mid = \x -> (let pred =
   * \y -> p x y in pred b) in mid v}. {@code entry 10 20 5 = 35}.
   */
  private static Doc buildTwoLevelDoc(Ident add3) {
    String unit = "main";
    String mod = "PapFwdTwo";
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident mid = lid("mid", 12);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, x, b), List.of(lb(y, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(y))), INT, false));
    Expr midBody = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(b))));
    Bind midBind = new Bind(lb(mid, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)),
            midBody, INT, false));
    Expr entryBody = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        new LetE(false, false, List.of(midBind), new App(mid, List.of(new VarArg(v)))));
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), entryBody, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  /**
   * Regression: the defect caught by the real base-library leg. Repairing
   * only the innermost closure leaves the middle closure with a stale
   * staging entry (and missing the new parg key), which verification
   * rejects. Both capture lists must be repaired exactly, with identical
   * execution.
   */
  private static void regressionTwoLevelRepairSplices() {
    Ident add3 = topId("main", "PapFwdTwo", "add3");
    Doc pre = buildTwoLevelDoc(add3);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post;
    try {
      post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    } catch (Throwable e) {
      check("pfs: two-level nest splices", false, String.valueOf(e));
      return;
    }
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    check("pfs: two-level nest splices", rewrote == 1L, "rewrote=" + rewrote);
    check("pfs: two-level nest drops the staging",
        countFunTargets(post, lid("p", 10).key()) == 0,
        "staging target still referenced");
    List<String> inner = wrapperFreeKeys(post, "pred", 11);
    check("pfs: two-level inner capture repaired",
        inner.size() == 3 && inner.contains(lid("x", 4).key())
            && inner.contains(lid("b", 2).key())
            && inner.contains(lid("d", 1).key()),
        "free=" + inner);
    List<String> middle = wrapperFreeKeys(post, "mid", 12);
    check("pfs: two-level middle capture repaired",
        middle.size() == 2 && middle.contains(lid("b", 2).key())
            && middle.contains(lid("d", 1).key())
            && !middle.contains(lid("p", 10).key()),
        "free=" + middle);
    try {
      Compiled preC = compileDoc(pre, "main", "PapFwdTwo");
      Compiled postC = compileDoc(post, "main", "PapFwdTwo");
      long preVal = runEntry3(preC, "PapFwdTwo", "entry", 10L, 20L, 5L);
      long postVal = runEntry3(postC, "PapFwdTwo", "entry", 10L, 20L, 5L);
      check("pfs: two-level pre/post agree", preVal == 35L && postVal == 35L,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("pfs: two-level exec", false, String.valueOf(e));
    }
  }

  /** Positive ({@code +}): a local ternary staging splices with exact capture repair. */
  private static void positiveLocalNestedExec() {
    Ident add3 = topId("main", "PapFwdLocal", "add3");
    Doc pre = buildLocalNestedDoc(add3);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    check("pfs: local nested staging splices", rewrote == 1L, "rewrote=" + rewrote);
    List<String> free = wrapperFreeKeys(post, "pred", 11);
    check("pfs: local nested capture repaired",
        free.size() == 2 && free.contains(lid("d", 1).key())
            && free.contains(lid("b", 2).key()),
        "free=" + free);
    try {
      Compiled preC = compileDoc(pre, "main", "PapFwdLocal");
      Compiled postC = compileDoc(post, "main", "PapFwdLocal");
      long preVal = runEntry3(preC, "PapFwdLocal", "entry", 10L, 20L, 5L);
      long postVal = runEntry3(postC, "PapFwdLocal", "entry", 10L, 20L, 5L);
      check("pfs: local nested pre/post agree", preVal == 35L && postVal == 35L,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("pfs: local nested exec", false, String.valueOf(e));
    }
  }

  // ---------------------------------------------------------------- harness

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

  // --------------------------------------------------------------- negative

  /** Runs only this pass with lint and returns match/rewrite counters. */
  private static long[] runOnly(Doc pre) {
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    long matched = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("matched/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    return new long[] {matched, rewrote, post == pre ? 1L : 0L};
  }

  /**
   * Skeleton: {@code entry d b v [w] = let <fbind> in <body>} with a nested
   * {@code pred} wrapper for the forwarding shape. Group flags and the use
   * site vary per leg; see Note [Pap-forward splice].
   */
  private static Doc chainSkeleton(String mod, Ident callee, List<Arg> pargs,
      String fUpdate, boolean rec, boolean noEscape, boolean tick,
      Expr useBody, List<Ident> predFree, List<Binder> predFormals,
      Map<String, ghcjvm.compiler.Jstg.External> exts,
      List<Bind> topExtra, Map<String, ghcjvm.compiler.Jstg.Constructor> ctors,
      List<Ident> fFree) {
    String unit = "main";
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", predFree, predFormals, useBody, INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    if (tick) {
      inner = new TickE("s", inner);
    }
    Expr body = new LetE(noEscape, rec,
        List.of(new Bind(lb(p, INT),
            new Closure(fUpdate, "none", fFree == null ? List.of(d) : fFree, List.of(),
                new App(callee, pargs), INT, false))),
        inner);
    List<Binder> formals = List.of(lb(d, INT), lb(b, INT), lb(v, INT));
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(), formals, body, INT, false));
    List<Bind> top = new ArrayList<>(topExtra);
    top.add(entryBind);
    return new Doc(unit, mod, List.of(), List.of(new BindGroup(false, top)),
        ctors == null ? Map.of() : ctors, Map.of(), exts == null ? Map.of() : exts,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<Arg> vargs(Ident... ids) {
    List<Arg> out = new ArrayList<>();
    for (Ident id : ids) {
      out.add(new VarArg(id));
    }
    return out;
  }

  /** Negative ({@code -}): a two-site forwarding fan never splices. */
  private static void negativeMultiUseFanKept() {
    Ident add3 = topId("main", "PapFwdNeg1", "add3");
    // pred uses p twice: scrutinee plus arm (a non-linear fan).
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident w = lid("w", 5);
    Ident r = lid("r", 6);
    Expr use = new CaseE(new App(p, List.of(new VarArg(v))),
        lb(r, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(p, List.of(new VarArg(w))))));
    // entry needs the extra formal w.
    String unit = "main";
    String mod = "PapFwdNeg1";
    Ident entry = topId(unit, mod, "entry");
    Ident pred = lid("pred", 11);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b, v, w), List.of(lb(x, INT)), use, INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT), lb(w, INT)), body, INT, false));
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(v, INT), lb(w, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(v)), INT, null), INT, false);
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: multi-use fan never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): passing the staging as a value never splices. */
  private static void negativeValueUseKept() {
    Ident add3 = topId("main", "PapFwdNeg2", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    // add3 p b v: p occurs as a value argument, never as a callee.
    Expr use = new App(add3, List.of(new VarArg(p), new VarArg(b), new VarArg(v)));
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(d, INT), lb(v, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(d)), INT, null), INT, false);
    String unit = "main";
    String mod = "PapFwdNeg2";
    Ident entry = topId(unit, mod, "entry");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        use);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: value use never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): entering the staging bare never splices. */
  private static void negativeBareEnterKept() {
    Ident add3 = topId("main", "PapFwdNeg3", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Expr use = new CaseE(new App(p, List.of()), lb(v, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(v), new VarArg(b)), INT, null))));
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(d, INT), lb(v, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(d)), INT, null), INT, false);
    String unit = "main";
    String mod = "PapFwdNeg3";
    Ident entry = topId(unit, mod, "entry");
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        use);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: bare enter never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a self-staging cycle fails closed. */
  private static void negativeSelfPapCycleKept() {
    Ident add3 = topId("main", "PapFwdNeg4", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    // A recursive staging knot (the only well-scoped cycle shape).
    Doc pre = chainSkeleton("PapFwdNeg4", add3, vargs(p), "updatable",
        true, false, false, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(topAdd3(add3)), null, List.of(d, p));
    long[] r3 = runOnly(pre);
    check("pfs: self-staging cycle never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Ternary addition stub shared by the negative legs. */
  private static Bind topAdd3(Ident add3) {
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    return new Bind(tb(add3, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
                lb(s, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
            INT, false));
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

  /** Negative ({@code -}): a callee that is the staging itself fails closed. */
  private static void negativeCalleeSelfKept() {
    String unit = "main";
    String mod = "PapFwdNeg5";
    // The callee shares the staging key: at f's definition it resolves to
    // the enclosing formal, while the use resolves to the staging binding.
    // Splicing would silently rebind the call, so the pass fails closed.
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident pred = lid("pred", 11);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(b))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(p, d), List.of(),
                new App(p, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(topId(unit, mod, "entry"), INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(p, INT), lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: callee-self never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a shadowed staged-argument key fails closed. */
  private static void negativeShadowedPargKept() {
    Ident add3 = topId("main", "PapFwdNeg6", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    // pred rebinds d (same key as the staged argument): splicing would
    // capture the formal instead of the outer argument.
    Expr use = new App(p, List.of(new VarArg(d), new VarArg(b)));
    Doc pre = chainSkeleton("PapFwdNeg6", add3, vargs(d), "updatable",
        false, false, false, use, List.of(p, b), List.of(lb(d, INT)), null,
        List.of(topAdd3(add3)), null, null);
    long[] r3 = runOnly(pre);
    check("pfs: shadowed staged key never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a shadowed callee key fails closed. */
  private static void negativeShadowedCalleeKept() {
    String unit = "main";
    String mod = "PapFwdNeg7";
    Ident fun = lid("F", 20);
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    // F is an enclosing formal; pred rebinds the same key, so the spliced
    // callee would resolve to the formal instead of the outer binding.
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(fun, INT)),
            new App(p, List.of(new VarArg(fun), new VarArg(b))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(fun, d), List.of(),
                new App(fun, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(topId(unit, mod, "entry"), INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(fun, INT), lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("gggggggggggggggggggggggggggggggg", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: shadowed callee never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a use across a tick boundary never splices. */
  private static void negativeTickCrossingKept() {
    Ident add3 = topId("main", "PapFwdNeg8", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    Doc pre = chainSkeleton("PapFwdNeg8", add3, vargs(d), "updatable",
        false, false, true, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(topAdd3(add3)), null, null);
    long[] r3 = runOnly(pre);
    check("pfs: tick crossing never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a recursive group never splices. */
  private static void negativeRecGroupKept() {
    Ident add3 = topId("main", "PapFwdNeg9", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    Doc pre = chainSkeleton("PapFwdNeg9", add3, vargs(d), "updatable",
        true, false, false, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(topAdd3(add3)), null, null);
    long[] r3 = runOnly(pre);
    check("pfs: recursive group never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a no-escape group never splices. */
  private static void negativeNoEscapeKept() {
    Ident add3 = topId("main", "PapFwdNeg10", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    Doc pre = chainSkeleton("PapFwdNeg10", add3, vargs(d), "updatable",
        false, true, false, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(topAdd3(add3)), null, null);
    long[] r3 = runOnly(pre);
    check("pfs: no-escape group never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a jumped-to staging never splices. */
  private static void negativeJumpedToKept() {
    Ident add3 = topId("main", "PapFwdNeg11", "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    Doc pre = chainSkeleton("PapFwdNeg11", add3, vargs(d), "jumped-to",
        false, false, false, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(topAdd3(add3)), null, null);
    long[] r3 = runOnly(pre);
    check("pfs: jumped-to staging never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a top-level staging member never splices. */
  private static void negativeTopLevelStagingKept() {
    String unit = "main";
    String mod = "PapFwdNeg12";
    Ident add3 = topId(unit, mod, "add3");
    Ident p = topId(unit, mod, "p");
    Ident d = topId(unit, mod, "d");
    Ident entry = topId(unit, mod, "entry");
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    Bind pBind = new Bind(new Binder(p, INT, false),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(add3, List.of(new VarArg(d))), INT, false));
    // d is a top-level integer box so the staging is well-scoped.
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    Ident ihash = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    ctors.put(ihash.key(),
        new ghcjvm.compiler.Jstg.Constructor(ihash, null, 1, 1, INT, null));
    Bind dBind = new Bind(new Binder(d, INT, false),
        new ConRhs("none", ihash, List.of(new ghcjvm.compiler.Jstg.LitArg(intLit("10"))),
            List.of()));
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(v, INT)),
            new App(p, List.of(new VarArg(v))), INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false,
            List.of(new Bind(tb(add3, INT), add3Cl), dBind, pBind, entryBind))),
        ctors, Map.of(), Map.of(),
        new Interface("llllllllllllllllllllllllllllllll", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: top-level staging never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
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

  private static ghcjvm.compiler.Jstg.Lit intLit(String v) {
    return new ghcjvm.compiler.Jstg.Lit("number", "int", v, null, null, null, null, null);
  }

  /** Negative ({@code -}): a dead-end local callee never splices. */
  private static void negativeDeadEndLocalKept() {
    String unit = "main";
    String mod = "PapFwdNeg13";
    Ident bot = topId(unit, mod, "bot");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Bind botBind = new Bind(tb(bot, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(d, INT), lb(v, INT)),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(d)), INT, null),
            INT, true));
    Ident entry = topId(unit, mod, "entry");
    Ident pred = lid("pred", 11);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(b))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(bot, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(botBind, entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: dead-end local callee never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a known-arity mismatch never splices. */
  private static void negativeKnownArityMismatchKept() {
    String unit = "main";
    String mod = "PapFwdNeg14";
    Ident add2 = topId(unit, mod, "add2");
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident w = lid("w", 8);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Bind add2Bind = new Bind(tb(add2, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, INT), lb(y, INT)),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            INT, false));
    // Fused call would be add2 d x y (3 args) against a 2-formal callee.
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b),
            List.of(lb(x, INT), lb(w, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(w))), INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v), new VarArg(b))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add2, List.of(new VarArg(d))), INT, false))),
        inner);
    Bind entryBind = new Bind(tb(topId(unit, mod, "entry"), INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT), lb(w, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(add2Bind, entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("nnnnnnnnnnnnnnnnnnnnnnnnnnnnnn", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: known-arity mismatch never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a non-application right-hand side never splices. */
  private static void negativeMalformedConRhsKept() {
    String unit = "main";
    String mod = "PapFwdNeg15";
    Ident add3 = topId(unit, mod, "add3");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident ihash = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    ctors.put(ihash.key(),
        new ghcjvm.compiler.Jstg.Constructor(ihash, null, 1, 1, INT, null));
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    String entryMod = mod;
    Ident entry = topId(unit, entryMod, "entry");
    Ident pred = lid("pred", 11);
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)), use, INT, false));
    Expr inner = new LetE(false, false, List.of(predBind),
        new App(pred, List.of(new VarArg(v))));
    // f's right-hand side builds a box: not a staging, nothing to splice.
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new ConRhs("none", ihash, List.of(new VarArg(d)), List.of()))),
        inner);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)), body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(topAdd3(add3), entryBind))),
        ctors, Map.of(), Map.of(),
        new Interface("oooooooooooooooooooooooooooooooo", Map.of()));
    long[] r3 = runOnly(pre);
    check("pfs: constructor right-hand side never splices", r3[1] == 0L && r3[2] == 1L,
        "matched=" + r3[0] + " rewrote=" + r3[1]);
  }

  /** Negative ({@code -}): a constructor callee never splices. */
  private static void negativeConstructorCalleeKept() {
    String unit = "main";
    String mod = "PapFwdNeg16";
    Ident ihash = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident x = lid("x", 4);
    Map<String, ghcjvm.compiler.Jstg.Constructor> ctors = new LinkedHashMap<>();
    ctors.put(ihash.key(),
        new ghcjvm.compiler.Jstg.Constructor(ihash, null, 1, 1, INT, null));
    Expr use = new App(p, List.of(new VarArg(x), new VarArg(b)));
    Doc pre = chainSkeleton(mod, ihash, vargs(d), "updatable",
        false, false, false, use, List.of(p, b), List.of(lb(x, INT)), null,
        List.of(), ctors, null);
    // Constructor callees are malformed as applications; the pass must fail
    // closed without crashing (constructor targets are never spliced).
    OptCtx ctx = new OptCtx(false, 4);
    Doc post;
    try {
      post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    } catch (Throwable e) {
      check("pfs: constructor callee never splices", false, String.valueOf(e));
      return;
    }
    long rewrote = ctx.statsFor(PapForwardSplicePass.NAME).counters()
        .getOrDefault("rewrote/" + PapForwardSplicePass.PAP_FORWARD_SPLICE, 0L);
    check("pfs: constructor callee never splices", rewrote == 0L && post == pre,
        "rewrote=" + rewrote);
  }

  /** Negative ({@code -}): {@code "none"} ({@code -O0}) is the identity. */
  private static void negativeNoneIsIdentity() {
    Ident add3 = topId("main", "PapFwdNegNone", "add3");
    Doc pre = buildLocalNestedDoc(add3);
    Doc post = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("pfs: none is identity", post == pre, "none rewrote a document");
  }

  /** The pass resolves by name for specs and harnesses. */
  private static void testForNameWired() {
    try {
      JstgPass got = JstgOpt.forName(PapForwardSplicePass.NAME);
      check("pfs: forName resolves", got instanceof PapForwardSplicePass,
          String.valueOf(got));
    } catch (Throwable e) {
      check("pfs: forName resolves", false, String.valueOf(e));
    }
    check("pfs: pass name is pap-forward-splice",
        PapForwardSplicePass.NAME.equals("pap-forward-splice"), PapForwardSplicePass.NAME);
  }
}
