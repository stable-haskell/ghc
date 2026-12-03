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
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Slot-2 triad: {@code PeepholeLicmPass} phase-2 harvests provably
 * non-recursive workers from top-level {@code rec} groups (See Note
 * [Rec-group worker harvest] in {@link PeepholeLicmPass}).
 *
 * <p>Grouping is a frontend presentation detail: a member of a {@code rec}
 * group whose body mentions no key bound in its own group is semantically a
 * non-recursive binding, so it inlines into recursive loop bodies (standalone
 * and {@code CaseE} scrutinee positions) exactly like a singleton non-{@code
 * rec} worker. This keeps known-worker calls inside per-element and
 * per-trial loops (boxed bit-operation wrappers, trial-division workers) one
 * beta-reduction closer to the loop, letting the redrive fold the exposed
 * shapes instead of bouncing through the worker entry.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the pre-existing singleton non-{@code rec} harvest still
 *       fires (one {@code rewrote/inline-loop-worker} rewrite, every
 *       saturated site substituted, worker binding kept, output verifies);
 *       plus a 2000-link total-CAF chain scale guard that stays fast,
 *       verifies, and is deterministic (the totality worklist, not a
 *       per-link full rescan).</li>
 *   <li>Positive ({@code +}): a worker sharing a top-level {@code rec}
 *       group with its looping consumer harvests and inlines at the
 *       saturated scrutinee site (no {@code App(w)} remains, output
 *       verifies); the wired {@code "default"} pipeline inlines it too.</li>
 *   <li>Negative ({@code -}): mutually-recursive members, self-recursive
 *       members, mate-calling members (never harvested, so their call sites
 *       keep the local entry), thunks, and {@code "none"} ({@code -O0})
 *       never inline, with zero {@code rewrote/inline-loop-worker} rewrites.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or constant
 * is recognized anywhere in these expectations.
 * See Note [Rec-group worker harvest] in {@link PeepholeLicmPass}.
 */
public final class RecGroupWorkerHarvestCheck {
  private RecGroupWorkerHarvestCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final String RULE = "inline-loop-worker";
  private static final String REWROTE = "rewrote/" + RULE;

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionSingletonHarvestStillFires();
    positiveRecGroupHarvestInlines();
    positiveDefaultWiredInlines();
    negativeMutualRecursionNeverHarvests();
    negativeSelfRecursiveNeverHarvests();
    negativeMateCallerNeverHarvests();
    negativeThunkNeverHarvests();
    negativeNoneIsIdentity();
    regressionTotalChainScale();
    testForNameWired();
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("rec-group-worker-harvest-cases ok");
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
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static boolean hasTopBind(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (name.equals(b.binder().id().name())) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static int countFunTargets(Doc doc, String key) {
    int[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            countInExpr(c.body(), key, n);
          }
        }
      }
    }
    return n[0];
  }

  private static void countInExpr(Expr e, String key, int[] n) {
    if (e instanceof App a) {
      if (a.fun().key().equals(key)) {
        n[0]++;
      }
    } else if (e instanceof CaseE c) {
      countInExpr(c.scrut(), key, n);
      for (Alt a : c.alts()) {
        countInExpr(a.rhs(), key, n);
      }
    } else if (e instanceof ghcjvm.compiler.Jstg.LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c2) {
          countInExpr(c2.body(), key, n);
        }
      }
      countInExpr(l.body(), key, n);
    } else if (e instanceof TickE t) {
      countInExpr(t.body(), key, n);
    }
  }

  private static long rewrote(OptCtx ctx) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault(REWROTE, 0L);
  }

  private static Doc docOf(String mod, List<Item> items, Map<String, External> exts) {
    return new Doc("main", mod, List.of(), List.copyOf(items),
        Map.of(), Map.of(), exts,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // --------------------------------------------------------------- fixtures

  /** Tiny worker {@code w x = x +# x}: the harvestable shape. */
  private static Bind workerBind(Ident w, Ident x) {
    return new Bind(new Binder(w, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
            INT, false));
  }

  /**
   * Recursive loop {@code go a = case w a of v { default -> go v }}: the
   * worker call sits in scrutinee position of a self-recursive body.
   */
  private static Bind loopBind(Ident go, Ident w, Ident a, Ident v) {
    Expr scrut = new App(w, List.of(new VarArg(a)));
    Expr body = new CaseE(scrut, new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(go, List.of(new VarArg(v))))));
    return new Bind(new Binder(go, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, INT, false)),
            body, INT, false));
  }

  // ------------------------------------------------------------- regression

  /** Regression: singleton non-rec harvest (the pre-existing rule) fires. */
  private static void regressionSingletonHarvestStillFires() {
    String mod = "RecHarvestReg";
    Ident w = topId("main", mod, "w");
    Ident go = topId("main", mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Doc pre = docOf(mod,
        List.of(new BindGroup(false, List.of(workerBind(w, x))),
            new BindGroup(true, List.of(loopBind(go, w, a, v)))),
        Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: singleton harvest inlines", rewrote(ctx) >= 1L,
        "rewrote=" + rewrote(ctx));
    check("rgwh: every saturated site substituted",
        countFunTargets(post, w.key()) == 0, "App(w) remains");
    check("rgwh: worker binding kept", hasTopBind(post, "w"), "w dropped");
  }

  // --------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): worker and loop share one top-level {@code rec}
   * group; the worker mentions no group key, so it harvests and inlines at
   * the saturated scrutinee site while the recursive loop itself is never
   * harvested.
   */
  private static void positiveRecGroupHarvestInlines() {
    String mod = "RecHarvestPos";
    Ident w = topId("main", mod, "w");
    Ident go = topId("main", mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Doc pre = docOf(mod,
        List.of(new BindGroup(true, List.of(workerBind(w, x), loopBind(go, w, a, v)))),
        Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: rec-group harvest inlines", rewrote(ctx) >= 1L,
        "rewrote=" + rewrote(ctx));
    check("rgwh: rec-group site substituted",
        countFunTargets(post, w.key()) == 0, "App(w) remains");
    check("rgwh: loop self-call intact",
        countFunTargets(post, go.key()) == 1, "go self-call lost");
    check("rgwh: rec-group worker binding kept", hasTopBind(post, "w")
        && hasTopBind(post, "go"), "group member dropped");
  }

  /** Positive ({@code +}): the wired {@code "default"} pipeline inlines it too. */
  private static void positiveDefaultWiredInlines() {
    String mod = "RecHarvestDef";
    Ident w = topId("main", mod, "w");
    Ident go = topId("main", mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Doc pre = docOf(mod,
        List.of(new BindGroup(true, List.of(workerBind(w, x), loopBind(go, w, a, v)))),
        Map.of());
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("rgwh: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("rgwh: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("rgwh: default pipeline inlines the worker",
        countFunTargets(post, w.key()) == 0, "App(w) remains under default");
  }

  // --------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): a mutually-recursive pair mentions group keys, so
   * neither harvests and both call sites keep the local entry.
   */
  private static void negativeMutualRecursionNeverHarvests() {
    String mod = "RecHarvestMut";
    Ident a = topId("main", mod, "a");
    Ident b = topId("main", mod, "b");
    Ident x = lid("x", 1);
    Ident v = lid("v", 2);
    Bind ab = new Bind(new Binder(a, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(b, List.of(new VarArg(v)))))),
            INT, false));
    Bind bb = new Bind(new Binder(b, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(a, List.of(new VarArg(v)))))),
            INT, false));
    Doc pre = docOf(mod, List.of(new BindGroup(true, List.of(ab, bb))), Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: mutual recursion never harvests", rewrote(ctx) == 0L,
        "rewrote=" + rewrote(ctx));
    check("rgwh: mutual call sites keep the local entry",
        countFunTargets(post, a.key()) == 1 && countFunTargets(post, b.key()) == 1,
        "a=" + countFunTargets(post, a.key()) + " b=" + countFunTargets(post, b.key()));
  }

  /** Negative ({@code -}): a self-recursive member never harvests. */
  private static void negativeSelfRecursiveNeverHarvests() {
    String mod = "RecHarvestSelf";
    Ident s = topId("main", mod, "s");
    Ident x = lid("x", 1);
    Ident v = lid("v", 2);
    Bind sb = new Bind(new Binder(s, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null),
                new Binder(v, INT, false), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new App(s, List.of(new VarArg(v)))))),
            INT, false));
    Doc pre = docOf(mod, List.of(new BindGroup(true, List.of(sb))), Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: self-recursive member never harvests", rewrote(ctx) == 0L,
        "rewrote=" + rewrote(ctx));
    check("rgwh: self-call keeps the local entry",
        countFunTargets(post, s.key()) == 1, "self-call lost");
  }

  /**
   * Negative ({@code -}): a member calling a group mate ({@code p x = q x})
   * is never harvested, so its saturated sites keep the local entry (the
   * mate {@code q} itself may still inline soundly wherever called).
   */
  private static void negativeMateCallerNeverHarvests() {
    String mod = "RecHarvestMate";
    Ident p = topId("main", mod, "p");
    Ident q = topId("main", mod, "q");
    Ident go = topId("main", mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Bind pb = new Bind(new Binder(p, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(x, INT, false)),
            new App(q, List.of(new VarArg(x))), INT, false));
    Doc pre = docOf(mod, List.of(
        new BindGroup(true, List.of(pb, workerBind(q, x))),
        new BindGroup(true, List.of(loopBind(go, p, a, v)))), Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: mate-caller never harvests into the loop",
        countFunTargets(post, p.key()) == 1, "App(p) lost");
  }

  /**
   * Negative ({@code -}): a nullary member of a {@code rec} group is a
   * thunk alias; sharing stays, so its uses never inline. The alias and
   * its use sites are lifted, so no unboxed-alias fold may discharge the
   * case either: the variable use must survive exactly.
   */
  private static void negativeThunkNeverHarvests() {
    String mod = "RecHarvestThunk";
    List<Rep> lifted = List.of(Rep.LIFTED);
    Ident g = extId("imp", "ImpLib", "g");
    Ident t = topId("main", mod, "t");
    Ident go = topId("main", mod, "go");
    Ident a = lid("a", 1);
    Ident v = lid("v", 2);
    Bind tb = new Bind(new Binder(t, lifted, true),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(g, List.of()), lifted, false));
    Bind ob = new Bind(new Binder(go, lifted, true),
        new Closure("reentrant", "none", List.of(), List.of(new Binder(a, lifted, false)),
            new CaseE(new App(t, List.of()), new Binder(v, lifted, false),
                new AltType("poly", 0, null, null),
                List.of(new Alt("default", null, null, List.of(),
                    new App(go, List.of(new VarArg(a)))))),
            lifted, false));
    Doc pre = docOf(mod, List.of(new BindGroup(true, List.of(tb, ob))),
        Map.of(g.key(), new External(g, 0, "function", "other", lifted, false)));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("rgwh: rec-group thunk never harvests", rewrote(ctx) == 0L,
        "rewrote=" + rewrote(ctx));
    check("rgwh: thunk use keeps sharing",
        countFunTargets(post, t.key()) == 1, "App(t) lost");
  }

  /** Negative ({@code -}): {@code "none"} ({@code -O0}) returns the document identically. */
  private static void negativeNoneIsIdentity() {
    String mod = "RecHarvestNone";
    Ident w = topId("main", mod, "w");
    Ident go = topId("main", mod, "go");
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident v = lid("v", 3);
    Doc pre = docOf(mod,
        List.of(new BindGroup(true, List.of(workerBind(w, x), loopBind(go, w, a, v)))),
        Map.of());
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "none", ctx);
    check("rgwh: none spec is the identical document", post == pre,
        "O0 must not rewrite");
  }

  /**
   * Regression: a long total-CAF chain over many tops completes fast. Each
   * link is total only once its predecessor joins, forcing the naive
   * rescan into one full document walk per link; the worklist re-examines
   * only dependents of newly joined keys. The 2000-link chain over
   * 2000 tops with nested-case bodies finishes in well under the budget
   * (the rescan needed minutes on the 18k-top boot modules and hung batch
   * driver startup), verifies, and is deterministic across runs.
   */
  private static void regressionTotalChainScale() {
    String mod = "RecHarvestChainScale";
    int chain = 2000;
    int depth = 9;
    List<Bind> binds = new ArrayList<>(chain);
    Ident first = topId("main", mod, "chain0");
    binds.add(new Bind(new Binder(first, INT, true),
        new Closure("reentrant", "none", List.of(), List.of(),
            new LitE(new Lit("number", "int", "7", null, null, null, null, null)),
            INT, false)));
    Ident prev = first;
    for (int i = 1; i < chain; i++) {
      Ident f = topId("main", mod, "chain" + i);
      binds.add(new Bind(new Binder(f, INT, true),
          new Closure("reentrant", "none", List.of(), List.of(),
              chainLinkBody(prev, depth, 500000 + i * 32), INT, false)));
      prev = f;
    }
    Doc pre = docOf(mod, List.of(new BindGroup(false, List.copyOf(binds))), Map.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    long start = System.nanoTime();
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    long ms = (System.nanoTime() - start) / 1_000_000L;
    JstgVerify.verify(post);
    Doc rerun = JstgOpt.run(pre, PeepholeLicmPass.NAME, new OptCtx(true, 4));
    check("rgwh: total chain keeps every link",
        post.bindings().size() == 1
            && post.bindings().get(0) instanceof BindGroup g && g.binds().size() == chain,
        "bindings=" + post.bindings().size());
    check("rgwh: total chain result is deterministic", post.equals(rerun),
        "worklist order changed the fixpoint");
    check("rgwh: total chain finishes fast", ms < 120_000L, ms + "ms");
  }

  /** One chain link: nested total cases over a nullary predecessor call. */
  private static Expr chainLinkBody(Ident prev, int depth, int ordBase) {
    Expr out = new App(prev, List.of());
    for (int d = 0; d < depth; d++) {
      Ident u = lid("u" + d, ordBase + d);
      out = new CaseE(new LitE(new Lit("number", "int", "0", null, null, null, null, null)),
          new Binder(u, INT, false), primAlt(),
          List.of(new Alt("lit", null, new Lit("number", "int", "1", null, null, null, null, null),
                  List.of(), out),
              new Alt("default", null, null, List.of(), out)));
    }
    return out;
  }

  private static void testForNameWired() {
    boolean ok = false;
    try {
      ok = JstgOpt.forName(PeepholeLicmPass.NAME) != null;
    } catch (Throwable e) {
      ok = false;
    }
    check("rgwh: forname resolves", ok, "peephole-licm not wired");
  }
}
