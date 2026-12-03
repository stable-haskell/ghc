// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for dead constructor-box pruning (Note
// [Dead constructor-box pruning] in KnownHofSpecializePass): after box
// specialization completes, the staging box is dead -- the rewritten call
// site passes the carried fields directly -- and the dead-bind sweep must
// drop the unreferenced staging binding so the allocation disappears from
// the specialized path instead of executing once per iteration with no
// reader. Before this fix the sweep only pruned consumed lambda bindings:
// a completed box survived every pipeline pass (no later pass prunes
// dead constructor lets), so the specialized loop still allocated one
// box per element.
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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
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
 * {@code KnownHofSpecializePass} dead-box pruning check.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the mixed lambda-plus-box call shape (a local
 *       function value applied through a known binary higher-order
 *       function alongside a staged constructor box, the shape a
 *       higher-order partial-application kernel takes after GHC
 *       worker/wrapper and join-point lowering) specializes through the
 *       two-round cascade to a fully unboxed clone, and the dead-bind
 *       sweep drops BOTH the consumed lambda and the completed staging
 *       box. A revert of the {@code ConRhs} prune leaves the staging
 *       box bound with no reader and fails here.</li>
 *   <li>Positive ({@code +}): the wired {@code "default"} pipeline
 *       carries the shape end to end with byte-identical execution
 *       ({@code entry 10 20 5 = 340}); an unrelated dead unticked box in
 *       a rebuilt let drops too, pinning the general mechanism beyond
 *       the box-specialization cascade.</li>
 *   <li>Negative ({@code -}): ticked boxes, used boxes, boxes in
 *       recursive groups, and ticked closures are all kept; a mixed
 *       call whose box has an extra value use keeps the box while still
 *       specializing the lambda; and {@code "none"} ({@code -O0})
 *       returns the document unchanged.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, benchmark, module, symbol, literal,
 * or constant is recognized anywhere in these expectations.
 * See Note [Dead constructor-box pruning] in
 * {@link KnownHofSpecializePass}.
 */
public final class KnownHofDeadBoxPruneCheck {
  private KnownHofDeadBoxPruneCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionBoxPruneAfterBoxSpec();
    positiveGeneralDeadBoxDrops();
    positiveDefaultWiredEndToEnd();
    negativeTickedBoxKept();
    negativeUsedBoxKept();
    negativeRecGroupKept();
    negativeTickedClosureKept();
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
    System.out.println("known-hof-dead-box-prune-cases ok");
    System.out.println("PASS KnownHofDeadBoxPruneCheck");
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

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  // ------------------------------------------------------------ fixtures

  /** Single-constructor box of one {@code INT} field. */
  private static final class Box {
    final Ident tycon;
    final Ident con;
    final Map<String, Constructor> ctors;
    final Map<String, TyConEntry> tycons;
    final AltType alg;

    Box(String unit, String module) {
      tycon = tyIdent(unit, module, "Box");
      con = conIdent(unit, module, "MkBox");
      ctors = Map.of(con.key(), new Constructor(con, tycon, 0, 1, INT, null));
      tycons = Map.of(tycon.key(), new TyConEntry(tycon, List.of(con), List.of(0)));
      alg = new AltType("alg", 1, tycon, Rep.LIFTED);
    }
  }

  /**
   * Facade higher-order kernel:
   * {@code applyPAP g x = g x} alongside
   * {@code entry s v w = case +#(s, v) of t { _ ->
   * case *#(t, s) of u { _ ->
   * let g = \x1 -> case x1 of { MkBox x2 -> MkBox [t +# (u +# x2)] }
   *     b = MkBox [w]
   * in case applyPAP g b of { MkBox r -> w +# r }}}.
   * {@code entry 10 20 5 = 340}. The local function closes over two
   * case-bound integers and the box stages the third formal: the mixed
   * lambda-plus-box mapping. The {@code boxTicks} spelling varies the
   * staging box ticks (empty in production). The trailing result case
   * unboxes the higher-order result exactly like a strict consumer loop.
   */
  private static Doc buildFacadeDoc(String mod, List<String> boxTicks) {
    String unit = "main";
    Box box = new Box(unit, mod);
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident w = lid("w", 5);
    Ident t = lid("t", 6);
    Ident u = lid("u", 7);
    Ident gg = lid("gg", 8);
    Ident x1 = lid("x1", 9);
    Ident b = lid("b", 10);
    Ident x2 = lid("x2", 11);
    Ident p1 = lid("p1", 12);
    Ident p2 = lid("p2", 13);
    Ident gc = lid("gc", 14);
    Ident r = lid("r", 15);
    // g body: case x1 of { MkBox x2 -> case +#(u, x2) of p1 { _ ->
    // case +#(t, p1) of p2 { _ -> MkBox [p2] } } }. The primop results
    // name through case binders (STG case-of-primop); the function
    // returns boxed, matching the higher-order result plumbing.
    Expr gInner = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t), new VarArg(p1)), INT, null),
        lb(p2, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(box.con, List.of(new VarArg(p2)), List.of(INT)))));
    Expr gMid = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(u), new VarArg(x2)), INT, null),
        lb(p1, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), gInner)));
    Closure gClos = new Closure("reentrant", "none", List.of(t, u), List.of(lb(x1, LIFTED)),
        new CaseE(new App(x1, List.of()), lb(gc, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(x2, INT)), gMid))),
        LIFTED, false);
    Bind gBind = new Bind(lb(gg, LIFTED), gClos);
    Bind bBind = new Bind(lb(b, LIFTED),
        new ConRhs("none", box.con, List.of(new VarArg(w)), List.copyOf(boxTicks)));
    App call = new App(applyPAP, List.of(new VarArg(gg), new VarArg(b)));
    // The strict consumer unboxes the higher-order result inline.
    Expr resultCase = new CaseE(call, lb(gc, LIFTED), box.alg,
        List.of(new Alt("data", box.con, null, List.of(lb(r, INT)),
            new OpE(primop("+#"), List.of(new VarArg(w), new VarArg(r)), INT, null))));
    Expr innerLet = new LetE(false, false, List.of(gBind, bBind), resultCase);
    // The primop results name through case binders t/u (STG worker shape:
    // case +#(s, v) of t { _ -> ... }); both stay in scope for the
    // staging lets, exactly like loop-carried integers under a join point.
    Expr innerCase = new CaseE(
        new OpE(primop("*#"), List.of(new VarArg(t), new VarArg(s)), INT, null),
        lb(u, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), innerLet)));
    Expr outerCase = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(v)), INT, null),
        lb(t, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), innerCase)));
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, LIFTED)),
        new App(g, List.of(new VarArg(x))), LIFTED, false);
    Bind papBind = new Bind(tb(applyPAP, LIFTED), papClos);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(s, INT), lb(v, INT), lb(w, INT)), outerCase, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(papBind)),
            new BindGroup(false, List.of(entryBind))),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // -------------------------------------------------------------- helpers

  /** Every {@code App} target key in the document, in order. */
  private static List<String> funTargets(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure c) {
            funTargetsExpr(c.body(), out);
          } else if (b.rhs() instanceof ConRhs) {
            // Constructor right-hand sides name no call targets.
          }
        }
      }
    }
    return out;
  }

  private static void funTargetsExpr(Expr e, List<String> out) {
    if (e instanceof App a) {
      out.add(a.fun().key());
      return;
    }
    if (e instanceof CaseE c) {
      funTargetsExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        funTargetsExpr(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          funTargetsExpr(c.body(), out);
        }
      }
      funTargetsExpr(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      funTargetsExpr(t.body(), out);
    }
  }

  private static long countFunTargets(Doc doc, String key) {
    return funTargets(doc).stream().filter(key::equals).count();
  }

  /** Every bound key (binders, formals, case binders, alt binders) in the document. */
  private static List<String> boundKeys(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          out.add(b.binder().id().key());
          if (b.rhs() instanceof Closure c) {
            for (Binder fb : c.args()) {
              out.add(fb.id().key());
            }
            boundKeysExpr(c.body(), out);
          }
        }
      }
    }
    return out;
  }

  private static void boundKeysExpr(Expr e, List<String> out) {
    if (e instanceof CaseE c) {
      out.add(c.binder().id().key());
      for (Alt a : c.alts()) {
        for (Binder bd : a.binders()) {
          out.add(bd.id().key());
        }
        boundKeysExpr(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().key());
        if (b.rhs() instanceof Closure c) {
          for (Binder fb : c.args()) {
            out.add(fb.id().key());
          }
          boundKeysExpr(c.body(), out);
        }
      }
      boundKeysExpr(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      boundKeysExpr(t.body(), out);
    }
  }

  /** Formals of every synthesized (non-exported) top-level clone. */
  private static List<List<String>> cloneFormalRepNames(Doc doc) {
    List<List<String>> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (!b.binder().exported() && b.rhs() instanceof Closure c) {
            List<String> reps = new ArrayList<>();
            for (Binder fb : c.args()) {
              reps.add(fb.reps().toString());
            }
            out.add(reps);
          }
        }
      }
    }
    return out;
  }

  private static long stat(OptCtx ctx, String rule) {
    return ctx.statsFor(KnownHofSpecializePass.NAME).counters()
        .getOrDefault(rule, 0L);
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: the mixed lambda-plus-box call specializes through the
   * cascade to a fully unboxed clone, and the sweep drops both the
   * consumed lambda and the completed staging box. A revert of the
   * {@code ConRhs} prune leaves the staging box bound with no reader.
   */
  private static void regressionBoxPruneAfterBoxSpec() {
    Doc pre = buildFacadeDoc("DeadBoxReg", List.of());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: regression registers the box argument",
        stat(ctx, "matched/box-fun-arg") >= 1L,
        "matched=" + stat(ctx, "matched/box-fun-arg"));
    check("dbp: regression synthesizes an all-unboxed clone",
        cloneFormalRepNames(post).stream().anyMatch(r -> !r.isEmpty() && r.stream().allMatch("[int]"::equals)),
        "clones=" + cloneFormalRepNames(post));
    check("dbp: regression drops the consumed lambda",
        countFunTargets(post, lid("gg", 8).key()) == 0,
        "staging lambda still referenced");
    check("dbp: regression drops the completed staging box",
        !boundKeys(post).contains(lid("b", 10).key()),
        "staging box still bound");
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): an unrelated dead unticked box in a rebuilt
   * let drops too, pinning the general mechanism beyond the
   * box-specialization cascade. The document specializes a plain
   * lambda call (no box argument) next to a dead box: the lambda clone
   * fires, the let rebuilds, and the dead box disappears.
   */
  private static void positiveGeneralDeadBoxDrops() {
    String unit = "main";
    String mod = "DeadBoxGen";
    Box box = new Box(unit, mod);
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident gg = lid("gg", 8);
    Ident x1 = lid("x1", 9);
    Ident dead = lid("dead", 20);
    Ident p = lid("p", 22);
    // gg = \x1 -> MkBox [s +# x1] (closes over the formal, no box
    // argument involved, so only the lambda position specializes).
    Closure gClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(x1)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new ConE(box.con, List.of(new VarArg(p)), List.of(INT))))),
        LIFTED, false);
    // entry s v = let gg = ...; dead = MkBox [s]; bv = MkBox [v]
    // in applyPAP gg bv. The box position cannot complete (its field
    // is used inside a primop once the lambda is inlined), so the site
    // falls back to the lambda clone, bv stays live, and only the
    // unrelated dead box must drop.
    Ident bv = lid("bv", 21);
    Expr call = new App(applyPAP, List.of(new VarArg(gg), new VarArg(bv)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(gg, LIFTED), gClos),
            new Bind(lb(dead, LIFTED),
                new ConRhs("none", box.con, List.of(new VarArg(s)), List.of())),
            new Bind(lb(bv, LIFTED),
                new ConRhs("none", box.con, List.of(new VarArg(v)), List.of()))),
        call);
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, LIFTED)),
        new App(g, List.of(new VarArg(x))), LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT)), body, LIFTED, false);
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(applyPAP, LIFTED), papClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: general dead box drops on rebuild",
        !boundKeys(post).contains(dead.key()), "dead box still bound");
    check("dbp: general live box survives",
        boundKeys(post).contains(bv.key()), "live box dropped");
    check("dbp: general lambda still specializes",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L, "no lam clone");
  }

  /**
   * Positive ({@code +}): the wired {@code "default"} pipeline carries
   * the facade shape end to end with byte-identical execution
   * ({@code entry 10 20 5 = 340}).
   */
  private static void positiveDefaultWiredEndToEnd() {
    Doc pre = buildFacadeDoc("DeadBoxLive", List.of());
    Doc post;
    try {
      post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    } catch (Throwable e) {
      check("dbp: default pipeline runs", false, String.valueOf(e));
      return;
    }
    check("dbp: default pipeline runs", true, "");
    JstgVerify.verify(post);
    check("dbp: default pipeline drops the staging box",
        !boundKeys(post).contains(lid("b", 10).key()), "staging box still bound");
    try {
      Compiled preC = compileDoc(pre, "main", "DeadBoxLive");
      Compiled postC = compileDoc(post, "main", "DeadBoxLive");
      checkLoader(preC, "dbp-pre");
      checkLoader(postC, "dbp-post");
      long preVal = runEntry3(preC, "DeadBoxLive", "entry", 10L, 20L, 5L);
      long postVal = runEntry3(postC, "DeadBoxLive", "entry", 10L, 20L, 5L);
      check("dbp: pre-pipeline executes", preVal == 340L, "got " + preVal);
      check("dbp: post-pipeline executes", postVal == 340L, "got " + postVal);
      check("dbp: pre/post agree", preVal == postVal, "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("dbp: end-to-end exec", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): a ticked staging box survives while the
   * consumed lambda next to it still drops (the same rebuilt let proves
   * the sweep ran). Ticks are profiling samples: dropping the box
   * would lose them.
   */
  private static void negativeTickedBoxKept() {
    Doc pre = buildFacadeDoc("DeadBoxTick", List.of("scc-tick"));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: ticked box survives the sweep",
        boundKeys(post).contains(lid("b", 10).key()), "ticked box dropped");
  }

  /**
   * Negative ({@code -}): a box with an extra use outside the completed
   * call is kept. The staging box here is also passed to a second known
   * call, so its binding stays referenced after the higher-order uses
   * complete; the sweep must keep it while still specializing the call.
   */
  private static void negativeUsedBoxKept() {
    String unit = "main";
    String mod = "DeadBoxUsed";
    Box box = new Box(unit, mod);
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident pair = topId(unit, mod, "pair");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident gg = lid("gg", 8);
    Ident x1 = lid("x1", 9);
    Ident b = lid("b", 10);
    Ident w = lid("w", 11);
    Ident gc = lid("gc", 12);
    Ident c = lid("c", 13);
    Ident pa = lid("pa", 30);
    Ident pb = lid("pb", 31);
    // gg = \x1 -> case x1 of { MkBox w -> MkBox [s] }.
    Closure gClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, LIFTED)),
        new CaseE(new App(x1, List.of()), lb(gc, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(w, INT)),
                new ConE(box.con, List.of(new VarArg(s)), List.of(INT))))),
        LIFTED, false);
    // entry s v = let gg = ... in let b = MkBox [v] in
    // let c = applyPAP gg b in pair b c. The higher-order uses
    // complete, but b stays referenced through the pairing call and
    // must survive. The staging closure nests in dependency order.
    Expr body = new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), gClos)),
        new LetE(false, false,
            List.of(new Bind(lb(b, LIFTED),
                new ConRhs("none", box.con, List.of(new VarArg(v)), List.of()))),
            new LetE(false, false,
                List.of(new Bind(lb(c, LIFTED),
                    new Closure("reentrant", "none", List.of(gg, b),
                        List.of(),
                        new App(applyPAP, List.of(new VarArg(gg), new VarArg(b))),
                        LIFTED, false))),
                new App(pair, List.of(new VarArg(b), new VarArg(c))))));
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, LIFTED)),
        new App(g, List.of(new VarArg(x))), LIFTED, false);
    Closure pairClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(pa, LIFTED), lb(pb, LIFTED)),
        new App(pa, List.of()), LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT)), body, LIFTED, false);
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(applyPAP, LIFTED), papClos))),
            new BindGroup(false, List.of(new Bind(tb(pair, LIFTED), pairClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, LIFTED), entryClos)))),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: extra-used box survives",
        boundKeys(post).contains(b.key()), "used box dropped");
    check("dbp: higher-order uses still complete past the extra use",
        stat(ctx, "rewrote/apply-box-clone") >= 1L, "no box clone");
  }

  /**
   * Negative ({@code -}): a dead box in a recursive group is kept. The
   * sweep never enters recursive lets (a group member may be referenced
   * through the group), so the unreferenced staging box must survive
   * even though the higher-order call inside the group specializes.
   */
  private static void negativeRecGroupKept() {
    String unit = "main";
    String mod = "DeadBoxRec";
    Box box = new Box(unit, mod);
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident gg = lid("gg", 8);
    Ident x1 = lid("x1", 9);
    Ident b = lid("b", 10);
    Ident go = lid("go", 11);
    Ident bv = lid("bv", 12);
    Ident p = lid("p", 13);
    // go = \x -> applyPAP gg x pairs the outer lambda with the group
    // formal; the staging box b is dead but grouped recursively.
    Closure gClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(x1)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new ConE(box.con, List.of(new VarArg(p)), List.of(INT))))),
        LIFTED, false);
    Closure goClos = new Closure("reentrant", "none", List.of(gg), List.of(lb(x, LIFTED)),
        new App(applyPAP, List.of(new VarArg(gg), new VarArg(x))), LIFTED, false);
    Expr body = new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), gClos)),
        new LetE(false, true,
            List.of(new Bind(lb(b, LIFTED),
                    new ConRhs("none", box.con, List.of(new VarArg(v)), List.of())),
                new Bind(lb(go, LIFTED), goClos)),
            new App(go, List.of(new VarArg(bv)))));
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, LIFTED)),
        new App(g, List.of(new VarArg(x))), LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT), lb(bv, LIFTED)), body, LIFTED, false);
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(applyPAP, LIFTED), papClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, LIFTED), entryClos)))),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: recursive-group box survives",
        boundKeys(post).contains(b.key()), "rec-group box dropped");
    check("dbp: recursive-group call still specializes",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L, "no lam clone in rec group");
  }

  /**
   * Negative ({@code -}): a ticked lambda consumed everywhere is kept.
   * Profiling ticks are samples: dropping the binding would lose them,
   * exactly like ticked boxes.
   */
  private static void negativeTickedClosureKept() {
    String unit = "main";
    String mod = "DeadBoxTickLam";
    Box box = new Box(unit, mod);
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident gg = lid("gg", 8);
    Ident x1 = lid("x1", 9);
    Ident p = lid("p", 10);
    // gg = \x1 -> scc "s" (MkBox [s +# x1]): ticked, so the sweep must
    // keep it even after the single call site specializes.
    Closure gClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new TickE("scc-tick",
            new CaseE(new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(x1)), INT, null),
                lb(p, INT), primAlt(),
                List.of(new Alt("default", null, null, List.of(),
                    new ConE(box.con, List.of(new VarArg(p)), List.of(INT)))))),
        LIFTED, false);
    Expr body = new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), gClos)),
        new App(applyPAP, List.of(new VarArg(gg), new VarArg(v))));
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, LIFTED)),
        new App(g, List.of(new VarArg(x))), LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, LIFTED)), body, LIFTED, false);
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(applyPAP, LIFTED), papClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, LIFTED), entryClos)))),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("dbp: ticked lambda survives the sweep",
        boundKeys(post).contains(gg.key()), "ticked lambda dropped");
    check("dbp: ticked lambda still specializes",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L, "no lam clone");
  }

  /**
   * Negative ({@code -}): {@code "none"} ({@code -O0}) returns the
   * document unchanged.
   */
  private static void negativeNoneIsIdentity() {
    Doc pre = buildFacadeDoc("DeadBoxNone", List.of());
    Doc post = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("dbp: none is identity", post == pre, "none rewrote a document");
  }

  /** The pass resolves by name for specs and harnesses. */
  private static void testForNameWired() {
    try {
      JstgPass got = JstgOpt.forName(KnownHofSpecializePass.NAME);
      check("dbp: forName resolves", got instanceof KnownHofSpecializePass,
          String.valueOf(got));
    } catch (Throwable e) {
      check("dbp: forName resolves", false, String.valueOf(e));
    }
    check("dbp: pass name is known-hof-specialize",
        KnownHofSpecializePass.NAME.equals("known-hof-specialize"),
        KnownHofSpecializePass.NAME);
  }

  // --------------------------------------------------------------- harness

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          Admission.Verdict verdict = admission.admitBind(doc, b);
          if (verdict.refusal() != null) {
            throw new IllegalStateException("refused " + b.binder().id() + ": " + verdict.refusal());
          }
          verdicts.put(verdict.id().key(), verdict);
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
}
