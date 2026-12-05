// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for the carried-kept coincidence refusal (Note
// [Carried-kept coincidence] in KnownHofSpecializePass): a carried
// variable (a constructor-box field here) that names a kept HOF
// formal can never share the clone's formal layout. Before the fix,
// the layout deduplicated the shared binder to one formal while every
// rewritten call site still passed one actual per role, so a
// self-recursive accumulator retarget carried one argument too many
// for its clone (four actuals for three formals with the surplus lane
// mismatching), and the batch driver refused the document with a
// representation admission error. The shared-first order was worse:
// the single shared formal silently received the kept actual while
// the completed box needed the definition-site value, computing the
// wrong result with no refusal.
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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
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
 * {@code KnownHofSpecializePass} carried-kept coincidence check.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a self-recursive accumulator whose staging box is
 *       built from the kept integer accumulator refuses the clone
 *       (the box position precedes the kept position, the owned order).
 *       The coincidence site still matches, no clone is synthesized,
 *       every bind admits, and pre/post execution agrees on the
 *       hand-computed value. Reverting the kept-key guard synthesizes
 *       the arity-wrong clone and fails admission here.</li>
 *   <li>Positive ({@code +}): an ordinary box position with no
 *       coincidence still specializes (entry clone fires with execution
 *       parity), and two box positions sharing one carried variable
 *       still share a single carried formal.</li>
 *   <li>Negative ({@code -}): the shared-first order (kept position
 *       precedes the box position) also declines, computing the
 *       definition-site value instead of the silently wrong kept
 *       actual; and {@code "none"} ({@code -O0}) returns the document
 *       unchanged.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no workload, benchmark, module, symbol, literal,
 * or constant is recognized anywhere in these expectations.
 * See Note [Carried-kept coincidence] in KnownHofSpecializePass.
 */
public final class KnownHofCarriedKeptCheck {
  private KnownHofCarriedKeptCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionCoincidenceDeclines();
    positiveSoundBoxStillSpecializes();
    positiveSharedCarryStillShares();
    negativeSharedOrderDeclines();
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
    System.out.println("known-hof-carried-kept-cases ok");
    System.out.println("PASS KnownHofCarriedKeptCheck");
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

  private static Lit intLit(String v) {
    return new Lit("number", "int", v, null, null, null, null, null);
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

  private static Doc docOf(String unit, String mod, Box box, List<BindGroup> groups) {
    return new Doc(unit, mod, List.of(), List.copyOf(groups),
        box.ctors, box.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Keys of every synthesized top-level {@code hofspec} clone. */
  private static List<String> cloneKeys(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.binder().id().name().contains("hofspec")) {
            out.add(b.binder().id().key());
          }
        }
      }
    }
    return out;
  }

  /** Formal representation lists of every synthesized clone, in order. */
  private static List<List<String>> cloneFormals(Doc doc) {
    List<List<String>> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.binder().id().name().contains("hofspec")
              && b.rhs() instanceof Closure c) {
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

  /** Every {@code App} argument count targeting a clone, in order. */
  private static List<Integer> cloneCallArities(Doc doc) {
    List<Integer> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure c) {
            cloneCallAritiesExpr(c.body(), out);
          }
        }
      }
    }
    return out;
  }

  private static void cloneCallAritiesExpr(Expr e, List<Integer> out) {
    if (e instanceof App a) {
      if (a.fun().name().contains("hofspec")) {
        out.add(a.args().size());
      }
      return;
    }
    if (e instanceof CaseE c) {
      cloneCallAritiesExpr(c.scrut(), out);
      for (Alt a : c.alts()) {
        cloneCallAritiesExpr(a.rhs(), out);
      }
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          cloneCallAritiesExpr(c.body(), out);
        }
      }
      cloneCallAritiesExpr(l.body(), out);
      return;
    }
    if (e instanceof TickE t) {
      cloneCallAritiesExpr(t.body(), out);
    }
  }

  private static long stat(OptCtx ctx, String rule) {
    return ctx.statsFor(KnownHofSpecializePass.NAME).counters()
        .getOrDefault(rule, 0L);
  }

  // ------------------------------------------------------------- documents

  /**
   * Regression shape: a self-recursive accumulator
   * {@code h(b, x, y)} whose staging box is built from the kept
   * integer accumulator while the self call threads the specialized
   * formal. The box position precedes the kept position (the owned
   * order). A top-level literal box feeds the entry call so no entry
   * clone interferes; the entry's local box still specializes soundly.
   * {@code entry 3 99 = 3}.
   */
  private static Doc buildRegDoc() {
    String unit = "main";
    String mod = "CarriedKeptReg";
    Box box = new Box(unit, mod);
    Ident h = topId(unit, mod, "h");
    Ident topBb = topId(unit, mod, "topBb");
    Ident entry = topId(unit, mod, "entry");
    Ident b = lid("b", 1);
    Ident x = lid("x", 2);
    Ident y = lid("y", 3);
    Ident cb = lid("cb", 4);
    Ident f = lid("f", 5);
    Ident nx = lid("nx", 6);
    Ident nb = lid("nb", 7);
    Ident fb = lid("fb", 8);
    Ident boxA = lid("boxA", 9);
    Ident xv = lid("xv", 10);
    Ident yv = lid("yv", 11);
    Ident yb = lid("yb", 12);
    Ident gc = lid("gc", 13);
    Ident r = lid("r", 14);
    Expr siteB = new App(h, List.of(new VarArg(b), new VarArg(nx), new VarArg(y)));
    Expr siteA = new LetE(false, false,
        List.of(new Bind(lb(boxA, LIFTED),
            new ConRhs("none", box.con, List.of(new VarArg(x)), List.of()))),
        new App(h, List.of(new VarArg(boxA), new VarArg(nx), new VarArg(y))));
    Expr innerF = new CaseE(new App(f, List.of()), lb(fb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), siteA),
            new Alt("default", null, null, List.of(), siteB)));
    Expr outerNx = new CaseE(new App(nx, List.of()), lb(nb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(),
                new ConE(box.con, List.of(new VarArg(f)), List.of(INT))),
            new Alt("default", null, null, List.of(), innerF)));
    Expr stepNx = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
        lb(nx, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), outerNx)));
    Closure hClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(b, LIFTED), lb(x, INT), lb(y, LIFTED)),
        new CaseE(new App(b, List.of()), lb(cb, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(f, INT)), stepNx),
                new Alt("default", null, null, List.of(), new App(y, List.of())))),
        LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(xv, INT), lb(yv, INT)),
        new LetE(false, false,
            List.of(new Bind(lb(yb, LIFTED),
                new ConRhs("none", box.con, List.of(new VarArg(yv)), List.of()))),
            new CaseE(
                new App(h, List.of(new VarArg(topBb), new VarArg(xv), new VarArg(yb))),
                lb(gc, LIFTED), box.alg,
                List.of(new Alt("data", box.con, null, List.of(lb(r, INT)),
                    new App(r, List.of()))))),
        INT, false);
    return docOf(unit, mod, box, List.of(
        new BindGroup(true, List.of(new Bind(tb(h, LIFTED), hClos))),
        new BindGroup(false, List.of(new Bind(tb(topBb, LIFTED),
            new ConRhs("none", box.con, List.of(new LitArg(intLit("0"))), List.of())))),
        new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))));
  }

  /**
   * Shared-first order: the kept accumulator precedes the box position,
   * so the identical-object coincidence used to share one formal and
   * silently compute the kept actual instead of the definition-site
   * value. {@code entry2 3 = 3}.
   */
  private static Doc buildSharedDoc() {
    String unit = "main";
    String mod = "CarriedKeptShared";
    Box box = new Box(unit, mod);
    Ident h2 = topId(unit, mod, "h2");
    Ident topBb = topId(unit, mod, "topBb");
    Ident entry2 = topId(unit, mod, "entry2");
    Ident x = lid("x", 1);
    Ident b = lid("b", 2);
    Ident cb = lid("cb", 3);
    Ident f = lid("f", 4);
    Ident nx = lid("nx", 5);
    Ident nb = lid("nb", 6);
    Ident fb = lid("fb", 7);
    Ident boxA = lid("boxA", 8);
    Ident xv = lid("xv", 9);
    Ident gc = lid("gc", 10);
    Ident r = lid("r", 11);
    Expr siteB = new App(h2, List.of(new VarArg(nx), new VarArg(b)));
    Expr siteA = new LetE(false, false,
        List.of(new Bind(lb(boxA, LIFTED),
            new ConRhs("none", box.con, List.of(new VarArg(x)), List.of()))),
        new App(h2, List.of(new VarArg(nx), new VarArg(boxA))));
    Expr innerF = new CaseE(new App(f, List.of()), lb(fb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(), siteA),
            new Alt("default", null, null, List.of(), siteB)));
    Expr outerNx = new CaseE(new App(nx, List.of()), lb(nb, INT), primAlt(),
        List.of(new Alt("lit", null, intLit("0"), List.of(),
                new ConE(box.con, List.of(new VarArg(f)), List.of(INT))),
            new Alt("default", null, null, List.of(), innerF)));
    Expr stepNx = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
        lb(nx, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), outerNx)));
    Closure hClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(b, LIFTED)),
        new CaseE(new App(b, List.of()), lb(cb, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(f, INT)), stepNx),
                new Alt("default", null, null, List.of(), new App(b, List.of())))),
        LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(xv, INT)),
        new CaseE(new App(h2, List.of(new VarArg(xv), new VarArg(topBb))),
            lb(gc, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(r, INT)),
                new App(r, List.of())))),
        INT, false);
    return docOf(unit, mod, box, List.of(
        new BindGroup(true, List.of(new Bind(tb(h2, LIFTED), hClos))),
        new BindGroup(false, List.of(new Bind(tb(topBb, LIFTED),
            new ConRhs("none", box.con, List.of(new LitArg(intLit("0"))), List.of())))),
        new BindGroup(false, List.of(new Bind(tb(entry2, INT), entryClos)))));
  }

  /**
   * Sound sharing: two box positions carry the same variable, which is
   * distinct from every kept formal, so one carried formal is shared.
   * {@code entry3 5 7 = 29}.
   */
  private static Doc buildShareDoc() {
    String unit = "main";
    String mod = "CarriedKeptShare";
    Box box = new Box(unit, mod);
    Ident h3 = topId(unit, mod, "h3");
    Ident entry3 = topId(unit, mod, "entry3");
    Ident b1 = lid("b1", 1);
    Ident b2 = lid("b2", 2);
    Ident x = lid("x", 3);
    Ident c1 = lid("c1", 4);
    Ident f1 = lid("f1", 5);
    Ident c2 = lid("c2", 6);
    Ident f2 = lid("f2", 7);
    Ident p = lid("p", 8);
    Ident q = lid("q", 9);
    Ident a = lid("a", 10);
    Ident bv = lid("bv", 11);
    Ident w = lid("w", 12);
    Ident box1 = lid("box1", 13);
    Ident box2 = lid("box2", 14);
    Expr add2 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(p), new VarArg(f2)), INT, null),
        lb(q, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(q, List.of()))));
    Expr add1 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(f1)), INT, null),
        lb(p, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), add2)));
    Closure hClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(b1, LIFTED), lb(b2, LIFTED), lb(x, INT)),
        new CaseE(new App(b1, List.of()), lb(c1, LIFTED), box.alg,
            List.of(new Alt("data", box.con, null, List.of(lb(f1, INT)),
                    new CaseE(new App(b2, List.of()), lb(c2, LIFTED), box.alg,
                        List.of(new Alt("data", box.con, null, List.of(lb(f2, INT)), add1),
                            new Alt("default", null, null, List.of(), new App(x, List.of()))))),
                new Alt("default", null, null, List.of(), new App(x, List.of())))),
        INT, false);
    Expr call = new App(h3,
        List.of(new VarArg(box1), new VarArg(box2), new VarArg(a)));
    Expr entryBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(bv)), INT, null),
        lb(w, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new LetE(false, false,
                List.of(new Bind(lb(box1, LIFTED),
                        new ConRhs("none", box.con, List.of(new VarArg(w)), List.of())),
                    new Bind(lb(box2, LIFTED),
                        new ConRhs("none", box.con, List.of(new VarArg(w)), List.of()))),
                call))));
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(bv, INT)), entryBody, INT, false);
    return docOf(unit, mod, box, List.of(
        new BindGroup(false, List.of(new Bind(tb(h3, INT), hClos))),
        new BindGroup(false, List.of(new Bind(tb(entry3, INT), entryClos)))));
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: the owned-order coincidence (box position precedes the
   * kept accumulator) matches but synthesizes no clone. Reverting the
   * kept-key guard synthesizes the arity-wrong clone and fails
   * admission here.
   */
  private static void regressionCoincidenceDeclines() {
    Doc pre = buildRegDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("ck: regression matches the coincidence site",
        stat(ctx, "matched/box-fun-arg") >= 1L,
        "matched=" + stat(ctx, "matched/box-fun-arg"));
    List<List<String>> forms = cloneFormals(post);
    check("ck: regression keeps only the sound entry clone",
        forms.size() == 1, "clones=" + cloneKeys(post) + " formals=" + forms);
    if (forms.size() == 1) {
      int arity = forms.get(0).size();
      check("ck: regression retargets match the clone layout",
          !cloneCallArities(post).isEmpty()
              && cloneCallArities(post).stream().allMatch(a -> a == arity),
          "calls=" + cloneCallArities(post) + " arity=" + arity);
    } else {
      check("ck: regression retargets match the clone layout", false,
          "calls=" + cloneCallArities(post) + " formals=" + forms);
    }
    try {
      Compiled preC = compileDoc(pre, "main", "CarriedKeptReg");
      Compiled postC = compileDoc(post, "main", "CarriedKeptReg");
      checkLoader(preC, "ck-pre");
      checkLoader(postC, "ck-post");
      long preVal = runEntry2(preC, "CarriedKeptReg", "entry", 3L, 99L);
      long postVal = runEntry2(postC, "CarriedKeptReg", "entry", 3L, 99L);
      check("ck: regression pre-pipeline executes", preVal == 3L, "got " + preVal);
      check("ck: regression post-pipeline executes", postVal == 3L, "got " + postVal);
      check("ck: regression pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("ck: regression end-to-end exec", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): the entry's local box, whose field is
   * unrelated to every kept formal, still specializes to a sound
   * clone with execution parity.
   */
  private static void positiveSoundBoxStillSpecializes() {
    Doc pre = buildRegDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    check("ck: sound box still specializes",
        stat(ctx, "rewrote/apply-box-clone") >= 1L,
        "rewrote=" + stat(ctx, "rewrote/apply-box-clone"));
    check("ck: sound clone keeps the entry layout",
        cloneFormals(post).contains(List.of("[lifted]", "[int]", "[int]")),
        "clones=" + cloneFormals(post));
  }

  /**
   * Positive ({@code +}): two box positions sharing one carried
   * variable still share a single carried formal, with execution
   * parity ({@code entry3 5 7 = 29}).
   */
  private static void positiveSharedCarryStillShares() {
    Doc pre = buildShareDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("ck: shared carried variable still shares one formal",
        cloneFormals(post).equals(List.of(List.of("[int]", "[int]"))),
        "clones=" + cloneFormals(post));
    check("ck: shared clone calls match the layout",
        cloneCallArities(post).equals(List.of(2)), "calls=" + cloneCallArities(post));
    try {
      Compiled preC = compileDoc(pre, "main", "CarriedKeptShare");
      Compiled postC = compileDoc(post, "main", "CarriedKeptShare");
      checkLoader(preC, "ck-share-pre");
      checkLoader(postC, "ck-share-post");
      long preVal = runEntry2(preC, "CarriedKeptShare", "entry3", 5L, 7L);
      long postVal = runEntry2(postC, "CarriedKeptShare", "entry3", 5L, 7L);
      check("ck: shared pre-pipeline executes", preVal == 29L, "got " + preVal);
      check("ck: shared post-pipeline executes", postVal == 29L, "got " + postVal);
      check("ck: shared pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("ck: shared end-to-end exec", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): the shared-first order (kept accumulator
   * precedes the box position) also declines, so the document computes
   * the definition-site value instead of the silently wrong kept
   * actual. {@code entry2 3 = 3}.
   */
  private static void negativeSharedOrderDeclines() {
    Doc pre = buildSharedDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("ck: shared-order coincidence declines",
        cloneKeys(post).isEmpty(), "clones=" + cloneKeys(post));
    try {
      Compiled preC = compileDoc(pre, "main", "CarriedKeptShared");
      Compiled postC = compileDoc(post, "main", "CarriedKeptShared");
      checkLoader(preC, "ck-shared-pre");
      checkLoader(postC, "ck-shared-post");
      long preVal = runEntry1(preC, "CarriedKeptShared", "entry2", 3L);
      long postVal = runEntry1(postC, "CarriedKeptShared", "entry2", 3L);
      check("ck: shared-order computes the carried value",
          preVal == 3L && postVal == 3L, "pre=" + preVal + " post=" + postVal);
      check("ck: shared-order pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("ck: shared-order end-to-end exec", false, String.valueOf(e));
    }
  }

  /**
   * Negative ({@code -}): {@code "none"} ({@code -O0}) returns the
   * document unchanged.
   */
  private static void negativeNoneIsIdentity() {
    Doc pre = buildRegDoc();
    Doc post = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("ck: none is identity", post == pre, "none rewrote a document");
  }

  /** The pass resolves by name for specs and harnesses. */
  private static void testForNameWired() {
    try {
      JstgPass got = JstgOpt.forName(KnownHofSpecializePass.NAME);
      check("ck: forName resolves", got instanceof KnownHofSpecializePass,
          String.valueOf(got));
    } catch (Throwable e) {
      check("ck: forName resolves", false, String.valueOf(e));
    }
    check("ck: pass name is known-hof-specialize",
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

  private static long runEntry1(
      Compiled caller, String module, String entry, long a0)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static long runEntry2(
      Compiled caller, String module, String entry, long a0, long a1)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 2,
        List.of("int", "int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = a0;
    f.w[1] = a1;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }
}
