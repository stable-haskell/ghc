// SPDX-License-Identifier: Apache-2.0
// INV-QUAL-007 triad for wave-B2 general HOF specialization in
// KnownHofSpecializePass: recursive combinator threading, full-mapping
// lambda/PAP clones, rec-group boxes, and clone-body dead-bind pruning.
// Every document below is a hand-built JSTG shape with local binder keys;
// no workload, benchmark, module, symbol, literal, or constant selects any
// rewrite. See Note [Self-recursive HOF specialization] and
// Note [Clone-body dead-bind pruning] in KnownHofSpecializePass.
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
import ghcjvm.compiler.Jstg.LitE;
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
 * {@code KnownHofSpecializePass} wave-B2 general-specialization check.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a recursive higher-order loop threading a captured
 *       local lambda through its own tail calls now specializes to a
 *       directly self-recursive clone (pre-fix the beta guards vetoed the
 *       threaded function parameter and no clone existed). Outputs agree
 *       pre/post ({@code run 10 20 = 40}).</li>
 *   <li>Positive ({@code +}): a single-formal HOF fully mapped by a local
 *       lambda now clones (the all-known thunk guard no longer refuses
 *       carried full mappings); a staged PAP multi-argument call completes
 *       to a saturated direct call; a recursive worker with a nested known
 *       combinator and a case-bound capture specializes through the box
 *       fallback with byte-identical execution.</li>
 *   <li>Negative ({@code -}): a recursive unknown callee, an escaping
 *       function stored into a constructor, a saturated (dynamic-shaped)
 *       PAP, and a body past the call-site budget all decline cleanly with
 *       the document unchanged; {@code "none"} ({@code -O0}) is identity.
 *   </ul>
 *
 * <p>General-purpose only: selection is purely structural over binding
 * shape, saturation, and node budgets.
 */
public final class PerfKnownHofB2Check {
  private PerfKnownHofB2Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionRecursiveLamLoop();
    positiveSingleFormalFullMap();
    positiveStagedPapMultiArg();
    positiveNestedKnownCombinator();
    negativeRecursiveUnknownCallee();
    negativeEscapingFunctionKept();
    negativeSaturatedPapKept();
    negativeManySitesKept();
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
    System.out.println("perf-knownhof-b2-cases ok");
    System.out.println("PASS PerfKnownHofB2Check");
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

  /** Two-constructor list of {@code INT} with a lifted spine. */
  private static final class Lst {
    final Ident tycon;
    final Ident nil;
    final Ident cons;
    final Map<String, Constructor> ctors;
    final Map<String, TyConEntry> tycons;
    final AltType alg;

    Lst(String unit, String module) {
      tycon = tyIdent(unit, module, "Lst");
      nil = conIdent(unit, module, "Nil");
      cons = conIdent(unit, module, "Cons");
      ctors = Map.of(
          nil.key(), new Constructor(nil, tycon, 0, 0, List.of(), null),
          cons.key(), new Constructor(cons, tycon, 1, 2,
              List.of(Rep.INT, Rep.LIFTED), null));
      tycons = Map.of(tycon.key(),
          new TyConEntry(tycon, List.of(nil, cons), List.of(0, 1)));
      alg = new AltType("alg", 2, tycon, Rep.LIFTED);
    }
  }

  /**
   * Regression document: {@code loop g xs} recurses over a list spine,
   * threading the function parameter through its own tail call;
   * {@code entry s xs} supplies a capturing lambda; {@code run v w}
   * builds a two-element spine under the literal step {@code 5}.
   * {@code run 10 20 = 40}.
   */
  private static Doc buildLoopDoc(String mod) {
    String unit = "main";
    Lst lst = new Lst(unit, mod);
    Ident loop = topId(unit, mod, "loop");
    Ident entry = topId(unit, mod, "entry");
    Ident run = topId(unit, mod, "run");
    Ident g = lid("g", 1);
    Ident xs = lid("xs", 2);
    Ident s = lid("s", 3);
    Ident xsE = lid("xsE", 4);
    Ident v = lid("v", 5);
    Ident w = lid("w", 6);
    Ident a = lid("a", 7);
    Ident b = lid("b", 8);
    Ident p1 = lid("p1", 9);
    Ident gc = lid("gc", 10);
    Ident y = lid("y", 11);
    Ident ys = lid("ys", 12);
    Ident r = lid("r", 13);
    Ident gg = lid("gg", 14);
    Ident nil = lid("nil", 15);
    Ident l1 = lid("l1", 16);
    Ident l0 = lid("l0", 17);
    Closure ggClos = new Closure("reentrant", "none", List.of(s), List.of(lb(a, INT), lb(b, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(s)), INT, null),
            lb(p1, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(b)), INT, null)))),
        LIFTED, false);
    Expr loopBody = new CaseE(new App(xs, List.of()), lb(gc, LIFTED), lst.alg,
        List.of(
            new Alt("data", lst.nil, null, List.of(), new LitE(intLit("0"))),
            new Alt("data", lst.cons, null, List.of(lb(y, INT), lb(ys, LIFTED)),
                new CaseE(new App(loop, List.of(new VarArg(g), new VarArg(ys))),
                    lb(r, INT), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(g, List.of(new VarArg(y), new VarArg(r)))))))));
    Closure loopClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(xs, LIFTED)), loopBody, INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(xsE, LIFTED)),
        new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), ggClos)),
            new App(loop, List.of(new VarArg(gg), new VarArg(xsE)))),
        INT, false);
    Closure runClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(v, INT), lb(w, INT)),
        new LetE(false, false,
            List.of(new Bind(lb(nil, LIFTED),
                new ConRhs("none", lst.nil, List.of(), List.of()))),
            new LetE(false, false,
                List.of(new Bind(lb(l1, LIFTED),
                    new ConRhs("none", lst.cons,
                        List.of(new VarArg(w), new VarArg(nil)), List.of()))),
                new LetE(false, false,
                    List.of(new Bind(lb(l0, LIFTED),
                        new ConRhs("none", lst.cons,
                            List.of(new VarArg(v), new VarArg(l1)), List.of()))),
                    new App(entry, List.of(new LitArg(intLit("5")), new VarArg(l0)))))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(loop, INT), loopClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos))),
            new BindGroup(false, List.of(new Bind(tb(run, INT), runClos)))),
        lst.ctors, lst.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Single-formal HOF fully mapped by a capturing lambda:
   * {@code apply1 g = g 5}; {@code entry s} supplies the step.
   * {@code entry 10 = 15}.
   */
  private static Doc buildApply1Doc(String mod) {
    String unit = "main";
    Ident apply1 = topId(unit, mod, "apply1");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident s = lid("s", 2);
    Ident x1 = lid("x1", 3);
    Ident p = lid("p", 4);
    Ident gg = lid("gg", 5);
    Closure ggClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x1), new VarArg(s)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of())))),
        INT, false);
    Closure applyClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED)), new App(g, List.of(new LitArg(intLit("5")))), INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT)),
        new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), ggClos)),
            new App(apply1, List.of(new VarArg(gg)))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(apply1, INT), applyClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Staged PAP multi-argument call: ternary {@code f3} partially applied
   * to two formals, completed by the HOF call. {@code entry 1 2 3 = 6}.
   */
  private static Doc buildPapDoc(String mod) {
    String unit = "main";
    Ident f3 = topId(unit, mod, "f3");
    Ident appP = topId(unit, mod, "appP");
    Ident entry = topId(unit, mod, "entry");
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident g = lid("g", 4);
    Ident x = lid("x", 5);
    Ident s = lid("s", 6);
    Ident t = lid("t", 7);
    Ident v = lid("v", 8);
    Ident p = lid("p", 9);
    Ident p1 = lid("p1", 10);
    Closure f3Clos = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT), lb(c, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null),
            lb(p1, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(c)), INT, null)))),
        INT, false);
    Closure papClos = new Closure("updatable", "none", List.of(s, t), List.of(),
        new App(f3, List.of(new VarArg(s), new VarArg(t))), LIFTED, false);

    Closure appClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, INT)), new App(g, List.of(new VarArg(x))), INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(t, INT), lb(v, INT)),
        new LetE(false, false, List.of(new Bind(lb(p, LIFTED), papClos)),
            new App(appP, List.of(new VarArg(p), new VarArg(v)))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f3, INT), f3Clos))),
            new BindGroup(false, List.of(new Bind(tb(appP, INT), appClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Recursive worker with a nested known combinator and a case-bound
   * capture: {@code loop2 g xs} sums through {@code step}, the lambda
   * closes over the case-bound {@code u}. {@code run2 10 20 = 90}.
   */
  private static Doc buildLoop2Doc(String mod) {
    String unit = "main";
    Lst lst = new Lst(unit, mod);
    Ident step = topId(unit, mod, "step");
    Ident loop2 = topId(unit, mod, "loop2");
    Ident run2 = topId(unit, mod, "run2");
    Ident sa = lid("sa", 1);
    Ident sb = lid("sb", 2);
    Ident g = lid("g", 3);
    Ident xs = lid("xs", 4);
    Ident v = lid("v", 5);
    Ident w = lid("w", 6);
    Ident u = lid("u", 7);
    Ident a = lid("a", 8);
    Ident p1 = lid("p1", 9);
    Ident gc = lid("gc", 10);
    Ident y = lid("y", 11);
    Ident ys = lid("ys", 12);
    Ident r = lid("r", 13);
    Ident q = lid("q", 14);
    Ident gg = lid("gg", 15);
    Ident nil = lid("nil", 16);
    Ident l1 = lid("l1", 17);
    Ident l0 = lid("l0", 18);
    Closure stepClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(sa, INT), lb(sb, INT)),
        new OpE(primop("+#"), List.of(new VarArg(sa), new VarArg(sb)), INT, null),
        INT, false);
    Closure ggClos = new Closure("reentrant", "none", List.of(u), List.of(lb(a, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(u)), INT, null),
            lb(p1, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p1, List.of())))),
        INT, false);
    Expr loopBody = new CaseE(new App(xs, List.of()), lb(gc, LIFTED), lst.alg,
        List.of(
            new Alt("data", lst.nil, null, List.of(), new LitE(intLit("0"))),
            new Alt("data", lst.cons, null, List.of(lb(y, INT), lb(ys, LIFTED)),
                new CaseE(new App(loop2, List.of(new VarArg(g), new VarArg(ys))),
                    lb(r, INT), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(g, List.of(new VarArg(y))), lb(q, INT), primAlt(),
                            List.of(new Alt("default", null, null, List.of(),
                                new App(step, List.of(new VarArg(q), new VarArg(r))))))))))));
    Closure loopClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(xs, LIFTED)), loopBody, INT, false);
    Closure runClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(v, INT), lb(w, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(v), new VarArg(w)), INT, null),
            lb(u, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new LetE(false, false,
                    List.of(new Bind(lb(gg, LIFTED), ggClos)),
                    new LetE(false, false,
                        List.of(new Bind(lb(nil, LIFTED),
                            new ConRhs("none", lst.nil, List.of(), List.of()))),
                        new LetE(false, false,
                            List.of(new Bind(lb(l1, LIFTED),
                                new ConRhs("none", lst.cons,
                                    List.of(new VarArg(w), new VarArg(nil)), List.of()))),
                            new LetE(false, false,
                                List.of(new Bind(lb(l0, LIFTED),
                                    new ConRhs("none", lst.cons,
                                        List.of(new VarArg(v), new VarArg(l1)), List.of()))),
                                new App(loop2,
                                    List.of(new VarArg(gg), new VarArg(l0)))))))))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(step, INT), stepClos))),
            new BindGroup(false, List.of(new Bind(tb(loop2, INT), loopClos))),
            new BindGroup(false, List.of(new Bind(tb(run2, INT), runClos)))),
        lst.ctors, lst.tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Negative: recursive unknown callee. The local function references
   * itself, so it is not a specialization argument and the call stays
   * generic.
   */
  private static Doc buildRecUnknownDoc(String mod) {
    String unit = "main";
    Ident applyPAP = topId(unit, mod, "applyPAP");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident x1 = lid("x1", 5);
    Ident p = lid("p", 6);
    Ident q = lid("q", 7);
    Ident gg = lid("gg", 8);
    Closure ggClos = new Closure("reentrant", "none", List.of(s, v, gg), List.of(lb(x1, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x1), new VarArg(s)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(new App(gg, List.of(new VarArg(p))), lb(q, INT), primAlt(),
                    List.of(new Alt("default", null, null, List.of(),
                        new OpE(primop("+#"), List.of(new VarArg(q), new VarArg(v)),
                            INT, null))))))),
        INT, false);
    Closure papClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, INT)),
        new App(g, List.of(new VarArg(x))), INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT)),
        new LetE(false, true, List.of(new Bind(lb(gg, LIFTED), ggClos)),
            new App(applyPAP, List.of(new VarArg(gg), new VarArg(v)))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(applyPAP, INT), papClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Negative: escaping function. The function-typed formal is stored into
   * a constructor instead of applied, so specialization vetoes and the
   * document is unchanged.
   */
  private static Doc buildEscapeDoc(String mod) {
    String unit = "main";
    Ident pairTy = tyIdent(unit, mod, "Pair");
    Ident p2 = conIdent(unit, mod, "P2");
    Map<String, Constructor> ctors =
        Map.of(p2.key(), new Constructor(p2, pairTy, 0, 2,
            List.of(Rep.LIFTED, Rep.INT), null));
    Map<String, TyConEntry> tycons =
        Map.of(pairTy.key(), new TyConEntry(pairTy, List.of(p2), List.of(0)));
    Ident store = topId(unit, mod, "store");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident x1 = lid("x1", 5);
    Ident p = lid("p", 6);
    Ident gg = lid("gg", 7);
    Closure ggClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x1), new VarArg(s)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of())))),
        INT, false);
    Closure storeClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, INT)),
        new ConE(p2, List.of(new VarArg(g), new VarArg(x)),
            List.of(List.of(Rep.LIFTED), List.of(Rep.INT))),
        LIFTED, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT)),
        new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), ggClos)),
            new App(store, List.of(new VarArg(gg), new VarArg(v)))),
        LIFTED, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(store, LIFTED), storeClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        ctors, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Negative: saturated (dynamically-shaped) PAP. The staging closure
   * saturates its callee, so it is a value rather than a function and the
   * call stays generic.
   */
  private static Doc buildSaturatedPapDoc(String mod) {
    String unit = "main";
    Ident f3 = topId(unit, mod, "f3");
    Ident appP = topId(unit, mod, "appP");
    Ident entry = topId(unit, mod, "entry");
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident g = lid("g", 4);
    Ident x = lid("x", 5);
    Ident s = lid("s", 6);
    Ident t = lid("t", 7);
    Ident u = lid("u", 8);
    Ident v = lid("v", 9);
    Ident p = lid("p", 10);
    Ident p1 = lid("p1", 11);
    Closure f3Clos = new Closure("reentrant", "none", List.of(),
        List.of(lb(a, INT), lb(b, INT), lb(c, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null),
            lb(p1, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(p1), new VarArg(c)), INT, null)))),
        INT, false);
    Closure papClos = new Closure("updatable", "none", List.of(s, t, u), List.of(),
        new App(f3, List.of(new VarArg(s), new VarArg(t), new VarArg(u))), LIFTED, false);
    Closure appClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, INT)), new App(g, List.of(new VarArg(x))), INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(t, INT), lb(u, INT), lb(v, INT)),
        new LetE(false, false, List.of(new Bind(lb(p, LIFTED), papClos)),
            new App(appP, List.of(new VarArg(p), new VarArg(v)))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(f3, INT), f3Clos))),
            new BindGroup(false, List.of(new Bind(tb(appP, INT), appClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Negative: oversized clone budget. Nine free call sites exceed the
   * per-formal call-site budget, so the HOF stays generic and the
   * document is unchanged.
   */
  private static Doc buildManySitesDoc(String mod) {
    String unit = "main";
    Ident big = topId(unit, mod, "big");
    Ident entry = topId(unit, mod, "entry");
    Ident g = lid("g", 1);
    Ident x = lid("x", 2);
    Ident s = lid("s", 3);
    Ident v = lid("v", 4);
    Ident x1 = lid("x1", 5);
    Ident p = lid("p", 6);
    Ident gg = lid("gg", 7);
    List<Bind> stages = new ArrayList<>();
    for (int i = 0; i < 9; i++) {
      Ident ti = lid("t", 100 + i);
      stages.add(new Bind(lb(ti, INT),
          new Closure("reentrant", "none", List.of(g, x), List.of(),
              new App(g, List.of(new VarArg(x))), INT, false)));
    }
    // Outward-nested sum over the nine staging thunks: the outermost case
    // names only thunks, each inner scrutinee names the binder bound
    // directly outside it.
    Expr acc = new App(lid("q", 200), List.of());
    for (int i = 0; i <= 7; i++) {
      Ident pi = lid("q", 200 + i);
      Arg operand = (i == 7)
          ? new VarArg(lid("t", 108))
          : new VarArg(lid("q", 200 + i + 1));
      acc = new CaseE(
          new OpE(primop("+#"),
              List.of(new VarArg(lid("t", 100 + i)), operand), INT, null),
          lb(pi, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(), acc)));
    }
    Closure ggClos = new Closure("reentrant", "none", List.of(s), List.of(lb(x1, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x1), new VarArg(s)), INT, null),
            lb(p, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new App(p, List.of())))),
        INT, false);
    Closure bigClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(g, LIFTED), lb(x, INT)),
        new LetE(false, false, stages, acc), INT, false);
    Closure entryClos = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, INT), lb(v, INT)),
        new LetE(false, false, List.of(new Bind(lb(gg, LIFTED), ggClos)),
            new App(big, List.of(new VarArg(gg), new VarArg(v)))),
        INT, false);
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(tb(big, INT), bigClos))),
            new BindGroup(false, List.of(new Bind(tb(entry, INT), entryClos)))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // -------------------------------------------------------------- helpers

  /** Every bound key (binders, formals, case binders, alt binders). */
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
          for (Binder fa : c.args()) {
            out.add(fa.id().key());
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

  /** Every {@code App} target key in the document, in order. */
  private static List<String> funTargets(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure c) {
            funTargetsExpr(c.body(), out);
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

  /** Names of synthesized (non-exported) top-level closures. */
  private static List<String> cloneNames(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (!b.binder().exported() && b.rhs() instanceof Closure) {
            out.add(b.binder().id().name());
          }
        }
      }
    }
    return out;
  }

  /** True when a recursive group holds a synthesized clone. */
  private static boolean hasRecClone(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb && gb.rec()) {
        for (Bind b : gb.binds()) {
          if (b.rhs() instanceof Closure
              && b.binder().id().name().contains("$hofspec")) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static long stat(OptCtx ctx, String rule) {
    return ctx.statsFor(KnownHofSpecializePass.NAME).counters()
        .getOrDefault(rule, 0L);
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: the recursive lambda-threading loop specializes to a
   * directly self-recursive clone. Pre-fix the beta guards vetoed the
   * threaded function parameter, so no clone existed and the call stayed
   * generic; post-fix the self call threads to the clone, the staging
   * lambda drops, and pre/post execution agrees ({@code run 10 20 = 40}).
   */
  private static void regressionRecursiveLamLoop() {
    Doc pre = buildLoopDoc("HofLoopB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: regression registers the lambda argument",
        stat(ctx, "matched/lam-fun-arg") >= 1L,
        "matched=" + stat(ctx, "matched/lam-fun-arg"));
    check("b2: regression synthesizes the clone",
        stat(ctx, "rewrote/specialize-clone") >= 1L,
        "clones=" + stat(ctx, "rewrote/specialize-clone"));
    check("b2: regression rewrites through the lambda clone",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L,
        "rewrites=" + stat(ctx, "rewrote/apply-lam-clone"));
    List<String> clones =
        cloneNames(post).stream().filter(n -> n.contains("$hofspec")).toList();
    check("b2: regression lands exactly one clone", clones.size() == 1,
        "clones=" + cloneNames(post));
    check("b2: regression clone is self-recursive", hasRecClone(post),
        "no recursive clone group");
    check("b2: regression drops the consumed lambda",
        !boundKeys(post).contains(lid("gg", 14).key()), "staging lambda still bound");
    String loopKey = topId("main", "HofLoopB2", "loop").key();
    check("b2: regression leaves only the retained generic self call",
        countFunTargets(post, loopKey) == 1,
        "generic loop calls: " + funTargets(post));
    check("b2: regression threads self calls to the clone",
        clones.size() == 1 && countFunTargets(post,
            postCloneKey(post, clones.get(0))) == 2,
        "self-call threading missing");
    try {
      Compiled preC = compileDoc(pre, "HofLoopB2");
      Compiled postC = compileDoc(post, "HofLoopB2");
      checkLoader(preC, "b2-pre");
      checkLoader(postC, "b2-post");
      long preVal = runEntry(preC, "HofLoopB2", "run", 10L, 20L);
      long postVal = runEntry(postC, "HofLoopB2", "run", 10L, 20L);
      check("b2: pre-pipeline executes", preVal == 40L, "got " + preVal);
      check("b2: post-pipeline executes", postVal == 40L, "got " + postVal);
      check("b2: pre/post agree", preVal == postVal, "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("b2: end-to-end exec", false, String.valueOf(e));
    }
  }

  /** Top-level key of the clone named {@code name} in {@code doc}. */
  private static String postCloneKey(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup gb) {
        for (Bind b : gb.binds()) {
          if (b.binder().id().name().equals(name)) {
            return b.binder().id().key();
          }
        }
      }
    }
    return name;
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive ({@code +}): a single-formal HOF fully mapped by a capturing
   * lambda now clones (previously refused as a would-be thunk), with
   * byte-identical execution ({@code entry 10 = 15}).
   */
  private static void positiveSingleFormalFullMap() {
    Doc pre = buildApply1Doc("HofApply1B2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: single-formal full map registers",
        stat(ctx, "matched/lam-fun-arg") >= 1L, "no lam match");
    check("b2: single-formal full map clones",
        stat(ctx, "rewrote/specialize-clone") >= 1L, "no clone");
    check("b2: single-formal full map rewrites",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L, "no rewrite");
    check("b2: single-formal clone is non-recursive", !hasRecClone(post),
        "unexpected recursive clone");
    try {
      Compiled preC = compileDoc(pre, "HofApply1B2");
      Compiled postC = compileDoc(post, "HofApply1B2");
      checkLoader(preC, "b2a-pre");
      checkLoader(postC, "b2a-post");
      long preVal = runEntry(preC, "HofApply1B2", "entry", 10L);
      long postVal = runEntry(postC, "HofApply1B2", "entry", 10L);
      check("b2: single-formal pre executes", preVal == 15L, "got " + preVal);
      check("b2: single-formal post executes", postVal == 15L, "got " + postVal);
      check("b2: single-formal pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("b2: single-formal exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a staged PAP multi-argument call completes to a
   * saturated direct call with byte-identical execution
   * ({@code entry 1 2 3 = 6}).
   */
  private static void positiveStagedPapMultiArg() {
    Doc pre = buildPapDoc("HofPapB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: staged PAP registers",
        stat(ctx, "matched/pap-fun-arg") >= 1L, "no pap match");
    check("b2: staged PAP completes",
        stat(ctx, "rewrote/apply-pap-clone") >= 1L, "no pap rewrite");
    check("b2: staged PAP drops the staging closure",
        !boundKeys(post).contains(lid("p", 9).key()), "staging PAP still bound");
    try {
      Compiled preC = compileDoc(pre, "HofPapB2");
      Compiled postC = compileDoc(post, "HofPapB2");
      checkLoader(preC, "b2p-pre");
      checkLoader(postC, "b2p-post");
      long preVal = runEntry(preC, "HofPapB2", "entry", 1L, 2L, 3L);
      long postVal = runEntry(postC, "HofPapB2", "entry", 1L, 2L, 3L);
      check("b2: staged PAP pre executes", preVal == 6L, "got " + preVal);
      check("b2: staged PAP post executes", postVal == 6L, "got " + postVal);
      check("b2: staged PAP pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("b2: staged PAP exec", false, String.valueOf(e));
    }
  }

  /**
   * Positive ({@code +}): a recursive worker with a nested known
   * combinator and a case-bound capture specializes through the box
   * fallback, with byte-identical execution ({@code run2 10 20 = 90}).
   */
  private static void positiveNestedKnownCombinator() {
    Doc pre = buildLoop2Doc("HofLoop2B2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: nested worker specializes",
        stat(ctx, "rewrote/specialize-clone") >= 1L, "no clone");
    check("b2: nested worker rewrites the lambda position",
        stat(ctx, "rewrote/apply-lam-clone") >= 1L, "no lam rewrite");
    check("b2: nested worker clone is self-recursive", hasRecClone(post),
        "no recursive clone group");
    try {
      Compiled preC = compileDoc(pre, "HofLoop2B2");
      Compiled postC = compileDoc(post, "HofLoop2B2");
      checkLoader(preC, "b2n-pre");
      checkLoader(postC, "b2n-post");
      long preVal = runEntry(preC, "HofLoop2B2", "run2", 10L, 20L);
      long postVal = runEntry(postC, "HofLoop2B2", "run2", 10L, 20L);
      check("b2: nested worker pre executes", preVal == 90L, "got " + preVal);
      check("b2: nested worker post executes", postVal == 90L, "got " + postVal);
      check("b2: nested worker pre/post agree", preVal == postVal,
          "pre=" + preVal + " post=" + postVal);
    } catch (Throwable e) {
      check("b2: nested worker exec", false, String.valueOf(e));
    }
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative ({@code -}): a recursive unknown callee is not a
   * specialization argument; the document is unchanged.
   */
  private static void negativeRecursiveUnknownCallee() {
    Doc pre = buildRecUnknownDoc("HofNegRecB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: recursive unknown callee declines", post == pre,
        "unknown callee specialized");
  }

  /**
   * Negative ({@code -}): an escaping function stored into a constructor
   * vetoes specialization; the document is unchanged.
   */
  private static void negativeEscapingFunctionKept() {
    Doc pre = buildEscapeDoc("HofNegEscB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: escaping function declines", post == pre,
        "escaping function specialized");
  }

  /**
   * Negative ({@code -}): a saturated staging closure is a value, not a
   * function; the dynamic-shaped PAP call stays generic.
   */
  private static void negativeSaturatedPapKept() {
    Doc pre = buildSaturatedPapDoc("HofNegPapB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: saturated PAP declines", post == pre,
        "saturated PAP specialized");
  }

  /**
   * Negative ({@code -}): nine free call sites exceed the per-formal
   * call-site budget, so the HOF stays generic and the document is
   * unchanged.
   */
  private static void negativeManySitesKept() {
    Doc pre = buildManySitesDoc("HofNegSitesB2");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, KnownHofSpecializePass.NAME, ctx);
    JstgVerify.verify(post);
    check("b2: over-budget body declines", post == pre,
        "over-budget body specialized");
  }

  /**
   * Negative ({@code -}): {@code "none"} ({@code -O0}) returns the
   * document unchanged.
   */
  private static void negativeNoneIsIdentity() {
    Doc pre = buildLoopDoc("HofLoopNoneB2");
    Doc post = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("b2: none is identity", post == pre, "none rewrote a document");
  }

  /** The pass resolves by name for specs and harnesses. */
  private static void testForNameWired() {
    try {
      JstgPass got = JstgOpt.forName(KnownHofSpecializePass.NAME);
      check("b2: forName resolves", got instanceof KnownHofSpecializePass,
          String.valueOf(got));
    } catch (Throwable e) {
      check("b2: forName resolves", false, String.valueOf(e));
    }
    check("b2: pass name is known-hof-specialize",
        KnownHofSpecializePass.NAME.equals("known-hof-specialize"),
        KnownHofSpecializePass.NAME);
  }

  // --------------------------------------------------------------- harness

  private record Compiled(Codegen cg, byte[] bytes, java.util.List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String module) throws Exception {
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

  private static long runEntry(
      Compiled caller, String module, String entry, long... args)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, args.length,
        java.util.Collections.nCopies(args.length, "int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < args.length; i++) {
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
