// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Json;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * W20-6 compiler check (TODO.md line 111): {@link PapCoalesce} fuses
 * single-use staged unknown applications ({@code let p1 = App(f, args1) in
 * App(p1, args2)} into {@code App(f, args1 ++ args2)}) and refuses every
 * shape where fusion would change semantics.
 */
public final class Wave20PapCoalesceCheck {
  private Wave20PapCoalesceCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave20PapCoalesceCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) {
    basicFuse();
    chainFuse();
    orderPreserved();
    multiUseRefused();
    knownFunRefused();
    recursiveRefused();
    nonThunkRefused();
    exportedRefused();
    nonAppBodyRefused();
    multiBindRefused();
    deepSpineBounded();
    identityWhenUnchanged();
    System.out.println("wave20-pap-coalesce " + checks);
  }

  // ------------------------------------------------------------ AST builders

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Binder binder(String name) {
    return new Binder(lid(name), List.of(Rep.LIFTED), false);
  }

  private static VarArg var(String name) {
    return new VarArg(lid(name));
  }

  private static App app(String fun, String... args) {
    List<Arg> as = new ArrayList<>();
    for (String a : args) {
      as.add(var(a));
    }
    return new App(lid(fun), List.copyOf(as));
  }

  private static LetE stagedLet(String p1, String fun, List<String> innerArgs, Expr body) {
    List<Arg> as = new ArrayList<>();
    for (String a : innerArgs) {
      as.add(var(a));
    }
    Closure thunk =
        new Closure("updatable", "none", List.of(), List.of(), new App(lid(fun), List.copyOf(as)),
            List.of(Rep.LIFTED), false);
    return new LetE(true, false, List.of(new Bind(binder(p1), thunk)), body);
  }

  // ------------------------------------------------------------------ cases

  /** The basic shape fuses into one multi-argument application. */
  private static void basicFuse() {
    LetE let = stagedLet("p1", "f", List.of("a"), app("p1", "b"));
    Expr fused = PapCoalesce.coalesceLets(let, key -> false);
    check("w20-fuse-basic", fused instanceof App a
        && a.fun().key().equals(lid("f").key())
        && a.args().size() == 2
        && ((VarArg) a.args().get(0)).id().key().equals(lid("a").key())
        && ((VarArg) a.args().get(1)).id().key().equals(lid("b").key()));
  }

  /** A three-step chain collapses bottom-up into one application. */
  private static void chainFuse() {
    LetE inner = stagedLet("p2", "p1", List.of("b"), app("p2", "c"));
    LetE outer = stagedLet("p1", "f", List.of("a"), inner);
    Expr fused = PapCoalesce.coalesceLets(outer, key -> false);
    check("w20-fuse-chain", fused instanceof App a
        && a.fun().key().equals(lid("f").key())
        && a.args().size() == 3
        && ((VarArg) a.args().get(2)).id().key().equals(lid("c").key()));
  }

  /** Argument order is inner-then-outer (application order). */
  private static void orderPreserved() {
    LetE let = stagedLet("p1", "f", List.of("a", "b"), app("p1", "c", "d"));
    Expr fused = PapCoalesce.coalesceLets(let, key -> false);
    List<String> got = new ArrayList<>();
    if (fused instanceof App a) {
      for (Arg x : a.args()) {
        got.add(((VarArg) x).id().key());
      }
    }
    List<String> want =
        List.of(lid("a").key(), lid("b").key(), lid("c").key(), lid("d").key());
    check("w20-fuse-order", got.equals(want));
  }

  /** A second use of the binder blocks fusion. */
  private static void multiUseRefused() {
    // Body applies p1 twice: callee use plus an argument use.
    App body = new App(lid("p1"), List.of(var("p1"), var("b")));
    LetE let = stagedLet("p1", "f", List.of("a"), body);
    check("w20-refuse-multiuse", PapCoalesce.coalesceLets(let, key -> false) == let);
  }

  /** Fixed-arity callees keep their exact-arity calls. */
  private static void knownFunRefused() {
    LetE let = stagedLet("p1", "f", List.of("a"), app("p1", "b"));
    Expr fused = PapCoalesce.coalesceLets(let, key -> key.equals(lid("f").key()));
    check("w20-refuse-knownfun", fused == let);
  }

  /** Recursive groups never fuse. */
  private static void recursiveRefused() {
    LetE nonRec = stagedLet("p1", "f", List.of("a"), app("p1", "b"));
    LetE rec = new LetE(true, true, nonRec.binds(), nonRec.body());
    check("w20-refuse-rec", PapCoalesce.coalesceLets(rec, key -> false) == rec);
  }

  /** Non-thunk right-hand sides (constructors, lambdas) never fuse. */
  private static void nonThunkRefused() {
    Ident con = lid("MkPair");
    ConRhs conRhs = new ConRhs("none", con, List.of(var("a")), List.of());
    LetE conLet = new LetE(true, false, List.of(new Bind(binder("p1"), conRhs)), app("p1", "b"));
    check("w20-refuse-conrhs", PapCoalesce.coalesceLets(conLet, key -> false) == conLet);
    Closure lam = new Closure("reentrant", "none", List.of(), List.of(binder("x")),
        app("f", "x"), List.of(Rep.LIFTED), false);
    LetE lamLet = new LetE(true, false, List.of(new Bind(binder("p1"), lam)), app("p1", "b"));
    check("w20-refuse-lambda", PapCoalesce.coalesceLets(lamLet, key -> false) == lamLet);
  }

  /** Exported binders must keep their closure. */
  private static void exportedRefused() {
    LetE nonRec = stagedLet("p1", "f", List.of("a"), app("p1", "b"));
    Bind exported =
        new Bind(new Binder(nonRec.binds().get(0).binder().id(), List.of(Rep.LIFTED), true),
            nonRec.binds().get(0).rhs());
    LetE exp = new LetE(true, false, List.of(exported), nonRec.body());
    check("w20-refuse-exported", PapCoalesce.coalesceLets(exp, key -> false) == exp);
  }

  /** Bodies that are not a direct application stay put (cases, literals). */
  private static void nonAppBodyRefused() {
    CaseE body = new CaseE(app("p1", "b"), binder("w"),
        new AltType("multi", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(),
            new App(lid("f"), List.of()))));
    LetE let = stagedLet("p1", "f", List.of("a"), body);
    check("w20-refuse-casebody", PapCoalesce.coalesceLets(let, key -> false) == let);
    LetE litBody = stagedLet("p1", "f", List.of("a"),
        new LitE(new Lit("number", "int", "1", null, null, null, null, null)));
    check("w20-refuse-litbody", PapCoalesce.coalesceLets(litBody, key -> false) == litBody);
  }

  /** Multi-binding groups are untouched. */
  private static void multiBindRefused() {
    LetE one = stagedLet("p1", "f", List.of("a"), app("p1", "b"));
    LetE two = stagedLet("p2", "g", List.of("c"), app("p1", "b"));
    LetE multi =
        new LetE(true, false, List.of(one.binds().get(0), two.binds().get(0)), one.body());
    check("w20-refuse-multibind", PapCoalesce.coalesceLets(multi, key -> false) == multi);
  }

  /** Spine fusion is bounded: very deep chains keep their shape. */
  private static void deepSpineBounded() {
    Expr acc = app("p20", "z");
    for (int i = 20; i >= 1; i--) {
      acc = stagedLet("p" + i, i == 1 ? "f" : "p" + (i - 1), List.of("a" + i), acc);
    }
    // 20 nested single-lets exceed the spine bound: nothing fuses.
    check("w20-bound-deep", PapCoalesce.coalesceLets((LetE) acc, key -> false) == acc);
  }

  /** No fusion returns the identical object (no garbage, RegionEscape sees the same tree). */
  private static void identityWhenUnchanged() {
    LetE let = stagedLet("p1", "f", List.of("a"), app("q", "b"));
    check("w20-identity", PapCoalesce.coalesceLets(let, key -> false) == let);
  }
}
