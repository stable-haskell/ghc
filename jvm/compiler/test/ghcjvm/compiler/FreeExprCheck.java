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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Random;
import java.util.Set;

/**
 * Contract checks for {@link FreeExpr}: exact encounter-order semantics per
 * discriminator (ordered captures/args, Join/LocalFn overlap, empty-Join
 * precedence, inner-join suppression, case scope and sibling isolation,
 * repeated shadow keys, rec/nonrec/noEscape group scope, closure
 * arguments, ignored {@code Closure.free}, equal-key record identity, and
 * call independence), plus seeded small-tree equivalence against the
 * unchanged previous {@code Codegen} traversal.
 */
final class FreeExprCheck {
  private static int checks;
  private static int trees;

  private FreeExprCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  // ============================================================== builders

  private static Ident lid(String key) {
    return new Ident(key, "value", null, null, "var", key, null, 0);
  }

  private static Ident lid(String key, String name, int ord) {
    return new Ident(key, "value", null, null, "var", name, null, ord);
  }

  private static Ident gid(String key) {
    return new Ident(key, "value", "u", "M", "var", key, null, -1);
  }

  private static Binder binder(String key) {
    return new Binder(lid(key), List.of(Rep.LIFTED), false);
  }

  private static Arg v(String key) {
    return new VarArg(lid(key));
  }

  /** A bare variable use in expression position (a constructor application of one argument). */
  private static Expr e(String key) {
    return new ConE(gid("C"), List.of(new VarArg(lid(key))), List.of());
  }

  private static Expr app(String fun, Arg... args) {
    return new App(lid(fun), List.of(args));
  }

  private static Expr appId(Ident fun, Arg... args) {
    return new App(fun, List.of(args));
  }

  private static final Lit LIT = new Lit("number", "Int", "0", null, null, List.of(), null, null);

  private static final AltType ALT_T = new AltType("poly", 0, gid("tc"), Rep.LIFTED);

  private static Alt alt(List<Binder> binders, Expr rhs) {
    return new Alt("d", gid("C"), LIT, binders, rhs);
  }

  private static Expr caseOf(Expr scrut, String binder, Alt... alts) {
    return new CaseE(scrut, binder(binder), ALT_T, List.of(alts));
  }

  private static Expr litE() {
    return new LitE(LIT);
  }

  private static Bind closureBind(String key, List<String> args, Expr body, List<Ident> free) {
    List<Binder> as = new ArrayList<>();
    for (String a : args) {
      as.add(binder(a));
    }
    return new Bind(binder(key), new Closure("reenter", "", free, as, body, List.of(), false));
  }

  private static Bind conBind(String key, Arg... args) {
    return new Bind(binder(key), new ConRhs("", gid("C"), List.of(args), List.of()));
  }

  private static Expr letOf(boolean noEscape, boolean rec, List<Bind> binds, Expr body) {
    return new LetE(noEscape, rec, binds, body);
  }

  private static Codegen.Join join(List<Ident> free) {
    return new Codegen.Join(1, List.of(), free, false);
  }

  private static Codegen.LocalFn localFn(List<Ident> lifted) {
    return new Codegen.LocalFn(2, List.of(), lifted, false);
  }

  private static String fmt(Ident id) {
    return id.key() + "/" + id.name() + "#" + id.ord();
  }

  private static String fmtAll(List<Ident> ids) {
    List<String> parts = new ArrayList<>();
    for (Ident id : ids) {
      parts.add(fmt(id));
    }
    return parts.toString();
  }

  // ============================================================ old walker

  private static final java.lang.reflect.Method OLD;

  static {
    try {
      OLD =
          Codegen.class.getDeclaredMethod(
              "freeExpr", Expr.class, Codegen.Method.class, Set.class);
      OLD.setAccessible(true);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  private record OldRunner(Codegen codegen, Codegen.Method method) {}

  private static OldRunner oldRunner(
      Map<String, Codegen.Join> joins, Map<String, Codegen.LocalFn> fns) {
    Doc doc =
        new Doc("u", "M", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
            new Interface("h", Map.of()));
    Codegen cg = new Codegen(new Admission(Map.of()), doc, Map.of());
    return new OldRunner(cg, cg.new Method(null, joins, fns, LocalFunctions.NONE));
  }

  @SuppressWarnings("unchecked")
  private static List<Ident> oldWalk(
      OldRunner r, Expr e, Set<String> innerJoins) {
    try {
      return new ArrayList<>((Set<Ident>) OLD.invoke(r.codegen(), e, r.method(), innerJoins));
    } catch (java.lang.reflect.InvocationTargetException t) {
      throw new AssertionError("old walker threw", t.getCause());
    } catch (ReflectiveOperationException re) {
      throw new AssertionError("old walker reflect", re);
    }
  }

  /**
   * Pins the exact encounter-order output and agrees with the unchanged
   * previous traversal on the same inputs.
   */
  private static void expect(
      String name,
      List<Ident> expected,
      Expr e,
      Set<String> innerJoins,
      Map<String, Codegen.Join> joins,
      Map<String, Codegen.LocalFn> fns) {
    List<Ident> got = new ArrayList<>(FreeExpr.collect(e, innerJoins, joins, fns));
    check(name + " exact, want " + fmtAll(expected) + " got " + fmtAll(got), got.equals(expected));
    List<Ident> old = oldWalk(oldRunner(joins, fns), e, innerJoins);
    check(name + " matches old walker, new " + fmtAll(got) + " old " + fmtAll(old),
        old.equals(got));
  }

  private static void expect(String name, List<Ident> expected, Expr e) {
    expect(name, expected, e, Set.of(), Map.of(), Map.of());
  }

  private static void expect(String name, List<Ident> expected, Expr e, Set<String> innerJoins) {
    expect(name, expected, e, innerJoins, Map.of(), Map.of());
  }

  // ========================================================= discriminators

  private static void appOrder() {
    Map<String, Codegen.Join> joins = Map.of("j", join(List.of(lid("k1"), lid("k2"))));
    expect("join captures before args", List.of(lid("k1"), lid("k2"), lid("a1"), lid("a2")),
        app("j", v("a1"), v("a2")), Set.of(), joins, Map.of());
    Map<String, Codegen.LocalFn> fns = Map.of("g", localFn(List.of(lid("l1"))));
    expect("lifted before args", List.of(lid("l1"), lid("a1")),
        app("g", v("a1")), Set.of(), Map.of(), fns);
    expect("plain local fun then args", List.of(lid("f"), lid("a1")), app("f", v("a1")));
    expect("nonlocal fun ignored", List.of(lid("a1")), appId(gid("G"), v("a1")));
    Map<String, Codegen.Join> capG =
        Map.of("j", join(List.of(gid("G"), lid("k1"))));
    expect("nonlocal capture kept", List.of(gid("G"), lid("k1")),
        app("j"), Set.of(), capG, Map.of());
    Expr scoped =
        caseOf(litE(), "k1", alt(List.of(), app("j", v("a1"))));
    expect("capture under binder suppressed", List.of(lid("k2"), lid("a1")),
        scoped, Set.of(), joins, Map.of());
  }

  private static void overlap() {
    Map<String, Codegen.Join> joins = Map.of("h", join(List.of(lid("j1"))));
    Map<String, Codegen.LocalFn> fns = Map.of("h", localFn(List.of(lid("n1"))));
    expect("join wins over localfn", List.of(lid("j1")), app("h"), Set.of(), joins, fns);
    Map<String, Codegen.Join> empty = Map.of("h", join(List.of()));
    expect("empty join wins over localfn", List.of(), app("h"), Set.of(), empty, fns);
    expect("innerjoin suppresses both", List.of(), app("h"), Set.of("h"), joins, fns);
    expect("innerjoin suppresses unknown", List.of(), app("q"), Set.of("q"));
  }

  private static void caseScope() {
    expect("scrutinee before binder scope", List.of(lid("b"), lid("a")),
        caseOf(e("b"), "b", alt(List.of(), e("a"))));
    Expr sibling =
        caseOf(litE(), "c", alt(List.of(binder("p")), e("q")), alt(List.of(), e("p")));
    expect("sibling alt isolation", List.of(lid("q"), lid("p")), sibling);
    Expr shadow =
        caseOf(litE(), "x", alt(List.of(), caseOf(e("s"), "x", alt(List.of(), e("x")))));
    expect("repeated shadow keys", List.of(lid("s")), shadow);
    Expr restore =
        caseOf(litE(), "x",
            alt(List.of(), caseOf(litE(), "y", alt(List.of(binder("x")), e("x")))),
            alt(List.of(), e("x")));
    expect("shadow restore across siblings", List.of(), restore);
    Expr freeAfter =
        caseOf(caseOf(litE(), "x", alt(List.of(), e("x"))), "y", alt(List.of(), e("x")));
    expect("binder ends at case", List.of(lid("x")), freeAfter);
  }

  private static void letScope() {
    Expr rec =
        letOf(false, true,
            List.of(closureBind("f", List.of(), app("g"), List.of()),
                closureBind("g", List.of(), e("z"), List.of())),
            e("f"));
    expect("rec sibling suppressed", List.of(lid("z")), rec);
    Expr nonrec =
        letOf(false, false, List.of(conBind("a", v("b")), conBind("b")), e("w"));
    expect("nonrec sibling free", List.of(lid("b"), lid("w")), nonrec);
    Expr recCon =
        letOf(false, true, List.of(conBind("a", v("b")), conBind("b")), e("w"));
    expect("rec con sibling suppressed", List.of(lid("w")), recCon);
    Expr noesc =
        letOf(true, false, List.of(conBind("a", v("b")), conBind("b")), e("w"));
    expect("noescape rhs sees group", List.of(lid("w")), noesc);
    Expr selfRef =
        letOf(false, false, List.of(closureBind("f", List.of(), app("f"), List.of())), e("w"));
    expect("nonrec closure self innerjoin", List.of(lid("w")), selfRef);
    Expr noescApp =
        letOf(true, false, List.of(conBind("a")), app("a"));
    expect("noescape body innerjoin", List.of(), noescApp);
    Expr bodyBound =
        letOf(false, false, List.of(conBind("a")), app("a"));
    expect("nonclosure body bound", List.of(), bodyBound);
    Expr closureArgs =
        letOf(false, false,
            List.of(closureBind("f", List.of("p"), appId(lid("h"), v("p"), v("q")), List.of())),
            e("w"));
    expect("closure args own body", List.of(lid("h"), lid("q"), lid("w")), closureArgs);
    Expr argIsolation =
        letOf(false, false,
            List.of(closureBind("f", List.of("p"), e("p"), List.of()),
                closureBind("g", List.of(), e("p"), List.of())),
            litE());
    expect("closure arg sibling isolation", List.of(lid("p")), argIsolation);
    Expr ignoreFree =
        letOf(false, false,
            List.of(closureBind("f", List.of(), e("z"), List.of(lid("phantom")))), e("w"));
    expect("closure free ignored", List.of(lid("z"), lid("w")), ignoreFree);
    Expr ignoreFreeOnly =
        letOf(false, false,
            List.of(closureBind("f", List.of(), e("other"), List.of(lid("z")))), litE());
    expect("closure free not honored", List.of(lid("other")), ignoreFreeOnly);
  }

  private static void identity() {
    Ident x0 = lid("x", "x", 0);
    Ident x1 = lid("x", "x", 1);
    List<Ident> both =
        new ArrayList<>(FreeExpr.collect(appId(lid("h"), new VarArg(x0), new VarArg(x1)),
            Set.of(), Map.of(), Map.of()));
    check("equal key unequal ident both kept", both.equals(List.of(lid("h"), x0, x1)));
    List<Ident> dup =
        new ArrayList<>(FreeExpr.collect(appId(lid("h"), new VarArg(x0), new VarArg(x0)),
            Set.of(), Map.of(), Map.of()));
    check("identical dup collapses", dup.equals(List.of(lid("h"), x0)));
  }

  private static void independence() {
    Expr e = app("j", v("a"));
    Map<String, Codegen.Join> m1 = Map.of("j", join(List.of(lid("k1"))));
    Map<String, Codegen.Join> m2 = Map.of("j", join(List.of(lid("k2"))));
    List<Ident> first = new ArrayList<>(FreeExpr.collect(e, Set.of(), m1, Map.of()));
    List<Ident> second = new ArrayList<>(FreeExpr.collect(e, Set.of(), m2, Map.of()));
    List<Ident> again = new ArrayList<>(FreeExpr.collect(e, Set.of(), m1, Map.of()));
    check("changed maps change result",
        first.equals(List.of(lid("k1"), lid("a")))
            && second.equals(List.of(lid("k2"), lid("a"))));
    check("repeated call repeats", again.equals(first));
    Set<String> inner = new LinkedHashSet<>(Set.of("j"));
    FreeExpr.collect(e, inner, m1, Map.of());
    check("input innerjoins unmutated", inner.equals(Set.of("j")));
    check("no declared fields on FreeExpr", FreeExpr.class.getDeclaredFields().length == 0);
  }

  // ==================================================== seeded equivalence

  private static final String[] POOL = {"a", "b", "c", "d"};
  private static final long[] SEEDS = {0x0028L, 0x28A0L, 0xC0FFEE28L};
  private static final int TREES_PER_SEED = 1500;

  private static Ident poolId(Random r) {
    String key = POOL[r.nextInt(POOL.length)];
    if (r.nextInt(10) == 0) {
      return lid(key, key + "$" + r.nextInt(3), r.nextInt(3));
    }
    return lid(key);
  }

  private static List<Arg> genArgs(Random r, int n) {
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      args.add(r.nextInt(8) == 0 ? new VarArg(gid("G" + r.nextInt(2))) : new VarArg(poolId(r)));
    }
    return args;
  }

  private static List<Ident> genIdents(Random r, int n) {
    List<Ident> ids = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      ids.add(r.nextInt(8) == 0 ? gid("G" + r.nextInt(2)) : poolId(r));
    }
    return ids;
  }

  private static Expr genTree(Random r, int depth) {
    int n = depth <= 0 ? new int[] {0, 4, 5, 6}[r.nextInt(4)] : r.nextInt(7);
    return switch (n) {
      case 0 -> {
        Ident fun = r.nextInt(10) < 8 ? poolId(r) : gid("F" + r.nextInt(2));
        yield new App(fun, genArgs(r, r.nextInt(3)));
      }
      case 1 -> {
        List<Alt> alts = new ArrayList<>();
        int count = 1 + r.nextInt(2);
        for (int i = 0; i < count; i++) {
          List<Binder> binders = new ArrayList<>();
          for (int k = 0, m = r.nextInt(2); k < m; k++) {
            binders.add(new Binder(poolId(r), List.of(Rep.LIFTED), false));
          }
          alts.add(new Alt("d", gid("C"), LIT, binders, genTree(r, depth - 1)));
        }
        yield new CaseE(genTree(r, depth - 1),
            new Binder(poolId(r), List.of(Rep.LIFTED), false), ALT_T, alts);
      }
      case 2 -> {
        boolean noEscape = r.nextBoolean();
        boolean rec = r.nextBoolean();
        List<Bind> binds = new ArrayList<>();
        int count = 1 + r.nextInt(2);
        for (int i = 0; i < count; i++) {
          Binder binder = new Binder(poolId(r), List.of(Rep.LIFTED), false);
          if (r.nextBoolean()) {
            List<Binder> args = new ArrayList<>();
            for (int k = 0, m = r.nextInt(2); k < m; k++) {
              args.add(new Binder(poolId(r), List.of(Rep.LIFTED), false));
            }
            binds.add(new Bind(binder,
                new Closure("reenter", "", genIdents(r, r.nextInt(3)), args,
                    genTree(r, depth - 1), List.of(), false)));
          } else {
            binds.add(new Bind(binder,
                new ConRhs("", gid("C"), genArgs(r, r.nextInt(3)), List.of())));
          }
        }
        yield new LetE(noEscape, rec, binds, genTree(r, depth - 1));
      }
      case 3 -> new TickE("t" + r.nextInt(3), genTree(r, depth - 1));
      case 4 -> new ConE(gid("C"), genArgs(r, r.nextInt(3)), List.of());
      case 5 -> new OpE(new Op("primop", "p" + r.nextInt(2), null, null, null, null, null),
          genArgs(r, r.nextInt(3)), List.of(), gid("tc"));
      default -> new LitE(LIT);
    };
  }

  private static void seededEquivalence() {
    for (long seed : SEEDS) {
      Random r = new Random(seed);
      for (int t = 0; t < TREES_PER_SEED; t++) {
        Expr e = genTree(r, 4);
        java.util.HashMap<String, Codegen.Join> joins = new java.util.HashMap<>();
        java.util.HashMap<String, Codegen.LocalFn> fns = new java.util.HashMap<>();
        for (String key : POOL) {
          int roll = r.nextInt(6);
          if (roll < 2) {
            joins.put(key, join(genIdents(r, r.nextInt(3))));
          }
          if (roll == 0 || roll == 2 || roll == 4) {
            fns.put(key, localFn(genIdents(r, r.nextInt(3))));
          }
        }
        Set<String> inner = new java.util.HashSet<>();
        for (String key : POOL) {
          if (r.nextBoolean()) {
            inner.add(key);
          }
        }
        List<Ident> neu = new ArrayList<>(FreeExpr.collect(e, inner, joins, fns));
        List<Ident> old = oldWalk(oldRunner(joins, fns), e, inner);
        if (!old.equals(neu)) {
          throw new AssertionError(
              "seed " + seed + " tree " + t + " diverges: new " + fmtAll(neu)
                  + " old " + fmtAll(old));
        }
        trees++;
      }
      check("seed " + seed + " matches old walker", true);
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: FreeExprCheck");
    }
    appOrder();
    overlap();
    caseScope();
    letScope();
    identity();
    independence();
    seededEquivalence();
    System.out.println("FreeExprCheck PASS " + checks + " (trees=" + trees + ")");
  }
}
