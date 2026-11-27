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
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Batch 43 Slot 1B check for {@link PeepholeLicmPass} rule
 * {@code case-var-alias-fold}: a single-{@code default}-arm {@code prim}
 * case over a bare unboxed variable is an alias bind and folds to the body
 * with the case binder replaced by the scrutinee variable.
 *
 * <p>Positive fixtures build the redundant re-scrutiny towers GHC's
 * divisor-guard and unboxing towers leave behind (nested {@code case v of w
 * { default -> case w of w1 { default -> ... } }}): the real pass must fold
 * every level in one traversal (bottom-up), the post tree must verify, load,
 * and execute identically to the pre tree, and a re-run must find nothing
 * left to fold. Word# and binder-unused spellings prove the rule keys on
 * representation shape, not on names or literals.
 *
 * <p>Negative fixtures assert the rule stays silent where folding would be
 * wrong or duplicate work: a boxed ({@code alg}) scrutinee (forcing it has
 * strictness effects), a two-arm guard, a primop scrutinee (substituting it
 * would recompute), and a single non-default arm. Every negative tree still
 * verifies before and after the pass, and the primop fixture executes
 * identically pre/post.
 */
public final class Wave43AliasFoldCheck {
  private Wave43AliasFoldCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    testNestedIntTower();
    testWordSingleTower();
    testUnusedBinderTower();
    testNegativeShapes();
    System.out.println("Wave43AliasFoldCheck PASSED (" + passed + " checks)");
  }

  private static long rewrites(OptCtx ctx, String rule) {
    return ctx.statsFor(PeepholeLicmPass.NAME).counters().getOrDefault("rewrote/" + rule, 0L);
  }

  /**
   * Nested {@code Int#} alias tower collapsing to one primop application.
   *
   * <p>{@code runA x = case x of w { default -> case w of w1 { default ->
   * w1 +# 1 } }} folds bottom-up: the inner alias folds first, then the
   * outer, for exactly 2 {@code case-var-alias-fold} rewrites in a single
   * traversal. Post executes {@code x +# 1} directly.
   */
  private static void testNestedIntTower() throws Exception {
    Doc pre = buildTowerDoc("W43AliasInt", false, false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w43-int-tower-fired", rewrites(ctx, "case-var-alias-fold") == 2,
        "expected exactly 2 case-var-alias-fold rewrites, got "
            + rewrites(ctx, "case-var-alias-fold"));
    // The tower is fully collapsed: a second traversal finds nothing left.
    OptCtx ctx2 = new OptCtx(true, 4);
    JstgOpt.run(post, PeepholeLicmPass.NAME, ctx2);
    check("w43-int-idempotent", rewrites(ctx2, "case-var-alias-fold") == 0,
        "post tree must hold no further alias fold, got "
            + rewrites(ctx2, "case-var-alias-fold"));

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "int-post");
    RunResult preRes = runEntry1(preC, pre.module(), "runA", 41L, 1_000_000);
    RunResult postRes = runEntry1(postC, post.module(), "runA", 41L, 1_000_000);
    check("w43-int-exec", preRes.value() == 42L && postRes.value() == 42L,
        "alias tower must compute x+1: pre=" + preRes.value()
            + " post=" + postRes.value());
  }

  /**
   * Single {@code Word#} alias tower: {@code runW x = case x of w
   * { default -> w plusWord# 1 }} folds once and executes identically.
   */
  private static void testWordSingleTower() throws Exception {
    Doc pre = buildTowerDoc("W43AliasWord", true, false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w43-word-fired", rewrites(ctx, "case-var-alias-fold") == 1,
        "expected exactly 1 case-var-alias-fold rewrite on Word#, got "
            + rewrites(ctx, "case-var-alias-fold"));
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "word-post");
    RunResult preRes = runEntry1(preC, pre.module(), "runW", 99L, 1_000_000, "word");
    RunResult postRes = runEntry1(postC, post.module(), "runW", 99L, 1_000_000, "word");
    check("w43-word-exec", preRes.value() == 100L && postRes.value() == 100L,
        "word alias tower must compute x+1: pre=" + preRes.value()
            + " post=" + postRes.value());
  }

  /**
   * Binder-unused tower: {@code runU x = case x of w { default -> 3 +# 4 }}
   * folds to the constant even though the body never mentions the binder.
   * A bare unboxed variable is always evaluated, so dropping the redundant
   * case changes no strictness and duplicates no work.
   */
  private static void testUnusedBinderTower() throws Exception {
    Doc pre = buildTowerDoc("W43AliasUnused", false, true);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("w43-unused-fired", rewrites(ctx, "case-var-alias-fold") == 1,
        "expected exactly 1 case-var-alias-fold rewrite for the unused binder, got "
            + rewrites(ctx, "case-var-alias-fold"));
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(postC, "unused-post");
    RunResult preRes = runEntry1(preC, pre.module(), "runU", 5L, 1_000_000);
    RunResult postRes = runEntry1(postC, post.module(), "runU", 5L, 1_000_000);
    check("w43-unused-exec", preRes.value() == 7L && postRes.value() == 7L,
        "unused-binder tower must compute 7: pre=" + preRes.value()
            + " post=" + postRes.value());
  }

  /**
   * Negative fixtures: shapes the rule must refuse.
   *
   * <ul>
   *   <li>{@code alg-boxed}: the scrutinee is a lifted box ({@code alg}
   *       alternative type) — forcing it has strictness effects;</li>
   *   <li>{@code two-arm}: a literal arm plus a default arm is a real
   *       discriminant, not an alias;</li>
   *   <li>{@code primop-scrut}: the scrutinee is a primop application —
   *       substituting it into the body would recompute work;</li>
   *   <li>{@code lit-arm}: a single non-default arm still discriminates.</li>
   * </ul>
   */
  private static void testNegativeShapes() throws Exception {
    String[] names = {"alg-boxed", "two-arm", "primop-scrut", "lit-arm"};
    for (String name : names) {
      Doc neg = buildNegativeDoc(name);
      JstgVerify.verify(neg);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(neg, PeepholeLicmPass.NAME, ctx);
      JstgVerify.verify(post);
      check("w43-neg-no-alias-" + name, rewrites(ctx, "case-var-alias-fold") == 0,
          "case-var-alias-fold must stay silent on " + name);
    }
    // The refused primop tree still computes: pre/post executions agree.
    Doc primop = buildNegativeDoc("primop-scrut");
    Compiled preC = compileDoc(primop);
    Doc primopPost = JstgOpt.run(primop, PeepholeLicmPass.NAME, new OptCtx(true, 4));
    Compiled postC = compileDoc(primopPost);
    checkLoader(preC, "neg-primop-pre");
    checkLoader(postC, "neg-primop-post");
    RunResult preRes = runEntry1(preC, primop.module(), "runNeg", 10L, 1_000_000);
    RunResult postRes = runEntry1(postC, primopPost.module(), "runNeg", 10L, 1_000_000);
    check("w43-neg-primop-exec", preRes.value() == 13L && postRes.value() == 13L,
        "refused primop tree must compute (x+1)+2: pre=" + preRes.value()
            + " post=" + postRes.value());
  }

  /**
   * Tower fixture: {@code entry x = case x of w { default -> BODY }} where
   * BODY is either the nested alias tower (Int# default), the single Word#
   * step, or the binder-ignoring constant.
   */
  private static Doc buildTowerDoc(String mod, boolean word, boolean unused) {
    List<Rep> scalar = word ? WORD : INT;
    String plusOp = word ? "plusWord#" : "+#";
    String litTy = word ? "word" : "int";
    String entry = unused ? "runU" : (word ? "runW" : "runA");
    AltType scalarAlt = new AltType("prim", 0, null, scalar.get(0));

    Ident x = lid("x", 1);
    Ident w = lid("w", 2);

    Expr body;
    if (unused) {
      body = new OpE(primop("+#"),
          List.of(new LitArg(numLit("int", "3")), new LitArg(numLit("int", "4"))),
          INT, null);
    } else if (word) {
      body = new OpE(primop(plusOp),
          List.of(new VarArg(w), new LitArg(numLit(litTy, "1"))), scalar, null);
    } else {
      Ident w1 = lid("w1", 3);
      body = new CaseE(new App(w, List.of()), new Binder(w1, scalar, false), scalarAlt,
          List.of(new Alt("default", null, null, List.of(),
              new OpE(primop(plusOp),
                  List.of(new VarArg(w1), new LitArg(numLit(litTy, "1"))), scalar, null))));
    }
    Expr tower = new CaseE(new App(x, List.of()), new Binder(w, scalar, false), scalarAlt,
        List.of(new Alt("default", null, null, List.of(), body)));
    Bind top = new Bind(topBinder("w43", mod, entry, scalar),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, scalar, false)),
            tower, scalar, false));
    return new Doc("w43", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  private static Doc buildNegativeDoc(String name) {
    String mod = "W43Neg" + name.replace("-", "");
    Ident x = lid("x", 1);
    Ident w = lid("w", 2);
    Expr tower;
    String entry = "runNeg";
    switch (name) {
      case "alg-boxed" -> {
        // Boxed scrutinee through a local closure parameter (unknown
        // constructor, so case-con-fold stays silent too): forcing the box
        // has strictness effects, so only unboxed guards alias-fold.
        Ident boxCon = conIdent(mod, "Box");
        Ident boxTy = tyconIdent(mod, "BoxTy");
        Map<String, Constructor> cons = new LinkedHashMap<>();
        cons.put(boxCon.key(), new Constructor(boxCon, boxTy, 1, 1, INT, null));
        Map<String, TyConEntry> tycons = new LinkedHashMap<>();
        tycons.put(boxTy.key(), new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
        AltType boxAlt = new AltType("alg", 0, boxTy, null);
        Ident go = lid("go", 5);
        Ident bxVal = lid("bxVal", 6);
        Expr rhs = new OpE(primop("+#"),
            List.of(new VarArg(x), new LitArg(numLit("int", "1"))), INT, null);
        Expr boxCase = new CaseE(new App(bxVal, List.of()),
            new Binder(w, List.of(Rep.LIFTED), false),
            boxAlt, List.of(new Alt("default", null, null, List.of(), rhs)));
        Closure goCl = new Closure("reentrant", "none", List.of(x),
            List.of(new Binder(bxVal, List.of(Rep.LIFTED), false)),
            boxCase, INT, false);
        Ident bx = lid("bx", 4);
        tower = new LetE(false, false,
            List.of(new Bind(new Binder(go, INT, false), goCl),
                new Bind(new Binder(bx, List.of(Rep.LIFTED), false),
                    new ghcjvm.compiler.Jstg.ConRhs("none", boxCon,
                        List.of(new VarArg(x)), List.of()))),
            new App(go, List.of(new VarArg(bx))));
        return finishDoc(mod, cons, tycons, entry, x, tower, INT);
      }
      case "two-arm" -> {
        Expr arm = new OpE(primop("+#"),
            List.of(new VarArg(x), new LitArg(numLit("int", "1"))), INT, null);
        tower = new CaseE(new App(x, List.of()), new Binder(w, INT, false), primAlt(),
            List.of(
                new Alt("lit", null, numLit("int", "1"), List.of(), arm),
                new Alt("default", null, null, List.of(), arm)));
      }
      case "primop-scrut" -> {
        Expr scrut = new OpE(primop("+#"),
            List.of(new VarArg(x), new LitArg(numLit("int", "1"))), INT, null);
        Expr rhs = new OpE(primop("+#"),
            List.of(new VarArg(w), new LitArg(numLit("int", "2"))), INT, null);
        tower = new CaseE(scrut, new Binder(w, INT, false), primAlt(),
            List.of(new Alt("default", null, null, List.of(), rhs)));
      }
      case "lit-arm" -> {
        Expr rhs = new OpE(primop("+#"),
            List.of(new VarArg(x), new LitArg(numLit("int", "1"))), INT, null);
        tower = new CaseE(new App(x, List.of()), new Binder(w, INT, false), primAlt(),
            List.of(new Alt("lit", null, numLit("int", "7"), List.of(), rhs)));
      }
      default -> throw new IllegalArgumentException("unknown negative: " + name);
    }
    return finishDoc(mod, Map.of(), Map.of(), entry, x, tower, INT);
  }

  private static Doc finishDoc(String mod, Map<String, Constructor> cons,
      Map<String, TyConEntry> tycons, String entry, Ident x, Expr body, List<Rep> scalar) {
    Bind top = new Bind(topBinder("w43", mod, entry, scalar),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(x, scalar, false)),
            body, scalar, false));
    return new Doc("w43", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}
  private record RunResult(long value, long fuelUsed, long yields) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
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

  private static RunResult runEntry1(
      Compiled c, String module, String entry, long arg0, int fuel) throws Exception {
    return runEntry1(c, module, entry, arg0, fuel, "int");
  }

  private static RunResult runEntry1(
      Compiled c, String module, String entry, long arg0, int fuel,
      String scalarTy) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 1, List.of(scalarTy),
        List.of(scalarTy));
    Fiber f = new Fiber(fuel, 1 << 20, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new RunResult(f.w[0], (long) fuel - f.fuel, f.yields);
  }

  private static Ident gid(String unit, String module, String name) {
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

  private static Binder topBinder(String unit, String module, String name, List<Rep> reps) {
    return new Binder(gid(unit, module, name), reps, true);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "w43");
    return new Ident(Json.render(m), "constructor", "w43", module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", "w43");
    return new Ident(Json.render(m), "tycon", "w43", module, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit numLit(String type, String value) {
    return new Lit("number", type, value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }
}
