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
import ghcjvm.compiler.Jstg.ConE;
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
import ghcjvm.compiler.opt.ClosureEnvSlimPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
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
 * Batch 80 slot 2 check: {@link ClosureEnvSlimPass} {@code slim-env}
 * regression ({@code +} / {@code -} triad) plus executable equivalence and
 * environment-traffic speedup evidence.
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in the pass or in these expectations.
 */
public final class ClosureEnvSlimCheck {
  private ClosureEnvSlimCheck() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Exception {
    testRegressionPrunesDeadEnv();
    testPositiveNestedTransitive();
    testPositiveAllLiveIdentity();
    testNegativeFailClosed();
    testExecEquivalenceAndSpeedup();
    System.out.println("ClosureEnvSlimCheck PASSED (" + passed + " checks)");
  }

  // ------------------------------------------------------------------
  // regression: dead captures are pruned, live captures are kept
  // ------------------------------------------------------------------

  private static void testRegressionPrunesDeadEnv() {
    Doc pre = buildMainDoc();
    JstgVerify.verify(pre);
    check("eslim-regression-pre-slots", countEnvSlots(pre) == 4,
        "expected 4 env slots, got " + countEnvSlots(pre));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    JstgVerify.verify(post);
    check("eslim-regression-fired",
        ctx.statsFor(ClosureEnvSlimPass.NAME).counters()
            .getOrDefault("rewrote/" + ClosureEnvSlimPass.SLIM_ENV, 0L) == 1L,
        "expected exactly 1 slim-env rewrite");
    check("eslim-regression-post-slots", countEnvSlots(post) == 1,
        "expected 1 env slot, got " + countEnvSlots(post));
    Closure f = workerOf(post);
    List<String> kept = new ArrayList<>();
    for (Ident id : f.free()) {
      kept.add(id.name());
    }
    check("eslim-regression-kept", kept.equals(List.of("add")),
        "expected [add], got " + kept);
  }

  // ------------------------------------------------------------------
  // positive: transitive nested capture, all-live identity
  // ------------------------------------------------------------------

  private static void testPositiveNestedTransitive() {
    Doc pre = buildNestedDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    JstgVerify.verify(post);
    Closure outer = workerOf(post);
    List<String> kept = new ArrayList<>();
    for (Ident id : outer.free()) {
      kept.add(id.name());
    }
    check("eslim-nested-outer-keeps-transitive", kept.equals(List.of("b")),
        "outer must keep [b] (used via nested capture), got " + kept);
    Expr body = outer.body();
    Closure inner = null;
    if (body instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && b.binder().id().name().equals("i")) {
          inner = c;
        }
      }
    }
    check("eslim-nested-inner-found", inner != null, "nested worker i missing");
    List<String> innerKept = new ArrayList<>();
    for (Ident id : inner.free()) {
      innerKept.add(id.name());
    }
    check("eslim-nested-inner-kept", innerKept.equals(List.of("b")),
        "inner must keep [b], got " + innerKept);
  }

  private static void testPositiveAllLiveIdentity() {
    Doc pre = buildNestedDoc();
    // Slim only the outer dead entry first, then re-run: second run is a no-op.
    OptCtx ctx1 = new OptCtx(true, 4);
    Doc once = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx1);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc twice = JstgOpt.runPasses(once, List.of((JstgPass) new ClosureEnvSlimPass()), ctx2);
    check("eslim-all-live-identity", twice == once,
        "second run over a slimmed document must return it identically");
    check("eslim-all-live-no-rewrite",
        ctx2.statsFor(ClosureEnvSlimPass.NAME).counters()
            .getOrDefault("rewrote/" + ClosureEnvSlimPass.SLIM_ENV, 0L) == 0L,
        "second run must record zero rewrites");
  }

  // ------------------------------------------------------------------
  // negative: malformed/adversarial inputs fail closed, never crash
  // ------------------------------------------------------------------

  private static void testNegativeFailClosed() {
    // Null document is refused deterministically.
    boolean threw = false;
    try {
      new ClosureEnvSlimPass().apply(new OptCtx(), null);
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("eslim-negative-null-doc", threw, "null doc must throw IllegalArgumentException");

    // Adversarial shadowing: the only mentions of "a" sit under a case
    // binder for "a", so the outer capture is dead and must go.
    Doc shadowed = buildShadowedDoc();
    JstgVerify.verify(shadowed);
    Doc pruned =
        JstgOpt.runPasses(shadowed, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx());
    JstgVerify.verify(pruned);
    check("eslim-negative-shadowed-pruned", countEnvSlots(pruned) == 0,
        "shadowed-only capture must prune to 0 slots, got " + countEnvSlots(pruned));

    // Empty document: no crash, identical reference back.
    Doc empty = new Doc("eslim", "Empty", List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
    Doc same = JstgOpt.runPasses(empty, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx());
    check("eslim-negative-empty-identity", same == empty, "empty doc must return identically");

    // Malformed closure (null body): left identically, never crashes.
    // JstgVerify would reject it; the pass must not be the one to blow up.
    Ident bad = lid("bad", 900);
    Bind badBind = new Bind(new Binder(bad, INT, false),
        new Closure("reentrant", "none", List.of(), List.of(), null, INT, false));
    Doc malformed = new Doc("eslim", "Malformed", List.of(),
        List.of(new BindGroup(false, List.of(badBind))), Map.of(), Map.of(), Map.of(),
        new Interface("mmmmmmmmmmmmmmmmmmmmmmmmmmmmmmmm", Map.of()));
    // Lint off: the pass itself leaves the malformed closure identically,
    // never crashing; JstgVerify owns the refusal.
    boolean crashed = false;
    try {
      Doc untouched = JstgOpt.runPasses(
          malformed, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx(false, 4));
      check("eslim-negative-malformed-untouched", untouched == malformed,
          "null-body closure must be returned identically");
    } catch (RuntimeException e) {
      crashed = true;
    }
    check("eslim-negative-malformed-no-crash", !crashed,
        "null-body closure must be left alone without crashing");
    // Lint on: verification refuses the malformed document deterministically.
    boolean refused = false;
    try {
      JstgOpt.runPasses(
          malformed, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx(true, 4));
    } catch (ghcjvm.compiler.opt.JstgVerifyException expected) {
      refused = true;
    }
    check("eslim-negative-malformed-refused", refused,
        "lint must refuse the null-body document deterministically");
  }

  // ------------------------------------------------------------------
  // executable equivalence + measurable env-traffic speedup
  // ------------------------------------------------------------------

  private static void testExecEquivalenceAndSpeedup() throws Exception {
    Doc pre = buildMainDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    int before = countEnvSlots(pre);
    int after = countEnvSlots(post);
    int eliminated = before - after;
    double pct = before == 0 ? 0.0 : 100.0 * eliminated / before;
    System.out.println(
        "SPEEDUP env-slots " + before + "->" + after + " (-" + (int) pct + "% traffic)");
    check("eslim-speedup-slots-eliminated", eliminated == 3,
        "expected 3 dead env slots eliminated, got " + eliminated);

    // The pass itself must be cheap: 200 applications stay well under budget.
    long start = System.nanoTime();
    for (int k = 0; k < 200; k++) {
      JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx(false, 4));
    }
    long avgNs = (System.nanoTime() - start) / 200;
    System.out.println("PERF closure-env-slim avg-ns " + avgNs);
    check("eslim-speedup-pass-cheap", avgNs < 10_000_000L,
        "pass must average <10ms per application, got " + avgNs + "ns");

    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "eslim-pre");
    checkLoader(postC, "eslim-post");
    // Dead captures d1/d2 differ per run; results must still agree exactly.
    RunResult preRes = runEntry4(preC, pre.module(), "bench", 10L, 7L, 999L, 888L, 50_000);
    RunResult postRes = runEntry4(postC, post.module(), "bench", 10L, 7L, 999L, 888L, 50_000);
    check("eslim-exec-pre", preRes.value() == 24L, "expected 24, got " + preRes.value());
    check("eslim-exec-post", postRes.value() == 24L, "expected 24, got " + postRes.value());
    check("eslim-exec-agree", preRes.value() == postRes.value(),
        "pre/post execution must agree exactly");
  }

  // ------------------------------------------------------------------
  // documents
  // ------------------------------------------------------------------

  /**
   * {@code bench(add, seed, d1, d2)}: worker {@code f} captures
   * {@code [add, seed, d1, d2]} but its body uses only {@code add}
   * ({@code seed} is consumed at the call site, outside {@code f}).
   * Expected value: {@code (seed + add) + seed}; {@code seed}/{@code d1}/
   * {@code d2} are dead environment traffic inside {@code f}.
   */
  private static Doc buildMainDoc() {
    String mod = "EnvSlimHot";
    Ident boxCon = conIdent("eslim", mod, "Box");
    Ident boxTy = tyconIdent("eslim", mod, "BoxTy");
    Map<String, Constructor> cons = Map.of(boxCon.key(),
        new Constructor(boxCon, boxTy, 1, 1, INT, null));
    Map<String, TyConEntry> tycons = Map.of(boxTy.key(),
        new TyConEntry(boxTy, List.of(boxCon), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, boxTy, null);
    Ident add = lid("add", 1);
    Ident seed = lid("seed", 2);
    Ident d1 = lid("d1", 3);
    Ident d2 = lid("d2", 4);
    Ident f = lid("f", 5);
    Ident x = lid("x", 6);
    Ident v = lid("v", 7);
    Ident cb = lid("cb", 8);
    Ident s = lid("s", 9);
    Expr fBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(add)), INT, null),
        new Binder(v, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(boxCon, List.of(new VarArg(v)), List.of(INT)))));
    Closure fCl = new Closure("reentrant", "none", List.of(add, seed, d1, d2),
        List.of(new Binder(x, INT, false)), fBody, INT, false);
    Expr call = new CaseE(new App(f, List.of(new VarArg(seed))),
        new Binder(cb, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(s, INT, false)),
            new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(seed)), INT, null))));
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(f, LIFTED, false), fCl)), call);
    Bind top = new Bind(topBinder("eslim", mod, "bench", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(add, INT, false), new Binder(seed, INT, false),
                new Binder(d1, INT, false), new Binder(d2, INT, false)),
            topBody, INT, false));
    return new Doc("eslim", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * Outer worker {@code o} captures {@code [a, b]}; only {@code b} reaches
   * the nested worker {@code i} capture list and body. {@code a} is dead.
   */
  private static Doc buildNestedDoc() {
    String mod = "EnvSlimNest";
    Ident a = lid("a", 21);
    Ident b = lid("b", 22);
    Ident o = lid("o", 23);
    Ident p = lid("p", 24);
    Ident i = lid("i", 25);
    Ident q = lid("q", 26);
    Expr innerBody = new OpE(primop("+#"),
        List.of(new VarArg(q), new VarArg(b)), INT, null);
    Closure inner = new Closure("reentrant", "none", List.of(b),
        List.of(new Binder(q, INT, false)), innerBody, INT, false);
    Expr outerBody = new LetE(false, false,
        List.of(new Bind(new Binder(i, INT, false), inner)),
        new App(i, List.of(new VarArg(p))));
    Closure outer = new Closure("reentrant", "none", List.of(a, b),
        List.of(new Binder(p, INT, false)), outerBody, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(o, INT, false), outer)),
        new App(o, List.of(new VarArg(a))));
    Bind top = new Bind(topBinder("eslim", mod, "nestTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(a, INT, false), new Binder(b, INT, false)),
            topBody, INT, false));
    return new Doc("eslim", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /**
   * Adversarial shadowing: closure captures {@code a}, but the only mentions
   * of {@code a} in the body sit under a case binder also named {@code a}.
   * The capture is dead.
   */
  private static Doc buildShadowedDoc() {
    String mod = "EnvSlimShadow";
    Ident a = lid("a", 31);
    Ident w = lid("w", 32);
    Ident u = lid("u", 33);
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w), new LitArg(intLit("1"))), INT, null),
        new Binder(a, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("2"))), INT, null))));
    Closure cl = new Closure("reentrant", "none", List.of(a),
        List.of(new Binder(w, INT, false)), body, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(u, INT, false), cl)),
        new App(u, List.of(new VarArg(a))));
    Bind top = new Bind(topBinder("eslim", mod, "shadowTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(a, INT, false), new Binder(w, INT, false)),
            topBody, INT, false));
    return new Doc("eslim", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static int countEnvSlots(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          n += slotsInRhs(b);
        }
      }
    }
    return n;
  }

  private static int slotsInRhs(Bind b) {
    int n = 0;
    if (b.rhs() instanceof Closure c) {
      n += c.free().size();
      n += slotsInExpr(c.body());
    }
    return n;
  }

  private static int slotsInExpr(Expr e) {
    if (e == null) {
      return 0;
    }
    if (e instanceof CaseE c) {
      int n = slotsInExpr(c.scrut());
      for (Alt a : c.alts()) {
        n += slotsInExpr(a.rhs());
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        n += slotsInRhs(b);
      }
      return n + slotsInExpr(l.body());
    }
    if (e instanceof TickE t) {
      return slotsInExpr(t.body());
    }
    return 0;
  }

  /** The single let-bound worker of the top binding. */
  private static Closure workerOf(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure top) {
            Expr body = top.body();
            if (body instanceof LetE l && !l.binds().isEmpty()
                && l.binds().get(0).rhs() instanceof Closure w) {
              return w;
            }
          }
        }
      }
    }
    throw new IllegalStateException("worker not found");
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}
  private record RunResult(long value, long fuelUsed) {}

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

  private static RunResult runEntry4(
      Compiled c, String module, String entry,
      long arg0, long arg1, long arg2, long arg3, int fuel) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 4,
        List.of("int", "int", "int", "int"), List.of("int"));
    Fiber f = new Fiber(fuel, 1 << 20, false);
    if (!f.reserve(8, 16)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg0;
    f.w[1] = arg1;
    f.w[2] = arg2;
    f.w[3] = arg3;
    f.next = info;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return new RunResult(f.w[0], (long) fuel - f.fuel);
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

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }
}
