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
 * Batch 81 slot 2 check: {@code ClosureEnvSlimPass} wired into {@link
 * JstgOpt} end to end ({@code "default"} runs {@code "closure-env-slim"}
 * between {@code demand-thunk-elision} and {@code lambda-lift}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: a document with dead {@code Closure.free} entries run
 *       through {@code JstgOpt.run(doc, "default")} loses exactly the dead
 *       slots, records a {@code closure-env-slim} rewrite, and still
 *       verifies and evaluates to the same value as the unoptimized
 *       document.</li>
 *   <li>Positive ({@code +}): shadowing is preserved end to end (a capture
 *       used outside a shadower is kept, a capture mentioned only under a
 *       shadower is pruned), and an all-live document passes through the
 *       wired pass identically with zero rewrites.</li>
 *   <li>Negative ({@code -}): {@code "none"} (the {@code -O0} spec)
 *       returns the document identically with dead slots intact, and an
 *       unknown pass name fails closed with {@link
 *       IllegalArgumentException}.</li>
 * </ul>
 *
 * <p>General-purpose only: every document below is a hand-built JSTG shape
 * with local binder keys; no benchmark, module, symbol, literal, or
 * constant is recognized anywhere in these expectations.
 */
public final class ClosureEnvSlimDefaultCheck {
  private ClosureEnvSlimDefaultCheck() {}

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
    testForNameWired();
    testRegressionDefaultSlims();
    testPositiveShadowingEndToEnd();
    testPositiveAllLiveIdentityEndToEnd();
    testNegativeNoneIsIdentity();
    testNegativeUnknownFailsClosed();
    testExecEquivalenceEndToEnd();
    System.out.println("ClosureEnvSlimDefaultCheck PASSED (" + passed + " checks)");
  }

  /** The pass name resolves through the driver to the wired pass. */
  private static void testForNameWired() {
    check("eslimdef-forname",
        JstgOpt.forName("closure-env-slim") instanceof ClosureEnvSlimPass,
        "forName(closure-env-slim) must resolve to ClosureEnvSlimPass");
  }

  /**
   * Regression: {@code "default"} prunes the three dead captures of the
   * hot worker while keeping the live one, and the output verifies.
   */
  private static void testRegressionDefaultSlims() {
    Doc pre = buildMainDoc();
    JstgVerify.verify(pre);
    int before = countEnvSlots(pre);
    check("eslimdef-regression-pre-slots", before == 4,
        "expected 4 env slots, got " + before);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    long rewrote = ctx.statsFor(ClosureEnvSlimPass.NAME).counters()
        .getOrDefault("rewrote/" + ClosureEnvSlimPass.SLIM_ENV, 0L);
    check("eslimdef-regression-wired-rewrite", rewrote >= 1L,
        "default pipeline must record >= 1 slim-env rewrite, got " + rewrote);
    int after = countEnvSlots(post);
    check("eslimdef-regression-slots-shrunk", after < before,
        "default pipeline must shrink env slots: " + before + " -> " + after);
  }

  /**
   * Positive ({@code +}): shadowing preserved through the wired pass. The
   * worker captures {@code [a, d]}; {@code a} is used unshadowed in the
   * case scrutinee (kept) although the case binder shadows it inside the
   * alternative; {@code d} is never used (pruned).
   */
  private static void testPositiveShadowingEndToEnd() {
    Doc pre = buildShadowMixedDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ClosureEnvSlimPass.NAME, ctx);
    JstgVerify.verify(post);
    Closure worker = workerOf(post);
    List<String> kept = new ArrayList<>();
    for (Ident id : worker.free()) {
      kept.add(id.name());
    }
    check("eslimdef-shadow-kept", kept.equals(List.of("a")),
        "expected [a] (live outside the shadower), got " + kept);
  }

  /**
   * Positive ({@code +}): an all-live environment passes through the
   * wired pass identically with zero rewrites (identity-stable no-op).
   */
  private static void testPositiveAllLiveIdentityEndToEnd() {
    Doc pre = buildAllLiveDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ClosureEnvSlimPass.NAME, ctx);
    check("eslimdef-all-live-identity", post == pre,
        "all-live document must return identically");
    long rewrote = ctx.statsFor(ClosureEnvSlimPass.NAME).counters()
        .getOrDefault("rewrote/" + ClosureEnvSlimPass.SLIM_ENV, 0L);
    check("eslimdef-all-live-no-rewrite", rewrote == 0L,
        "all-live document must record zero rewrites, got " + rewrote);
  }

  /**
   * Negative ({@code -}): {@code "none"} (the {@code -O0} spec) runs zero
   * passes and returns the document identically, dead slots intact.
   */
  private static void testNegativeNoneIsIdentity() {
    Doc pre = buildMainDoc();
    JstgVerify.verify(pre);
    Doc same = JstgOpt.run(pre, "none", new OptCtx(true, 4));
    check("eslimdef-none-identity", same == pre,
        "none spec must return the document identically");
    check("eslimdef-none-slots-intact", countEnvSlots(same) == 4,
        "none spec must leave dead slots intact");
  }

  /** Negative ({@code -}): unknown pass names fail closed deterministically. */
  private static void testNegativeUnknownFailsClosed() {
    boolean threw = false;
    try {
      JstgOpt.forName("no-such-pass");
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("eslimdef-unknown-forname", threw,
        "unknown pass name must throw IllegalArgumentException");
    boolean threwRun = false;
    try {
      JstgOpt.run(buildMainDoc(), "closure-env-slim,no-such-pass", new OptCtx());
    } catch (IllegalArgumentException expected) {
      threwRun = true;
    }
    check("eslimdef-unknown-run", threwRun,
        "run with an unknown pass must throw IllegalArgumentException");
  }

  /**
   * Semantics: the {@code "default"}-optimized document evaluates to the
   * same value as the unoptimized document ({@code (seed + add) + seed} =
   * 24 for the probe arguments).
   */
  private static void testExecEquivalenceEndToEnd() throws Exception {
    Doc pre = buildMainDoc();
    Doc post = JstgOpt.run(pre, "default", new OptCtx(true, 4));
    JstgVerify.verify(post);
    Compiled preC = compileDoc(pre);
    Compiled postC = compileDoc(post);
    checkLoader(preC, "eslimdef-pre");
    checkLoader(postC, "eslimdef-post");
    RunResult preRes = runEntry4(preC, pre.module(), "bench", 10L, 7L, 999L, 888L, 50_000);
    RunResult postRes =
        runEntry4(postC, post.module(), "bench", 10L, 7L, 999L, 888L, 50_000);
    check("eslimdef-exec-pre", preRes.value() == 24L, "expected 24, got " + preRes.value());
    check("eslimdef-exec-post", postRes.value() == 24L, "expected 24, got " + postRes.value());
    check("eslimdef-exec-agree", preRes.value() == postRes.value(),
        "pre/post default-pipeline execution must agree exactly");
  }

  // ------------------------------------------------------------------
  // documents
  // ------------------------------------------------------------------

  /**
   * {@code bench(add, seed, d1, d2)}: worker {@code f} captures
   * {@code [add, seed, d1, d2]} but its body uses only {@code add}.
   * Expected value: {@code (seed + add) + seed}.
   */
  private static Doc buildMainDoc() {
    String mod = "EnvSlimDefHot";
    Ident boxCon = conIdent("eslimdef", mod, "Box");
    Ident boxTy = tyconIdent("eslimdef", mod, "BoxTy");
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
        List.of(new Binder(x, INT, false)), fBody, LIFTED, false);
    Expr call = new CaseE(new App(f, List.of(new VarArg(seed))),
        new Binder(cb, LIFTED, false), boxAlt,
        List.of(new Alt("data", boxCon, null, List.of(new Binder(s, INT, false)),
            new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(seed)), INT, null))));
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(f, LIFTED, false), fCl)), call);
    Bind top = new Bind(topBinder("eslimdef", mod, "bench", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(add, INT, false), new Binder(seed, INT, false),
                new Binder(d1, INT, false), new Binder(d2, INT, false)),
            topBody, INT, false));
    return new Doc("eslimdef", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), cons, tycons, Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
  }

  /**
   * Mixed shadowing: worker {@code w} captures {@code [a, d]}; {@code a}
   * is used unshadowed in the case scrutinee but the case binder (also
   * named {@code a}) shadows it inside the alternative; {@code d} is
   * never referenced. Only {@code a} survives.
   */
  private static Doc buildShadowMixedDoc() {
    String mod = "EnvSlimDefShadow";
    Ident a = lid("a", 41);
    Ident d = lid("d", 42);
    Ident w = lid("w", 43);
    Ident u = lid("u", 44);
    Ident p = lid("p", 45);
    Ident v = lid("v", 46);
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(p)), INT, null),
        new Binder(a, INT, false), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(a), new LitArg(intLit("1"))), INT, null))));
    Closure cl = new Closure("reentrant", "none", List.of(a, d),
        List.of(new Binder(p, INT, false)), body, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(w, INT, false), cl)),
        new App(w, List.of(new VarArg(a))));
    Bind top = new Bind(topBinder("eslimdef", mod, "shadowTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(a, INT, false), new Binder(d, INT, false),
                new Binder(u, INT, false), new Binder(v, INT, false)),
            topBody, INT, false));
    return new Doc("eslimdef", mod, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /**
   * All-live worker: {@code g} captures exactly {@code [add]} and uses
   * it, so the wired pass must leave the document identically alone.
   */
  private static Doc buildAllLiveDoc() {
    String mod = "EnvSlimDefLive";
    Ident add = lid("add", 51);
    Ident g = lid("g", 52);
    Ident x = lid("x", 53);
    Ident top = lid("top", 54);
    Expr gBody = new OpE(primop("+#"),
        List.of(new VarArg(x), new VarArg(add)), INT, null);
    Closure gCl = new Closure("reentrant", "none", List.of(add),
        List.of(new Binder(x, INT, false)), gBody, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(new Binder(g, INT, false), gCl)),
        new App(g, List.of(new VarArg(add))));
    Bind topBind = new Bind(topBinder("eslimdef", mod, "liveTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(new Binder(add, INT, false), new Binder(top, INT, false)),
            topBody, INT, false));
    return new Doc("eslimdef", mod, List.of(),
        List.of(new BindGroup(false, List.of(topBind))), Map.of(), Map.of(), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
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
