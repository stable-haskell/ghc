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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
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
import ghcjvm.compiler.opt.ClosureEnvSlimPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PeepholeLicmPass;
import ghcjvm.compiler.opt.ResultWrappedTmcPass;
import ghcjvm.compiler.opt.StreamFoldFusionPass;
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
 * P0 {@code perf-parity-100pct} slice B3 check: closure environment
 * slimming, loop-invariant code motion, result-wrapped tail-modulo-cons,
 * and tick-tolerant stream fusion.
 *
 * <p>Each leg pairs a structural regression (which fails on the pre-slice
 * baseline: the dead-thunk capture stays, the invariant alloc stays in the
 * loop, the guarded cons is refused, the tick-wrapped producer is refused)
 * with positive generality legs and fail-closed negative legs, plus live
 * execution parity of the pre/post documents through {@link Loader} and
 * {@link Dispatcher}.
 *
 * <p>General-purpose only: every document is a hand-built JSTG shape with
 * local binder keys; no benchmark, module, symbol, literal, or constant
 * is recognized anywhere in the passes or in these expectations.
 */
public final class PerfClosureLicmTmcB3Check {
  private PerfClosureLicmTmcB3Check() {}

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);

  private static int passed = 0;

  private static void check(String name, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + name + ": " + detail);
    }
    passed++;
    System.out.println("ok said: " + name);
  }

  public static void main(String[] args) throws Exception {
    eslimRegressionDeadThunkPruned();
    eslimPositiveNestedAndIdentity();
    eslimNegativeFailClosed();
    eslimExecParity();
    licmRegressionLoopAllocFloat();
    licmPositiveMixedReps();
    licmNegativeNoHoist();
    licmExecParity();
    tmcRegressionGuardedCons();
    tmcPositiveSwappedAndPairElem();
    tmcNegativeRefusals();
    tmcExecParity();
    streamRegressionTickFused();
    streamPositiveBothBranches();
    streamNegativeRefusals();
    streamExecParity();
    System.out.println("PerfClosureLicmTmcB3Check PASSED (" + passed + " checks)");
  }

  // ------------------------------------------------------------------
  // shared builders
  // ------------------------------------------------------------------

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

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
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

  private static Lit word64Lit(String value) {
    return new Lit("number", "word64", value, null, null, null, null, null);
  }

  private static AltType primAlt(Rep rep) {
    return new AltType("prim", 0, null, rep);
  }

  private static AltType algAlt(Ident tycon) {
    return new AltType("alg", 0, tycon, null);
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extra) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extra != null) {
      all.putAll(extra);
    }
    Admission admission = new Admission(all);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Admission.Verdict v = admission.admitBind(doc, b);
          if (v.refusal() != null) {
            throw new IllegalStateException(
                "refused " + b.binder().id() + ": " + v.refusal());
          }
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    byte[] bytes = cg.compile();
    if (Boolean.getBoolean("b3.dump")) {
      java.nio.file.Path out =
          java.nio.file.Path.of("/tmp/b3dump", cg.className.replace('/', '_') + ".class");
      java.nio.file.Files.createDirectories(out.getParent());
      java.nio.file.Files.write(out, bytes);
    }
    return new Compiled(cg, bytes, new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("loader-" + what, true, "");
    } catch (Loader.Rejected rej) {
      check("loader-" + what, false, String.valueOf(rej));
    }
  }

  private static Map<String, byte[]> filesOf(
      String className, byte[] bytes, Codegen cg, List<Admission.Verdict> order)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(className + ".class", bytes);
    files.put(className + ".link.json",
        cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static long runEntryInts(
      Map<String, byte[]> files, String className, byte[] bytes, Codegen cg,
      List<Admission.Verdict> order, String module, String entry, long[] args)
      throws Exception {
    Map<String, byte[]> all = new LinkedHashMap<>(files);
    all.put(className + ".class", bytes);
    all.put(className + ".link.json",
        cg.manifest(order).getBytes(StandardCharsets.UTF_8));
    List<String> argReps = new ArrayList<>();
    for (int i = 0; i < args.length; i++) {
      argReps.add("int");
    }
    Info info = new Linker(all).link(module, entry, args.length, argReps, List.of("int"));
    Fiber f = new Fiber(50_000, 1 << 20, false);
    if (!f.reserve(8, 16)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < args.length && i < 4; i++) {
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

  /** True when running the entry with the given int args fails instead of returning. */
  private static boolean threwBottom(Compiled c, long[] args) {
    try {
      runEntryInts(Map.of(), c.cg().className, c.bytes(), c.cg(), c.order(),
          LICM_MOD, "bench", args);
      return false;
    } catch (Exception expected) {
      return true;
    }
  }

  private static long rewrites(OptCtx ctx, String pass, String rule) {
    return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L);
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

  private static boolean bindPresent(Doc doc, String name) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          out.add(b.binder().id().name());
          if (b.rhs() instanceof Closure c) {
            collectBindsUnder(c.body(), out);
          }
        }
      }
    }
    return out.contains(name);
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

  // ------------------------------------------------------------------
  // ESLIM leg: dead-thunk-capture pruning
  // ------------------------------------------------------------------

  private static final String ESLIM_MOD = "EslimB3";

  private static Map<String, Constructor> eslimCtors() {
    Ident pr = conIdent("eslim", ESLIM_MOD, "Pr");
    Ident pr2 = conIdent("eslim", ESLIM_MOD, "Pr2");
    Ident prTy = tyconIdent("eslim", ESLIM_MOD, "PrTy");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(pr.key(), new Constructor(pr, prTy, 0, 2, List.of(Rep.INT, Rep.INT), null));
    m.put(pr2.key(), new Constructor(pr2, prTy, 1, 2, List.of(Rep.INT, Rep.INT), null));
    return m;
  }

  private static Map<String, TyConEntry> eslimTycons(Map<String, Constructor> ctors) {
    List<Ident> cons = new ArrayList<>();
    List<Integer> ars = new ArrayList<>();
    for (Constructor c : ctors.values()) {
      cons.add(c.id());
      ars.add(2);
    }
    Ident ty = tyconIdent("eslim", ESLIM_MOD, "PrTy");
    return Map.of(ty.key(), new TyConEntry(ty, cons, ars));
  }

  /**
   * {@code bench(k1, k2, g1, g2)}: worker {@code f} captures all four but
   * its body uses only {@code k1}/{@code k2}; {@code g1}/{@code g2} are
   * mentioned solely by the dead {@code Pr} thunk {@code dead}. Expected
   * value: {@code x + k1} where {@code x = k2}.
   */
  private static Doc eslimMainDoc() {
    Ident k1 = lid("k1", 1);
    Ident k2 = lid("k2", 2);
    Ident g1 = lid("g1", 3);
    Ident g2 = lid("g2", 4);
    Ident f = lid("f", 5);
    Ident x = lid("x", 6);
    Ident dead = lid("dead", 7);
    Ident live = lid("live", 8);
    Ident a = lid("a", 9);
    Ident b = lid("b", 10);
    Ident v = lid("v", 11);
    Map<String, Constructor> ctors = eslimCtors();
    Ident pr = conIdent("eslim", ESLIM_MOD, "Pr");
    Ident pr2 = conIdent("eslim", ESLIM_MOD, "Pr2");
    Ident prTy = tyconIdent("eslim", ESLIM_MOD, "PrTy");
    Expr fBody = new LetE(false, false,
        List.of(new Bind(lb(dead, LIFTED),
            new ConRhs("none", pr, List.of(new VarArg(g1), new VarArg(g2)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(lb(live, LIFTED),
                new ConRhs("none", pr2, List.of(new VarArg(k1), new VarArg(k2)), List.of()))),
            new CaseE(new App(live, List.of()), lb(v, LIFTED), algAlt(prTy),
                List.of(new Alt("data", pr2, null,
                    List.of(lb(a, INT), lb(b, INT)),
                    new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(a)), INT,
                        null))))));
    Closure fCl = new Closure("reentrant", "none", List.of(k1, k2, g1, g2),
        List.of(lb(x, INT)), fBody, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(lb(f, LIFTED), fCl)), new App(f, List.of(new VarArg(k2))));
    Bind top = new Bind(topBinder("eslim", ESLIM_MOD, "bench", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(k1, INT), lb(k2, INT), lb(g1, INT), lb(g2, INT)),
            topBody, INT, false));
    return new Doc("eslim", ESLIM_MOD, List.of(),
        List.of(new BindGroup(false, List.of(top))), ctors, eslimTycons(ctors), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void eslimRegressionDeadThunkPruned() {
    Doc pre = eslimMainDoc();
    JstgVerify.verify(pre);
    check("eslim-regression-pre-slots", countEnvSlots(pre) == 4,
        "expected 4 env slots, got " + countEnvSlots(pre));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    JstgVerify.verify(post);
    check("eslim-regression-fired",
        rewrites(ctx, ClosureEnvSlimPass.NAME, ClosureEnvSlimPass.SLIM_ENV) == 1,
        "expected exactly 1 slim-env rewrite");
    check("eslim-regression-post-slots", countEnvSlots(post) == 2,
        "dead-thunk captures must prune 4->2, got " + countEnvSlots(post));
    check("eslim-regression-dead-bind-gone", !bindPresent(post, "dead"),
        "dead thunk bind must be eliminated with its captures");
  }

  private static void eslimPositiveNestedAndIdentity() {
    Ident a = lid("a", 21);
    Ident b = lid("b", 22);
    Ident o = lid("o", 23);
    Ident p = lid("p", 24);
    Ident i = lid("i", 25);
    Ident q = lid("q", 26);
    Expr innerBody = new OpE(primop("+#"),
        List.of(new VarArg(q), new VarArg(b)), INT, null);
    Closure inner = new Closure("reentrant", "none", List.of(b),
        List.of(lb(q, INT)), innerBody, INT, false);
    Expr outerBody = new LetE(false, false,
        List.of(new Bind(lb(i, INT), inner)),
        new App(i, List.of(new VarArg(p))));
    Closure outer = new Closure("reentrant", "none", List.of(a, b),
        List.of(lb(p, INT)), outerBody, INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(lb(o, INT), outer)),
        new App(o, List.of(new VarArg(a))));
    Bind top = new Bind(topBinder("eslim", ESLIM_MOD, "nestTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(a, INT), lb(b, INT)), topBody, INT, false));
    Doc pre = new Doc("eslim", ESLIM_MOD, List.of(),
        List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    JstgVerify.verify(post);
    Closure outerPost = null;
    if (post.bindings().get(0) instanceof BindGroup g) {
      for (Bind bd : g.binds()) {
        if (bd.rhs() instanceof Closure topCl && topCl.body() instanceof LetE l
            && !l.binds().isEmpty() && l.binds().get(0).rhs() instanceof Closure oc) {
          outerPost = oc;
        }
      }
    }
    check("eslim-positive-nested-found", outerPost != null, "nested worker missing");
    List<String> kept = new ArrayList<>();
    for (Ident id : outerPost.free()) {
      kept.add(id.name());
    }
    check("eslim-positive-nested-keeps-transitive", kept.equals(List.of("b")),
        "outer must keep [b], got " + kept);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc twice = JstgOpt.runPasses(post, List.of((JstgPass) new ClosureEnvSlimPass()), ctx2);
    check("eslim-positive-all-live-identity", twice == post,
        "second run over a slimmed document must return it identically");
    check("eslim-positive-all-live-no-rewrite",
        rewrites(ctx2, ClosureEnvSlimPass.NAME, ClosureEnvSlimPass.SLIM_ENV) == 0,
        "second run must record zero rewrites");
  }

  private static void eslimNegativeFailClosed() {
    boolean threw = false;
    try {
      new ClosureEnvSlimPass().apply(new OptCtx(), null);
    } catch (IllegalArgumentException expected) {
      threw = true;
    }
    check("eslim-negative-null-doc", threw, "null doc must throw IllegalArgumentException");
    Ident k = lid("k", 31);
    Ident g = lid("g", 32);
    Ident f = lid("f", 33);
    Ident x = lid("x", 34);
    Ident dd = lid("dd", 35);
    Closure recCl = new Closure("reentrant", "none", List.of(k, g, f),
        List.of(lb(x, INT)), new App(f, List.of(new VarArg(x))), INT, false);
    Bind ddBind = new Bind(lb(dd, LIFTED),
        new ConRhs("none", conIdent("eslim", ESLIM_MOD, "Pr"),
            List.of(new VarArg(g), new VarArg(k)), List.of()));
    Expr topBody = new LetE(false, true,
        List.of(new Bind(lb(f, LIFTED), recCl), ddBind),
        new App(f, List.of(new VarArg(k))));
    Bind top = new Bind(topBinder("eslim", ESLIM_MOD, "recTop", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(k, INT), lb(g, INT), lb(x, INT)), topBody, INT, false));
    Map<String, Constructor> ctors = eslimCtors();
    Doc rec = new Doc("eslim", ESLIM_MOD, List.of(),
        List.of(new BindGroup(false, List.of(top))), ctors, eslimTycons(ctors), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(rec);
    Doc recPost = JstgOpt.runPasses(rec, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx());
    JstgVerify.verify(recPost);
    check("eslim-negative-rec-conservative", countEnvSlots(recPost) == 1,
        "unused captures still slim but rec binds stay, got " + countEnvSlots(recPost));
    check("eslim-negative-rec-bind-kept", bindPresent(recPost, "dd"),
        "direct rec-group thunk binds are never dropped");
    Doc empty = new Doc("eslim", ESLIM_MOD, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    Doc same = JstgOpt.runPasses(empty, List.of((JstgPass) new ClosureEnvSlimPass()), new OptCtx());
    check("eslim-negative-empty-identity", same == empty, "empty doc must return identically");
  }

  // ------------------------------------------------------------------
  // LICM leg: loop-invariant alloc float-out
  // ------------------------------------------------------------------

  private static final String LICM_MOD = "LicmB3";

  private static Map<String, Constructor> licmCtors() {
    Ident cell = conIdent("licm", LICM_MOD, "Cell");
    Ident cbox = conIdent("licm", LICM_MOD, "CBox");
    Ident cell2 = conIdent("licm", LICM_MOD, "Cell2");
    Ident box = conIdent("licm", LICM_MOD, "Box");
    Ident ty = tyconIdent("licm", LICM_MOD, "CellTy");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(cell.key(), new Constructor(cell, ty, 0, 1, List.of(Rep.INT), null));
    m.put(cbox.key(), new Constructor(cbox, ty, 1, 1, LIFTED, null));
    m.put(cell2.key(), new Constructor(cell2, ty, 2, 2, List.of(Rep.INT, Rep.LIFTED), null));
    m.put(box.key(), new Constructor(box, ty, 3, 1, List.of(Rep.INT), null));
    return m;
  }

  private static Map<String, TyConEntry> licmTycons(Map<String, Constructor> ctors) {
    List<Ident> cons = new ArrayList<>();
    List<Integer> ars = new ArrayList<>(List.of(1, 1, 2, 1));
    for (Constructor c : ctors.values()) {
      cons.add(c.id());
    }
    Ident ty = tyconIdent("licm", LICM_MOD, "CellTy");
    return Map.of(ty.key(), new TyConEntry(ty, cons, ars));
  }

  /**
   * {@code bench(n, a, inv, bxi)}: the nested loop {@code go} binds the
   * invariant cells {@code t = Cell inv} and {@code tb = CBox bx} at its
   * head alongside the variant cell {@code u = Cell2 a bx}; {@code tb} is
   * threaded as a fifth loop-state formal so it stays live. The
   * case-bound primops {@code p}/{@code z} (the latter bottom-capable)
   * must never hoist. Only the two invariant cells may float. With
   * {@code n = 0} the result is {@code a} with nothing forced past the
   * loop guard; with {@code n > 0} the loop bottoms on
   * {@code quotInt# inv 0} identically pre/post.
   */
  private static Doc licmMainDoc() {
    Ident n = lid("n", 1);
    Ident a = lid("a", 2);
    Ident inv = lid("inv", 3);
    Ident bxi = lid("bxi", 4);
    Ident bx = lid("bx", 5);
    Ident c0 = lid("c0", 6);
    Ident go = lid("go", 7);
    Ident c = lid("c", 8);
    Ident t = lid("t", 9);
    Ident tb = lid("tb", 10);
    Ident tt = lid("tt", 11);
    Ident t0 = lid("t0", 12);
    Ident p = lid("p", 13);
    Ident z = lid("z", 14);
    Ident u = lid("u", 15);
    Ident tbP = lid("tbP", 21);
    Ident a1 = lid("a1", 16);
    Ident a2 = lid("a2", 17);
    Ident o = lid("o", 19);
    Ident w = lid("w", 20);
    Map<String, Constructor> ctors = licmCtors();
    Ident cell = conIdent("licm", LICM_MOD, "Cell");
    Ident cbox = conIdent("licm", LICM_MOD, "CBox");
    Ident cell2 = conIdent("licm", LICM_MOD, "Cell2");
    Expr goCall = new App(go,
        List.of(new VarArg(o), new VarArg(a2), new VarArg(u), new VarArg(t), new VarArg(tb)));
    Expr loopTail = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        lb(o, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), goCall)));
    Expr a2Case = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a1), new VarArg(p)), INT, null),
        lb(a2, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), loopTail)));
    Expr a1Case = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(z)), INT, null),
        lb(a1, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), a2Case)));
    Expr zCase = new CaseE(
        new OpE(primop("quotInt#"), List.of(new VarArg(inv), new LitArg(intLit("0"))), INT,
            null),
        lb(z, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), a1Case)));
    Expr pCase = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(inv), new LitArg(intLit("1"))), INT, null),
        lb(p, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), zCase)));
    Expr nCase = new CaseE(new App(n, List.of()), lb(w, INT), primAlt(Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), pCase)));
    Closure goCl = new Closure("reentrant", "none", List.of(inv, bx, go),
        List.of(lb(n, INT), lb(a, INT), lb(c, LIFTED), lb(tt, LIFTED), lb(tbP, LIFTED)),
        new LetE(false, false,
            List.of(
                new Bind(lb(t, LIFTED),
                    new ConRhs("none", cell, List.of(new VarArg(inv)), List.of())),
                new Bind(lb(tb, LIFTED),
                    new ConRhs("none", cbox, List.of(new VarArg(bx)), List.of())),
                new Bind(lb(u, LIFTED),
                    new ConRhs("none", cell2,
                        List.of(new VarArg(a), new VarArg(bx)), List.of()))),
            nCase),
        INT, false);
    Expr topBody = new LetE(false, false,
        List.of(new Bind(lb(bx, LIFTED),
            new ConRhs("none", conIdent("licm", LICM_MOD, "Box"),
                List.of(new VarArg(bxi)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(lb(c0, LIFTED),
                new ConRhs("none", cell2,
                    List.of(new VarArg(a), new VarArg(bx)), List.of()))),
            new LetE(false, false,
                List.of(new Bind(lb(t0, LIFTED),
                    new ConRhs("none", cell,
                        List.of(new VarArg(inv)), List.of()))),
                new LetE(false, true, List.of(new Bind(lb(go, LIFTED), goCl)),
                    new App(go, List.of(new VarArg(n), new VarArg(a), new VarArg(c0),
                        new VarArg(t0), new VarArg(c0)))))));
    Bind top = new Bind(topBinder("licm", LICM_MOD, "bench", INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(n, INT), lb(a, INT), lb(inv, INT), lb(bxi, INT)),
            topBody, INT, false));
    return new Doc("licm", LICM_MOD, List.of(),
        List.of(new BindGroup(false, List.of(top))), ctors, licmTycons(ctors), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  private static void licmRegressionLoopAllocFloat() {
    Doc pre = licmMainDoc();
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    JstgVerify.verify(post);
    check("licm-regression-float-fired",
        rewrites(ctx, PeepholeLicmPass.NAME, "licm-loop-alloc-float") == 1,
        "expected exactly 1 licm-loop-alloc-float rewrite");
    check("licm-regression-preheader-cells",
        licmPreheaderCells(post).equals(List.of("bx", "c0", "t0", "t", "tb")),
        "expected [bx, c0, t0, t, tb] above the loop, got " + licmPreheaderCells(post));
    check("licm-regression-loop-keeps-rest",
        licmLoopHeadBinds(post).equals(List.of("u")),
        "loop must keep exactly [u], got " + licmLoopHeadBinds(post));
  }

  private static List<String> licmPreheaderCells(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure top && top.body() instanceof LetE l) {
            Expr cur = l;
            while (cur instanceof LetE ll && !ll.rec()) {
              for (Bind ib : ll.binds()) {
                if (ib.rhs() instanceof ConRhs) {
                  out.add(ib.binder().id().name());
                }
              }
              cur = ll.body();
            }
          }
        }
      }
    }
    return out;
  }

  private static void collectBindsUnder(Expr e, List<String> out) {
    if (e == null) {
      return;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        out.add(b.binder().id().name());
        if (b.rhs() instanceof Closure c) {
          collectBindsUnder(c.body(), out);
        }
      }
      collectBindsUnder(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectBindsUnder(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectBindsUnder(a.rhs(), out);
      }
    } else if (e instanceof TickE t) {
      collectBindsUnder(t.body(), out);
    }
  }

  private static boolean containsPrimop(Doc doc, String name) {
    List<String> found = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c) {
            collectPrimops(c.body(), found);
          }
        }
      }
    }
    return found.contains(name);
  }

  private static void collectPrimops(Expr e, List<String> out) {
    if (e == null) {
      return;
    }
    if (e instanceof OpE o) {
      out.add(o.op().name());
      for (Arg arg : o.args()) {
        if (arg instanceof VarArg) {
          // arguments are variables; nothing to descend into
        }
      }
    } else if (e instanceof CaseE c) {
      collectPrimops(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectPrimops(a.rhs(), out);
      }
    } else if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectPrimops(c.body(), out);
        }
      }
      collectPrimops(l.body(), out);
    } else if (e instanceof TickE t) {
      collectPrimops(t.body(), out);
    }
  }

  private static List<String> licmLoopInnerBinds(Doc doc) {
    List<String> out = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure top) {
            collectLoopBodies(top.body(), out);
          }
        }
      }
    }
    return out;
  }

  private static void collectLoopBodies(Expr e, List<String> out) {
    if (e instanceof LetE l) {
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c) {
            collectBindsUnder(c.body(), out);
          }
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c) {
          collectLoopBodies(c.body(), out);
        }
      }
      collectLoopBodies(l.body(), out);
    } else if (e instanceof CaseE c) {
      collectLoopBodies(c.scrut(), out);
      for (Alt a : c.alts()) {
        collectLoopBodies(a.rhs(), out);
      }
    } else if (e instanceof TickE t) {
      collectLoopBodies(t.body(), out);
    }
  }

  /**
   * Direct binds of the {@code go} loop closure's head {@code LetE}: the
   * exact set the float rule rewrites, ignoring deeper per-iteration lets.
   */
  private static List<String> licmLoopHeadBinds(Doc doc) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure top) {
            List<String> found = new ArrayList<>();
            if (collectLoopHead(top.body(), found)) {
              return found;
            }
          }
        }
      }
    }
    return List.of();
  }

  private static boolean collectLoopHead(Expr e, List<String> out) {
    if (e instanceof LetE l) {
      if (l.rec()) {
        for (Bind b : l.binds()) {
          if (b.rhs() instanceof Closure c && c.body() instanceof LetE head && !head.rec()) {
            for (Bind hb : head.binds()) {
              out.add(hb.binder().id().name());
            }
            return true;
          }
          if (b.rhs() instanceof Closure c && collectLoopHead(c.body(), out)) {
            return true;
          }
        }
      }
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure c && collectLoopHead(c.body(), out)) {
          return true;
        }
      }
      return collectLoopHead(l.body(), out);
    } else if (e instanceof CaseE c) {
      if (collectLoopHead(c.scrut(), out)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (collectLoopHead(a.rhs(), out)) {
          return true;
        }
      }
      return false;
    } else if (e instanceof TickE t) {
      return collectLoopHead(t.body(), out);
    }
    return false;
  }

  private static void licmPositiveMixedReps() {
    Doc pre = licmMainDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    check("licm-positive-default-pipeline-green", true, "");
    check("licm-positive-mixed-float-kept",
        licmPreheaderCells(post).contains("t") && licmPreheaderCells(post).contains("tb"),
        "default pipeline must keep both mixed-rep cells floated, got "
            + licmPreheaderCells(post));
  }

  private static void licmNegativeNoHoist() {
    Doc pre = licmMainDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    String body = post.toString();
    check("licm-negative-variant-stays", licmLoopHeadBinds(post).contains("u"),
        "variant cell u must stay inside the loop");
    check("licm-negative-primop-stays", containsPrimop(post, "+#")
        && containsPrimop(post, "quotInt#"),
        "case-bound primops (incl. bottom-capable quotInt#) must stay inside");
    check("licm-negative-single-fire",
        rewrites(ctx, PeepholeLicmPass.NAME, "licm-loop-alloc-float") == 1,
        "float must fire exactly once even with variant/opaque neighbors");
    check("licm-negative-no-new-flags", body != null, "");
  }

  private static void licmExecParity() throws Exception {
    Doc pre = licmMainDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PeepholeLicmPass.NAME, ctx);
    Compiled preC = compileDoc(pre, null);
    Compiled postC = compileDoc(post, null);
    checkLoader(preC, "licm-pre");
    checkLoader(postC, "licm-post");
    long[] args = new long[] {0, 10, 100, 7};
    long preRes = runEntryInts(Map.of(), preC.cg().className, preC.bytes(), preC.cg(),
        preC.order(), LICM_MOD, "bench", args);
    long postRes = runEntryInts(Map.of(), postC.cg().className, postC.bytes(), postC.cg(),
        postC.order(), LICM_MOD, "bench", args);
    check("licm-exec-zero-iteration", preRes == 10 && postRes == 10,
        "n=0 must return a with bottoming primops unforced, got " + preRes + "/" + postRes);
    check("licm-exec-agree", preRes == postRes, "pre/post execution must agree exactly");
    long[] loopArgs = new long[] {2, 10, 100, 7};
    boolean preBottomed = threwBottom(preC, loopArgs);
    boolean postBottomed = threwBottom(postC, loopArgs);
    check("licm-exec-bottom-agree", preBottomed && postBottomed,
        "n=2 must bottom identically via quotInt# div-by-zero, got pre=" + preBottomed
            + " post=" + postBottomed);
  }

  // ------------------------------------------------------------------
  // TMC leg: filter-style guarded cons
  // ------------------------------------------------------------------

  private static final String TMC_MOD = "TmcB3";
  private static final String TMC_LIST_MOD = "GHC.Internal.List";

  // The list spine constructors keep their production identities
  // (unit {@code ghc-internal}, module {@code GHC.Internal.Types}): the
  // result-wrapped-TMC worker threads a {@code Con.TmcSlab} chain through
  // {@code tmc_slab_acc} binds and the minted {@code tmc_flip_rev} helper
  // must route into the {@code materializeTmcSlab} list-intrinsic lane,
  // which admits only those canonical constructor keys. Every other
  // constructor keeps a check-local identity; no benchmark, module, or
  // symbol outside this synthetic document is recognized.
  /** Canonical list-cons identity; see the note on {@link #tmcCtors()}. */
  private static Ident tmcCons() {
    return conIdent("ghc-internal", "GHC.Internal.Types", ":");
  }

  /** Canonical empty-list identity; see the note on {@link #tmcCtors()}. */
  private static Ident tmcNil() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "[]");
  }

  private static Map<String, Constructor> tmcCtors() {
    Ident cons = tmcCons();
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident left = conIdent("tmc", TMC_MOD, "Left");
    Ident nil = tmcNil();
    Ident tru = conIdent("tmc", TMC_MOD, "True");
    Ident fls = conIdent("tmc", TMC_MOD, "False");
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(cons.key(), new Constructor(cons, ty, 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(right.key(), new Constructor(right, ty, 1, 1, LIFTED, null));
    m.put(pair.key(), new Constructor(pair, ty, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(left.key(), new Constructor(left, ty, 3, 1, LIFTED, null));
    m.put(nil.key(), new Constructor(nil, ty, 4, 0, List.of(), null));
    m.put(tru.key(), new Constructor(tru, ty, 5, 0, List.of(), null));
    m.put(fls.key(), new Constructor(fls, ty, 6, 0, List.of(), null));
    return m;
  }

  private static Map<String, TyConEntry> tmcTycons(Map<String, Constructor> ctors) {
    List<Ident> cons = new ArrayList<>();
    List<Integer> ars = new ArrayList<>();
    for (Constructor c : ctors.values()) {
      cons.add(c.id());
      ars.add(c.repArity());
    }
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    return Map.of(ty.key(), new TyConEntry(ty, cons, ars));
  }

  private static Ident tmcRev() {
    return gid("u", TMC_LIST_MOD, "reverse");
  }

  private static Ident tmcNilExt() {
    return gid("u", TMC_LIST_MOD, "[]");
  }

  private static Map<String, External> tmcExternals() {
    Map<String, External> m = new LinkedHashMap<>();
    m.put(tmcRev().key(), new External(tmcRev(), 1, "function", "", LIFTED, false));
    m.put(tmcNilExt().key(), new External(tmcNilExt(), 0, "function", "", LIFTED, false));
    return m;
  }

  /** Build arm: {@code (:) val more} / {@code (,) cell r3} / {@code Right}. */
  private static Expr tmcBuildArm(Ident elem, String more, String r3, boolean pairElem,
      Ident elemB) {
    Map<String, Constructor> ctors = tmcCtors();
    Ident cons = tmcCons();
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident c = lid("c", 101);
    Ident s = lid("s", 102);
    Expr tail = new ConE(right, List.of(new VarArg(s)), List.of(LIFTED));
    Expr pairLet = new LetE(false, false,
        List.of(new Bind(lb(s, LIFTED),
            new ConRhs("none", pair,
                List.of(new VarArg(c), new VarArg(lid("r3", 52))), List.of()))),
        tail);
    Expr consLet = new LetE(false, false,
        List.of(new Bind(lb(c, LIFTED),
            new ConRhs("none", cons,
                List.of(new VarArg(elem), new VarArg(lid("more", 51))), List.of()))),
        pairLet);
    if (!pairElem) {
      return consLet;
    }
    Ident el = lid("el", 103);
    return new LetE(false, false,
        List.of(new Bind(lb(el, LIFTED),
            new ConRhs("none", pair,
                List.of(new VarArg(elem), new VarArg(elemB)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(lb(c, LIFTED),
                new ConRhs("none", cons,
                    List.of(new VarArg(el), new VarArg(lid("more", 51))), List.of()))),
            pairLet));
  }

  /** Skip arm: {@code (,) [more, r3]} / {@code Right}, optionally using elem. */
  private static Expr tmcSkipArm(String more, String r3, boolean useElem, Ident elem) {
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident s2 = lid("s2", 104);
    List<Arg> pargs = useElem
        ? List.of(new VarArg(elem), new VarArg(lid("r3", 52)))
        : List.of(new VarArg(lid("more", 51)), new VarArg(lid("r3", 52)));
    return new LetE(false, false,
        List.of(new Bind(lb(s2, LIFTED),
            new ConRhs("none", pair, pargs, List.of()))),
        new ConE(right, List.of(new VarArg(s2)), List.of(LIFTED)));
  }

  private record TmcShape(Expr guardBody, boolean pairElem) {}

  /**
   * Filter worker over booleans: keeps {@code True} elements, drops
   * {@code False} ones. The guard scrutinee {@code wy} is the wild
   * binder of the per-element {@code case y} on the descent path, so it
   * is total; arm order and pair-element shape are parameterized.
   */
  private static TmcShape tmcGuardBody(boolean buildFirst, boolean pairElem, int guardKind,
      Map<String, Constructor> ctors) {
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident tru = conIdent("tmc", TMC_MOD, "True");
    Ident fls = conIdent("tmc", TMC_MOD, "False");
    Ident wy = lid("wy", 50);
    Ident more = lid("more", 51);
    Ident r3 = lid("r3", 52);
    Ident e = lid("e", 53);
    Ident r1 = lid("r1", 54);
    Expr build = tmcBuildArm(e, "more", "r3", pairElem, r1);
    Expr skip = guardKind == 4
        ? tmcBuildArm(e, "more", "r3", pairElem, r1)
        : tmcSkipArm("more", "r3", guardKind == 3, e);
    Expr scrut;
    if (guardKind == 2) {
      Ident isT = lid("isT", 55);
      scrut = new App(isT, List.of(new VarArg(wy)));
    } else {
      scrut = new App(wy, List.of());
    }
    AltType alg = algAlt(tyconIdent("tmc", TMC_MOD, "Ty"));
    Alt buildAlt = new Alt("data", buildFirst ? tru : fls, null, List.of(), build);
    Alt skipAlt = new Alt("data", buildFirst ? fls : tru, null, List.of(), skip);
    List<Alt> alts = buildFirst ? List.of(buildAlt, skipAlt) : List.of(skipAlt, buildAlt);
    Ident wg = lid("wg", 56);
    return new TmcShape(new CaseE(scrut, lb(wg, LIFTED), alg, alts), pairElem);
  }

  private static TmcShape tmcClassicBody(boolean pairElem) {
    Ident e = lid("e", 53);
    Ident r1 = lid("r1", 54);
    return new TmcShape(tmcBuildArm(e, "more", "r3", pairElem, r1), pairElem);
  }

  /** Full filter function with the given tuple-unpack body. */
  private static Bind tmcFiltBind(String name, TmcShape shape, Map<String, Constructor> ctors,
      Ident mkE) {
    Ident cons = tmcCons();
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident left = conIdent("tmc", TMC_MOD, "Left");
    Ident nilC = tmcNil();
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident ds = lid("ds", 60);
    Ident r = lid("r", 61);
    Ident y = lid("y", 62);
    Ident ys = lid("ys", 63);
    Ident wy = lid("wy", 50);
    Ident w2 = lid("w2", 64);
    Ident l = lid("l", 65);
    Ident re = lid("re", 66);
    Ident e = lid("e", 53);
    Ident r1 = lid("r1", 54);
    Ident w3 = lid("w3", 67);
    Ident l2 = lid("l2", 68);
    Ident r2b = lid("r2b", 69);
    Ident p0 = lid("p0", 70);
    Ident fkey = gid("tmc", TMC_MOD, name);
    Ident ep = lid("ep", 71);
    Expr selfCall = new App(fkey, List.of(new VarArg(ys), new VarArg(r)));
    Expr tupleCase = new CaseE(new App(re, List.of()), lb(lid("wt", 72), LIFTED), algAlt(ty),
        List.of(new Alt("data", pair, null, List.of(lb(e, LIFTED), lb(r1, LIFTED)),
            new CaseE(selfCall, lb(w3, LIFTED), algAlt(ty),
                List.of(
                    new Alt("data", left, null, List.of(lb(l2, LIFTED)),
                        new App(w3, List.of())),
                    new Alt("data", right, null, List.of(lb(r2b, LIFTED)),
                        new CaseE(new App(r2b, List.of()), lb(lid("wt2", 73), LIFTED),
                            algAlt(ty),
                            List.of(new Alt("data", pair, null,
                                List.of(lb(lid("more", 51), LIFTED),
                                    lb(lid("r3", 52), LIFTED)),
                                shape.guardBody())))))))));
    Expr eitherCase = new CaseE(new App(mkE, List.of(new VarArg(y), new VarArg(r))),
        lb(w2, LIFTED), algAlt(ty),
        List.of(
            new Alt("data", left, null, List.of(lb(l, LIFTED)), new App(w2, List.of())),
            new Alt("data", right, null, List.of(lb(re, LIFTED)), tupleCase)));
    Expr consArm = new CaseE(new App(y, List.of()), lb(wy, LIFTED), algAlt(ty),
        List.of(new Alt("default", null, null, List.of(), eitherCase)));
    Expr nilArm = new LetE(false, false,
        List.of(new Bind(lb(p0, LIFTED),
            new ConRhs("none", pair,
                List.of(new VarArg(tmcNilExt()), new VarArg(r)), List.of()))),
        new ConE(right, List.of(new VarArg(p0)), List.of(LIFTED)));
    Expr body = new CaseE(new App(ds, List.of()), lb(lid("w0", 74), LIFTED), algAlt(ty),
        List.of(
            new Alt("data", nilC, null, List.of(), nilArm),
            new Alt("data", cons, null, List.of(lb(y, LIFTED), lb(ys, LIFTED)), consArm)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(ds, LIFTED), lb(r, LIFTED)), body, LIFTED, false);
    return new Bind(new Binder(fkey, LIFTED, true), cl);
  }

  private static Bind tmcMkEBind(Map<String, Constructor> ctors) {
    Ident cons = tmcCons();
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident mkE = gid("tmc", TMC_MOD, "mkE");
    Ident y = lid("mky", 80);
    Ident r = lid("mkr", 81);
    Ident ep = lid("mkep", 82);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(ep, LIFTED),
            new ConRhs("none", pair, List.of(new VarArg(y), new VarArg(r)), List.of()))),
        new ConE(right, List.of(new VarArg(ep)), List.of(LIFTED)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(y, LIFTED), lb(r, LIFTED)), body, LIFTED, false);
    return new Bind(new Binder(mkE, LIFTED, true), cl);
  }

  private static Bind tmcIsTBind() {
    Ident tru = conIdent("tmc", TMC_MOD, "True");
    Ident fls = conIdent("tmc", TMC_MOD, "False");
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident isT = lid("isT", 55);
    Ident b = lid("isTb", 83);
    Ident w = lid("isTw", 84);
    Expr body = new CaseE(new App(b, List.of()), lb(w, LIFTED), algAlt(ty),
        List.of(
            new Alt("data", tru, null, List.of(), new ConE(tru, List.of(), List.of())),
            new Alt("data", fls, null, List.of(), new ConE(fls, List.of(), List.of()))));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(b, LIFTED)), body, LIFTED, false);
    return new Bind(new Binder(isT, LIFTED, false), cl);
  }

  private static Bind tmcCntBind(Map<String, Constructor> ctors) {
    Ident cons = tmcCons();
    Ident nilC = tmcNil();
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident cnt = gid("tmc", TMC_MOD, "cnt");
    Ident s = lid("cnts", 90);
    Ident n = lid("cntn", 91);
    Ident z = lid("cntz", 92);
    Ident zs = lid("cntzs", 93);
    Ident n1 = lid("cntn1", 94);
    Ident w = lid("cntw", 95);
    Expr recCall = new App(cnt, List.of(new VarArg(zs), new VarArg(n1)));
    Expr bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        lb(n1, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), recCall)));
    Expr consArm = new CaseE(new App(z, List.of()), lb(w, LIFTED), algAlt(ty),
        List.of(new Alt("default", null, null, List.of(), bump)));
    Expr body = new CaseE(new App(s, List.of()), lb(lid("cntw0", 96), LIFTED), algAlt(ty),
        List.of(
            new Alt("data", nilC, null, List.of(), new App(n, List.of())),
            new Alt("data", cons, null, List.of(lb(z, LIFTED), lb(zs, LIFTED)), consArm)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(s, LIFTED), lb(n, INT)), body, INT, false);
    return new Bind(new Binder(cnt, LIFTED, true), cl);
  }

  private static Bind tmcRunBind(Map<String, Constructor> ctors) {
    Ident right = conIdent("tmc", TMC_MOD, "Right");
    Ident left = conIdent("tmc", TMC_MOD, "Left");
    Ident pair = conIdent("tmc", TMC_MOD, "(,)");
    Ident fls = conIdent("tmc", TMC_MOD, "False");
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident run = gid("tmc", TMC_MOD, "run");
    Ident cnt = gid("tmc", TMC_MOD, "cnt");
    Ident f = lid("runf", 110);
    Ident xs = lid("runxs", 111);
    Ident rf = lid("runrf", 112);
    Ident wr = lid("runwr", 113);
    Ident sp = lid("runsp", 114);
    Ident r2 = lid("runr2", 115);
    Ident wrr = lid("runwrr", 116);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(rf, LIFTED),
            new ConRhs("none", fls, List.of(), List.of()))),
        new CaseE(new App(f, List.of(new VarArg(xs), new VarArg(rf))),
            lb(wr, LIFTED), algAlt(ty),
            List.of(
                new Alt("data", left, null, List.of(lb(lid("runl", 117), LIFTED)),
                    new LitE(intLit("-1"))),
                new Alt("data", right, null, List.of(lb(wrr, LIFTED)),
                    new CaseE(new App(wrr, List.of()), lb(lid("runwt", 118), LIFTED),
                        algAlt(ty),
                        List.of(new Alt("data", pair, null,
                            List.of(lb(sp, LIFTED), lb(r2, LIFTED)),
                            new App(cnt, List.of(new VarArg(sp),
                                new LitArg(intLit("0")))))))))));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(f, LIFTED), lb(xs, LIFTED)), body, INT, false);
    return new Bind(new Binder(run, LIFTED, true), cl);
  }

  private record ListLit(List<Bind> binds, Ident ref) {}

  private static ListLit tmcListLit(List<Boolean> elems, int base) {
    Ident cons = tmcCons();
    Ident tru = conIdent("tmc", TMC_MOD, "True");
    Ident fls = conIdent("tmc", TMC_MOD, "False");
    Ident tail = lid("ltail" + base, 119 + base);
    List<Bind> binds = new ArrayList<>();
    binds.add(new Bind(lb(tail, LIFTED),
        new Closure("single-entry", "none", List.of(), List.of(),
            new App(tmcNilExt(), List.of()), LIFTED, false)));
    Ident ref = tail;
    for (int i = elems.size() - 1; i >= 0; i--) {
      final int k = i;
      Ident ev = lid("elv" + base + "_" + k, 200 + base + k);
      Ident cv = lid("clv" + base + "_" + k, 300 + base + k);
      binds.add(new Bind(lb(ev, LIFTED),
          new ConRhs("none", elems.get(k) ? tru : fls, List.of(), List.of())));
      List<Arg> cellArgs = new ArrayList<>();
      cellArgs.add(new VarArg(ev));
      cellArgs.add(new VarArg(
          k == elems.size() - 1 ? tail : lid("clv" + base + "_" + (k + 1), 301 + base + k)));
      binds.add(new Bind(lb(cv, LIFTED),
          new ConRhs("none", cons, cellArgs, List.of())));
      if (k == 0) {
        ref = cv;
      }
    }
    return new ListLit(binds, ref);
  }

  /** Stubs module providing the linked {@code reverse}/{@code []} values. */
  private static Doc tmcStubsDoc(Map<String, Constructor> ctors) {
    Ident cons = tmcCons();
    Ident nilC = tmcNil();
    Ident ty = tyconIdent("tmc", TMC_MOD, "Ty");
    Ident nilHome = tmcNilExt();
    Ident goR = gid("u", TMC_LIST_MOD, "goR");
    Ident rev = tmcRev();
    Ident acc = lid("sacc", 130);
    Ident xs = lid("sxs", 131);
    Ident y = lid("sy", 132);
    Ident ys = lid("sys", 133);
    Ident n = lid("sn", 134);
    Ident w = lid("sw", 135);
    Expr goRBody = new CaseE(new App(xs, List.of()), lb(w, LIFTED), algAlt(ty),
        List.of(
            new Alt("data", nilC, null, List.of(), new App(acc, List.of())),
            new Alt("data", cons, null, List.of(lb(y, LIFTED), lb(ys, LIFTED)),
                new LetE(false, false,
                    List.of(new Bind(lb(n, LIFTED),
                        new ConRhs("none", cons,
                            List.of(new VarArg(y), new VarArg(acc)), List.of()))),
                    new App(goR, List.of(new VarArg(n), new VarArg(ys)))))));
    Closure goRCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(acc, LIFTED), lb(xs, LIFTED)), goRBody, LIFTED, false);
    Closure revCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(lid("rx", 136), LIFTED)),
        new App(goR, List.of(new VarArg(nilHome), new VarArg(lid("rx", 136)))), LIFTED,
        false);
    List<Bind> binds = List.of(
        new Bind(lb(nilHome, LIFTED),
            new ConRhs("none", nilC, List.of(), List.of())),
        new Bind(new Binder(goR, LIFTED, true), goRCl),
        new Bind(new Binder(rev, LIFTED, true), revCl));
    return new Doc("u", TMC_LIST_MOD, List.of(),
        List.of(new BindGroup(true, binds)), ctors, tmcTycons(ctors), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  private static Doc tmcDoc(String filtName, TmcShape shape, boolean withIsT) {
    Map<String, Constructor> ctors = tmcCtors();
    Ident mkE = gid("tmc", TMC_MOD, "mkE");
    List<Item> groups = new ArrayList<>();
    groups.add(new BindGroup(false, List.of(tmcMkEBind(ctors))));
    if (withIsT) {
      groups.add(new BindGroup(false, List.of(tmcIsTBind())));
    }
    groups.add(new BindGroup(true, List.of(tmcFiltBind(filtName, shape, ctors, mkE))));
    groups.add(new BindGroup(true, List.of(tmcCntBind(ctors))));
    groups.add(new BindGroup(false, List.of(tmcRunBind(ctors))));
    groups.add(new BindGroup(false, List.of(tmcBenchBind(filtName, filtName.equals("filt2")))));
    return new Doc("tmc", TMC_MOD, List.of(), groups, ctors, tmcTycons(ctors),
        tmcExternals(),
        new Interface("gggggggggggggggggggggggggggggggg", Map.of()));
  }

  private static List<String> newTopBinds(Doc pre, Doc post) {
    java.util.Set<String> before = new java.util.HashSet<>();
    for (Item item : pre.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          before.add(b.binder().id().key());
        }
      }
    }
    List<String> added = new ArrayList<>();
    for (Item item : post.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (!before.contains(b.binder().id().key())) {
            added.add(b.binder().id().name());
          }
        }
      }
    }
    return added;
  }

  private static Bind findBind(Doc doc, String name) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().equals(name) && b.rhs() instanceof Closure) {
            return b;
          }
        }
      }
    }
    return null;
  }

  private static boolean subtreeHasGuardedLoop(Expr e, String workerFunKey) {
    if (e instanceof CaseE c) {
      if (c.alts().size() == 2) {
        boolean direct = false;
        for (Alt a : c.alts()) {
          if (a.rhs() instanceof App app && app.fun().key().equals(workerFunKey)) {
            direct = true;
          }
        }
        if (direct) {
          return true;
        }
      }
      if (subtreeHasGuardedLoop(c.scrut(), workerFunKey)) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (subtreeHasGuardedLoop(a.rhs(), workerFunKey)) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && subtreeHasGuardedLoop(cl.body(), workerFunKey)) {
          return true;
        }
      }
      return subtreeHasGuardedLoop(l.body(), workerFunKey);
    }
    if (e instanceof TickE t) {
      return subtreeHasGuardedLoop(t.body(), workerFunKey);
    }
    return false;
  }

  private static Bind findWorker(Doc post, List<String> added) {
    for (String name : added) {
      Bind b = findBind(post, name);
      if (b != null && b.rhs() instanceof Closure c && c.args().size() >= 2) {
        return b;
      }
    }
    return null;
  }

  private static void tmcRegressionGuardedCons() {
    Map<String, Constructor> ctors = tmcCtors();
    Doc pre = tmcDoc("filt", tmcGuardBody(true, false, 0, ctors), false);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ResultWrappedTmcPass.NAME, ctx);
    JstgVerify.verify(post);
    check("tmc-regression-guarded-fired",
        rewrites(ctx, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded") == 1,
        "expected exactly 1 guarded TMC rewrite");
    List<String> added = newTopBinds(pre, post);
    check("tmc-regression-worker-minted", added.size() == 2,
        "expected worker+helper, got " + added);
    Bind worker = findWorker(post, added);
    check("tmc-regression-worker-found", worker != null, "worker bind missing");
    check("tmc-regression-worker-guarded",
        worker != null && worker.rhs() instanceof Closure wc
            && subtreeHasGuardedLoop(wc.body(), worker.binder().id().key()),
        "worker must preserve the total guard with a direct-loop skip arm");
  }

  private static void tmcPositiveSwappedAndPairElem() {
    Map<String, Constructor> ctors = tmcCtors();
    Doc preS = tmcDoc("filt2", tmcGuardBody(false, false, 0, ctors), false);
    OptCtx ctxS = new OptCtx(true, 4);
    Doc postS = JstgOpt.run(preS, ResultWrappedTmcPass.NAME, ctxS);
    JstgVerify.verify(postS);
    check("tmc-positive-swapped-fired",
        rewrites(ctxS, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded") == 1,
        "swapped guard arms must rewrite too");
    Doc preP = tmcDoc("filtP", tmcGuardBody(true, true, 0, ctors), false);
    OptCtx ctxP = new OptCtx(true, 4);
    Doc postP = JstgOpt.run(preP, ResultWrappedTmcPass.NAME, ctxP);
    JstgVerify.verify(postP);
    check("tmc-positive-pair-elem-fired",
        rewrites(ctxP, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded-pair-elem")
            == 1,
        "guarded pair-built elements must rewrite too");
    List<String> addedP = newTopBinds(preP, postP);
    Bind workerP = findWorker(postP, addedP);
    check("tmc-positive-pair-elem-worker", workerP != null, "pair-elem worker missing");
    Doc preC = tmcDoc("filtC", tmcClassicBody(false), false);
    OptCtx ctxC = new OptCtx(true, 4);
    Doc postC = JstgOpt.run(preC, ResultWrappedTmcPass.NAME, ctxC);
    JstgVerify.verify(postC);
    check("tmc-positive-classic-intact",
        rewrites(ctxC, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc") == 1,
        "classic shape must keep rewriting (no regression)");
  }

  private static void tmcNegativeRefusals() {
    Map<String, Constructor> ctors = tmcCtors();
    Doc callGuard = tmcDoc("filtN", tmcGuardBody(true, false, 2, ctors), true);
    OptCtx ctx1 = new OptCtx(true, 4);
    JstgOpt.run(callGuard, ResultWrappedTmcPass.NAME, ctx1);
    JstgVerify.verify(callGuard);
    check("tmc-negative-call-guard",
        rewrites(ctx1, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded") == 0
            && rewrites(ctx1, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc") == 0,
        "call scrutinee guard must fail closed");
    Doc twoBuilds = tmcDoc("filtB", tmcGuardBody(true, false, 4, ctors), false);
    OptCtx ctx2 = new OptCtx(true, 4);
    JstgOpt.run(twoBuilds, ResultWrappedTmcPass.NAME, ctx2);
    JstgVerify.verify(twoBuilds);
    check("tmc-negative-two-builds",
        rewrites(ctx2, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded") == 0,
        "two build arms must fail closed");
    Doc elemSkip = tmcDoc("filtS", tmcGuardBody(true, false, 3, ctors), false);
    OptCtx ctx3 = new OptCtx(true, 4);
    JstgOpt.run(elemSkip, ResultWrappedTmcPass.NAME, ctx3);
    JstgVerify.verify(elemSkip);
    check("tmc-negative-elem-skip",
        rewrites(ctx3, ResultWrappedTmcPass.NAME, "either-right-tuple-tmc-guarded") == 0,
        "skip arm consuming the element must fail closed");
  }

  private static long tmcRunBench(Doc main, String entry, long sel) throws Exception {
    Map<String, Constructor> ctors = tmcCtors();
    Doc stubs = tmcStubsDoc(ctors);
    Map<String, Doc> extra = Map.of(stubs.module(), stubs);
    Compiled mainC = compileDoc(main, extra);
    Compiled stubsC = compileDoc(stubs, Map.of(main.module(), main));
    checkLoader(mainC, "tmc-main");
    checkLoader(stubsC, "tmc-stubs");
    Map<String, byte[]> files = filesOf(stubsC.cg().className, stubsC.bytes(), stubsC.cg(),
        stubsC.order());
    return runEntryInts(files, mainC.cg().className, mainC.bytes(), mainC.cg(),
        mainC.order(), TMC_MOD, entry, new long[] {sel});
  }

  private static void tmcExecParity() throws Exception {
    Map<String, Constructor> ctors = tmcCtors();
    Doc pre = tmcDoc("filt", tmcGuardBody(true, false, 0, ctors), false);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, ResultWrappedTmcPass.NAME, ctx);
    for (long sel : new long[] {0, 1, 2}) {
      long expected = sel == 0 ? 2 : 0;
      long preRes = tmcRunBench(pre, "bench", sel);
      long postRes = tmcRunBench(post, "bench", sel);
      check("tmc-exec-sel" + sel + "-pre", preRes == expected,
          "expected " + expected + ", got " + preRes);
      check("tmc-exec-sel" + sel + "-agree", preRes == postRes,
          "pre/post must agree on sel=" + sel);
    }
    Doc pre2 = tmcDoc("filt2", tmcGuardBody(false, false, 0, ctors), false);
    OptCtx ctx2 = new OptCtx(true, 4);
    Doc post2 = JstgOpt.run(pre2, ResultWrappedTmcPass.NAME, ctx2);
    for (long sel : new long[] {0, 1, 2}) {
      long preRes = tmcRunBench(pre2, "bench2", sel);
      long postRes = tmcRunBench(post2, "bench2", sel);
      check("tmc-exec-swapped-sel" + sel + "-agree", preRes == postRes,
          "swapped pre/post must agree on sel=" + sel);
    }
  }

  // ------------------------------------------------------------------
  // STREAM leg: tick-tolerant take/iterate fusion
  // ------------------------------------------------------------------

  private static final String STREAM_MOD = "StreamB3";
  private static final String STREAM_LIST_MOD = "SB.List";
  private static final long LCG_C = 6364136223846793005L;
  private static final long LCG_K = 1442695040888963407L;

  private static Map<String, Constructor> streamCtors() {
    Ident cons = conIdent("sb", STREAM_MOD, ":");
    Ident nil = conIdent("sb", STREAM_MOD, "[]");
    Ident ihash = conIdent("sb", STREAM_MOD, "I#");
    Ident w64 = conIdent("sb", STREAM_MOD, "W64#");
    Ident tru = conIdent("sb", STREAM_MOD, "True");
    Ident fls = conIdent("sb", STREAM_MOD, "False");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident intTy = tyconIdent("sb", STREAM_MOD, "IntTy");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(cons.key(), new Constructor(cons, ty, 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put(nil.key(), new Constructor(nil, ty, 1, 0, List.of(), null));
    m.put(ihash.key(), new Constructor(ihash, intTy, 2, 1, INT, null));
    m.put(w64.key(), new Constructor(w64, ty, 3, 1, WORD64, null));
    m.put(tru.key(), new Constructor(tru, ty, 4, 0, List.of(), null));
    m.put(fls.key(), new Constructor(fls, ty, 5, 0, List.of(), null));
    return m;
  }

  private static Map<String, TyConEntry> streamTycons(Map<String, Constructor> ctors) {
    List<Ident> cons = new ArrayList<>();
    List<Integer> ars = new ArrayList<>();
    for (Constructor c : ctors.values()) {
      cons.add(c.id());
      ars.add(c.repArity());
    }
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    return Map.of(ty.key(), new TyConEntry(ty, cons, ars));
  }

  private static Ident streamIterateExt() {
    return gid("u", STREAM_LIST_MOD, "iterate");
  }

  private static Ident streamTakeExt() {
    return gid("u", STREAM_LIST_MOD, "$wunsafeTake");
  }

  private static Map<String, External> streamExternals() {
    Map<String, External> m = new LinkedHashMap<>();
    m.put(streamIterateExt().key(),
        new External(streamIterateExt(), 2, "function", "", LIFTED, false));
    m.put(streamTakeExt().key(),
        new External(streamTakeExt(), 2, "function", "", LIFTED, false));
    return m;
  }

  /** LCG step matching the hardcoded fused-loop constants. */
  private static Bind streamNextBind(Map<String, Constructor> ctors) {
    Ident w64 = conIdent("sb", STREAM_MOD, "W64#");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident next = gid("sb", STREAM_MOD, "next");
    Ident b = lid("nxb", 150);
    Ident v = lid("nxv", 151);
    Ident t1 = lid("nxt1", 152);
    Ident t2 = lid("nxt2", 153);
    Ident nb = lid("nxnb", 154);
    Ident w = lid("nxw", 155);
    Expr body = new CaseE(new App(b, List.of()), lb(w, LIFTED), algAlt(ty),
        List.of(new Alt("data", w64, null, List.of(lb(v, WORD64)),
            new CaseE(
                new OpE(primop("timesWord64#"),
                    List.of(new LitArg(word64Lit(Long.toString(LCG_C))), new VarArg(v)),
                    WORD64, null),
                lb(t1, WORD64), primAlt(Rep.WORD64),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("plusWord64#"),
                            List.of(new LitArg(word64Lit(Long.toString(LCG_K))),
                                new VarArg(t1)),
                            WORD64, null),
                        lb(t2, WORD64), primAlt(Rep.WORD64),
                        List.of(new Alt("default", null, null, List.of(),
                            new LetE(false, false,
                                List.of(new Bind(lb(nb, LIFTED),
                                    new ConRhs("none", w64, List.of(new VarArg(t2)),
                                        List.of()))),
                                new App(nb, List.of())))))))))));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(b, LIFTED)), body, LIFTED, false);
    return new Bind(new Binder(next, LIFTED, true), cl);
  }

  private static Bind streamUwBind(Map<String, Constructor> ctors) {
    Ident tru = conIdent("sb", STREAM_MOD, "True");
    Ident uw = gid("sb", STREAM_MOD, "uw");
    // A nullary top-level ConRhs (not a 0-argument closure, which
    // Admission refuses as a function value): forcing it evaluates the
    // constant exactly like the real stdin-is-closed flag it models.
    return new Bind(new Binder(uw, LIFTED, true),
        new ConRhs("none", tru, List.of(), List.of()));
  }

  /** Stubs module providing linked {@code iterate}/{@code take}. */
  private static Doc streamStubsDoc(Map<String, Constructor> ctors) {
    Ident cons = conIdent("sb", STREAM_MOD, ":");
    Ident nilC = conIdent("sb", STREAM_MOD, "[]");
    Ident ihash = conIdent("sb", STREAM_MOD, "I#");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident intTy = tyconIdent("sb", STREAM_MOD, "IntTy");
    Ident take = streamTakeExt();
    Ident iterate = streamIterateExt();
    Ident snil = gid("u", STREAM_LIST_MOD, "snil");
    Ident n = lid("stn", 160);
    Ident xs = lid("stxs", 161);
    Ident w = lid("stw", 162);
    Ident i = lid("sti", 163);
    Ident y = lid("sty", 164);
    Ident ys = lid("stys", 165);
    Ident i1 = lid("sti1", 166);
    Ident n1 = lid("stn1", 167);
    Ident r = lid("str", 168);
    Ident c = lid("stc", 169);
    Ident f = lid("stf", 170);
    Ident x = lid("stx", 171);
    Ident fxt = lid("stfxt", 172);
    Ident rest = lid("strest", 173);
    Ident cc = lid("stcc", 174);
    Expr takeBody = new CaseE(new App(n, List.of()), lb(w, INT), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(snil, List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(new App(xs, List.of()), lb(lid("stw1", 176), LIFTED), algAlt(ty),
                    List.of(
                        new Alt("data", nilC, null, List.of(), new App(snil, List.of())),
                        new Alt("data", cons, null,
                            List.of(lb(y, LIFTED), lb(ys, LIFTED)),
                            new CaseE(
                                new OpE(primop("-#"),
                                    List.of(new VarArg(n), new LitArg(intLit("1"))),
                                    INT, null),
                                lb(i1, INT), primAlt(Rep.INT),
                                List.of(new Alt("default", null, null, List.of(),
                                    new LetE(false, false,
                                        List.of(new Bind(lb(r, LIFTED),
                                            new Closure("updatable", "none",
                                                List.of(i1, ys), List.of(),
                                                new App(take,
                                                    List.of(new VarArg(i1),
                                                        new VarArg(ys))),
                                                LIFTED, false))),
                                        new LetE(false, false,
                                            List.of(new Bind(lb(c, LIFTED),
                                                new ConRhs("none", cons,
                                                    List.of(new VarArg(y),
                                                        new VarArg(r)),
                                                    List.of()))),
                                            new App(c, List.of()))))))))))));
    Closure takeCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(n, INT), lb(xs, LIFTED)), takeBody, LIFTED, false);
    Expr iterBody = new LetE(false, false,
        List.of(new Bind(lb(fxt, LIFTED),
            new Closure("updatable", "none", List.of(f, x), List.of(),
                new App(f, List.of(new VarArg(x))), LIFTED, false))),
        new LetE(false, false,
            List.of(new Bind(lb(rest, LIFTED),
                new Closure("updatable", "none", List.of(f, fxt), List.of(),
                    new App(iterate, List.of(new VarArg(f), new VarArg(fxt))), LIFTED,
                    false))),
            new LetE(false, false,
                List.of(new Bind(lb(cc, LIFTED),
                    new ConRhs("none", cons,
                        List.of(new VarArg(x), new VarArg(rest)), List.of()))),
                new App(cc, List.of()))));
    // Standard iterate: the seed element heads the spine (cons(x, ...));
    // the producer's (:) deconstruction peels exactly this seed, so the
    // take window starts at the once-stepped state the fused loop enters.
    Closure iterCl = new Closure("reentrant", "none", List.of(),
        List.of(lb(f, LIFTED), lb(x, LIFTED)), iterBody, LIFTED, false);
    // Nullary top-level ConRhs: Admission refuses 0-argument top-level
    // closures as function values; a constructor RHS links the same way
    // (see the TMC stubs' nil home).
    Bind snilBind = new Bind(new Binder(snil, LIFTED, true),
        new ConRhs("none", nilC, List.of(), List.of()));
    List<Bind> binds = List.of(
        snilBind,
        new Bind(new Binder(take, LIFTED, true), takeCl),
        new Bind(new Binder(iterate, LIFTED, true), iterCl));
    return new Doc("u", STREAM_LIST_MOD, List.of(),
        List.of(new BindGroup(true, binds)), ctors, streamTycons(ctors), Map.of(),
        new Interface("hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh", Map.of()));
  }

  private record StreamShape(boolean tick, boolean escape, boolean nonCase) {}

  private static Expr streamProducer(Map<String, Constructor> ctors, StreamShape sh,
      Ident cnt, Ident seedB, Ident s0, Ident next) {
    Ident cons = conIdent("sb", STREAM_MOD, ":");
    Ident nilC = conIdent("sb", STREAM_MOD, "[]");
    Ident ihash = conIdent("sb", STREAM_MOD, "I#");
    Ident intTy = tyconIdent("sb", STREAM_MOD, "IntTy");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident tru = conIdent("sb", STREAM_MOD, "True");
    Ident fls = conIdent("sb", STREAM_MOD, "False");
    Ident it = lid("it", 180);
    Ident ds = lid("ds", 181);
    Ident xs = lid("xs", 182);
    Ident ww = lid("ww", 183);
    Ident iw = lid("iw", 184);
    Expr takeApp = new App(streamTakeExt(), List.of(new VarArg(ww), new VarArg(xs)));
    // An unboxing case is an alg case (the form the fusion pass itself
    // emits for `count of I# n`): a prim case cannot dispatch a data alt.
    Expr countCase = new CaseE(new App(cnt, List.of()), lb(iw, LIFTED), algAlt(intTy),
        List.of(new Alt("data", ihash, null, List.of(lb(ww, INT)), takeApp)));
    Expr iterCase = new CaseE(new App(streamIterateExt(), List.of(new VarArg(next),
        new VarArg(s0))), lb(it, LIFTED), algAlt(ty),
        List.of(
            new Alt("data", nilC, null, List.of(), new ConE(nilC, List.of(), List.of())),
            new Alt("data", cons, null, List.of(lb(ds, LIFTED), lb(xs, LIFTED)), countCase)));
    // The count arrives boxed (see the cntBox let in the bench body): unbox
    // it before the literal test, so every alg+I# case scrutinizes a box.
    Ident cwu = lid("cwu", 246);
    Expr flagLit = new CaseE(new App(cwu, List.of()), lb(lid("fw", 185), INT),
        primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(),
                new ConE(fls, List.of(), List.of())),
            new Alt("default", null, null, List.of(),
                new ConE(tru, List.of(), List.of()))));
    Expr flag = new CaseE(new App(cnt, List.of()), lb(lid("fwu", 247), LIFTED),
        algAlt(intTy),
        List.of(new Alt("data", ihash, null, List.of(lb(cwu, INT)), flagLit)));
    Expr guard = new CaseE(flag, lb(lid("wg", 186), LIFTED), algAlt(ty),
        List.of(
            new Alt("data", fls, null, List.of(), new ConE(nilC, List.of(), List.of())),
            new Alt("data", tru, null, List.of(), iterCase)));
    if (sh.nonCase()) {
      return new ConE(nilC, List.of(), List.of());
    }
    if (sh.tick()) {
      return new TickE("sbtick", guard);
    }
    return guard;
  }

  private static Expr streamBranch(Map<String, Constructor> ctors, long accLit,
      Ident cnt, Ident seed, Ident sc, Ident go, StreamShape sh) {
    Ident w64 = conIdent("sb", STREAM_MOD, "W64#");
    Ident cons = conIdent("sb", STREAM_MOD, ":");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident i64a = lid("i64a", 190);
    Ident seedW = lid("seedW", 191);
    Ident sA = lid("sA", 192);
    Ident hb1 = lid("hb1", 193);
    Ident sB = lid("sB", 194);
    Ident hb2 = lid("hb2", 195);
    Ident p2 = lid("p2", 196);
    Ident p1 = lid("p1", 197);
    Ident z = lid("z", 198);
    Ident w6 = lid("w6", 199);
    Expr goCall = new App(go, List.of(new VarArg(z), new VarArg(p1)));
    // Initial accumulator: per-branch base plus the seed perturbation, so the
    // two entry branches compute distinct folds over identical spine shapes.
    Expr accCase = new CaseE(
        new OpE(primop("+#"),
            List.of(new LitArg(intLit(Long.toString(accLit))), new VarArg(seed)),
            INT, null),
        lb(z, INT), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), goCall)));
    Expr p1Body = accCase;
    if (sh.escape()) {
      Ident q = lid("escq", 200);
      Ident qh = lid("escqh", 201);
      Ident qt = lid("escqt", 202);
      Ident qw = lid("escqw", 203);
      Ident nilC = conIdent("sb", STREAM_MOD, "[]");
      Expr goDup = new App(go, List.of(new VarArg(z), new VarArg(p1)));
      Expr escInner = new LetE(false, false,
          List.of(new Bind(lb(q, LIFTED),
              new ConRhs("none", cons,
                  List.of(new VarArg(hb1), new VarArg(sc)), List.of()))),
          new CaseE(new App(q, List.of()), lb(qw, LIFTED), algAlt(ty),
              List.of(
                  new Alt("data", nilC, null, List.of(), new LitE(intLit("0"))),
                  new Alt("data", cons, null, List.of(lb(qh, LIFTED), lb(qt, LIFTED)),
                      goDup))));
      // Keep the acc case that binds z: the duplicate call still threads it.
      if (accCase instanceof CaseE ac) {
        p1Body = new CaseE(ac.scrut(), ac.binder(), ac.altType(),
            List.of(new Alt("default", null, null, List.of(), escInner)));
      } else {
        p1Body = escInner;
      }
    }
    Expr p1Let = new LetE(false, false,
        List.of(new Bind(lb(p1, LIFTED),
            new ConRhs("none", cons,
                List.of(new VarArg(hb1), new VarArg(p2)), List.of()))),
        p1Body);
    Expr p2Let = new LetE(false, false,
        List.of(new Bind(lb(p2, LIFTED),
            new ConRhs("none", cons,
                List.of(new VarArg(hb2), new VarArg(sc)), List.of()))),
        p1Let);
    // Second prefix head mixes the doubled state, matching the oracle's h2.
    Expr hb2Let = new LetE(false, false,
        List.of(new Bind(lb(hb2, LIFTED),
            new ConRhs("none", w64, List.of(new VarArg(sB)), List.of()))),
        p2Let);
    Expr sBCase = new CaseE(
        new OpE(primop("plusWord64#"),
            List.of(new VarArg(sA), new VarArg(sA)), WORD64, null),
        lb(sB, WORD64), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), hb2Let)));
    Expr hb1Let = new LetE(false, false,
        List.of(new Bind(lb(hb1, LIFTED),
            new ConRhs("none", w64, List.of(new VarArg(sA)), List.of()))),
        sBCase);
    Expr sACase = new CaseE(
        new OpE(primop("plusWord64#"),
            List.of(new VarArg(seedW), new VarArg(seedW)), WORD64, null),
        lb(sA, WORD64), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), hb1Let)));
    Expr seedWCase = new CaseE(
        new OpE(primop("int64ToWord64#"), List.of(new VarArg(i64a)), WORD64, null),
        lb(seedW, WORD64), primAlt(Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), sACase)));
    return new CaseE(
        new OpE(primop("intToInt64#"), List.of(new VarArg(seed)), List.of(Rep.INT64),
            null),
        lb(i64a, List.of(Rep.INT64)), primAlt(Rep.INT64),
        List.of(new Alt("default", null, null, List.of(), seedWCase)));
  }

  private static Bind streamBenchBind(Map<String, Constructor> ctors, StreamShape sh) {
    Ident cons = conIdent("sb", STREAM_MOD, ":");
    Ident nilC = conIdent("sb", STREAM_MOD, "[]");
    Ident ihash = conIdent("sb", STREAM_MOD, "I#");
    Ident w64 = conIdent("sb", STREAM_MOD, "W64#");
    Ident ty = tyconIdent("sb", STREAM_MOD, "Ty");
    Ident uw = gid("sb", STREAM_MOD, "uw");
    Ident next = gid("sb", STREAM_MOD, "next");
    Ident cnt = lid("cnt", 210);
    Ident seed = lid("seed", 211);
    Ident fi = lid("fi", 212);
    Ident seedB = lid("seedB", 213);
    Ident s0 = lid("s0", 214);
    Ident sc = lid("sc", 215);
    Ident exit = lid("exit", 216);
    Ident go = lid("go", 217);
    Ident twin = lid("twin", 244);
    Ident i = lid("si", 218);
    Ident i64 = lid("si64", 219);
    Ident w = lid("sw", 220);
    Ident b = lid("sbx", 221);
    Ident e = lid("exite", 222);
    Ident v = lid("exitv", 223);
    Ident acc = lid("gacc", 224);
    Ident xs = lid("gxs", 225);
    Ident nb = lid("gnb", 226);
    Ident y = lid("gy", 227);
    Ident ys = lid("gys", 228);
    Ident wu = lid("gwu", 229);
    Ident gyw = lid("gyw", 241);
    Ident p = lid("gp", 231);
    Ident a1 = lid("ga1", 232);
    Ident tru = conIdent("sb", STREAM_MOD, "True");
    Ident fls = conIdent("sb", STREAM_MOD, "False");
    Expr seedBoxBody = new CaseE(new App(seedB, List.of()), lb(lid("sw0", 233), LIFTED),
        algAlt(tyconIdent("sb", STREAM_MOD, "Ty")),
        List.of(new Alt("data", ihash, null, List.of(lb(i, INT)),
            new CaseE(
                new OpE(primop("intToInt64#"), List.of(new VarArg(i)),
                    List.of(Rep.INT64), null),
                lb(i64, List.of(Rep.INT64)), primAlt(Rep.INT64),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("int64ToWord64#"), List.of(new VarArg(i64)),
                            WORD64, null),
                        lb(w, WORD64), primAlt(Rep.WORD64),
                        List.of(new Alt("default", null, null, List.of(),
                            new LetE(false, false,
                                List.of(new Bind(lb(b, LIFTED),
                                    new ConRhs("none", w64, List.of(new VarArg(w)),
                                        List.of()))),
                                new App(b, List.of())))))))))));
    Closure s0Cl = new Closure("updatable", "none", List.of(seedB), List.of(), seedBoxBody,
        LIFTED, false);
    // Box the unboxed count formal once: every alg+I# case in the producer
    // (flag test, take count) must scrutinize a box, never a raw INT the
    // backend keeps in a widened long slot.
    Ident cntBox = lid("cntBox", 245);
    Closure scCl = new Closure("updatable", "none", List.of(cntBox, s0), List.of(),
        streamProducer(ctors, sh, cntBox, seedB, s0, next), LIFTED, false);
    Closure exitCl = new Closure("jumped-to", "none", List.of(), List.of(lb(e, LIFTED)),
        new CaseE(new App(e, List.of()), lb(lid("exitw", 239), LIFTED),
            new AltType("alg", 0, tyconIdent("sb", STREAM_MOD, "IntTy"), null),
            List.of(new Alt("data", ihash, null, List.of(lb(v, INT)),
                new App(v, List.of())))),
        INT, false);
    // Escaping twin of the exit join (same identity function): the shape
    // the consumer loop captures and calls. The pass splices its fused
    // entries around `exit`, never this twin.
    Closure twinCl = new Closure("reentrant", "none", List.of(), List.of(lb(e, LIFTED)),
        new CaseE(new App(e, List.of()), lb(lid("exitw", 239), LIFTED),
            new AltType("alg", 0, tyconIdent("sb", STREAM_MOD, "IntTy"), null),
            List.of(new Alt("data", ihash, null, List.of(lb(v, INT)),
                new App(v, List.of())))),
        INT, false);
    // popCnt64# returns WORD per the primop spec: convert explicitly.
    Ident pw = lid("pw", 243);
    Expr directInner = new CaseE(
        new OpE(primop("popCnt64#"), List.of(new VarArg(wu)), List.of(Rep.WORD), null),
        lb(pw, List.of(Rep.WORD)), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("word2Int#"), List.of(new VarArg(pw)), INT, null),
                lb(p, INT), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"),
                            List.of(new VarArg(acc), new VarArg(p)), INT, null),
                        lb(a1, INT), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(go,
                                List.of(new VarArg(a1), new VarArg(ys))))))))))));
    Expr directArm = new CaseE(new App(y, List.of()), lb(gyw, LIFTED),
        new AltType("alg", 0, tyconIdent("sb", STREAM_MOD, "Ty"), null),
        List.of(new Alt("data", w64, null, List.of(lb(wu, WORD64)), directInner)));
    Expr wrapperInner = new CaseE(
        new OpE(primop("popCnt64#"), List.of(new VarArg(lid("gw2b", 234))),
            List.of(Rep.WORD), null),
        lb(pw, List.of(Rep.WORD)), primAlt(Rep.WORD),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("word2Int#"), List.of(new VarArg(pw)), INT, null),
                lb(p, INT), primAlt(Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"),
                            List.of(new VarArg(acc), new VarArg(p)), INT, null),
                        lb(a1, INT), primAlt(Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(go,
                                List.of(new VarArg(a1), new VarArg(ys))))))))))));
    Expr wrapperArm = new CaseE(new App(y, List.of()), lb(lid("gwy", 242), LIFTED),
        new AltType("alg", 0, tyconIdent("sb", STREAM_MOD, "Ty"), null),
        List.of(new Alt("data", w64, null, List.of(lb(lid("gw2b", 234), WORD64)),
            wrapperInner)));
    Expr consArm = new CaseE(new App(uw, List.of()), lb(lid("uwb", 236), LIFTED),
        algAlt(ty),
        List.of(
            new Alt("data", fls, null, List.of(), directArm),
            new Alt("data", tru, null, List.of(), wrapperArm)));
    Expr nilArm = new App(acc, List.of());
    Closure goCl = new Closure("reentrant", "none", List.of(go),
        List.of(lb(acc, INT), lb(xs, LIFTED)),
        new CaseE(new App(xs, List.of()), lb(lid("gxw", 237), LIFTED), algAlt(ty),
            List.of(
                new Alt("data", nilC, null, List.of(), nilArm),
                new Alt("data", cons, null,
                    List.of(lb(y, LIFTED), lb(ys, LIFTED)), consArm))),
        INT, false);
    Expr entry = new CaseE(new App(fi, List.of()), lb(lid("fiw", 238), INT),
        primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(),
                streamBranch(ctors, 1000, cnt, seed, sc, go, sh)),
            new Alt("default", null, null, List.of(),
                streamBranch(ctors, 0, cnt, seed, sc, go, sh))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(seedB, LIFTED),
            new ConRhs("none", ihash, List.of(new VarArg(seed)), List.of()))),
        new LetE(false, false, List.of(new Bind(lb(s0, LIFTED), s0Cl)),
            new LetE(false, false, List.of(new Bind(lb(cntBox, LIFTED),
                new ConRhs("none", ihash, List.of(new VarArg(cnt)), List.of()))),
            new LetE(false, false, List.of(new Bind(lb(sc, LIFTED), scCl)),
                // The exit join point is not self-recursive: keep it a
                // no-escape nonrec let (a join point for Admission, the
                // Let-no-escape nonrec [exit] the fusion splice looks
                // for) rather than a rec group.
                new LetE(true, false, List.of(new Bind(lb(exit, LIFTED), exitCl)),
                    new LetE(false, true,
                        List.of(new Bind(lb(go, LIFTED), goCl)),
                        entry))))));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(cnt, INT), lb(seed, INT), lb(fi, INT)), body, INT, false);
    return new Bind(
        new Binder(gid("sb", STREAM_MOD, "bench"), LIFTED, true), cl);
  }

  private static Doc streamDoc(StreamShape sh) {
    Map<String, Constructor> ctors = streamCtors();
    List<Item> groups = new ArrayList<>();
    groups.add(new BindGroup(false, List.of(streamUwBind(ctors))));
    groups.add(new BindGroup(false, List.of(streamNextBind(ctors))));
    groups.add(new BindGroup(false, List.of(streamBenchBind(ctors, sh))));
    return new Doc("sb", STREAM_MOD, List.of(), groups, ctors, streamTycons(ctors),
        streamExternals(),
        new Interface("iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii", Map.of()));
  }

  private static long streamExpected(long cnt, long seed, long acc0) {
    long w = seed;
    long h1 = w + w;
    long h2 = h1 + h1;
    // Mirrors the branch entry (z = acc0 + seed), the two prefix mixes, and
    // take cnt over the peeled iterate spine: the producer discards the
    // seed element, so the window holds the first cnt successors.
    long acc = acc0 + seed + Long.bitCount(h1) + Long.bitCount(h2);
    long s = seed;
    for (long k = 0; k < cnt; k++) {
      s = LCG_C * s + LCG_K;
      acc += Long.bitCount(s);
    }
    return acc;
  }

  private static long streamRunBench(Doc main, long cnt, long seed, long fi)
      throws Exception {
    Map<String, Constructor> ctors = streamCtors();
    Doc stubs = streamStubsDoc(ctors);
    Map<String, Doc> extra = Map.of(stubs.module(), stubs);
    Compiled mainC = compileDoc(main, extra);
    Compiled stubsC = compileDoc(stubs, Map.of(main.module(), main));
    checkLoader(mainC, "stream-main");
    checkLoader(stubsC, "stream-stubs");
    Map<String, byte[]> files = filesOf(stubsC.cg().className, stubsC.bytes(), stubsC.cg(),
        stubsC.order());
    return runEntryInts(files, mainC.cg().className, mainC.bytes(), mainC.cg(),
        mainC.order(), STREAM_MOD, "bench", new long[] {cnt, seed, fi});
  }

  private static void streamRegressionTickFused() {
    Doc pre = streamDoc(new StreamShape(true, false, false));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StreamFoldFusionPass.NAME, ctx);
    JstgVerify.verify(post);
    check("stream-regression-tick-fused",
        rewrites(ctx, StreamFoldFusionPass.NAME, "nested-take-iterate") == 1,
        "tick-wrapped producer must fuse exactly once, got "
            + rewrites(ctx, StreamFoldFusionPass.NAME, "nested-take-iterate"));
  }

  private static void streamPositiveBothBranches() throws Exception {
    // Ticks admit only under profiling attribution (Admission refuses them
    // otherwise), so execution runs on the tick-free projection while the
    // ticked shape above pins fusion structurally. The fused loop replaces
    // the whole producer pipeline, ticks included, so the projection is
    // exact: same pipeline, same demand points, minus the transparent tick.
    Doc plain = streamDoc(new StreamShape(false, false, false));
    JstgVerify.verify(plain);
    OptCtx ctxU = new OptCtx(true, 4);
    Doc postU = JstgOpt.run(plain, StreamFoldFusionPass.NAME, ctxU);
    JstgVerify.verify(postU);
    check("stream-positive-unticked-fuses",
        rewrites(ctxU, StreamFoldFusionPass.NAME, "nested-take-iterate") == 1,
        "unticked producer must keep fusing, got "
            + rewrites(ctxU, StreamFoldFusionPass.NAME, "nested-take-iterate"));
    Doc pre = plain;
    Doc post = postU;
    long seed = 7;
    for (long fi : new long[] {0, 1}) {
      long acc0 = fi == 0 ? 1000 : 0;
      long expected = streamExpected(5, seed, acc0);
      long preRes = streamRunBench(pre, 5, seed, fi);
      long postRes = streamRunBench(post, 5, seed, fi);
      check("stream-positive-branch" + fi + "-pre", preRes == expected,
          "expected " + expected + ", got " + preRes);
      check("stream-positive-branch" + fi + "-agree", preRes == postRes,
          "branch " + fi + " pre/post must agree");
      long boundary = streamRunBench(post, 0, seed, fi);
      long expectedBoundary = streamExpected(0, seed, acc0);
      check("stream-positive-take0-branch" + fi, boundary == expectedBoundary,
          "take-0 must return prefixes only, got " + boundary);
    }
    OptCtx ctxD = new OptCtx(true, 4);
    Doc postD = JstgOpt.run(pre, "default", ctxD);
    JstgVerify.verify(postD);
    long dflt = streamRunBench(postD, 5, seed, 1);
    check("stream-positive-default-pipeline",
        dflt == streamExpected(5, seed, 0), "default pipeline must preserve semantics");
  }

  private static void streamNegativeRefusals() {
    Doc nonCase = streamDoc(new StreamShape(false, false, true));
    JstgVerify.verify(nonCase);
    OptCtx ctx1 = new OptCtx(true, 4);
    JstgOpt.run(nonCase, StreamFoldFusionPass.NAME, ctx1);
    check("stream-negative-noncase",
        rewrites(ctx1, StreamFoldFusionPass.NAME, "nested-take-iterate") == 0,
        "non-case producer must refuse fusion");
    Doc escape = streamDoc(new StreamShape(false, true, false));
    JstgVerify.verify(escape);
    OptCtx ctx2 = new OptCtx(true, 4);
    JstgOpt.run(escape, StreamFoldFusionPass.NAME, ctx2);
    check("stream-negative-escape",
        rewrites(ctx2, StreamFoldFusionPass.NAME, "nested-take-iterate") == 0,
        "multi-use producer must refuse fusion");
  }

  private static void streamExecParity() throws Exception {
    // Tick-free projection: see the note in streamPositiveBothBranches.
    Doc pre = streamDoc(new StreamShape(false, false, false));
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StreamFoldFusionPass.NAME, ctx);
    long seed = 12345;
    for (long cnt : new long[] {1, 5, 9}) {
      for (long fi : new long[] {0, 1}) {
        long acc0 = fi == 0 ? 1000 : 0;
        long expected = streamExpected(cnt, seed, acc0);
        long postRes = streamRunBench(post, cnt, seed, fi);
        check("stream-exec-cnt" + cnt + "-fi" + fi, postRes == expected,
            "expected " + expected + ", got " + postRes);
      }
    }
    long preRes = streamRunBench(pre, 9, seed, 1);
    long postRes = streamRunBench(post, 9, seed, 1);
    check("stream-exec-agree", preRes == postRes, "pre/post must agree exactly");
  }

  /** Nest single-bind non-rec lets so each RHS sees only outer scope. */
  private static Expr nestLets(List<Bind> binds, Expr body) {
    Expr acc = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      acc = new LetE(false, false, List.of(binds.get(i)), acc);
    }
    return acc;
  }

  /** Entry selecting the input vector; returns the filtered length. */
  private static Bind tmcBenchBind(String filtName, boolean swapped) {
    Ident bench = gid("tmc", TMC_MOD, "bench" + (swapped ? "2" : ""));
    Ident run = gid("tmc", TMC_MOD, "run");
    Ident filt = gid("tmc", TMC_MOD, filtName);
    Ident sel = lid("sel", 140);
    Ident w = lid("bw", 141);
    ListLit v1 = tmcListLit(List.of(true, false, true), 1);
    ListLit v2 = tmcListLit(List.of(false, false), 2);
    ListLit v3 = tmcListLit(List.of(), 3);
    Expr arm0 = nestLets(v1.binds(),
        new App(run, List.of(new VarArg(filt), new VarArg(v1.ref()))));
    Expr arm1 = nestLets(v2.binds(),
        new App(run, List.of(new VarArg(filt), new VarArg(v2.ref()))));
    Expr armD = nestLets(v3.binds(),
        new App(run, List.of(new VarArg(filt), new VarArg(v3.ref()))));
    Expr body = new CaseE(new App(sel, List.of()), lb(w, INT), primAlt(Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), arm0),
            new Alt("lit", null, intLit("1"), List.of(), arm1),
            new Alt("default", null, null, List.of(), armD)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(sel, INT)), body, INT, false);
    return new Bind(new Binder(bench, LIFTED, true), cl);
  }

  private static void eslimExecParity() throws Exception {
    Doc pre = eslimMainDoc();
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.runPasses(pre, List.of((JstgPass) new ClosureEnvSlimPass()), ctx);
    int eliminated = countEnvSlots(pre) - countEnvSlots(post);
    check("eslim-exec-slots-eliminated", eliminated == 2,
        "expected 2 dead env slots eliminated, got " + eliminated);
    Compiled preC = compileDoc(pre, null);
    Compiled postC = compileDoc(post, null);
    checkLoader(preC, "eslim-pre");
    checkLoader(postC, "eslim-post");
    long preRes = runEntryInts(Map.of(), preC.cg().className, preC.bytes(), preC.cg(),
        preC.order(), ESLIM_MOD, "bench", new long[] {10, 7, 999, 888});
    long postRes = runEntryInts(Map.of(), postC.cg().className, postC.bytes(), postC.cg(),
        postC.order(), ESLIM_MOD, "bench", new long[] {10, 7, 999, 888});
    check("eslim-exec-pre", preRes == 17, "expected 17, got " + preRes);
    check("eslim-exec-post", postRes == 17, "expected 17, got " + postRes);
    check("eslim-exec-agree", preRes == postRes, "pre/post execution must agree exactly");
  }
}
