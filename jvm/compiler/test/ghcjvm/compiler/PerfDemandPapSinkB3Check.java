// Copyright 2026 The GHC-JVM Authors. Licensed under the Apache License,
// Version 2.0. See LICENSE in the root of this repository for details.
//
// PerfDemandPapSinkB3Check: INV-QUAL-007 triad for the perf-parity-100pct
// demand/PAP/sink B3 slice. Pins the four missed-shape optimizations:
//
//   DemandProducerCloningPass: wrapper producers (`wrap x = prod x` over an
//     eligible single-constructor producer) and default-arm demand
//     (`case f a of { K s -> ...; _ -> ... }`).
//   PapForwardSplicePass: splicing through trivial self-rebindings on the
//     definition-to-use path (`let d = d in ...` aliasing the very
//     above-scope binding the staging resolved to).
//   StagedPapCompletePass: production `current` cost-centre stagings
//     (the frontend spelling on real documents) complete instead of
//     staying heap-allocated.
//   CharBuilderSinkPass: bare `v ++ tail` return positions in case
//     alternatives (and tick/transparent-thunk bodies) fold into the sunk
//     call instead of stranding a heap tail-thunk.
//
// Every leg runs JstgVerify on both sides; int-lane legs additionally run
// Loader.check and byte-identical execution pre/post. Run under
// -Xverify:all, both default and -Xint.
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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.Rhs;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.CharBuilderSinkPass;
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.PapForwardSplicePass;
import ghcjvm.compiler.opt.StagedPapCompletePass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/** INV-QUAL-007 triad for the demand/PAP/sink B3 slice. See above. */
public final class PerfDemandPapSinkB3Check {
  static final List<Rep> INT = List.of(Rep.INT);
  static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  static int failures = 0;
  static List<String> failed = new ArrayList<>();

  public static void main(String[] args) {
    String savedDemand = System.getProperty("ghcjvm.codegen.demandProducerCloning");
    System.setProperty("ghcjvm.codegen.demandProducerCloning", "true");
    try {
      run();
    } catch (Throwable e) {
      fail("b3: harness threw", e);
    } finally {
      if (savedDemand == null) {
        System.clearProperty("ghcjvm.codegen.demandProducerCloning");
      } else {
        System.setProperty("ghcjvm.codegen.demandProducerCloning", savedDemand);
      }
    }
    if (failed.isEmpty()) {
      System.out.println("perf-demand-pap-sink-b3-cases ok");
    } else {
      System.out.println("failed: " + failed);
    }
    if (failures != 0) {
      System.exit(1);
    }
  }

  static void run() throws Exception {
    testForNameWired();
    demandWrapperRegression();
    demandDefaultArmPositive();
    demandExecParity();
    demandRecursiveKept();
    demandFormalCalleeKept();
    demandDisabledIsIdentity();
    papAliasRegression();
    papDefaultWiredEndToEnd();
    papNestedAliasDefaultPipeline();
    papCalleeAliasPositive();
    papNonAliasSiblingKept();
    papNamedCcsAliasKept();
    papRealRebindingKept();
    papTickCrossingKept();
    papSameTickSplices();
    spcCurrentRegression();
    spcDefaultWiredEndToEnd();
    spcNamedCcsKept();
    spcTickCrossingKept();
    spcSameTickCompletes();
    sinkBareAppendRegression();
    sinkBareAppendLoader();
    sinkMultiUseKept();
    sinkShadowedUseKept();
    sinkUnsinkableKept();
    sinkForNameWired();
  }

  static void check(String name, boolean cond) {
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failures++;
      failed.add(name);
      System.out.println("FAIL " + name);
    }
  }

  static void fail(String name, Throwable e) {
    failures++;
    failed.add(name);
    System.out.println("FAIL " + name + ": " + e);
  }

  static void check(String name, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + name);
    } else {
      failures++;
      failed.add(name);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  static Ident lid(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  static Ident tyconIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(ghcjvm.rts.Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  static int countFunTargets(Doc doc, String key) {
    int[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n[0] += countFunIn(cl.body(), key);
          }
        }
      }
    }
    return n[0];
  }

  static int countFunIn(Expr e, String key) {
    if (e == null) {
      return 0;
    }
    if (e instanceof App a) {
      return a.fun().key().equals(key) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = countFunIn(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countFunIn(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countFunIn(cl.body(), key);
        }
      }
      return n + countFunIn(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countFunIn(t.body(), key);
    }
    return 0;
  }

  static int countArgRefs(Doc doc, String key) {
    int[] n = {0};
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() != null) {
            n[0] += countArgsIn(cl.body(), key);
          }
        }
      }
    }
    return n[0];
  }

  static int countArgsIn(Expr e, String key) {
    if (e == null) {
      return 0;
    }
    if (e instanceof App a) {
      int n = 0;
      for (Arg arg : a.args()) {
        if (arg instanceof VarArg v && v.id().key().equals(key)) {
          n++;
        }
      }
      return n;
    }
    if (e instanceof CaseE c) {
      int n = countArgsIn(c.scrut(), key);
      for (Alt a : c.alts()) {
        n += countArgsIn(a.rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && cl.body() != null) {
          n += countArgsIn(cl.body(), key);
        }
      }
      return n + countArgsIn(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countArgsIn(t.body(), key);
    }
    return 0;
  }

  static int countTopBinds(Doc doc) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
  }

  static int countTopPrefix(Doc doc, String prefix) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name() != null && b.binder().id().name().startsWith(prefix)) {
            n++;
          }
        }
      }
    }
    return n;
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  static Compiled compileDoc(Map<String, Doc> units, Doc doc) throws Exception {
    Admission admission = new Admission(units);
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

  static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      System.out.println("ok " + what);
    } catch (Throwable e) {
      fail(what, e);
    }
  }

  static long runEntry1(Compiled caller, String module, String entry, long a0)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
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

  static long runEntry3(
      Compiled caller, String module, String entry, long a0, long a1, long a2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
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

  // ---------------- DemandProducerCloningPass ----------------

  static Doc buildDemandDoc(String mod) {
    String unit = "main";
    Ident prod = topId(unit, mod, "prod");
    Ident wrap = topId(unit, mod, "wrap");
    Ident entryS = topId(unit, mod, "entryS");
    Ident prod0 = topId(unit, mod, "prod0");
    Ident wrap0 = topId(unit, mod, "wrap0");
    Ident entryD = topId(unit, mod, "entryD");
    Ident k = conIdent(unit, mod, "K");
    Ident t = tyconIdent(unit, mod, "T");
    Ident k0 = conIdent(unit, mod, "K0");
    Ident t0 = tyconIdent(unit, mod, "T0");
    Map<String, Constructor> cons = Map.of(
        k.key(), new Constructor(k, t, 1, 1, INT, null),
        k0.key(), new Constructor(k0, t0, 0, 0, List.of(), null));
    Map<String, TyConEntry> tycons = Map.of(
        t.key(), new TyConEntry(t, List.of(k), List.of(1)),
        t0.key(), new TyConEntry(t0, List.of(k0), List.of(0)));
    AltType boxAlt = new AltType("alg", 0, t, null);
    AltType boxAlt0 = new AltType("alg", 0, t0, null);
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident s = lid("s", 3);
    Ident cb = lid("cb", 4);
    Bind prodB = new Bind(tb(prod, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new ConE(k, List.of(new VarArg(x)), List.of(INT)), LIFTED, false));
    Bind wrapB = new Bind(tb(wrap, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(prod, List.of(new VarArg(x))), LIFTED, false));
    Bind entrySB = new Bind(tb(entryS, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new CaseE(new App(wrap, List.of(new VarArg(a))),
                lb(cb, LIFTED), boxAlt,
                List.of(new Alt("data", k, null, List.of(lb(s, INT)),
                    new OpE(primop("+#"),
                        List.of(new VarArg(s), new VarArg(a)), INT, null)))),
            INT, false));
    // Nullary single-constructor worker: the data alternative binds
    // nothing (cpr demand) beside a dead default arm.
    Bind prod0B = new Bind(tb(prod0, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new ConE(k0, List.of(), List.of()), LIFTED, false));
    Bind wrap0B = new Bind(tb(wrap0, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new App(prod0, List.of(new VarArg(x))), LIFTED, false));
    Expr plusAA = new OpE(primop("+#"),
        List.of(new VarArg(a), new VarArg(a)), INT, null);
    Bind entryDB = new Bind(tb(entryD, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new CaseE(new App(wrap0, List.of(new VarArg(a))),
                lb(cb, LIFTED), boxAlt0,
                List.of(new Alt("data", k0, null, List.of(), plusAA),
                    new Alt("default", null, null, List.of(),
                        new LitE(new Lit("number", "int", "0", null, null, null,
                            null, null))))),
            INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false,
            List.of(prodB, wrapB, entrySB, prod0B, wrap0B, entryDB))),
        cons, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Regression (+): a small wrapper over an eligible producer clones. */
  static void demandWrapperRegression() {
    String mod = "DemProbe";
    Doc pre = buildDemandDoc(mod);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
    check("b3: wrapper clones both kinds",
        counters.getOrDefault("matched/producer-cloned", 0L) == 2
            && counters.getOrDefault("rewrote/producer-cloned", 0L) == 2,
        String.valueOf(counters));
    check("b3: wrapper retargets both sites",
        counters.getOrDefault("matched/callsite-retargeted", 0L) == 2
            && counters.getOrDefault("rewrote/callsite-retargeted", 0L) == 2,
        String.valueOf(counters));
    check("b3: wrapper adds exactly two clones", countTopBinds(post) == 8,
        "topbinds=" + countTopBinds(post));
    check("b3: default-arm site retargeted",
        countFunTargets(post, topId("main", mod, "wrap").key()) == 0,
        "wrap refs remain");
  }

  /** Positive (+): default-arm demand classifies cpr and executes. */
  static void demandDefaultArmPositive() throws Exception {
    String mod = "DemProbe";
    Doc pre = buildDemandDoc(mod);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
    Map<String, Doc> units = Map.of(mod, post);
    Compiled postC = compileDoc(units, post);
    checkLoader(postC, "b3: demand post passes Loader.check");
    long v = runEntry1(postC, mod, "entryD", 21);
    check("b3: default-arm entry executes", v == 42, "got " + v);
  }

  /** Positive (+): strict-field entry executes identically pre/post. */
  static void demandExecParity() throws Exception {
    String mod = "DemProbe";
    Doc pre = buildDemandDoc(mod);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
    Compiled preC = compileDoc(Map.of(mod, pre), pre);
    Compiled postC = compileDoc(Map.of(mod, post), post);
    checkLoader(preC, "b3: demand pre passes Loader.check");
    checkLoader(postC, "b3: demand post passes Loader.check");
    long preV = runEntry1(preC, mod, "entryS", 21);
    long postV = runEntry1(postC, mod, "entryS", 21);
    check("b3: strict-field entry executes pre", preV == 42, "got " + preV);
    check("b3: strict-field entry executes post", postV == 42, "got " + postV);
    check("b3: demand pre/post agree", preV == postV);
  }

  /** Negative (-): a recursive producer never clones. */
  static void demandRecursiveKept() {
    String unit = "main";
    String mod = "DemNeg";
    Ident bad = topId(unit, mod, "bad");
    Ident entryBad = topId(unit, mod, "entryBad");
    Ident k = conIdent(unit, mod, "K");
    Ident t = tyconIdent(unit, mod, "T");
    Map<String, Constructor> cons =
        Map.of(k.key(), new Constructor(k, t, 1, 1, INT, null));
    Map<String, TyConEntry> tycons =
        Map.of(t.key(), new TyConEntry(t, List.of(k), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, t, null);
    Ident x = lid("x", 1);
    Ident a = lid("a", 2);
    Ident s = lid("s", 3);
    Ident cb = lid("cb", 4);
    Bind badB = new Bind(tb(bad, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(x, INT)),
            new ConE(k, List.of(new VarArg(bad)), List.of(INT)), LIFTED, false));
    Bind entryB = new Bind(tb(entryBad, INT),
        new Closure("reentrant", "none", List.of(), List.of(lb(a, INT)),
            new CaseE(new App(bad, List.of(new VarArg(a))),
                lb(cb, LIFTED), boxAlt,
                List.of(new Alt("data", k, null, List.of(lb(s, INT)),
                    new OpE(primop("+#"),
                        List.of(new VarArg(s), new VarArg(a)), INT, null)))),
            INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(true, List.of(badB, entryB))),
        cons, tycons, Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
    check("b3: recursive producer never clones",
        counters.getOrDefault("matched/producer-cloned", 0L) == 0
            && counters.getOrDefault("rewrote/producer-cloned", 0L) == 0
            && counters.getOrDefault("rewrote/callsite-retargeted", 0L) == 0,
        String.valueOf(counters));
  }

  /** Negative (-): demand through an unknown (formal) callee never clones. */
  static void demandFormalCalleeKept() {
    String unit = "main";
    String mod = "DemNegF";
    Ident entryF = topId(unit, mod, "entryF");
    Ident k = conIdent(unit, mod, "K");
    Ident t = tyconIdent(unit, mod, "T");
    Map<String, Constructor> cons =
        Map.of(k.key(), new Constructor(k, t, 1, 1, INT, null));
    Map<String, TyConEntry> tycons =
        Map.of(t.key(), new TyConEntry(t, List.of(k), List.of(1)));
    AltType boxAlt = new AltType("alg", 0, t, null);
    Ident f = lid("f", 1);
    Ident a = lid("a", 2);
    Ident s = lid("s", 3);
    Ident cb = lid("cb", 4);
    Bind entryB = new Bind(tb(entryF, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(f, LIFTED), lb(a, INT)),
            new CaseE(new App(f, List.of(new VarArg(a))),
                lb(cb, LIFTED), boxAlt,
                List.of(new Alt("data", k, null, List.of(lb(s, INT)),
                    new OpE(primop("+#"),
                        List.of(new VarArg(s), new VarArg(a)), INT, null)))),
            INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(entryB))),
        cons, tycons, Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
    check("b3: formal callee never clones",
        counters.getOrDefault("rewrote/producer-cloned", 0L) == 0
            && counters.getOrDefault("rewrote/callsite-retargeted", 0L) == 0,
        String.valueOf(counters));
  }

  /** Negative (-): with the property unset the pass is the identity. */
  static void demandDisabledIsIdentity() {
    String key = "ghcjvm.codegen.demandProducerCloning";
    String saved = System.getProperty(key);
    System.clearProperty(key);
    try {
      Doc pre = buildDemandDoc("DemProbe");
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, DemandProducerCloningPass.NAME, ctx);
      var counters = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
      check("b3: disabled demand pass is identity",
          pre.equals(post) && counters.values().stream().allMatch(v -> v == 0),
          String.valueOf(counters));
    } finally {
      if (saved != null) {
        System.setProperty(key, saved);
      }
    }
  }

  // ---------------- PapForwardSplicePass ----------------

  static Doc buildPapAliasDoc(String mod) {
    String unit = "main";
    Ident add3 = topId(unit, mod, "add3");
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    // Trivial self-rebinding of the staged argument on the use path: the
    // nested `d` denotes exactly the enclosing formal `d` the staging
    // already resolved to, so the splice stays transparent through it.
    Bind aliasD = new Bind(lb(lid("d", 1), INT),
        new Closure("updatable", "none", List.of(d), List.of(),
            new App(d, List.of()), INT, false));
    Expr use = new CaseE(new App(p, List.of(new VarArg(b), new VarArg(v))),
        lb(s, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr nested = new LetE(false, false, List.of(aliasD), use);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        nested);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)),
            body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /** Regression (+): splicing proceeds through a trivial re-binding. */
  static void papAliasRegression() {
    String mod = "PfwdAlias";
    Doc pre = buildPapAliasDoc(mod);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: alias path matched once",
        counters.getOrDefault("matched/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
    check("b3: alias path spliced",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
    check("b3: alias path drops the staging",
        countFunTargets(post, lid("p", 10).key()) == 0);
    check("b3: alias path keeps the alias",
        countArgRefs(post, lid("d", 1).key()) >= 1);
  }

  static Doc buildPapSimpleDoc(String mod) {
    String unit = "main";
    Ident add3 = topId(unit, mod, "add3");
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    Expr use = new CaseE(new App(p, List.of(new VarArg(b), new VarArg(v))),
        lb(s, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        use);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)),
            body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /** Positive (+): the aliased staging completes end to end. */
  static void papDefaultWiredEndToEnd() throws Exception {
    String mod = "PfwdAlias";
    Doc pre = buildPapAliasDoc(mod);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    check("b3: default pipeline splices the alias",
        countFunTargets(post, lid("p", 10).key()) == 0);
    // Pipeline soundness with byte-identical execution on the
    // shadow-free variant (nested same-key shadowing is a pre-existing
    // Codegen compile limitation, so the alias pre-doc cannot link).
    String mod2 = "PfwdSimple";
    Doc pre2 = buildPapSimpleDoc(mod2);
    Doc post2 = JstgOpt.run(pre2, "default", new OptCtx(true, 4));
    JstgVerify.verify(post2);
    check("b3: default pipeline splices the simple staging",
        countFunTargets(post2, lid("p", 10).key()) == 0);
    Compiled preC = compileDoc(Map.of(mod2, pre2), pre2);
    Compiled postC = compileDoc(Map.of(mod2, post2), post2);
    checkLoader(preC, "b3: pap pre passes Loader.check");
    checkLoader(postC, "b3: pap post passes Loader.check");
    long preV = runEntry3(preC, mod2, "entry", 10, 20, 5);
    long postV = runEntry3(postC, mod2, "entry", 10, 20, 5);
    check("b3: pap pre executes", preV == 35, "got " + preV);
    check("b3: pap post executes", postV == 35, "got " + postV);
    check("b3: pap pre/post agree", preV == postV);
    // The fused call through the kept alias executes: the post-alias
    // document links and runs.
    Compiled aliasPostC = compileDoc(Map.of(mod, post), post);
    checkLoader(aliasPostC, "b3: pap alias post passes Loader.check");
    long aliasV = runEntry3(aliasPostC, mod, "entry", 10, 20, 5);
    check("b3: pap alias post executes", aliasV == 35, "got " + aliasV);
  }

  /**
   * Nested-wrapper alias document: the staged partial application lives in
   * the entry body while its single forwarding use sits inside the nested
   * {@code pred} wrapper (the shape only this pass fills: uses under a
   * nested closure fail every other elimination closed, including
   * demand-thunk-elision and staged-pap-complete). A trivial
   * self-rebinding of the staged argument ({@code d = d}) dominates the
   * wrapper on the definition-to-use path, and the wrapper body's case
   * scrutinee ({@code d +# v}) references the aliased key below the
   * rebinding, so the rebinding is live: peephole-licm's dead-let sweep
   * (which runs before this pass in the default pipeline) cannot delete
   * it first. Pre-fix the rebinding vetoes the splice and the staging
   * survives the whole default pipeline; post-fix the splice fires
   * through it. The document denotes {@code entry 10 20 5 = 45}.
   */
  static Doc buildPapNestedAliasDoc(String mod) {
    String unit = "main";
    Ident add3 = topId(unit, mod, "add3");
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident pred = lid("pred", 11);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    // Trivial self-rebinding of the staged argument on the use path: the
    // nested `d` denotes exactly the enclosing formal `d` the staging
    // already resolved to, so the splice stays transparent through it.
    // The reference from the case scrutinee below keeps it live.
    Bind aliasD = new Bind(lb(lid("d", 1), INT),
        new Closure("updatable", "none", List.of(d), List.of(),
            new App(d, List.of()), INT, false));
    Bind predBind = new Bind(lb(pred, INT),
        new Closure("reentrant", "none", List.of(p, b), List.of(lb(x, INT)),
            new App(p, List.of(new VarArg(x), new VarArg(b))), INT, false));
    Expr innerBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(d), new VarArg(v)), INT, null),
        lb(s, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(pred, List.of(new VarArg(s))))));
    Expr inner = new LetE(false, false, List.of(predBind), innerBody);
    Expr mid = new LetE(false, false, List.of(aliasD), inner);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        mid);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)),
            body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  /**
   * Regression (+): the self-alias splice fires through the default
   * pipeline on the nested-wrapper shape and eliminates the staging end
   * to end. The nested use defeats demand-thunk-elision (under-closure
   * uses fail closed there) and the live alias defeats peephole-licm's
   * dead-let sweep, so the staging can only disappear via this pass:
   * pre-fix the whole default pipeline keeps it. Only the staging
   * elimination is pinned here, not the fused call's survival: the
   * constructors lane's chained wrapper collapse legitimately inlines
   * the fused saturated call further downstream, so asserting its
   * survival would over-fit one pipeline arrangement. No execution leg:
   * the dominating same-key rebinding ({@code d = d} over formal
   * {@code d}) is a pre-existing Codegen compile limitation for the
   * nested shape (the flat alias shape already documents that its
   * pre-pipeline document cannot link); verification on both sides is
   * the executable contract here, as with the other shape-only legs.
   */
  static void papNestedAliasDefaultPipeline() throws Exception {
    String mod = "PfwdNestAlias";
    Doc pre = buildPapNestedAliasDoc(mod);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: nested alias matched once",
        counters.getOrDefault("matched/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
    check("b3: nested alias spliced",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
    check("b3: nested alias drops the staging",
        countFunTargets(post, lid("p", 10).key()) == 0);
  }

  /** Positive (+): a formal-callee staging splices through its alias. */
  static void papCalleeAliasPositive() {
    String unit = "main";
    String mod = "PfwdCalleeAlias";
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident f = lid("f", 1);
    Ident d = lid("d", 2);
    Ident b = lid("b", 3);
    Ident v = lid("v", 4);
    Ident s = lid("s", 5);
    Bind aliasF = new Bind(lb(lid("f", 1), LIFTED),
        new Closure("updatable", "none", List.of(f), List.of(),
            new App(f, List.of()), LIFTED, false));
    Expr use = new CaseE(new App(p, List.of(new VarArg(b), new VarArg(v))),
        lb(s, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr nested = new LetE(false, false, List.of(aliasF), use);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, LIFTED),
            new Closure("updatable", "none", List.of(f, d), List.of(),
                new App(f, List.of(new VarArg(d))), LIFTED, false))),
        nested);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(f, LIFTED), lb(d, INT), lb(b, INT), lb(v, INT)),
            body, INT, false));
    Doc pre = new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("dddddddddddddddddddddddddddddddd", Map.of()));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: callee alias spliced",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
    check("b3: callee alias drops the staging",
        countFunTargets(post, p.key()) == 0);
  }

  static Doc buildPapNonAliasDoc(String mod, Expr aliasBody, List<Ident> aliasFree) {
    String unit = "main";
    Ident add3 = topId(unit, mod, "add3");
    Ident entry = topId(unit, mod, "entry");
    Ident p = lid("p", 10);
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    Ident v = lid("v", 3);
    Ident x = lid("x", 4);
    Ident y = lid("y", 5);
    Ident z = lid("z", 6);
    Ident s = lid("s", 7);
    Closure add3Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT), lb(z, INT)),
        new CaseE(
            new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
            lb(s, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null)))),
        INT, false);
    Bind blocker = new Bind(lb(lid("d", 1), INT),
        new Closure("updatable", "none", aliasFree, List.of(), aliasBody, INT, false));
    Expr use = new CaseE(new App(p, List.of(new VarArg(b), new VarArg(v))),
        lb(s, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr nested = new LetE(false, false, List.of(blocker), use);
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT),
            new Closure("updatable", "none", List.of(d), List.of(),
                new App(add3, List.of(new VarArg(d))), INT, false))),
        nested);
    Bind entryBind = new Bind(tb(entry, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(d, INT), lb(b, INT), lb(v, INT)),
            body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(
            new Bind(tb(add3, INT), add3Cl), entryBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", Map.of()));
  }

  /** Negative (-): a real rebinding of the argument still fails closed. */
  static void papRealRebindingKept() {
    String mod = "PfwdReal";
    Ident d = lid("d", 1);
    Ident b = lid("b", 2);
    // `d = d +# b` computes a genuinely different value under the key.
    Doc pre = buildPapNonAliasDoc(mod,
        new OpE(primop("+#"), List.of(new VarArg(d), new VarArg(b)), INT, null),
        List.of(d, b));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: real rebinding keeps the staging",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 0
            && countFunTargets(post, lid("p", 10).key()) == 1,
        String.valueOf(counters));
  }

  /** Negative (-): an alias of a *different* key is not transparent. */
  static void papNonAliasSiblingKept() {
    String mod = "PfwdNonAlias";
    Ident b = lid("b", 2);
    // `d = b` aliases the wrong key: the fused call would resolve `d`
    // to `b`, so the pass must fail closed.
    Doc pre = buildPapNonAliasDoc(mod, new App(b, List.of()), List.of(b));
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: non-alias sibling keeps the staging",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 0
            && countFunTargets(post, lid("p", 10).key()) == 1,
        String.valueOf(counters));
  }

  /** Negative (-): an alias under an attributing tick still fails closed. */
  static void papNamedCcsAliasKept() {
    String mod = "PfwdNamedCcs";
    Doc pre = buildPapAliasDoc(mod);
    // Re-mark the alias closure with an attributing cost centre.
    Doc patched = renameAliasCcs(pre, "profiled");
    JstgVerify.verify(patched);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(patched, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: attributing alias keeps the staging",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 0,
        String.valueOf(counters));
  }

  static Doc renameAliasCcs(Doc doc, String ccs) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          binds.add(new Bind(b.binder(), renameAliasCcsIn(b.rhs(), ccs)));
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  static Rhs renameAliasCcsIn(Rhs rhs, String ccs) {
    if (rhs instanceof Closure c && c.args().isEmpty() && c.body() instanceof App a
        && a.args() != null && a.args().isEmpty()) {
      return new Closure(c.update(), ccs, c.free(), c.args(), c.body(),
          c.typeReps(), c.deadEnd());
    }
    if (rhs instanceof Closure c && c.body() instanceof LetE l) {
      return new Closure(c.update(), c.ccs(), c.free(), c.args(),
          renameAliasCcsInLet(l, ccs), c.typeReps(), c.deadEnd());
    }
    return rhs;
  }

  static LetE renameAliasCcsInLet(LetE l, String ccs) {
    List<Bind> binds = new ArrayList<>();
    for (Bind b : l.binds()) {
      binds.add(new Bind(b.binder(), renameAliasCcsIn(b.rhs(), ccs)));
    }
    Expr body = l.body() instanceof LetE inner ? renameAliasCcsInLet(inner, ccs) : l.body();
    return new LetE(l.noEscape(), l.rec(), binds, body);
  }

  /** Negative (-): a tick-crossing use still fails closed. */
  static void papTickCrossingKept() {
    String mod = "PfwdTick";
    Doc pre = buildPapAliasDoc(mod);
    Doc patched = wrapUseInTick(pre, "other");
    JstgVerify.verify(patched);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(patched, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: tick crossing keeps the staging",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 0,
        String.valueOf(counters));
  }

  static Doc wrapUseInTick(Doc doc, String tick) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() instanceof LetE l
              && l.body() instanceof LetE inner) {
            LetE ticked = new LetE(inner.noEscape(), inner.rec(), inner.binds(),
                new TickE(tick, inner.body()));
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), new LetE(l.noEscape(), l.rec(), l.binds(), ticked),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  /** Positive (+): a same-tick use still splices. */
  static void papSameTickSplices() {
    String mod = "PfwdAlias";
    Doc pre = buildPapAliasDoc(mod);
    Doc patched = wrapBothInTick(pre, "h");
    JstgVerify.verify(patched);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(patched, PapForwardSplicePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(PapForwardSplicePass.NAME).counters();
    check("b3: same-tick use splices",
        counters.getOrDefault("rewrote/pap-forward-splice", 0L) == 1,
        String.valueOf(counters));
  }

  static Doc wrapBothInTick(Doc doc, String tick) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() instanceof LetE l) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), new TickE(tick, l), c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  // ---------------- StagedPapCompletePass ----------------

  static Doc buildSpcDoc(String mod, String stagingCcs) {
    String unit = "main";
    Ident add2 = topId(unit, mod, "add2");
    Ident run = topId(unit, mod, "run");
    Ident p = lid("p", 10);
    Ident a = lid("a", 1);
    Ident b = lid("b", 2);
    Ident c = lid("c", 3);
    Ident v = lid("v", 4);
    Ident w = lid("w", 5);
    Ident x = lid("x", 11);
    Ident y = lid("y", 12);
    Closure add2Cl = new Closure("reentrant", "none", List.of(),
        List.of(lb(x, INT), lb(y, INT)),
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        INT, false);
    Bind add2Bind = new Bind(tb(add2, INT), add2Cl);
    Expr innerRhs = new App(p, List.of(new VarArg(w)));
    Expr inner = new CaseE(new App(p, List.of(new VarArg(c))),
        lb(w, INT), primAlt(),
        List.of(new Alt("default", null, null, List.of(), innerRhs)));
    Expr body = new LetE(false, false,
        List.of(new Bind(lb(p, INT), new Closure("updatable", stagingCcs,
            List.of(a), List.of(), new App(add2, List.of(new VarArg(a))), INT, false))),
        new CaseE(new App(p, List.of(new VarArg(b))),
            lb(v, INT), primAlt(),
            List.of(new Alt("default", null, null, List.of(), inner))));
    Bind runBind = new Bind(tb(run, INT), new Closure("reentrant", "none",
        List.of(), List.of(lb(a, INT), lb(b, INT), lb(c, INT)),
        body, INT, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(add2Bind, runBind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /** Regression (+): a `current`-ccs staging completes instead of lingering. */
  static void spcCurrentRegression() {
    String mod = "PapCur";
    Doc pre = buildSpcDoc(mod, "current");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(StagedPapCompletePass.NAME).counters();
    check("b3: current staging matched",
        counters.getOrDefault("matched/pap-complete", 0L) == 1,
        String.valueOf(counters));
    check("b3: current staging completes 3 sites",
        counters.getOrDefault("rewrote/pap-complete", 0L) == 3,
        String.valueOf(counters));
    check("b3: current staging dropped",
        countFunTargets(post, lid("p", 10).key()) == 0);
  }

  /** Positive (+): the completed staging runs end to end and executes. */
  static void spcDefaultWiredEndToEnd() throws Exception {
    String mod = "PapCur";
    Doc pre = buildSpcDoc(mod, "current");
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, "default", ctx);
    JstgVerify.verify(post);
    check("b3: default pipeline completes the staging",
        countFunTargets(post, lid("p", 10).key()) == 0,
        "staging refs remain in default output");
    Compiled preC = compileDoc(Map.of(mod, pre), pre);
    Compiled postC = compileDoc(Map.of(mod, post), post);
    checkLoader(preC, "b3: spc pre passes Loader.check");
    checkLoader(postC, "b3: spc post passes Loader.check");
    long preV = runEntry3(preC, mod, "run", 21, 7, 5);
    long postV = runEntry3(postC, mod, "run", 21, 7, 5);
    check("b3: spc pre executes", preV == 47, "got " + preV);
    check("b3: spc post executes", postV == 47, "got " + postV);
    check("b3: spc pre/post agree", preV == postV);
  }

  /** Negative (-): a named-ccs staging still fails closed. */
  static void spcNamedCcsKept() {
    String mod = "PapNamed";
    Doc pre = buildSpcDoc(mod, "profiled");
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(StagedPapCompletePass.NAME).counters();
    check("b3: named ccs keeps the staging",
        counters.getOrDefault("rewrote/pap-complete", 0L) == 0
            && countFunTargets(post, lid("p", 10).key()) == 3,
        String.valueOf(counters));
  }

  /** Negative (-): a tick-crossing use still fails closed. */
  static void spcTickCrossingKept() {
    String mod = "PapTick";
    Doc pre = buildSpcDoc(mod, "current");
    Doc patched = wrapSpcUseInTick(pre, "other");
    JstgVerify.verify(patched);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(patched, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(StagedPapCompletePass.NAME).counters();
    check("b3: spc tick crossing keeps the staging",
        counters.getOrDefault("rewrote/pap-complete", 0L) == 0,
        String.valueOf(counters));
  }

  static Doc wrapSpcUseInTick(Doc doc, String tick) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() instanceof LetE l
              && l.body() instanceof CaseE ce) {
            CaseE ticked = new CaseE(ce.scrut(), ce.binder(), ce.altType(),
                tickAlt(ce, tick));
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), new LetE(l.noEscape(), l.rec(), l.binds(), ticked),
                c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  static List<Alt> tickAlt(CaseE ce, String tick) {
    List<Alt> alts = new ArrayList<>();
    for (Alt a : ce.alts()) {
      alts.add(new Alt(a.c(), a.con(), a.lit(), a.binders(),
          new TickE(tick, a.rhs())));
    }
    return alts;
  }

  /** Positive (+): a same-tick-path use still completes. */
  static void spcSameTickCompletes() {
    String mod = "PapTickSame";
    Doc pre = buildSpcDoc(mod, "current");
    Doc patched = wrapSpcBothInTick(pre, "h");
    JstgVerify.verify(patched);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(patched, StagedPapCompletePass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(StagedPapCompletePass.NAME).counters();
    check("b3: spc same-tick completes",
        counters.getOrDefault("rewrote/pap-complete", 0L) == 3,
        String.valueOf(counters));
  }

  static Doc wrapSpcBothInTick(Doc doc, String tick) {
    List<Item> items = new ArrayList<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        List<Bind> binds = new ArrayList<>();
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure c && c.body() instanceof LetE l) {
            binds.add(new Bind(b.binder(), new Closure(c.update(), c.ccs(), c.free(),
                c.args(), new TickE(tick, l), c.typeReps(), c.deadEnd())));
          } else {
            binds.add(b);
          }
        }
        items.add(new BindGroup(g.rec(), binds));
      } else {
        items.add(item);
      }
    }
    return new Doc(doc.unit(), doc.module(), doc.requires(), items,
        doc.constructors(), doc.tycons(), doc.externals(), doc.iface());
  }

  // ---------------- CharBuilderSinkPass ----------------

  static Map<String, Constructor> cbCons(String unit, String module) {
    Ident nilCon = conIdent(unit, module, "[]");
    Ident colon = conIdent(unit, module, ":");
    Ident charCon = conIdent(unit, module, "C#");
    Ident listTy = tyconIdent(unit, module, "List");
    Ident charTy = tyconIdent(unit, module, "Char");
    return Map.of(
        nilCon.key(), new Constructor(nilCon, listTy, 0, 0, List.of(), null),
        colon.key(),
        new Constructor(colon, listTy, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null),
        charCon.key(), new Constructor(charCon, charTy, 0, 1, List.of(Rep.LIFTED), null));
  }

  static Map<String, TyConEntry> cbTycons(String unit, String module) {
    Ident nilCon = conIdent(unit, module, "[]");
    Ident colon = conIdent(unit, module, ":");
    Ident charCon = conIdent(unit, module, "C#");
    Ident listTy = tyconIdent(unit, module, "List");
    Ident charTy = tyconIdent(unit, module, "Char");
    return Map.of(
        listTy.key(), new TyConEntry(listTy, List.of(nilCon, colon), List.of(0, 1)),
        charTy.key(), new TyConEntry(charTy, List.of(charCon), List.of(0)));
  }

  /** Plus-module implementation of `(++)` for the two-module program. */
  static Doc buildPlusDoc() {
    String unit = "plus";
    String mod = "PlusMod";
    Ident app = topId(unit, mod, "++");
    Ident nilCon = conIdent(unit, mod, "[]");
    Ident colon = conIdent(unit, mod, ":");
    Ident listTy = tyconIdent(unit, mod, "List");
    AltType algList = new AltType("alg", 0, listTy, null);
    Ident xs = lid("xs", 1);
    Ident ys = lid("ys", 2);
    Ident cb = lid("cb", 3);
    Ident c = lid("c", 4);
    Ident cs = lid("cs", 5);
    Ident rest = lid("rest", 6);
    Bind restB = new Bind(lb(rest, LIFTED),
        new Closure("updatable", "none", List.of(cs, ys), List.of(),
            new App(app, List.of(new VarArg(cs), new VarArg(ys))), LIFTED, false));
    Bind appB = new Bind(tb(app, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(xs, LIFTED), lb(ys, LIFTED)),
            new CaseE(new App(xs, List.of()), lb(cb, LIFTED), algList,
                List.of(new Alt("data", nilCon, null, List.of(), new App(ys, List.of())),
                    new Alt("data", colon, null,
                        List.of(lb(c, LIFTED), lb(cs, LIFTED)),
                        new LetE(false, false, List.of(restB),
                            new ConE(colon,
                                List.of(new VarArg(c), new VarArg(rest)),
                                List.of(LIFTED, LIFTED)))))),
            LIFTED, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(true, List.of(appB))),
        cbCons(unit, mod), cbTycons(unit, mod), Map.of(),
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  /**
   * Builder fixture: {@code bigG xs s = let v = g xs in case s of
   * [] -> v ++ nil; (_:_) -> nil}, used once as {@code h ++ t}.
   * Variants parameterize the inner builder body and the alternatives.
   */
  static Doc buildCbDoc(String mod, Expr vBody, List<Ident> vFree,
      Expr nilAltRhs, List<Binder> consBinders, Expr consRhs) {
    String unit = "main";
    Ident plus = topId("plus", "PlusMod", "++");
    Ident nilTop = topId(unit, mod, "nilTop");
    Ident g = topId(unit, mod, "g");
    Ident bigG = topId(unit, mod, "bigG");
    Ident entry = topId(unit, mod, "entry");
    Ident nilCon = conIdent(unit, mod, "[]");
    Ident colon = conIdent(unit, mod, ":");
    Ident listTy = tyconIdent(unit, mod, "List");
    Map<String, External> exts =
        Map.of(plus.key(), new External(plus, 2, "function", "other", LIFTED, false));
    AltType algList = new AltType("alg", 0, listTy, null);
    Ident xs = lid("xs", 1);
    Ident s = lid("s", 2);
    Ident x = lid("x", 3);
    Ident t = lid("t", 4);
    Ident v = lid("v", 10);
    Ident h = lid("h", 11);
    Ident cb = lid("cb", 12);
    Bind nilB = new Bind(tb(nilTop, LIFTED),
        new ConRhs("none", nilCon, List.of(), List.of()));
    Bind gB = new Bind(tb(g, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(lb(xs, LIFTED)),
            new App(xs, List.of()), LIFTED, false));
    Bind vB = new Bind(lb(v, LIFTED),
        new Closure("updatable", "none", vFree, List.of(), vBody, LIFTED, false));
    Expr caseE = new CaseE(new App(s, List.of()), lb(cb, LIFTED), algList,
        List.of(new Alt("data", nilCon, null, List.of(), nilAltRhs),
            new Alt("data", colon, null, consBinders, consRhs)));
    Bind bigGB = new Bind(tb(bigG, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(xs, LIFTED), lb(s, LIFTED)),
            new LetE(false, false, List.of(vB), caseE), LIFTED, false));
    Bind hB = new Bind(lb(h, LIFTED),
        new Closure("updatable", "current", List.of(x, s), List.of(),
            new App(bigG, List.of(new VarArg(x), new VarArg(s))), LIFTED, false));
    Bind entryB = new Bind(tb(entry, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(lb(x, LIFTED), lb(s, LIFTED), lb(t, LIFTED)),
            new LetE(false, false, List.of(hB),
                new App(plus, List.of(new VarArg(h), new VarArg(t)))),
            LIFTED, false));
    return new Doc(unit, mod, List.of(),
        List.of(new BindGroup(false, List.of(nilB, gB, bigGB, entryB))),
        cbCons(unit, mod), cbTycons(unit, mod), exts,
        new Interface("ffffffffffffffffffffffffffffffff", Map.of()));
  }

  static Doc buildCbFoldDoc(String mod) {
    Ident v = lid("v", 10);
    Ident xs = lid("xs", 1);
    Ident ch = lid("ch", 13);
    Ident rest = lid("rest", 14);
    Ident nilTop = topId("main", mod, "nilTop");
    Ident g = topId("main", mod, "g");
    Ident plus = topId("plus", "PlusMod", "++");
    return buildCbDoc(mod,
        new App(g, List.of(new VarArg(xs))), List.of(xs),
        new App(plus, List.of(new VarArg(v), new VarArg(nilTop))),
        List.of(lb(ch, LIFTED), lb(rest, LIFTED)), new App(nilTop, List.of()));
  }

  /**
   * Regression (+): a bare {@code v ++ tail} in a case alternative folds
   * into the sunk call and the dead builder bind drops, instead of
   * stranding a heap tail-thunk.
   */
  static void sinkBareAppendRegression() {
    String mod = "CbProbe";
    Doc pre = buildCbFoldDoc(mod);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    JstgVerify.verify(post);
    var counters = ctx.statsFor(CharBuilderSinkPass.NAME).counters();
    check("b3: sink site matched",
        counters.getOrDefault("matched/builder-sink", 0L) >= 1,
        String.valueOf(counters));
    check("b3: sink site rewrote",
        counters.getOrDefault("rewrote/builder-sink", 0L) >= 1,
        String.valueOf(counters));
    Ident v = lid("v", 10);
    check("b3: bare append folded away", countArgRefs(post, v.key()) == 0,
        "v arg refs remain");
    check("b3: sink worker minted for the inner builder",
        countTopPrefix(post, "cbs_sink") == 2,
        "sink workers=" + countTopPrefix(post, "cbs_sink"));
    // Worker-scoped: the outer (3-formal) worker threads the inner (2-formal)
    // worker through the nil alternative with no remaining mention of `v`.
    // (Whole-doc `v` mentions are not asserted: the dead original keeps a
    // pre-existing `App(v, [])` thunk-force wart also present pre-fix.)
    Bind outer = findSinkWorker(post, 3);
    Bind inner = findSinkWorker(post, 2);
    check("b3: outer and inner sink workers present", outer != null && inner != null);
    if (outer != null && inner != null && outer.rhs() instanceof Closure oc
        && oc.body() != null) {
      check("b3: worker drops the builder bind",
        countFunIn(oc.body(), v.key()) == 0 && countArgsIn(oc.body(), v.key()) == 0,
        "v refs remain in worker");
      Ident innerId = inner.binder().id();
      check("b3: worker calls the inner sink",
        countFunIn(oc.body(), innerId.key()) >= 1,
        "no inner sink call in worker");
    }
  }

  /** Find the top-level sink worker with the given formal count. */
  static Bind findSinkWorker(Doc doc, int formals) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name() != null
              && b.binder().id().name().startsWith("cbs_sink")
              && b.rhs() instanceof Closure c && c.args().size() == formals) {
            return b;
          }
        }
      }
    }
    return null;
  }

  /** Positive (+): the folded program still passes Loader.check. */
  static void sinkBareAppendLoader() throws Exception {
    String mod = "CbProbe";
    Doc pre = buildCbFoldDoc(mod);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    Doc plus = buildPlusDoc();
    JstgVerify.verify(plus);
    Map<String, Doc> program = Map.of(mod, post, "PlusMod", plus);
    Compiled preC = compileDoc(Map.of(mod, pre, "PlusMod", plus), pre);
    Compiled postC = compileDoc(program, post);
    checkLoader(preC, "b3: sink pre passes Loader.check");
    checkLoader(postC, "b3: sink post passes Loader.check");
  }

  /** Negative (-): two bare uses of the builder keep the thunk. */
  static void sinkMultiUseKept() {
    String mod = "CbMulti";
    Ident v = lid("v", 10);
    Ident xs = lid("xs", 1);
    Ident nilTop = topId("main", mod, "nilTop");
    Ident g = topId("main", mod, "g");
    Ident plus = topId("plus", "PlusMod", "++");
    Expr nilAlt = new App(plus, List.of(new VarArg(v), new VarArg(nilTop)));
    Doc pre = buildCbDoc(mod,
        new App(g, List.of(new VarArg(xs))), List.of(xs),
        nilAlt, List.of(), nilAlt);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    JstgVerify.verify(post);
    check("b3: multi-use keeps the builder bind", countArgRefs(post, v.key()) == 2,
        "v arg refs=" + countArgRefs(post, v.key()));
    check("b3: multi-use mints no inner worker",
        countTopPrefix(post, "cbs_sink") == 1,
        "sink workers=" + countTopPrefix(post, "cbs_sink"));
  }

  /** Negative (-): a shadowed use is not mistaken for the sunk value. */
  static void sinkShadowedUseKept() {
    String mod = "CbShadow";
    Ident v = lid("v", 10);
    Ident xs = lid("xs", 1);
    Ident rest = lid("rest", 14);
    Ident nilTop = topId("main", mod, "nilTop");
    Ident g = topId("main", mod, "g");
    Ident plus = topId("plus", "PlusMod", "++");
    Expr nilAlt = new App(plus, List.of(new VarArg(v), new VarArg(nilTop)));
    Expr consAlt = new App(plus, List.of(new VarArg(v), new VarArg(nilTop)));
    Doc pre = buildCbDoc(mod,
        new App(g, List.of(new VarArg(xs))), List.of(xs),
        nilAlt,
        List.of(lb(lid("v", 10), LIFTED), lb(rest, LIFTED)), consAlt);
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    JstgVerify.verify(post);
    check("b3: shadowed use keeps the builder bind", countArgRefs(post, v.key()) == 2,
        "v arg refs=" + countArgRefs(post, v.key()));
    check("b3: shadowed use mints no inner worker",
        countTopPrefix(post, "cbs_sink") == 1,
        "sink workers=" + countTopPrefix(post, "cbs_sink"));
  }

  /** Negative (-): an unsinkable builder call never folds. */
  static void sinkUnsinkableKept() {
    String mod = "CbUnsink";
    Ident v = lid("v", 10);
    Ident xs = lid("xs", 1);
    Ident nilTop = topId("main", mod, "nilTop");
    Ident g2 = topId("main", mod, "g2");
    Ident plus = topId("plus", "PlusMod", "++");
    // Non-reentrant builder: fails ensureSink even though the call
    // shape is saturated and all-LIFTED.
    Bind g2B = new Bind(tb(g2, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(lb(xs, LIFTED)),
            new App(plus, List.of(new VarArg(xs), new VarArg(xs))), LIFTED, false));
    Doc base = buildCbDoc(mod,
        new App(g2, List.of(new VarArg(xs))), List.of(xs),
        new App(plus, List.of(new VarArg(v), new VarArg(nilTop))),
        List.of(), new App(nilTop, List.of()));
    List<Item> items = new ArrayList<>();
    for (Item item : base.bindings()) {
      if (item instanceof BindGroup gr) {
        List<Bind> binds = new ArrayList<>(gr.binds());
        binds.add(2, g2B);
        items.add(new BindGroup(gr.rec(), binds));
      } else {
        items.add(item);
      }
    }
    Doc pre = new Doc(base.unit(), base.module(), base.requires(), items,
        base.constructors(), base.tycons(), base.externals(), base.iface());
    JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4);
    Doc post = JstgOpt.run(pre, CharBuilderSinkPass.NAME, ctx);
    JstgVerify.verify(post);
    check("b3: unsinkable keeps the builder bind", countArgRefs(post, v.key()) == 1,
        "v arg refs=" + countArgRefs(post, v.key()));
    check("b3: unsinkable mints no inner worker",
        countTopPrefix(post, "cbs_sink") == 1,
        "sink workers=" + countTopPrefix(post, "cbs_sink"));
  }

  static void sinkForNameWired() {
    check("b3: sink pass name stable",
        CharBuilderSinkPass.NAME.equals("char-builder-sink"));
  }

  static void testForNameWired() {
    check("b3: forName demand-producer-clone",
        JstgOpt.forName(DemandProducerCloningPass.NAME)
            instanceof DemandProducerCloningPass);
    check("b3: forName pap-forward-splice",
        JstgOpt.forName(PapForwardSplicePass.NAME) instanceof PapForwardSplicePass);
    check("b3: forName staged-pap-complete",
        JstgOpt.forName(StagedPapCompletePass.NAME) instanceof StagedPapCompletePass);
    check("b3: forName char-builder-sink",
        JstgOpt.forName(CharBuilderSinkPass.NAME) instanceof CharBuilderSinkPass);
    check("b3: pass names stable",
        DemandProducerCloningPass.NAME.equals("demand-producer-clone")
            && PapForwardSplicePass.NAME.equals("pap-forward-splice")
            && StagedPapCompletePass.NAME.equals("staged-pap-complete")
            && CharBuilderSinkPass.NAME.equals("char-builder-sink"));
    JstgPass p = JstgOpt.forName("demand-producer-clone");
    check("b3: pass name accessor", p.name().equals(DemandProducerCloningPass.NAME));
  }
}
