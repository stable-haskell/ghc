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
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgPass;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 41 (iso-w41-05 / iso-w41-06) check: operable JVM gates for GRIN
 * points-to {@code eval} devirtualization
 * ({@code -Dghcjvm.codegen.grinPointsToEvalDevirt=true}) and
 * demand-driven producer cloning
 * ({@code -Dghcjvm.codegen.demandProducerCloning=true}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression test triad:
 *
 * <ul>
 *   <li>Regression leg: with both properties unset (the new default),
 *       the {@code "default"} pipeline output is byte-identical to the
 *       explicit promoted pass list (the thirteen pre-existing passes plus
 *       the default-on GRIN gate); with the GRIN gate explicitly
 *       {@code =false} it is byte-identical to the exact thirteen-pass
 *       pre-Wave-41 pipeline (the legacy kill-switch); each gate pass
 *       applied alone while explicitly off is a no-op returning the
 *       identical document; and gate-on versus gate-off evaluation
 *       agrees exactly on every executable fixture.</li>
 *   <li>Positive ({@code +}) leg: with each gate enabled, eligible JSTG
 *       patterns rewrite cleanly — a {@code case} scrutinee pointing at
 *       a known constructor value materializes to a direct {@link ConE},
 *       and a demanded single-constructor producer gains bounded
 *       {@code $cpr} / {@code $strictFields} siblings with its demanding
 *       call sites retargeted — and every rewritten document passes
 *       {@link JstgVerify}, {@link Admission}, {@link Codegen}, and
 *       {@link Loader#check} with exact evaluation semantics.</li>
 *   <li>Negative ({@code -}) leg: polymorphic / unknown / external /
 *       mutually-recursive / cyclic / deep-delegation inputs are NOT
 *       mis-rewritten (the passes return the input document identically
 *       with zero rewrites), resolution terminates without infinite
 *       recursion, and the output still verifies.</li>
 * </ul>
 */
public final class Wave41GrinCprOptGateCheck {
  private Wave41GrinCprOptGateCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionDefaultByteIdentical();
    regressionExplicitFalseRestoresLegacy();
    regressionGatesOffNoop();
    positiveGrinCaseKnownCon();
    positiveGrinNestedLet();
    positiveDemandProducerClone();
    negativePolymorphicUnknown();
    negativeRecursiveCyclic();
    negativeDeepChainTerminates();
    regressionDirectLoopUntouched();
    positiveGuardMixedModule();
    negativeGuardPrecision();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave41-grin-cpr-opt-gate-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ properties

  private static final String GRIN_PROP = "ghcjvm.codegen.grinPointsToEvalDevirt";
  private static final String CLONE_PROP = "ghcjvm.codegen.demandProducerCloning";

  private static Map<String, String> saveProps() {
    Map<String, String> prev = new LinkedHashMap<>();
    prev.put(GRIN_PROP, System.getProperty(GRIN_PROP));
    prev.put(CLONE_PROP, System.getProperty(CLONE_PROP));
    return prev;
  }

  private static void restoreProps(Map<String, String> prev) {
    for (Map.Entry<String, String> e : prev.entrySet()) {
      if (e.getValue() == null) {
        System.clearProperty(e.getKey());
      } else {
        System.setProperty(e.getKey(), e.getValue());
      }
    }
  }

  private static void clearGates() {
    System.clearProperty(GRIN_PROP);
    System.clearProperty(CLONE_PROP);
  }

  // ------------------------------------------------------------ JSTG builders

  private static final String UNIT = "w41";

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, null, "v", name, null, 0);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "constructor", UNIT, module, "d", name, null, -1);
  }

  private static Ident tyconIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "tycon", UNIT, module, "t", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident intBoxId() {
    return conIdent("GHC.Internal.Types", "I#");
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind topThunk(Binder binder, List<Ident> free, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.copyOf(free), List.of(), body, LIFTED, false));
  }

  /** Eager top-level constructor binding: {@code t = Con args...}. */
  private static Bind conBind(Ident t, Ident con, List<Arg> args) {
    return new Bind(localBinder(t, LIFTED), new ConRhs("none", con, args, List.of()));
  }

  /**
   * Nest single-bind {@code let}s: non-recursive siblings cannot see each
   * other, so {@code let t = ..; s = ..t.. in body} is expressed as
   * {@code let t = .. in (let s = ..t.. in body)}.
   */
  private static Expr nestedLets(List<Bind> binds, Expr body) {
    Expr out = body;
    for (int i = binds.size() - 1; i >= 0; i--) {
      out = new LetE(false, false, List.of(binds.get(i)), out);
    }
    return out;
  }

  private record FixtureCtors(Map<String, Constructor> ctors, Map<String, TyConEntry> tycons,
      Ident pairId, Ident pairTy, Ident doneId) {}

  private static FixtureCtors fixtureCtors(String module) {
    Ident pairTy = tyconIdent(module, "PairTy");
    Ident pairId = conIdent(module, "Pair");
    Ident doneTy = tyconIdent(module, "DoneTy");
    Ident doneId = conIdent(module, "Done");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId().key(), intBoxCtor());
    ctors.put(pairId.key(), new Constructor(pairId, pairTy, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(doneId.key(), new Constructor(doneId, doneTy, 0, 0, List.of(), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(pairTy.key(), new TyConEntry(pairTy, List.of(pairId), List.of(1)));
    tycons.put(doneTy.key(), new TyConEntry(doneTy, List.of(doneId), List.of(0)));
    return new FixtureCtors(ctors, tycons, pairId, pairTy, doneId);
  }

  private static Doc docWithTycons(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors, Map<String, TyConEntry> tycons) {
    return new Doc(UNIT, module, List.of(), new ArrayList<Item>(List.of(new BindGroup(rec, binds))),
        ctors, tycons, Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * The exact thirteen-pass default list from before the Wave 41 gates
   * (batch 81 slot 2 added {@code closure-env-slim} between {@code
   * demand-thunk-elision} and {@code lambda-lift}, rem-p2-perf-sub2x added
   * {@code staged-pap-complete} between {@code demand-thunk-elision} and
   * {@code closure-env-slim}, and batch 82 slot 2E appended {@code
   * forwarder-call-through} last, matching {@link JstgOpt}).
   */
  private static List<JstgPass> preWave41Default() {
    return List.of(JstgOpt.forName("char-builder-sink"),
        JstgOpt.forName("peephole-licm"),
        JstgOpt.forName("counted-array-loop"),
        JstgOpt.forName("stream-fold"),
        JstgOpt.forName("peephole-licm"),
        JstgOpt.forName("result-wrapped-tmc"),
        JstgOpt.forName("constructor-specialize"),
        JstgOpt.forName("known-hof-specialize"),
        JstgOpt.forName("demand-thunk-elision"),
        JstgOpt.forName("staged-pap-complete"),
        JstgOpt.forName("closure-env-slim"),
        JstgOpt.forName("lambda-lift"),
        JstgOpt.forName("forwarder-call-through"));
  }

  // ------------------------------------------------------- compile/run infra

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Map<String, Doc> units = Map.of(doc.module(), doc);
    Admission admission = new Admission(units);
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
    Codegen cg = new Codegen(admission, doc, verdicts, false);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w41: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w41: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private static long runEntryN(Info entry, Object... args) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < args.length; i++) {
      f.r[i] = args[i];
    }
    f.next = entry;
    int status = runToDone(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException("status=" + status + " fault=" + f.faultMessage());
    }
    return conWord(f.r[0]);
  }

  private static long conWord(Object o) {
    if (!(o instanceof Con c)) {
      throw new IllegalStateException("expected Con, got " + o);
    }
    return c.word(0);
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private static List<String> lifted(int n) {
    List<String> out = new ArrayList<>();
    for (int i = 0; i < n; i++) {
      out.add("lifted");
    }
    return out;
  }

  private static Expr intConst(long v) {
    return new ConE(intBoxId(), List.of(new LitArg(intLit(Long.toString(v)))), List.of(INT));
  }

  /**
   * Count top-level binds whose binder name ends with the given clone
   * suffix. Clone keys are fresh canonical JSON renders, so the check
   * is on the name, which carries the {@code $cpr} /
   * {@code $strictFields} suffix.
   */
  private static int countClones(Doc doc, String suffix) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().name().endsWith(suffix)) {
            n++;
          }
        }
      }
    }
    return n;
  }

  /** Count top-level clone siblings derived from one producer name. */
  private static int countClonesWithPrefix(Doc doc, String baseName) {
    int n = 0;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          String name = b.binder().id().name();
          if (!name.equals(baseName) && name.startsWith(baseName)) {
            n++;
          }
        }
      }
    }
    return n;
  }

  /** Find one top-level bind by exact key, or null. */
  private static Bind findTop(Doc doc, String key) {
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.binder().id().key().equals(key)) {
            return b;
          }
        }
      }
    }
    return null;
  }

  // --------------------------------------------- regression leg (gates off)

  /** The promoted default pipeline: the legacy thirteen passes plus the default-on GRIN gate. */
  private static List<JstgPass> promotedDefault() {
    List<JstgPass> passes = new ArrayList<>(preWave41Default());
    passes.add(JstgOpt.forName("grin-points-to-eval-devirt"));
    return List.copyOf(passes);
  }

  /**
   * Regression: with both gates unset (the new default), {@code
   * JstgOpt.run(doc, "default")} is byte-identical (structurally equal)
   * to the explicit promoted pass list, so the promotion changes
   * nothing beyond the intended default-on GRIN gate.
   */
  private static void regressionDefaultByteIdentical() {
    Map<String, String> prev = saveProps();
    try {
      clearGates();
      Doc doc = eligibleDoc("W41Regr");
      Doc viaDefault = JstgOpt.run(doc, "default", new OptCtx());
      Doc viaExplicit = JstgOpt.runPasses(doc, promotedDefault(), new OptCtx());
      check("w41: default pipeline byte-identical at default",
          viaDefault.equals(viaExplicit), "default != explicit promoted output");
    } catch (Throwable e) {
      check("w41: default pipeline byte-identical at default", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Negative (-) leg: with the promoted GRIN gate explicitly
   * {@code =false}, {@code JstgOpt.run(doc, "default")} is
   * byte-identical to the exact thirteen-pass pre-Wave-41 pipeline, so the
   * fail-closed kill-switch restores the legacy pipeline.
   */
  private static void regressionExplicitFalseRestoresLegacy() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "false");
      System.clearProperty(CLONE_PROP);
      Doc doc = eligibleDoc("W41RegrOff");
      Doc viaDefault = JstgOpt.run(doc, "default", new OptCtx());
      Doc viaExplicit = JstgOpt.runPasses(doc, preWave41Default(), new OptCtx());
      check("w41: default pipeline byte-identical with gates off",
          viaDefault.equals(viaExplicit), "default != legacy thirteen-pass output");
    } catch (Throwable e) {
      check("w41: default pipeline byte-identical with gates off", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Regression: with both gates explicitly off, applying either gate
   * pass alone is a no-op returning the identical document (no rewrite,
   * no stats), so explicit {@code =false} is the only way to disengage
   * the promoted behavior.
   */
  private static void regressionGatesOffNoop() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "false");
      System.setProperty(CLONE_PROP, "false");
      Doc doc = eligibleDoc("W41RegrNoop");
      OptCtx ctx = new OptCtx();
      Doc grinOut = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      Doc cloneOut = JstgOpt.runPasses(doc,
          List.of(new DemandProducerCloningPass()), ctx);
      check("w41: grin gate off is identity", grinOut == doc, "rewrote with gate off");
      check("w41: clone gate off is identity", cloneOut == doc, "rewrote with gate off");
      check("w41: gates off record no rewrites", ctx.totalRewrites() == 0,
          "rewrites=" + ctx.totalRewrites());
    } catch (Throwable e) {
      check("w41: gates-off no-op regression", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Shared eligible fixture: a known top-level constructor value
   * (GRIN-positive) plus a demanded single-constructor producer
   * (clone-positive). Both gates engage on this module; the default
   * pipeline must ignore it.
   */
  private static Doc eligibleDoc(String module) {
    FixtureCtors fx = fixtureCtors(module);
    Ident one = gid(UNIT, module, "one");
    Ident two = gid(UNIT, module, "two");
    Ident t = gid(UNIT, module, "t");
    Ident run = gid(UNIT, module, "run");
    Ident mkPair = gid(UNIT, module, "mkPair");
    Ident px = lid("w41e-px");
    Ident py = lid("w41e-py");
    Ident runFst = gid(UNIT, module, "runFst");
    Ident dum = lid("w41e-dum");
    Ident a = lid("w41e-a");
    Ident b = lid("w41e-b");
    Ident fx1 = lid("w41e-fx1");
    Ident fx2 = lid("w41e-fx2");
    Ident cb = lid("w41e-cb");
    List<Bind> binds = List.of(
        new Bind(localBinder(one, LIFTED),
            new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("1"))), List.of())),
        new Bind(localBinder(two, LIFTED),
            new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("2"))), List.of())),
        conBind(t, fx.pairId(), List.of(new VarArg(one), new VarArg(two))),
        fun(run, List.of(localBinder(dum, LIFTED)), LIFTED,
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(a, List.of()))))),
        new Bind(topBinder(mkPair, LIFTED),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)),
                new ConE(fx.pairId(), List.of(new VarArg(px), new VarArg(py)),
                    List.of(LIFTED, LIFTED)),
                LIFTED, false)),
        fun(runFst, List.of(localBinder(fx1, LIFTED), localBinder(fx2, LIFTED)), LIFTED,
            new CaseE(new App(mkPair, List.of(new VarArg(fx1), new VarArg(fx2))),
                localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(a, List.of()))))));
    return docWithTycons(module, binds, false, fx.ctors(), fx.tycons());
  }

  // ------------------------------------------------- positive (+) leg

  /**
   * Positive: the GRIN gate materializes a {@code case} scrutinee that
   * points at a known constructor value into a direct {@link ConE}.
   * The rewritten document verifies, compiles, passes
   * {@link Loader#check}, and evaluates to the exact gate-off value.
   */
  private static void positiveGrinCaseKnownCon() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      String module = "W41GrinCon";
      Doc doc = eligibleDoc(module);
      OptCtx ctx = new OptCtx();
      Doc out = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      check("w41: grin gate rewrites the known-con scrutinee",
          ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites() == 1,
          "rewrote=" + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites());
      Bind run = findTop(out, gid(UNIT, module, "run").key());
      boolean scrutIsCon = run != null && run.rhs() instanceof Closure c
          && c.body() instanceof CaseE k && k.scrut() instanceof ConE;
      check("w41: grin scrutinee is a direct ConE", scrutIsCon, "no ConE scrutinee");
      try {
        JstgVerify.verify(out);
        check("w41: grin output verifies", true, "");
      } catch (Throwable e) {
        check("w41: grin output verifies", false, String.valueOf(e));
      }
      try {
        Compiled on = compileDoc(out);
        checkLoader(on, "grin on");
        Compiled off = compileDoc(doc);
        checkLoader(off, "grin off");
        Info onInfo = linkEntry(on, module, "run", 1, lifted(1), lifted(1));
        Info offInfo = linkEntry(off, module, "run", 1, lifted(1), lifted(1));
        long onV = runEntryN(onInfo, intCon(0));
        long offV = runEntryN(offInfo, intCon(0));
        check("w41: grin evaluates the first field", onV == 1L, "got=" + onV);
        check("w41: grin preserves exact semantics", onV == offV,
            "on=" + onV + " off=" + offV);
      } catch (Throwable e) {
        check("w41: grin compiles and runs", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: grin positive", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Positive boundary: a nested (function-local) constructor value with
   * literal fields devirtualizes too, exercising the shadowing-aware
   * local points-to environment.
   */
  private static void positiveGrinNestedLet() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      String module = "W41GrinNest";
      FixtureCtors fx = fixtureCtors(module);
      Ident run = gid(UNIT, module, "runN");
      Ident dum = lid("w41n-dum");
      Ident t = lid("w41n-t");
      Ident a = lid("w41n-a");
      Ident b = lid("w41n-b");
      Ident cb = lid("w41n-cb");
      Bind runBind = fun(run, List.of(localBinder(dum, LIFTED)), LIFTED,
          nestedLets(
              List.of(conBind(t, fx.pairId(),
                  List.of(new LitArg(intLit("3")), new LitArg(intLit("4"))))),
              new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                  new AltType("alg", 0, null, null),
                  List.of(new Alt("data", fx.pairId(), null,
                      List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                      new App(b, List.of()))))));
      Doc doc = docWithTycons(module, List.of(runBind), false, fx.ctors(), fx.tycons());
      OptCtx ctx = new OptCtx();
      Doc out = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      check("w41: grin rewrites the nested-let scrutinee",
          ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites() == 1,
          "rewrote=" + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites());
      try {
        JstgVerify.verify(out);
        check("w41: grin nested output verifies", true, "");
      } catch (Throwable e) {
        check("w41: grin nested output verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: grin nested positive", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Positive: the demand gate clones a demanded single-constructor
   * producer into bounded {@code $cpr} / {@code $strictFields} siblings
   * and retargets the demanding call sites. At most two clones exist per
   * function, the pass is idempotent, and everything verifies,
   * compiles, passes {@link Loader#check}, and evaluates identically.
   */
  private static void positiveDemandProducerClone() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "false");
      System.setProperty(CLONE_PROP, "true");
      String module = "W41Clone";
      FixtureCtors fx = fixtureCtors(module);
      Ident mkPair = gid(UNIT, module, "mkPair");
      Ident px = lid("w41k-px");
      Ident py = lid("w41k-py");
      Ident runFst = gid(UNIT, module, "runFst");
      Ident runTag = gid(UNIT, module, "runTag");
      Ident fx1 = lid("w41k-fx1");
      Ident fx2 = lid("w41k-fx2");
      Ident a = lid("w41k-a");
      Ident b = lid("w41k-b");
      Ident cb = lid("w41k-cb");
      Bind mkBind = new Bind(topBinder(mkPair, LIFTED),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)),
              new ConE(fx.pairId(), List.of(new VarArg(px), new VarArg(py)),
                  List.of(LIFTED, LIFTED)),
              LIFTED, false));
      Bind fstBind = fun(runFst,
          List.of(localBinder(fx1, LIFTED), localBinder(fx2, LIFTED)), LIFTED,
          new CaseE(new App(mkPair, List.of(new VarArg(fx1), new VarArg(fx2))),
              localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      Ident mkDone = gid(UNIT, module, "mkDone");
      Bind doneBind = new Bind(topBinder(mkDone, LIFTED),
          new Closure("reentrant", "none", List.of(),
              List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)),
              new ConE(fx.doneId(), List.of(), List.of()),
              LIFTED, false));
      Bind tagBind = fun(runTag,
          List.of(localBinder(fx1, LIFTED), localBinder(fx2, LIFTED)), LIFTED,
          new CaseE(new App(mkDone, List.of(new VarArg(fx1), new VarArg(fx2))),
              localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.doneId(), null, List.of(), intConst(7)))));
      Doc doc = docWithTycons(module, List.of(mkBind, fstBind, doneBind, tagBind), false,
          fx.ctors(), fx.tycons());
      OptCtx ctx = new OptCtx();
      Doc out = JstgOpt.runPasses(doc,
          List.of(new DemandProducerCloningPass()), ctx);
      int cpr = countClones(out, "$cpr");
      int strict = countClones(out, "$strictFields");
      check("w41: clone gate emits bounded siblings", cpr == 1 && strict == 1,
          "$cpr=" + cpr + " $strictFields=" + strict);
      int mkPairClones = countClonesWithPrefix(out, mkPair.name());
      int mkDoneClones = countClonesWithPrefix(out, mkDone.name());
      check("w41: clone gate respects the per-function budget",
          mkPairClones <= 2 && mkDoneClones <= 2,
          "mkPair=" + mkPairClones + " mkDone=" + mkDoneClones);
      check("w41: clone gate retargets demanding sites",
          ctx.statsFor(DemandProducerCloningPass.NAME).rewrittenSites() >= 3,
          "rewrites=" + ctx.statsFor(DemandProducerCloningPass.NAME).rewrittenSites());
      // Idempotence: a second run over the output changes nothing.
      OptCtx ctx2 = new OptCtx();
      Doc again = JstgOpt.runPasses(out,
          List.of(new DemandProducerCloningPass()), ctx2);
      check("w41: clone gate is idempotent", again.equals(out),
          "second run differs");
      check("w41: clone gate second run rewrites nothing",
          ctx2.statsFor(DemandProducerCloningPass.NAME).rewrittenSites() == 0,
          "rewrites=" + ctx2.statsFor(DemandProducerCloningPass.NAME).rewrittenSites());
      try {
        JstgVerify.verify(out);
        check("w41: clone output verifies", true, "");
      } catch (Throwable e) {
        check("w41: clone output verifies", false, String.valueOf(e));
      }
      try {
        Compiled on = compileDoc(out);
        checkLoader(on, "clone on");
        Compiled off = compileDoc(doc);
        checkLoader(off, "clone off");
        Info onFst = linkEntry(on, module, "runFst", 2, lifted(2), lifted(1));
        Info offFst = linkEntry(off, module, "runFst", 2, lifted(2), lifted(1));
        long onV = runEntryN(onFst, intCon(5), intCon(6));
        long offV = runEntryN(offFst, intCon(5), intCon(6));
        check("w41: clone evaluates the first field", onV == 5L, "got=" + onV);
        check("w41: clone preserves exact semantics", onV == offV,
            "on=" + onV + " off=" + offV);
        Info onTag = linkEntry(on, module, "runTag", 2, lifted(2), lifted(1));
        long tagV = runEntryN(onTag, intCon(5), intCon(6));
        check("w41: clone nullary-demand site evaluates", tagV == 7L, "got=" + tagV);
      } catch (Throwable e) {
        check("w41: clone compiles and runs", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: clone positive", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  // ------------------------------------------------- negative (-) leg

  /**
   * Negative: polymorphic bodies (returning a formal or an unknown
   * call) and scrutinees over formals are never rewritten by either
   * gate — unknown flows stay unknown, fail closed.
   */
  private static void negativePolymorphicUnknown() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.setProperty(CLONE_PROP, "true");
      String module = "W41NegPoly";
      FixtureCtors fx = fixtureCtors(module);
      Ident poly = gid(UNIT, module, "poly");
      Ident pf = lid("w41g-pf");
      Ident px = lid("w41g-px");
      Ident runU = gid(UNIT, module, "runU");
      Ident v = lid("w41g-v");
      Ident a = lid("w41g-a");
      Ident b = lid("w41g-b");
      Ident cb = lid("w41g-cb");
      Bind polyBind = fun(poly,
          List.of(localBinder(pf, LIFTED), localBinder(px, LIFTED)), LIFTED,
          new App(pf, List.of(new VarArg(px))));
      Bind runBind = fun(runU, List.of(localBinder(v, LIFTED)), LIFTED,
          new CaseE(new App(v, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      Doc doc = docWithTycons(module, List.of(polyBind, runBind), false,
          fx.ctors(), fx.tycons());
      OptCtx ctx = new OptCtx();
      Doc grinOut = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      Doc cloneOut = JstgOpt.runPasses(doc,
          List.of(new DemandProducerCloningPass()), ctx);
      check("w41: polymorphic input not rewritten by grin", grinOut == doc,
          "mis-rewrite of unknown flow");
      check("w41: polymorphic input not rewritten by cloning", cloneOut == doc,
          "mis-rewrite of polymorphic producer");
      check("w41: negative polymorphic records no rewrites", ctx.totalRewrites() == 0,
          "rewrites=" + ctx.totalRewrites());
      try {
        JstgVerify.verify(doc);
        check("w41: negative polymorphic input verifies", true, "");
      } catch (Throwable e) {
        check("w41: negative polymorphic input verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: negative polymorphic", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Negative: mutually-recursive and self-recursive producers are never
   * cloned, and cyclic thunk delegations never devirtualize — every
   * cycle terminates with an unknown verdict and the document is left
   * identically alone.
   */
  private static void negativeRecursiveCyclic() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.setProperty(CLONE_PROP, "true");
      String module = "W41NegRec";
      FixtureCtors fx = fixtureCtors(module);
      Ident f = gid(UNIT, module, "f");
      Ident g = gid(UNIT, module, "g");
      Ident h = gid(UNIT, module, "h");
      Ident ca = gid(UNIT, module, "ca");
      Ident cbT = gid(UNIT, module, "cbT");
      Ident runC = gid(UNIT, module, "runC");
      Ident x = lid("w41r-x");
      Ident a = lid("w41r-a");
      Ident b = lid("w41r-b");
      Ident cb = lid("w41r-cb");
      Ident d = lid("w41r-d");
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(g, List.of(new VarArg(x))), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      Bind gBind = fun(g, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(f, List.of(new VarArg(x))), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(b, List.of())))));
      Bind hBind = fun(h, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(h, List.of(new VarArg(x))), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      Bind caBind = topThunk(localBinder(ca, LIFTED), List.of(),
          new App(cbT, List.of()));
      Bind cbBind = topThunk(localBinder(cbT, LIFTED), List.of(),
          new App(ca, List.of()));
      Bind runBind = fun(runC, List.of(localBinder(d, LIFTED)), LIFTED,
          new CaseE(new App(ca, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      List<Item> items = new ArrayList<>();
      items.add(new BindGroup(true, List.of(fBind, gBind)));
      items.add(new BindGroup(true, List.of(hBind)));
      items.add(new BindGroup(true, List.of(caBind, cbBind)));
      items.add(new BindGroup(false, List.of(runBind)));
      Doc doc = new Doc(UNIT, module, List.of(), items,
          fx.ctors(), fx.tycons(), Map.of(),
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      OptCtx ctx = new OptCtx();
      Doc grinOut = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      Doc cloneOut = JstgOpt.runPasses(doc,
          List.of(new DemandProducerCloningPass()), ctx);
      check("w41: cyclic thunk loop not devirtualized", grinOut == doc,
          "mis-rewrite of a cyclic delegation");
      check("w41: recursive producers not cloned", cloneOut == doc,
          "mis-rewrite of recursive producers");
      check("w41: negative recursive records no rewrites", ctx.totalRewrites() == 0,
          "rewrites=" + ctx.totalRewrites());
      try {
        JstgVerify.verify(doc);
        check("w41: negative recursive input verifies", true, "");
      } catch (Throwable e) {
        check("w41: negative recursive input verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: negative recursive", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * Negative: a 200-link thunk delegation chain terminates (bounded
   * resolution refuses past the depth cap) with the document left
   * identically alone.
   */
  private static void negativeDeepChainTerminates() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.setProperty(CLONE_PROP, "true");
      String module = "W41NegDeep";
      FixtureCtors fx = fixtureCtors(module);
      List<Bind> binds = new ArrayList<>();
      Ident t0 = gid(UNIT, module, "dt0");
      binds.add(new Bind(localBinder(t0, LIFTED),
          new ConRhs("none", fx.pairId(),
              List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))), List.of())));
      Ident prevT = t0;
      for (int i = 1; i <= 200; i++) {
        Ident ti = gid(UNIT, module, "dt" + i);
        binds.add(topThunk(localBinder(ti, LIFTED), List.of(), new App(prevT, List.of())));
        prevT = ti;
      }
      Ident runD = gid(UNIT, module, "runD");
      Ident dum = lid("w41d-dum");
      Ident a = lid("w41d-a");
      Ident b = lid("w41d-b");
      Ident cb = lid("w41d-cb");
      binds.add(fun(runD, List.of(localBinder(dum, LIFTED)), LIFTED,
          new CaseE(new App(prevT, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of()))))));
      Doc doc = docWithTycons(module, binds, false, fx.ctors(), fx.tycons());
      OptCtx ctx = new OptCtx();
      Doc grinOut = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      check("w41: deep delegation chain terminates unrewritten", grinOut == doc,
          "mis-rewrite past the depth cap");
      check("w41: negative deep chain records no rewrites", ctx.totalRewrites() == 0,
          "rewrites=" + ctx.totalRewrites());
      try {
        JstgVerify.verify(doc);
        check("w41: negative deep chain verifies", true, "");
      } catch (Throwable e) {
        check("w41: negative deep chain verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: negative deep chain", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  // ----------------------- WO-W41-05 direct-loop guard triad (INV-QUAL-007)

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  /**
   * Shared fixture: a known top-level constructor value ({@code tG}, the
   * GRIN devirtualization bait) cased over by two tight scalar worker
   * loops (a {@code $jvmDirect}-suffixed two-argument loop and a GHC
   * {@code $w}-style one-argument prim-case loop), a mutually-recursive
   * scalar pair in a {@code rec} group, and one lazy lifted control
   * binding. Every loop body cases over the known constructor, so without
   * the guard each loop would devirtualize exactly like the lazy control.
   */
  private static Doc directGuardDoc(String module) {
    FixtureCtors fx = fixtureCtors(module);
    Ident t = gid(UNIT, module, "tG");
    Ident one = gid(UNIT, module, "oneG");
    Ident two = gid(UNIT, module, "twoG");
    Ident goDirect = gid(UNIT, module, "go$jvmDirect");
    Ident wgo = gid(UNIT, module, "$wgo");
    Ident ping = gid(UNIT, module, "mPing");
    Ident pong = gid(UNIT, module, "mPong");
    Ident run = gid(UNIT, module, "runG");
    Ident x = lid("w41d-x");
    Ident y = lid("w41d-y");
    Ident n = lid("w41d-n");
    Ident px = lid("w41d-px");
    Ident qx = lid("w41d-qx");
    Ident dum = lid("w41d-dum");
    Ident a = lid("w41d-a");
    Ident b = lid("w41d-b");
    Ident cb = lid("w41d-cb");
    Ident ci = lid("w41d-ci");
    Bind oneBind = new Bind(localBinder(one, LIFTED),
        new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("3"))), List.of()));
    Bind twoBind = new Bind(localBinder(two, LIFTED),
        new ConRhs("none", intBoxId(), List.of(new LitArg(intLit("4"))), List.of()));
    Bind tBind = conBind(t, fx.pairId(), List.of(new VarArg(one), new VarArg(two)));
    Bind goBind = new Bind(topBinder(goDirect, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT)),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(goDirect, List.of(new VarArg(x), new VarArg(y)))))),
            INT, false));
    Expr wgoBait = new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", fx.pairId(), null,
            List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
            new App(wgo, List.of(new VarArg(n))))));
    Bind wgoBind = new Bind(topBinder(wgo, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT)),
            new CaseE(
                new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
                    INT, null),
                localBinder(ci, INT), primInt(), List.of(
                    new Alt("lit", null, intLit("1"), List.of(), wgoBait),
                    new Alt("default", null, null, List.of(), wgoBait))),
            INT, false));
    Bind pingBind = new Bind(topBinder(ping, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(px, INT)),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(pong, List.of(new VarArg(px)))))),
            INT, false));
    Bind pongBind = new Bind(topBinder(pong, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(qx, INT)),
            new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(ping, List.of(new VarArg(qx)))))),
            INT, false));
    Bind runBind = fun(run, List.of(localBinder(dum, LIFTED)), LIFTED,
        new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", fx.pairId(), null,
                List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                new App(a, List.of())))));
    List<Item> items = new ArrayList<>();
    items.add(new BindGroup(false, List.of(oneBind, twoBind, tBind, goBind, wgoBind, runBind)));
    items.add(new BindGroup(true, List.of(pingBind, pongBind)));
    return new Doc(UNIT, module, List.of(), items,
        fx.ctors(), fx.tycons(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  /**
   * INV-QUAL-007 regression leg: with the GRIN gate on, every
   * {@code $jvmDirect} / tight scalar worker-loop binding is left
   * byte-identical (structurally equal before/after), even though each
   * loop body cases over a known constructor value that devirtualizes
   * cleanly outside loops (see {@code positiveGrinCaseKnownCon}, which
   * proves the same scrutinee shape rewrites without the guard, so this
   * reproducer fails first on the unguarded pass).
   */
  private static void regressionDirectLoopUntouched() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      String module = "W41DirectRegr";
      Doc doc = directGuardDoc(module);
      OptCtx ctx = new OptCtx();
      Doc out = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      for (String name : List.of("go$jvmDirect", "$wgo", "mPing", "mPong")) {
        Bind before = findTop(doc, gid(UNIT, module, name).key());
        Bind after = findTop(out, gid(UNIT, module, name).key());
        check("w41: regression direct loop " + name + " untouched",
            before != null && before.equals(after), "loop was rewritten");
      }
      try {
        JstgVerify.verify(out);
        check("w41: regression direct-loop output verifies", true, "");
      } catch (Throwable e) {
        check("w41: regression direct-loop output verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: regression direct loop", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * INV-QUAL-007 positive ({@code +}) leg: in a module mixing guarded
   * scalar loops with ordinary lazy heap-constructor bindings, the lazy
   * binding STILL devirtualizes (exactly one rewrite, direct {@link ConE}
   * scrutinee) while every loop stays identical; the whole output
   * verifies, compiles, passes {@link Loader#check}, and evaluates the
   * lazy entry to the exact gate-off value.
   */
  private static void positiveGuardMixedModule() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      String module = "W41DirectPos";
      Doc doc = directGuardDoc(module);
      OptCtx ctx = new OptCtx();
      Doc out = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      check("w41: positive guard rewrites only the lazy control",
          ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites() == 1,
          "rewrote=" + ctx.statsFor(GrinPointsToEvalDevirtPass.NAME).rewrittenSites());
      Bind run = findTop(out, gid(UNIT, module, "runG").key());
      boolean scrutIsCon = run != null && run.rhs() instanceof Closure c
          && c.body() instanceof CaseE k && k.scrut() instanceof ConE;
      check("w41: positive guard lazy scrutinee is a direct ConE", scrutIsCon,
          "no ConE scrutinee");
      for (String name : List.of("go$jvmDirect", "$wgo", "mPing", "mPong")) {
        Bind before = findTop(doc, gid(UNIT, module, name).key());
        Bind after = findTop(out, gid(UNIT, module, name).key());
        check("w41: positive guard loop " + name + " unchanged",
            before != null && before.equals(after), "loop was rewritten");
      }
      try {
        JstgVerify.verify(out);
        check("w41: positive guard output verifies", true, "");
      } catch (Throwable e) {
        check("w41: positive guard output verifies", false, String.valueOf(e));
      }
      try {
        Compiled on = compileDoc(out);
        checkLoader(on, "guard on");
        Compiled off = compileDoc(doc);
        checkLoader(off, "guard off");
        Info onInfo = linkEntry(on, module, "runG", 1, lifted(1), lifted(1));
        Info offInfo = linkEntry(off, module, "runG", 1, lifted(1), lifted(1));
        long onV = runEntryN(onInfo, intCon(0));
        long offV = runEntryN(offInfo, intCon(0));
        check("w41: positive guard evaluates the first field", onV == 3L, "got=" + onV);
        check("w41: positive guard preserves exact semantics", onV == offV,
            "on=" + onV + " off=" + offV);
      } catch (Throwable e) {
        check("w41: positive guard compiles and runs", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: positive guard", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  /**
   * INV-QUAL-007 negative ({@code -}) leg: the guard is precise, not a
   * blanket recursion exemption. Lifted self-recursive functions,
   * mutually-recursive lifted producers, cyclic thunk delegations, and
   * polymorphic/unknown scrutinees are NOT scalar loops, so they still
   * fail closed through the existing UNKNOWN rules (never
   * mis-devirtualized): the document is left identically alone with zero
   * rewrites, resolution terminates, and the output verifies. Corrupt or
   * adversarial recursive shapes are refused, never rewritten.
   */
  private static void negativeGuardPrecision() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      String module = "W41DirectNeg";
      FixtureCtors fx = fixtureCtors(module);
      Ident f = gid(UNIT, module, "fLift");
      Ident g = gid(UNIT, module, "gLift");
      Ident ca = gid(UNIT, module, "caN");
      Ident cbT = gid(UNIT, module, "cbN");
      Ident poly = gid(UNIT, module, "polyN");
      Ident runU = gid(UNIT, module, "runN");
      Ident x = lid("w41n-x");
      Ident v = lid("w41n-v");
      Ident pf = lid("w41n-pf");
      Ident a = lid("w41n-a");
      Ident b = lid("w41n-b");
      Ident cb = lid("w41n-cb");
      // Lifted self-recursion: scalar-guard must NOT match (lifted formal),
      // and points-to must refuse the known-function target (fail closed).
      Bind fBind = fun(f, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(f, List.of(new VarArg(x))), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      Bind gBind = fun(g, List.of(localBinder(x, LIFTED)), LIFTED,
          new CaseE(new App(f, List.of(new VarArg(x))), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(b, List.of())))));
      Bind caBind = topThunk(localBinder(ca, LIFTED), List.of(),
          new App(cbT, List.of()));
      Bind cbBind = topThunk(localBinder(cbT, LIFTED), List.of(),
          new App(ca, List.of()));
      Bind polyBind = fun(poly,
          List.of(localBinder(pf, LIFTED), localBinder(x, LIFTED)), LIFTED,
          new App(pf, List.of(new VarArg(x))));
      Bind runBind = fun(runU, List.of(localBinder(v, LIFTED)), LIFTED,
          new CaseE(new App(v, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", fx.pairId(), null,
                  List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                  new App(a, List.of())))));
      List<Item> items = new ArrayList<>();
      items.add(new BindGroup(true, List.of(fBind, gBind)));
      items.add(new BindGroup(true, List.of(caBind, cbBind)));
      items.add(new BindGroup(false, List.of(polyBind, runBind)));
      Doc doc = new Doc(UNIT, module, List.of(), items,
          fx.ctors(), fx.tycons(), Map.of(),
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      OptCtx ctx = new OptCtx();
      Doc grinOut = JstgOpt.runPasses(doc,
          List.of(new GrinPointsToEvalDevirtPass()), ctx);
      check("w41: negative guard leaves non-scalar recursion alone", grinOut == doc,
          "mis-rewrite of lifted/cyclic/polymorphic input");
      check("w41: negative guard records no rewrites", ctx.totalRewrites() == 0,
          "rewrites=" + ctx.totalRewrites());
      try {
        JstgVerify.verify(doc);
        check("w41: negative guard input verifies", true, "");
      } catch (Throwable e) {
        check("w41: negative guard input verifies", false, String.valueOf(e));
      }
    } catch (Throwable e) {
      check("w41: negative guard", false, String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }
}
