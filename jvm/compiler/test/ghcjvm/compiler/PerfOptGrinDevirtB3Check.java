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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.DemandProducerCloningPass;
import ghcjvm.compiler.opt.ForwarderCallThroughPass;
import ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass;
import ghcjvm.compiler.opt.JstgOpt;
import ghcjvm.compiler.opt.JstgVerify;
import ghcjvm.compiler.opt.KnownHofSpecializePass;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.compiler.opt.SmallWrapperInlinePass;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Lane {@code perf(opt-grin-devirt-b3)} acceptance check.
 *
 * <p>Covers the B3 hot-path slice over the five GRIN/devirtualization
 * optimizer passes ({@code grin-points-to-eval-devirt}, {@code
 * forwarder-call-through}, {@code known-hof-specialize}, {@code
 * small-wrapper-inline}, {@code demand-producer-clone}): redundant
 * compiler work removed while every rewrite decision stays
 * byte-identical:
 *
 * <ul>
 *   <li>single-walk direct-loop callee census in {@code
 *       GrinPointsToEvalDevirtPass} (one linear walk per binding instead
 *       of one walk per group sibling) plus the shared {@code UNKNOWN}
 *       miss instance;</li>
 *   <li>memoized forwarder terminus with path compression in {@code
 *       ForwarderCallThroughPass} (shared chain suffixes walked once per
 *       document, not once per key);</li>
 *   <li>single-pass specialization mapping census in {@code
 *       KnownHofSpecializePass} (one linear walk instead of up to six
 *       stream pipelines per saturated call site);</li>
 *   <li>single-walk wrapper body census in {@code
 *       SmallWrapperInlinePass} (node count plus closure scan fused)
 *       with an O(1) chain-membership set and a stream-free delegation
 *       check;</li>
 *   <li>join-key-free retarget maps plus set-free sibling mention walks
 *       in {@code DemandProducerCloningPass} (no per-case string concat,
 *       no per-query set allocations).</li>
 * </ul>
 *
 * <p>INV-QUAL-007 triad mapping:
 *
 * <ul>
 *   <li>regression: reflective legs over the new remediation members
 *       (census methods, shared miss instance, memo overload, split
 *       retarget maps, cold accounting hooks). Each leg fails on the
 *       pre-slice passes (member absent) and passes after.</li>
 *   <li>positive (+): every owned pass still fires on its eligible
 *       shape (known-con materialization, forwarder collapse, wrapper
 *       inline, HOF clone, producer clone); every rewritten document
 *       verifies; the forwarder pre/post pair Loader-verifies and
 *       executes to the same value; the real-corpus default pipeline
 *       verifies clean and is deterministic.</li>
 *   <li>negative (-): the trigger-free document runs all five owned
 *       passes with zero rewrites and byte-identical output.</li>
 * </ul>
 */
public final class PerfOptGrinDevirtB3Check {
  private PerfOptGrinDevirtB3Check() {}

  private static final Path REAL_BA_MAIN = Paths.get(
      "jvm/compiler/test/ghcjvm/compiler/fixtures/w28-real/bytearray-compare-copy/Main.jstg.json");

  private static final String GRIN_PROP = "ghcjvm.codegen.grinPointsToEvalDevirt";
  private static final String CLONE_PROP = "ghcjvm.codegen.demandProducerCloning";

  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();

  public static void main(String[] args) throws Exception {
    try {
      gate1Reflection();
      gate2Fires();
      gate3NoTriggerRefusals();
      gate4CorpusPipeline();
      gate5ExecParity();
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "PerfOptGrinDevirtB3Check: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
      System.out.println("PerfOptGrinDevirtB3Check PASSED");
    }
  }

  private static void ok(String name) {
    total++;
    passed++;
    System.out.println("ok " + name);
  }

  private static void check(boolean cond, String name) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name);
      System.out.println("FAIL " + name);
    }
  }

  private static void check(boolean cond, String name, String detail) {
    total++;
    if (cond) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  // ------------------------------------------------------------ scaffold

  private static final String UNIT = "pogb3";
  private static final String MODULE = "Pogb3Check";

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static int uqSeq = 0;

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", UNIT);
    return new Ident(Json.render(m), "binding", UNIT, module, "v", name, null, -1);
  }

  private static Ident extId(String unit, String module, String name) {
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
    m.put("name", name + "_" + (uqSeq++));
    m.put("ns", "v");
    m.put("ord", 0);
    return new Ident(Json.render(m), "binding", null, null, "v",
        name + "_" + (uqSeq - 1), null, 0);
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

  private static AltType algAlt() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType primAlt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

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

  private record FixtureCtors(Map<String, Constructor> ctors, Map<String, TyConEntry> tycons,
      Ident pairId, Ident pairTy, Ident doneId) {}

  private static FixtureCtors fixtureCtors(String module) {
    Ident pairTy = tyconIdent(module, "PairTy");
    Ident pairId = conIdent(module, "Pair");
    Ident doneTy = tyconIdent(module, "DoneTy");
    Ident doneId = conIdent(module, "Done");
    Ident intBoxId = conIdent("GHC.Internal.Types", "I#");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxId.key(), new Constructor(intBoxId, null, 1, 1, INT, null));
    ctors.put(pairId.key(), new Constructor(pairId, pairTy, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null));
    ctors.put(doneId.key(), new Constructor(doneId, doneTy, 0, 0, List.of(), null));
    Map<String, TyConEntry> tycons = new LinkedHashMap<>();
    tycons.put(pairTy.key(), new TyConEntry(pairTy, List.of(pairId), List.of(1)));
    tycons.put(doneTy.key(), new TyConEntry(doneTy, List.of(doneId), List.of(0)));
    return new FixtureCtors(ctors, tycons, pairId, pairTy, doneId);
  }

  private static Doc docWith(String module, List<Bind> binds,
      Map<String, Constructor> ctors, Map<String, TyConEntry> tycons,
      Map<String, External> externals) {
    return new Doc(UNIT, module, List.of(), List.of(new BindGroup(false, binds)),
        ctors, tycons, externals,
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  private static int countTopBinds(Doc doc) {
    int n = 0;
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        n += g.binds().size();
      }
    }
    return n;
  }

  private static int countFunTargets(Doc doc, String key) {
    int n = 0;
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        for (int j = 0, k = g.binds().size(); j < k; j++) {
          n += countInBind(g.binds().get(j), key);
        }
      }
    }
    return n;
  }

  private static int countInBind(Bind b, String key) {
    if (b.rhs() instanceof Closure cl && cl.body() != null) {
      return countInExpr(cl.body(), key);
    }
    return 0;
  }

  private static int countInExpr(Expr e, String key) {
    if (e instanceof App a) {
      return a.fun().key().equals(key) ? 1 : 0;
    }
    if (e instanceof CaseE c) {
      int n = countInExpr(c.scrut(), key);
      List<Alt> alts = c.alts();
      for (int i = 0, m = alts.size(); i < m; i++) {
        n += countInExpr(alts.get(i).rhs(), key);
      }
      return n;
    }
    if (e instanceof LetE l) {
      int n = 0;
      List<Bind> binds = l.binds();
      for (int i = 0, m = binds.size(); i < m; i++) {
        n += countInBind(binds.get(i), key);
      }
      return n + countInExpr(l.body(), key);
    }
    if (e instanceof TickE t) {
      return countInExpr(t.body(), key);
    }
    return 0;
  }

  private static int countClones(Doc doc, String suffix) {
    int n = 0;
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        for (int j = 0, k = g.binds().size(); j < k; j++) {
          if (g.binds().get(j).binder().id().name().endsWith(suffix)) {
            n++;
          }
        }
      }
    }
    return n;
  }

  private static Expr topBody(Doc doc) {
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        for (int j = 0, k = g.binds().size(); j < k; j++) {
          Bind b = g.binds().get(j);
          if (b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  private static Expr bindBody(Doc doc, String key) {
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        for (int j = 0, k = g.binds().size(); j < k; j++) {
          Bind b = g.binds().get(j);
          if (b.binder().id().key().equals(key) && b.rhs() instanceof Closure cl) {
            return cl.body();
          }
        }
      }
    }
    return null;
  }

  // ------------------------------------------------------------ Gate 1
  // Regression: the new remediation members exist (fail pre-slice).

  private static void gate1Reflection() {
    try {
      GrinPointsToEvalDevirtPass.class.getDeclaredMethod(
          "collectCalleeKeys", Expr.class, java.util.Set.class);
      ok("b3.grin-callee-census");
    } catch (NoSuchMethodException e) {
      check(false, "b3.grin-callee-census", "single-walk census missing");
    }
    try {
      Class<?> unknown =
          Class.forName("ghcjvm.compiler.opt.GrinPointsToEvalDevirtPass$Target$Unknown");
      unknown.getDeclaredField("INSTANCE");
      ok("b3.grin-unknown-singleton");
    } catch (ClassNotFoundException | NoSuchFieldException e) {
      check(false, "b3.grin-unknown-singleton", "shared miss instance missing");
    }
    try {
      GrinPointsToEvalDevirtPass.class.getDeclaredField("JVM_DIRECT_SUFFIX");
      ok("b3.grin-direct-suffix-const");
    } catch (NoSuchFieldException e) {
      check(false, "b3.grin-direct-suffix-const", "hoisted suffix constant missing");
    }
    try {
      ForwarderCallThroughPass.class.getDeclaredMethod("resolveChain",
          String.class, Map.class, java.util.Set.class, Map.class);
      ok("b3.fwd-terminus-memo");
    } catch (NoSuchMethodException e) {
      check(false, "b3.fwd-terminus-memo", "memoized resolveChain missing");
    }
    try {
      ForwarderCallThroughPass.class.getDeclaredField("AGNOSTIC_CCS");
      ok("b3.fwd-agnostic-ccs");
    } catch (NoSuchFieldException e) {
      check(false, "b3.fwd-agnostic-ccs", "hoisted ccs set missing");
    }
    try {
      SmallWrapperInlinePass.class.getDeclaredMethod("bodyStats", Expr.class);
      ok("b3.wrapper-body-census");
    } catch (NoSuchMethodException e) {
      check(false, "b3.wrapper-body-census", "fused body census missing");
    }
    try {
      Class<?> state = Class.forName("ghcjvm.compiler.opt.SmallWrapperInlinePass$State");
      state.getDeclaredField("chainSet");
      ok("b3.wrapper-chain-set");
    } catch (ClassNotFoundException | NoSuchFieldException e) {
      check(false, "b3.wrapper-chain-set", "O(1) chain set missing");
    }
    try {
      Class<?> planner =
          Class.forName("ghcjvm.compiler.opt.DemandProducerCloningPass$Planner");
      planner.getDeclaredMethod("mentionsKeyDirect", Expr.class, String.class);
      ok("b3.demand-direct-mention");
    } catch (ClassNotFoundException | NoSuchMethodException e) {
      check(false, "b3.demand-direct-mention", "set-free mention walk missing");
    }
    try {
      Class<?> rt =
          Class.forName("ghcjvm.compiler.opt.DemandProducerCloningPass$Retargeter");
      rt.getDeclaredField("retargetCpr");
      rt.getDeclaredField("retargetStrict");
      boolean noJoinKey = true;
      try {
        rt.getDeclaredField("retarget");
        noJoinKey = false;
      } catch (NoSuchFieldException expected) {
        // expected: the join-key map is gone
      }
      check(noJoinKey, "b3.demand-split-retarget");
    } catch (ClassNotFoundException | NoSuchFieldException e) {
      check(false, "b3.demand-split-retarget", "split retarget maps missing");
    }
    try {
      KnownHofSpecializePass.class.getDeclaredField("UPDATE_REENTRANT");
      KnownHofSpecializePass.class.getDeclaredMethod("noteCaptureRepair", OptCtx.class);
      ok("b3.hof-mapping-census");
    } catch (NoSuchFieldException | NoSuchMethodException e) {
      check(false, "b3.hof-mapping-census", "hoisted consts/cold repair missing");
    }
  }

  // ------------------------------------------------------------ Gate 2
  // Positive: every owned pass still fires on its eligible shape.

  /** Eligible GRIN shape: {@code run} scrutinizes a known constructor value. */
  private static Doc grinDoc(String module) {
    FixtureCtors fx = fixtureCtors(module);
    Ident intBoxId = conIdent("GHC.Internal.Types", "I#");
    Ident one = gid(module, "one");
    Ident two = gid(module, "two");
    Ident t = gid(module, "t");
    Ident run = gid(module, "run");
    Ident dum = lid("pog-e-dum");
    Ident a = lid("pog-e-a");
    Ident b = lid("pog-e-b");
    Ident cb = lid("pog-e-cb");
    List<Bind> binds = List.of(
        new Bind(localBinder(one, LIFTED),
            new ConRhs("none", intBoxId, List.of(new LitArg(intLit("1"))), List.of())),
        new Bind(localBinder(two, LIFTED),
            new ConRhs("none", intBoxId, List.of(new LitArg(intLit("2"))), List.of())),
        new Bind(localBinder(t, LIFTED),
            new ConRhs("none", fx.pairId(),
                List.of(new VarArg(one), new VarArg(two)), List.of())),
        new Bind(topBinder(run, LIFTED),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder(dum, LIFTED)),
                new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
                    algAlt(),
                    List.of(new Alt("data", fx.pairId(), null,
                        List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                        new App(a, List.of())))),
                LIFTED, false)));
    return docWith(module, binds, fx.ctors(), fx.tycons(), Map.of());
  }

  /** Eligible forwarder shape: {@code wrap x = method x} plus one saturated site. */
  private static Doc forwarderDoc(String module, Ident method) {
    Ident wrap = gid(module, "wrap");
    Ident bench = gid(module, "bench");
    Ident x = lid("pog-f-x");
    Ident a = lid("pog-f-a");
    Closure wrapCl = new Closure("reentrant", "dont-care", List.of(),
        List.of(localBinder(x, INT)), new App(method, List.of(new VarArg(x))), INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(a, INT)), new App(wrap, List.of(new VarArg(a))), INT, false);
    Map<String, External> externals = Map.of(method.key(),
        new External(method, 1, "function", "other", INT, false));
    return docWith(module,
        List.of(new Bind(topBinder(wrap, INT), wrapCl),
            new Bind(topBinder(bench, INT), benchCl)),
        Map.of(), Map.of(), externals);
  }

  /** Eligible wrapper shape: {@code w x = x +# 1} plus one saturated site. */
  private static Doc wrapperDoc(String module) {
    Ident w = gid(module, "w");
    Ident bench = gid(module, "bench");
    Ident x = lid("pog-w-x");
    Ident a = lid("pog-w-a");
    Expr body = new OpE(primop("+#"),
        List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null);
    Closure wCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(x, INT)), body, INT, false);
    Closure benchCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(a, INT)), new App(w, List.of(new VarArg(a))), INT, false);
    return docWith(module,
        List.of(new Bind(topBinder(w, INT), wCl),
            new Bind(topBinder(bench, INT), benchCl)),
        Map.of(), Map.of(), Map.of());
  }

  /** Eligible HOF shape: {@code hof f x = f x} applied at a known function. */
  private static Doc hofDoc(String module) {
    Ident hof = gid(module, "hof");
    Ident g = gid(module, "g");
    Ident main = gid(module, "main");
    Ident f = lid("pog-h-f");
    Ident x = lid("pog-h-x");
    Ident y = lid("pog-h-y");
    Ident z = lid("pog-h-z");
    Closure hofCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(f, LIFTED), localBinder(x, LIFTED)),
        new App(f, List.of(new VarArg(x))), LIFTED, false);
    Closure gCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(y, LIFTED)),
        new App(y, List.of()), LIFTED, false);
    Closure mainCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(z, LIFTED)),
        new App(hof, List.of(new VarArg(g), new VarArg(z))), LIFTED, false);
    // One single-binding group per top-level function: only those index
    // into the specializable top-level function table.
    List<Item> groups = List.of(
        new BindGroup(false, List.of(new Bind(topBinder(hof, LIFTED), hofCl))),
        new BindGroup(false, List.of(new Bind(topBinder(g, LIFTED), gCl))),
        new BindGroup(false, List.of(new Bind(topBinder(main, LIFTED), mainCl))));
    return new Doc(UNIT, module, List.of(), groups,
        Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** Eligible demand shape: {@code mkPair} scrutinized by {@code runFst}. */
  private static Doc demandDoc(String module) {
    FixtureCtors fx = fixtureCtors(module);
    Ident mkPair = gid(module, "mkPair");
    Ident runFst = gid(module, "runFst");
    Ident px = lid("pog-d-px");
    Ident py = lid("pog-d-py");
    Ident fx1 = lid("pog-d-fx1");
    Ident fx2 = lid("pog-d-fx2");
    Ident a = lid("pog-d-a");
    Ident b = lid("pog-d-b");
    Ident cb = lid("pog-d-cb");
    Bind mkBind = new Bind(topBinder(mkPair, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(px, LIFTED), localBinder(py, LIFTED)),
            new ConE(fx.pairId(), List.of(new VarArg(px), new VarArg(py)),
                List.of(LIFTED, LIFTED)),
            LIFTED, false));
    Bind fstBind = new Bind(topBinder(runFst, LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(fx1, LIFTED), localBinder(fx2, LIFTED)),
            new CaseE(new App(mkPair, List.of(new VarArg(fx1), new VarArg(fx2))),
                localBinder(cb, LIFTED),
                algAlt(),
                List.of(new Alt("data", fx.pairId(), null,
                    List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)),
                    new App(a, List.of())))),
            LIFTED, false));
    return docWith(module, List.of(mkBind, fstBind), fx.ctors(), fx.tycons(), Map.of());
  }

  private static void gate2Fires() {
    Map<String, String> prev = saveProps();
    try {
      // GRIN: the known-con scrutinee materializes to a direct ConE.
      System.setProperty(GRIN_PROP, "true");
      System.clearProperty(CLONE_PROP);
      Doc grinPre = grinDoc("PogGrin");
      JstgVerify.verify(grinPre);
      OptCtx grinCtx = new OptCtx(true, 4);
      Doc grinPost = JstgOpt.run(grinPre, GrinPointsToEvalDevirtPass.NAME, grinCtx);
      JstgVerify.verify(grinPost);
      long grinRewrote = grinCtx.statsFor(GrinPointsToEvalDevirtPass.NAME).counters()
          .getOrDefault("rewrote/" + GrinPointsToEvalDevirtPass.CASE_KNOWN_CON, 0L);
      check(grinRewrote == 1, "b3.grin-fires", "rewrote=" + grinRewrote);
      Expr grinBody = topBody(grinPost);
      check(grinBody instanceof CaseE ke && ke.scrut() instanceof ConE,
          "b3.grin-cone", "scrutinee not materialized");

      // Forwarder: the single hop collapses to the external method.
      Ident method = extId("imp", "ImpLib", "method");
      Doc fwdPre = forwarderDoc("PogFwd", method);
      JstgVerify.verify(fwdPre);
      OptCtx fwdCtx = new OptCtx(true, 4);
      Doc fwdPost = JstgOpt.run(fwdPre, ForwarderCallThroughPass.NAME, fwdCtx);
      JstgVerify.verify(fwdPost);
      long fwdRewrote = fwdCtx.statsFor(ForwarderCallThroughPass.NAME).counters()
          .getOrDefault("rewrote/" + ForwarderCallThroughPass.FORWARD_CALL, 0L);
      check(fwdRewrote == 1, "b3.forwarder-fires", "rewrote=" + fwdRewrote);
      check(countFunTargets(fwdPost, method.key()) == 2
          && countFunTargets(fwdPost, gid("PogFwd", "wrap").key()) == 0,
          "b3.forwarder-target", "site not retargeted");

      // Wrapper: the saturated call inlines to the primop cascade.
      Doc wrapPre = wrapperDoc("PogWrap");
      JstgVerify.verify(wrapPre);
      OptCtx wrapCtx = new OptCtx(true, 4);
      Doc wrapPost = JstgOpt.run(wrapPre, SmallWrapperInlinePass.NAME, wrapCtx);
      JstgVerify.verify(wrapPost);
      long wrapRewrote = wrapCtx.statsFor(SmallWrapperInlinePass.NAME).counters()
          .getOrDefault("rewrote/" + SmallWrapperInlinePass.WRAP_INLINE, 0L);
      check(wrapRewrote == 1, "b3.wrapper-fires", "rewrote=" + wrapRewrote);
      Expr wrapBody = bindBody(wrapPost, gid("PogWrap", "bench").key());
      check(wrapBody instanceof OpE, "b3.wrapper-op", "call not inlined");

      // HOF: the known-function call specializes to a clone.
      Doc hofPre = hofDoc("PogHof");
      JstgVerify.verify(hofPre);
      OptCtx hofCtx = new OptCtx(true, 4);
      Doc hofPost = JstgOpt.run(hofPre, KnownHofSpecializePass.NAME, hofCtx);
      JstgVerify.verify(hofPost);
      long hofRewrote = hofCtx.statsFor(KnownHofSpecializePass.NAME).counters()
          .getOrDefault("rewrote/apply-clone", 0L);
      check(hofRewrote >= 1, "b3.hof-clone", "rewrote=" + hofRewrote);
      check(countTopBinds(hofPost) == countTopBinds(hofPre) + 1,
          "b3.hof-clone-landed", "clone missing");

      // Demand: the scrutinized producer gains a strict-fields sibling.
      System.setProperty(CLONE_PROP, "true");
      Doc demPre = demandDoc("PogDem");
      JstgVerify.verify(demPre);
      OptCtx demCtx = new OptCtx(true, 4);
      Doc demPost = JstgOpt.run(demPre, DemandProducerCloningPass.NAME, demCtx);
      JstgVerify.verify(demPost);
      check(countClones(demPost, "$strictFields") == 1,
          "b3.demand-clone", "strict-fields sibling missing");
      long demRewrote = demCtx.statsFor(DemandProducerCloningPass.NAME).counters()
          .getOrDefault("rewrote/" + DemandProducerCloningPass.CALLSITE_RETARGETED, 0L);
      check(demRewrote >= 1, "b3.demand-retarget", "rewrites=" + demRewrote);
    } catch (Throwable e) {
      check(false, "b3.fires-positive", String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  // ------------------------------------------------------------ Gate 3
  // Negative: the trigger-free document is untouched by every owned pass.

  private static Doc triggerFreeDoc() {
    Ident a = lid("pog-n-a");
    return docWith("PogNeg",
        List.of(new Bind(topBinder(gid("PogNeg", "bench"), INT),
            new Closure("reentrant", "none", List.of(),
                List.of(localBinder(a, INT)), new App(a, List.of()), INT, false))),
        Map.of(), Map.of(), Map.of());
  }

  private static void gate3NoTriggerRefusals() {
    Map<String, String> prev = saveProps();
    try {
      System.setProperty(GRIN_PROP, "true");
      System.setProperty(CLONE_PROP, "true");
      Doc pre = triggerFreeDoc();
      JstgVerify.verify(pre);
      String before;
      try {
        before = Writer.write(pre);
      } catch (Throwable e) {
        check(false, "b3.neg-writer-baseline", String.valueOf(e));
        return;
      }
      List<String> passes = List.of(
          GrinPointsToEvalDevirtPass.NAME,
          ForwarderCallThroughPass.NAME,
          KnownHofSpecializePass.NAME,
          SmallWrapperInlinePass.NAME,
          DemandProducerCloningPass.NAME);
      for (int i = 0, n = passes.size(); i < n; i++) {
        String pass = passes.get(i);
        OptCtx ctx = new OptCtx(true, 4);
        Doc post;
        try {
          post = JstgOpt.run(pre, pass, ctx);
        } catch (Throwable e) {
          check(false, "b3.neg-" + pass + "-runs", String.valueOf(e));
          continue;
        }
        try {
          JstgVerify.verify(post);
        } catch (Throwable e) {
          check(false, "b3.neg-" + pass + "-verifies", String.valueOf(e));
          continue;
        }
        check(ctx.statsFor(pass).rewrittenSites() == 0,
            "b3.neg-" + pass + "-zero",
            "rewrote=" + ctx.statsFor(pass).rewrittenSites());
        try {
          check(Writer.write(post).equals(before), "b3.neg-" + pass + "-unchanged");
        } catch (Throwable e) {
          check(false, "b3.neg-" + pass + "-unchanged", String.valueOf(e));
        }
        check(post == pre, "b3.neg-" + pass + "-identical");
      }
    } finally {
      restoreProps(prev);
    }
  }

  // ------------------------------------------------------------ Gate 4
  // Positive: the real-corpus default pipeline verifies clean and is
  // deterministic.

  private static void gate4CorpusPipeline() {
    Map<String, String> prev = saveProps();
    try {
      System.clearProperty(GRIN_PROP);
      System.clearProperty(CLONE_PROP);
      Doc main = Reader.read(Files.readAllBytes(REAL_BA_MAIN));
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(main, "default", ctx);
      try {
        JstgVerify.verify(post);
        ok("b3.corpus-verifies");
      } catch (Throwable e) {
        check(false, "b3.corpus-verifies", String.valueOf(e));
      }
      OptCtx ctx2 = new OptCtx(true, 4);
      Doc post2 = JstgOpt.run(main, "default", ctx2);
      try {
        check(Writer.write(post).equals(Writer.write(post2)), "b3.corpus-deterministic");
      } catch (Throwable e) {
        check(false, "b3.corpus-deterministic", String.valueOf(e));
      }
      System.out.println("info b3.corpus totalRewrites=" + ctx.totalRewrites());
    } catch (Throwable e) {
      check(false, "b3.corpus-pipeline", String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }

  // ------------------------------------------------------------ Gate 5
  // Positive: the forwarder pre/post pair Loader-verifies and executes
  // to the same value.

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, String unit, String module) throws Exception {
    Map<String, Doc> units = new LinkedHashMap<>();
    Doc callee = calleeDoc();
    units.put("ImpLib", callee);
    units.put(module, doc);
    Admission admission = new Admission(units);
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (int i = 0, m = doc.bindings().size(); i < m; i++) {
      Item item = doc.bindings().get(i);
      if (item instanceof BindGroup g) {
        for (int j = 0, k = g.binds().size(); j < k; j++) {
          Bind b = g.binds().get(j);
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

  private static Doc calleeDoc() {
    Ident h = extId("imp", "ImpLib", "h");
    Ident x = lid("pog-c-x");
    Expr body = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(x)), INT, null);
    Bind hb = new Bind(topBinder(h, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)),
            body, INT, false));
    return new Doc("imp", "ImpLib", List.of(), List.of(new BindGroup(false, List.of(hb))),
        Map.of(), Map.of(), Map.of(),
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
  }

  private static long runEntry1(
      Compiled caller, Compiled callee, String module, String entry, long arg0)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(caller.cg().className + ".class", caller.bytes());
    files.put(caller.cg().className + ".link.json",
        caller.cg().manifest(caller.order()).getBytes(StandardCharsets.UTF_8));
    files.put(callee.cg().className + ".class", callee.bytes());
    files.put(callee.cg().className + ".link.json",
        callee.cg().manifest(callee.order()).getBytes(StandardCharsets.UTF_8));
    Info info = new Linker(files).link(module, entry, 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(200_000, 1 << 20, false);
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
    return f.w[0];
  }

  private static void gate5ExecParity() {
    Map<String, String> prev = saveProps();
    try {
      System.clearProperty(GRIN_PROP);
      System.clearProperty(CLONE_PROP);
      Ident h = extId("imp", "ImpLib", "h");
      Ident wrap = gid("PogExec", "wrap");
      Ident bench = gid("PogExec", "bench");
      Ident x = lid("pog-e-x");
      Ident a = lid("pog-e-a");
      Ident v = lid("pog-e-v");
      Ident w2 = lid("pog-e-w2");
      Closure wrapCl = new Closure("reentrant", "dont-care", List.of(),
          List.of(localBinder(x, INT)), new App(h, List.of(new VarArg(x))), INT, false);
      Expr inner = new App(wrap, List.of(new VarArg(a)));
      Expr nested = new LetE(false, false,
          List.of(new Bind(localBinder(w2, INT), new Closure("updatable", "none",
              List.of(a), List.of(), inner, INT, false))),
          new App(wrap, List.of(new VarArg(w2))));
      Expr benchBody = new CaseE(new App(wrap, List.of(new VarArg(a))),
          localBinder(v, INT), primAlt(),
          List.of(new Alt("default", null, null, List.of(), nested)));
      Closure benchCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(a, INT)), benchBody, INT, false);
      Doc pre = docWith("PogExec",
          List.of(new Bind(topBinder(wrap, INT), wrapCl),
              new Bind(topBinder(bench, INT), benchCl)),
          Map.of(), Map.of(),
          Map.of(h.key(), new External(h, 1, "function", "other", INT, false)));
      JstgVerify.verify(pre);
      OptCtx ctx = new OptCtx(true, 4);
      Doc post = JstgOpt.run(pre, ForwarderCallThroughPass.NAME, ctx);
      JstgVerify.verify(post);
      Compiled preC = compileDoc(pre, "main", "PogExec");
      Compiled postC = compileDoc(post, "main", "PogExec");
      Compiled calC = compileDoc(calleeDoc(), "imp", "ImpLib");
      try {
        Loader.check(preC.cg().className, preC.cg().className, preC.bytes());
        ok("b3.exec-pre-loader");
      } catch (Throwable th) {
        check(false, "b3.exec-pre-loader", String.valueOf(th));
      }
      try {
        Loader.check(postC.cg().className, postC.cg().className, postC.bytes());
        ok("b3.exec-post-loader");
      } catch (Throwable th) {
        check(false, "b3.exec-post-loader", String.valueOf(th));
      }
      long preRes = runEntry1(preC, calC, "PogExec", "bench", 21L);
      long postRes = runEntry1(postC, calC, "PogExec", "bench", 21L);
      check(preRes == 84L, "b3.exec-pre", "got " + preRes);
      check(postRes == 84L, "b3.exec-post", "got " + postRes);
      check(preRes == postRes, "b3.exec-agree");
    } catch (Throwable e) {
      check(false, "b3.exec-parity", String.valueOf(e));
    } finally {
      restoreProps(prev);
    }
  }
}
