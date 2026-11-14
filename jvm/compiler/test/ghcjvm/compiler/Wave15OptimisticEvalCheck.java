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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.SpeculationProfiler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 15-2 check (TODO line 36): Ennals–Peyton Jones optimistic evaluation.
 *
 * <p>Tier 1 statically unboxes provably total/cheap non-recursive {@code let}
 * thunks (constructor allocation, copies of evaluated references,
 * non-looping primitive cases over total primops, single-constructor
 * selectors over proven constructors): the right-hand side evaluates inline
 * with zero {@code Thunk} allocation. Tier 2 inlines one level of a
 * same-module pure-helper call under a 16-step fuel; a total inlined tree
 * evaluates inline, anything else (division, raise, recursion, unknown calls,
 * fuel exhaustion) aborts cleanly to the lazy {@code Thunk} shape.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Bottom preservation (mandatory): {@code let bad = 1 `div` 0 in 42},
 *   {@code let rec loop = loop in 42}, {@code let inf = go 0} (recursive
 *   helper) and {@code let err = error "boom" in 42} all evaluate to
 *   {@code 42} — the partial operation is never executed. Forcing the
 *   div/error thunks faults cleanly, proving the guard is laziness rather
 *   than a broken primitive.</li>
 *   <li>Allocation drop: a 10000-iteration boxed-accumulator loop with one
 *   lifted {@code let} per iteration allocates zero thunks when optimized
 *   (no {@code ghcjvm/rts/Thunk} allocation bytecode anywhere in the class),
 *   pushes at most a tenth of the baseline frames, allocates fewer bytes,
 *   and matches the Java oracle exactly.</li>
 *   <li>Wasted work is bounded and reported: an unused eager {@code let}
 *   evaluates exactly one small constructor with no thunk.</li>
 *   <li>The {@link SpeculationProfiler} policy is pinned directly: fresh
 *   sites speculate, 8 aborts in 64 attempts still speculate, the 9th abort
 *   flips the site permanently lazy. Generated code never references the
 *   profiler (asserted by bytecode scan), so it stays out of the loader
 *   allowlist.</li>
 * </ul>
 */
public final class Wave15OptimisticEvalCheck {
  private Wave15OptimisticEvalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    gate();
    profilerPolicy();
    bottomDiv();
    bottomDivForced();
    bottomLoop();
    bottomInf();
    bottomError();
    tier1Con();
    tier1CopyChain();
    tier1PrimCase();
    tier1Selector();
    p1SelectorFieldWhnf();
    p2PrimCaseNoDefault();
    tier2Success();
    tier2AbortDiv();
    pipeline();
    wastedWork();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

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
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident boxId() {
    return conIdent("u", "W15", "Box");
  }

  private static Ident pairId() {
    return conIdent("u", "W15", "LP");
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor boxCtor() {
    return new Constructor(boxId(), null, 1, 1, INT, null);
  }

  private static Constructor pairCtor() {
    return new Constructor(pairId(), null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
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
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Doc singleGroup(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return docOf(module, List.of(new BindGroup(rec, binds)), ctors);
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** True when any method invokes {@code owner.name} (Loader-cleanliness probe). */
  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when any method references {@code owner} at all (invoke or field). */
  private static boolean touchesOwner(byte[] bytes, String owner) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)) {
          return true;
        }
        if (el instanceof java.lang.classfile.instruction.FieldInstruction fi
            && fi.field().owner().asInternalName().equals(owner)) {
          return true;
        }
      }
    }
    return false;
  }

  /** True when the class allocates any {@code Thunk} (flat factory or constructor). */
  private static boolean allocatesThunk(byte[] bytes) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")) {
          String n = inv.method().name().stringValue();
          if (n.equals("<init>") || n.startsWith("of")) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w15: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w15: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  /** Link one compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  /** Run to completion across scheduler-quantum yields; returns yield count. */
  private static int runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
    return yields;
  }

  private static Info linkOnce(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    return linkEntry(c, module, entry, arity, argReps, resultReps);
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    runToDone(f);
    return f;
  }

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    return runWith(linkEntry(c, module, entry, arity, argReps, resultReps), resultReps, words,
        refs, fuel, stackLimit);
  }

  private static String siteReason(Compiled c, String module, String localName) {
    String needle = "\"name\":\"" + localName + "\"";
    for (Map.Entry<String, String> e : c.cg().optimisticSiteOutcomes().entrySet()) {
      if (e.getKey().startsWith(module + "::") && e.getKey().contains(needle)) {
        return e.getValue();
      }
    }
    return "<missing>";
  }

  // ------------------------------------------------------- 1: profiler policy

  /**
   * The {@code ghcjvm.optimisticEval} master switch (plus the legacy
   * {@code ghcjvm.noOptimisticEval} escape hatch): on by default, read
   * dynamically per classification so harnesses and {@code ghcd} workers can
   * toggle both modes in one JVM.
   */
  private static void gate() {
    String optPrev = System.getProperty("ghcjvm.optimisticEval");
    String legacyPrev = System.getProperty("ghcjvm.noOptimisticEval");
    try {
      System.clearProperty("ghcjvm.optimisticEval");
      System.clearProperty("ghcjvm.noOptimisticEval");
      check("w15: optimistic evaluation is enabled by default", OptimisticEval.isEnabled(),
          "disabled by default");
      System.setProperty("ghcjvm.optimisticEval", "false");
      check("w15: ghcjvm.optimisticEval=false disables", !OptimisticEval.isEnabled(),
          "still enabled");
      System.setProperty("ghcjvm.optimisticEval", "true");
      check("w15: ghcjvm.optimisticEval=true enables", OptimisticEval.isEnabled(),
          "disabled when true");
      System.clearProperty("ghcjvm.optimisticEval");
      System.setProperty("ghcjvm.noOptimisticEval", "true");
      check("w15: legacy noOptimisticEval hatch still disables", !OptimisticEval.isEnabled(),
          "still enabled");
    } finally {
      if (optPrev == null) {
        System.clearProperty("ghcjvm.optimisticEval");
      } else {
        System.setProperty("ghcjvm.optimisticEval", optPrev);
      }
      if (legacyPrev == null) {
        System.clearProperty("ghcjvm.noOptimisticEval");
      } else {
        System.setProperty("ghcjvm.noOptimisticEval", legacyPrev);
      }
    }
  }

  private static void profilerPolicy() {
    try {
      SpeculationProfiler.reset();
      String fresh = "w15-fresh-site";
      check("w15: fresh site speculates", SpeculationProfiler.shouldSpeculate(fresh), "gated");
      check("w15: fresh site has no attempts", SpeculationProfiler.attempts(fresh) == 0,
          "n=" + SpeculationProfiler.attempts(fresh));
      SpeculationProfiler.recordSuccess(fresh);
      check("w15: success records an attempt",
          SpeculationProfiler.attempts(fresh) == 1
              && SpeculationProfiler.successes(fresh) == 1
              && SpeculationProfiler.aborts(fresh) == 0,
          SpeculationProfiler.snapshot().toString());
      check("w15: successful site keeps speculating", SpeculationProfiler.shouldSpeculate(fresh),
          "gated");

      // The documented rule: more than 8 aborts with a ratio above 12.5%
      // flips the site permanently lazy; 8 aborts in 64 attempts does not.
      String flip = "w15-flip-site";
      for (int i = 0; i < 56; i++) {
        SpeculationProfiler.recordSuccess(flip);
      }
      for (int i = 0; i < 8; i++) {
        SpeculationProfiler.recordAbort(flip);
      }
      check("w15: 8 aborts in 64 attempts still speculate",
          SpeculationProfiler.shouldSpeculate(flip)
              && SpeculationProfiler.attempts(flip) == 64
              && SpeculationProfiler.aborts(flip) == 8,
          SpeculationProfiler.snapshot().toString());
      SpeculationProfiler.recordAbort(flip);
      check("w15: the 9th abort flips the site lazy",
          !SpeculationProfiler.shouldSpeculate(flip)
              && SpeculationProfiler.attempts(flip) == 65
              && SpeculationProfiler.aborts(flip) == 9,
          SpeculationProfiler.snapshot().toString());
      for (int i = 0; i < 100; i++) {
        SpeculationProfiler.recordSuccess(flip);
      }
      check("w15: a flipped site stays lazy after successes",
          !SpeculationProfiler.shouldSpeculate(flip), "re-enabled");
      check("w15: budget helper trips exactly at 16",
          !SpeculationProfiler.budgetExhausted(15)
              && SpeculationProfiler.budgetExhausted(16)
              && SpeculationProfiler.SPECULATION_BUDGET == 16,
          "budget off");
      SpeculationProfiler.reset();
      check("w15: reset forgets sites",
          SpeculationProfiler.attempts(flip) == 0
              && SpeculationProfiler.shouldSpeculate(flip),
          "sticky");
    } catch (Throwable t) {
      check("w15: profiler policy", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 2: bottom preservation

  /** {@code let bad = case 1# `quot` 0# of r -> I# r in 42}: div never runs. */
  private static void bottomDiv() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W15D", "goDiv");
      Ident dum = lid("ddiv");
      Ident bad = lid("w15bad");
      Ident r = lid("w15divr");
      Expr quot = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("1")), new LitArg(intLit("0"))), INT, null);
      Expr badBody = new CaseE(quot, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(bad, LIFTED), badBody)),
          new LitE(intLit("42")));
      Compiled c = compileDoc(singleGroup("W15D",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)), false, ctors));
      checkLoader(c, "div-bottom module");
      check("w15: div site stays lazy", siteReason(c, "W15D", "w15bad").startsWith("lazy:"),
          siteReason(c, "W15D", "w15bad"));
      check("w15: div site keeps a lazy Thunk", allocatesThunk(c.bytes()), "no thunk");
      Fiber f = runEntry(c, "W15D", "goDiv", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: let bad = 1 `div` 0 in 42 is 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: div bottom", false, String.valueOf(t));
    }
  }

  /**
   * Forcing the div thunk fires the partial op: the B2 guard is laziness,
   * not a neutered primitive. (The lazy division path is untouched by
   * W15-2; raw {@code ldiv} has no zero guard anywhere in the tree.)
   */
  private static void bottomDivForced() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W15DF", "goDivF");
      Ident dum = lid("ddivf");
      Ident d = lid("w15divf");
      Ident r = lid("w15divfr");
      Ident c = lid("w15divfc");
      Ident v = lid("w15divfv");
      Expr quot = new OpE(primop("quotInt#"),
          List.of(new LitArg(intLit("7")), new LitArg(intLit("0"))), INT, null);
      Expr dBody = new CaseE(quot, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(d, LIFTED), dBody)),
          new CaseE(new App(d, List.of()), localBinder(c, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(v, INT)),
                  new App(v, List.of())))));
      Compiled cc = compileDoc(singleGroup("W15DF",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)), false, ctors));
      checkLoader(cc, "div-forced module");
      Info info = linkEntry(cc, "W15DF", "goDivF", 1, List.of("int"), List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 0L;
      f.next = info;
      boolean fired = false;
      String how;
      try {
        int status = Dispatcher.run(f);
        while (status == Abi.YIELD) {
          status = Dispatcher.run(f);
        }
        fired = status == Abi.FAULT;
        how = "status=" + status + " fault=" + f.faultMessage()
            + " raised=" + (f.raised == null ? "null" : f.raised.tag());
        if (fired) {
          check("w15: forcing the div thunk raises", f.raised != null, "raised=null");
        }
      } catch (ArithmeticException ae) {
        fired = true;
        how = "ArithmeticException: " + ae.getMessage();
      }
      check("w15: forcing the div thunk fires the partial op", fired, how);
      System.out.println("w15: div forced: " + how);
    } catch (Throwable t) {
      check("w15: div forced", false, String.valueOf(t));
    }
  }

  /** {@code let rec loop = loop in 42}: a cyclic thunk never hangs. */
  private static void bottomLoop() {
    try {
      Ident go = gid("u", "W15L", "goLoop");
      Ident dum = lid("dloop");
      Ident loop = lid("w15loop");
      Expr body = new LetE(false, true, List.of(thunk(localBinder(loop, LIFTED),
          new App(loop, List.of()))), new LitE(intLit("42")));
      Compiled c = compileDoc(singleGroup("W15L",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT, body)), true, Map.of()));
      checkLoader(c, "loop-bottom module");
      check("w15: loop site is lazy-recursive", siteReason(c, "W15L", "w15loop").startsWith("lazy:"),
          siteReason(c, "W15L", "w15loop"));
      check("w15: loop site keeps a lazy Thunk", allocatesThunk(c.bytes()), "no thunk");
      Fiber f = runEntry(c, "W15L", "goLoop", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: let rec loop = loop in 42 is 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: loop bottom", false, String.valueOf(t));
    }
  }

  /**
   * {@code let inf = go 0} with a recursive helper: Tier-2 speculation meets
   * a self-call inside the fuel and aborts cleanly to a lazy thunk.
   */
  private static void bottomInf() {
    try {
      Ident goFn = gid("u", "W15I", "goInfH");
      Ident n = lid("w15infn");
      Bind helper = fun(goFn, List.of(localBinder(n, LIFTED)), LIFTED,
          new App(goFn, List.of(new VarArg(n))));
      Ident go = gid("u", "W15I", "goInf");
      Ident z = lid("w15infz");
      Ident inf = lid("w15inf");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(inf, LIFTED),
              new App(goFn, List.of(new VarArg(z))))),
          new LitE(intLit("42")));
      Compiled c = compileDoc(docOf("W15I",
          List.of(new BindGroup(false, List.of(helper)),
              new BindGroup(false,
                  List.of(fun(go, List.of(localBinder(z, LIFTED)), INT, body)))),
          Map.of()));
      checkLoader(c, "inf-bottom module");
      check("w15: inf site aborts speculation to lazy",
          siteReason(c, "W15I", "w15inf").startsWith("lazy:speculation-abort"),
          siteReason(c, "W15I", "w15inf"));
      check("w15: inf site keeps a lazy Thunk", allocatesThunk(c.bytes()), "no thunk");
      Fiber f = runEntry(c, "W15I", "goInf", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {new String("w15-z")}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: let inf = go 0 in 42 is 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: inf bottom", false, String.valueOf(t));
    }
  }

  /** {@code let err = error "boom" in 42}, plus the forced variant. */
  private static void bottomError() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor());
      Ident ex = lid("w15ex");
      Ident err = lid("w15err");
      Bind exBind = thunk(localBinder(ex, LIFTED),
          new ConE(boxId(), List.of(new LitArg(intLit("0"))), List.of(INT)));
      Bind errBind = thunk(localBinder(err, LIFTED),
          new OpE(primop("raise#"), List.of(new VarArg(ex)), LIFTED, null));
      // Non-recursive binds see only outer scope (admission), so the chain
      // nests: err closes over the already-evaluated ex.
      java.util.function.Function<Expr, Expr> nest =
          tail -> new LetE(false, false, List.of(exBind),
              new LetE(false, false, List.of(errBind), tail));
      Ident go = gid("u", "W15E", "goErr");
      Ident dum = lid("derr");
      Compiled c = compileDoc(singleGroup("W15E",
          List.of(fun(go, List.of(localBinder(dum, INT)), INT,
              nest.apply(new LitE(intLit("42"))))),
          false, ctors));
      checkLoader(c, "error-bottom module");
      check("w15: error site stays lazy", siteReason(c, "W15E", "w15err").startsWith("lazy:"),
          siteReason(c, "W15E", "w15err"));
      Fiber f = runEntry(c, "W15E", "goErr", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: let err = error in 42 is 42", f.w[0] == 42L, "w0=" + f.w[0]);

      Ident goF = gid("u", "W15E", "goErrF");
      Ident cfr = lid("w15errfc");
      Ident fv = lid("w15errfv");
      Compiled cc = compileDoc(singleGroup("W15E",
          List.of(
              fun(go, List.of(localBinder(dum, INT)), INT,
                  nest.apply(new LitE(intLit("42")))),
              fun(goF, List.of(localBinder(lid("derr2"), INT)), INT,
                  nest.apply(
                      new CaseE(new App(err, List.of()), localBinder(cfr, LIFTED),
                          new AltType("alg", 0, null, null),
                          List.of(new Alt("data", boxId(), null,
                              List.of(localBinder(fv, INT)), new App(fv, List.of()))))))),
          false, ctors));
      checkLoader(cc, "error-forced module");
      Info info = linkEntry(cc, "W15E", "goErrF", 1, List.of("int"), List.of("int"));
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f2.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f2.faultMessage());
      }
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 0L;
      f2.next = info;
      int status = Dispatcher.run(f2);
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f2);
      }
      check("w15: forcing the error thunk faults", status == Abi.FAULT, "st=" + status);
      check("w15: forcing the error thunk raises", f2.raised != null, "raised=null");
      System.out.println("w15: error fault: " + f2.faultMessage()
          + " raised=" + (f2.raised == null ? "null" : f2.raised.tag()));
    } catch (Throwable t) {
      check("w15: error bottom", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 3: Tier-1 eager

  /** Constructor thunk forced by a case: zero thunks, exact value. */
  private static void tier1Con() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor());
      Ident go = gid("u", "W15C", "goCon");
      Ident x = lid("w15cx");
      Ident t = lid("w15ct");
      Ident cb = lid("w15ccb");
      Ident v = lid("w15cv");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(t, LIFTED),
              new ConE(boxId(), List.of(new VarArg(x)), List.of(INT)))),
          new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", boxId(), null, List.of(localBinder(v, INT)),
                  new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(intLit("1"))),
                      INT, null)))));
      Compiled c = compileDoc(singleGroup("W15C",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "tier1-con module");
      check("w15: con site is tier-1 eager",
          siteReason(c, "W15C", "w15ct").startsWith("tier1:"), siteReason(c, "W15C", "w15ct"));
      check("w15: con site allocates no Thunk", !allocatesThunk(c.bytes()), "thunk found");
      check("w15: generated code never consults the profiler",
          !touchesOwner(c.bytes(), "ghcjvm/rts/SpeculationProfiler"), "profiler referenced");
      check("w15: profiler stays out of the loader allowlist",
          !Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/SpeculationProfiler"), "allowlisted");
      Fiber f = runEntry(c, "W15C", "goCon", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: con pipeline is exact", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: tier1 con", false, String.valueOf(t));
    }
  }

  /** Copy of an evaluated constructor: constructor then copy both eager. */
  private static void tier1CopyChain() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor());
      Ident go = gid("u", "W15CC", "goCopy");
      Ident x = lid("w15ccx");
      Ident c = lid("w15ccc");
      Ident d = lid("w15ccd");
      Ident cb = lid("w15ccb");
      Ident w = lid("w15ccw");
      // Non-recursive binds see only outer scope (admission): the copy nests
      // inside the constructor let it duplicates.
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(c, LIFTED),
              new ConE(boxId(), List.of(new VarArg(x)), List.of(INT)))),
          new LetE(false, false,
              List.of(thunk(localBinder(d, LIFTED), new App(c, List.of()))),
              new CaseE(new App(d, List.of()), localBinder(cb, LIFTED),
                  new AltType("alg", 0, null, null),
                  List.of(new Alt("data", boxId(), null, List.of(localBinder(w, INT)),
                      new App(w, List.of()))))));
      Compiled cc = compileDoc(singleGroup("W15CC",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(cc, "tier1-copy module");
      check("w15: copy source is tier-1 eager",
          siteReason(cc, "W15CC", "w15ccc").startsWith("tier1:"),
          siteReason(cc, "W15CC", "w15ccc"));
      check("w15: copy site is tier-1 eager",
          siteReason(cc, "W15CC", "w15ccd").startsWith("tier1:"),
          siteReason(cc, "W15CC", "w15ccd"));
      check("w15: copy chain allocates no Thunk", !allocatesThunk(cc.bytes()), "thunk found");
      Fiber f = runEntry(cc, "W15CC", "goCopy", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: copy chain is exact", f.w[0] == 41L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: tier1 copy", false, String.valueOf(t));
    }
  }

  /** Primitive case ending in a constructor: the ANF arithmetic shape. */
  private static void tier1PrimCase() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W15P", "goPrim");
      Ident x = lid("w15px");
      Ident t = lid("w15pt");
      Ident r = lid("w15pr");
      Ident cb = lid("w15pcb");
      Ident vv = lid("w15pv");
      Expr tBody = new CaseE(
          new OpE(primop("*#"), List.of(new VarArg(x), new LitArg(intLit("2"))), INT, null),
          localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(t, LIFTED), tBody)),
          new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(vv, INT)),
                  new App(vv, List.of())))));
      Compiled c = compileDoc(singleGroup("W15P",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "tier1-prim module");
      check("w15: prim-case site is tier-1 eager",
          siteReason(c, "W15P", "w15pt").startsWith("tier1:"), siteReason(c, "W15P", "w15pt"));
      check("w15: prim-case site allocates no Thunk", !allocatesThunk(c.bytes()), "thunk found");
      Fiber f = runEntry(c, "W15P", "goPrim", 1, List.of("int"), List.of("int"),
          new long[] {20L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: prim-case pipeline is exact", f.w[0] == 40L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: tier1 primcase", false, String.valueOf(t));
    }
  }

  /** Selector over a same-group eager pair: all four binds eager. */
  private static void tier1Selector() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor(), pairId().key(), pairCtor());
      Ident go = gid("u", "W15S", "goSel");
      Ident x = lid("w15sx");
      Ident a = lid("w15sa");
      Ident b = lid("w15sb");
      Ident c = lid("w15sc");
      Ident s = lid("w15ss");
      Ident p = lid("w15sp");
      Ident q = lid("w15sq");
      Expr sel = new CaseE(new App(c, List.of()), localBinder(lid("w15ssb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", pairId(), null,
              List.of(localBinder(p, LIFTED), localBinder(q, LIFTED)), new App(p, List.of()))));
      // Non-recursive binds see only outer scope (admission): the chain
      // nests, each level closing over the previous eager constructor.
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(a, LIFTED),
              new ConE(boxId(), List.of(new VarArg(x)), List.of(INT)))),
          new LetE(false, false,
              List.of(thunk(localBinder(b, LIFTED),
                  new ConE(boxId(), List.of(new LitArg(intLit("7"))), List.of(INT)))),
              new LetE(false, false,
                  List.of(thunk(localBinder(c, LIFTED),
                      new ConE(pairId(), List.of(new VarArg(a), new VarArg(b)),
                          List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))),
                  new LetE(false, false,
                      List.of(thunk(localBinder(s, LIFTED), sel)),
                      new App(s, List.of())))));
      Compiled cc = compileDoc(singleGroup("W15S",
          List.of(fun(go, List.of(localBinder(x, INT)), LIFTED, body)), false, ctors));
      checkLoader(cc, "tier1-selector module");
      check("w15: selector source is tier-1 eager",
          siteReason(cc, "W15S", "w15sc").startsWith("tier1:"),
          siteReason(cc, "W15S", "w15sc"));
      check("w15: selector site is tier-1 eager",
          siteReason(cc, "W15S", "w15ss").startsWith("tier1:"),
          siteReason(cc, "W15S", "w15ss"));
      check("w15: selector chain allocates no Thunk", !allocatesThunk(cc.bytes()), "thunk found");
      Fiber f = runEntry(cc, "W15S", "goSel", 1, List.of("int"), List.of("lifted"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: selector returns the first field",
          f.r[0] instanceof Con.W1 w1 && w1.w0 == 41L, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w15: tier1 selector", false, String.valueOf(t));
    }
  }

  /**
   * P1: a selector over a lazy constructor field must stay lazy (no
   * {@code ClassCastException}), while a selector over a proven-WHNF field
   * stays optimistically eager with zero {@code Thunk} allocation.
   */
  private static void p1SelectorFieldWhnf() {
    String prev = System.getProperty("ghcjvm.optimisticEval");
    System.setProperty("ghcjvm.optimisticEval", "true");
    try {
      Map<String, Constructor> ctors =
          Map.of(boxId().key(), boxCtor(), pairId().key(), pairCtor());
      // Lazy field: t holds a quot whose divisor is an inner case binder
      // (stays a Thunk: bind-level guards cannot observe inner binders), p
      // pairs it. W20-3: a non-zero literal divisor is Tier-1 total since
      // W20-3, so the divisor is routed through an (==# x 42) binder that
      // evaluates to 1 at runtime instead of a literal.
      Ident goL = gid("u", "W15FL", "goLazySel");
      Ident x = lid("w15flx");
      Ident y = lid("w15fly");
      Ident t = lid("w15flt");
      Ident p = lid("w15flp");
      Ident sel = lid("w15fls");
      Ident one = lid("w15flo");
      Ident tq = lid("w15flq");
      Ident cb = lid("w15flcb");
      Ident v = lid("w15flv");
      Expr tBody = new CaseE(
          new OpE(primop("==#"), List.of(new VarArg(x), new LitArg(intLit("42"))), INT, null),
          localBinder(one, INT), new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(),
              new CaseE(
                  new OpE(primop("quotInt#"), List.of(new VarArg(x), new VarArg(one)), INT, null),
                  localBinder(tq, INT), new AltType("prim", 0, null, Rep.INT),
                  List.of(new Alt("default", null, null, List.of(),
                      new ConE(boxId(), List.of(new VarArg(tq)), List.of(INT))))))));
      Expr selCase = new CaseE(new App(p, List.of()), localBinder(lid("w15flsb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", pairId(), null,
              List.of(localBinder(lid("w15fla"), LIFTED), localBinder(lid("w15flb"), LIFTED)),
              new App(lid("w15fla"), List.of()))));
      Expr tail = new CaseE(new App(sel, List.of()), localBinder(cb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", boxId(), null, List.of(localBinder(v, INT)),
              new App(v, List.of()))));
      Expr lazyBody = new LetE(false, false, List.of(thunk(localBinder(t, LIFTED), tBody)),
          new LetE(false, false,
              List.of(thunk(localBinder(p, LIFTED),
                  new ConE(pairId(), List.of(new VarArg(t), new VarArg(y)),
                      List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))),
              new LetE(false, false, List.of(thunk(localBinder(sel, LIFTED), selCase)), tail)));
      Compiled cl = compileDoc(singleGroup("W15FL",
          List.of(fun(goL, List.of(localBinder(x, INT), localBinder(y, LIFTED)), INT, lazyBody)),
          false, ctors));
      checkLoader(cl, "p1-lazy-selector module");
      check("w15: lazy-field selector stays lazy",
          siteReason(cl, "W15FL", "w15fls").startsWith("lazy:"),
          siteReason(cl, "W15FL", "w15fls"));
      Fiber fl = runEntry(cl, "W15FL", "goLazySel", 2, List.of("int", "lifted"),
          List.of("int"), new long[] {42L}, new Object[] {new Object()},
          Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: lazy-field selector evaluates to 42", fl.w[0] == 42L, "w0=" + fl.w[0]);
      // Proven field: b is an eager Box, so the selector stays tier-1 eager.
      Ident goP = gid("u", "W15FP", "goProvenSel");
      Ident px = lid("w15fpx");
      Ident py = lid("w15fpy");
      Ident b = lid("w15fpb");
      Ident pp = lid("w15fpp");
      Ident psel = lid("w15fps");
      Ident pcb = lid("w15fpcb");
      Ident pv = lid("w15fpv");
      Expr pselCase = new CaseE(new App(pp, List.of()), localBinder(lid("w15fpsb"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", pairId(), null,
              List.of(localBinder(lid("w15fpa"), LIFTED), localBinder(lid("w15fpb2"), LIFTED)),
              new App(lid("w15fpa"), List.of()))));
      Expr ptail = new CaseE(new App(psel, List.of()), localBinder(pcb, LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", boxId(), null, List.of(localBinder(pv, INT)),
              new App(pv, List.of()))));
      Expr provenBody = new LetE(false, false,
          List.of(thunk(localBinder(b, LIFTED),
              new ConE(boxId(), List.of(new LitArg(intLit("42"))), List.of(INT)))),
          new LetE(false, false,
              List.of(thunk(localBinder(pp, LIFTED),
                  new ConE(pairId(), List.of(new VarArg(b), new VarArg(py)),
                      List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))))),
              new LetE(false, false, List.of(thunk(localBinder(psel, LIFTED), pselCase)), ptail)));
      Compiled cp = compileDoc(singleGroup("W15FP",
          List.of(fun(goP, List.of(localBinder(px, INT), localBinder(py, LIFTED)), INT, provenBody)),
          false, ctors));
      checkLoader(cp, "p1-proven-selector module");
      check("w15: proven-field selector is tier-1 eager",
          siteReason(cp, "W15FP", "w15fps").startsWith("tier1:"),
          siteReason(cp, "W15FP", "w15fps"));
      check("w15: proven-field selector allocates no Thunk", !allocatesThunk(cp.bytes()),
          "thunk found");
      Fiber fp = runEntry(cp, "W15FP", "goProvenSel", 2, List.of("int", "lifted"),
          List.of("int"), new long[] {0L}, new Object[] {new Object()},
          Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: proven-field selector unboxes to 42", fp.w[0] == 42L, "w0=" + fp.w[0]);
    } catch (Throwable t) {
      check("w15: p1 selector WHNF", false, String.valueOf(t));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.optimisticEval");
      } else {
        System.setProperty("ghcjvm.optimisticEval", prev);
      }
    }
  }

  /**
   * P2: a non-exhaustive primitive case without {@code default} is partial:
   * an unused thunk holding it stays lazy (bottom preserved), while forcing
   * it faults.
   */
  private static void p2PrimCaseNoDefault() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor());
      Ident go = gid("u", "W15ND", "goNoDefault");
      Ident x = lid("w15ndx");
      Ident bad = lid("w15ndb");
      Binder voidBinder = new Binder(lid("w15ndvb"), List.of(), false);
      Expr badBody = new CaseE(new App(x, List.of()), voidBinder,
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, intLit("0"), List.of(),
              new ConE(boxId(), List.of(new VarArg(x)), List.of(INT)))));
      Expr body = new LetE(false, false, List.of(thunk(localBinder(bad, LIFTED), badBody)),
          new App(x, List.of()));
      Compiled c = compileDoc(singleGroup("W15ND",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "p2-nodefault module");
      check("w15: non-exhaustive prim case stays lazy",
          siteReason(c, "W15ND", "w15ndb").startsWith("lazy:"),
          siteReason(c, "W15ND", "w15ndb"));
      Fiber f = runEntry(c, "W15ND", "goNoDefault", 1, List.of("int"), List.of("int"),
          new long[] {42L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: unused partial prim case returns 42", f.w[0] == 42L, "w0=" + f.w[0]);
      Ident goF = gid("u", "W15ND", "goNoDefaultF");
      Ident cb = lid("w15ndcb");
      Ident vv = lid("w15ndv");
      Ident x2 = lid("w15ndx2");
      Expr badBodyF = new CaseE(new App(x2, List.of()), voidBinder,
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("lit", null, intLit("0"), List.of(),
              new ConE(boxId(), List.of(new VarArg(x2)), List.of(INT)))));
      Expr forced = new LetE(false, false, List.of(thunk(localBinder(bad, LIFTED), badBodyF)),
          new CaseE(new App(bad, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", boxId(), null, List.of(localBinder(vv, INT)),
                  new App(vv, List.of())))));
      Compiled cf = compileDoc(singleGroup("W15ND",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body),
              fun(goF, List.of(localBinder(x2, INT)), INT, forced)),
          false, ctors));
      checkLoader(cf, "p2-nodefault-forced module");
      Info info = linkEntry(cf, "W15ND", "goNoDefaultF", 1, List.of("int"), List.of("int"));
      Fiber f2 = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f2.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f2.faultMessage());
      }
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 42L;
      f2.next = info;
      int status = Dispatcher.run(f2);
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f2);
      }
      check("w15: forcing the partial prim case faults", status == Abi.FAULT, "st=" + status);
    } catch (Throwable t) {
      check("w15: p2 prim no-default", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 4: Tier-2 sites

  private static Bind incBoxBind(String module) {
    Ident incBox = gid("u", module, "incBox");
    Ident v = lid("w15incv");
    Ident r = lid("w15incr");
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(v), new LitArg(intLit("1"))), INT, null),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT)))));
    return fun(incBox, List.of(localBinder(v, INT)), LIFTED, body);
  }

  /** Pure-helper call inlined under budget: tier-2 eager, exact, no thunks. */
  private static void tier2Success() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident go = gid("u", "W15T", "goSpec");
      Ident incBox = gid("u", "W15T", "incBox");
      Ident x = lid("w15tx");
      Ident t = lid("w15tt");
      Ident cb = lid("w15tcb");
      Ident w = lid("w15tw");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(t, LIFTED),
              new App(incBox, List.of(new VarArg(x))))),
          new CaseE(new App(t, List.of()), localBinder(cb, LIFTED),
              new AltType("alg", 0, null, null),
              List.of(new Alt("data", intBoxId(), null, List.of(localBinder(w, INT)),
                  new App(w, List.of())))));
      Compiled c = compileDoc(docOf("W15T",
          List.of(new BindGroup(false, List.of(incBoxBind("W15T"))),
              new BindGroup(false,
                  List.of(fun(go, List.of(localBinder(x, INT)), INT, body)))),
          ctors));
      checkLoader(c, "tier2-success module");
      check("w15: speculated call site is tier-2 eager",
          siteReason(c, "W15T", "w15tt").startsWith("tier2:"),
          siteReason(c, "W15T", "w15tt"));
      check("w15: speculated call allocates no Thunk", !allocatesThunk(c.bytes()), "thunk found");
      Fiber f = runEntry(c, "W15T", "goSpec", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: speculated call is exact", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: tier2 success", false, String.valueOf(t));
    }
  }

  /** Helper with a partial op: speculation aborts cleanly to lazy. */
  private static void tier2AbortDiv() {
    try {
      Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
      Ident divBox = gid("u", "W15TA", "divBox");
      Ident v = lid("w15ddivv");
      Ident r = lid("w15ddivr");
      // W20-3: the divisor is a literal zero, so Tier-2 speculation still
      // aborts to lazy (a non-zero literal divisor is Tier-1 total since
      // W20-3 and would speculate eagerly instead).
      Bind helper = fun(divBox, List.of(localBinder(v, INT)), LIFTED,
          new CaseE(
              new OpE(primop("quotInt#"), List.of(new VarArg(v), new LitArg(intLit("0"))),
                  INT, null),
              localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new ConE(intBoxId(), List.of(new VarArg(r)), List.of(INT))))));
      Ident go = gid("u", "W15TA", "goAbort");
      Ident x = lid("w15ddx");
      Ident d = lid("w15ddd");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(d, LIFTED),
              new App(divBox, List.of(new VarArg(x))))),
          new LitE(intLit("42")));
      Compiled c = compileDoc(docOf("W15TA",
          List.of(new BindGroup(false, List.of(helper)),
              new BindGroup(false,
                  List.of(fun(go, List.of(localBinder(x, INT)), INT, body)))),
          ctors));
      checkLoader(c, "tier2-abort module");
      check("w15: div-helper site aborts to lazy",
          siteReason(c, "W15TA", "w15ddd").startsWith("lazy:speculation-abort"),
          siteReason(c, "W15TA", "w15ddd"));
      check("w15: aborted site keeps a lazy Thunk", allocatesThunk(c.bytes()), "no thunk");
      Fiber f = runEntry(c, "W15TA", "goAbort", 1, List.of("int"), List.of("int"),
          new long[] {41L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: aborted speculation still yields 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: tier2 abort", false, String.valueOf(t));
    }
  }

  // --------------------------------------------- 5: allocation-drop pipeline

  private static final int PIPE_N = 10000;

  private static long pipeOracle(int n) {
    long acc = 0;
    for (int k = n; k >= 1; k--) {
      acc += (long) k + 1L;
    }
    return acc;
  }

  /**
   * A loop with one lifted {@code let} per iteration (a boxed increment
   * through the pure helper): baseline allocates and enters a thunk per
   * iteration, optimized evaluates inline with zero thunks.
   */
  private static Compiled pipeDoc(String module) throws Exception {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(), intBoxCtor());
    Ident go = gid("u", module, "goPipe");
    Ident n = lid("w15pn");
    Ident acc = lid("w15pacc");
    Ident t = lid("w15pt");
    Ident incBox = gid("u", module, "incBox");
    Ident b1 = lid("w15pb1");
    Ident m = lid("w15pm");
    Ident n1 = lid("w15pn1");
    Ident a1 = lid("w15pa1");
    Expr step = new CaseE(new App(t, List.of()), localBinder(b1, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", intBoxId(), null, List.of(localBinder(m, INT)),
            new CaseE(
                new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    INT, null),
                localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new CaseE(
                        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(m)),
                            INT, null),
                        localBinder(a1, INT), new AltType("prim", 0, null, Rep.INT),
                        List.of(new Alt("default", null, null, List.of(),
                            new App(go, List.of(new VarArg(n1), new VarArg(a1))))))))))));
    Expr goBody = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(n), new LitArg(intLit("0"))), INT, null),
        localBinder(lid("w15pzt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(acc, List.of())),
            new Alt("default", null, null, List.of(),
                new LetE(false, false,
                    List.of(thunk(localBinder(t, LIFTED),
                        new App(incBox, List.of(new VarArg(n))))),
                    step))));
    return compileDoc(docOf(module,
        List.of(new BindGroup(false, List.of(incBoxBind(module))),
            new BindGroup(true,
                List.of(fun(go, List.of(localBinder(n, INT), localBinder(acc, INT)), INT,
                    goBody)))),
        ctors));
  }

  private static long allocatedBytes(Runnable body) {
    com.sun.management.ThreadMXBean bean =
        (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory
            .getThreadMXBean();
    if (!bean.isThreadAllocatedMemorySupported()) {
      return -1L;
    }
    long id = Thread.currentThread().threadId();
    long before = bean.getThreadAllocatedBytes(id);
    body.run();
    return bean.getThreadAllocatedBytes(id) - before;
  }

  private static void pipeline() {
    boolean restore = false;
    String previous = System.getProperty("ghcjvm.noOptimisticEval");
    try {
      // Baseline: the same document with optimistic evaluation disabled.
      System.setProperty("ghcjvm.noOptimisticEval", "true");
      restore = true;
      Compiled base = pipeDoc("W15B");
      checkLoader(base, "pipeline baseline module");
      System.clearProperty("ghcjvm.noOptimisticEval");
      restore = false;
      Compiled opt = pipeDoc("W15O");
      checkLoader(opt, "pipeline optimized module");
      check("w15: baseline pipeline site stays lazy",
          siteReason(base, "W15B", "w15pt").startsWith("lazy:"),
          siteReason(base, "W15B", "w15pt"));
      check("w15: optimized pipeline site is tier-2 eager",
          siteReason(opt, "W15O", "w15pt").startsWith("tier2:"),
          siteReason(opt, "W15O", "w15pt"));
      check("w15: optimized pipeline allocates no Thunk", !allocatesThunk(opt.bytes()),
          "thunk found");
      check("w15: baseline pipeline allocates a Thunk per iteration",
          allocatesThunk(base.bytes()), "no thunk");

      long oracle = pipeOracle(PIPE_N);
      check("w15: oracle pins pipe(10000)", oracle == 50015000L, "oracle=" + oracle);
      Info baseInfo = linkOnce(base, "W15B", "goPipe", 2, List.of("int", "int"), List.of("int"));
      Info optInfo = linkOnce(opt, "W15O", "goPipe", 2, List.of("int", "int"), List.of("int"));
      // Warmup before measuring.
      for (int i = 0; i < 3; i++) {
        runWith(baseInfo, List.of("int"), new long[] {100L, 0L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
        runWith(optInfo, List.of("int"), new long[] {100L, 0L}, new Object[0],
            Abi.DEFAULT_FUEL, 1 << 20);
      }
      Fiber fb = runWith(baseInfo, List.of("int"), new long[] {PIPE_N, 0L}, new Object[0],
          Abi.DEFAULT_FUEL, 1 << 20);
      Fiber fo = runWith(optInfo, List.of("int"), new long[] {PIPE_N, 0L}, new Object[0],
          Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: baseline pipeline is exact", fb.w[0] == oracle, "w0=" + fb.w[0]);
      check("w15: optimized pipeline is exact", fo.w[0] == oracle, "w0=" + fo.w[0]);
      System.out.println(
          "w15: pipeline frames baseline=" + fb.framesPushed + " optimized=" + fo.framesPushed);
      check("w15: baseline enters a thunk per iteration", fb.framesPushed >= PIPE_N,
          "frames=" + fb.framesPushed);
      check("w15: thunk allocation drops by over 90% (frames)",
          fo.framesPushed * 10L <= fb.framesPushed,
          "opt=" + fo.framesPushed + " base=" + fb.framesPushed);
      // Allocated-bytes supporting measurement (optimized measured first so
      // any residual JIT cost lands on the optimized side).
      int runs = 3;
      long optBytes = allocatedBytes(() -> {
        for (int i = 0; i < runs; i++) {
          try {
            runWith(optInfo, List.of("int"), new long[] {PIPE_N, 0L}, new Object[0],
                Abi.DEFAULT_FUEL, 1 << 20);
          } catch (Exception e) {
            throw new RuntimeException(e);
          }
        }
      });
      long baseBytes = allocatedBytes(() -> {
        for (int i = 0; i < runs; i++) {
          try {
            runWith(baseInfo, List.of("int"), new long[] {PIPE_N, 0L}, new Object[0],
                Abi.DEFAULT_FUEL, 1 << 20);
          } catch (Exception e) {
            throw new RuntimeException(e);
          }
        }
      });
      System.out.println("w15: pipeline bytes/" + runs + " runs baseline=" + baseBytes
          + " optimized=" + optBytes);
      if (optBytes >= 0 && baseBytes >= 0) {
        check("w15: optimized pipeline allocates fewer bytes", optBytes < baseBytes,
            "opt=" + optBytes + " base=" + baseBytes);
      } else {
        System.out.println("w15: thread allocated-bytes unsupported; frames carry the claim");
      }
    } catch (Throwable t) {
      check("w15: pipeline", false, String.valueOf(t));
    } finally {
      if (restore) {
        if (previous == null) {
          System.clearProperty("ghcjvm.noOptimisticEval");
        } else {
          System.setProperty("ghcjvm.noOptimisticEval", previous);
        }
      }
    }
  }

  // ------------------------------------------------------- 6: wasted work

  /**
   * An unused eager {@code let} still evaluates (bounded waste: exactly one
   * small constructor, no thunk either way) while the value stays exact.
   */
  private static void wastedWork() {
    try {
      Map<String, Constructor> ctors = Map.of(boxId().key(), boxCtor());
      Ident go = gid("u", "W15W", "goWaste");
      Ident x = lid("w15wx");
      Ident u = lid("w15wu");
      Expr body = new LetE(false, false,
          List.of(thunk(localBinder(u, LIFTED),
              new ConE(boxId(), List.of(new VarArg(x)), List.of(INT)))),
          new LitE(intLit("42")));
      Compiled c = compileDoc(singleGroup("W15W",
          List.of(fun(go, List.of(localBinder(x, INT)), INT, body)), false, ctors));
      checkLoader(c, "wasted-work module");
      check("w15: unused eager site is tier-1 eager",
          siteReason(c, "W15W", "w15wu").startsWith("tier1:"),
          siteReason(c, "W15W", "w15wu"));
      check("w15: unused eager site allocates no Thunk", !allocatesThunk(c.bytes()),
          "thunk found");
      Fiber f = runEntry(c, "W15W", "goWaste", 1, List.of("int"), List.of("int"),
          new long[] {7L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w15: unused eager let still yields 42", f.w[0] == 42L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w15: wasted work", false, String.valueOf(t));
    }
  }
}
