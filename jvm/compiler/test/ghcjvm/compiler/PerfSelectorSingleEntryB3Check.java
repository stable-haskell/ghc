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
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * B3 check for selector-thunk, single-entry-thunk, and immediate-continuation
 * lowering compactness.
 *
 * <p>The general-purpose mechanism (no workload, benchmark, or symbol names
 * shape the predicates, and no new flags exist):
 *
 * <ul>
 *   <li>tick-transparent selector admission (see Note [Tick-transparent
 *   selector admission] in {@link SelectorThunkLowering}): the case, its
 *   scrutinee, and the projection admit leading tick wrappers, except a
 *   profiling tick, which keeps the legacy path;
 *   <li>honest continuation accounting (see Note [Zero-cost tick
 *   continuation accounting] in {@link ImmediateContAndTailLowering}):
 *   ticks cost zero nodes, constructor cells count every stored field;
 *   <li>the single-entry use discipline is already fully
 *   wrapper-transparent (every analysis leg recurses through ticks), so
 *   B3 pins it unchanged: canonical, ticked, diamond, and dead shapes
 *   admit, every escape and capture shape refuses.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: ticked selectors previously refused and now admit
 *   with the canonical spec; the ticked 8-node continuation previously
 *   missed the inline gate and now inlines; the constructor-heavy
 *   continuation previously admitted over budget and now keeps the
 *   bounce path; the ticked 12-node single-reference continuation
 *   previously missed the unknown-callee gate and now inlines.
 *   <li>Positive ({@code +}): canonical and wide-field selectors admit;
 *   the single-entry matrix holds; the small/boundary gates are
 *   unshifted; three end-to-end documents (selector projection,
 *   single-entry forcing, tiny scalar continuation) compile through the
 *   real pipeline, pass {@code Loader.check} plus {@code
 *   ClassFile.verify}, engage their compact lowering (selector factory,
 *   single-entry factory, frame-pop inline), run to {@code DONE} with
 *   exact values, and keep every lowered method inside the C2 {@code
 *   325}B inline budget.
 *   <li>Negative ({@code -}): every non-selector shape refuses
 *   (single-entry marker, word-lane projection, two alternatives, extra
 *   free variables, profiling ticks, nested constructor capture); every
 *   escaping single-entry shape refuses (updatable marker, recursion,
 *   double use, constructor/sibling/nested capture, multi-shot
 *   primops in scope, call-argument use); every oversized continuation
 *   refuses (multi-alternative, reference results on the immediate
 *   gate, non-tail outer, over-budget trees, constructor-heavy trees on
 *   the unknown gate, loop-member non-tail calls).
 * </ul>
 *
 * <p>Run: {@code java -cp <classes>
 * ghcjvm.compiler.PerfSelectorSingleEntryB3Check}.
 */
public final class PerfSelectorSingleEntryB3Check {
  private PerfSelectorSingleEntryB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static final List<Rep> INTS = List.of(Rep.INT);
  private static final List<Rep> LIFTEDS = List.of(Rep.LIFTED);

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    regressionTickedSelectorsAdmit();
    regressionTickBoundaryContinuationInlines();
    regressionConstructorCellsCountHonestly();
    regressionTickedTwelveNodeSingleRefInlines();
    positiveSelectorShapes();
    positiveSingleEntryMatrix();
    positiveGateBoundariesUnshifted();
    positiveEndToEnd();
    negativeSelectorRefusals();
    negativeSingleEntryRefusals();
    negativeContinuationRefusals();
    testForNameWired();
    return FAILURES.size();
  }

  // ------------------------------------------------------------ harness

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3b3", Map.of()));
  }

  private static Compiled compileSingle(Doc doc) throws Exception {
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
      check("b3: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("b3: " + what + " passes Loader.check", false, String.valueOf(rej));
    } catch (Throwable t) {
      check("b3: " + what + " passes Loader.check", false, String.valueOf(t));
    }
  }

  private static void checkVerified(Compiled c, String what) {
    checkLoader(c, what);
    try {
      ClassModel model = ClassFile.of().parse(c.bytes());
      java.lang.constant.ClassDesc self = model.thisClass().asSymbol();
      java.lang.constant.ClassDesc sup = model.superclass().orElseThrow().asSymbol();
      var resolver = java.lang.classfile.ClassHierarchyResolver.of(List.of(), Map.of(self, sup))
          .orElse(java.lang.classfile.ClassHierarchyResolver.defaultResolver());
      var errors = java.lang.classfile.ClassFile
          .of(java.lang.classfile.ClassFile.ClassHierarchyResolverOption.of(resolver))
          .verify(model);
      check("b3: " + what + " passes ClassFile.verify", errors.isEmpty(),
          errors.isEmpty() ? "" : errors.get(0).getMessage());
    } catch (Throwable t) {
      check("b3: " + what + " passes ClassFile.verify", false, String.valueOf(t));
    }
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private record Invokes(boolean directEntry, boolean popFrame, boolean singleEntryFactory,
      boolean selectorFactory) {}

  private static Invokes scanMethod(MethodModel m, String internalClass) {
    boolean directEntry = false;
    boolean popFrame = false;
    boolean singleEntryFactory = false;
    boolean selectorFactory = false;
    if (m.code().isEmpty()) {
      return new Invokes(false, false, false, false);
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof InvokeInstruction inv) {
        String owner = inv.method().owner().asInternalName();
        String name = inv.method().name().stringValue();
        if (owner.equals(internalClass) && name.contains("$direct")
            && m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
          directEntry = true;
        }
        if (owner.equals("ghcjvm/rts/Thunk")
            && (name.equals("singleEntry") || name.equals("singleEntryOfRef1")
                || name.equals("singleEntryOfRef2") || name.equals("singleEntryOfRef3")
                || name.equals("singleEntryOf0"))) {
          singleEntryFactory = true;
        }
        if (owner.equals("ghcjvm/rts/Thunk") && name.equals("selector")) {
          selectorFactory = true;
        }
        if (owner.equals("ghcjvm/rts/Fiber") && name.equals("popFrame")) {
          popFrame = true;
        }
      }
    }
    return new Invokes(directEntry, popFrame, singleEntryFactory, selectorFactory);
  }

  private static boolean anyDirectBodyHas(byte[] bytes, String internalClass,
      java.util.function.Predicate<Invokes> p) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().matches("b[0-9]+\\$direct")) {
        continue;
      }
      if (p.test(scanMethod(m, internalClass))) {
        return true;
      }
    }
    return false;
  }

  private static boolean anyMethodInvokes(byte[] bytes, String owner, String name)
      throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  // ------------------------------------------------------------ end to end

  private static Info pairInfo() {
    return Info.constructor("Pair", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  /** Selector document: {@code getSecond(p) = let s = case p of Pair x y -> y in case s of _ -> s}. */
  private static Doc selectorDoc() {
    Ident getSecond = topId("u", "B3SEL", "getSecond");
    Ident p = lid("e2ep");
    Ident x = lid("e2ex");
    Ident y = lid("e2ey");
    Ident s = lid("e2es");
    AltType liftedAlg = new AltType("alg", 1, null, Rep.LIFTED);
    Bind sel = new Bind(lb(s, LIFTEDS),
        new Closure("updatable", "", List.of(), List.of(),
            new CaseE(new App(p, List.of()), lb(lid("e2eps"), LIFTEDS), liftedAlg,
                List.of(new Alt("data", conIdent("u", "B3SEL", "Pair"), null,
                    List.of(lb(x, LIFTEDS), lb(y, LIFTEDS)), new App(y, List.of())))),
            null, false));
    Expr use = new CaseE(new App(s, List.of()), lb(lid("e2ess"), LIFTEDS), liftedAlg,
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr body = new LetE(false, false, List.of(sel), use);
    return docOf("B3SEL",
        List.of(new Bind(tb(getSecond, LIFTEDS),
            new Closure("reentrant", "none", List.of(), List.of(lb(p, LIFTEDS)), body, LIFTEDS,
                false))),
        true, pairCtorsFor("B3SEL"));
  }

  private static Map<String, Constructor> pairCtorsFor(String module) {
    Ident pair = conIdent("u", module, "Pair");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return m;
  }

  /**
   * Single-entry document: {@code runSe(p) = let v = h1(p) in case v of
   * Pair a b -> a} with the lifted identity {@code h1(x) = x}. The call
   * body keeps the thunk past the optimists while the single forcing use
   * admits the non-updating lowering.
   */
  private static Doc singleEntryDoc() {
    Ident runSe = topId("u", "B3SE", "runSe");
    Ident h1 = topId("u", "B3SE", "h1");
    Ident p = lid("sep");
    Ident x = lid("sex");
    Ident v = lid("sev");
    Ident a = lid("sea");
    Ident b = lid("seb");
    Bind th = new Bind(lb(v, LIFTEDS),
        new Closure("single-entry", "", List.of(p), List.of(),
            new App(h1, List.of(new VarArg(p))), null, false));
    AltType liftedAlg = new AltType("alg", 1, null, Rep.LIFTED);
    Expr use = new CaseE(new App(v, List.of()), lb(lid("seu"), LIFTEDS), liftedAlg,
        List.of(new Alt("data", conIdent("u", "B3SE", "Pair"), null,
            List.of(lb(a, LIFTEDS), lb(b, LIFTEDS)), new App(a, List.of()))));
    Expr body = new LetE(false, false, List.of(th), use);
    return docOf("B3SE",
        List.of(
            new Bind(tb(runSe, LIFTEDS),
                new Closure("reentrant", "none", List.of(), List.of(lb(p, LIFTEDS)), body,
                    LIFTEDS, false)),
            fun(h1, List.of(lb(x, LIFTEDS)), LIFTEDS, new App(x, List.of()))),
        true, pairCtorsFor("B3SE"));
  }

  /**
   * Tiny scalar continuation: {@code main(n, y) = case idw(n) of r ->
   * r +# y} with a case-shaped callee, so the call routes through the
   * direct path and the 7-node continuation inlines with a frame pop.
   */
  private static Doc contDoc() {
    Ident main = topId("u", "B3C", "main");
    Ident idw = topId("u", "B3C", "idw");
    Ident oneMore = topId("u", "B3C", "oneMore");
    Ident n = lid("cn");
    Ident y = lid("cy");
    Ident r = lid("cr");
    Ident x = lid("cx");
    Ident q = lid("cq");
    Ident z = lid("cz");
    Expr oneMoreBody = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(z), new LitArg(intLit("1"))), INTS, null),
        lb(q, INTS), primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(q, List.of()))));
    Expr idwBody = new CaseE(new App(oneMore, List.of(new VarArg(x))), lb(q, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(q, List.of()))));
    Expr mainBody = new CaseE(new App(idw, List.of(new VarArg(n))), lb(r, INTS),
        primAlt(Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(y)), INTS, null))));
    return docOf("B3C",
        List.of(fun(main, List.of(lb(n, INTS), lb(y, INTS)), INTS, mainBody),
            fun(idw, List.of(lb(x, INTS)), INTS, idwBody),
            fun(oneMore, List.of(lb(z, INTS)), INTS, oneMoreBody)),
        true, Map.of());
  }

  private static int runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  /**
   * Positive ({@code +}): three end-to-end documents prove the compact
   * lowerings engage through the real pipeline with byte-identical
   * execution: selector projection, single-entry forcing, and the tiny
   * scalar continuation with its frame-pop inline.
   */
  private static void positiveEndToEnd() {
    try {
      Compiled sel = compileSingle(selectorDoc());
      checkVerified(sel, "selector end to end");
      checkSizes(sel, "selector end to end");
      check("b3: positive selector lowering engages",
          anyMethodInvokes(sel.bytes(), "ghcjvm/rts/Thunk", "selector"),
          "selector factory must be allocated");
      Info entry = linkSingle(sel, "B3SEL", "getSecond", 1, List.of("lifted"),
          List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      Con elem = Con.of0(4242);
      Con pair = Con.make(pairInfo(), new long[0], new Object[] {Con.of0(1), elem});
      if (!f.reserve(4, 8)) {
        check("b3: positive selector projection is exact", false, "reserve failed");
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = pair;
      f.next = entry;
      int status = runToDone(f);
      check("b3: positive selector projection is exact",
          status == Abi.DONE && f.r[0] == elem,
          "status=" + status + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("b3: positive selector projection is exact", false, String.valueOf(t));
    }
    try {
      Compiled se = compileSingle(singleEntryDoc());
      checkVerified(se, "single-entry end to end");
      checkSizes(se, "single-entry end to end");
      boolean engaged;
      try {
        engaged = anyMethodInvokes(se.bytes(), "ghcjvm/rts/Thunk", "singleEntry")
            || anyMethodInvokes(se.bytes(), "ghcjvm/rts/Thunk", "singleEntryOf0")
            || anyMethodInvokes(se.bytes(), "ghcjvm/rts/Thunk", "singleEntryOfRef1")
            || anyMethodInvokes(se.bytes(), "ghcjvm/rts/Thunk", "singleEntryOfRef2")
            || anyMethodInvokes(se.bytes(), "ghcjvm/rts/Thunk", "singleEntryOfRef3");
      } catch (Throwable t) {
        engaged = false;
      }
      check("b3: positive single-entry lowering engages", engaged,
          "a single-entry factory must be allocated");
      Info entry = linkSingle(se, "B3SE", "runSe", 1, List.of("lifted"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      Con first = Con.of0(7);
      Con cell = Con.make(pairInfo(), new long[0], new Object[] {first, Con.of0(8)});
      if (!f.reserve(4, 8)) {
        check("b3: positive single-entry forcing is exact", false, "reserve failed");
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = cell;
      f.next = entry;
      int status = runToDone(f);
      check("b3: positive single-entry forcing is exact",
          status == Abi.DONE && f.r[0] == first,
          "status=" + status + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("b3: positive single-entry forcing is exact", false, String.valueOf(t));
    }
    try {
      Compiled cont = compileSingle(contDoc());
      checkVerified(cont, "continuation end to end");
      checkSizes(cont, "continuation end to end");
      check("b3: positive tiny continuation inlines the frame pop",
          anyDirectBodyHas(cont.bytes(), cont.cg().className, i -> i.popFrame()),
          "tiny scalar continuation must inline with popFrame");
      Info entry = linkSingle(cont, "B3C", "main", 2, List.of("int", "int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(2, 1)) {
        check("b3: positive inlined continuation is exact", false, "reserve failed");
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 10L;
      f.w[1] = 100L;
      f.next = entry;
      int status = runToDone(f);
      check("b3: positive inlined continuation is exact",
          status == Abi.DONE && f.w[0] == 111L,
          "status=" + status + " w0=" + f.w[0] + " fault=" + f.faultMessage());
    } catch (Throwable t) {
      check("b3: positive inlined continuation is exact", false, String.valueOf(t));
    }
  }

  /** Every lowered method stays inside the C2 frequent-inline budget. */
  private static void checkSizes(Compiled c, String what) {
    try {
      boolean ok = true;
      StringBuilder sizes = new StringBuilder();
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        if (m.code().isEmpty() || m.methodName().stringValue().startsWith("<")) {
          continue;
        }
        int len = HotMethodOutliner.codeBytes(c.bytes(), m.methodName().stringValue());
        sizes.append(m.methodName().stringValue()).append('=').append(len).append(' ');
        if (len > 325) {
          ok = false;
        }
      }
      check("b3: " + what + " methods fit the C2 inline budget", ok,
          "over 325B: " + sizes);
      System.out.println("b3: " + what + " codeBytes " + sizes);
    } catch (Throwable t) {
      check("b3: " + what + " methods fit the C2 inline budget", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-selector-singleentry-b3-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3: " : "FAIL b3: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ builders

  private static int ord = 5000;

  private static Ident topId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord++);
  }

  private static Binder lb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder tb(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType primAlt(Rep r) {
    return new AltType("prim", 0, null, r);
  }

  private static Closure thunkClosure(String update, Expr body) {
    return new Closure(update, "", List.of(), List.of(), body, null, false);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(tb(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Map<String, Constructor> pairCtors() {
    Ident pair = conIdent("u", "B3", "Pair");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(pair.key(), new Constructor(pair, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    return m;
  }

  private static Map<String, Constructor> w1r3Ctors() {
    Ident con = conIdent("u", "B3", "W1R3t");
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put(con.key(), new Constructor(con, null, 5, 4,
        List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null));
    return m;
  }

  /** Canonical selector body: {@code case p of Pair x y -> y}. */
  private static Bind selectorBind(String target, String projected, List<Binder> binders) {
    Expr rhs = new App(lid(projected), List.of());
    Alt alt = new Alt("data", conIdent("u", "B3", "Pair"), null, binders, rhs);
    CaseE body = new CaseE(new App(lid(target), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
    return new Bind(lb(lid("sel"), LIFTEDS), thunkClosure("updatable", body));
  }

  private static Bind tickedSelectorBind(String tick, boolean tickBody, boolean tickScrut,
      boolean tickRhs) {
    Bind base = selectorBind("p", "y", List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS)));
    Closure cl = (Closure) base.rhs();
    CaseE c = (CaseE) cl.body();
    Expr scrut = tickScrut ? new TickE(tick, c.scrut()) : c.scrut();
    Alt alt = c.alts().get(0);
    Expr rhs = tickRhs ? new TickE(tick, alt.rhs()) : alt.rhs();
    CaseE body = new CaseE(scrut, c.binder(), c.altType(),
        List.of(new Alt(alt.c(), alt.con(), alt.lit(), alt.binders(), rhs)));
    Expr wrapped = tickBody ? new TickE(tick, body) : body;
    return new Bind(base.binder(), thunkClosure("updatable", wrapped));
  }

  // ------------------------------------------------------------ regression

  /**
   * Regression: tick-wrapped selectors previously refused and now admit
   * with the canonical spec (field ref index 1 on the pair). Each
   * wrapper site (scrutinee, body, projection) is pinned independently;
   * see Note [Tick-transparent selector admission].
   */
  private static void regressionTickedSelectorsAdmit() {
    Map<String, Constructor> ctors = pairCtors();
    java.util.Optional<SelectorThunkLowering.Spec> canon =
        SelectorThunkLowering.match(selectorBind("p", "y",
            List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS))), ctors);
    check("b3: regression canonical selector admits with ref index 1",
        canon.isPresent() && canon.get().fieldRefIndex() == 1
            && canon.get().targetKey().equals(lid("p").key()),
        "canonical shape must match, got " + canon);
    java.util.Optional<SelectorThunkLowering.Spec> scrut =
        SelectorThunkLowering.match(tickedSelectorBind("scc", false, true, false), ctors);
    check("b3: regression ticked scrutinee admits with ref index 1",
        scrut.isPresent() && scrut.equals(canon),
        "ticked scrutinee must match the canonical spec, got " + scrut);
    java.util.Optional<SelectorThunkLowering.Spec> body =
        SelectorThunkLowering.match(tickedSelectorBind("scc", true, false, false), ctors);
    check("b3: regression ticked body admits with ref index 1",
        body.isPresent() && body.equals(canon),
        "ticked body must match the canonical spec, got " + body);
    java.util.Optional<SelectorThunkLowering.Spec> rhs =
        SelectorThunkLowering.match(tickedSelectorBind("scc", false, false, true), ctors);
    check("b3: regression ticked projection admits with ref index 1",
        rhs.isPresent() && rhs.equals(canon),
        "ticked projection must match the canonical spec, got " + rhs);
    java.util.Optional<SelectorThunkLowering.Spec> all =
        SelectorThunkLowering.match(tickedSelectorBind("scc", true, true, true), ctors);
    check("b3: regression fully ticked selector admits with ref index 1",
        all.isPresent() && all.equals(canon),
        "fully ticked shape must match the canonical spec, got " + all);
  }

  private static CaseE singleAltCase(Expr rhs) {
    return new CaseE(new App(lid("k"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static Expr conRhsOf(int fields, String prefix) {
    List<Arg> args = new ArrayList<>();
    List<List<Rep>> reps = new ArrayList<>();
    for (int i = 0; i < fields; i++) {
      args.add(new VarArg(lid(prefix + i)));
      reps.add(INTS);
    }
    return new ConE(lid("Mk"), args, reps);
  }

  /**
   * Regression: an exact-8-node continuation under one tick previously
   * counted 9 and kept the bounce path; ticks cost zero nodes now, so it
   * inlines. See Note [Zero-cost tick continuation accounting].
   */
  private static void regressionTickBoundaryContinuationInlines() {
    CaseE bare = singleAltCase(conRhsOf(4, "t8f"));
    check("b3: regression bare eight-node continuation counts eight",
        ImmediateContAndTailLowering.astNodes(bare, 32) == 8,
        "got " + ImmediateContAndTailLowering.astNodes(bare, 32));
    CaseE ticked = singleAltCase(new TickE("scc", conRhsOf(4, "t8g")));
    check("b3: regression ticked boundary continuation counts eight",
        ImmediateContAndTailLowering.astNodes(ticked, 32) == 8,
        "got " + ImmediateContAndTailLowering.astNodes(ticked, 32));
    check("b3: regression ticked boundary continuation inlines",
        ImmediateContAndTailLowering.immediateReturnEligible(ticked, true, INTS),
        "ticked 8-node scalar continuation must inline");
  }

  /**
   * Regression: a constructor-allocating continuation previously counted
   * one flat node for its cell and admitted over budget; every stored
   * field counts now, so the 5-field shape keeps the legacy bounce path
   * on the immediate gate while staying inside the unknown-callee gate.
   */
  private static void regressionConstructorCellsCountHonestly() {
    Ident b = lid("cb");
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < 5; i++) {
      args.add(new VarArg(lid("cbf" + i)));
    }
    Expr conBody = new LetE(false, false,
        List.of(new Bind(lb(b, LIFTEDS), new ConRhs("none", lid("MkB"), args, List.of()))),
        new App(b, List.of()));
    CaseE cont = singleAltCase(conBody);
    check("b3: regression constructor cell counts every field",
        ImmediateContAndTailLowering.astNodes(cont, 32) == 12,
        "got " + ImmediateContAndTailLowering.astNodes(cont, 32));
    check("b3: regression constructor-heavy continuation keeps the bounce path",
        !ImmediateContAndTailLowering.immediateReturnEligible(cont, true, INTS),
        "12-node continuation must refuse the 8-node gate");
    check("b3: regression constructor-heavy continuation stays unknown-eligible",
        ImmediateContAndTailLowering.unknownReturnInlineEligible(cont, true, LIFTEDS),
        "12-node single-reference continuation must keep the 12-node gate");
  }

  /**
   * Regression: a 12-node single-reference continuation under one tick
   * previously counted 13 and refused the unknown-callee gate; it counts
   * 12 now and inlines.
   */
  private static void regressionTickedTwelveNodeSingleRefInlines() {
    CaseE ticked = singleAltCase(new TickE("scc", conRhsOf(8, "t12f")));
    check("b3: regression ticked twelve-node continuation counts twelve",
        ImmediateContAndTailLowering.astNodes(ticked, 32) == 12,
        "got " + ImmediateContAndTailLowering.astNodes(ticked, 32));
    check("b3: regression ticked twelve-node single-ref continuation inlines",
        ImmediateContAndTailLowering.unknownReturnInlineEligible(ticked, true, LIFTEDS),
        "ticked 12-node single-reference continuation must inline");
    check("b3: regression immediate gate still refuses reference results",
        !ImmediateContAndTailLowering.immediateReturnEligible(ticked, true, LIFTEDS),
        "reference results must stay off the scalar-only gate");
  }

  // ------------------------------------------------------------ positive

  /**
   * Positive ({@code +}): canonical and wide-field selector shapes keep
   * admitting with reference-lane numbering.
   */
  private static void positiveSelectorShapes() {
    Map<String, Constructor> ctors = pairCtors();
    java.util.Optional<SelectorThunkLowering.Spec> canon =
        SelectorThunkLowering.match(selectorBind("p", "y",
            List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS))), ctors);
    check("b3: positive canonical selector projects field one",
        canon.isPresent() && canon.get().fieldRefIndex() == 1,
        "got " + canon);
    java.util.Optional<SelectorThunkLowering.Spec> first =
        SelectorThunkLowering.match(selectorBind("p", "x",
            List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS))), ctors);
    check("b3: positive first-field selector projects field zero",
        first.isPresent() && first.get().fieldRefIndex() == 0,
        "got " + first);
    // Wide shape: one word lane skipped, three reference lanes; the
    // second reference projects as index 1.
    Ident w = lid("w1");
    Ident r0 = lid("r0");
    Ident r1 = lid("r1");
    Ident r2 = lid("r2");
    Expr rhs = new App(r1, List.of());
    Alt alt = new Alt("data", conIdent("u", "B3", "W1R3t"), null,
        List.of(lb(w, INTS), lb(r0, LIFTEDS), lb(r1, LIFTEDS), lb(r2, LIFTEDS)), rhs);
    CaseE body = new CaseE(new App(lid("t"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
    Bind wide = new Bind(lb(lid("selw"), LIFTEDS), thunkClosure("updatable", body));
    java.util.Optional<SelectorThunkLowering.Spec> wspec =
        SelectorThunkLowering.match(wide, w1r3Ctors());
    check("b3: positive wide selector numbers reference lanes only",
        wspec.isPresent() && wspec.get().fieldRefIndex() == 1,
        "got " + wspec);
  }

  private static CaseE forcingUse(String binderKey) {
    Alt alt = new Alt("data", lid("Con"), null, List.of(),
        new LitE(new Lit("number", "Int", "1", null, null, null, null, null)));
    return new CaseE(new App(lid(binderKey), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(alt));
  }

  private static LetE nonRecLet(Bind bind, Expr body) {
    return new LetE(false, false, List.of(bind), body);
  }

  /**
   * Positive ({@code +}): the single-entry use discipline is fully
   * wrapper-transparent, so canonical, ticked, diamond, and dead shapes
   * admit. B3 changes nothing here; these legs pin the discipline.
   */
  private static void positiveSingleEntryMatrix() {
    Expr lit = new LitE(new Lit("number", "Int", "2", null, null, null, null, null));
    Bind canon = new Bind(lb(lid("sx"), LIFTEDS), thunkClosure("single-entry", lit));
    check("b3: positive canonical single-entry admits",
        SingleEntryThunkLowering.isEligible(nonRecLet(canon, forcingUse("sx")), canon),
        "single forcing use must admit");
    Bind tickedBody = new Bind(lb(lid("sy"), LIFTEDS),
        thunkClosure("single-entry", new TickE("scc", lit)));
    check("b3: positive ticked thunk body admits",
        SingleEntryThunkLowering.isEligible(nonRecLet(tickedBody, forcingUse("sy")), tickedBody),
        "ticked body must admit");
    Bind tickedUse = new Bind(lb(lid("sz"), LIFTEDS), thunkClosure("single-entry", lit));
    CaseE tickedScr = new CaseE(new TickE("scc", new App(lid("sz"), List.of())), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("data", lid("Con"), null, List.of(),
            new LitE(new Lit("number", "Int", "1", null, null, null, null, null)))));
    check("b3: positive ticked forcing use admits",
        SingleEntryThunkLowering.isEligible(nonRecLet(tickedUse, tickedScr), tickedUse),
        "ticked scrutinee must admit");
    // Diamond: one forcing use per mutually exclusive arm.
    Bind dia = new Bind(lb(lid("sq"), LIFTEDS), thunkClosure("single-entry", lit));
    Alt diaA = new Alt("data", lid("A"), null, List.of(), forcingUse("sq"));
    Alt diaB = new Alt("data", lid("B"), null, List.of(), forcingUse("sq"));
    Expr diaBody = new CaseE(new App(lid("c"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED), List.of(diaA, diaB));
    check("b3: positive diamond single-entry admits",
        SingleEntryThunkLowering.isEligible(nonRecLet(dia, diaBody), dia),
        "one forcing use per exclusive arm must admit");
    // Dead binding: zero uses never force.
    Bind dead = new Bind(lb(lid("sd"), LIFTEDS), thunkClosure("single-entry", lit));
    check("b3: positive dead single-entry admits",
        SingleEntryThunkLowering.isEligible(
            new LetE(false, false, List.of(dead),
                new LitE(new Lit("number", "Int", "0", null, null, null, null, null))),
            dead),
        "dead binding must admit");
  }

  /**
   * Positive ({@code +}): the small/boundary gates are unshifted by the
   * honest counting (constructor-expression nodes count exactly as
   * before; only ticks discount and constructor cells gain field
   * weight).
   */
  private static void positiveGateBoundariesUnshifted() {
    check("b3: positive immediate gate budget is eight",
        ImmediateContAndTailLowering.IMMEDIATE_RETURN_MAX_NODES == 8, "budget must stay 8");
    check("b3: positive unknown gate budget is twelve",
        ImmediateContAndTailLowering.UNKNOWN_RETURN_MAX_NODES == 12, "budget must stay 12");
    Expr smallRhs = new OpE(primop("+#"),
        List.of(new VarArg(lid("pr")), new LitArg(intLit("1"))), INTS, null);
    check("b3: positive tiny scalar continuation inlines",
        ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), true, INTS),
        "tiny single-alternative scalar continuation must inline");
    check("b3: positive eight-node constructor continuation inlines",
        ImmediateContAndTailLowering.immediateReturnEligible(
            singleAltCase(conRhsOf(4, "u8f")), true, INTS),
        "8-node continuation must inline");
    check("b3: positive nine-node constructor continuation refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(
            singleAltCase(conRhsOf(5, "u9f")), true, INTS),
        "9-node continuation must refuse");
    check("b3: positive twelve-node single-ref continuation inlines unknown",
        ImmediateContAndTailLowering.unknownReturnInlineEligible(
            singleAltCase(conRhsOf(8, "u12f")), true, LIFTEDS),
        "12-node single-reference continuation must inline on the unknown gate");
    check("b3: positive thirteen-node continuation refuses unknown",
        !ImmediateContAndTailLowering.unknownReturnInlineEligible(
            singleAltCase(conRhsOf(9, "u13f")), true, LIFTEDS),
        "13-node continuation must refuse the unknown gate");
    // Loop-member guard: a non-tail call to a loop member vetoes.
    java.util.Set<String> loopKeys = java.util.Set.of(lid("loop").key());
    check("b3: positive loop-member non-tail call vetoes",
        ImmediateContAndTailLowering.hasSelfNonTailApp(
            new App(lid("loop"), List.of(new VarArg(lid("n")))), false, loopKeys),
        "non-tail loop call must be reported");
    check("b3: positive tail loop backedge is clean",
        !ImmediateContAndTailLowering.hasSelfNonTailApp(
            new App(lid("loop"), List.of(new VarArg(lid("n")))), true, loopKeys),
        "tail backedge must not veto");
    check("b3: positive null and empty inputs refuse",
        !ImmediateContAndTailLowering.immediateReturnEligible(null, true, INTS)
            && !ImmediateContAndTailLowering.unknownReturnInlineEligible(null, true, INTS)
            && !ImmediateContAndTailLowering.hasSelfNonTailApp(null, false, loopKeys)
            && !ImmediateContAndTailLowering.hasSelfNonTailApp(
                new LitE(new Lit("number", "Int", "1", null, null, null, null, null)),
                false, loopKeys),
        "null and call-free trees must refuse");
  }

  // ------------------------------------------------------------ negative

  /**
   * Negative ({@code -}): every non-selector shape fails closed,
   * including profiling ticks (attribution must survive on the legacy
   * path) and nested constructor capture (the free scan accounts
   * constructor cells, and any such body refuses on shape first).
   */
  private static void negativeSelectorRefusals() {
    Map<String, Constructor> ctors = pairCtors();
    Bind singleEntry = new Bind(lb(lid("nsel"), LIFTEDS),
        thunkClosure("single-entry", new App(lid("p"), List.of())));
    check("b3: negative single-entry marker never selects",
        SelectorThunkLowering.match(singleEntry, ctors).isEmpty(),
        "single-entry closures belong to the other lowering");
    Bind wordProj = selectorBind("p", "w",
        List.of(lb(lid("x"), LIFTEDS), lb(lid("w"), INTS)));
    Map<String, Constructor> wordCtors = new LinkedHashMap<>();
    Ident wcon = conIdent("u", "B3", "Pair");
    wordCtors.put(wcon.key(),
        new Constructor(wcon, null, 1, 2, List.of(Rep.LIFTED, Rep.INT), null));
    check("b3: negative word-lane projection refuses",
        SelectorThunkLowering.match(wordProj, wordCtors).isEmpty(),
        "word lanes never project");
    Alt a1 = new Alt("data", conIdent("u", "B3", "Pair"), null,
        List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS)), new App(lid("y"), List.of()));
    Alt a2 = new Alt("data", conIdent("u", "B3", "Pair"), null,
        List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS)), new App(lid("x"), List.of()));
    Bind two = new Bind(lb(lid("nsel2"), LIFTEDS),
        thunkClosure("updatable", new CaseE(new App(lid("p"), List.of()), null,
            new AltType("alg", 1, null, Rep.LIFTED), List.of(a1, a2))));
    check("b3: negative two alternatives refuse",
        SelectorThunkLowering.match(two, ctors).isEmpty(), "two alternatives must refuse");
    // A binder shadowing the target empties the free set, so the free
    // check (not the shape) refuses: the projection would read the
    // field, not the target.
    check("b3: negative shadowed target refuses",
        SelectorThunkLowering.match(
            selectorBind("p", "y",
                List.of(lb(lid("p"), LIFTEDS), lb(lid("y"), LIFTEDS))),
            ctors).isEmpty(),
        "a shadowed target must refuse");
    check("b3: negative profiling tick on the scrutinee refuses",
        SelectorThunkLowering.match(tickedSelectorBind("prof", false, true, false), ctors)
            .isEmpty(),
        "profiling attribution must survive on the legacy path");
    check("b3: negative profiling tick on the body refuses",
        SelectorThunkLowering.match(tickedSelectorBind("prof", true, false, false), ctors)
            .isEmpty(),
        "profiling attribution must survive on the legacy path");
    check("b3: negative profiling tick on the projection refuses",
        SelectorThunkLowering.match(tickedSelectorBind("prof", false, false, true), ctors)
            .isEmpty(),
        "profiling attribution must survive on the legacy path");
    // Nested constructor capture: a cell smuggled into the scrutinee
    // refuses on shape (the free scan accounts cells regardless).
    Bind nested = selectorBind("p", "y",
        List.of(lb(lid("x"), LIFTEDS), lb(lid("y"), LIFTEDS)));
    Closure nestedCl = (Closure) nested.rhs();
    CaseE nestedBody = (CaseE) nestedCl.body();
    Bind cell = new Bind(lb(lid("cell"), LIFTEDS),
        new ConRhs("none", lid("Mk"), List.of(new VarArg(lid("q"))), List.of()));
    Expr nestedScr = new LetE(false, false, List.of(cell), nestedBody.scrut());
    check("b3: negative nested constructor capture refuses",
        SelectorThunkLowering.match(new Bind(nested.binder(),
            thunkClosure("updatable",
                new CaseE(nestedScr, nestedBody.binder(), nestedBody.altType(),
                    nestedBody.alts()))),
            ctors).isEmpty(),
        "cells in the scrutinee must refuse");
  }

  /**
   * Negative ({@code -}): every escaping single-entry shape refuses, so
   * no update frame, blackhole claim, or completion indirection is ever
   * dropped for a thunk that can be forced twice or from the heap.
   */
  private static void negativeSingleEntryRefusals() {
    Expr lit = new LitE(new Lit("number", "Int", "2", null, null, null, null, null));
    Bind updatable = new Bind(lb(lid("nu"), LIFTEDS), thunkClosure("updatable", lit));
    check("b3: negative updatable marker refuses single-entry",
        !SingleEntryThunkLowering.isEligible(nonRecLet(updatable, forcingUse("nu")), updatable),
        "updatable must stay updatable");
    Bind rec = new Bind(lb(lid("nr"), LIFTEDS), thunkClosure("single-entry", lit));
    check("b3: negative recursive group refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, true, List.of(rec), forcingUse("nr")),
            rec),
        "recursive groups must refuse");
    Bind two = new Bind(lb(lid("nt"), LIFTEDS), thunkClosure("single-entry", lit));
    Expr twoUses = new CaseE(new App(lid("nt"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("data", lid("C"), null, List.of(), new App(lid("nt"), List.of()))));
    check("b3: negative double use refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(two), twoUses), two),
        "two uses on one path must refuse");
    Bind inCon = new Bind(lb(lid("nc"), LIFTEDS), thunkClosure("single-entry", lit));
    Expr conUse = new ConE(lid("MkPair"), List.of(new VarArg(lid("nc"))),
        List.of(List.of(Rep.LIFTED)));
    check("b3: negative constructor capture refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(inCon), conUse),
            inCon),
        "constructor capture must refuse");
    Bind cellBind = new Bind(lb(lid("ncell"), LIFTEDS),
        new ConRhs("current", lid("MkPair"), List.of(new VarArg(lid("nc"))), List.of()));
    Expr nestedUse = new LetE(false, false, List.of(cellBind), new App(lid("ncell"), List.of()));
    check("b3: negative nested constructor cell refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(inCon), nestedUse),
            inCon),
        "nested constructor capture must refuse");
    Bind cap = new Bind(lb(lid("ns"), LIFTEDS), thunkClosure("single-entry", lit));
    Bind sib = new Bind(lb(lid("nsib"), LIFTEDS),
        new Closure("reentrant", "", List.of(), List.of(lb(lid("a"), LIFTEDS)),
            new App(lid("ns"), List.of()), null, false));
    check("b3: negative sibling capture refuses",
        !SingleEntryThunkLowering.isEligible(
            new LetE(false, false, List.of(cap, sib), forcingUse("nsib")), cap),
        "sibling capture must refuse");
    Bind cellSib = new Bind(lb(lid("ncs"), LIFTEDS),
        new ConRhs("current", lid("MkPair"), List.of(new VarArg(lid("nc2"))), List.of()));
    Bind cap2 = new Bind(lb(lid("nc2"), LIFTEDS), thunkClosure("single-entry", lit));
    check("b3: negative sibling constructor cell refuses",
        !SingleEntryThunkLowering.isEligible(
            new LetE(false, false, List.of(cap2, cellSib), forcingUse("ncs")), cap2),
        "sibling constructor capture must refuse");
    Bind ctrl = new Bind(lb(lid("nk"), LIFTEDS), thunkClosure("single-entry", lit));
    Expr ctrlUse = new OpE(new Op("primop", "control0#", null, null, null, null, null),
        List.of(), List.of(), null);
    check("b3: negative multi-shot capture in scope refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(ctrl), ctrlUse),
            ctrl),
        "multi-shot capture scope must refuse");
    Bind prompt = new Bind(lb(lid("np"), LIFTEDS), thunkClosure("single-entry", lit));
    Expr promptUse = new OpE(new Op("primop", "prompt#", null, null, null, null, null),
        List.of(), List.of(), null);
    check("b3: negative prompt scope refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(prompt), promptUse),
            prompt),
        "prompt scope must refuse");
    Bind appArg = new Bind(lb(lid("na"), LIFTEDS), thunkClosure("single-entry", lit));
    Expr callArg = new App(lid("f"), List.of(new VarArg(lid("na"))));
    check("b3: negative call-argument use refuses",
        !SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(appArg), callArg),
            appArg),
        "call-argument capture must refuse");
  }

  /**
   * Negative ({@code -}): every oversized continuation refuses on both
   * gates, so no lowered caller grows past the C2 inline budget through
   * these paths.
   */
  private static void negativeContinuationRefusals() {
    Expr smallRhs = new OpE(primop("+#"),
        List.of(new VarArg(lid("nr")), new LitArg(intLit("1"))), INTS, null);
    CaseE twoAlts = new CaseE(new App(lid("k"), List.of()), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("a", null, null, List.of(), smallRhs),
            new Alt("b", null, null, List.of(), smallRhs)));
    check("b3: negative multi-alternative continuation refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(twoAlts, true, INTS)
            && !ImmediateContAndTailLowering.unknownReturnInlineEligible(twoAlts, true, INTS),
        "multi-alternative continuations must refuse both gates");
    check("b3: negative reference result refuses the immediate gate",
        !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), true,
            LIFTEDS),
        "lifted results must refuse the scalar-only gate");
    check("b3: negative non-tail outer refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(smallRhs), false,
            INTS),
        "non-tail outer must refuse");
    check("b3: negative nine-node continuation refuses",
        !ImmediateContAndTailLowering.immediateReturnEligible(singleAltCase(conRhsOf(5, "n9f")),
            true, INTS),
        "9-node continuation must refuse");
    check("b3: negative thirteen-node continuation refuses the unknown gate",
        !ImmediateContAndTailLowering.unknownReturnInlineEligible(
            singleAltCase(conRhsOf(9, "n13f")), true, LIFTEDS),
        "13-node continuation must refuse");
    Ident hb = lid("hb");
    List<Arg> hargs = new ArrayList<>();
    for (int i = 0; i < 12; i++) {
      hargs.add(new VarArg(lid("hbf" + i)));
    }
    Expr heavyBody = new LetE(false, false,
        List.of(new Bind(lb(hb, LIFTEDS), new ConRhs("none", lid("MkB"), hargs, List.of()))),
        new App(hb, List.of()));
    CaseE heavy = singleAltCase(heavyBody);
    check("b3: negative constructor-heavy continuation refuses the unknown gate",
        !ImmediateContAndTailLowering.unknownReturnInlineEligible(heavy, true, LIFTEDS),
        "over-budget constructor continuation must refuse");
    java.util.Set<String> loopKeys = java.util.Set.of(lid("loop2").key());
    Expr nestedCall = new CaseE(new App(lid("loop2"), List.of(new VarArg(lid("m")))), null,
        new AltType("alg", 1, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(),
            new LitE(new Lit("number", "Int", "1", null, null, null, null, null)))));
    check("b3: negative loop-member non-tail call vetoes",
        ImmediateContAndTailLowering.hasSelfNonTailApp(nestedCall, true, loopKeys),
        "loop-member call under a case must be reported");
  }

  private static void testForNameWired() {
    try {
      Class.forName("ghcjvm.compiler.PerfSelectorSingleEntryB3Check");
      check("b3: forname resolves", true, "");
    } catch (ClassNotFoundException e) {
      check("b3: forname resolves", false, String.valueOf(e));
    }
  }
}
