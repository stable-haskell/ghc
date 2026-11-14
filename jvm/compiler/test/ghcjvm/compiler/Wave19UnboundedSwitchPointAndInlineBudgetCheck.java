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
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCharge;
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MallocOps;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.ThreadId;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 19 Track 4 check ({@code TODO.md} line 95 + line 96):
 * {@code SP_SINGLE_FIBER_UNBOUNDED} fuel/alloc elision, hot-{@code $direct}
 * {@code < 325} byte budgeting, mounted {@code Capability}, and the
 * {@code Dispatcher} summary {@code pollFlags}.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Guard validity at boot (both {@code is*()} and {@code mh*()}), then
 *       immediate safe invalidation on the second spawn ({@code forkIO} path
 *       via {@code newFiber}; {@code forkConfigured} shares the same
 *       {@code noteFiberSpawned} funnel), on {@code throwTo} (self-throw, so
 *       no second fiber confounds the leg), on {@code Scheduler}
 *       interrupt/cancel ({@code shutdown}), and on
 *       {@code enableAllocationLimit} / {@code setAllocationCounter} (both
 *       setter entries). Each leg resets first and asserts the composing
 *       guards ({@code SP_SINGLE_CAPABILITY}, {@code SP_NO_ASYNC_THROW})
 *       are undisturbed where required.</li>
 *   <li>Timeout/cancellation of an infinite tail-recursive loop terminates
 *       promptly on interrupt: the loop spins 300 ms with a 50k fuel budget
 *       that legacy accounting would exhaust in milliseconds (proving the
 *       guard elides the decrement while valid), then {@code shutdown}
 *       invalidates and the carrier returns within the join bound.</li>
 *   <li>Charge conformance under the guard: buffered charges stay exactly
 *       visible through {@code getAllocationCounter} both while the guard
 *       holds and after {@code setCurrent} kills it (the store is never
 *       elided; only the atomic/limit slow path is). This is the leg the
 *       task's conformance question demands: eliding the accumulation would
 *       break {@code AllocationChargeCheck.afterSuccessOnly/isolation},
 *       which read without a prior set.</li>
 *   <li>Hot {@code $direct} methods on representative tak / self-tail-loop /
 *       prim-case-dispatch (Case) / nested-compare-branch (treejoin and
 *       rb-tree-map dispatch shapes) fixtures compile to {@code < 325}
 *       {@code code_length} bytes, measured with
 *       {@code ClassFile.of().parse(...)} before (outlining off) and after
 *       (outlining on), with the {@code isSingleFiberUnbounded} guard call
 *       present in looping bodies and {@code Loader.check} clean.</li>
 *   <li>Mounted-capability caching and the {@code pollFlags} summary: a
 *       probe fiber observes a non-null {@code mountedCap} with a zero word
 *       mid-dispatch and a cleared cache after exit; then the full
 *       {@code SchedCheck} (150), {@code AsyncCheck} (110),
 *       {@code LitmusCheck}, {@code AllocationCounterCheck}, and
 *       {@code AllocationChargeCheck} suites run in-process and must pass
 *       100% (any failure throws or exits nonzero).</li>
 * </ul>
 *
 * <p>Order matters: guard legs run first in a fresh JVM (no reset API is
 * needed before the first leg), each later leg resets via the test-only
 * {@link RtsSwitchPoints#resetForTests}, and the suites run last because
 * they spawn fibers and invalidate the guard by design.
 */
public final class Wave19UnboundedSwitchPointAndInlineBudgetCheck {
  private Wave19UnboundedSwitchPointAndInlineBudgetCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok) {
    if (!ok) {
      FAILURES.add(name);
      System.out.println("FAIL " + name);
    } else {
      checks++;
      System.out.println("ok " + name);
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  // ------------------------------------------------------------------ legs

  private static void bootValid() throws Throwable {
    check("w19: valid at boot",
        RtsSwitchPoints.isSingleFiberUnbounded()
            && RtsSwitchPoints.isSingleCapability()
            && RtsSwitchPoints.isNoAsyncThrow());
    check("w19: mh valid at boot",
        (boolean) RtsSwitchPoints.mhSingleFiberUnbounded().invokeExact());
  }

  private static void forkInvalidates() throws Throwable {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Info entry = Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION,
        "w19-root", 0, 0, 0, 0, 0);
    Fiber root = s.newRoot(0, 1000, 64, false, entry, false);
    check("w19: valid with one fiber",
        RtsSwitchPoints.isSingleFiberUnbounded()
            && (boolean) RtsSwitchPoints.mhSingleFiberUnbounded().invokeExact());
    s.newFiber(0);
    check("w19: second spawn invalidates",
        !RtsSwitchPoints.isSingleFiberUnbounded()
            && !(boolean) RtsSwitchPoints.mhSingleFiberUnbounded().invokeExact());
    check("w19: spawn does not disturb composing guards",
        RtsSwitchPoints.isSingleCapability() && RtsSwitchPoints.isNoAsyncThrow());
    check("w19: root still runnable", root.state == FiberState.RUNNING);
  }

  private static void throwToInvalidates() {
    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Info entry = Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION,
        "w19-root", 0, 0, 0, 0, 0);
    Fiber root = s.newRoot(0, 1000, 64, false, entry, false);
    check("w19: valid before throwTo", RtsSwitchPoints.isSingleFiberUnbounded());
    String ack = s.throwTo(root, root, new HsException(HsException.USER, "w19-kill"));
    check("w19: self-throw delivered", "delivered".equals(ack));
    check("w19: throwTo invalidates", !RtsSwitchPoints.isSingleFiberUnbounded());
    check("w19: throwTo kills async guard too", !RtsSwitchPoints.isNoAsyncThrow());
  }

  private static void allocArmingInvalidates() {
    RtsSwitchPoints.resetForTests();
    Fiber f = new Fiber(1000, 1000, false);
    check("w19: valid before setCurrent", RtsSwitchPoints.isSingleFiberUnbounded());
    AllocationCounterOps.setCurrent(f, 100L);
    check("w19: setCurrent invalidates", !RtsSwitchPoints.isSingleFiberUnbounded());

    RtsSwitchPoints.resetForTests();
    Scheduler s = new Scheduler(1);
    Info entry = Info.blockWithFormal(new NeverCode(), 0, Abi.FUNCTION,
        "w19-root", 0, 0, 0, 0, 0);
    Fiber root = s.newRoot(0, 1000, 64, false, entry, false);
    ThreadId self = ThreadId.forFiber(root);
    check("w19: valid before setOther", RtsSwitchPoints.isSingleFiberUnbounded());
    int st = AllocationCounterOps.setOther(root, 7L, self);
    check("w19: setOther self-holder ok", st == Abi.RETURN);
    check("w19: setOther invalidates", !RtsSwitchPoints.isSingleFiberUnbounded());

    RtsSwitchPoints.resetForTests();
    Fiber g = new Fiber(1000, 1000, false);
    check("w19: valid before enableLimit", RtsSwitchPoints.isSingleFiberUnbounded());
    MallocOps.invokeForeign("rts_enableThreadAllocationLimit", "", new Object[] {g});
    check("w19: enableLimit arms", g.allocLimitEnabled);
    check("w19: enableLimit invalidates", !RtsSwitchPoints.isSingleFiberUnbounded());
    MallocOps.invokeForeign("rts_disableThreadAllocationLimit", "", new Object[] {g});
    check("w19: disableLimit clears flag", !g.allocLimitEnabled);
    check("w19: invalidation is one-way", !RtsSwitchPoints.isSingleFiberUnbounded());
  }

  private static void chargeConformanceUnderGuard() {
    // The task's critical conformance leg: charges stay exactly visible
    // through getAllocationCounter both while the guard holds (buffered
    // owner-local accumulation) and after setCurrent kills it (atomic path).
    RtsSwitchPoints.resetForTests();
    Fiber f = new Fiber(1000, 1000, false);
    AllocationCounterOps.enterNurseryBuffering(f);
    check("w19: valid during charge leg", RtsSwitchPoints.isSingleFiberUnbounded());
    AllocationCharge.chargeAfterSuccess(f, 24L);
    AllocationCharge.chargeAfterSuccess(f, 24L);
    AllocationCharge.chargeAfterSuccess(f, 24L);
    check("w19: buffered charges exact under guard",
        AllocationCounterOps.readCurrent(f) == -72L);
    AllocationCounterOps.setCurrent(f, 1000L);
    check("w19: setCurrent kills guard", !RtsSwitchPoints.isSingleFiberUnbounded());
    AllocationCharge.chargeAfterSuccess(f, 24L);
    check("w19: charges exact after guard death",
        AllocationCounterOps.readCurrent(f) == 976L);
    AllocationCounterOps.exitNurseryBuffering(f);
    check("w19: no charge lost at buffer exit",
        AllocationCounterOps.readCurrent(f) == 976L);
  }

  private static final class NeverCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during wave19 check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  // ------------------------------------------------------- compile fixtures

  /** Tak: recursion + prim cases + nested calls (the classic fuel/alloc hot shape). */
  private static Doc takDoc(String module) {
    Ident tak = gid("u", module, "tak");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Ident t = lid("t");
    Ident x1 = lid("x1");
    Ident y1 = lid("y1");
    Ident z1 = lid("z1");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Expr outer = new App(tak, List.of(new VarArg(a), new VarArg(b), new VarArg(c)));
    Expr caseC = new CaseE(new App(tak, List.of(new VarArg(z1), new VarArg(x), new VarArg(y))),
        localBinder(c, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), outer)));
    Expr caseB = new CaseE(new App(tak, List.of(new VarArg(y1), new VarArg(z), new VarArg(x))),
        localBinder(b, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseC)));
    Expr caseA = new CaseE(new App(tak, List.of(new VarArg(x1), new VarArg(y), new VarArg(z))),
        localBinder(a, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr decZ = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(z), new LitArg(intLit("1"))), INT, null),
        localBinder(z1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseA)));
    Expr decY = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(y), new LitArg(intLit("1"))), INT, null),
        localBinder(y1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decZ)));
    Expr decX = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
        localBinder(x1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decY)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(), decX)));
    Bind bind = fun(tak,
        List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), INT, body);
    return docOf(module, List.of(bind), true, Map.of());
  }

  /** Infinite self tail loop: {@code loop x = loop x}. */
  private static Doc loopDoc(String module) {
    Ident loop = gid("u", module, "loop");
    Ident x = lid("x");
    Expr body = new App(loop, List.of(new VarArg(x)));
    Bind bind = fun(loop, List.of(localBinder(x, INT)), INT, body);
    return docOf(module, List.of(bind), true, Map.of());
  }

  /** Prim-case dispatch (Case shape): two-way compare branch with arithmetic. */
  private static Doc caseDispatchDoc(String module) {
    Ident step = gid("u", module, "step");
    Ident k = lid("k");
    Ident v = lid("v");
    Ident a = lid("a");
    Ident t = lid("t");
    Expr litArm = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(k)), INT, null);
    Expr defArm = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(v)), INT, null);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(k), new VarArg(v)), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), litArm),
            new Alt("default", null, null, List.of(), defArm)));
    Bind bind = fun(step,
        List.of(localBinder(k, INT), localBinder(v, INT), localBinder(a, INT)), INT, body);
    return docOf(module, List.of(bind), true, Map.of());
  }

  /**
   * Nested compare-branch (treejoin / rb-tree-map dispatch shape): two
   * levels of prim-case dispatch with arithmetic leaves.
   */
  private static Doc treeJoinDoc(String module) {
    Ident join = gid("u", module, "tjoin");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident z = lid("z");
    Ident t = lid("t");
    Ident u = lid("u");
    Expr leafHi = new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(z)), INT, null);
    Expr inner = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(y), new VarArg(z)), INT, null),
        localBinder(u, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), leafHi),
            new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(y), new VarArg(z)), INT, null))));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), inner),
            new Alt("default", null, null, List.of(),
                new OpE(primop("-#"), List.of(new VarArg(z), new VarArg(x)), INT, null))));
    Bind bind = fun(join,
        List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), INT, body);
    return docOf(module, List.of(bind), true, Map.of());
  }

  private static int directBytes(byte[] classBytes, String method) {
    ClassModel cm = ClassFile.of().parse(classBytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals(method)) {
        if (m.code().isEmpty()
            || !(m.code().get() instanceof CodeAttribute attr)) {
          throw new IllegalStateException("no measurable code: " + method);
        }
        return attr.codeLength();
      }
    }
    throw new IllegalStateException("no such method: " + method);
  }

  private static List<String> directMethods(byte[] classBytes) {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.contains("$direct")) {
        out.add(name);
      }
    }
    return out;
  }

  private static boolean methodHasInvoke(byte[] classBytes, String method,
      String owner, String name) {
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      if (!m.methodName().stringValue().equals(method) || m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean hasHelper(byte[] classBytes, String prefix) {
    for (MethodModel m : ClassFile.of().parse(classBytes).methods()) {
      if (m.methodName().stringValue().startsWith(prefix)) {
        return true;
      }
    }
    return false;
  }

  private record Budget(String fixture, String method, int before, int after) {}

  private static final List<Budget> BUDGETS = new ArrayList<>();

  private static void budgetFixture(String tag, Doc doc) throws Exception {
    System.setProperty(Codegen.OUTLINE_COLD_TAILS_PROPERTY, "false");
    Compiled plain;
    try {
      plain = compileDoc(doc);
    } finally {
      System.clearProperty(Codegen.OUTLINE_COLD_TAILS_PROPERTY);
    }
    Compiled outlined = compileDoc(doc);
    for (String direct : directMethods(outlined.bytes())) {
      int before = directBytes(plain.bytes(), direct);
      int after = directBytes(outlined.bytes(), direct);
      BUDGETS.add(new Budget(tag, direct, before, after));
      System.out.println(
          "w19-budget " + tag + " " + direct + " before=" + before + " after=" + after);
      check("w19: " + tag + " " + direct + " < 325B", after < 325);
      check("w19: " + tag + " " + direct + " outlined<=plain", after <= before);
    }
    check("w19: " + tag + " has $direct", !directMethods(outlined.bytes()).isEmpty());
    check("w19: " + tag + " Loader.check clean",
        loaderClean(outlined.cg.className, outlined.bytes()));
  }

  private static boolean loaderClean(String className, byte[] bytes) {
    try {
      Loader.check(className, className, bytes);
      return true;
    } catch (Loader.Rejected rej) {
      System.out.println("FAIL loader: " + rej);
      return false;
    }
  }

  private static void inlineBudgets() throws Exception {
    BUDGETS.clear();
    budgetFixture("tak", takDoc("Tak"));
    budgetFixture("loop", loopDoc("Loop"));
    budgetFixture("case-step", caseDispatchDoc("CaseStep"));
    budgetFixture("treejoin", treeJoinDoc("TreeJoin"));
    // The fuel-skip guard must be present in looping $direct bodies. The
    // self-tail loop is the hard requirement (its backedge provably polls);
    // tak's $direct body is checked opportunistically (its hot path may be
    // straight-line calls with no intra-method backedge).
    Compiled tak = compileDoc(takDoc("TakGuard"));
    Compiled loop = compileDoc(loopDoc("LoopGuard"));
    boolean loopGuard = false;
    for (String direct : directMethods(loop.bytes())) {
      boolean has = methodHasInvoke(loop.bytes(), direct,
          "ghcjvm/rts/Info", "isSingleFiberUnbounded");
      System.out.println("w19-guard Loop " + direct + " guard=" + has);
      loopGuard |= has;
    }
    check("w19: loop $direct carries the unbounded guard", loopGuard);
    boolean takGuard = false;
    for (String direct : directMethods(tak.bytes())) {
      takGuard |= methodHasInvoke(tak.bytes(), direct,
          "ghcjvm/rts/Info", "isSingleFiberUnbounded");
    }
    System.out.println("w19-guard Tak any=" + takGuard);
    check("w19: outlining engaged somewhere",
        hasHelper(tak.bytes(), "slowPushRet$")
            || hasHelper(tak.bytes(), "slowBounce$"));
  }

  /** Child loader that can define one scratch probe class. */
  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader(ClassLoader parent) {
      super(parent);
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /**
   * Wave 19 integration pin: every minted outliner helper must link under
   * HotSpot verification. A refs-bearing {@code pushRet} helper once emitted
   * an unresolvable {@code pushR} descriptor that downstream class-load
   * verification refused, while no fixture executed the helper (lazy
   * resolution hid it here). Mint one helper per kind/shape, define the
   * scratch class, and force initialization: any linkage failure fails
   * this leg (no Leyden toolchain needed).
   */
  private static void outlinedHelpersLink() throws Exception {
    HotMethodOutliner o = new HotMethodOutliner();
    o.pushRetHelper(0, 1);
    o.pushRetHelper(2, 1);
    o.bounceHelper(1, 1);
    byte[] probe = ClassFile.of().build(ClassDesc.of("W19OutlinedProbe"),
        clb -> o.emitHelpers(clb));
    Class<?> defined = new ProbeLoader(
        Wave19UnboundedSwitchPointAndInlineBudgetCheck.class.getClassLoader())
        .define(probe);
    check("w19: outlined helpers defined", defined != null);
    boolean linked;
    try {
      Class.forName(defined.getName(), true, defined.getClassLoader());
      linked = true;
    } catch (LinkageError e) {
      System.out.println("FAIL outlined helper linkage: " + e);
      linked = false;
    }
    check("w19: outlined helpers link under verification", linked);
  }

  // ------------------------------------------------------- interrupt leg

  /**
   * An infinite tail-recursive loop spins 300 ms on a 50k fuel budget that
   * legacy accounting would exhaust in milliseconds (proving the guard
   * elides the decrement while valid), then {@code Scheduler.shutdown}
   * invalidates the guard and the carrier returns promptly.
   */
  private static void interruptTerminatesLoop() throws Exception {
    RtsSwitchPoints.resetForTests();
    Compiled loop = compileDoc(loopDoc("LoopRun"));
    check("w19: loop Loader.check clean",
        loaderClean(loop.cg.className, loop.bytes()));
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(loop.cg.className + ".class", loop.bytes());
    files.put(loop.cg.className + ".link.json", loop.cg.manifest(loop.order()).getBytes(
        java.nio.charset.StandardCharsets.UTF_8));
    Info entry = new Linker(files).link("LoopRun", "loop", 1,
        List.of("int"), List.of("int"));
    Scheduler s = new Scheduler(1);
    Fiber root = s.newRoot(0, 50_000L, 64, false, entry, false);
    root.writeHandoffWord(0, 0L);
    check("w19: valid before spinning", RtsSwitchPoints.isSingleFiberUnbounded());
    int[] status = {Integer.MIN_VALUE};
    Thread carrier = new Thread(() -> {
      status[0] = Dispatcher.run(root);
    }, "w19-loop-carrier");
    carrier.setDaemon(true);
    carrier.start();
    carrier.join(300L);
    check("w19: unbounded loop still spinning (fuel elided)", carrier.isAlive());
    check("w19: guard held while spinning", RtsSwitchPoints.isSingleFiberUnbounded());
    s.shutdown();
    check("w19: shutdown invalidates", !RtsSwitchPoints.isSingleFiberUnbounded());
    carrier.join(30_000L);
    check("w19: interrupt terminates the loop promptly", !carrier.isAlive());
    if (!carrier.isAlive()) {
      check("w19: carrier yielded after interrupt", status[0] == Abi.YIELD);
      check("w19: shutdown settled the fiber", root.state == FiberState.DONE);
    }
  }

  // --------------------------------------------- mountedCap / pollFlags leg

  private static final class MountProbe extends Code {
    static volatile boolean sawMounted;
    static volatile int sawFlags;

    @Override
    public int run(int label, Fiber f) {
      sawMounted = f.mountedCap != null;
      sawFlags = f.pollFlags;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static void mountedCapAndPollFlags() {
    RtsSwitchPoints.resetForTests();
    MountProbe.sawMounted = false;
    MountProbe.sawFlags = -1;
    Scheduler s = new Scheduler(1);
    Info entry = Info.blockWithFormal(new MountProbe(), 0, Abi.FUNCTION,
        "w19-probe", 0, 0, 0, 0, 0);
    Fiber root = s.newRoot(0, 1000, 64, false, entry, false);
    check("w19: unmounted before dispatch", root.mountedCap == null);
    int st = Dispatcher.run(root);
    check("w19: probe ran to DONE", st == Abi.DONE);
    check("w19: mounted mid-dispatch", MountProbe.sawMounted);
    check("w19: poll word zero at rest", MountProbe.sawFlags == 0);
    check("w19: unmounted after dispatch", root.mountedCap == null);
    check("w19: single fiber keeps guard", RtsSwitchPoints.isSingleFiberUnbounded());
  }

  // ------------------------------------------------------------- suites

  private static void runSuite(String cls) {
    try {
      Class<?> c = Class.forName(cls);
      java.lang.reflect.Method m = c.getMethod("main", String[].class);
      m.invoke(null, (Object) new String[0]);
      check("w19: suite " + cls + " 100% pass", true);
    } catch (java.lang.reflect.InvocationTargetException e) {
      Throwable cause = e.getCause() == null ? e : e.getCause();
      System.out.println("FAIL suite " + cls + ": " + cause);
      check("w19: suite " + cls + " 100% pass", false);
    } catch (Throwable t) {
      System.out.println("FAIL suite " + cls + ": " + t);
      check("w19: suite " + cls + " 100% pass", false);
    }
  }

  private static void fullSuites() {
    // Run last: these spawn fibers and invalidate the guard by design.
    // In-process invocation is exact: every suite throws or exits nonzero
    // on any failure, so reaching the next line means 100% pass.
    runSuite("ghcjvm.rts.SchedCheck");
    runSuite("ghcjvm.rts.AsyncCheck");
    runSuite("ghcjvm.rts.LitmusCheck");
    runSuite("ghcjvm.rts.AllocationCounterCheck");
    runSuite("ghcjvm.rts.AllocationChargeCheck");
  }

  // ------------------------------------------------------------------ main

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      bootValid();
      forkInvalidates();
      throwToInvalidates();
      allocArmingInvalidates();
      chargeConformanceUnderGuard();
      interruptTerminatesLoop();
      inlineBudgets();
      outlinedHelpersLink();
      mountedCapAndPollFlags();
      fullSuites();
    } catch (Throwable t) {
      FAILURES.add("harness-throw: " + t);
      System.out.println("FAIL harness: " + t);
      t.printStackTrace(System.out);
    }
    System.out.println("wave19-unbounded-switchpoint-inline-budget "
        + checks + " ok, " + FAILURES.size() + " failed");
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }
}
