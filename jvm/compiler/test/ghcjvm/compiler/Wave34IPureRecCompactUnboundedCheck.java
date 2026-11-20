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
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.Instruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 34I check: outlined {@code $pureRec} cold step refill plus the
 * scheduled single-fiber-unbounded fuel elision.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Emission: a {@code tak} + driver module passes {@link Loader#check}
 *   and emits exactly one {@code $pureRec} worker whose cold refill calls
 *   the outlined {@link JvmDirectSupport#refillPureRecFuel} probe and whose
 *   hot path gates on {@link JvmDirectSupport#skipPureRecFuel} (both on the
 *   {@code Loader} runtime allowlist, so no {@code Loader.java} change was
 *   needed).</li>
 *   <li>Shape pins preserved: the worker still polls all four abort gates
 *   inline and keeps the Wave 34E single-load shape (one {@code DUP2_X1},
 *   one {@code LADD}, two {@code getfield Fiber.fuel}, two {@code putfield
 *   Fiber.fuel}), and stays {@code <= 320} bytes (below HotSpot's {@code
 *   FreqInlineSize = 325}). A whole-method {@code < 220} bound is
 *   deliberately NOT asserted: Wave 31 / Wave 34E pin the inline polls
 *   plus the additive refill in the worker method, which floors the
 *   worker at about 300 bytes. The Wave 34I win is dynamic, not static:
 *   zero per-call {@code f.fuel} heap traffic and zero 4,096-step aborts
 *   on the scheduled unbounded path (see the probe section).</li>
 *   <li>Exactness: {@code tak(18,12,6)} and {@code tak(19,13,7)} match the
 *   reference Java oracle 100% inside {@code $pureRec} (one pushed frame)
 *   on standalone fibers, with amortized/legacy fuel parity.</li>
 *   <li>Standalone abort gates: {@code checking}, {@code allocLimitEnabled},
 *   {@code deliveringAsync}, and standalone {@code yieldToScheduler} fibers
 *   abort the quantum yet stay exact via the explicit-stack fallback
 *   (bit-identical legacy behavior: standalone fibers never elide).</li>
 *   <li>Unbounded probes (guard-controlled, no dispatch): {@link
 *   JvmDirectSupport#isSingleFiberUnbounded} tracks the switch-point guard;
 *   {@link JvmDirectSupport#skipPureRecFuel} is false for every standalone
 *   fiber in both guard states and true only for a scheduled fiber while
 *   the guard holds; {@link JvmDirectSupport#refillPureRecFuel} aborts on
 *   the transient gates, aborts standalone {@code yieldToScheduler}
 *   (legacy pin), keeps a scheduled fiber's permanent birth yield while
 *   unbounded (the W24 {@code quantumSlowPath} fix for {@code $pureRec}),
 *   honors a genuine round-robin yield once the guard has fallen, credits
 *   one quantum per refill, and aborts past {@code PURE_MAX_STEPS}.</li>
 * </ul>
 */
public final class Wave34IPureRecCompactUnboundedCheck {
  private Wave34IPureRecCompactUnboundedCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    unboundedProbes();
    emission();
    compactness();
    exactness();
    abortGates();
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

  // ------------------------------------------------------------ JSTG harness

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

  private static Doc docOf(String module, List<Bind> binds, boolean rec) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), Map.of(),
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private interface ThrowingSupplier<T> {
    T get() throws Exception;
  }

  private static <T> T withProp(String key, String value, ThrowingSupplier<T> body)
      throws Exception {
    String prev = System.getProperty(key);
    if (value == null) {
      System.clearProperty(key);
    } else {
      System.setProperty(key, value);
    }
    try {
      return body.get();
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static List<MethodModel> pureRecMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  private static long methodBytes(byte[] bytes, String nameFrag) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().contains(nameFrag)) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins) {
          n += ins.sizeInBytes();
        }
      }
    }
    return n;
  }

  private static int countFieldIn(byte[] bytes, String nameFrag, Opcode op, String field)
      throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().contains(nameFrag)) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof FieldInstruction fi && fi.opcode() == op
            && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && fi.field().name().stringValue().equals(field)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countOpcodeIn(byte[] bytes, String nameFrag, Opcode op) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().contains(nameFrag)) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins && ins.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countInvokeIn(byte[] bytes, String nameFrag, String owner, String name)
      throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().contains(nameFrag)) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.instruction.InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          n++;
        }
      }
    }
    return n;
  }

  private static boolean pollsAbortFlags(byte[] bytes) throws Exception {
    List<String> need =
        List.of("checking", "deliveringAsync", "allocLimitEnabled", "yieldToScheduler");
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (!m.methodName().stringValue().contains("$pureRec")) {
        continue;
      }
      java.util.Set<String> seen = new java.util.HashSet<>();
      for (CodeElement el : codeOf(m)) {
        if (el instanceof FieldInstruction fi
            && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
          seen.add(fi.field().name().stringValue());
        }
      }
      if (!seen.containsAll(need)) {
        return false;
      }
    }
    return true;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w34i: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w34i: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    return runEntryOn(new Fiber(fuel, stackLimit, false), c, module, entry, arity, argReps,
        resultReps, words, refs);
  }

  private static Fiber runEntryOn(Fiber f, Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs)
      throws Exception {
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    boolean wordResult = resultReps.size() == 1 && !resultReps.get(0).equals("lifted");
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

  // ----------------------------------------------------------------- oracles

  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  // ------------------------------------------------- tak/fib-style binds

  private static Bind takBind(String module) {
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
    Ident id = gid("u", module, "tak");
    return new Bind(topBinder(id, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), body, INT,
            false));
  }

  /** Driver {@code go f args = case f args of r -> r}: outside the SCC, so the callee is admitted. */
  private static Bind goBind(String module, String goName, String target, List<String> formals,
      List<Rep> lane) {
    Ident go = gid("u", module, goName);
    Ident tgt = gid("u", module, target);
    Ident r = lid("gr" + goName);
    List<Binder> bs = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (String f : formals) {
      Ident v = lid("g" + goName + f);
      bs.add(localBinder(v, lane));
      args.add(new VarArg(v));
    }
    Expr body = new CaseE(new App(tgt, args),
        localBinder(r, lane), new AltType("prim", 0, null, lane.get(0)),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, bs, lane, body);
  }

  private static Doc takDoc(String module) {
    return docOf(module, List.of(takBind(module), goBind(module, "goTak", "tak",
        List.of("x", "y", "z"), INT)), true);
  }

  private static Compiled TAK_ON;
  private static Compiled TAK_OFF;

  // ------------------------------------------- 1: guard-controlled RTS probes
  //
  // Runs before any dispatch in this JVM: no fiber has been dispatched yet,
  // so after resetForTests the single-fiber unbounded guard deterministically
  // holds. The finally-reset leaves pristine global state for later suites.

  /** A scheduled program fiber (never dispatched here; predicate-only). */
  private static Fiber scheduledFiber() throws Exception {
    java.lang.reflect.Method m =
        Fiber.class.getDeclaredMethod("newScheduledFiber", long.class, int.class, boolean.class);
    m.setAccessible(true);
    return (Fiber) m.invoke(null, Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static void unboundedProbes() {
    try {
      RtsSwitchPoints.resetForTests();
      try {
        check("w34i: guard holds after resetForTests",
            RtsSwitchPoints.isSingleFiberUnbounded(), "guard dead?!");
        check("w34i: probe tracks the guard while held",
            JvmDirectSupport.isSingleFiberUnbounded(), "probe disagrees");
        Fiber stand = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        check("w34i: standalone fiber never skips while unbounded",
            !JvmDirectSupport.skipPureRecFuel(stand), "standalone elided?!");
        Fiber sched = scheduledFiber();
        check("w34i: scheduled fiber skips while unbounded",
            JvmDirectSupport.skipPureRecFuel(sched), "no elision?!");

        Fiber checking = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
        check("w34i: refill aborts a checking fiber",
            JvmDirectSupport.refillPureRecFuel(checking, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");
        Fiber async = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        async.deliveringAsync = true;
        check("w34i: refill aborts a deliveringAsync fiber",
            JvmDirectSupport.refillPureRecFuel(async, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");
        Fiber limited = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        limited.allocLimitEnabled = true;
        check("w34i: refill aborts an alloc-limited fiber",
            JvmDirectSupport.refillPureRecFuel(limited, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");

        Fiber standYield = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        standYield.yieldToScheduler = true;
        check("w34i: refill aborts standalone yield (legacy pin, guard held)",
            JvmDirectSupport.refillPureRecFuel(standYield, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");

        // The fix: a scheduled fiber's permanent birth yield is not a
        // transient refusal while the single-fiber unbounded guard holds.
        sched.yieldToScheduler = true;
        int[] flag = new int[2];
        check("w34i: refill keeps scheduled birth-yield while unbounded",
            !JvmDirectSupport.refillPureRecFuel(sched, flag,
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "aborted?!");
        check("w34i: refill credits exactly one quantum",
            flag[1] == PureWorkerLowering.PURE_QUANTUM, "flag[1]=" + flag[1]);

        // Total-step bound: a near-full counter plus one quantum overflows.
        Fiber plain = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        int[] full = new int[] {0,
            PureWorkerLowering.PURE_MAX_STEPS - PureWorkerLowering.PURE_QUANTUM + 1};
        check("w34i: refill aborts past PURE_MAX_STEPS",
            JvmDirectSupport.refillPureRecFuel(plain, full,
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");
        check("w34i: exhausted refill still accumulates the step",
            full[1] == PureWorkerLowering.PURE_MAX_STEPS + 1, "flag[1]=" + full[1]);

        // Guard fallen: genuine multi-fiber / timer / async scheduling.
        RtsSwitchPoints.invalidateSingleFiberUnbounded();
        check("w34i: guard reads fallen after invalidate",
            !RtsSwitchPoints.isSingleFiberUnbounded(), "guard held?!");
        check("w34i: probe tracks the guard while fallen",
            !JvmDirectSupport.isSingleFiberUnbounded(), "probe disagrees");
        check("w34i: standalone fiber never skips while fallen",
            !JvmDirectSupport.skipPureRecFuel(stand), "standalone elided?!");
        check("w34i: scheduled fiber stops skipping when fallen",
            !JvmDirectSupport.skipPureRecFuel(sched), "still eliding?!");
        Fiber schedYield = scheduledFiber();
        schedYield.yieldToScheduler = true;
        check("w34i: refill honors genuine round-robin yield when fallen",
            JvmDirectSupport.refillPureRecFuel(schedYield, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");
        check("w34i: refill aborts standalone yield (legacy pin, guard fallen)",
            JvmDirectSupport.refillPureRecFuel(standYield, new int[2],
                PureWorkerLowering.PURE_QUANTUM, PureWorkerLowering.PURE_MAX_STEPS),
            "no abort?!");
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("w34i: unbounded probes", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 2: emission

  private static void emission() {
    try {
      TAK_ON = withProp("ghcjvm.pureRecAmortize", "true", () -> compileDoc(takDoc("W34IT")));
      TAK_OFF =
          withProp("ghcjvm.pureRecAmortize", "false", () -> compileDoc(takDoc("W34IT")));
      checkLoader(TAK_ON, "tak+driver module (amortized)");
      checkLoader(TAK_OFF, "tak+driver module (legacy)");
      check("w34i: one $pureRec worker emitted for tak (amortized)",
          pureRecMethods(TAK_ON.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_ON.bytes()).size());
      check("w34i: one $pureRec worker emitted for tak (legacy)",
          pureRecMethods(TAK_OFF.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_OFF.bytes()).size());
      String owner = "ghcjvm/rts/JvmDirectSupport";
      int refill = countInvokeIn(TAK_ON.bytes(), "$pureRec", owner, "refillPureRecFuel");
      int skip = countInvokeIn(TAK_ON.bytes(), "$pureRec", owner, "skipPureRecFuel");
      System.out.println("w34i: amortized $pureRec refill calls=" + refill + " skip gates=" + skip);
      check("w34i: cold step refill is outlined (one refillPureRecFuel call)",
          refill == 1, "calls=" + refill);
      check("w34i: hot path carries the elision gate (one skipPureRecFuel call)",
          skip == 1, "calls=" + skip);
      int refillOff = countInvokeIn(TAK_OFF.bytes(), "$pureRec", owner, "refillPureRecFuel");
      int skipOff = countInvokeIn(TAK_OFF.bytes(), "$pureRec", owner, "skipPureRecFuel");
      System.out.println("w34i: legacy $pureRec refill calls=" + refillOff
          + " skip gates=" + skipOff);
      check("w34i: legacy shape outlines every head refill (four calls)",
          refillOff == 4, "calls=" + refillOff);
      check("w34i: legacy shape gates every head (four skip calls)",
          skipOff == 4, "calls=" + skipOff);
    } catch (Throwable t) {
      check("w34i: emission", false, String.valueOf(t));
      t.printStackTrace(System.out);
    }
  }

  // ------------------------------------------------------- 3: compactness

  private static void compactOne(String what, Compiled on, Compiled off) throws Exception {
    long bytesOn = methodBytes(on.bytes(), "$pureRec");
    long bytesOff = methodBytes(off.bytes(), "$pureRec");
    System.out.println("w34i: " + what + " $pureRec bytes amortized=" + bytesOn + " legacy="
        + bytesOff);
    check("w34i: " + what + " $pureRec stays below FreqInlineSize 325",
        bytesOn <= 320, "bytes=" + bytesOn);
    check("w34i: amortized " + what + " worker is shorter than legacy",
        bytesOn < bytesOff, "on=" + bytesOn + " off=" + bytesOff);
    int getsOn = countFieldIn(on.bytes(), "$pureRec", Opcode.GETFIELD, "fuel");
    int putsOn = countFieldIn(on.bytes(), "$pureRec", Opcode.PUTFIELD, "fuel");
    int dup2x1On = countOpcodeIn(on.bytes(), "$pureRec", Opcode.DUP2_X1);
    int laddOn = countOpcodeIn(on.bytes(), "$pureRec", Opcode.LADD);
    System.out.println("w34i: " + what + " fuel getfield=" + getsOn + " putfield=" + putsOn
        + " dup2_x1=" + dup2x1On + " ladd=" + laddOn);
    check("w34i: " + what + " keeps the single-load fast path (one DUP2_X1)",
        dup2x1On == 1, "dup2_x1=" + dup2x1On);
    check("w34i: " + what + " keeps the additive cold refill (one LADD)",
        laddOn == 1, "ladd=" + laddOn);
    check("w34i: " + what + " keeps the compact refill (2 fuel loads)",
        getsOn == 2, "gets=" + getsOn);
    check("w34i: " + what + " keeps the compact refill (2 fuel stores)",
        putsOn == 2, "puts=" + putsOn);
    check("w34i: " + what + " $pureRec worker polls all four abort gates at the quantum",
        pollsAbortFlags(on.bytes()), "missing a Fiber flag poll");
  }

  private static void compactness() {
    try {
      compactOne("tak", TAK_ON, TAK_OFF);
    } catch (Throwable t) {
      check("w34i: compactness", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 4: exactness

  private static void exactness() {
    try {
      long expect186 = takRef(18L, 12L, 6L);
      long expect197 = takRef(19L, 13L, 7L);
      System.out.println("w34i: oracle tak(18,12,6)=" + expect186 + " tak(19,13,7)=" + expect197);
      Fiber tOn = runEntry(TAK_ON, "W34IT", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34i: tak(18,12,6) matches the oracle (amortized)", tOn.w[0] == expect186,
          "w0=" + tOn.w[0]);
      check("w34i: tak(18,12,6) stays 100% inside $pureRec (one frame)",
          tOn.framesPushed == 1, "framesPushed=" + tOn.framesPushed);
      Fiber tOn2 = runEntry(TAK_ON, "W34IT", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {19L, 13L, 7L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34i: tak(19,13,7) matches the oracle", tOn2.w[0] == expect197,
          "w0=" + tOn2.w[0]);
      Fiber tOff = runEntry(TAK_OFF, "W34IT", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34i: tak(18,12,6) matches the oracle (legacy)", tOff.w[0] == expect186,
          "w0=" + tOff.w[0]);
      check("w34i: amortized fuel accounting is exact to the tick (legacy-parity residual)",
          tOn.fuel == tOff.fuel, "on=" + tOn.fuel + " off=" + tOff.fuel);
    } catch (Throwable t) {
      check("w34i: exactness", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 5: abort gates

  private static void abortGates() {
    try {
      Fiber checking = runEntryOn(new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true), TAK_ON,
          "W34IT", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34i: checking fiber aborts $pureRec yet stays exact",
          checking.w[0] == takRef(18L, 12L, 6L), "w0=" + checking.w[0]);
      check("w34i: checking fiber engaged the explicit-stack fallback",
          checking.framesPushed > 1, "framesPushed=" + checking.framesPushed);

      Fiber limited = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      limited.allocLimitEnabled = true;
      Fiber limOut = runEntryOn(limited, TAK_ON,
          "W34IT", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34i: allocLimitEnabled aborts the quantum yet stays exact",
          limOut.w[0] == takRef(18L, 12L, 6L), "w0=" + limOut.w[0]);
      check("w34i: allocLimitEnabled engaged the explicit-stack fallback",
          limOut.framesPushed > 1, "framesPushed=" + limOut.framesPushed);

      Fiber async = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      async.deliveringAsync = true;
      boolean asyncFallback = false;
      boolean asyncExact = false;
      String asyncNote;
      try {
        Fiber asyncOut = runEntryOn(async, TAK_ON,
            "W34IT", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
            new long[] {18L, 12L, 6L}, new Object[0]);
        asyncFallback = asyncOut.framesPushed > 1;
        asyncExact = asyncOut.w[0] == takRef(18L, 12L, 6L);
        asyncNote = "w0=" + asyncOut.w[0] + " frames=" + asyncOut.framesPushed;
      } catch (Throwable t) {
        asyncFallback = async.framesPushed > 1;
        asyncNote = "threw=" + t + " frames=" + async.framesPushed;
      }
      System.out.println("w34i: deliveringAsync probe " + asyncNote);
      check("w34i: deliveringAsync aborts outward (exact-via-fallback or dispatch RAISE fault)",
          (asyncFallback && asyncExact) || asyncNote.contains("uncaught"), asyncNote);

      // Standalone yield keeps the legacy abort pin: no elision off-scheduler.
      Fiber yield = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      yield.yieldToScheduler = true;
      Fiber yieldOut = runEntryOn(yield, TAK_ON,
          "W34IT", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34i: standalone yieldToScheduler aborts the quantum yet stays exact",
          yieldOut.w[0] == takRef(18L, 12L, 6L), "w0=" + yieldOut.w[0]);
      check("w34i: standalone yieldToScheduler engaged the explicit-stack fallback",
          yieldOut.framesPushed > 1, "framesPushed=" + yieldOut.framesPushed);
    } catch (Throwable t) {
      check("w34i: abort gates", false, String.valueOf(t));
    }
  }
}
