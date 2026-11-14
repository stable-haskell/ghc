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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AllocationCounterOps;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 21-5 check (TODO lines 138-140): loop-invariant dictionary
 * specialization in {@code $pureRec}, binary-call {@code $pureRec} guard
 * amortization, and strict accumulator list-comprehension {@code sum}
 * fusion.
 *
 * <ul>
 *   <li>Binary {@code $pureRec}: a {@code fib} worker with sibling recursive
 *   calls ({@code fib(n-1)} + {@code fib(n-2)}) emits one shared depth guard
 *   instead of one per sibling (measured by {@code IFLE} count and method
 *   bytes, A/B via {@code -Dghcjvm.pureRecAmortize}), while {@code fib(35)},
 *   {@code fuel = 1} (root eager path), quantum-churned runs, and depth
 *   exhaustion past {@code MAX_PURE_DEPTH = 64} stay exactly equal to the
 *   oracle and to the unfused build.</li>
 *   <li>Loop-invariant references: a {@code go dict box n} worker threading
 *   an unchanged dictionary is admitted to {@code $pureRec}, skips the
 *   self-tail register shuffle for the invariant slot (A/B via {@code
 *   -Dghcjvm.pureRecInvariantElide}), classifies {@code {dict}} via
 *   {@code loopInvariantRefParams}, and stays exact across worker, eager,
 *   and abort paths. A captured (free-variable) dictionary keeps the eager
 *   path (fail-closed). A mutually-recursive pair with an invariant dict
 *   admits one {@code scc$} supermethod whose transitions emit no {@code
 *   ASTORE} for the invariant ref slot.</li>
 *   <li>Comprehension {@code sum} fusion: a local non-escaping producer
 *   (filter and map shapes) consumed solely by a strict {@code foldl' (+#)}
 *   loop fuses to one unboxed accumulator loop: the fused build charges
 *   zero Haskell bytes for the sum run and allocates a bounded constant
 *   factor less thread memory, while escaping lists, non-total elements,
 *   and unknown constructors refuse (input unchanged) and the kill switch
 *   restores the legacy spine.</li>
 * </ul>
 */
public final class Wave21PureDictAndBinaryRecCheck {
  private Wave21PureDictAndBinaryRecCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      binary();
    } catch (Throwable t) {
      check("w21: binary section runs", false, String.valueOf(t));
    }
    try {
      dict();
    } catch (Throwable t) {
      check("w21: dict section runs", false, String.valueOf(t));
    }
    try {
      fusion();
    } catch (Throwable t) {
      check("w21: fusion section runs", false, String.valueOf(t));
    }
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
    return docOf(module, binds, rec, Map.of());
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  /** Count one opcode across every method of the class. */
  private static int countOpcode(byte[] bytes, Opcode op) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof Instruction ins && ins.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  /** Count one opcode inside the named method only. */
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

  /** Total code bytes of the named method. */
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w21: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w21: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  /** Run to completion across scheduler-quantum yields. */
  private static void runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          "expected DONE, got " + status + " fault=" + f.faultMessage());
    }
  }

  private static Fiber runLinked(Info info,
      List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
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

  private static Fiber runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    return runLinked(linkEntry(c, module, entry, arity, argReps, resultReps),
        resultReps, words, refs, fuel, stackLimit);
  }

  private static long threadAllocatedBytes(Runnable body) {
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

  /** Run {@code body} with one system property forced, restoring it after. */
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

  private interface ThrowingSupplier<T> {
    T get() throws Exception;
  }

  // ------------------------------------------------------------- fib oracle

  private static long fibRef(long n) {
    long a = 0;
    long b = 1;
    for (long i = 0; i < n; i++) {
      long t = a + b;
      a = b;
      b = t;
    }
    return a;
  }

  private static Bind fibBind(String module) {
    Ident fib = gid("u", module, "fib");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident n2 = lid("n2");
    Ident a = lid("a");
    Ident b = lid("b");
    Expr sum = new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null);
    Expr caseB = new CaseE(new App(fib, List.of(new VarArg(n2))),
        localBinder(b, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), sum)));
    Expr decN2 = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("2"))), INT, null),
        localBinder(n2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr caseA = new CaseE(new App(fib, List.of(new VarArg(n1))),
        localBinder(a, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decN2)));
    Expr decN1 = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseA)));
    Expr body = new CaseE(
        new OpE(primop("<#"), List.of(new VarArg(n), new LitArg(intLit("2"))), INT, null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), decN1)));
    return new Bind(topBinder(fib, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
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

  private static Doc fibDoc(String module) {
    return docOf(module, List.of(fibBind(module), goBind(module, "goFib", "fib",
        List.of("n"), INT)), true);
  }

  // ------------------------------------------------------- 1: binary guards

  private static void binary() throws Exception {
    Compiled on = withProp("ghcjvm.pureRecAmortize", "true", () -> compileDoc(fibDoc("W21B")));
    Compiled off =
        withProp("ghcjvm.pureRecAmortize", "false", () -> compileDoc(fibDoc("W21B")));
    checkLoader(on, "fib module (amortized)");
    checkLoader(off, "fib module (legacy guards)");
    check("w21: one $pureRec worker emitted (amortized)", pureRecMethods(on.bytes()).size() == 1,
        "n=" + pureRecMethods(on.bytes()).size());
    check("w21: one $pureRec worker emitted (legacy)", pureRecMethods(off.bytes()).size() == 1,
        "n=" + pureRecMethods(off.bytes()).size());
    // The second sibling depth check is provably redundant: one IFLE guard
    // covers fib(n-1) and fib(n-2). fib uses <# (IFLT), never IFLE, so the
    // IFLE count in $pureRec is exactly the depth-guard count.
    int ifleOn = countOpcodeIn(on.bytes(), "$pureRec", Opcode.IFLE);
    int ifleOff = countOpcodeIn(off.bytes(), "$pureRec", Opcode.IFLE);
    check("w21: legacy worker checks depth per sibling call", ifleOff == 2,
        "ifle=" + ifleOff);
    check("w21: amortized worker shares one depth guard", ifleOn == 1, "ifle=" + ifleOn);
    long bytesOn = methodBytes(on.bytes(), "$pureRec");
    long bytesOff = methodBytes(off.bytes(), "$pureRec");
    check("w21: amortized hot path is shorter", bytesOn < bytesOff,
        "on=" + bytesOn + " off=" + bytesOff);
    System.out.println(
        "w21: fib $pureRec bytes on=" + bytesOn + " off=" + bytesOff + " ifle on=" + ifleOn
            + " off=" + ifleOff);
    // Exactness across every execution mode, both guard shapes.
    long expect35 = fibRef(35L);
    check("w21: oracle pins fib(35)", expect35 == 9227465L, "oracle=" + expect35);
    for (String mode : List.of("amortized", "legacy")) {
      Compiled c = mode.equals("amortized") ? on : off;
      Fiber f35 = runEntry(c, "W21B", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {35L}, new Object[] {}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w21: fib(35) is exact (" + mode + ")", f35.w[0] == expect35, "w0=" + f35.w[0]);
      // fuel = 1: the root callsite is below PURE_MIN_FUEL, so the eager
      // explicit-stack path runs; still exact.
      Fiber f1 = runEntry(c, "W21B", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {30L}, new Object[] {}, 1L, 1 << 20);
      check("w21: fib(30) fuel=1 eager fallback is exact (" + mode + ")",
          f1.w[0] == fibRef(30L), "w0=" + f1.w[0]);
      // Quantum churn: tiny fiber fuel forces repeated quantum replenish
      // polls inside the worker.
      Fiber fq = runEntry(c, "W21B", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {25L}, new Object[] {}, 4096L + 10L, 1 << 20);
      check("w21: fib(25) quantum-churn run is exact (" + mode + ")",
          fq.w[0] == fibRef(25L), "w0=" + fq.w[0]);
    }
    // Abort gates stay exact: a checking fiber bails out of speculation at
    // once and finishes on the explicit stack.
    for (String mode : List.of("amortized", "legacy")) {
      Compiled c = mode.equals("amortized") ? on : off;
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
      Info info = linkEntry(c, "W21B", "goFib", 1, List.of("int"), List.of("int"));
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 25L;
      f.next = info;
      runToDone(f);
      check("w21: checking-fiber fib(25) is exact (" + mode + ")",
          f.w[0] == fibRef(25L), "w0=" + f.w[0]);
    }
    // MAX_PURE_DEPTH bounce: a deep countdown exhausts the depth countdown
    // and finishes exactly via the explicit-stack fallback in both modes.
    Compiled downOn =
        withProp("ghcjvm.pureRecAmortize", "true", () -> compileDoc(downDoc("W21D")));
    Compiled downOff =
        withProp("ghcjvm.pureRecAmortize", "false", () -> compileDoc(downDoc("W21D")));
    for (String mode : List.of("amortized", "legacy")) {
      Compiled c = mode.equals("amortized") ? downOn : downOff;
      Fiber f = runEntry(c, "W21D", "goDown", 1, List.of("int"), List.of("int"),
          new long[] {5000L}, new Object[] {}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w21: 5000-deep countdown past MAX_PURE_DEPTH is exact (" + mode + ")",
          f.w[0] == 5000L, "w0=" + f.w[0]);
    }
    // Wall time is reported (per-call normalized); the deterministic
    // improvement proof is the bytecode count above.
    long tOn = timeFib(on, "W21B");
    long tOff = timeFib(off, "W21B");
    System.out.println("w21: fib(30) ns/op amortized=" + tOn + " legacy=" + tOff);
    check("w21: fib wall times measured", tOn > 0 && tOff > 0, tOn + "/" + tOff);
  }

  /** Deep non-tail countdown: {@code down n = case n of 0 -> 0; _ -> down (n-1) +# 1#}. */
  private static Bind downBind(String module) {
    Ident down = gid("u", module, "down");
    Ident n = lid("dn");
    Ident n1 = lid("dn1");
    Ident r = lid("dr");
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("dt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(down, List.of(new VarArg(n1))),
                            localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new OpE(primop("+#"),
                                    List.of(new VarArg(r), new LitArg(intLit("1"))),
                                    INT, null))))))))));
    return new Bind(topBinder(down, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
            body, INT, false));
  }

  private static Doc downDoc(String module) {
    return docOf(module,
        List.of(downBind(module), goBind(module, "goDown", "down", List.of("n"), INT)), true);
  }

  private static long timeFib(Compiled c, String module) throws Exception {
    Info info = linkEntry(c, module, "goFib", 1, List.of("int"), List.of("int"));
    for (int i = 0; i < 3; i++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve");
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 30L;
      f.next = info;
      runToDone(f);
      if (f.w[0] != fibRef(30L)) {
        throw new IllegalStateException("miscompile");
      }
    }
    long best = Long.MAX_VALUE;
    for (int i = 0; i < 5; i++) {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve");
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 30L;
      f.next = info;
      long t0 = System.nanoTime();
      runToDone(f);
      long dt = System.nanoTime() - t0;
      if (dt < best) {
        best = dt;
      }
    }
    return best;
  }

  // ------------------------------------------------------- 2: dictionaries

  /**
   * {@code go dict box n = case n of 0 -> 0; _ -> go dict dict (n-1)}: a
   * self-tail loop threading a loop-invariant dictionary reference while
   * only word state changes. {@code dict} is invariant; {@code box} is
   * passed a different value at the call site and is not.
   */
  private static Bind goDictBind(String module) {
    Ident go = gid("u", module, "goDict");
    Ident dict = lid("dgd");
    Ident box = lid("dgb");
    Ident n = lid("dgn");
    Ident n1 = lid("dgn1");
    Expr tail = new App(go, List.of(new VarArg(dict), new VarArg(dict), new VarArg(n1)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("dgt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(go, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(dict, LIFTED), localBinder(box, LIFTED),
                localBinder(n, INT)),
            body, INT, false));
  }

  private static Bind goDictDriver(String module) {
    Ident go = gid("u", module, "goDictRun");
    Ident dict = lid("rgd");
    Ident box = lid("rgb");
    Ident n = lid("rgn");
    Ident tgt = gid("u", module, "goDict");
    Ident r = lid("rgr");
    Expr body = new CaseE(new App(tgt, List.of(new VarArg(dict), new VarArg(box), new VarArg(n))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go,
        List.of(localBinder(dict, LIFTED), localBinder(box, LIFTED), localBinder(n, INT)), INT,
        body);
  }

  private static Doc goDictDoc(String module) {
    return docOf(module, List.of(goDictBind(module), goDictDriver(module)), true);
  }

  private static void dict() throws Exception {
    // Admission pin: the invariant-dictionary loop is a $pureRec worker.
    // The driver sits outside the SCC, so the loop has an external caller.
    Bind goB = goDictBind("W21G");
    Bind drvB = goDictDriver("W21G");
    Closure goCl = (Closure) goB.rhs();
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(goB.binder().id().key(), goCl);
    Map<String, Closure> callers = new LinkedHashMap<>(fns);
    callers.put(drvB.binder().id().key(), (Closure) drvB.rhs());
    Map<String, PureWorkerLowering.Verdict> verdicts = PureWorkerLowering.analyze(fns, callers,
        key -> null, key -> false);
    PureWorkerLowering.Verdict v =
        verdicts.getOrDefault(goB.binder().id().key(), PureWorkerLowering.Verdict.NONE);
    check("w21: invariant-dict loop is pure", v.pureStack(), String.valueOf(v));
    check("w21: invariant-dict loop is admitted to $pureRec", v.pureRec(),
        String.valueOf(v));
    Set<String> inv =
        PureWorkerLowering.loopInvariantRefParams(goCl, goB.binder().id().key());
    check("w21: loopInvariantRefParams finds the dict", inv.size() == 1
        && inv.contains(lid("dgd").key()), String.valueOf(inv));
    // A captured (free-variable) dictionary keeps the eager path: the
    // reference is not a formal, so admission refuses fail-closed.
    Bind capBind = goCapBind("W21G");
    Closure capCl = (Closure) capBind.rhs();
    Map<String, Closure> fns2 = new LinkedHashMap<>();
    fns2.put(capBind.binder().id().key(), capCl);
    Map<String, PureWorkerLowering.Verdict> verdicts2 = PureWorkerLowering.analyze(fns2,
        new LinkedHashMap<>(fns2), key -> null, key -> false);
    PureWorkerLowering.Verdict vc =
        verdicts2.getOrDefault(capBind.binder().id().key(), PureWorkerLowering.Verdict.NONE);
    check("w21: captured-dict loop is refused $pureRec (fail-closed)", !vc.pureRec(),
        String.valueOf(vc));
    // Emission A/B: the invariant slot needs no temporary and no
    // write-back on the self-tail loop-back.
    Compiled on =
        withProp("ghcjvm.pureRecInvariantElide", "true", () -> compileDoc(goDictDoc("W21G")));
    Compiled off =
        withProp("ghcjvm.pureRecInvariantElide", "false", () -> compileDoc(goDictDoc("W21G")));
    checkLoader(on, "dict module (elided)");
    checkLoader(off, "dict module (legacy shuffle)");
    check("w21: dict worker emitted (elided)", pureRecMethods(on.bytes()).size() == 1,
        "n=" + pureRecMethods(on.bytes()).size());
    int astoreOn = countOpcodeIn(on.bytes(), "$pureRec", Opcode.ASTORE);
    int astoreOff = countOpcodeIn(off.bytes(), "$pureRec", Opcode.ASTORE);
    check("w21: legacy shuffle stores the invariant slot", astoreOff >= 2,
        "astore=" + astoreOff);
    check("w21: elided loop skips the invariant shuffle", astoreOn < astoreOff,
        "on=" + astoreOn + " off=" + astoreOff);
    System.out.println(
        "w21: dict $pureRec astore on=" + astoreOn + " off=" + astoreOff);
    // Exactness across worker, eager, and abort paths, both shapes, with a
    // live reference payload threaded through.
    Object dictPayload = new Object();
    Object boxPayload = new Object();
    for (String mode : List.of("elided", "legacy")) {
      Compiled c = mode.equals("elided") ? on : off;
      Fiber f = runEntry(c, "W21G", "goDictRun", 3,
          List.of("lifted", "lifted", "int"), List.of("int"), new long[] {1000L},
          new Object[] {dictPayload, boxPayload}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w21: dict loop is exact (" + mode + ")", f.w[0] == 0L, "w0=" + f.w[0]);
      Fiber f1 = runEntry(c, "W21G", "goDictRun", 3,
          List.of("lifted", "lifted", "int"), List.of("int"), new long[] {1000L},
          new Object[] {dictPayload, boxPayload}, 1L, 1 << 20);
      check("w21: dict loop fuel=1 eager is exact (" + mode + ")", f1.w[0] == 0L,
          "w0=" + f1.w[0]);
      Fiber fq = runEntry(c, "W21G", "goDictRun", 3,
          List.of("lifted", "lifted", "int"), List.of("int"), new long[] {5000L},
          new Object[] {dictPayload, boxPayload}, 4096L + 10L, 1 << 20);
      check("w21: dict loop quantum churn is exact (" + mode + ")", fq.w[0] == 0L,
          "w0=" + fq.w[0]);
    }
    // The captured-dict variant still compiles and runs exactly on the
    // eager path (counting down to the captured thunk value 7). The module
    // keys must agree, so the bind is rebuilt for the test module.
    Bind capDocBind = goCapBind("W21GC");
    Compiled capC = compileDoc(docOf("W21GC",
        List.of(capDocBind, goCapDriver("W21GC"), capThunkBind("W21GC"),
            capIdBind("W21GC")),
        true));
    checkLoader(capC, "captured-dict module");
    check("w21: captured-dict module emits no $pureRec worker",
        pureRecMethods(capC.bytes()).isEmpty(), "n=" + pureRecMethods(capC.bytes()).size());
    Fiber fc = runEntry(capC, "W21GC", "goCapRun", 1, List.of("int"), List.of("int"),
        new long[] {100L}, new Object[] {}, Abi.DEFAULT_FUEL, 1 << 20);
    check("w21: captured-dict eager run is exact", fc.w[0] == 7L, "w0=" + fc.w[0]);
    // Intra-SCC invariant references: a mutually-recursive pair threading
    // an unchanged dictionary admits one scc$ supermethod whose
    // transitions emit no ASTORE for the invariant ref slot. A
    // negative-input raise# arm keeps the pair scc$-owned: $pureRec
    // refuses effects fail-closed (W17-HF2 precedence), and the raise
    // unwinds through the scc$ frame with the dictionary live.
    sccDict();
  }

  /**
   * A loop forcing a top-level thunk reference: the body is pure except
   * for the captured value, so {@code $pureRec} refuses fail-closed.
   */
  private static Bind goCapBind(String module) {
    Ident go = gid("u", module, "goCap");
    Ident cap = gid("u", module, "capThunk");
    Ident n = lid("cgn");
    Ident n1 = lid("cgn1");
    Expr tail = new App(go, List.of(new VarArg(n1)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("cgt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(cap, List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(go, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
            body, INT, false));
  }

  private static Bind goCapDriver(String module) {
    Ident go = gid("u", module, "goCapRun");
    Ident tgt = gid("u", module, "goCap");
    Ident n = lid("cgrn");
    Ident r = lid("cgrr");
    Expr body = new CaseE(new App(tgt, List.of(new VarArg(n))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(n, INT)), INT, body);
  }

  /** Identity helper forced by the captured thunk below. */
  private static Bind capIdBind(String module) {
    Ident id = gid("u", module, "capId");
    Ident x = lid("cgx");
    return fun(id, List.of(localBinder(x, INT)), INT, new App(x, List.of()));
  }

  /** Top-level thunk captured by {@code goCap}: not a formal, so no worker. */
  private static Bind capThunkBind(String module) {
    Ident cap = gid("u", module, "capThunk");
    Ident id = gid("u", module, "capId");
    return new Bind(topBinder(cap, INT),
        new Closure("updatable", "none", List.of(), List.of(),
            new App(id, List.of(new LitArg(intLit("7")))), INT, false));
  }

  // --------------------------------------------- SCC invariant transitions

  private static Bind sccFBind(String module) {
    Ident f = gid("u", module, "sccF");
    Ident g = gid("u", module, "sccG");
    Ident dict = lid("sfd");
    Ident n = lid("sfn");
    Ident n1 = lid("sfn1");
    Expr tail = new App(g, List.of(new VarArg(dict), new VarArg(n1)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    // W21-1 integration: the negative-input arm raises with the threaded
    // dictionary as payload, so $pureRec refuses the pair fail-closed
    // (raise# is no $pure primop) and the SCC stays scc$-owned with
    // invariant-slot transitions. Non-negative inputs never take it.
    OpE boomF = new OpE(primop("raise#"), List.of(new VarArg(dict)), List.of(Rep.INT), null);
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("sft"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("lit", null, intLit("-1"), List.of(), boomF),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(dict, LIFTED), localBinder(n, INT)), body, INT, false));
  }

  private static Bind sccGBind(String module) {
    Ident f = gid("u", module, "sccF");
    Ident g = gid("u", module, "sccG");
    Ident dict = lid("sgd");
    Ident m = lid("sgm");
    Ident m1 = lid("sgm1");
    Expr tail = new App(f, List.of(new VarArg(dict), new VarArg(m1)));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))), INT, null),
        localBinder(m1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tail)));
    Expr body = new CaseE(new App(m, List.of()),
        localBinder(lid("sgt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(g, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(dict, LIFTED), localBinder(m, INT)), body, INT, false));
  }

  private static Bind sccDriver(String module) {
    Ident go = gid("u", module, "goScc");
    Ident tgt = gid("u", module, "sccF");
    Ident dict = lid("srd");
    Ident n = lid("srn");
    Ident r = lid("srr");
    Expr body = new CaseE(new App(tgt, List.of(new VarArg(dict), new VarArg(n))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(dict, LIFTED), localBinder(n, INT)), INT, body);
  }

  private static Doc sccDictDoc(String module) {
    return docOf(module, List.of(sccFBind(module), sccGBind(module), sccDriver(module)), true);
  }

  private static void sccDict() throws Exception {
    String module = "W21S";
    Bind fb = sccFBind(module);
    Bind gb = sccGBind(module);
    Bind db = sccDriver(module);
    Doc doc = docOf(module, List.of(fb, gb, db), true);
    Map<String, Closure> candidates = new LinkedHashMap<>();
    candidates.put(fb.binder().id().key(), (Closure) fb.rhs());
    candidates.put(gb.binder().id().key(), (Closure) gb.rhs());
    candidates.put(db.binder().id().key(), (Closure) db.rhs());
    List<SccSupermethodLowering.Plan> plans =
        SccSupermethodLowering.maybePlan(doc, candidates);
    check("w21: one SCC plan admitted for the dict pair", plans.size() == 1,
        "n=" + plans.size());
    SccSupermethodLowering.Plan plan = plans.isEmpty() ? null : plans.get(0);
    if (plan != null) {
      check("w21: plan covers both members", plan.members().size() == 2,
          String.valueOf(plan.members().size()));
      check("w21: plan union keeps one word and one ref slot",
          plan.wordSlots() == 1 && plan.refSlots() == 1,
          "w=" + plan.wordSlots() + " r=" + plan.refSlots());
    }
    // isSameSlot unit pins: identity needs no shuffle.
    check("w21: isSameSlot pins slot identity",
        SccSupermethodLowering.isSameSlot(
            new Codegen.Val(new Codegen.Local(6, true), null), new Codegen.Local(6, true)),
        "identity");
    check("w21: isSameSlot rejects other slots",
        !SccSupermethodLowering.isSameSlot(
            new Codegen.Val(new Codegen.Local(6, true), null), new Codegen.Local(4, false)),
        "lane");
    check("w21: isSameSlot rejects constants",
        !SccSupermethodLowering.isSameSlot(new Codegen.Val(null, 0L),
            new Codegen.Local(6, true)),
        "const");
    Compiled on =
        withProp("ghcjvm.sccSupermethod", "true", () -> compileDoc(sccDictDoc(module)));
    Compiled off =
        withProp("ghcjvm.sccSupermethod", "false", () -> compileDoc(sccDictDoc(module)));
    checkLoader(on, "scc dict module");
    boolean hasScc = false;
    for (MethodModel m : ClassFile.of().parse(on.bytes()).methods()) {
      if (m.methodName().stringValue().startsWith("scc$")) {
        hasScc = true;
      }
    }
    check("w21: scc$ supermethod emitted", hasScc, "no scc$ method");
    int astoreScc = countOpcodeIn(on.bytes(), "scc$", Opcode.ASTORE);
    check("w21: scc$ transitions shuffle no ref slots", astoreScc == 0,
        "astore=" + astoreScc);
    // Parity: f(n) = n % 2, on vs off, plus a tiny-fuel bounce with the
    // dictionary live across the yield.
    Object payload = new Object();
    for (long n : new long[] {0L, 1L, 2L, 99L, 100L}) {
      long expect = n % 2L;
      Fiber fon = runEntry(on, module, "goScc", 2, List.of("lifted", "int"),
          List.of("int"), new long[] {n}, new Object[] {payload}, Abi.DEFAULT_FUEL, 1 << 20);
      Fiber foff = runEntry(off, module, "goScc", 2, List.of("lifted", "int"),
          List.of("int"), new long[] {n}, new Object[] {payload}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w21: scc dict parity n=" + n, fon.w[0] == expect && foff.w[0] == expect,
          "on=" + fon.w[0] + " off=" + foff.w[0] + " expect=" + expect);
    }
    Fiber fy = runEntry(on, module, "goScc", 2, List.of("lifted", "int"), List.of("int"),
        new long[] {5000L}, new Object[] {payload}, 2000L, 1 << 20);
    check("w21: scc dict tiny-fuel bounce is exact", fy.w[0] == 0L, "w0=" + fy.w[0]);
    // The negative-input raise arm faults on and off the switch with the
    // threaded dictionary as payload (never taken by the parity domain).
    for (boolean enabled : new boolean[] {true, false}) {
      Compiled cc = enabled ? on : off;
      Info entry = linkEntry(cc, module, "goScc", 2, List.of("lifted", "int"), List.of("int"));
      Fiber fn = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      if (!fn.reserve(4, 8)) {
        check("w21: scc raise reserve " + enabled, false, fn.faultMessage());
        continue;
      }
      fn.pushInfo(Stop.frame(1, 0));
      fn.w[0] = -1L;
      fn.r[0] = payload;
      fn.next = entry;
      int st = Dispatcher.run(fn);
      while (st == Abi.YIELD) {
        st = Dispatcher.run(fn);
      }
      check("w21: scc negative input faults " + enabled, st == Abi.FAULT, "st=" + st);
      check("w21: scc raise payload survives " + enabled, fn.raised != null,
          "raised=null fault=" + fn.faultMessage());
    }
  }

  // ------------------------------------------------------- 3: sum fusion

  private static Map<String, Constructor> listCtors(String module) {
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    out.put(cons.key(),
        new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  /** Filter producer: keeps {@code y} when {@code yv > threshold}. */
  private static Bind filterProdBind(String module, String threshold) {
    return filterProd(module, threshold, lid("w21pf"), false);
  }

  /** Top-level spelling of the filter producer (unfused baseline). */
  private static Bind filterProdTop(String module, String threshold) {
    return filterProd(module, threshold, gid("u", module, "pfT"), true);
  }

  private static Bind filterProd(
      String module, String threshold, Ident prod, boolean exported) {
    Ident xs = lid("w21pxs");
    Ident y = lid("w21py");
    Ident ys = lid("w21pys");
    Ident yv = lid("w21pyv");
    Ident t = lid("w21pt");
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(y), new VarArg(t)), List.of()))));
    Expr keepOrSkip = new CaseE(
        new OpE(primop(">#"), List.of(new VarArg(yv), new LitArg(intLit(threshold))), INT,
            null),
        localBinder(lid("w21pg"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), build),
            new Alt("default", null, null, List.of(), new App(prod, List.of(new VarArg(ys))))));
    Expr unbox = new CaseE(new App(y, List.of()),
        localBinder(lid("w21pu"), LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", ibox, null, List.of(localBinder(yv, INT)), keepOrSkip)));
    Expr body = new CaseE(new App(xs, List.of()),
        localBinder(lid("w21pw"), LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", nil, null, List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null,
                List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)), unbox)));
    Binder prodBinder = exported ? topBinder(prod, LIFTED) : localBinder(prod, LIFTED);
    return new Bind(prodBinder,
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
  }

  /** Strict {@code foldl' (+#)} consumer with an element default. */
  private static Bind sumConsumerBind(String module, String name, boolean withDefault) {
    return sumConsumer(module, name, withDefault, lid(name), false);
  }

  /** Top-level spelling of the strict consumer (unfused baseline). */
  private static Bind sumConsumerTop(String module, String name, boolean withDefault) {
    return sumConsumer(module, name, withDefault, gid("u", module, name), true);
  }

  private static Bind sumConsumer(
      String module, String name, boolean withDefault, Ident sum, boolean exported) {
    Ident acc = lid(name + "acc");
    Ident zs = lid(name + "zs");
    Ident w = lid(name + "w");
    Ident ws = lid(name + "ws");
    Ident v = lid(name + "v");
    Ident accNext = lid(name + "accN");
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(v)), INT, null),
        localBinder(accNext, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accNext), new VarArg(ws))))));
    List<Alt> elemAlts = new ArrayList<>();
    elemAlts.add(new Alt("data", ibox, null, List.of(localBinder(v, INT)), step));
    if (withDefault) {
      elemAlts.add(new Alt("default", null, null, List.of(), new App(acc, List.of())));
    }
    Expr elem = new CaseE(new App(w, List.of()),
        localBinder(lid(name + "e"), LIFTED), new AltType("alg", 0, null, null), elemAlts);
    Expr body = new CaseE(new App(zs, List.of()),
        localBinder(lid(name + "c"), LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", nil, null, List.of(), new App(acc, List.of())),
            new Alt("data", cons, null,
                List.of(localBinder(w, LIFTED), localBinder(ws, LIFTED)), elem)));
    Binder sumBinder = exported ? topBinder(sum, INT) : localBinder(sum, INT);
    return new Bind(sumBinder,
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(acc, INT), localBinder(zs, LIFTED)), body, INT, false));
  }

  /** Map producer: boxes {@code yv + 1}. */
  private static Bind mapProdBind(String module) {
    return mapProd(module, lid("w21pm"), false);
  }

  /** Top-level spelling of the map producer (unfused baseline). */
  private static Bind mapProdTop(String module) {
    return mapProd(module, gid("u", module, "pmT"), true);
  }

  private static Bind mapProd(String module, Ident prod, boolean exported) {
    Ident xs = lid("w21mxs");
    Ident y = lid("w21my");
    Ident ys = lid("w21mys");
    Ident yv = lid("w21myv");
    Ident w = lid("w21mw");
    Ident h = lid("w21mh");
    Ident t = lid("w21mt");
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(w)), List.of()))),
        build);
    Expr plus = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(yv), new LitArg(intLit("1"))), INT, null),
        localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr unbox = new CaseE(new App(y, List.of()),
        localBinder(lid("w21mu"), LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", ibox, null, List.of(localBinder(yv, INT)), plus)));
    Expr body = new CaseE(new App(xs, List.of()),
        localBinder(lid("w21mw0"), LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", nil, null, List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null,
                List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)), unbox)));
    Binder mapBinder = exported ? topBinder(prod, LIFTED) : localBinder(prod, LIFTED);
    return new Bind(mapBinder,
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
  }

  /** Scope body: {@code case prod xs0 of l -> case sum 0 l of r -> r}. */
  private static Expr fusionBody(Ident prod, Ident sum, Ident xs0) {
    Ident l = lid("w21fl" + prod.name() + sum.name());
    Ident r = lid("w21fr" + prod.name() + sum.name());
    Expr inner = new CaseE(
        new App(sum, List.of(new LitArg(intLit("0")), new VarArg(l))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return new CaseE(new App(prod, List.of(new VarArg(xs0))),
        localBinder(l, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), inner)));
  }

  /**
   * Fresh execution module: builder plus the filter and map sum loops.
   */
  private static Doc fusionDoc(String module, Map<String, Constructor> ctors) {
    Bind build = buildListBind(module);
    Bind sumF = fun(gid("u", module, "w21sumFilter"), List.of(localBinder(lid("w21fx"), LIFTED)),
        INT,
        new LetE(true, true,
            List.of(filterProdBind(module, "1000"), sumConsumerBind(module, "w21sf", true)),
            fusionBody(lid("w21pf"), lid("w21sf"), lid("w21fx"))));
    Bind sumM = fun(gid("u", module, "w21sumMap"), List.of(localBinder(lid("w21mx"), LIFTED)),
        INT,
        new LetE(true, true,
            List.of(sumConsumerBind(module, "w21sm", false), mapProdBind(module)),
            fusionBody(lid("w21pm"), lid("w21sm"), lid("w21mx"))));
    return docOf(module, List.of(build, sumF, sumM), true, ctors);
  }

  /**
   * Unfused baseline module: the same two algorithms spelled as top-level
   * producer/consumer pairs (no local lets, so the fusion has no hook
   * point). The baseline allocates the intermediate spine and boxes.
   */
  private static Doc baselineDoc(String module, Map<String, Constructor> ctors) {
    Bind build = buildListBind(module);
    Bind pfT = filterProdTop(module, "1000");
    Bind sfT = sumConsumerTop(module, "sfT", true);
    Bind pmT = mapProdTop(module);
    Bind smT = sumConsumerTop(module, "smT", false);
    Bind sumFTop = fun(gid("u", module, "w21sumFilterTop"),
        List.of(localBinder(lid("w21fxT"), LIFTED)), INT,
        fusionBody(gid("u", module, "pfT"), gid("u", module, "sfT"), lid("w21fxT")));
    Bind sumMTop = fun(gid("u", module, "w21sumMapTop"),
        List.of(localBinder(lid("w21mxT"), LIFTED)), INT,
        fusionBody(gid("u", module, "pmT"), gid("u", module, "smT"), lid("w21mxT")));
    return docOf(module, List.of(build, pfT, sfT, pmT, smT, sumFTop, sumMTop), true, ctors);
  }

  /** List builder: {@code build n = case n of 0 -> []; _ -> (I# n) : build (n-1)}.
   * The spine is strict (the tail is cased before the cons cell is made),
   * so the fusion input is a fully-built heap list.
   */
  private static Bind buildListBind(String module) {
    Ident build = gid("u", module, "w21build");
    Ident n = lid("w21bn");
    Ident n1 = lid("w21bn1");
    Ident h = lid("w21bh");
    Ident t = lid("w21bt");
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Expr consCell = new CaseE(new App(build, List.of(new VarArg(n1))),
        localBinder(t, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(n)), List.of()))),
        consCell);
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("w21bt0"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return new Bind(topBinder(build, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body,
            LIFTED, false));
  }

  private static void fusion() throws Exception {
    String module = "W21F";
    Map<String, Constructor> ctors = listCtors(module);
    // Unit-level pins on hand-built trees (no execution needed).
    fusionUnits(module, ctors);
    // Execution: build [1..N], then sum with and without fusion. Each
    // compile gets a fresh Doc: the compiler consumes JSTG trees and must
    // never see another compile's output.
    ComprehensionSumLowering.drainStats();
    Compiled on = withProp("ghcjvm.comprehensionSumFusion", "true",
        () -> compileDoc(fusionDoc(module, ctors)));
    ComprehensionSumLowering.Stats stats = ComprehensionSumLowering.drainStats();
    String refusal = ComprehensionSumLowering.drainRefusal();
    checkLoader(on, "fusion module");
    check("w21: two loops fused (filter + map)", stats.fusedLoops() == 2,
        String.valueOf(stats) + " refusal=" + refusal);
    Compiled off = withProp("ghcjvm.comprehensionSumFusion", "false",
        () -> compileDoc(fusionDoc(module, ctors)));
    checkLoader(off, "unfused module");
    check("w21: kill switch fuses nothing at module scope",
        ComprehensionSumLowering.drainStats().fusedLoops() == 0, "stats");
    long n = 2000L;
    Fiber built = runEntry(on, module, "w21build", 1, List.of("int"),
        List.of("lifted"), new long[] {n}, new Object[] {}, Abi.DEFAULT_FUEL, 1 << 20);
    Object list = built.r[0];
    check("w21: builder produces a list", list != null, "null list");
    long expectFilter = 0L;
    for (long i = 1001L; i <= n; i++) {
      expectFilter += i;
    }
    long expectMap = n * (n + 1L) / 2L + n;
    // Unfused baseline: the same algorithms spelled as top-level pairs.
    // (A local unfused pair is the pre-existing Codegen gap reported
    // below: locally-bound recursion through a non-tail self-call
    // miscompiles on unmodified HEAD too, so the baseline uses the
    // top-level spelling that production GHC output also admits.)
    Compiled base = compileDoc(baselineDoc(module, ctors));
    checkLoader(base, "baseline module");
    Fiber bFilterTop = runEntry(base, module, "w21sumFilterTop", 1, List.of("lifted"),
        List.of("int"), new long[] {}, new Object[] {list}, Abi.DEFAULT_FUEL, 1 << 20);
    Fiber bMapTop = runEntry(base, module, "w21sumMapTop", 1, List.of("lifted"),
        List.of("int"), new long[] {}, new Object[] {list}, Abi.DEFAULT_FUEL, 1 << 20);
    check("w21: top-level filter sum matches", bFilterTop.w[0] == expectFilter,
        "w0=" + bFilterTop.w[0]);
    check("w21: top-level map sum matches", bMapTop.w[0] == expectMap,
        "w0=" + bMapTop.w[0]);
    Fiber fFilter = runEntry(on, module, "w21sumFilter", 1, List.of("lifted"),
        List.of("int"), new long[] {}, new Object[] {list}, Abi.DEFAULT_FUEL, 1 << 20);
    Fiber fMap = runEntry(on, module, "w21sumMap", 1, List.of("lifted"), List.of("int"),
        new long[] {}, new Object[] {list}, Abi.DEFAULT_FUEL, 1 << 20);
    check("w21: fused filter sum is exact", fFilter.w[0] == expectFilter,
        "w0=" + fFilter.w[0] + " expect=" + expectFilter);
    check("w21: fused map sum is exact", fMap.w[0] == expectMap,
        "w0=" + fMap.w[0] + " expect=" + expectMap);
    // The kill switch restores the legacy spelling: with fusion disabled
    // nothing fuses (the local pair then exercises the pre-existing
    // Codegen gap and is not executed here).
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    // Zero intermediate allocation: the fused sum runs charge nothing for
    // (:) spines or I# boxes (the input list was built and charged on a
    // different fiber), while the top-level baseline allocates both.
    long fusedFilterCharge = -AllocationCounterOps.readCurrent(fFilter);
    long fusedMapCharge = -AllocationCounterOps.readCurrent(fMap);
    long baseFilterCharge = -AllocationCounterOps.readCurrent(bFilterTop);
    long baseMapCharge = -AllocationCounterOps.readCurrent(bMapTop);
    System.out.println("w21: Haskell bytes filter fused=" + fusedFilterCharge + " base="
        + baseFilterCharge + " map fused=" + fusedMapCharge + " base=" + baseMapCharge);
    check("w21: fused filter charges zero heap bytes", fusedFilterCharge == 0L,
        "charged=" + fusedFilterCharge);
    check("w21: fused map charges zero heap bytes", fusedMapCharge == 0L,
        "charged=" + fusedMapCharge);
    check("w21: baseline filter charges the spine", baseFilterCharge > 0L,
        "charged=" + baseFilterCharge);
    check("w21: baseline map charges spine and boxes", baseMapCharge > baseFilterCharge,
        "map=" + baseMapCharge + " filter=" + baseFilterCharge);
    // Thread-allocated bytes collapse by an order of magnitude. Both
    // entries are linked once outside the measured region so manifest
    // parsing and Linker setup garbage do not dilute the per-loop signal.
    // A larger input (10x) grows the variable per-element allocation
    // while the fixed per-run Fiber cost stays constant, so the collapse
    // ratio reflects the loop rather than one-time setup.
    Fiber builtBig = runEntry(on, module, "w21build", 1, List.of("int"),
        List.of("lifted"), new long[] {20000L}, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20);
    Object bigList = builtBig.r[0];
    Info fusedFilterInfo =
        linkEntry(on, module, "w21sumFilter", 1, List.of("lifted"), List.of("int"));
    Info baseFilterInfo =
        linkEntry(base, module, "w21sumFilterTop", 1, List.of("lifted"), List.of("int"));
    long bigFuel = Abi.DEFAULT_FUEL * 16L;
    long fusedThread = threadAllocatedBytes(() -> {
      try {
        runLinked(fusedFilterInfo, List.of("int"),
            new long[] {}, new Object[] {bigList}, bigFuel, 1 << 20);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    long baseThread = threadAllocatedBytes(() -> {
      try {
        runLinked(baseFilterInfo, List.of("int"),
            new long[] {}, new Object[] {bigList}, bigFuel, 1 << 20);
      } catch (Exception e) {
        throw new RuntimeException(e);
      }
    });
    System.out.println(
        "w21: thread bytes filter fused=" + fusedThread + " base=" + baseThread);
    check("w21: fused thread allocation collapses",
        baseThread > 0 && fusedThread >= 0 && fusedThread * 20 <= baseThread,
        "fused=" + fusedThread + " base=" + baseThread);
  }

  // ------------------------------------------------- fusion unit refusals

  private static void fusionUnits(String module, Map<String, Constructor> ctors) {
    check("w21: fusion is enabled by default", ComprehensionSumLowering.isEnabled(), "off");
    try {
      withProp("ghcjvm.comprehensionSumFusion", "false", () -> {
        check("w21: kill switch disables fusion", !ComprehensionSumLowering.isEnabled(), "on");
        return null;
      });
    } catch (Exception e) {
      check("w21: kill switch disables fusion", false, String.valueOf(e));
    }
    Set<String> avoid = Set.of();
    // Filter pair fuses (also covers the reversed bind order in sumM below).
    LetE filterLet = new LetE(true, true,
        List.of(filterProdBind(module, "1000"), sumConsumerBind(module, "w21sfU", true)),
        fusionBody(lid("w21pf"), lid("w21sfU"), lid("w21ux")));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE filterOut = ComprehensionSumLowering.rewriteLet(filterLet, ctors, avoid);
    check("w21: filter pair fuses", filterOut != filterLet,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    check("w21: filter fusion counted",
        ComprehensionSumLowering.drainStats().fusedLoops() == 1, "stats");
    // Map pair fuses standalone (same shape as the execution module).
    LetE mapLet = new LetE(true, true,
        List.of(sumConsumerBind(module, "w21smU", false), mapProdBind(module)),
        fusionBody(lid("w21pm"), lid("w21smU"), lid("w21uxM")));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE mapOut = ComprehensionSumLowering.rewriteLet(mapLet, ctors, avoid);
    check("w21: map pair fuses standalone", mapOut != mapLet,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    // Escaping group refuses.
    LetE escaping = new LetE(false, true, filterLet.binds(), filterLet.body());
    check("w21: escaping list refuses",
        ComprehensionSumLowering.rewriteLet(escaping, ctors, avoid) == escaping, "fused");
    // Unknown constructor refuses.
    Map<String, Constructor> noCons = new LinkedHashMap<>(ctors);
    noCons.remove(conIdent("u", module, "W21Cons").key());
    check("w21: unknown constructor refuses",
        ComprehensionSumLowering.rewriteLet(filterLet, noCons, avoid) == filterLet, "fused");
    // Non-total element refuses: the box word comes from an unknown call.
    LetE nonTotal = nonTotalLet(module);
    check("w21: non-total element refuses",
        ComprehensionSumLowering.rewriteLet(nonTotal, ctors, avoid) == nonTotal, "fused");
    // Mapped shape with an element default refuses.
    LetE mapDefault = new LetE(true, true,
        List.of(mapProdBind(module), sumConsumerBind(module, "w21smD", true)),
        fusionBody(lid("w21pm"), lid("w21smD"), lid("w21ux2")));
    check("w21: mapped shape with element default refuses",
        ComprehensionSumLowering.rewriteLet(mapDefault, ctors, avoid) == mapDefault, "fused");
    // Kill switch returns the input unchanged.
    try {
      withProp("ghcjvm.comprehensionSumFusion", "false", () -> {
        check("w21: kill switch returns input unchanged",
            ComprehensionSumLowering.rewriteLet(filterLet, ctors, avoid) == filterLet,
            "rewrote");
        return null;
      });
    } catch (Exception e) {
      check("w21: kill switch returns input unchanged", false, String.valueOf(e));
    }
    // Unrelated shapes pass through: a single non-escaping closure.
    LetE other = new LetE(false, false,
        List.of(new Bind(localBinder(lid("w21o"), INT),
            new ConRhs("none", conIdent("u", module, "W21IBox"),
                List.of(new LitArg(intLit("3"))), List.of()))),
        new App(lid("w21o"), List.of()));
    check("w21: unrelated let passes through",
        ComprehensionSumLowering.rewriteLet(other, ctors, avoid) == other, "rewrote");
  }

  /** Map producer whose box word comes from an unknown call (non-total). */
  private static LetE nonTotalLet(String module) {
    Ident prod = lid("w21ntp");
    Ident xs = lid("w21ntxs");
    Ident y = lid("w21nty");
    Ident ys = lid("w21ntys");
    Ident yv = lid("w21ntyv");
    Ident w = lid("w21ntw");
    Ident h = lid("w21nth");
    Ident t = lid("w21ntt");
    Ident helper = gid("u", module, "someHelper");
    Ident nil = conIdent("u", module, "W21Nil");
    Ident cons = conIdent("u", module, "W21Cons");
    Ident ibox = conIdent("u", module, "W21IBox");
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(w)), List.of()))),
        build);
    Expr call = new CaseE(new App(helper, List.of(new VarArg(yv))),
        localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr unbox = new CaseE(new App(y, List.of()),
        localBinder(lid("w21ntu"), LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", ibox, null, List.of(localBinder(yv, INT)), call)));
    Expr body = new CaseE(new App(xs, List.of()),
        localBinder(lid("w21ntw0"), LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", nil, null, List.of(),
                new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null,
                List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)), unbox)));
    Bind prodBind = new Bind(localBinder(prod, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
    return new LetE(true, true,
        List.of(prodBind, sumConsumerBind(module, "w21ntS", false)),
        fusionBody(prod, lid("w21ntS"), lid("w21ntx")));
  }
}
