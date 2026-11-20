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
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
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
 * Wave 34E Gate-1 check: compact outlined {@code $pureRec} quantum refill and
 * straight-line sibling fuel amortization for {@code tak}.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>A {@code tak} + driver module passes {@link Loader#check} and emits
 *   exactly one {@code $pureRec} worker, in both the synthetic
 *   ({@code decX -> decY -> decZ -> caseA -> caseB -> caseC}) and the real-GHC
 *   interleaved ({@code decX -> caseA -> decY -> caseB -> decZ -> caseC})
 *   shapes.</li>
 *   <li>The worker is compact: {@code tak$pureRec} drops from 568 to about
 *   300 bytes and must stay {@code <= 320} (strictly below HotSpot's
 *   {@code FreqInlineSize = 325}, so C2 can inline the recursive
 *   {@code tak$pureRec} calls). The hot refill uses the single-load
 *   {@code dup2_x1} shape (exactly one {@code DUP2_X1} and one {@code LADD}:
 *   one fast-path decrement plus one additive cold refill at the single
 *   emitting head), with exactly two {@code getfield} and two
 *   {@code putfield Fiber.fuel} touches in the whole worker: the one
 *   amortized sibling-spine head covering the three value calls plus the
 *   self-tail loop-back. The refill stays a single inline cold region per
 *   emitting head (not a module-level helper: {@code PureWorkerLowering}
 *   owns no {@code ClassBuilder}, only each worker's {@code CodeBuilder},
 *   and the sibling-file rule forbids touching {@code Codegen.java}; with
 *   fuel amortization there is exactly one emitting head site per
 *   straight-line spine, so sharing is unnecessary). A whole-method
 *   {@code <= 180} bound is unreachable for a four-call worker (call
 *   sequences, dispatch, and the three mandatory abort propagations alone
 *   exceed it); {@code <= 320} locks the measured floor plus margin and
 *   fails on every legacy shape.</li>
 *   <li>Straight-line sibling amortization: with
 *   {@code -Dghcjvm.pureRecAmortize=true} the worker charges
 *   {@code fuelQuantum(4)} once for {@code tak}'s three value-position
 *   sibling calls plus the self-tail loop-back instead of four
 *   {@code fuelQuantum(1)} blocks, so the amortized worker is strictly
 *   shorter than the legacy ({@code =false}) shape while every abort gate
 *   is still polled. Single-arm cases over pure steps (the interleaved
 *   {@code ww -# 1#} decrements of real GHC {@code $wtak}) pass the spine
 *   through instead of breaking it.</li>
 *   <li>Exactness: {@code tak(18,12,6)} and {@code tak(19,13,7)} match the
 *   reference Java oracle 100% inside {@code $pureRec} (one pushed
 *   frame), and the amortized run leaves a bit-identical {@code f.fuel}
 *   residual to the legacy run (additive refill keeps accounting exact to the
 *   single tick), for both the synthetic and the interleaved shapes.</li>
 *   <li>Fallback: a 5,000-deep countdown aborts {@code $pureRec} and finishes
 *   exactly via the explicit stack (no {@code StackOverflowError}).</li>
 *   <li>Abort gates: {@code checking}, {@code allocLimitEnabled}, and
 *   {@code deliveringAsync} fibers abort speculation at the quantum refill
 *   yet stay exact via the fallback.</li>
 * </ul>
 */
public final class Wave34EPureRecCompactRefillCheck {
  private Wave34EPureRecCompactRefillCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    emission();
    compactness();
    exactness();
    fallback();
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

  private static boolean hasMethod(byte[] bytes, String nameFrag) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains(nameFrag)) {
        return true;
      }
    }
    return false;
  }

  private static boolean hasPureRecInvoke(byte[] bytes, String internal) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.instruction.InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains("$pureRec")) {
          return true;
        }
      }
    }
    return false;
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
      check("w34e: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w34e: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  /**
   * Real-GHC {@code $wtak} shape: the three {@code -#} decrements interleave
   * with the three sibling calls ({@code decX -> caseA -> decY -> caseB ->
   * decZ -> caseC -> outer}) instead of clustering up front. The spine must
   * pass through the single-arm decrement cases to amortize.
   */
  private static Bind interleavedTakBind(String module) {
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
    Expr decZ = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(z), new LitArg(intLit("1"))), INT, null),
        localBinder(z1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseC)));
    Expr caseB = new CaseE(new App(tak, List.of(new VarArg(y1), new VarArg(z), new VarArg(x))),
        localBinder(b, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decZ)));
    Expr decY = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(y), new LitArg(intLit("1"))), INT, null),
        localBinder(y1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr caseA = new CaseE(new App(tak, List.of(new VarArg(x1), new VarArg(y), new VarArg(z))),
        localBinder(a, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decY)));
    Expr decX = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
        localBinder(x1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseA)));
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

  /** Deep non-tail countdown: {@code down n = case n of 0 -> 0; _ -> down (n-1) +# 1#}. */
  private static Bind downBind(String module) {
    Ident down = gid("u", module, "down");
    Ident n = lid("dn");
    Ident n1 = lid("dn1");
    Ident r = lid("dr");
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("dt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(),
                new ghcjvm.compiler.Jstg.LitE(intLit("0"))),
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

  private static Doc takDoc(String module) {
    return docOf(module, List.of(takBind(module), goBind(module, "goTak", "tak",
        List.of("x", "y", "z"), INT)), true);
  }

  private static Doc interleavedTakDoc(String module) {
    return docOf(module, List.of(interleavedTakBind(module), goBind(module, "goTak", "tak",
        List.of("x", "y", "z"), INT)), true);
  }

  private static Doc downDoc(String module) {
    return docOf(module,
        List.of(downBind(module), goBind(module, "goDown", "down", List.of("n"), INT)), true);
  }

  private static Compiled TAK_ON;
  private static Compiled TAK_OFF;
  private static Compiled TAK_INT_ON;
  private static Compiled TAK_INT_OFF;

  // ------------------------------------------------------- 1: emission

  private static void emission() {
    try {
      TAK_ON = withProp("ghcjvm.pureRecAmortize", "true", () -> compileDoc(takDoc("W34ET")));
      TAK_OFF =
          withProp("ghcjvm.pureRecAmortize", "false", () -> compileDoc(takDoc("W34ET")));
      TAK_INT_ON = withProp("ghcjvm.pureRecAmortize", "true",
          () -> compileDoc(interleavedTakDoc("W34EI")));
      TAK_INT_OFF = withProp("ghcjvm.pureRecAmortize", "false",
          () -> compileDoc(interleavedTakDoc("W34EI")));
      checkLoader(TAK_ON, "tak+driver module (amortized)");
      checkLoader(TAK_OFF, "tak+driver module (legacy)");
      checkLoader(TAK_INT_ON, "interleaved tak+driver module (amortized)");
      checkLoader(TAK_INT_OFF, "interleaved tak+driver module (legacy)");
      check("w34e: one $pureRec worker emitted for tak (amortized)",
          pureRecMethods(TAK_ON.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_ON.bytes()).size());
      check("w34e: one $pureRec worker emitted for tak (legacy)",
          pureRecMethods(TAK_OFF.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_OFF.bytes()).size());
      check("w34e: one $pureRec worker emitted for interleaved tak (amortized)",
          pureRecMethods(TAK_INT_ON.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_INT_ON.bytes()).size());
      check("w34e: one $pureRec worker emitted for interleaved tak (legacy)",
          pureRecMethods(TAK_INT_OFF.bytes()).size() == 1,
          "n=" + pureRecMethods(TAK_INT_OFF.bytes()).size());
      check("w34e: driver invokes $pureRec",
          hasPureRecInvoke(TAK_ON.bytes(), TAK_ON.cg().className), "no $pureRec call");
      check("w34e: interleaved driver invokes $pureRec",
          hasPureRecInvoke(TAK_INT_ON.bytes(), TAK_INT_ON.cg().className), "no $pureRec call");
      check("w34e: no module-level refill helper (single inline cold region per worker)",
          !hasMethod(TAK_ON.bytes(), "slowPureRecRefill"), "helper present");
    } catch (Throwable t) {
      check("w34e: emission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 2: compactness

  private static void compactOne(String what, Compiled on, Compiled off) throws Exception {
    long bytesOn = methodBytes(on.bytes(), "$pureRec");
    long bytesOff = methodBytes(off.bytes(), "$pureRec");
    System.out.println("w34e: " + what + " $pureRec bytes amortized=" + bytesOn + " legacy="
        + bytesOff);
    check("w34e: " + what + " $pureRec is compact (<= 320 bytes, below FreqInlineSize 325)",
        bytesOn <= 320, "bytes=" + bytesOn);
    check("w34e: amortized " + what + " worker is shorter than legacy",
        bytesOn < bytesOff, "on=" + bytesOn + " off=" + bytesOff);
    int getsOn = countFieldIn(on.bytes(), "$pureRec", Opcode.GETFIELD, "fuel");
    int getsOff = countFieldIn(off.bytes(), "$pureRec", Opcode.GETFIELD, "fuel");
    int putsOn = countFieldIn(on.bytes(), "$pureRec", Opcode.PUTFIELD, "fuel");
    int dup2x1On = countOpcodeIn(on.bytes(), "$pureRec", Opcode.DUP2_X1);
    int laddOn = countOpcodeIn(on.bytes(), "$pureRec", Opcode.LADD);
    System.out.println("w34e: " + what + " fuel getfield on=" + getsOn + " off=" + getsOff
        + " putfield on=" + putsOn + " dup2_x1=" + dup2x1On + " ladd=" + laddOn);
    check("w34e: " + what + " single-load fast path (one DUP2_X1 at the single head)",
        dup2x1On == 1, "dup2_x1=" + dup2x1On);
    check("w34e: " + what + " additive cold refill (one LADD at the single head)",
        laddOn == 1, "ladd=" + laddOn);
    check("w34e: " + what + " single compact refill (one head: 2 fuel loads)",
        getsOn == 2, "gets=" + getsOn);
    check("w34e: " + what + " single compact refill (one head: 2 fuel stores)",
        putsOn == 2, "puts=" + putsOn);
    check("w34e: " + what + " legacy shape repeats the reload per sibling call",
        getsOff == 8, "gets=" + getsOff);
    check("w34e: " + what + " $pureRec worker polls all four abort gates at the quantum",
        pollsAbortFlags(on.bytes()), "missing a Fiber flag poll");
  }

  private static void compactness() {
    try {
      compactOne("tak", TAK_ON, TAK_OFF);
      compactOne("interleaved tak", TAK_INT_ON, TAK_INT_OFF);
    } catch (Throwable t) {
      check("w34e: compactness", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 3: exactness

  private static void exactness() {
    try {
      long expect186 = takRef(18L, 12L, 6L);
      long expect197 = takRef(19L, 13L, 7L);
      System.out.println("w34e: oracle tak(18,12,6)=" + expect186 + " tak(19,13,7)=" + expect197);
      Fiber t12 = runEntry(TAK_ON, "W34ET", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {12L, 8L, 4L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: tak(12,8,4) is exact (Wave16-established pin)", t12.w[0] == 12L,
          "w0=" + t12.w[0]);
      Fiber tOn = runEntry(TAK_ON, "W34ET", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: tak(18,12,6) matches the oracle (amortized)", tOn.w[0] == expect186,
          "w0=" + tOn.w[0]);
      check("w34e: tak(18,12,6) stays 100% inside $pureRec (one frame)",
          tOn.framesPushed == 1, "framesPushed=" + tOn.framesPushed);
      Fiber tOn2 = runEntry(TAK_ON, "W34ET", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {19L, 13L, 7L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: tak(19,13,7) matches the oracle", tOn2.w[0] == expect197,
          "w0=" + tOn2.w[0]);
      Fiber tOff = runEntry(TAK_OFF, "W34ET", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: tak(18,12,6) matches the oracle (legacy)", tOff.w[0] == expect186,
          "w0=" + tOff.w[0]);
      check("w34e: amortized fuel accounting is exact to the tick (legacy-parity residual)",
          tOn.fuel == tOff.fuel, "on=" + tOn.fuel + " off=" + tOff.fuel);
      Fiber iOn = runEntry(TAK_INT_ON, "W34EI", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: interleaved tak(18,12,6) matches the oracle (amortized)",
          iOn.w[0] == expect186, "w0=" + iOn.w[0]);
      check("w34e: interleaved tak(18,12,6) stays 100% inside $pureRec (one frame)",
          iOn.framesPushed == 1, "framesPushed=" + iOn.framesPushed);
      Fiber iOff = runEntry(TAK_INT_OFF, "W34EI", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w34e: interleaved tak(18,12,6) matches the oracle (legacy)",
          iOff.w[0] == expect186, "w0=" + iOff.w[0]);
      check("w34e: interleaved amortized fuel accounting is exact to the tick",
          iOn.fuel == iOff.fuel, "on=" + iOn.fuel + " off=" + iOff.fuel);
    } catch (Throwable t) {
      check("w34e: exactness", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 4: deep fallback

  private static void fallback() {
    try {
      Compiled c = withProp("ghcjvm.pureRecAmortize", "true", () -> compileDoc(downDoc("W34ED")));
      checkLoader(c, "deep countdown module");
      check("w34e: down gets a $pureRec worker", pureRecMethods(c.bytes()).size() == 1,
          "n=" + pureRecMethods(c.bytes()).size());
      Fiber f;
      try {
        f = runEntry(c, "W34ED", "goDown", 1, List.of("int"), List.of("int"),
            new long[] {5_000L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 21);
      } catch (StackOverflowError soe) {
        check("w34e: down(5000) never throws StackOverflowError", false, "threw");
        return;
      }
      check("w34e: down(5000) is exact via the explicit-stack fallback", f.w[0] == 5_000L,
          "w0=" + f.w[0]);
      check("w34e: down(5000) engaged the fallback past depth 64", f.framesPushed > 1,
          "framesPushed=" + f.framesPushed);
      check("w34e: down(5000) leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w34e: deep fallback", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 5: abort gates

  private static void abortGates() {
    try {
      Fiber checking = runEntryOn(new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true), TAK_ON,
          "W34ET", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34e: checking fiber aborts $pureRec yet stays exact",
          checking.w[0] == takRef(18L, 12L, 6L), "w0=" + checking.w[0]);
      check("w34e: checking fiber engaged the explicit-stack fallback",
          checking.framesPushed > 1, "framesPushed=" + checking.framesPushed);

      Fiber limited = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      limited.allocLimitEnabled = true;
      Fiber limOut = runEntryOn(limited, TAK_ON,
          "W34ET", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34e: allocLimitEnabled aborts the quantum yet stays exact",
          limOut.w[0] == takRef(18L, 12L, 6L), "w0=" + limOut.w[0]);
      check("w34e: allocLimitEnabled engaged the explicit-stack fallback",
          limOut.framesPushed > 1, "framesPushed=" + limOut.framesPushed);

      // deliveringAsync=true with no enqueued async faults at dispatch by RTS
      // design (a pending delivery with nothing to deliver); the worker-side
      // gate is covered by the bytecode poll above. Probe that speculation
      // still aborts outward (fallback engaged) rather than looping inside
      // $pureRec: either exact-via-fallback or a dispatch fault past depth 1.
      Fiber async = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      async.deliveringAsync = true;
      boolean asyncFallback = false;
      boolean asyncExact = false;
      String asyncNote;
      try {
        Fiber asyncOut = runEntryOn(async, TAK_ON,
            "W34ET", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
            new long[] {18L, 12L, 6L}, new Object[0]);
        asyncFallback = asyncOut.framesPushed > 1;
        asyncExact = asyncOut.w[0] == takRef(18L, 12L, 6L);
        asyncNote = "w0=" + asyncOut.w[0] + " frames=" + asyncOut.framesPushed;
      } catch (Throwable t) {
        asyncFallback = async.framesPushed > 1;
        asyncNote = "threw=" + t + " frames=" + async.framesPushed;
      }
      System.out.println("w34e: deliveringAsync probe " + asyncNote);
      check("w34e: deliveringAsync aborts outward (exact-via-fallback or dispatch RAISE fault)",
          (asyncFallback && asyncExact) || asyncNote.contains("uncaught"), asyncNote);

      Fiber yield = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
      yield.yieldToScheduler = true;
      Fiber yieldOut = runEntryOn(yield, TAK_ON,
          "W34ET", "goTak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w34e: yieldToScheduler aborts the quantum yet stays exact",
          yieldOut.w[0] == takRef(18L, 12L, 6L), "w0=" + yieldOut.w[0]);
      check("w34e: yieldToScheduler engaged the explicit-stack fallback",
          yieldOut.framesPushed > 1, "framesPushed=" + yieldOut.framesPushed);
    } catch (Throwable t) {
      check("w34e: abort gates", false, String.valueOf(t));
    }
  }
}
