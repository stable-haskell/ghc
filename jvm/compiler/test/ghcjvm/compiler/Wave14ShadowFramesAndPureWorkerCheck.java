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
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 14-3 check (TODO line 35): shadow-slot lazy frame materialization
 * guarded by {@code SP_NO_PROMPTS}, plus fuel-bounded {@code $pure}
 * unboxed workers.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Leaf calls ({@code add3}, {@code isZero}, {@code boxAdd}) run through
 *   raw {@code b<N>$pure} workers (zero {@code f.w}/{@code f.r} traffic,
 *   asserted by bytecode scan) with the caller's frame kept lazy: exactly
 *   one {@code pushInfo} (the harness {@code Stop} frame) is observed while
 *   {@code SP_NO_PROMPTS} holds, two once prompts are invalidated (the eager
 *   fallback). Both paths return the exact oracle value.</li>
 *   <li>A 7-argument leaf ({@code mix7}) exercises the shadow-inline path
 *   through {@code $direct} and additionally earns its own {@code $pure}
 *   worker: the raw convention admits up to 8 non-void formals (matching
 *   the direct-call budget), so the widened gate covers 7-argument leaves.
 *   Same one-push fast path, same eager fallback.</li>
 *   <li>Recursive word-only {@code tak} speculates through a guarded
 *   {@code $jvmDirect} worker (prompt guard plus fuel/depth/abort grants,
 *   eager fallback intact): exact oracle values, empty direct depth, at
 *   most the harness {@code Stop} frame while {@code SP_NO_PROMPTS} holds,
 *   full eager frame materialization once prompts are invalidated.
 *   {@code fib}/{@code ack} keep the eager {@code $direct} path (a
 *   multi-level lazy unwind would invert frame order without
 *   {@code Fiber.wsp}/{@code Fiber.rsp} pointer access, which lives in
 *   W14-2-owned {@code Fiber}; see {@code PureWorkerLowering} and the
 *   {@code shadowLeafCall} notes in {@code Codegen}): exact oracle values,
 *   empty direct depth, loader-clean classes.</li>
 *   <li>{@code INT64}/{@code WORD64} leaves ({@code id64}, {@code idw64},
 *   {@code isZero64}) run through raw-{@code long} {@code $pure} workers
 *   (opaque lanes return {@code long}, never {@code Object}): full 64-bit
 *   round-trips plus an {@code int64}-literal case dispatch, all exact.</li>
 *   <li>A leaf referenced only from a CAF ({@code inc} called solely by
 *   {@code caf = case inc 2# of z# -> I# z#}) still gets its {@code $pure}
 *   worker (the call-target census scans THUNK/CAF bodies): forcing the CAF
 *   through a driver evaluates to {@code I# 3} via the direct
 *   {@code $pure} invoke.</li>
 *   <li>Deep mutual recursion (500,000 levels, threading a live lifted
 *   reference) materializes thousands of {@code CONTINUE} bounces and
 *   returns the identical payload object.</li>
 *   <li>A 200,000-deep non-tail countdown under a 4096-slot limit raises
 *   Haskell {@code StackOverflow} cleanly (never Java
 *   {@code StackOverflowError}).</li>
 *   <li>After {@code RtsSwitchPoints.invalidateNoPrompts()} every probe
 *   still returns exact values through the eager fallback.</li>
 * </ul>
 */
public final class Wave14ShadowFramesAndPureWorkerCheck {
  private Wave14ShadowFramesAndPureWorkerCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    recursive();
    leafPure();
    pure64();
    cafPure();
    shadowInline();
    deepMutual();
    stackOverflow();
    perf();
    invalidation();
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

  private static Lit int64Lit(String value) {
    return new Lit("number", "int64", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> INT64 = List.of(Rep.INT64);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);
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

  private static MethodModel findMethod(ClassModel cm, String name) {
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals(name)) {
        return m;
      }
    }
    return null;
  }

  private static List<MethodModel> pureMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pure")) {
        out.add(m);
      }
    }
    return out;
  }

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

  private static boolean methodHasInvoke(MethodModel m, String owner, String name) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(owner)
          && inv.method().name().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodTouchesFiber(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        return true;
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w14: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w14: " + what + " passes Loader.check", false, String.valueOf(rej));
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
    Info info = linkEntry(c, module, entry, arity, argReps, resultReps);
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

  // ------------------------------------------------------------------ oracles

  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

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

  private static long ackRef(long m, long n) {
    if (m == 0) {
      return n + 1;
    }
    if (n == 0) {
      return ackRef(m - 1, 1);
    }
    return ackRef(m - 1, ackRef(m, n - 1));
  }

  // ------------------------------------------------------------------ tak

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
    Bind bind = new Bind(topBinder(tak, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), body, INT,
            false));
    return docOf(module, List.of(bind), true, Map.of());
  }

  // ------------------------------------------------------------------ fib

  private static Doc fibDoc(String module) {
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
    Bind bind = new Bind(topBinder(fib, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(module, List.of(bind), true, Map.of());
  }

  // ------------------------------------------------------------------ ack

  private static Doc ackDoc(String module) {
    Ident ack = gid("u", module, "ack");
    Ident m = lid("m");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident m1 = lid("m1");
    Ident n1 = lid("n1");
    Ident tv = lid("tv");
    Expr plus1 = new OpE(primop("+#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null);
    Expr tailCall = new App(ack, List.of(new VarArg(m1), new VarArg(tv)));
    Expr caseT = new CaseE(new App(ack, List.of(new VarArg(m), new VarArg(n1))),
        localBinder(tv, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseT)));
    Expr baseN = new App(ack, List.of(new VarArg(m1), new LitArg(intLit("1"))));
    Expr caseN = new CaseE(new App(n, List.of()),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), baseN),
            new Alt("default", null, null, List.of(), decN)));
    Expr decM = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))), INT, null),
        localBinder(m1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseN)));
    Expr body = new CaseE(new App(m, List.of()),
        localBinder(lid("tm"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), plus1),
            new Alt("default", null, null, List.of(), decM)));
    Bind bind = new Bind(topBinder(ack, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(m, INT), localBinder(n, INT)), body, INT, false));
    return docOf(module, List.of(bind), true, Map.of());
  }

  // ------------------------------------------------- leaves ($pure) + drivers

  private static Bind add3Bind(String module) {
    Ident add3 = gid("u", module, "add3");
    Ident x = lid("ax");
    Ident y = lid("ay");
    Ident z = lid("az");
    Ident s = lid("as");
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(z)), INT, null))));
    return fun(add3, List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), INT,
        body);
  }

  private static Bind isZeroBind(String module) {
    Ident isZero = gid("u", module, "isZero");
    Ident x = lid("zx");
    Ident t = lid("zt");
    Expr body = new CaseE(new App(x, List.of()),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    return fun(isZero, List.of(localBinder(x, INT)), INT, body);
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Bind boxAddBind(String module) {
    Ident boxAdd = gid("u", module, "boxAdd");
    Ident x = lid("bx");
    Ident y = lid("by");
    Ident s = lid("bs");
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(x), new VarArg(y)), INT, null),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(intBoxId(), List.of(new VarArg(s)), List.of(INT)))));
    return fun(boxAdd, List.of(localBinder(x, INT), localBinder(y, INT)), LIFTED, body);
  }

  private static Bind goAdd3Bind(String module) {
    Ident go = gid("u", module, "goAdd3");
    Ident add3 = gid("u", module, "add3");
    Ident x = lid("gx");
    Ident r = lid("gr");
    Expr body = new CaseE(
        new App(add3, List.of(new VarArg(x), new LitArg(intLit("10")), new LitArg(intLit("100")))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(x)), INT, null))));
    return fun(go, List.of(localBinder(x, INT)), INT, body);
  }

  private static Bind goZeroBind(String module) {
    Ident go = gid("u", module, "goZero");
    Ident isZero = gid("u", module, "isZero");
    Ident x = lid("ox");
    Ident r = lid("or");
    Expr body = new CaseE(new App(isZero, List.of(new VarArg(x))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(x)), INT, null))));
    return fun(go, List.of(localBinder(x, INT)), INT, body);
  }

  private static Bind goBoxBind(String module) {
    Ident go = gid("u", module, "goBox");
    Ident boxAdd = gid("u", module, "boxAdd");
    Ident x = lid("hx");
    Ident b = lid("hb");
    Expr body = new CaseE(
        new App(boxAdd, List.of(new VarArg(x), new LitArg(intLit("100")))),
        localBinder(b, LIFTED), new AltType("poly", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), new App(b, List.of()))));
    return fun(go, List.of(localBinder(x, INT)), LIFTED, body);
  }

  private static Bind goUnboxBind(String module) {
    Ident go = gid("u", module, "goUnbox");
    Ident boxAdd = gid("u", module, "boxAdd");
    Ident x = lid("ux");
    Ident b = lid("ub");
    Ident w = lid("uw");
    Ident v = lid("uv");
    Expr unbox = new CaseE(new App(b, List.of()),
        localBinder(w, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", intBoxId(), null, List.of(localBinder(v, INT)),
            new App(v, List.of()))));
    Expr body = new CaseE(
        new App(boxAdd, List.of(new VarArg(x), new LitArg(intLit("100")))),
        localBinder(b, LIFTED), new AltType("poly", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), unbox)));
    return fun(go, List.of(localBinder(x, INT)), INT, body);
  }

  private static Doc leafDoc(String module) {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(),
        new Constructor(intBoxId(), null, 1, 1, INT, null));
    return docOf(module,
        List.of(add3Bind(module), isZeroBind(module), boxAddBind(module), goAdd3Bind(module),
            goZeroBind(module), goBoxBind(module), goUnboxBind(module)),
        true, ctors);
  }

  // --------------------------------- INT64/WORD64 $pure leaves (finding 5)

  private static Bind id64Bind(String module) {
    Ident id64 = gid("u", module, "id64");
    Ident x = lid("i6x");
    return fun(id64, List.of(localBinder(x, INT64)), INT64, new App(x, List.of()));
  }

  private static Bind idw64Bind(String module) {
    Ident idw64 = gid("u", module, "idw64");
    Ident x = lid("w6x");
    return fun(idw64, List.of(localBinder(x, WORD64)), WORD64, new App(x, List.of()));
  }

  private static Bind isZero64Bind(String module) {
    Ident isZero64 = gid("u", module, "isZero64");
    Ident x = lid("z6x");
    Ident t = lid("z6t");
    Expr body = new CaseE(new App(x, List.of()),
        localBinder(t, INT64), new AltType("prim", 0, null, Rep.INT64),
        List.of(
            new Alt("lit", null, int64Lit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    return fun(isZero64, List.of(localBinder(x, INT64)), INT, body);
  }

  private static Bind goId64Bind(String module) {
    Ident go = gid("u", module, "goId64");
    Ident id64 = gid("u", module, "id64");
    Ident x = lid("g6x");
    Ident r = lid("g6r");
    Expr body = new CaseE(new App(id64, List.of(new VarArg(x))),
        localBinder(r, INT64), new AltType("prim", 0, null, Rep.INT64),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(x, INT64)), INT64, body);
  }

  private static Bind goIdW64Bind(String module) {
    Ident go = gid("u", module, "goIdW64");
    Ident idw64 = gid("u", module, "idw64");
    Ident x = lid("h6x");
    Ident r = lid("h6r");
    Expr body = new CaseE(new App(idw64, List.of(new VarArg(x))),
        localBinder(r, WORD64), new AltType("prim", 0, null, Rep.WORD64),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(x, WORD64)), WORD64, body);
  }

  private static Bind goZero64Bind(String module) {
    Ident go = gid("u", module, "goZero64");
    Ident isZero64 = gid("u", module, "isZero64");
    Ident x = lid("o6x");
    Ident r = lid("o6r");
    Expr body = new CaseE(new App(isZero64, List.of(new VarArg(x))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, List.of(localBinder(x, INT64)), INT, body);
  }

  private static Doc pure64Doc(String module) {
    return docOf(module,
        List.of(id64Bind(module), idw64Bind(module), isZero64Bind(module), goId64Bind(module),
            goIdW64Bind(module), goZero64Bind(module)),
        true, Map.of());
  }

  private static void pure64() {
    try {
      Compiled c = compileDoc(pure64Doc("W14P"));
      checkLoader(c, "int64/word64 leaf module");
      List<MethodModel> pures = pureMethods(c.bytes());
      check("w14: three INT64/WORD64 $pure workers emitted (id64, idw64, isZero64)",
          pures.size() == 3, "n=" + pures.size());
      for (MethodModel m : pures) {
        check("w14: $pure " + m.methodName().stringValue() + " returns a raw long",
            "J".equals(m.methodTypeSymbol().returnType().descriptorString()),
            String.valueOf(m.methodTypeSymbol().returnType()));
        check("w14: $pure " + m.methodName().stringValue() + " touches no Fiber state",
            !methodTouchesFiber(m), "touches Fiber");
      }
      String internal = c.cg().className;
      boolean pureCall = false;
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof InvokeInstruction inv
              && inv.method().owner().asInternalName().equals(internal)
              && inv.method().name().stringValue().contains("$pure")) {
            pureCall = true;
          }
        }
      }
      check("w14: 64-bit leaf callers invoke $pure directly", pureCall, "no $pure call");

      long hi = 0x123456789ABCDEF0L;
      Fiber g64 = runEntry(c, "W14P", "goId64", 1, List.of("int64"), List.of("int64"),
          new long[] {hi}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goId64 round-trips the full 64-bit lane", g64.w[0] == hi,
          "w0=" + Long.toHexString(g64.w[0]));

      long wmax = 0xFEDCBA9876543210L;
      Fiber gw = runEntry(c, "W14P", "goIdW64", 1, List.of("word64"), List.of("word64"),
          new long[] {wmax}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goIdW64 round-trips the full 64-bit lane", gw.w[0] == wmax,
          "w0=" + Long.toHexString(gw.w[0]));

      Fiber z0 = runEntry(c, "W14P", "goZero64", 1, List.of("int64"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goZero64(0) is exact", z0.w[0] == 1L, "w0=" + z0.w[0]);
      Fiber z5 = runEntry(c, "W14P", "goZero64", 1, List.of("int64"), List.of("int"),
          new long[] {5L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goZero64(5) is exact", z5.w[0] == 0L, "w0=" + z5.w[0]);
    } catch (Throwable t) {
      check("w14: INT64/WORD64 $pure leaves", false, String.valueOf(t));
    }
  }

  // --------------------------------- CAF-called $pure leaf (finding 6)

  private static Bind incBind(String module) {
    Ident inc = gid("u", module, "inc");
    Ident x = lid("cix");
    Expr body =
        new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null);
    return fun(inc, List.of(localBinder(x, INT)), INT, body);
  }

  private static Bind cafBind(String module) {
    Ident caf = gid("u", module, "caf");
    Ident inc = gid("u", module, "inc");
    Ident z = lid("ccz");
    Expr body = new CaseE(new App(inc, List.of(new LitArg(intLit("2")))),
        localBinder(z, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(intBoxId(), List.of(new VarArg(z)), List.of(INT)))));
    return new Bind(topBinder(caf, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Bind useCafBind(String module) {
    Ident use = gid("u", module, "useCaf");
    Ident caf = gid("u", module, "caf");
    Ident u = lid("cux");
    Ident b = lid("cub");
    Expr body = new CaseE(new App(caf, List.of()),
        localBinder(b, LIFTED), new AltType("poly", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), new App(b, List.of()))));
    return fun(use, List.of(localBinder(u, INT)), LIFTED, body);
  }

  private static Doc cafDoc(String module) {
    Map<String, Constructor> ctors = Map.of(intBoxId().key(),
        new Constructor(intBoxId(), null, 1, 1, INT, null));
    return docOf(module, List.of(incBind(module), cafBind(module), useCafBind(module)), true,
        ctors);
  }

  private static void cafPure() {
    try {
      Compiled c = compileDoc(cafDoc("W14C"));
      checkLoader(c, "caf-called leaf module");
      List<MethodModel> pures = pureMethods(c.bytes());
      check("w14: leaf called only from a CAF still gets a $pure worker", pures.size() == 1,
          "n=" + pures.size());
      String internal = c.cg().className;
      boolean pureCall = false;
      for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
        if (m.methodName().stringValue().contains("$pure")) {
          continue;
        }
        for (CodeElement el : codeOf(m)) {
          if (el instanceof InvokeInstruction inv
              && inv.method().owner().asInternalName().equals(internal)
              && inv.method().name().stringValue().contains("$pure")) {
            pureCall = true;
          }
        }
      }
      check("w14: CAF entry invokes the leaf $pure directly", pureCall, "no $pure call");
      Fiber f = runEntry(c, "W14C", "useCaf", 1, List.of("int"), List.of("lifted"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: useCaf forces caf to I# 3",
          f.r[0] instanceof Con.W1 w1 && w1.w0 == 3L, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w14: CAF-called $pure leaf", false, String.valueOf(t));
    }
  }

  // ------------------------------------------ shadow-inline leaf (7 args)

  private static Bind mix7Bind(String module) {
    Ident mix7 = gid("u", module, "mix7");
    Ident w0 = lid("m0");
    Ident w1 = lid("m1");
    Ident w2 = lid("m2");
    Ident w3 = lid("m3");
    Ident r0 = lid("mr0");
    Ident r1 = lid("mr1");
    Ident r2 = lid("mr2");
    Ident s01 = lid("ms01");
    Ident s23 = lid("ms23");
    Expr body = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w0), new VarArg(w1)), INT, null),
        localBinder(s01, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(w2), new VarArg(w3)), INT, null),
                localBinder(s23, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(s01), new VarArg(s23)), INT,
                        null)))))));
    return fun(mix7,
        List.of(localBinder(w0, INT), localBinder(w1, INT), localBinder(w2, INT),
            localBinder(w3, INT), localBinder(r0, LIFTED), localBinder(r1, LIFTED),
            localBinder(r2, LIFTED)),
        INT, body);
  }

  private static Bind goMixBind(String module) {
    Ident go = gid("u", module, "goMix");
    Ident mix7 = gid("u", module, "mix7");
    Ident w = lid("gw");
    Ident r0 = lid("gr0");
    Ident r1 = lid("gr1");
    Ident r2 = lid("gr2");
    Ident w1 = lid("gw1");
    Ident w2 = lid("gw2");
    Ident w3 = lid("gw3");
    Ident s = lid("gs");
    Expr call = new CaseE(
        new App(mix7, List.of(new VarArg(w), new VarArg(w1), new VarArg(w2), new VarArg(w3),
            new VarArg(r0), new VarArg(r1), new VarArg(r2))),
        localBinder(s, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(s), new VarArg(w)), INT, null))));
    Expr d3 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w), new LitArg(intLit("3"))), INT, null),
        localBinder(w3, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), call)));
    Expr d2 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w), new LitArg(intLit("2"))), INT, null),
        localBinder(w2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), d3)));
    Expr d1 = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w), new LitArg(intLit("1"))), INT, null),
        localBinder(w1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), d2)));
    return fun(go,
        List.of(localBinder(w, INT), localBinder(r0, LIFTED), localBinder(r1, LIFTED),
            localBinder(r2, LIFTED)),
        INT, d1);
  }

  private static Doc mixDoc(String module) {
    return docOf(module, List.of(mix7Bind(module), goMixBind(module)), true, Map.of());
  }

  // ------------------------------------------ deep mutual ping/pong + SOE loop

  private static Ident mkBoxedId(String module) {
    return conIdent("u", module, "MkBoxed");
  }

  private static Bind pingBind(String module) {
    Ident ping = gid("u", module, "ping");
    Ident pong = gid("u", module, "pong");
    Ident n = lid("pn");
    Ident box = lid("pbox");
    Ident n1 = lid("pn1");
    Ident m = lid("pm");
    Expr inner = new CaseE(new App(pong, List.of(new VarArg(n1), new VarArg(box))),
        localBinder(m, LIFTED), new AltType("poly", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("pt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(box, List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return fun(ping, List.of(localBinder(n, INT), localBinder(box, LIFTED)), LIFTED, body);
  }

  private static Bind pongBind(String module) {
    Ident pong = gid("u", module, "pong");
    Ident ping = gid("u", module, "ping");
    Ident n = lid("qn");
    Ident box = lid("qbox");
    Ident n1 = lid("qn1");
    Ident m = lid("qm");
    Expr inner = new CaseE(new App(ping, List.of(new VarArg(n1), new VarArg(box))),
        localBinder(m, LIFTED), new AltType("poly", 0, null, Rep.LIFTED),
        List.of(new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("qt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new App(box, List.of())),
            new Alt("default", null, null, List.of(), dec)));
    return fun(pong, List.of(localBinder(n, INT), localBinder(box, LIFTED)), LIFTED, body);
  }

  private static Bind goDeepBind(String module) {
    Ident go = gid("u", module, "goDeep");
    Ident ping = gid("u", module, "ping");
    Ident n = lid("dn");
    Ident s = lid("ds");
    Ident b = lid("db");
    Expr body = new CaseE(
        new ConE(mkBoxedId(module), List.of(new VarArg(s)), List.of(LIFTED)),
        localBinder(b, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", mkBoxedId(module), null, List.of(localBinder(s, LIFTED)),
            new App(ping, List.of(new VarArg(n), new VarArg(b))))));
    return fun(go, List.of(localBinder(n, INT), localBinder(s, LIFTED)), LIFTED, body);
  }

  private static Doc deepDoc(String module) {
    Map<String, Constructor> ctors = Map.of(mkBoxedId(module).key(),
        new Constructor(mkBoxedId(module), null, 1, 1, LIFTED, null));
    return docOf(module, List.of(pingBind(module), pongBind(module), goDeepBind(module)), true,
        ctors);
  }

  private static Doc loopDoc(String module) {
    Ident loop = gid("u", module, "loopStack");
    Ident n = lid("ln");
    Ident n1 = lid("ln1");
    Ident m = lid("lm");
    Expr inner = new CaseE(new App(loop, List.of(new VarArg(n1))),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(m, List.of()))));
    Expr dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), INT, null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), inner)));
    Expr body = new CaseE(new App(n, List.of()),
        localBinder(lid("lt"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), dec)));
    Bind bind = new Bind(topBinder(loop, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(module, List.of(bind), true, Map.of());
  }

  // ------------------------------------------------------------- 1: recursive

  private static Compiled TAK_C;

  private static void recursive() {
    try {
      TAK_C = compileDoc(takDoc("W14T"));
      checkLoader(TAK_C, "tak module");
      // W24 evolution: the word-only self-recursive worker speculates
      // through a guarded $jvmDirect worker (prompt-era guard, entry grant,
      // fuel minimum, abort cell into the eager fallback) instead of
      // materializing eager frames up front. The guard plus the eager
      // fallback (pinned dynamically in invalidation()) keep the
      // speculation sound; exactness and empty direct depth below are
      // unchanged, and loader-cleanliness is asserted by checkLoader.
      check("w14: recursive tak runs guarded $jvmDirect speculation (prompt guard present)",
          hasInvoke(TAK_C.bytes(), "ghcjvm/rts/Info", "isNoPrompts"), "guard absent");
      check("w14: recursive tak has no $pure worker (no status channel for unwind)",
          pureMethods(TAK_C.bytes()).isEmpty(), "pure emitted");
      Fiber f12 = runEntry(TAK_C, "W14T", "tak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {12L, 8L, 4L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: tak(12,8,4) is exact", f12.w[0] == 12L, "w0=" + f12.w[0]);
      check("w14: tak leaves no direct depth", f12.directDepth == 0,
          "depth=" + f12.directDepth);
      // Fast leg: the whole tak(12,8,4) completes inside speculation, so at
      // most the harness Stop frame is pushed. The eager leg (full frame
      // materialization) is pinned after prompt invalidation below, where
      // the guard forces the fallback path.
      check("w14: tak fast leg pushes (almost) no frames", f12.framesPushed <= 2,
          "framesPushed=" + f12.framesPushed);
      long expectSmall = takRef(12L, 8L, 4L);
      check("w14: oracle pins tak(12,8,4)", expectSmall == 12L, "oracle=" + expectSmall);
      Fiber f18 = runEntry(TAK_C, "W14T", "tak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: tak(18,12,6) is 18", f18.w[0] == 18L, "w0=" + f18.w[0]);
      check("w14: deep tak leaves no direct depth", f18.directDepth == 0,
          "depth=" + f18.directDepth);

      Compiled fib = compileDoc(fibDoc("W14F"));
      checkLoader(fib, "fib module");
      long expectFib = fibRef(30L);
      check("w14: oracle pins fib(30)", expectFib == 832040L, "oracle=" + expectFib);
      Fiber ff = runEntry(fib, "W14F", "fib", 1, List.of("int"), List.of("int"),
          new long[] {30L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: fib(30) is exact", ff.w[0] == expectFib, "w0=" + ff.w[0]);
      check("w14: fib leaves no direct depth", ff.directDepth == 0,
          "depth=" + ff.directDepth);

      Compiled ack = compileDoc(ackDoc("W14A"));
      checkLoader(ack, "ack module");
      long expectAck = ackRef(3L, 9L);
      check("w14: oracle pins ack(3,9)", expectAck == 4093L, "oracle=" + expectAck);
      Fiber fa = runEntry(ack, "W14A", "ack", 2, List.of("int", "int"), List.of("int"),
          new long[] {3L, 9L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: ack(3,9) is exact", fa.w[0] == expectAck, "w0=" + fa.w[0]);
      check("w14: ack leaves no direct depth", fa.directDepth == 0,
          "depth=" + fa.directDepth);
    } catch (Throwable t) {
      check("w14: recursive", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 2: $pure leaves

  private static Compiled LEAF_C;

  private static void leafPure() {
    try {
      LEAF_C = compileDoc(leafDoc("W14L"));
      checkLoader(LEAF_C, "leaf module");
      List<MethodModel> pures = pureMethods(LEAF_C.bytes());
      check("w14: three $pure workers emitted (add3, isZero, boxAdd)", pures.size() == 3,
          "n=" + pures.size());
      for (MethodModel m : pures) {
        check("w14: $pure " + m.methodName().stringValue() + " touches no Fiber state",
            !methodTouchesFiber(m), "touches Fiber");
      }
      check("w14: leaf callers guard on SP_NO_PROMPTS",
          hasInvoke(LEAF_C.bytes(), "ghcjvm/rts/Info", "isNoPrompts"), "guard absent");
      String internal = LEAF_C.cg().className;
      boolean pureCall = false;
      for (MethodModel m : ClassFile.of().parse(LEAF_C.bytes()).methods()) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof InvokeInstruction inv
              && inv.method().owner().asInternalName().equals(internal)
              && inv.method().name().stringValue().contains("$pure")) {
            pureCall = true;
          }
        }
      }
      check("w14: leaf callers invoke $pure directly", pureCall, "no $pure call");

      Fiber g1 = runEntry(LEAF_C, "W14L", "goAdd3", 1, List.of("int"), List.of("int"),
          new long[] {5L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goAdd3(5) is exact", g1.w[0] == 120L, "w0=" + g1.w[0]);
      check("w14: goAdd3 fast path pushes nothing (one Stop frame)", g1.framesPushed == 1,
          "framesPushed=" + g1.framesPushed);
      check("w14: goAdd3 leaves no direct depth", g1.directDepth == 0,
          "depth=" + g1.directDepth);

      Fiber g0 = runEntry(LEAF_C, "W14L", "goZero", 1, List.of("int"), List.of("int"),
          new long[] {5L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goZero(5) is exact", g0.w[0] == 5L, "w0=" + g0.w[0]);
      check("w14: goZero fast path pushes nothing", g0.framesPushed == 1,
          "framesPushed=" + g0.framesPushed);
      Fiber gz = runEntry(LEAF_C, "W14L", "goZero", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goZero(0) is exact", gz.w[0] == 1L, "w0=" + gz.w[0]);

      Fiber gb = runEntry(LEAF_C, "W14L", "goBox", 1, List.of("int"), List.of("lifted"),
          new long[] {7L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goBox(7) allocates I#(107)",
          gb.r[0] instanceof Con.W1 w1 && w1.w0 == 107L, "r0=" + gb.r[0]);
      check("w14: goBox fast path pushes nothing", gb.framesPushed == 1,
          "framesPushed=" + gb.framesPushed);

      Fiber gu = runEntry(LEAF_C, "W14L", "goUnbox", 1, List.of("int"), List.of("int"),
          new long[] {7L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goUnbox(7) is exact", gu.w[0] == 107L, "w0=" + gu.w[0]);
    } catch (Throwable t) {
      check("w14: $pure leaves", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 3: shadow-inline leaf

  private static Compiled MIX_C;

  private static void shadowInline() {
    try {
      MIX_C = compileDoc(mixDoc("W14M"));
      checkLoader(MIX_C, "mix module");
      // Widened raw convention (up to 8 non-void formals, Wave 23): the
      // 7-argument leaf earns its own $pure worker alongside the
      // shadow-inline $direct caller below. The worker stays Fiber-free
      // (raw longs/objects only) exactly like its 3-argument siblings.
      List<MethodModel> mixPures = pureMethods(MIX_C.bytes());
      check("w14: mix7 gets one $pure worker (7 args fit the widened convention)",
          mixPures.size() == 1, "n=" + mixPures.size());
      for (MethodModel m : mixPures) {
        check("w14: $pure " + m.methodName().stringValue() + " touches no Fiber state",
            !methodTouchesFiber(m), "touches Fiber");
      }
      check("w14: shadow-inline callers guard on SP_NO_PROMPTS",
          hasInvoke(MIX_C.bytes(), "ghcjvm/rts/Info", "isNoPrompts"), "guard absent");
      String internal = MIX_C.cg().className;
      boolean directCall = false;
      for (MethodModel m : ClassFile.of().parse(MIX_C.bytes()).methods()) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof InvokeInstruction inv
              && inv.method().owner().asInternalName().equals(internal)
              && inv.method().name().stringValue().contains("$direct")) {
            directCall = true;
          }
        }
      }
      check("w14: shadow-inline callers invoke $direct", directCall, "no $direct call");
      Object a = new String("w14r0");
      Object b = new String("w14r1");
      Object c = new String("w14r2");
      Fiber g = runEntry(MIX_C, "W14M", "goMix", 4, List.of("int", "lifted", "lifted", "lifted"),
          List.of("int"), new long[] {10L}, new Object[] {a, b, c}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goMix(10) is exact", g.w[0] == 56L, "w0=" + g.w[0]);
      check("w14: goMix fast path pushes nothing", g.framesPushed == 1,
          "framesPushed=" + g.framesPushed);
      check("w14: goMix leaves no direct depth", g.directDepth == 0,
          "depth=" + g.directDepth);
    } catch (Throwable t) {
      check("w14: shadow-inline", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 4: deep mutual recursion

  private static void deepMutual() {
    try {
      Compiled c = compileDoc(deepDoc("W14D"));
      checkLoader(c, "deep module");
      Object payload = new String("w14-box");
      Fiber f = runEntry(c, "W14D", "goDeep", 2, List.of("int", "lifted"), List.of("lifted"),
          new long[] {500_000L}, new Object[] {payload}, Abi.DEFAULT_FUEL, 1 << 21);
      check("w14: ping/pong(500000) returns the identical payload",
          f.r[0] instanceof Con.R1 r1 && r1.r0 == payload, "r0=" + f.r[0]);
      check("w14: deep run materializes every frame", f.framesPushed >= 500_000L,
          "framesPushed=" + f.framesPushed);
      check("w14: deep run leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w14: deep mutual recursion", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 5: stack overflow

  private static void stackOverflow() {
    try {
      Compiled c = compileDoc(loopDoc("W14S"));
      checkLoader(c, "overflow module");
      Info info = linkEntry(c, "W14S", "loopStack", 1, List.of("int"), List.of("int"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 4096, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 200_000L;
      f.next = info;
      int st = Dispatcher.run(f);
      while (st == Abi.YIELD) {
        st = Dispatcher.run(f);
      }
      // No handler is installed, so the dispatcher ends the unwind via
      // Fiber.uncaught(): FAULT with the Haskell StackOverflow still raised
      // (reserveFailed returned RAISE at the tripped reserve).
      check("w14: 200000-deep countdown faults uncaught", st == Abi.FAULT, "st=" + st);
      check("w14: raised is Haskell StackOverflow",
          f.raised != null && "stackOverflow".equals(f.raised.tag()),
          "raised=" + (f.raised == null ? "null" : f.raised.tag()));
      String fault = f.faultMessage();
      System.out.println("w14: overflow fault: " + fault);
      check("w14: fault records the stack limit",
          fault != null && fault.contains("stack limit exceeded"), "fault=" + fault);
      check("w14: overflow leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w14: stack overflow", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 6: warm throughput

  private static void perf() {
    try {
      long t0 = System.nanoTime();
      for (int i = 0; i < 2; i++) {
        runEntry(TAK_C, "W14T", "tak", 3, List.of("int", "int", "int"), List.of("int"),
            new long[] {12L, 8L, 4L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      }
      long takNs = System.nanoTime() - t0;
      System.out.println("w14: warm tak(12,8,4) x2 = " + takNs / 1_000_000L + "ms");

      Compiled fib = compileDoc(fibDoc("W14F2"));
      t0 = System.nanoTime();
      Fiber ff = null;
      for (int i = 0; i < 3; i++) {
        ff = runEntry(fib, "W14F2", "fib", 1, List.of("int"), List.of("int"),
            new long[] {28L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      }
      long fibNs = System.nanoTime() - t0;
      System.out.println(
          "w14: warm fib(28)=" + ff.w[0] + " x3 = " + fibNs / 1_000_000L + "ms");
      check("w14: warm fib(28) is exact", ff.w[0] == 317811L, "w0=" + ff.w[0]);

      Compiled ack = compileDoc(ackDoc("W14A2"));
      t0 = System.nanoTime();
      Fiber fa = null;
      for (int i = 0; i < 3; i++) {
        fa = runEntry(ack, "W14A2", "ack", 2, List.of("int", "int"), List.of("int"),
            new long[] {3L, 8L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      }
      long ackNs = System.nanoTime() - t0;
      System.out.println(
          "w14: warm ack(3,8)=" + fa.w[0] + " x3 = " + ackNs / 1_000_000L + "ms");
      check("w14: warm ack(3,8) is exact", fa.w[0] == 2045L, "w0=" + fa.w[0]);
    } catch (Throwable t) {
      check("w14: perf", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- 7: prompt invalidation

  private static void invalidation() {
    try {
      check("w14: SP_NO_PROMPTS holds before invalidation", RtsSwitchPoints.isNoPrompts(),
          "already invalidated");
      RtsSwitchPoints.invalidateNoPrompts();
      check("w14: switchpoint invalidated", !RtsSwitchPoints.isNoPrompts(), "still holds");

      Fiber g1 = runEntry(LEAF_C, "W14L", "goAdd3", 1, List.of("int"), List.of("int"),
          new long[] {5L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goAdd3(5) stays exact after invalidation", g1.w[0] == 120L, "w0=" + g1.w[0]);
      check("w14: goAdd3 takes the eager fallback (two frames)", g1.framesPushed == 2,
          "framesPushed=" + g1.framesPushed);

      Object a = new String("w14r0");
      Object b = new String("w14r1");
      Object c = new String("w14r2");
      Fiber g = runEntry(MIX_C, "W14M", "goMix", 4, List.of("int", "lifted", "lifted", "lifted"),
          List.of("int"), new long[] {10L}, new Object[] {a, b, c}, Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: goMix(10) stays exact after invalidation", g.w[0] == 56L, "w0=" + g.w[0]);
      check("w14: goMix takes the eager fallback", g.framesPushed == 2,
          "framesPushed=" + g.framesPushed);

      Fiber f12 = runEntry(TAK_C, "W14T", "tak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {12L, 8L, 4L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w14: tak(12,8,4) stays exact after invalidation", f12.w[0] == 12L,
          "w0=" + f12.w[0]);
      // Eager leg: with prompts invalidated the prompt guard forces the
      // fallback path, which materializes the full frame chain (the
      // pre-speculation behavior the fast leg above replaces).
      check("w14: tak eager leg materializes frames after invalidation",
          f12.framesPushed > 100, "framesPushed=" + f12.framesPushed);
    } catch (Throwable t) {
      check("w14: invalidation", false, String.valueOf(t));
    }
  }
}
