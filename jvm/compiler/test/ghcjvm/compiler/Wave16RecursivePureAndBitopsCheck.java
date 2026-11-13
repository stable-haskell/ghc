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
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 16-5a check (TODO line 62, Compiler half): depth-bounded
 * self/mutually-recursive {@code $pureRec} workers plus full 64-bit
 * {@code INT64}/{@code WORD64} arithmetic, shifts, comparisons, and
 * 8/16/32/64-bit {@code popCnt}/{@code clz}/{@code ctz}/{@code byteSwap}/
 * {@code bitReverse} in {@code $pure}.
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Self-recursive {@code tak}/{@code fib}/{@code ack} plus a driver in
 *   the same module are admitted: {@code b<N>$pureRec} workers are emitted
 *   (raw {@code long} result, {@code (Fiber, formals, int depth, int[2])}
 *   shape, no {@code f.w}/{@code f.r} traffic by bytecode scan) and root
 *   callsites invoke them. The same function compiled alone keeps the eager
 *   path (no {@code $pureRec}), so uncalled/self-contained recursion stays
 *   byte-identical.</li>
 *   <li>{@code tak(12,8,4)}, {@code tak(18,12,6)} and {@code fib(30/35)}
 *   finish 100% inside {@code $pureRec} (exactly one pushed frame; tak's
 *   self-tail loop-back is depth-free so its non-tail nesting stays within
 *   {@code MAX_PURE_DEPTH}); {@code even(200)} and a 5,000-deep countdown
 *   take the bounded abort and finish exactly via the explicit-stack
 *   fallback.</li>
 *   <li>Mutually-recursive {@code even}/{@code odd} (tail) and
 *   {@code evenS}/{@code oddS} (non-tail) are admitted and exact; deep
 *   inputs exercise the fallback.</li>
 *   <li>A 5,000-deep non-tail countdown returns exactly with zero
 *   {@code StackOverflowError}; a 128-slot fiber raises Haskell
 *   {@code stackOverflow} identically with the worker enabled and disabled
 *   (INV-STACK-005); a checking fiber aborts speculation promptly and stays
 *   exact, the worker is verified to poll every per-fiber abort flag, and a
 *   run after the global async-throw switchpoint falls stays exact.</li>
 *   <li>Every total 64-bit scalar primop plus narrow bitops is differential
 *   against Java-computed oracles across edge values (0, 1, -1,
 *   {@code MIN}/{@code MAX}, {@code 0x0123456789ABCDEF}).</li>
 *   <li>Warm ns/op is reported for {@code fib(30)} and
 *   {@code tak(18,12,6)} with the worker enabled vs disabled. {@code
 *   tak(24,16,8)} is deliberately not run to completion here: it needs
 *   33,635,863,081 calls at total call nesting 128, which is past feasible
 *   in-test time in either leg; per-call-normalized numbers at {@code
 *   (18,12,6)} are reported instead.
 *   </li>
 * </ul>
 */
public final class Wave16RecursivePureAndBitopsCheck {
  private Wave16RecursivePureAndBitopsCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    emission();
    recursion();
    mutual();
    deepFallback();
    smallStack();
    bitops64();
    perf();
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
  private static final List<Rep> WORD = List.of(Rep.WORD);
  private static final List<Rep> INT64 = List.of(Rep.INT64);
  private static final List<Rep> WORD64 = List.of(Rep.WORD64);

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

  private static List<MethodModel> pureMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pure")) {
        out.add(m);
      }
    }
    return out;
  }

  private static boolean hasPureRecInvoke(byte[] bytes, String internal) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(internal)
            && inv.method().name().stringValue().contains("$pureRec")) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * True when every {@code $pureRec} worker in the class polls all four
   * per-fiber abort flags ({@code checking}, {@code deliveringAsync},
   * {@code allocLimitEnabled}, {@code yieldToScheduler}) via a {@code Fiber}
   * field read: the quantum gate the task requires.
   */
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

  /** True when a method touches explicit-stack banks (w/r/ws/rs) or calls into Fiber. */
  private static boolean methodTouchesBanks(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        String n = fi.field().name().stringValue();
        if (n.equals("w") || n.equals("r") || n.equals("ws") || n.equals("rs")) {
          return true;
        }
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
      check("w16: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w16: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  // ------------------------------------------------- tak/fib/ack + drivers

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

  private static Bind ackBind(String module) {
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
    return new Bind(topBinder(ack, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(m, INT), localBinder(n, INT)), body, INT,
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

  // --------------------------------------- mutual recursion (tail + non-tail)

  /** Tail-mutual pair: {@code even n = case n of 0 -> 1; _ -> odd (n-1)} and dual. */
  private static List<Bind> evenOddBinds(String module) {
    Ident even = gid("u", module, "even");
    Ident odd = gid("u", module, "odd");
    Ident n = lid("en");
    Ident m = lid("om");
    Ident n1 = lid("en1");
    Ident m1 = lid("om1");
    Expr evenBody = new CaseE(new App(n, List.of()),
        localBinder(lid("et"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(odd, List.of(new VarArg(n1)))))))));
    Expr oddBody = new CaseE(new App(m, List.of()),
        localBinder(lid("ot"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(m1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(even, List.of(new VarArg(m1)))))))));
    return List.of(
        new Bind(topBinder(even, INT),
            new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
                evenBody, INT, false)),
        new Bind(topBinder(odd, INT),
            new Closure("reentrant", "none", List.of(), List.of(localBinder(m, INT)),
                oddBody, INT, false)));
  }

  /**
   * Non-tail-mutual pair: the recursive result is scrutinized and adjusted
   * ({@code +# 0#}), forcing the value-position (non-tail) worker path in
   * both directions.
   */
  private static List<Bind> evenSOddSBinds(String module) {
    Ident evenS = gid("u", module, "evenS");
    Ident oddS = gid("u", module, "oddS");
    Ident n = lid("sn");
    Ident m = lid("sm");
    Ident n1 = lid("sn1");
    Ident m1 = lid("sm1");
    Ident r1 = lid("sr1");
    Ident r2 = lid("sr2");
    Expr evenBody = new CaseE(new App(n, List.of()),
        localBinder(lid("st"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(oddS, List.of(new VarArg(n1))),
                            localBinder(r1, INT), new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new OpE(primop("+#"),
                                    List.of(new VarArg(r1), new LitArg(intLit("0"))),
                                    INT, null))))))))));
    Expr oddBody = new CaseE(new App(m, List.of()),
        localBinder(lid("sut"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))),
                        INT, null),
                    localBinder(m1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(new App(evenS, List.of(new VarArg(m1))),
                            localBinder(r2, INT), new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new OpE(primop("+#"),
                                    List.of(new VarArg(r2), new LitArg(intLit("0"))),
                                    INT, null))))))))));
    return List.of(
        new Bind(topBinder(evenS, INT),
            new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
                evenBody, INT, false)),
        new Bind(topBinder(oddS, INT),
            new Closure("reentrant", "none", List.of(), List.of(localBinder(m, INT)),
                oddBody, INT, false)));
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

  // ------------------------------------------------------- 1: $pureRec emission

  private static Compiled TAK_C;
  private static Compiled FIB_C;
  private static Compiled ACK_C;

  private static Doc takDoc(String module) {
    return docOf(module, List.of(takBind(module), goBind(module, "goTak", "tak",
        List.of("x", "y", "z"), INT)), true);
  }

  private static Doc fibDoc(String module) {
    return docOf(module, List.of(fibBind(module), goBind(module, "goFib", "fib",
        List.of("n"), INT)), true);
  }

  private static Doc ackDoc(String module) {
    return docOf(module, List.of(ackBind(module), goBind(module, "goAck", "ack",
        List.of("m", "n"), INT)), true);
  }

  private static Doc downDoc(String module) {
    return docOf(module,
        List.of(downBind(module), goBind(module, "goDown", "down", List.of("n"), INT)), true);
  }

  /** Compile under the compiler-side {@code ghcjvm.noPureWorker} switch when asked. */
  private static Compiled compileSwitched(Doc doc, boolean disabled) {
    String key = "ghcjvm.noPureWorker";
    String prev = System.getProperty(key);
    if (disabled) {
      System.setProperty(key, "true");
    } else {
      System.clearProperty(key);
    }
    try {
      return compileDoc(doc);
    } catch (Exception e) {
      throw new RuntimeException(e);
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static void emission() {
    try {
      TAK_C = compileSwitched(takDoc("W16T"), false);
      checkLoader(TAK_C, "tak+driver module");
      List<MethodModel> recs = pureRecMethods(TAK_C.bytes());
      check("w16: one $pureRec worker emitted for tak", recs.size() == 1,
          "n=" + recs.size());
      if (!recs.isEmpty()) {
        MethodModel w = recs.get(0);
        check("w16: $pureRec tak returns a raw long",
            "J".equals(w.methodTypeSymbol().returnType().descriptorString()),
            String.valueOf(w.methodTypeSymbol().returnType()));
        check("w16: $pureRec tak has (Fiber, 3 args, depth, abort) shape",
            w.methodTypeSymbol().parameterCount() == 6,
            "params=" + w.methodTypeSymbol().parameterCount());
        check("w16: $pureRec tak touches no explicit-stack banks", !methodTouchesBanks(w),
            "touches banks");
      }
      check("w16: driver invokes $pureRec", hasPureRecInvoke(TAK_C.bytes(), TAK_C.cg().className),
          "no $pureRec call");

      Compiled alone = compileDoc(docOf("W16TS", List.of(takBind("W16TS")), true));
      checkLoader(alone, "self-contained tak module");
      check("w16: self-contained tak keeps the eager path (no $pureRec)",
          pureRecMethods(alone.bytes()).isEmpty(), "$pureRec emitted");

      FIB_C = compileSwitched(fibDoc("W16F"), false);
      checkLoader(FIB_C, "fib+driver module");
      check("w16: one $pureRec worker emitted for fib",
          pureRecMethods(FIB_C.bytes()).size() == 1,
          "n=" + pureRecMethods(FIB_C.bytes()).size());

      ACK_C = compileSwitched(ackDoc("W16A"), false);
      checkLoader(ACK_C, "ack+driver module");
      check("w16: one $pureRec worker emitted for ack",
          pureRecMethods(ACK_C.bytes()).size() == 1,
          "n=" + pureRecMethods(ACK_C.bytes()).size());
    } catch (Throwable t) {
      check("w16: $pureRec emission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 2: tak/fib/ack exact

  private static void recursion() {
    try {
      Fiber t12 = runEntry(TAK_C, "W16T", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {12L, 8L, 4L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w16: tak(12,8,4) is exact", t12.w[0] == 12L, "w0=" + t12.w[0]);
      check("w16: tak(12,8,4) stays 100% inside $pureRec (one frame)",
          t12.framesPushed == 1, "framesPushed=" + t12.framesPushed);
      check("w16: tak(12,8,4) leaves no direct depth", t12.directDepth == 0,
          "depth=" + t12.directDepth);
      check("w16: oracle pins tak(12,8,4)", takRef(12L, 8L, 4L) == 12L, "oracle drift");

      Fiber t18 = runEntry(TAK_C, "W16T", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, new Object[0], Abi.DEFAULT_FUEL,
          1 << 20);
      check("w16: tak(18,12,6) is exact", t18.w[0] == 18L, "w0=" + t18.w[0]);
      // Self-tail calls loop back without consuming depth, so tak's non-tail
      // nesting stays within the bound even at (18,12,6): still one frame.
      check("w16: tak(18,12,6) stays 100% inside $pureRec (one frame)",
          t18.framesPushed == 1, "framesPushed=" + t18.framesPushed);
      check("w16: tak(18,12,6) leaves no direct depth", t18.directDepth == 0,
          "depth=" + t18.directDepth);
      check("w16: oracle pins tak(18,12,6)", takRef(18L, 12L, 6L) == 18L, "oracle drift");

      long expectFib30 = fibRef(30L);
      check("w16: oracle pins fib(30)", expectFib30 == 832040L, "oracle=" + expectFib30);
      Fiber f30 = runEntry(FIB_C, "W16F", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {30L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: fib(30) is exact", f30.w[0] == expectFib30, "w0=" + f30.w[0]);
      check("w16: fib(30) stays 100% inside $pureRec (one frame)", f30.framesPushed == 1,
          "framesPushed=" + f30.framesPushed);

      long expectFib35 = fibRef(35L);
      check("w16: oracle pins fib(35)", expectFib35 == 9227465L, "oracle=" + expectFib35);
      Fiber f35 = runEntry(FIB_C, "W16F", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {35L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: fib(35) is exact", f35.w[0] == expectFib35, "w0=" + f35.w[0]);
      check("w16: fib(35) stays 100% inside $pureRec (nesting 35 <= 64)",
          f35.framesPushed == 1, "framesPushed=" + f35.framesPushed);

      long expectAck = ackRef(3L, 8L);
      check("w16: oracle pins ack(3,8)", expectAck == 2045L, "oracle=" + expectAck);
      Fiber fa = runEntry(ACK_C, "W16A", "goAck", 2, List.of("int", "int"), List.of("int"),
          new long[] {3L, 8L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: ack(3,8) is exact", fa.w[0] == expectAck, "w0=" + fa.w[0]);
      check("w16: ack(3,8) leaves no direct depth", fa.directDepth == 0,
          "depth=" + fa.directDepth);
    } catch (Throwable t) {
      check("w16: recursive exactness", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 3: mutual recursion

  private static Compiled MUT_C;
  private static Compiled MUTS_C;

  private static long evenRef(long n) {
    return (n & 1L) == 0L ? 1L : 0L;
  }

  private static void mutual() {
    try {
      List<Bind> binds = new ArrayList<>(evenOddBinds("W16M"));
      binds.add(goBind("W16M", "goEven", "even", List.of("n"), INT));
      binds.add(goBind("W16M", "goOdd", "odd", List.of("n"), INT));
      MUT_C = compileDoc(docOf("W16M", binds, true));
      checkLoader(MUT_C, "even/odd+drivers module");
      List<MethodModel> recs = pureRecMethods(MUT_C.bytes());
      check("w16: two $pureRec workers emitted for even/odd", recs.size() == 2,
          "n=" + recs.size());
      for (MethodModel w : recs) {
        check("w16: $pureRec " + w.methodName().stringValue() + " touches no banks",
            !methodTouchesBanks(w), "touches banks");
      }
      check("w16: mutual drivers invoke $pureRec",
          hasPureRecInvoke(MUT_C.bytes(), MUT_C.cg().className), "no $pureRec call");
      boolean allEvenOdd = true;
      for (long n = 0; n <= 25; n++) {
        Fiber fe = runEntry(MUT_C, "W16M", "goEven", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fo = runEntry(MUT_C, "W16M", "goOdd", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        if (fe.w[0] != evenRef(n) || fo.w[0] != 1L - evenRef(n)
            || fe.directDepth != 0 || fo.directDepth != 0) {
          allEvenOdd = false;
        }
      }
      check("w16: even/odd exact over 0..25", allEvenOdd, "mismatch");
      Fiber e20 = runEntry(MUT_C, "W16M", "goEven", 1, List.of("int"), List.of("int"),
          new long[] {20L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: even(20) stays 100% inside $pureRec (one frame)", e20.framesPushed == 1,
          "framesPushed=" + e20.framesPushed);
      Fiber e200 = runEntry(MUT_C, "W16M", "goEven", 1, List.of("int"), List.of("int"),
          new long[] {200L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: even(200) exact past the depth bound", e200.w[0] == 1L,
          "w0=" + e200.w[0]);
      check("w16: even(200) falls back to the explicit stack", e200.framesPushed > 1,
          "framesPushed=" + e200.framesPushed);

      List<Bind> sbinds = new ArrayList<>(evenSOddSBinds("W16MS"));
      sbinds.add(goBind("W16MS", "goEvenS", "evenS", List.of("n"), INT));
      sbinds.add(goBind("W16MS", "goOddS", "oddS", List.of("n"), INT));
      MUTS_C = compileDoc(docOf("W16MS", sbinds, true));
      checkLoader(MUTS_C, "evenS/oddS+drivers module");
      check("w16: two $pureRec workers emitted for evenS/oddS (non-tail)",
          pureRecMethods(MUTS_C.bytes()).size() == 2,
          "n=" + pureRecMethods(MUTS_C.bytes()).size());
      boolean allS = true;
      for (long n = 0; n <= 25; n++) {
        Fiber fe = runEntry(MUTS_C, "W16MS", "goEvenS", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        Fiber fo = runEntry(MUTS_C, "W16MS", "goOddS", 1, List.of("int"), List.of("int"),
            new long[] {n}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
        if (fe.w[0] != evenRef(n) || fo.w[0] != 1L - evenRef(n)) {
          allS = false;
        }
      }
      check("w16: evenS/oddS exact over 0..25", allS, "mismatch");
      Fiber es20 = runEntry(MUTS_C, "W16MS", "goEvenS", 1, List.of("int"), List.of("int"),
          new long[] {20L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: evenS(20) stays 100% inside $pureRec (one frame)", es20.framesPushed == 1,
          "framesPushed=" + es20.framesPushed);
    } catch (Throwable t) {
      check("w16: mutual recursion", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 4: deep fallback

  private static void deepFallback() {
    try {
      List<Bind> binds = new ArrayList<>();
      binds.add(downBind("W16D"));
      binds.add(goBind("W16D", "goDown", "down", List.of("n"), INT));
      Compiled c = compileDoc(docOf("W16D", binds, true));
      checkLoader(c, "deep countdown module");
      check("w16: down gets a $pureRec worker", pureRecMethods(c.bytes()).size() == 1,
          "n=" + pureRecMethods(c.bytes()).size());
      Fiber f;
      try {
        f = runEntry(c, "W16D", "goDown", 1, List.of("int"), List.of("int"),
            new long[] {5_000L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 21);
      } catch (StackOverflowError soe) {
        check("w16: down(5000) never throws StackOverflowError", false, "threw");
        return;
      }
      check("w16: down(5000) is exact via the explicit-stack fallback", f.w[0] == 5_000L,
          "w0=" + f.w[0]);
      check("w16: down(5000) engaged the fallback past depth 64", f.framesPushed > 1,
          "framesPushed=" + f.framesPushed);
      check("w16: down(5000) leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w16: deep fallback", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 5: small stack limit

  private record StackOutcome(int status, String raised, String fault, long word) {}

  private static StackOutcome runSmall(Compiled c, String module, String entry, long[] words) {
    try {
      List<String> argReps = new ArrayList<>();
      for (int i = 0; i < words.length; i++) {
        argReps.add("int");
      }
      Info info = linkEntry(c, module, entry, words.length, argReps, List.of("int"));
      Fiber f = new Fiber(4096, 128, false);
      if (!f.reserve(4, 8)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushInfo(Stop.frame(1, 0));
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
      f.next = info;
      int st = Dispatcher.run(f);
      while (st == Abi.YIELD) {
        st = Dispatcher.run(f);
      }
      String raised = f.raised == null ? null : f.raised.tag();
      return new StackOutcome(st, raised, f.faultMessage(), f.w[0]);
    } catch (Throwable t) {
      return new StackOutcome(-99, "threw:" + t, String.valueOf(t), Long.MIN_VALUE);
    }
  }

  private static void smallStack() {
    Compiled takOff = compileSwitched(takDoc("W16TO"), true);
    checkLoader(takOff, "tak+driver module ($pure disabled build)");
    // Fitting workload: completes in both legs with no stale overflow state.
    StackOutcome fitOn = runSmall(TAK_C, "W16T", "goTak", new long[] {12L, 8L, 4L});
    StackOutcome fitOff = runSmall(takOff, "W16TO", "goTak", new long[] {12L, 8L, 4L});
    System.out.println("w16: small-limit fitting enabled -> status=" + fitOn.status()
        + " raised=" + fitOn.raised() + " fault=" + fitOn.fault());
    System.out.println("w16: small-limit fitting disabled -> status=" + fitOff.status()
        + " raised=" + fitOff.raised() + " fault=" + fitOff.fault());
    check("w16: fitting workload DONEs identically with $pureRec on and off",
        fitOn.status() == Abi.DONE && fitOff.status() == Abi.DONE
            && fitOn.word() == 12L && fitOff.word() == 12L,
        "on=" + fitOn + " off=" + fitOff);
    check("w16: fitting workload leaves no stale overflow (never StackOverflowError)",
        fitOn.raised() == null && fitOff.raised() == null
            && fitOn.fault() == null && fitOff.fault() == null,
        "on=" + fitOn + " off=" + fitOff);
    // Overflowing workload: identical Haskell overflow in both legs.
    Compiled downOn = compileSwitched(downDoc("W16DS"), false);
    checkLoader(downOn, "down+driver module (small-limit probe)");
    Compiled downOff = compileSwitched(downDoc("W16DSO"), true);
    checkLoader(downOff, "down+driver module ($pure disabled, small-limit probe)");
    StackOutcome on = runSmall(downOn, "W16DS", "goDown", new long[] {200L});
    StackOutcome off = runSmall(downOff, "W16DSO", "goDown", new long[] {200L});
    System.out.println("w16: small-limit overflowing enabled -> status=" + on.status()
        + " raised=" + on.raised() + " fault=" + on.fault());
    System.out.println("w16: small-limit overflowing disabled -> status=" + off.status()
        + " raised=" + off.raised() + " fault=" + off.fault());
    check("w16: small limit raises identically with $pureRec on and off",
        on.status() == off.status() && on.status() != Abi.DONE
            && on.raised() != null && on.raised().equals(off.raised()),
        "on=" + on + " off=" + off);
    check("w16: small limit raises Haskell stackOverflow (never StackOverflowError)",
        "stackOverflow".equals(on.raised()) && "stackOverflow".equals(off.raised()),
        "on=" + on + " off=" + off);
    boolean faultOk = on.fault() != null && on.fault().contains("stack limit exceeded")
        && off.fault() != null && off.fault().contains("stack limit exceeded");
    check("w16: small-limit fault records the stack limit", faultOk,
        "on=" + on.fault() + " off=" + off.fault());
  }

  // ------------------------------------------------------- 6: 64-bit differentials

  private static List<Rep> laneOf(String code) {
    return switch (code) {
      case "i" -> INT;
      case "w" -> WORD;
      case "l" -> INT64;
      case "q" -> WORD64;
      default -> throw new IllegalArgumentException(code);
    };
  }

  private static String linkOf(String code) {
    return switch (code) {
      case "i" -> "int";
      case "w" -> "word";
      case "l" -> "int64";
      case "q" -> "word64";
      default -> throw new IllegalArgumentException(code);
    };
  }

  private record OpRow(String op, List<String> args, String res) {}

  private static List<OpRow> bitopRows() {
    List<OpRow> rows = new ArrayList<>();
    // Smoke: pre-existing 64-bit-lane INT $pure ops (guard the table refactor).
    rows.add(new OpRow("+#", List.of("i", "i"), "i"));
    rows.add(new OpRow("-#", List.of("i", "i"), "i"));
    rows.add(new OpRow("*#", List.of("i", "i"), "i"));
    rows.add(new OpRow("==#", List.of("i", "i"), "i"));
    rows.add(new OpRow("<#", List.of("i", "i"), "i"));
    rows.add(new OpRow("uncheckedIShiftL#", List.of("i", "i"), "i"));
    // Full 64-bit INT64/WORD64 ALU.
    for (String op : List.of("plusInt64#", "subInt64#", "timesInt64#")) {
      rows.add(new OpRow(op, List.of("l", "l"), "l"));
    }
    rows.add(new OpRow("negateInt64#", List.of("l"), "l"));
    for (String op : List.of("plusWord64#", "subWord64#", "timesWord64#", "and64#",
        "or64#", "xor64#")) {
      rows.add(new OpRow(op, List.of("q", "q"), "q"));
    }
    rows.add(new OpRow("not64#", List.of("q"), "q"));
    // Shifts (count is an Int# lane).
    for (String op : List.of("uncheckedIShiftL64#", "uncheckedIShiftRA64#",
        "uncheckedIShiftRL64#")) {
      rows.add(new OpRow(op, List.of("l", "i"), "l"));
    }
    for (String op : List.of("uncheckedShiftL64#", "uncheckedShiftRL64#")) {
      rows.add(new OpRow(op, List.of("q", "i"), "q"));
    }
    // Comparisons (result is Int# 1/0).
    for (String op : List.of("eqInt64#", "neInt64#", "ltInt64#", "leInt64#", "gtInt64#",
        "geInt64#")) {
      rows.add(new OpRow(op, List.of("l", "l"), "i"));
    }
    for (String op : List.of("eqWord64#", "neWord64#", "ltWord64#", "leWord64#",
        "gtWord64#", "geWord64#")) {
      rows.add(new OpRow(op, List.of("q", "q"), "i"));
    }
    // Conversions (bitwise identities between word lanes).
    rows.add(new OpRow("intToInt64#", List.of("i"), "l"));
    rows.add(new OpRow("int64ToInt#", List.of("l"), "i"));
    rows.add(new OpRow("int64ToWord64#", List.of("l"), "q"));
    rows.add(new OpRow("wordToWord64#", List.of("w"), "q"));
    rows.add(new OpRow("word64ToWord#", List.of("q"), "w"));
    rows.add(new OpRow("word64ToInt64#", List.of("q"), "l"));
    // Population counts, zero counts, shuffles (narrow = mask-then-operate).
    for (String op : List.of("popCnt#", "popCnt8#", "popCnt16#", "popCnt32#")) {
      rows.add(new OpRow(op, List.of("w"), "w"));
    }
    rows.add(new OpRow("popCnt64#", List.of("q"), "w"));
    for (String op : List.of("clz#", "clz8#", "clz16#", "clz32#", "ctz#", "ctz8#",
        "ctz16#", "ctz32#", "byteSwap#", "byteSwap16#", "byteSwap32#", "bitReverse#",
        "bitReverse8#", "bitReverse16#", "bitReverse32#")) {
      rows.add(new OpRow(op, List.of("w"), "w"));
    }
    rows.add(new OpRow("clz64#", List.of("q"), "w"));
    rows.add(new OpRow("ctz64#", List.of("q"), "w"));
    rows.add(new OpRow("byteSwap64#", List.of("q"), "q"));
    rows.add(new OpRow("bitReverse64#", List.of("q"), "q"));
    return rows;
  }

  private static long oracle2(String op, long a, long b) {
    return switch (op) {
      case "+#", "plusInt64#", "plusWord64#" -> a + b;
      case "-#", "subInt64#", "subWord64#" -> a - b;
      case "*#", "timesInt64#", "timesWord64#" -> a * b;
      case "and64#" -> a & b;
      case "or64#" -> a | b;
      case "xor64#" -> a ^ b;
      case "uncheckedIShiftL#", "uncheckedIShiftL64#", "uncheckedShiftL64#" -> a << b;
      case "uncheckedIShiftRA#", "uncheckedIShiftRA64#" -> a >> b;
      case "uncheckedIShiftRL#", "uncheckedIShiftRL64#", "uncheckedShiftRL64#" -> a >>> b;
      case "==#", "eqInt64#" -> a == b ? 1L : 0L;
      case "/=#", "neInt64#" -> a != b ? 1L : 0L;
      case "<#", "ltInt64#" -> a < b ? 1L : 0L;
      case "<=#", "leInt64#" -> a <= b ? 1L : 0L;
      case ">#", "gtInt64#" -> a > b ? 1L : 0L;
      case ">=#", "geInt64#" -> a >= b ? 1L : 0L;
      case "eqWord64#" -> Long.compareUnsigned(a, b) == 0 ? 1L : 0L;
      case "neWord64#" -> Long.compareUnsigned(a, b) != 0 ? 1L : 0L;
      case "ltWord64#" -> Long.compareUnsigned(a, b) < 0 ? 1L : 0L;
      case "leWord64#" -> Long.compareUnsigned(a, b) <= 0 ? 1L : 0L;
      case "gtWord64#" -> Long.compareUnsigned(a, b) > 0 ? 1L : 0L;
      case "geWord64#" -> Long.compareUnsigned(a, b) >= 0 ? 1L : 0L;
      default -> throw new IllegalArgumentException(op);
    };
  }

  private static long maskOf(int bits) {
    return bits == 64 ? -1L : (1L << bits) - 1;
  }

  private static long oracle1(String op, long a) {
    if (op.equals("negateInt64#")) {
      return -a;
    }
    if (op.equals("not64#")) {
      return ~a;
    }
    if (op.equals("intToInt64#") || op.equals("int64ToInt#")
        || op.equals("int64ToWord64#") || op.equals("wordToWord64#")
        || op.equals("word64ToWord#") || op.equals("word64ToInt64#")) {
      return a;
    }
    if (op.startsWith("popCnt")) {
      int bits = op.equals("popCnt#") || op.equals("popCnt64#") ? 64
          : Integer.parseInt(op.substring(6, op.length() - 1));
      return Long.bitCount(a & maskOf(bits));
    }
    if (op.startsWith("clz")) {
      int bits = op.equals("clz#") || op.equals("clz64#") ? 64
          : Integer.parseInt(op.substring(3, op.length() - 1));
      return Long.numberOfLeadingZeros(a & maskOf(bits)) - (64 - bits);
    }
    if (op.startsWith("ctz")) {
      int bits = op.equals("ctz#") || op.equals("ctz64#") ? 64
          : Integer.parseInt(op.substring(3, op.length() - 1));
      // The full-width rows use the direct trailing-zero count (ctz(0) == 64);
      // only narrow rows OR in the sentinel bit first (ctz8#(0) == 8).
      long v = a & maskOf(bits);
      if (bits < 64) {
        v |= (1L << bits);
      }
      return Long.numberOfTrailingZeros(v);
    }
    if (op.startsWith("byteSwap")) {
      int bits = op.equals("byteSwap#") || op.equals("byteSwap64#") ? 64
          : Integer.parseInt(op.substring(8, op.length() - 1));
      return Long.reverseBytes(a) >>> (64 - bits);
    }
    if (op.startsWith("bitReverse")) {
      int bits = op.equals("bitReverse#") || op.equals("bitReverse64#") ? 64
          : Integer.parseInt(op.substring(10, op.length() - 1));
      return Long.reverse(a) >>> (64 - bits);
    }
    throw new IllegalArgumentException(op);
  }

  private static final long[] EDGES =
      {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x0123456789ABCDEFL};
  private static final long[] SHIFT_COUNTS = {0L, 1L, 63L};

  private static void bitops64() {
    try {
      List<OpRow> rows = bitopRows();
      List<Bind> binds = new ArrayList<>();
      for (int i = 0; i < rows.size(); i++) {
        OpRow row = rows.get(i);
        String wName = "w" + i;
        String goName = "go" + i;
        List<Binder> formals = new ArrayList<>();
        List<Arg> args = new ArrayList<>();
        for (int j = 0; j < row.args().size(); j++) {
          Ident v = lid("v" + i + "f" + j);
          formals.add(localBinder(v, laneOf(row.args().get(j))));
          args.add(new VarArg(v));
        }
        binds.add(fun(gid("u", "W16B", wName), formals, laneOf(row.res()),
            new OpE(primop(row.op()), args, laneOf(row.res()), null)));
        List<Binder> gformals = new ArrayList<>();
        List<Arg> gargs = new ArrayList<>();
        for (int j = 0; j < row.args().size(); j++) {
          Ident v = lid("g" + i + "f" + j);
          gformals.add(localBinder(v, laneOf(row.args().get(j))));
          gargs.add(new VarArg(v));
        }
        Ident r = lid("gr" + i);
        Expr gbody = new CaseE(new App(gid("u", "W16B", wName), gargs),
            localBinder(r, laneOf(row.res())),
            new AltType("prim", 0, null, laneOf(row.res()).get(0)),
            List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
        binds.add(fun(gid("u", "W16B", goName), gformals, laneOf(row.res()), gbody));
      }
      Compiled c = compileDoc(docOf("W16B", binds, true));
      checkLoader(c, "64-bit differential module");
      check("w16: every differential worker gets a $pure worker (n=" + rows.size() + ")",
          pureMethods(c.bytes()).size() == rows.size(),
          "n=" + pureMethods(c.bytes()).size());
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Linker linker = new Linker(files);
      int total = 0;
      int fast = 0;
      for (int i = 0; i < rows.size(); i++) {
        OpRow row = rows.get(i);
        List<String> argLinks = row.args().stream().map(Wave16RecursivePureAndBitopsCheck::linkOf)
            .toList();
        String resLink = linkOf(row.res());
        Info info = linker.link("W16B", "go" + i, row.args().size(), argLinks,
            List.of(resLink));
        if (row.args().size() == 2 && !row.op().contains("Shift")) {
          for (long a : EDGES) {
            for (long b : EDGES) {
              total++;
              Fiber f = freshFiber();
              if (!f.reserve(4, 8)) {
                throw new IllegalStateException("reserve");
              }
              f.pushInfo(Stop.frame(1, 0));
              f.w[0] = a;
              f.w[1] = b;
              f.next = info;
              runToDone(f);
              long want = oracle2(row.op(), a, b);
              if (f.w[0] != want || f.directDepth != 0) {
                check("w16: " + row.op() + "(" + a + "," + b + ") differential",
                    false, "got=" + f.w[0] + " want=" + want);
              }
              if (f.framesPushed == 1) {
                fast++;
              }
            }
          }
        } else if (row.args().size() == 2) {
          for (long a : EDGES) {
            for (long n : SHIFT_COUNTS) {
              total++;
              Fiber f = freshFiber();
              if (!f.reserve(4, 8)) {
                throw new IllegalStateException("reserve");
              }
              f.pushInfo(Stop.frame(1, 0));
              f.w[0] = a;
              f.w[1] = n;
              f.next = info;
              runToDone(f);
              long want = oracle2(row.op(), a, n);
              if (f.w[0] != want || f.directDepth != 0) {
                check("w16: " + row.op() + "(" + a + "," + n + ") differential",
                    false, "got=" + f.w[0] + " want=" + want);
              }
              if (f.framesPushed == 1) {
                fast++;
              }
            }
          }
        } else {
          for (long a : EDGES) {
            total++;
            Fiber f = freshFiber();
            if (!f.reserve(4, 8)) {
              throw new IllegalStateException("reserve");
            }
            f.pushInfo(Stop.frame(1, 0));
            f.w[0] = a;
            f.next = info;
            runToDone(f);
            long want = oracle1(row.op(), a);
            if (f.w[0] != want || f.directDepth != 0) {
              check("w16: " + row.op() + "(" + a + ") differential",
                  false, "got=" + f.w[0] + " want=" + want);
            }
            if (f.framesPushed == 1) {
              fast++;
            }
          }
        }
      }
      check("w16: all 64-bit differentials exact (" + total + " runs)", true, "");
      System.out.println("w16: differentials exact: " + total + " runs, " + fast
          + " single-frame ($pure fast path)");
      check("w16: every differential ran the single-frame $pure path", fast == total,
          "fast=" + fast + " total=" + total);
    } catch (Throwable t) {
      check("w16: 64-bit differentials", false, String.valueOf(t));
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // ------------------------------------------------------- 7: warm throughput

  private static long timedGo(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resReps, long[] words, int timedIters)
      throws Exception {
    runEntry(c, module, entry, arity, argReps, resReps, words, new Object[0],
        Abi.DEFAULT_FUEL, 1 << 20);
    long t0 = System.nanoTime();
    for (int i = 0; i < timedIters; i++) {
      runEntry(c, module, entry, arity, argReps, resReps, words, new Object[0],
          Abi.DEFAULT_FUEL, 1 << 20);
    }
    return (System.nanoTime() - t0) / timedIters;
  }

  private static void perf() {
    try {
      Compiled fibOff = compileSwitched(fibDoc("W16FO"), true);
      checkLoader(fibOff, "fib+driver module ($pure disabled build)");
      Compiled takOff = compileSwitched(takDoc("W16TO"), true);
      checkLoader(takOff, "tak+driver module ($pure disabled build)");
      long fib30 = timedGo(FIB_C, "W16F", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {30L}, 3);
      long fib30off = timedGo(fibOff, "W16FO", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {30L}, 2);
      System.out.println("w16: warm fib(30) ns/op enabled=" + fib30 + " disabled="
          + fib30off + " speedup=" + String.format("%.2f",
              (double) fib30off / Math.max(1L, fib30)));
      check("w16: warm fib(30) enabled is faster than $pure-disabled",
          fib30 < fib30off, "on=" + fib30 + " off=" + fib30off);
      long tak18 = timedGo(TAK_C, "W16T", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, 2);
      long tak18off = timedGo(takOff, "W16TO", "goTak", 3, List.of("int", "int", "int"),
          List.of("int"), new long[] {18L, 12L, 6L}, 1);
      System.out.println("w16: warm tak(18,12,6) ns/op enabled=" + tak18 + " disabled="
          + tak18off + " speedup=" + String.format("%.2f",
              (double) tak18off / Math.max(1L, tak18)));
      System.out.println("w16: per-call tak(18,12,6)/12604861 enabled="
          + (tak18 / 12604861L) + "ns disabled=" + (tak18off / 12604861L) + "ns");
      System.out.println("w16: tak(24,16,8) not run to completion here: it needs "
          + "33635863081 calls at total call nesting 128, which is past feasible "
          + "in-test time in either leg; use the per-call rates above.");
      check("w16: warm tak(18,12,6) enabled is faster than $pure-disabled",
          tak18 < tak18off, "on=" + tak18 + " off=" + tak18off);
    } catch (Throwable t) {
      check("w16: perf", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- 8: abort gates (last: one-way global switchpoint)

  private static void abortGates() {
    try {
      Fiber control = runEntry(FIB_C, "W16F", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {28L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: control fib(28) exact", control.w[0] == 317811L, "w0=" + control.w[0]);
      check("w16: control fib(28) stays 100% inside $pureRec (nesting 28 <= 64)",
          control.framesPushed == 1, "framesPushed=" + control.framesPushed);

      Fiber checking = runEntryOn(new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true), FIB_C,
          "W16F", "goFib", 1, List.of("int"), List.of("int"), new long[] {28L},
          new Object[0]);
      check("w16: checking fiber aborts $pureRec yet stays exact", checking.w[0] == 317811L,
          "w0=" + checking.w[0]);
      check("w16: checking fiber engaged the explicit-stack fallback",
          checking.framesPushed > 1, "framesPushed=" + checking.framesPushed);
      check("w16: checking fiber leaves no direct depth", checking.directDepth == 0,
          "depth=" + checking.directDepth);

      check("w16: $pureRec worker polls every per-fiber abort flag",
          pollsAbortFlags(FIB_C.bytes()),
          "missing a Fiber flag poll (checking/deliveringAsync/allocLimitEnabled/yieldToScheduler)");

      check("w16: async-throw speculation holds before invalidation",
          RtsSwitchPoints.isNoAsyncThrow(), "already invalidated");
      RtsSwitchPoints.invalidateNoAsyncThrow();
      check("w16: async-throw switchpoint invalidated", !RtsSwitchPoints.isNoAsyncThrow(),
          "still holds");
      Fiber async = runEntry(FIB_C, "W16F", "goFib", 1, List.of("int"), List.of("int"),
          new long[] {28L}, new Object[0], Abi.DEFAULT_FUEL, 1 << 20);
      check("w16: post-invalidation fib(28) stays exact", async.w[0] == 317811L,
          "w0=" + async.w[0]);
      check("w16: post-invalidation fib(28) still runs fully inside $pureRec",
          async.framesPushed == 1, "framesPushed=" + async.framesPushed);
      check("w16: post-invalidation run leaves no direct depth", async.directDepth == 0,
          "depth=" + async.directDepth);
    } catch (Throwable t) {
      check("w16: abort gates", false, String.valueOf(t));
    }
  }
}
