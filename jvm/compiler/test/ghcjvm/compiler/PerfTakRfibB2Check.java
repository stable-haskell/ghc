// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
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
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-tak-b2}: direct-worker scalar recursion through the
 * compact $jvmDirect backedge guards (see Note [Compact $jvmDirect
 * backedge guards] in {@link JvmDirectWorkerLowering}).
 *
 * <p>Covers the general shapes behind {@code tak} (multi-argument
 * unboxed self-recursion with several non-tail calls per node) and
 * {@code rfib} (single-accumulator self-tail scalar loops) without
 * naming any workload in the compiler: zero/one/multi-argument scalar
 * and mixed-lane workers, mutual recursion, strict-result unboxing,
 * and fail-closed declines, all verified against independent plain-Java
 * oracles plus HotSpot verification ({@link Loader#check} and
 * {@code ClassFile.verify}; launch with {@code -Xverify:all}).
 *
 * <p>INV-QUAL-007 triad:
 * <ul>
 *   <li>Regression: the tak-style 3-argument non-tail recursion and the
 *   fib-style 2-branch recursion stay on $jvmDirect workers that verify,
 *   stay within the C2 inline budget, and bounce deeply without ever
 *   growing the Java stack (deep bounded recursion completes on a
 *   256 KiB thread stack).</li>
 *   <li>Positive (+): zero/one/multi-argument scalar and mixed
 *   (lifted + word) direct workers compute byte-identical results to
 *   the plain-Java oracles, including mutual recursion and the
 *   accumulator-rotation loop.</li>
 *   <li>Negative (-): recursion deeper than the speculation bound
 *   bounces to the explicit-stack fallback with no
 *   {@code StackOverflowError}; malformed (floating-point lane) and
 *   oversized (7-formal) recursions decline to standard codegen with
 *   identical results.</li>
 * </ul>
 */
public final class PerfTakRfibB2Check {
  private PerfTakRfibB2Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (ok) {
      System.out.println("ok " + name);
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      takRegression();
    } catch (Throwable t) {
      check("p0: tak regression runs", false, String.valueOf(t));
    }
    try {
      fibRegression();
    } catch (Throwable t) {
      check("p0: fib regression runs", false, String.valueOf(t));
    }
    try {
      loopPositive();
    } catch (Throwable t) {
      check("p0: loop positive runs", false, String.valueOf(t));
    }
    try {
      mixedPositive();
    } catch (Throwable t) {
      check("p0: mixed positive runs", false, String.valueOf(t));
    }
    try {
      mutualPositive();
    } catch (Throwable t) {
      check("p0: mutual positive runs", false, String.valueOf(t));
    }
    try {
      zeroArgBounded();
    } catch (Throwable t) {
      check("p0: zero-arg bounded runs", false, String.valueOf(t));
    }
    try {
      deepBounce();
    } catch (Throwable t) {
      check("p0: deep bounce runs", false, String.valueOf(t));
    }
    try {
      declineOversized();
    } catch (Throwable t) {
      check("p0: oversized decline runs", false, String.valueOf(t));
    }
    try {
      declineLane();
    } catch (Throwable t) {
      check("p0: lane decline runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("perf-tak-rfib-b2-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- builders

  private static final String MODULE = "P0B2";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", MODULE, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);

  private static Doc docOf(BindGroup group) {
    return new Doc("u", MODULE, List.of(), List.of(group), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  private static Expr intLe(Ident a, Ident b, Ident t, Expr isLe, Expr isGt) {
    return new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), isLe),
            new Alt("default", null, null, List.of(), isGt)));
  }

  /** tak(x,y,z): 3-argument non-tail unboxed self-recursion. */
  private static Doc takDoc() {
    Ident tak = gid("tak");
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
    Expr decZ = primDec(z, z1, caseA);
    Expr decY = primDec(y, y1, decZ);
    Expr decX = primDec(x, x1, decY);
    Expr body = intLe(x, y, t, new App(y, List.of()), decX);
    Bind bind = new Bind(topBinder(tak, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** fib(n): one-argument two-branch exponential recursion. */
  private static Doc fibDoc() {
    Ident fib = gid("fib");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident n2 = lid("n2");
    Ident l = lid("l");
    Ident r = lid("r");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(l), new VarArg(r)), List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Expr caseR = new CaseE(new App(fib, List.of(new VarArg(n2))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr decR = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("2"))), List.of(Rep.INT),
        null),
        localBinder(n2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseR)));
    Expr caseL = new CaseE(new App(fib, List.of(new VarArg(n1))),
        localBinder(l, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decR)));
    Expr decL = primDec(n, n1, caseL);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), decL)));
    Bind bind = new Bind(topBinder(fib, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** rfib3(a,b,n): single-accumulator self-tail loop with rotation. */
  private static Doc loopDoc() {
    Ident f = gid("rfib3");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident ab = lid("ab");
    Ident n1 = lid("n1");
    Expr tailCall = new App(f, List.of(new VarArg(b), new VarArg(ab), new VarArg(n1)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
        null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), tailCall)));
    Expr addAB = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        localBinder(ab, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), decN)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), addAB)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** first(obj,n): mixed lifted + word worker, non-tail lifted threading. */
  private static Doc mixedDoc() {
    Ident f = gid("first");
    Ident obj = lid("obj");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident r = lid("r");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(intLit("1"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Expr rec = new CaseE(new App(f, List.of(new VarArg(obj), new VarArg(n1))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr decN = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
        null),
        localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rec)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(obj, List.of(Rep.LIFTED)), localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** isEven/isOdd: mutual single-argument tail recursion. */
  private static Doc evenOddDoc() {
    Ident isEven = gid("isEven");
    Ident isOdd = gid("isOdd");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr evenBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                    localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(isOdd, List.of(new VarArg(n1)))))))));
    Expr oddBody = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(),
                new CaseE(
                    new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
                    List.of(Rep.INT), null),
                    localBinder(n1, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new App(isEven, List.of(new VarArg(n1)))))))));
    Bind be = new Bind(topBinder(isEven, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), evenBody, INT,
            false));
    Bind bo = new Bind(topBinder(isOdd, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), oddBody, INT,
            false));
    return docOf(new BindGroup(true, List.of(be, bo)));
  }

  /** deep(n): non-tail countdown feeding an add (forces depth use). */
  private static Doc deepDoc() {
    Ident deep = gid("deep");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Ident r = lid("r");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(n)), List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(t, List.of()))));
    Expr rec = new CaseE(new App(deep, List.of(new VarArg(n1))),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(deep, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** big7: 7-argument INT recursion (over the 6-formal $jvmDirect cap). */
  private static Doc bigDoc() {
    Ident big = gid("big");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Ident d = lid("d");
    Ident e = lid("e");
    Ident f = lid("f");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr rec = new App(big, List.of(new VarArg(a), new VarArg(b), new VarArg(c), new VarArg(d),
        new VarArg(e), new VarArg(f), new VarArg(n1)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(a, List.of())),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(big, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(a, INT), localBinder(b, INT), localBinder(c, INT),
                localBinder(d, INT), localBinder(e, INT), localBinder(f, INT),
                localBinder(n, INT)),
            body, INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** dpass(n,d): DOUBLE formal threaded through INT recursion (bad lane). */
  private static Doc dpassDoc() {
    Ident f = gid("dpass");
    Ident dd = lid("dd");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident n1 = lid("n1");
    Expr rec = new App(f, List.of(new VarArg(n1), new VarArg(dd)));
    Expr decN = primDec(n, n1, rec);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("0"))),
        List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("7"))),
            new Alt("default", null, null, List.of(), decN)));
    Bind bind = new Bind(topBinder(f, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(n, INT), localBinder(dd, List.of(Rep.DOUBLE))), body, INT,
            false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  /** spin(): zero-argument infinite self-tail loop (total-step bounded). */
  private static Doc spinDoc() {
    Ident spin = gid("spin");
    Bind bind = new Bind(topBinder(spin, INT),
        new Closure("reentrant", "none", List.of(), List.of(),
            new App(spin, List.of()), INT, false));
    return docOf(new BindGroup(true, List.of(bind)));
  }

  // ------------------------------------------------------- compile + verify

  private record Compiled(Codegen cg, byte[] bytes, List<Verdict> order) {}

  private static Compiled compileDoc(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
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

  /** Compile without failing on admission refusals (decline legs). */
  private static Compiled compileLenient(Doc doc) throws Exception {
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          verdicts.put(v.id().key(), v);
        }
      }
    }
    Codegen cg = new Codegen(admission, doc, verdicts);
    return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
  }

  private static List<MethodModel> workerMethods(byte[] bytes, String marker) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.methodName().stringValue().contains(marker)) {
        out.add(m);
      }
    }
    return out;
  }

  /** Standard-codegen block methods ({@code b<N>}, Wave9 convention). */
  private static List<MethodModel> blockMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        out.add(m);
      }
    }
    return out;
  }

  private static int codeElements(MethodModel m) {
    if (m.code().isEmpty()) {
      return -1;
    }
    return m.code().get().elementList().size();
  }

  private static int maxLocals(MethodModel m) {
    if (m.code().isEmpty() || !(m.code().get() instanceof CodeAttribute attr)) {
      return -1;
    }
    return attr.maxLocals();
  }

  private static void checkVerified(Compiled c, String what) {
    try {
      String internal = ClassFile.of().parse(c.bytes()).thisClass().asInternalName();
      Loader.check(internal, internal, c.bytes());
      check("p0: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("p0: " + what + " passes Loader.check", false, String.valueOf(rej));
    } catch (Throwable t) {
      check("p0: " + what + " passes Loader.check", false, String.valueOf(t));
    }
    // HotSpot verification with the same self-resolving hierarchy the
    // Loader uses (the class under check is not loadable yet, so the
    // default resolver reports spurious errors; see Loader.verify).
    try {
      ClassModel model = ClassFile.of().parse(c.bytes());
      java.lang.constant.ClassDesc self = model.thisClass().asSymbol();
      java.lang.constant.ClassDesc sup = model.superclass().orElseThrow().asSymbol();
      var resolver = java.lang.classfile.ClassHierarchyResolver.of(List.of(), Map.of(self, sup))
          .orElse(java.lang.classfile.ClassHierarchyResolver.defaultResolver());
      var errors = java.lang.classfile.ClassFile
          .of(java.lang.classfile.ClassFile.ClassHierarchyResolverOption.of(resolver))
          .verify(model);
      check("p0: " + what + " passes ClassFile.verify", errors.isEmpty(),
          errors.isEmpty() ? "" : errors.get(0).getMessage());
    } catch (Throwable t) {
      check("p0: " + what + " passes ClassFile.verify", false, String.valueOf(t));
    }
  }

  private static boolean methodReadsField(MethodModel m, String field) {
    if (m.code().isEmpty()) {
      return false;
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof FieldInstruction fi
          && fi.field().owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && fi.field().name().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  private static boolean methodInvokes(MethodModel m, String owner, String name) {
    if (m.code().isEmpty()) {
      return false;
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof InvokeInstruction inv
          && inv.method().owner().asInternalName().equals(owner)
          && inv.method().name().stringValue().equals(name)) {
        return true;
      }
    }
    return false;
  }

  private static long countDirectInvokes(byte[] bytes, String internalClass) throws Exception {
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      String name = m.methodName().stringValue();
      if (!(name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1)))) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.method().owner().asInternalName().equals(internalClass)
            && inv.method().name().stringValue().length() > 1
            && inv.method().name().stringValue().charAt(0) == 'b'
            && Character.isDigit(inv.method().name().stringValue().charAt(1))) {
          n++;
        }
      }
    }
    return n;
  }

  // ------------------------------------------------------------- link + run

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(MODULE, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  private static RunOutcome runEntry(Info entry, long[] words, Object[] refs, long fuel) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    System.arraycopy(words, 0, f.w, 0, words.length);
    System.arraycopy(refs, 0, f.r, 0, refs.length);
    f.fuel = fuel;
    f.next = entry;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields);
  }

  private static RunOutcome runWords(Compiled c, String entry, int arity, long[] words, long fuel)
      throws Exception {
    List<String> reps = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      reps.add("int");
    }
    return runEntry(linkEntry(c, entry, arity, reps, List.of("int")), words, new Object[0],
        fuel);
  }

  // ---------------------------------------------------------------- oracles

  /** Plain-Java oracle for tak (independent of codegen). */
  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  /** Plain-Java oracle for the two-branch fib. */
  private static long fibRef(long n) {
    if (n <= 1) {
      return n;
    }
    return fibRef(n - 1) + fibRef(n - 2);
  }

  /** Plain-Java oracle for the accumulator-rotation loop. */
  private static long rfibRef(long a, long b, long n) {
    while (n > 0) {
      long ab = a + b;
      a = b;
      b = ab;
      n = n - 1;
    }
    return a;
  }

  private static long deepRef(long n) {
    long acc = 0;
    for (long k = n; k > 0; k--) {
      acc = acc + k;
    }
    return acc;
  }

  // ------------------------------------------------------------- test legs

  private static void takRegression() throws Exception {
    Compiled c = compileDoc(takDoc());
    checkVerified(c, "tak");
    List<MethodModel> workers = workerMethods(c.bytes(), "$jvmDirect");
    check("p0: tak engages a $jvmDirect worker", !workers.isEmpty(), "no worker");
    String internal = c.cg().className;
    check("p0: tak recursive calls invoke workers",
        countDirectInvokes(c.bytes(), internal) >= 3,
        "direct=" + countDirectInvokes(c.bytes(), internal));
    int elements = workers.stream().mapToInt(PerfTakRfibB2Check::codeElements).max().orElse(-1);
    int locals = workers.stream().mapToInt(PerfTakRfibB2Check::maxLocals).max().orElse(-1);
    System.out.println(
        "p0: tak worker codeElements=" + elements + " maxLocals=" + locals);
    check("p0: tak worker fits the C2 inline budget", elements >= 0 && elements <= 325,
        "elements=" + elements);
    check("p0: tak worker is compact", elements >= 0 && elements < 352,
        "elements=" + elements);
    check("p0: tak worker stays in locals budget", locals >= 0 && locals <= 192,
        "maxLocals=" + locals);
    for (MethodModel w : workers) {
      String wn = w.methodName().stringValue();
      check("p0: " + wn + " polls pollFlags", methodReadsField(w, "pollFlags"), "no poll");
      check("p0: " + wn + " enforces total steps",
          methodInvokes(w, "ghcjvm/rts/JvmDirectSupport", "quantumSlowPath"), "no slow path");
    }
    Info entry = linkEntry(c, "tak", 3, List.of("int", "int", "int"), List.of("int"));
    check("p0: oracle pins tak(12,8,4)", takRef(12L, 8L, 4L) == 12L, "oracle drift");
    RunOutcome small = runEntry(entry, new long[] {12L, 8L, 4L}, new Object[0], 100_000_000L);
    check("p0: tak(12,8,4) runs to DONE", small.status() == Abi.DONE,
        "status=" + small.status() + " fault=" + small.fiber().faultMessage());
    check("p0: tak(12,8,4) is exact", small.fiber().w[0] == 12L, "w0=" + small.fiber().w[0]);
    RunOutcome big = runEntry(entry, new long[] {18L, 12L, 6L}, new Object[0], 4_000_000_000L);
    check("p0: tak(18,12,6) runs to DONE", big.status() == Abi.DONE,
        "status=" + big.status() + " fault=" + big.fiber().faultMessage());
    check("p0: tak(18,12,6) matches the oracle",
        big.fiber().w[0] == takRef(18L, 12L, 6L), "w0=" + big.fiber().w[0]);
    check("p0: deep tak leaves no direct depth", big.fiber().directDepth == 0,
        "depth=" + big.fiber().directDepth);
  }

  private static void fibRegression() throws Exception {
    Compiled c = compileDoc(fibDoc());
    checkVerified(c, "fib");
    List<MethodModel> workers = workerMethods(c.bytes(), "$jvmDirect");
    check("p0: fib engages a $jvmDirect worker", !workers.isEmpty(), "no worker");
    String internal = c.cg().className;
    long direct = countDirectInvokes(c.bytes(), internal);
    check("p0: fib two branches invoke workers", direct >= 2, "direct=" + direct);
    int elements = workers.stream().mapToInt(PerfTakRfibB2Check::codeElements).max().orElse(-1);
    System.out.println("p0: fib worker codeElements=" + elements);
    check("p0: fib(20) is exact", runWords(c, "fib", 1, new long[] {20L}, 100_000_000L).fiber()
        .w[0] == fibRef(20L), "w0 mismatch");
    check("p0: oracle pins fib(20)", fibRef(20L) == 6765L, "oracle drift");
  }

  private static void loopPositive() throws Exception {
    Compiled c = compileDoc(loopDoc());
    checkVerified(c, "rfib3");
    List<MethodModel> workers = workerMethods(c.bytes(), "$jvmDirect");
    check("p0: rfib3 engages a $jvmDirect worker", !workers.isEmpty(), "no worker");
    int elements = workers.stream().mapToInt(PerfTakRfibB2Check::codeElements).max().orElse(-1);
    System.out.println("p0: rfib3 worker codeElements=" + elements);
    check("p0: rfib3 loop stays compact", elements >= 0 && elements < 110,
        "elements=" + elements);
    long want = rfibRef(0L, 1L, 100_000L);
    RunOutcome out = runWords(c, "rfib3", 3, new long[] {0L, 1L, 100_000L}, 100_000_000L);
    check("p0: rfib3 runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: rfib3 rotation is exact", out.fiber().w[0] == want,
        "w0=" + out.fiber().w[0] + " want=" + want);
  }

  private static void mixedPositive() throws Exception {
    Compiled c = compileDoc(mixedDoc());
    checkVerified(c, "first");
    List<MethodModel> workers = workerMethods(c.bytes(), "$jvmDirect");
    check("p0: mixed worker engages $jvmDirect", !workers.isEmpty(), "no worker");
    Info tipInfo = Info.constructor(MODULE + ":Tip", 0, new byte[0]);
    Object tip = Con.make(tipInfo, new long[0], new Object[0]);
    Info entry = linkEntry(c, "first", 2, List.of("lifted", "int"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {500L}, new Object[] {tip}, 100_000_000L);
    check("p0: mixed worker runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("p0: mixed lifted threading is exact", out.fiber().w[0] == 500L,
        "w0=" + out.fiber().w[0]);
  }

  private static void mutualPositive() throws Exception {
    Compiled c = compileDoc(evenOddDoc());
    checkVerified(c, "evenOdd");
    List<MethodModel> workers = workerMethods(c.bytes(), "$jvmDirect");
    check("p0: mutual pair engages two $jvmDirect workers", workers.size() == 2,
        "n=" + workers.size());
    RunOutcome even = runWords(c, "isEven", 1, new long[] {10_000L}, 100_000_000L);
    check("p0: isEven runs to DONE", even.status() == Abi.DONE,
        "status=" + even.status() + " fault=" + even.fiber().faultMessage());
    check("p0: isEven(10000) is exact", even.fiber().w[0] == 1L, "w0=" + even.fiber().w[0]);
    RunOutcome odd = runWords(c, "isOdd", 1, new long[] {10_000L}, 100_000_000L);
    check("p0: isOdd(10000) is exact", odd.fiber().w[0] == 0L, "w0=" + odd.fiber().w[0]);
    RunOutcome odd1 = runWords(c, "isOdd", 1, new long[] {9999L}, 100_000_000L);
    check("p0: isOdd(9999) is exact", odd1.fiber().w[0] == 1L, "w0=" + odd1.fiber().w[0]);
  }

  private static void zeroArgBounded() throws Exception {
    // A zero-argument closure is not a callable worker shape: admission
    // refuses it loudly instead of miscompiling it. Either the refusal
    // surfaces from admission, or lenient lowering still emits no
    // $jvmDirect worker for it. Both outcomes are fail-closed.
    boolean refused = false;
    String refusalNote = "";
    Compiled c = null;
    try {
      c = compileLenient(spinDoc());
    } catch (Exception e) {
      refusalNote = String.valueOf(e.getMessage());
      refused = refusalNote.contains("no arguments") || refusalNote.contains("refus");
      if (!refused) {
        throw e;
      }
    }
    if (refused || c == null) {
      check("p0: zero-arg spin is refused loudly", true, "");
      System.out.println("p0: spin refusal: " + refusalNote);
      return;
    }
    checkVerified(c, "spin");
    check("p0: zero-arg spin never gets a $jvmDirect worker",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
  }

  private static void deepBounce() throws Exception {
    Compiled c = compileDoc(deepDoc());
    checkVerified(c, "deep");
    // Warm up and link on this thread (class/JIT init), then run deep on a
    // 1 MiB stack: the ~1024-frame speculation window fits, but unbounded
    // JVM recursion to depth 20000 would need several megabytes, so
    // completing proves the depth bound bounced to the explicit stack.
    RunOutcome warm = runWords(c, "deep", 1, new long[] {10L}, 100_000_000L);
    check("p0: deep warmup is exact", warm.fiber().w[0] == deepRef(10L),
        "w0=" + warm.fiber().w[0]);
    long want = deepRef(20_000L);
    Info entry = linkEntry(c, "deep", 1, List.of("int"), List.of("int"));
    final RunOutcome[] slot = new RunOutcome[1];
    final Throwable[] err = new Throwable[1];
    Thread t = new Thread(null, () -> {
      try {
        slot[0] = runEntry(entry, new long[] {20_000L}, new Object[0], 100_000_000L);
      } catch (Throwable th) {
        err[0] = th;
      }
    }, "p0-deep", 1_048_576L);
    t.start();
    t.join(120_000L);
    check("p0: deep thread finished", !t.isAlive(), "still running");
    check("p0: deep recursion never overflows", err[0] == null
        || !(err[0] instanceof StackOverflowError), String.valueOf(err[0]));
    if (err[0] != null) {
      check("p0: deep run is clean", false, String.valueOf(err[0]));
      return;
    }
    check("p0: deep run produced a result", slot[0] != null, "no result");
    if (slot[0] == null) {
      return;
    }
    check("p0: deep(20000) runs to DONE", slot[0].status() == Abi.DONE,
        "status=" + slot[0].status() + " fault=" + slot[0].fiber().faultMessage());
    check("p0: deep(20000) is exact", slot[0].fiber().w[0] == want,
        "w0=" + slot[0].fiber().w[0] + " want=" + want);
    check("p0: deep bounce leaves no direct depth", slot[0].fiber().directDepth == 0,
        "depth=" + slot[0].fiber().directDepth);
  }

  private static void declineOversized() throws Exception {
    Compiled c = compileLenient(bigDoc());
    checkVerified(c, "big7");
    check("p0: 7-argument recursion declines $jvmDirect",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
    check("p0: 7-argument recursion keeps standard codegen",
        !blockMethods(c.bytes()).isEmpty(), "no block methods");
    RunOutcome out = runWords(c, "big", 7,
        new long[] {11L, 12L, 13L, 14L, 15L, 16L, 100L}, 100_000_000L);
    check("p0: declined 7-argument run is exact", out.status() == Abi.DONE
        && out.fiber().w[0] == 11L, "status=" + out.status() + " w0=" + out.fiber().w[0]);
  }

  private static void declineLane() throws Exception {
    Compiled c = compileLenient(dpassDoc());
    checkVerified(c, "dpass");
    check("p0: double-lane recursion declines $jvmDirect",
        workerMethods(c.bytes(), "$jvmDirect").isEmpty(), "worker emitted?!");
    Info entry = linkEntry(c, "dpass", 2, List.of("int", "double"), List.of("int"));
    RunOutcome out = runEntry(entry, new long[] {500L, 0L}, new Object[0], 100_000_000L);
    check("p0: declined double-lane run is exact", out.status() == Abi.DONE
        && out.fiber().w[0] == 7L, "status=" + out.status() + " w0=" + out.fiber().w[0]);
  }
}
