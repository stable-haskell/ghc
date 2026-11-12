// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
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
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 9-3 direct-worker check: {@code tak} lowers through the direct-call
 * path with bounded locals, no Java-stack growth, and exact results.
 *
 * <p>Inspection result (no code change): the direct-call sites move register
 * arguments with no array clearing and no boxing (words ride {@code long}
 * lanes, references ride {@code Object} lanes, the status rides one JVM
 * local). Raising {@code DIRECT_CALL_MAX_LOCALS} (192) or {@code
 * Fiber.MAX_DIRECT_DEPTH} (24) is unnecessary for tak: every block method
 * stays far under both budgets, and depth-triggered bounces keep the Java
 * stack flat. {@code tak(24,16,8)} needs on the order of ten billion calls,
 * so execution pins use {@code (18,12,6)} and {@code (12,8,4)} on the same
 * compiled shape (codegen is argument-independent).
 */
public final class Wave9DirectWorkerCheck {
  private Wave9DirectWorkerCheck() {}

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
      takDirect();
    } catch (Throwable t) {
      check("w9d: tak runs", false, String.valueOf(t));
    }
    try {
      takFuel();
    } catch (Throwable t) {
      check("w9d: tak fuel runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave9-direct-worker-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ------------------------------------------------------------- builders

  private static final String MODULE = "W9T";

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", MODULE);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", MODULE, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static List<MethodModel> blockMethods(ClassModel cm) {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        out.add(m);
      }
    }
    return out;
  }

  private static long countDirectInvokes(ClassModel cm, String internalClass) {
    long n = 0;
    for (MethodModel m : blockMethods(cm)) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(internalClass)
            && inv.name().stringValue().length() > 1
            && inv.name().stringValue().charAt(0) == 'b'
            && Character.isDigit(inv.name().stringValue().charAt(1))) {
          n++;
        }
      }
    }
    return n;
  }

  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(MODULE, entry, arity, argReps, resultReps);
  }

  private record RunOutcome(Fiber fiber, int status, int yields) {}

  /** Fresh fiber with a generous explicit-stack limit for deep call tests. */
  private static RunOutcome runEntry(Info entry, long[] words, long fuel) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    System.arraycopy(words, 0, f.w, 0, words.length);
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

  // ------------------------------------------------------------------ tak

  /**
   * {@code tak(x,y,z) = x <= y ? y : tak(tak(x-1,y,z), tak(y-1,z,x),
   * tak(z-1,x,y))}. Nested scrutinee calls are exact-saturation same-module
   * calls: the direct-call accelerator shape. The outermost call stays a
   * tail call (intra-method loop); depth-triggered bounces keep Java usage
   * flat under {@code -Xss256k}.
   */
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
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)), List.of(Rep.INT), null),
        localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(), decX)));
    Bind bind = new Bind(topBinder(tak, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), body, INT,
            false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(true, List.of(bind))), Map.of(),
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))), List.of(Rep.INT),
            null),
        localBinder(m, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  /** Plain-Java oracle for the expected tak value (independent of codegen). */
  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  private static void takDirect() throws Exception {
    Compiled c = compileDoc(takDoc());
    ClassModel cm = ClassFile.of().parse(c.bytes());
    List<MethodModel> blocks = blockMethods(cm);
    long direct = countDirectInvokes(cm, c.cg().className);
    check("w9d: tak engages the direct-call shape", direct >= 3, "direct=" + direct);
    int maxLocals = 0;
    for (MethodModel m : blocks) {
      if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
        maxLocals = Math.max(maxLocals, attr.maxLocals());
      }
    }
    check("w9d: tak stays far under the direct-call local budget", maxLocals <= 192,
        "max=" + maxLocals);
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9d: tak passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9d: tak passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "tak", 3, List.of("int", "int", "int"), List.of("int"));
    long expected = takRef(12L, 8L, 4L);
    check("w9d: oracle pins tak(12,8,4)", expected == 12L, "oracle=" + expected);
    RunOutcome small = runEntry(entry, new long[] {12L, 8L, 4L}, 100_000_000L);
    check("w9d: tak(12,8,4) runs to DONE", small.status() == Abi.DONE,
        "status=" + small.status() + " fault=" + small.fiber().faultMessage());
    check("w9d: tak(12,8,4) is exact", small.fiber().w[0] == 12L, "w0=" + small.fiber().w[0]);
    check("w9d: tak leaves no direct depth", small.fiber().directDepth == 0,
        "depth=" + small.fiber().directDepth);
    RunOutcome big = runEntry(entry, new long[] {18L, 12L, 6L}, 4_000_000_000L);
    check("w9d: tak(18,12,6) runs to DONE", big.status() == Abi.DONE,
        "status=" + big.status() + " fault=" + big.fiber().faultMessage());
    check("w9d: tak(18,12,6) matches the oracle", big.fiber().w[0] == takRef(18L, 12L, 6L),
        "w0=" + big.fiber().w[0]);
    check("w9d: tak(18,12,6) is 18", big.fiber().w[0] == 18L, "w0=" + big.fiber().w[0]);
    check("w9d: deep tak leaves no direct depth", big.fiber().directDepth == 0,
        "depth=" + big.fiber().directDepth);
  }

  private static void takFuel() throws Exception {
    Compiled c = compileDoc(takDoc());
    Info entry = linkEntry(c, "tak", 3, List.of("int", "int", "int"), List.of("int"));
    // The nested calls ride the direct path (no fuel consumed) and the outer
    // tail call lives in a resume block (plain transfer, no tick), so even a
    // tiny fuel budget runs straight through with the exact result and no
    // spurious preemption. Preemption for this shape rides async polls and
    // depth-triggered bounces, both preserved on every block visit.
    RunOutcome out = runEntry(entry, new long[] {12L, 8L, 4L}, 1L);
    check("w9d: tiny fuel still runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w9d: tiny fuel result stays exact", out.fiber().w[0] == 12L, "w0=" + out.fiber().w[0]);
    check("w9d: tiny fuel never spuriously preempts", out.yields() == 0,
        "yields=" + out.yields());
  }
}
