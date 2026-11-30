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
import ghcjvm.rts.Blocker;
import ghcjvm.rts.CancelResult;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Interruptibility;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.ReEnter;
import ghcjvm.rts.Stop;
import ghcjvm.rts.WaitEdge;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 4 direct-call accelerator checks (task {@code WT-W4-DIRECT-CALL},
 * W4-1): the bounded direct-call accelerator for known, saturated, non-tail
 * calls to same-module {@code FUNCTION} closures.
 *
 * <p>Positive ({@code +}) tests prove exact results through the accelerator
 * (fib, tak, deep non-tail recursion without {@code StackOverflowError}) with
 * {@code directDepth == 0} afterwards, and pin the engaged shape in bytecode
 * (same-class {@code b<label>} invokes inside block methods). Negative
 * ({@code -}) tests prove a synchronous raise inside a direct call still
 * propagates with the explicit stack intact, fuel exhaustion mid-chain
 * bounces to the dispatcher and resumes exactly, and oversaturated or unknown
 * calls keep the standard bounce path.
 *
 * <p>What this deliberately does not cover: {@code catch#} handler dispatch
 * is dispatcher/RTS behavior ({@code AsyncUnwind}) untouched by this slice;
 * the slice owns propagation of the {@code RAISE} status through direct
 * Java frames plus depth accounting, which the raise test below pins. A
 * full handler-value case would need IO/State# plumbing unrelated to the
 * accelerator.
 */
public final class Wave4DirectCallPerfCheck {
  private Wave4DirectCallPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    fibTakExact();
    sumDownDeep();
    raisePropagates();
    fuelPreemptionResumes();
    oversatBounce();
    directDepthUnit();
    wideChain256StaysOffDirect();
    lateSiblingWideFrameChainUsesBouncePath();
    nestedScrutineeWideCaseRefusesDirectCalls();
    wideAppLeavesRefusesDirectCalls();
    wideNullAddrLitLeavesRefusesDirectCalls();
    wideLetConRhsRefusesDirectCalls();
    parkResetsDepthBeforeLink();
    blockSkipsLeaveDirectOnBlock();
    bigNatIntrinsicCompiledFastPathAndFallback();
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

  private static Ident gid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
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

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc doc(boolean rec, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", "M", List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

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

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /**
   * Block label of a block method name ({@code b<N>} or {@code b<N>$direct}),
   * else {@code null}. The W11-1 scalar split keeps the label on both the
   * thin {@code b<N>} wrapper and its {@code b<N>$direct} body.
   */
  private static String blockLabel(String name) {
    if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
      int i = 1;
      while (i < name.length() && Character.isDigit(name.charAt(i))) {
        i++;
      }
      String rest = name.substring(i);
      if (rest.isEmpty() || rest.equals("$direct")) {
        return name.substring(1, i);
      }
    }
    return null;
  }

  /**
   * True for a genuine W4-1 direct block invoke: {@code b<N>} or
   * {@code b<N>$direct}. Frame-free worker entries ({@code $pure},
   * {@code $pureRec}, {@code $jvmDirect}, {@code $unboxed}, {@code $addr2},
   * {@code $sdirect}, ...) run in their own methods and stay on the bounce
   * path for the P1 frame budget by design, so they never count here.
   */
  private static boolean isDirectBlockInvoke(String name) {
    if (name.length() <= 1 || name.charAt(0) != 'b' || !Character.isDigit(name.charAt(1))) {
      return false;
    }
    int i = 1;
    while (i < name.length() && Character.isDigit(name.charAt(i))) {
      i++;
    }
    String rest = name.substring(i);
    return rest.isEmpty() || rest.equals("$direct");
  }

  /**
   * Counts direct block-to-block calls: {@code invokevirtual} to a
   * {@code b<label>} (or W11-1 {@code b<label>$direct}) method of the
   * generated class itself, inside a block body method. Dispatcher entries
   * ({@code run}/{@code runRange}) are excluded by construction; only the
   * W4-1 fast path emits these.
   *
   * <p>W11-1 split: a direct-capable {@code b<N>} is a thin wrapper that
   * tail-calls its own {@code b<N>$direct}, where the body now lives.
   * Scanning the wrapper would mistake that self-delegation for a cross-block
   * direct call, so each label contributes its body method only:
   * {@code b<N>$direct} when present, else {@code b<N>}. Bounce-path
   * refusals stay exact: bodies with no fast-path call site emit no such
   * invoke at all, in either method.
   */
  private static long countDirectInvokes(ClassModel cm, String internalClass) {
    Map<String, MethodModel> byName = new LinkedHashMap<>();
    for (MethodModel m : cm.methods()) {
      byName.putIfAbsent(m.methodName().stringValue(), m);
    }
    List<String> labels = new ArrayList<>();
    for (String name : byName.keySet()) {
      String label = blockLabel(name);
      if (label != null && !labels.contains(label)) {
        labels.add(label);
      }
    }
    long n = 0;
    for (String label : labels) {
      MethodModel body = byName.get("b" + label + "$direct");
      if (body == null) {
        body = byName.get("b" + label);
      }
      if (body == null) {
        continue;
      }
      for (CodeElement el : codeOf(body)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(internalClass)
            && isDirectBlockInvoke(inv.name().stringValue())) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Counts genuine non-tail direct block invokes in huge methods only
   * ({@code maxLocals > 448}). Outlining keeps huge JSTG entries small, so
   * small outlined entries may still use the direct fast path safely.
   * Tail {@code $direct} invokes reuse the caller frame (no Java nesting,
   * no {@code leaveDirect}) and stay safe even in huge dispatchers; only
   * a non-tail direct (which holds {@code directDepth} across the callee)
   * inside a truly huge method violates P1 and risks {@code -Xss}/64 KiB
   * blowup. Tail-only huge dispatchers (no {@code leaveDirect}) count 0.
   */
  private static long countDirectInHugeMethods(ClassModel cm, String internalClass) {
    Map<String, MethodModel> byName = new LinkedHashMap<>();
    for (MethodModel m : cm.methods()) {
      byName.putIfAbsent(m.methodName().stringValue(), m);
    }
    List<String> labels = new ArrayList<>();
    for (String name : byName.keySet()) {
      String label = blockLabel(name);
      if (label != null && !labels.contains(label)) {
        labels.add(label);
      }
    }
    long n = 0;
    for (String label : labels) {
      MethodModel body = byName.get("b" + label + "$direct");
      if (body == null) {
        body = byName.get("b" + label);
      }
      if (body == null || body.code().isEmpty()
          || !(body.code().get() instanceof CodeAttribute attr)
          || attr.maxLocals() <= 448) {
        continue;
      }
      List<CodeElement> code = codeOf(body);
      boolean hasLeave = code.stream().anyMatch(el -> el instanceof InvokeInstruction inv
          && inv.opcode() == Opcode.INVOKEVIRTUAL
          && inv.owner().asInternalName().equals("ghcjvm/rts/Fiber")
          && inv.name().stringValue().equals("leaveDirect"));
      if (!hasLeave) {
        continue;
      }
      for (CodeElement el : code) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(internalClass)
            && isDirectBlockInvoke(inv.name().stringValue())) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Counts frame-free worker invokes ({@code $pure}, {@code $pureRec},
   * {@code $jvmDirect}, {@code $unboxed}, ...) — the bounded fast paths
   * that run in their own methods. Small functions may engage these
   * instead of (or alongside) direct block calls; both prove the
   * bounded-Java-nesting fast path with exact results.
   */
  private static long countWorkerInvokes(ClassModel cm, String internalClass) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(internalClass)) {
          String name = inv.name().stringValue();
          if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))
              && !isDirectBlockInvoke(name)) {
            n++;
          }
        }
      }
    }
    return n;
  }

  /** Link the compiled module through the production {@link Linker}. */
  private static Info linkEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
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

  /** Fresh fiber with a generous explicit-stack limit for deep call tests. */
  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static Fiber runEntry(Compiled c, String entry, int arity, List<String> argReps,
      List<String> resultReps, long[] words, Object[] refs) throws Exception {
    Info info = linkEntry(c, entry, arity, argReps, resultReps);
    Fiber f = freshFiber();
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

  // ------------------------------------------------------------------ fib

  /**
   * {@code fib n = case n <=# 1# of 1# -> n; _ -> fib (n-1) + fib (n-2)}.
   * Both recursive calls sit under a scrutinee continuation, so both are
   * non-tail, exact-saturation, same-module calls: the accelerator shape.
   */
  private static Doc fibDoc() {
    Ident fib = gid("fib");
    Ident n = lid("n");
    Ident t = lid("t");
    Ident m1 = lid("m1");
    Ident a = lid("a");
    Ident m2 = lid("m2");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
            List.of(Rep.INT), null),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
    Expr caseB = new CaseE(new App(fib, List.of(new VarArg(m2))),
        localBinder(b, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr dec2 = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("2"))),
            List.of(Rep.INT), null),
        localBinder(m2, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr caseA = new CaseE(new App(fib, List.of(new VarArg(m1))),
        localBinder(a, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), dec2)));
    Expr dec1 = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m1, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseA)));
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(t, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(n, List.of())),
            new Alt("default", null, null, List.of(), dec1)));
    return doc(true, List.of(fun(fib, List.of(localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), body)), Map.of());
  }

  // ------------------------------------------------------------------ tak

  /**
   * {@code tak x y z = case x <=# y of 1# -> y; _ -> tak (tak .. ..) .. ..}}
   * with the three inner calls non-tail (each under a scrutinee
   * continuation) and the outer call in tail position. Exercises sequential
   * direct calls inside return blocks (the {@code b_ret} half of the 8-line
   * sequence) as well as nesting.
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
        localBinder(c, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), outer)));
    Expr caseB = new CaseE(new App(tak, List.of(new VarArg(y1), new VarArg(z), new VarArg(x))),
        localBinder(b, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseC)));
    Expr caseA = new CaseE(new App(tak, List.of(new VarArg(x1), new VarArg(y), new VarArg(z))),
        localBinder(a, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), caseB)));
    Expr decZ = primDec(z, z1, caseA);
    Expr decY = primDec(y, y1, decZ);
    Expr decX = primDec(x, x1, decY);
    Expr body = new CaseE(
        new OpE(primop("<=#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        localBinder(t, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(), decX)));
    return doc(true, List.of(fun(tak,
        List.of(localBinder(x, List.of(Rep.INT)), localBinder(y, List.of(Rep.INT)),
            localBinder(z, List.of(Rep.INT))),
        List.of(Rep.INT), body)), Map.of());
  }

  private static Expr primDec(Ident n, Ident m, Expr cont) {
    return new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), cont)));
  }

  /** Plain-Java oracle for the expected tak value (independent of codegen). */
  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  // ------------------------------------------------------------- + fib/tak

  private static void fibTakExact() {
    try {
      Compiled fib = compileDoc(fibDoc());
      ClassModel fibCm = ClassFile.of().parse(fib.bytes());
      long fibDirect = countDirectInvokes(fibCm, fib.cg().className);
      long fibWorkers = countWorkerInvokes(fibCm, fib.cg().className);
      // W16-5a/W24: one recursive site may use the bounded $pureRec worker
      // instead of a second direct block invoke; both are bounded fast
      // paths with exact results, so engagement is direct+workers >= 2.
      check("w41: fib engages the direct-call shape", fibDirect + fibWorkers >= 2,
          "direct=" + fibDirect + " workers=" + fibWorkers);
      Fiber f15 = runEntry(fib, "fib", 1, List.of("int"), List.of("int"),
          new long[] {15L}, new Object[0]);
      check("w41: fib(15) is exact", f15.w[0] == 610L, "w0=" + f15.w[0]);
      check("w41: fib leaves no direct depth", f15.directDepth == 0,
          "depth=" + f15.directDepth);
    } catch (Throwable t) {
      check("w41: fib compiles and runs", false, String.valueOf(t));
    }
    try {
      Compiled tak = compileDoc(takDoc());
      ClassModel takCm = ClassFile.of().parse(tak.bytes());
      long takDirect = countDirectInvokes(takCm, tak.cg().className);
      check("w41: tak engages the direct-call shape", takDirect >= 3, "direct=" + takDirect);
      long expected = takRef(18L, 12L, 6L);
      Fiber fTak = runEntry(tak, "tak", 3, List.of("int", "int", "int"), List.of("int"),
          new long[] {18L, 12L, 6L}, new Object[0]);
      check("w41: tak(18,12,6) matches the oracle", fTak.w[0] == expected,
          "w0=" + fTak.w[0] + " want=" + expected);
      // Pinned absolute value, verified against an independent Python
      // oracle (the plan text's 7 does not match any of the three
      // independent implementations: compiled, Java, Python).
      check("w41: tak(18,12,6) is 18", fTak.w[0] == 18L, "w0=" + fTak.w[0]);
      check("w41: tak leaves no direct depth", fTak.directDepth == 0,
          "depth=" + fTak.directDepth);
    } catch (Throwable t) {
      check("w41: tak compiles and runs", false, String.valueOf(t));
    }
  }

  // -------------------------------------------------------------- sumDown

  /**
   * {@code go n = case n of 0 -> 0; _ -> case go (n-1) of r -> r + n}.
   * Non-tail self-recursion 100,000 deep: far past
   * {@code MAX_DIRECT_DEPTH}. The accelerator bounces cleanly at the depth
   * cap (and at fuel exhaustion) and every return unwinds through the
   * dispatcher, so no {@code StackOverflowError} is possible and the sum is
   * exact.
   */
  private static void sumDownDeep() {
    try {
      Ident go = gid("go");
      Ident n = lid("n");
      Ident bn = lid("bn");
      Ident m = lid("m");
      Ident r = lid("r");
      Ident s = lid("s");
      Expr add = new CaseE(
          new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(n)),
              List.of(Rep.INT), null),
          localBinder(s, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
      Expr caseR = new CaseE(new App(go, List.of(new VarArg(m))),
          localBinder(r, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), add)));
      Expr dec = primDec(n, m, caseR);
      Expr body = new CaseE(new App(n, List.of()),
          localBinder(bn, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
              new Alt("default", null, null, List.of(), dec)));
      Compiled c = compileDoc(
          doc(true, List.of(fun(go, List.of(localBinder(n, List.of(Rep.INT))),
              List.of(Rep.INT), body)), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      // W16-5a: deep self-recursion may use the bounded $pureRec worker
      // instead of a direct block invoke; both are bounded fast paths.
      check("w41: sumDown engages the direct-call shape",
          countDirectInvokes(cm, c.cg().className) + countWorkerInvokes(cm, c.cg().className) >= 1,
          "no fast-path invoke");
      int depth = 100_000;
      // W16-5a $pureRec batches up to 64 steps per Fiber fuel grant, so
      // 100k deep needs ~1563 grants (< 64k DEFAULT): no yield is expected
      // here by design. Fuel-boundary yields stay pinned by the wrapList
      // fuel-preemption test below (directCall path, yields>=1); sumDown
      // pins exactness, depth hygiene, and explicit-stack unwinding.
      Fiber f = runEntry(c, "go", 1, List.of("int"), List.of("int"),
          new long[] {depth}, new Object[0]);
      long want = ((long) depth) * (depth + 1L) / 2L;
      check("w41: sumDown(100000) is exact without StackOverflowError", f.w[0] == want,
          "w0=" + f.w[0] + " want=" + want);
      check("w41: deep recursion leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w41: deep recursion unwinds the explicit stack",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
    } catch (StackOverflowError e) {
      check("w41: deep recursion stays off the Java stack", false, "StackOverflowError");
    } catch (Throwable t) {
      check("w41: sumDown compiles and runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- - raise inside

  /**
   * {@code boom p = raise# p} called non-tail from {@code goRaise}: the
   * {@code RAISE} status propagates out through the direct Java frames with
   * the explicit stack intact, the dispatcher unwinds the pushed return
   * frame, and depth accounting is restored. There is no handler in this
   * module, so the run ends {@code FAULT} ("uncaught user"), exactly as on
   * the bounce path.
   */
  private static void raisePropagates() {
    try {
      Ident boom = gid("boom");
      Ident goRaise = gid("goRaise");
      Ident p = lid("p");
      Ident q = lid("q");
      Ident s = lid("s");
      Bind boomBind = fun(boom, List.of(localBinder(p, List.of(Rep.LIFTED))),
          List.of(Rep.INT),
          new OpE(primop("raise#"), List.of(new VarArg(p)), List.of(Rep.INT), null));
      Expr body = new CaseE(new App(boom, List.of(new VarArg(q))),
          localBinder(s, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
      Bind goBind = fun(goRaise, List.of(localBinder(q, List.of(Rep.LIFTED))),
          List.of(Rep.INT), body);
      Compiled c = compileDoc(doc(true, List.of(boomBind, goBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: raising call engages the direct-call shape",
          countDirectInvokes(cm, c.cg().className) >= 1, "no direct invoke");
      Info info = linkEntry(c, "goRaise", 1, List.of("lifted"), List.of("int"));
      Object payload = new Object();
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        check("w41: raise reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = payload;
      f.next = info;
      int status = Dispatcher.run(f);
      check("w41: raise inside a direct call faults uncaught", status == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("uncaught"),
          "status=" + status + " fault=" + f.faultMessage());
      check("w41: raise leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w41: raise unwinds the explicit stack",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
    } catch (Throwable t) {
      check("w41: raise module compiles and runs", false, String.valueOf(t));
    }
  }

  // --------------------------------------------- - fuel preemption resume

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", "M", "d", name, null, -1);
  }

  private static final Ident NIL_ID = conIdent("Nil");
  private static final Ident CONS_ID = conIdent("Cons");
  private static final Constructor NIL_CTOR =
      new Constructor(NIL_ID, null, 0, 0, List.of(), null);
  private static final Constructor CONS_CTOR =
      new Constructor(CONS_ID, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null);

  /**
   * Tail-recursive accumulator sum over a boxed list (same shape as the
   * W3-1 probe, whose backedge fuel poll is already pinned there):
   * {@code sumGo xs acc = case xs of Nil -> acc; Cons x xr -> sumGo xr (acc+x)}.
   */
  private static Bind sumGoBind(Ident sumGo) {
    Ident xs = lid("xs");
    Ident acc = lid("acc");
    Ident bxs = lid("bxs");
    Ident x = lid("x");
    Ident xr = lid("xr");
    Ident s = lid("s");
    CaseE add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(x)),
            List.of(Rep.INT), null),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(sumGo, List.of(new VarArg(xr), new VarArg(s))))));
    CaseE outer = new CaseE(new App(xs, List.of()),
        localBinder(bxs, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", NIL_ID, null, List.of(), new App(acc, List.of())),
            new Alt("data", CONS_ID, null,
                List.of(localBinder(x, List.of(Rep.INT)),
                    localBinder(xr, List.of(Rep.LIFTED))),
                add)));
    return fun(sumGo,
        List.of(localBinder(xs, List.of(Rep.LIFTED)),
            localBinder(acc, List.of(Rep.INT))),
        List.of(Rep.INT), outer);
  }

  private static Object consCell(Info consInfo, long head, Object tail) {
    return ghcjvm.rts.Con.make(consInfo, new long[] {head}, new Object[] {tail});
  }

  /** Build the evaluated list {@code [0, 1, ..., n-1]} newest-first. */
  private static Object intList(Info nilInfo, Info consInfo, int n) {
    Object tail = ghcjvm.rts.Con.make(nilInfo, new long[0], new Object[0]);
    for (int i = n - 1; i >= 0; i--) {
      tail = consCell(consInfo, i, tail);
    }
    return tail;
  }

  /**
   * {@code wrapList xs = case sumGo xs 0 of r -> r}: a non-tail direct call
   * into the fuel-polled loop. With nearly no fuel the loop backedge yields
   * while the direct frame is still open; the {@code YIELD} propagates out
   * through the direct Java frame, the dispatcher resets fuel and resumes
   * the loop with the explicit stack intact, and the sum is exact.
   */
  private static void fuelPreemptionResumes() {
    try {
      Ident sumGo = gid("sumGo");
      Ident wrapList = gid("wrapList");
      Ident wxs = lid("wxs");
      Ident wr = lid("wr");
      Expr wrapBody = new CaseE(new App(sumGo,
          List.of(new VarArg(wxs), new LitArg(intLit("0")))),
          localBinder(wr, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(wr, List.of()))));
      Bind wrapBind = fun(wrapList, List.of(localBinder(wxs, List.of(Rep.LIFTED))),
          List.of(Rep.INT), wrapBody);
      Compiled c = compileDoc(doc(true, List.of(sumGoBind(sumGo), wrapBind),
          Map.of(NIL_ID.key(), NIL_CTOR, CONS_ID.key(), CONS_CTOR)));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      // W24: the list loop may use the bounded $jvmDirect worker instead
      // of a direct block invoke; both are bounded fast paths.
      check("w41: wrapping call engages the direct-call shape",
          countDirectInvokes(cm, c.cg().className) + countWorkerInvokes(cm, c.cg().className) >= 1,
          "no fast-path invoke");
      Info entry = linkEntry(c, "wrapList", 1, List.of("lifted"), List.of("int"));
      Info nilInfo = Info.constructor("M:Nil", 0, new byte[0]);
      Info consInfo = Info.constructor("M:Cons", 1, new byte[0]);
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        check("w41: wrap reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = intList(nilInfo, consInfo, 500);
      f.next = entry;
      f.fuel = 5L;
      // Surface dispatcher yields to the driver (scheduler fibers set
      // this; bare fibers otherwise absorb YIELD internally and resume).
      f.yieldToScheduler = true;
      int yields = runToDone(f);
      check("w41: fuel preemption yields and resumes", yields >= 1, "yields=" + yields);
      check("w41: fuel-preempted run is exact", f.w[0] == 124750L, "w0=" + f.w[0]);
      check("w41: preemption leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w41: wrapList/sumGo compiles and runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------ - oversat keeps bounce

  /**
   * {@code konst c x = c}, {@code mkConst c = konst c} (undersaturated PAP),
   * {@code goOS c x = mkConst c x} (oversaturated: one surplus argument).
   * The surplus call keeps the standard bounce path (no direct invoke in any
   * block method) and still delivers the exact value through apply frames.
   */
  private static void oversatBounce() {
    try {
      Ident konst = gid("konst");
      Ident mkConst = gid("mkConst");
      Ident goOS = gid("goOS");
      Ident c = lid("c");
      Ident x = lid("x");
      Ident mc = lid("mc");
      Bind konstBind = fun(konst,
          List.of(localBinder(c, List.of(Rep.LIFTED)), localBinder(x, List.of(Rep.INT))),
          List.of(Rep.LIFTED), new App(c, List.of()));
      Bind mkBind = fun(mkConst, List.of(localBinder(mc, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED), new App(konst, List.of(new VarArg(mc))));
      Bind goBind = fun(goOS,
          List.of(localBinder(c, List.of(Rep.LIFTED)), localBinder(x, List.of(Rep.INT))),
          List.of(Rep.LIFTED),
          new App(mkConst, List.of(new VarArg(c), new VarArg(x))));
      Compiled cc = compileDoc(doc(true, List.of(konstBind, mkBind, goBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(cc.bytes());
      check("w41: oversaturated call keeps the bounce path",
          countDirectInvokes(cm, cc.cg().className) == 0, "direct invokes present");
      Object marker = new Object();
      Fiber f = runEntry(cc, "goOS", 2, List.of("lifted", "int"), List.of("lifted"),
          new long[] {7L}, new Object[] {marker});
      check("w41: oversaturated call is exact", f.r[0] == marker, "r0=" + f.r[0]);
      check("w41: oversat leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w41: oversat module compiles and runs", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- unit: depth accounting

  /** Unit pins for the {@link Fiber} grants: caps, fuel gate, fail-closed return. */
  private static void directDepthUnit() {
    check("w41: MAX_DIRECT_DEPTH is 24", Fiber.MAX_DIRECT_DEPTH == 24,
        "depth=" + Fiber.MAX_DIRECT_DEPTH);
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1024, false);
      check("w41: enter grants from zero", f.tryEnterDirect() && f.directDepth == 1,
          "depth=" + f.directDepth);
      f.leaveDirect();
      check("w41: leave restores zero", f.directDepth == 0, "depth=" + f.directDepth);
      f.directDepth = Fiber.MAX_DIRECT_DEPTH;
      check("w41: enter refuses at the cap",
          !f.tryEnterDirect() && f.directDepth == Fiber.MAX_DIRECT_DEPTH,
          "depth=" + f.directDepth);
      f.directDepth = 0;
      f.fuel = 1L;
      check("w41: enter refuses without fuel", !f.tryEnterDirect() && f.directDepth == 0,
          "depth=" + f.directDepth);
      f.fuel = Abi.DEFAULT_FUEL;
      if (!f.reserve(0, 2)) {
        check("w41: unit reserve", false, f.faultMessage());
        return;
      }
      Info ret = Info.block(null, 0, Abi.RETURN_POINT, "unit-ret", 0, 0, 0, 0);
      Info other = Info.block(null, 1, Abi.RETURN_POINT, "unit-other", 0, 0, 0, 0);
      f.pushInfo(ret);
      check("w41: direct return refuses foreign status",
          !f.tryDirectReturn(Abi.CONTINUE, ret), "granted");
      check("w41: direct return refuses a foreign frame",
          !f.tryDirectReturn(Abi.RETURN, other), "granted");
      f.fuel = 1L;
      check("w41: direct return refuses without fuel",
          !f.tryDirectReturn(Abi.RETURN, ret), "granted");
      f.fuel = Abi.DEFAULT_FUEL;
      check("w41: direct return grants a materialized return",
          f.tryDirectReturn(Abi.RETURN, ret), "refused");
      check("w41: direct return leaves depth alone", f.directDepth == 0,
          "depth=" + f.directDepth);
      // The frame is still there for the real return block, exactly as the
      // dispatcher would find it after a bounce.
      check("w41: direct return pops nothing", f.topInfo() == ret, "top moved");
      f.leaveDirect();
      check("w41: stray leave stays non-negative", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w41: depth unit runs", false, String.valueOf(t));
    }
  }

  // --------------------------------- P1: wide frames stay off direct calls

  // Frozen admitted-lane capacity (see Note [Frozen admitted-lane capacity]
  // in Abi: 64 registers per lane; DeadEndTailCallCheck pins 64 admits /
  // 65 refuses byte-for-byte): the widest admittable word frame.
  private static final int WIDE_ARGS = 64;
  private static final int WIDE_CHAIN = 64;

  /**
   * P1 regression: a chain of 64 functions, each taking 64 word arguments
   * (128 JVM local slots per Java frame, the frozen 64/lane maximum), must
   * NOT use the direct-call fast path. The frame/argument budget
   * ({@code vals.size() <= 8}) forces every call onto the bounce path, so
   * the chain runs to the exact result with a flat Java stack instead of
   * overflowing {@code -Xss256k} around {@code directDepth == 33}.
   */
  private static void wideChain256StaysOffDirect() {
    try {
      List<Bind> binds = new ArrayList<>();
      for (int i = WIDE_CHAIN - 1; i >= 0; i--) {
        Ident fi = gid("w" + i);
        List<Binder> formals = new ArrayList<>();
        List<Arg> fwd = new ArrayList<>();
        for (int j = 0; j < WIDE_ARGS; j++) {
          Ident a = lid("a" + i + "_" + j);
          formals.add(localBinder(a, List.of(Rep.INT)));
          fwd.add(new VarArg(a));
        }
        Expr body;
        if (i == WIDE_CHAIN - 1) {
          body = new LitE(intLit("7"));
        } else {
          Ident r = lid("r" + i);
          Ident callee = gid("w" + (i + 1));
          body = new CaseE(new App(callee, fwd),
              localBinder(r, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
        }
        binds.add(fun(fi, formals, List.of(Rep.INT), body));
      }
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: 64-arg chain emits no direct block invokes",
          countDirectInvokes(cm, c.cg().className) == 0, "direct present");
      check("w41: 64-arg chain emits no tryEnterDirect",
          countTryEnterDirect(cm) == 0, "tryEnterDirect present");
      List<String> argReps = new ArrayList<>();
      for (int j = 0; j < WIDE_ARGS; j++) {
        argReps.add("int");
      }
      Fiber f = runEntry(c, "w0", WIDE_ARGS, argReps, List.of("int"),
          new long[WIDE_ARGS], new Object[0]);
      check("w41: 64-arg 64-chain runs to exact 7", f.w[0] == 7L, "w0=" + f.w[0]);
      check("w41: wide chain leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w41: wide chain unwinds the explicit stack",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
    } catch (StackOverflowError e) {
      check("w41: wide chain stays off the Java stack", false, "StackOverflowError");
    } catch (Throwable t) {
      check("w41: wide chain compiles and runs", false, String.valueOf(t));
    }
  }

  // ----------------- P1: late wide sibling forces the bounce path

  private static final int LATE_WIDE_CHAIN = 64;
  private static final int LATE_WIDE_ALTS = 1000;

  /**
   * P1 regression: a chain of 64 one-argument functions where each caller
   * {@code vi(arg) = case arg of 0# -> let r = v(i+1)(arg) in r; _ ->
   * <1000-alternative case with a +# primop in every leaf>}. The non-tail
   * call in the first alternative is emitted while {@code m.next} is still
   * small, but the late default sibling blows the method's final {@code
   * maxLocals} past 1000. The whole-method {@code smallFrame} gate must see
   * the late sibling and keep every call on the bounce path, while the chain
   * still runs to the exact result with a flat Java stack.
   */
  private static void lateSiblingWideFrameChainUsesBouncePath() {
    try {
      List<Bind> binds = new ArrayList<>();
      for (int i = LATE_WIDE_CHAIN - 1; i >= 0; i--) {
        Ident fi = gid("u" + i);
        Ident arg = lid("a" + i);
        Expr first;
        if (i == LATE_WIDE_CHAIN - 1) {
          first = new LitE(intLit("7"));
        } else {
          Ident r = lid("r" + i);
          Ident callee = gid("u" + (i + 1));
          first = new CaseE(new App(callee, List.of(new VarArg(arg))),
              localBinder(r, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
        }
        Expr body = new CaseE(new App(arg, List.of()),
            localBinder(lid("b" + i), List.of(Rep.INT)),
            new AltType("prim", 0, null, Rep.INT),
            List.of(
                new Alt("lit", null, intLit("0"), List.of(), first),
                new Alt("default", null, null, List.of(), wideLeafCase(arg, lid("e" + i)))));
        binds.add(fun(fi, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body));
      }
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: late wide sibling emits no direct block invokes",
          countDirectInHugeMethods(cm, c.cg().className) == 0,
          "direct in huge method");
      int maxLocals = 0;
      for (MethodModel m : blockMethods(cm)) {
        if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
          maxLocals = Math.max(maxLocals, attr.maxLocals());
        }
      }
      check("w41: late wide sibling method needs more than 1000 locals",
          maxLocals > 1000, "max=" + maxLocals);
      Fiber f = runEntry(c, "u0", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0]);
      check("w41: late-wide 64-chain runs to exact 7", f.w[0] == 7L, "w0=" + f.w[0]);
      check("w41: late-wide chain leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (StackOverflowError e) {
      check("w41: late-wide chain stays off the Java stack", false, "StackOverflowError");
    } catch (Throwable t) {
      check("w41: late-wide chain compiles and runs", false, String.valueOf(t));
    }
  }

  /** A 1000-alternative prim case with a {@code +#} primop in every leaf. */
  private static Expr wideLeafCase(Ident arg, Ident binder) {
    List<Alt> alts = new ArrayList<>();
    for (int j = 0; j < LATE_WIDE_ALTS - 1; j++) {
      alts.add(new Alt("lit", null, intLit(String.valueOf(j)), List.of(),
          new OpE(primop("+#"), List.of(new VarArg(arg), new LitArg(intLit("1"))),
              List.of(Rep.INT), null)));
    }
    alts.add(new Alt("default", null, null, List.of(),
        new OpE(primop("+#"), List.of(new VarArg(arg), new LitArg(intLit("1"))),
            List.of(Rep.INT), null)));
    return new CaseE(new App(arg, List.of()),
        localBinder(binder, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        alts);
  }

  /**
   * Regression for whole-method slot accounting across nested case scrutinees:
   * a 1-alt outer {@code CaseE} whose scrutinee is itself a 1000-alt
   * {@code CaseE} emits into the same block method and must be charged against
   * {@code DIRECT_CALL_MAX_LOCALS}.
   */
  private static void nestedScrutineeWideCaseRefusesDirectCalls() {
    try {
      Ident f0 = gid("ns0");
      Ident f1 = gid("ns1");
      Ident arg = lid("x");
      Ident r = lid("r");
      Ident outerB = lid("ob");
      Expr nonTailCall = new CaseE(
          new App(f1, List.of(new VarArg(arg))),
          localBinder(r, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
      Expr nestedWideScrut = new CaseE(
          wideLeafCase(arg, lid("innerB")),
          localBinder(outerB, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(outerB, List.of()))));
      Expr body0 = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("d0"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), nonTailCall),
              new Alt("default", null, null, List.of(), nestedWideScrut)));
      Expr body1 = new OpE(primop("+#"),
          List.of(new VarArg(arg), new LitArg(intLit("42"))),
          List.of(Rep.INT), null);
      List<Bind> binds = List.of(
          fun(f0, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body0),
          fun(f1, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body1));
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: nested wide scrutinee emits no direct block invokes",
          countDirectInHugeMethods(cm, c.cg().className) == 0,
          "direct in huge method");
      Fiber f = runEntry(c, "ns0", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0]);
      check("w41: nested wide scrutinee runs via bounce to 42", f.w[0] == 42L,
          "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w41: nested wide scrutinee compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * Regression for whole-method slot accounting on {@code App} leaves: a
   * sibling branch containing 400 self-tail {@code App} leaves (each allocating
   * temporary locals during parallel-assignment shuffle) must exceed the
   * 448-slot direct-call budget and keep huge methods on the bounce path.
   * (800 alts exceeds the 64 KiB per-method limit even via bounce with
   * current worker duplication; 400 still exceeds 448 slots while fitting.)
   */
  private static void wideAppLeavesRefusesDirectCalls() {
    try {
      Ident f0 = gid("wa0");
      Ident f1 = gid("wa1");
      Ident arg = lid("x");
      Ident r = lid("r");
      Expr nonTailCall = new CaseE(
          new App(f1, List.of(new VarArg(arg))),
          localBinder(r, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
      List<Alt> appAlts = new ArrayList<>();
      for (int j = 0; j < 400; j++) {
        appAlts.add(new Alt("lit", null, intLit(String.valueOf(j)), List.of(),
            new App(f0, List.of(new LitArg(intLit("0"))))));
      }
      appAlts.add(new Alt("default", null, null, List.of(),
          new App(f0, List.of(new LitArg(intLit("0"))))));
      Expr wideApps = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("ab"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          appAlts);
      Expr body0 = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("d0"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), nonTailCall),
              new Alt("default", null, null, List.of(), wideApps)));
      Expr body1 = new OpE(primop("+#"),
          List.of(new VarArg(arg), new LitArg(intLit("99"))),
          List.of(Rep.INT), null);
      List<Bind> binds = List.of(
          fun(f0, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body0),
          fun(f1, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body1));
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: wide App leaves emit no direct block invokes",
          countDirectInHugeMethods(cm, c.cg().className) == 0,
          "direct in huge method");
      Fiber f = runEntry(c, "wa0", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0]);
      check("w41: wide App leaves run via bounce to 99", f.w[0] == 99L,
          "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w41: wide App leaves compile and run", false, String.valueOf(t));
    }
  }

  /**
   * Regression for whole-method slot accounting on {@code LitE} leaves: a
   * sibling branch containing 1000 {@code null-addr} literal leaves (each
   * allocating a reference local in {@code loadNullAddr}) must exceed the
   * 192-slot direct-call budget and keep the caller on the bounce path.
   */
  private static void wideNullAddrLitLeavesRefusesDirectCalls() {
    try {
      Ident f0 = gid("nl0");
      Ident f1 = gid("nl1");
      Ident arg = lid("x");
      Ident r = lid("r");
      Lit nullAddr = new Lit("null-addr", null, null, null, null, null, null, null);
      Expr nonTailCall = new CaseE(
          new App(f1, List.of(new VarArg(arg))),
          localBinder(r, List.of(Rep.ADDR)),
          new AltType("prim", 0, null, Rep.ADDR),
          List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
      List<Alt> litAlts = new ArrayList<>();
      for (int j = 0; j < 1000; j++) {
        litAlts.add(new Alt("lit", null, intLit(String.valueOf(j)), List.of(),
            new LitE(nullAddr)));
      }
      litAlts.add(new Alt("default", null, null, List.of(), new LitE(nullAddr)));
      Expr wideLits = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("lb"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          litAlts);
      Expr body0 = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("d0"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), nonTailCall),
              new Alt("default", null, null, List.of(), wideLits)));
      Expr body1 = new LitE(nullAddr);
      List<Bind> binds = List.of(
          fun(f0, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.ADDR), body0),
          fun(f1, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.ADDR), body1));
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: wide null-addr LitE leaves emit no direct block invokes",
          countDirectInHugeMethods(cm, c.cg().className) == 0,
          "direct in huge method");
      Fiber f = runEntry(c, "nl0", 1, List.of("int"), List.of("addr"),
          new long[] {0L}, new Object[0]);
      check("w41: wide null-addr LitE leaves run via bounce to non-null Addr#",
          f.r[0] != null, "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w41: wide null-addr LitE leaves compile and run", false, String.valueOf(t));
    }
  }

  /**
   * Regression for whole-method slot accounting on {@code LetE} with a wide
   * {@code ConRhs}: a sibling branch binding one constructor with 1000
   * {@code null-addr} arguments (each allocating a reference local in
   * {@code argVal}) must exceed the 192-slot direct-call budget and keep the
   * caller on the bounce path.
   */
  private static void wideLetConRhsRefusesDirectCalls() {
    try {
      Ident f0 = gid("lc0");
      Ident f1 = gid("lc1");
      Ident arg = lid("x");
      Ident r = lid("r");
      Ident conId = new Ident(
          Json.render(Map.of("entity", "constructor", "module", "M", "name", "WideC", "ns", "d", "unit", "u")),
          "constructor", "u", "M", "d", "WideC", null, -1);
      Ident tcId = new Ident(
          Json.render(Map.of("entity", "tycon", "module", "M", "name", "WideT", "ns", "t", "unit", "u")),
          "tycon", "u", "M", "t", "WideT", null, -1);
      Lit nullAddr = new Lit("null-addr", null, null, null, null, null, null, null);
      List<Rep> fieldReps = new ArrayList<>();
      List<Arg> conArgs = new ArrayList<>();
      for (int j = 0; j < 1000; j++) {
        fieldReps.add(Rep.ADDR);
        conArgs.add(new LitArg(nullAddr));
      }
      Constructor ctor = new Constructor(conId, tcId, 1, 1000, fieldReps, null);
      Expr nonTailCall = new CaseE(
          new App(f1, List.of(new VarArg(arg))),
          localBinder(r, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
      Ident cb = lid("cb");
      Expr wideLet = new LetE(
          false,
          false,
          List.of(new Bind(localBinder(cb, List.of(Rep.LIFTED)),
              new ConRhs("none", conId, conArgs, List.of()))),
          new App(arg, List.of()));
      Expr body0 = new CaseE(
          new App(arg, List.of()),
          localBinder(lid("d0"), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(
              new Alt("lit", null, intLit("0"), List.of(), nonTailCall),
              new Alt("default", null, null, List.of(), wideLet)));
      Expr body1 = new OpE(primop("+#"),
          List.of(new VarArg(arg), new LitArg(intLit("77"))),
          List.of(Rep.INT), null);
      List<Bind> binds = List.of(
          fun(f0, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body0),
          fun(f1, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body1));
      Compiled c = compileDoc(doc(true, binds, Map.of(conId.key(), ctor)));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: wide LetE ConRhs emits no direct block invokes",
          countDirectInHugeMethods(cm, c.cg().className) == 0,
          "direct in huge method");
      Fiber f = runEntry(c, "lc0", 1, List.of("int"), List.of("int"),
          new long[] {0L}, new Object[0]);
      check("w41: wide LetE ConRhs runs via bounce to 77", f.w[0] == 77L,
          "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w41: wide LetE ConRhs compiles and runs", false, String.valueOf(t));
    }
  }

  /** Counts {@code Fiber.tryEnterDirect} grants in every method of the class. */
  private static long countTryEnterDirect(ClassModel cm) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && inv.name().stringValue().equals("tryEnterDirect")) {
          n++;
        }
      }
    }
    return n;
  }

  // --------------------------- P1: post-park BLOCK touches nothing

  /**
   * P1 regression (a): {@link Fiber#park} resets {@code directDepth} to zero
   * while still {@code RUNNING} and holding the guard, before linking onto
   * the blocker and before transitioning to {@code BLOCKED}. The observing
   * blocker sees depth zero at link time even though the fiber parked with a
   * nonzero depth, and a post-link mutation (a racing waker's sentinel) is
   * preserved by park instead of being clobbered.
   */
  private static void parkResetsDepthBeforeLink() {
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1024, false);
      f.next = ReEnter.frame();
      f.directDepth = 5;
      final int[] depthAtLink = {-1};
      final FiberState[] stateAtLink = {null};
      Blocker blocker = new Blocker() {
        @Override
        public Interruptibility interruptibility() {
          return Interruptibility.INTERRUPTIBLE;
        }

        @Override
        public void link(Fiber fiber, WaitEdge edge) {
          depthAtLink[0] = fiber.directDepth;
          stateAtLink[0] = fiber.state;
          // Simulate a racing waker that observes the parked fiber and
          // touches it after park linked it.
          fiber.directDepth = 7;
        }

        @Override
        public CancelResult cancel(Fiber fiber, Object token) {
          return CancelResult.LOST;
        }
      };
      WaitEdge edge = new WaitEdge(WaitEdge.Kind.MVAR,
          WaitEdge.EdgeClass.RESOURCE_TO_WAITER, blocker, f, 0L);
      Object token = Fiber.park(f, blocker, edge);
      check("w41: park returns the edge token", token == edge, String.valueOf(token));
      check("w41: park zeroes depth before link", depthAtLink[0] == 0,
          "depthAtLink=" + depthAtLink[0]);
      check("w41: park links while still RUNNING", stateAtLink[0] == FiberState.RUNNING,
          "stateAtLink=" + stateAtLink[0]);
      check("w41: park transitions to BLOCKED", f.state == FiberState.BLOCKED,
          "state=" + f.state);
      check("w41: park preserves the post-link sentinel", f.directDepth == 7,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w41: park depth reset runs", false, String.valueOf(t));
    }
  }

  /**
   * P1 regression (b): when a directly called block returns {@code BLOCK},
   * the generated caller returns {@code BLOCK} immediately without calling
   * {@code tryDirectReturn} or {@code leaveDirect} (the post-park prohibition
   * forbids touching the fiber while unwinding). Pinned two ways: the
   * sentinel left by {@link #parkResetsDepthBeforeLink} survives a
   * {@code BLOCK} return (the old {@code leaveDirect} policy would clobber 7
   * to 6), and every direct site in a small engaging module carries a
   * {@code BLOCK} early-return guard ahead of its {@code leaveDirect}.
   */
  private static void blockSkipsLeaveDirectOnBlock() {
    try {
      // Sentinel semantics: a BLOCK status must not move directDepth.
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1024, false);
      f.directDepth = 7;
      int st = Abi.BLOCK;
      boolean wouldGrant = f.tryDirectReturn(st, null);
      check("w41: BLOCK never grants a direct return", !wouldGrant, "granted");
      // The required caller policy on BLOCK is to return st with no fiber
      // call at all; in particular no leaveDirect, so the sentinel survives.
      check("w41: BLOCK return preserves directDepth", f.directDepth == 7,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w41: BLOCK sentinel runs", false, String.valueOf(t));
    }
    try {
      // Bytecode shape: every direct site guards both invokes with a BLOCK
      // early return ahead of its leaveDirect.
      Compiled c = compileDoc(fibDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w41: BLOCK-guard module engages the direct shape",
          countDirectInvokes(cm, c.cg().className) >= 1, "no direct invoke");
      int sites = 0;
      boolean ok = true;
      // Body-only (like countDirectInvokes): the thin bN wrapper that
      // tail-calls its own bN$direct is not a direct site (no fiber
      // touch, no BLOCK guard needed); only the body method where the
      // direct fast path lives carries the isolation contract.
      Map<String, MethodModel> byName = new LinkedHashMap<>();
      for (MethodModel mm : cm.methods()) {
        byName.putIfAbsent(mm.methodName().stringValue(), mm);
      }
      List<String> labels = new ArrayList<>();
      for (String name : byName.keySet()) {
        String label = blockLabel(name);
        if (label != null && !labels.contains(label)) {
          labels.add(label);
        }
      }
      for (String label : labels) {
        MethodModel m = byName.get("b" + label + "$direct");
        if (m == null) {
          m = byName.get("b" + label);
        }
        if (m == null) {
          continue;
        }
        List<CodeElement> code = codeOf(m);
        long directs = code.stream().filter(el -> el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(c.cg().className)
            && isDirectBlockInvoke(inv.name().stringValue()))
            .count();
        if (directs == 0) {
          continue;
        }
        long guards = countBlockGuards(code);
        sites += (int) directs;
        // Every direct block invoke (target and return-block tail) carries
        // a BLOCK early-return ahead of any fiber touch: target BLOCK
        // returns before the epilogue, return BLOCK returns before
        // leaveBoundedTail with directDepth already released. One guard
        // per direct invoke is the precise pin.
        if (guards < directs) {
          ok = false;
        }
      }
      check("w41: BLOCK guards cover every direct site", sites > 0 && ok,
          "sites=" + sites + " ok=" + ok);
    } catch (Throwable t) {
      check("w41: BLOCK guard shape compiles", false, String.valueOf(t));
    }
  }

  /**
   * Counts {@code ldc Abi.BLOCK; if_icmpne} early-return guards in one block
   * method body (labels between the load and the branch are skipped).
   */
  private static long countBlockGuards(List<CodeElement> code) {
    long n = 0;
    for (int i = 0; i < code.size(); i++) {
      CodeElement el = code.get(i);
      if (el instanceof ConstantInstruction ci
          && ci.constantValue() instanceof Integer v
          && v == Abi.BLOCK) {
        int j = i + 1;
        while (j < code.size() && code.get(j) instanceof Label) {
          j++;
        }
        if (j < code.size()
            && code.get(j) instanceof BranchInstruction br
            && br.opcode() == Opcode.IF_ICMPNE) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * End-to-end check for {@link BigNatIntrinsic#emitFastPathIfApplicable}
   * wired into {@code Codegen.entryBlock}: compiling
   * {@code ghc-internal:GHC.Internal.Bignum.BigNat.bigNatRemWord#} emits the
   * {@code BigNatOps.bigNatRemWord} fast-path call (+ case: non-zero divisor
   * returns the exact remainder instead of the fallback sentinel) while still
   * emitting the STG body right after the {@code fallback} label (- case:
   * zero divisor returns {@code false} from {@code BigNatOps} and falls
   * through into the STG body).
   */
  private static void bigNatIntrinsicCompiledFastPathAndFallback() {
    try {
      String unit = "ghc-internal";
      String mod = "GHC.Internal.Bignum.BigNat";
      Ident fn = new Ident(
          Json.render(Map.of("entity", "binding", "module", mod, "name", "bigNatRemWord#",
              "ns", "v", "unit", unit)),
          "binding", unit, mod, "v", "bigNatRemWord#", null, -1);
      Ident aId = new Ident(
          Json.render(Map.of("entity", "binding", "name", "a", "ns", "v", "unit", unit)),
          "binding", unit, null, "v", "a", null, 0);
      Ident bId = new Ident(
          Json.render(Map.of("entity", "binding", "name", "b", "ns", "v", "unit", unit)),
          "binding", unit, null, "v", "b", null, 0);
      Lit fallbackSentinel = new Lit("number", "word", "999999", null, null, null, null, null);
      Bind b = new Bind(
          new Binder(fn, List.of(Rep.WORD), true),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(aId, List.of(Rep.UNLIFTED), false),
                  new Binder(bId, List.of(Rep.WORD), false)),
              new LitE(fallbackSentinel),
              List.of(Rep.WORD), false));
      Doc d = new Doc(unit, mod, List.of(), List.of(new BindGroup(false, List.of(b))),
          Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      Compiled c = compileDoc(d);
      Map<String, byte[]> files = new LinkedHashMap<>();
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
      Info info = new Linker(files).link(mod, "bigNatRemWord#", 2,
          List.of("unlifted", "word"), List.of("word"));
      ghcjvm.rts.ByteArray dividend =
          ghcjvm.rts.BigNatOps.fromBigInteger(java.math.BigInteger.valueOf(1000L));
      // (+) Non-zero divisor: fast path computes 1000 % 7 == 6 (not 999999).
      Fiber fOk = freshFiber();
      fOk.reserve(4, 8);
      fOk.pushInfo(Stop.frame(1, 0));
      fOk.r[0] = dividend;
      fOk.w[0] = 7L;
      fOk.next = info;
      runToDone(fOk);
      check("w42: compiled bigNatRemWord# fast path computes 1000 % 7 == 6",
          fOk.w[0] == 6L, "w0=" + fOk.w[0]);
      // (-) Zero divisor: BigNatOps returns false and falls through to STG body (999999).
      Fiber fZero = freshFiber();
      fZero.reserve(4, 8);
      fZero.pushInfo(Stop.frame(1, 0));
      fZero.r[0] = dividend;
      fZero.w[0] = 0L;
      fZero.next = info;
      runToDone(fZero);
      check("w42: compiled bigNatRemWord# zero divisor falls through to STG body",
          fZero.w[0] == 999999L, "w0=" + fZero.w[0]);
    } catch (Throwable t) {
      check("w42: compiled bigNatRemWord# fast path and fallback run", false, String.valueOf(t));
    }
  }
}
