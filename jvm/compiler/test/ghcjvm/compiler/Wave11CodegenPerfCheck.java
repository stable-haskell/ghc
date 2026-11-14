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
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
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
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 11-1 compiler-lowering checks (task {@code Perf Wave 11-1}): scalar
 * {@code b<N>$direct} entries and their direct-call fast path, {@code
 * tableswitch}/{@code lookupswitch} case dispatch, single-cast {@code
 * readFields}, flat small-capture {@code Pap.of*} emission, zero-box
 * {@code invokedynamic FfiDowncallBootstrap} FFI sites (W20-2), and the
 * cross-module {@code GHC.Internal.Base} arithmetic intrinsics.
 *
 * <p>Every section pins both shape (bytecode) and behavior (linked execution
 * through the production {@link Dispatcher}). A {@code main} plus {@code
 * run} entry mirrors the neighboring wave checks; integration wires it into
 * the suite once (Makefile wiring is owned by integration, not this slice).
 */
public final class Wave11CodegenPerfCheck {
  private Wave11CodegenPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    directShapeAndExact();
    directFuelYieldResumes();
    directDeepChainSpills();
    directRaisePropagates();
    directBlockPolicy();
    algSwitchDenseSparse();
    primSwitchDenseSparse();
    primFloatKeepsChain();
    singleCastReadFields();
    flatPapEmission();
    flatPapExecution();
    unboxedFfiArity();
    baseArithFastAndFallback();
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

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", "M", "d", name, null, -1);
  }

  private static Ident extToken(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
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
    return new Doc("u", "M", List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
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

  /** Counts {@code invokevirtual} to a same-class {@code b<label>$direct} method. */
  private static long countDirectScalarInvokes(ClassModel cm, String internalClass) {
    long n = 0;
    for (MethodModel m : blockMethods(cm)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.opcode() == Opcode.INVOKEVIRTUAL
            && inv.owner().asInternalName().equals(internalClass)
            && inv.name().stringValue().contains("$direct")) {
          n++;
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

  /** Fresh fiber with a generous explicit-stack limit. */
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

  // ------------------------------------------------------------ $direct shape

  /**
   * {@code add a b = a +# b} called non-tail from {@code go}: the callee gets
   * a {@code b<N>$direct} entry, its wrapper tail-calls it, the call site
   * invokes the scalar entry, and the result is exact.
   */
  private static void directShapeAndExact() {
    try {
      Ident add = gid("w11add");
      Ident go = gid("w11go");
      Ident a = lid("w11a");
      Ident b = lid("w11b");
      Ident s = lid("w11s");
      Bind addBind = fun(add,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT),
          new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
              List.of(Rep.INT), null));
      Expr goBody = new CaseE(new App(add, List.of(new VarArg(a), new VarArg(b))),
          localBinder(s, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
      Bind goBind = fun(go,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT), goBody);
      Compiled c = compileDoc(doc(true, List.of(addBind, goBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      Map<String, String> directOf = new LinkedHashMap<>();
      for (MethodModel m : cm.methods()) {
        String name = m.methodName().stringValue();
        if (name.contains("$direct")) {
          directOf.put(name, name.substring(0, name.indexOf("$direct")));
        }
      }
      check("w11: scalar $direct entries exist", !directOf.isEmpty(), "none");
      boolean wrappersOk = true;
      for (Map.Entry<String, String> e : directOf.entrySet()) {
        boolean found = false;
        for (MethodModel m : cm.methods()) {
          if (!m.methodName().stringValue().equals(e.getValue())) {
            continue;
          }
          for (CodeElement el : codeOf(m)) {
            if (el instanceof InvokeInstruction inv
                && inv.name().stringValue().equals(e.getKey())) {
              found = true;
            }
          }
        }
        wrappersOk &= found;
      }
      check("w11: every $direct has a wrapper tail-calling it", wrappersOk, "" + directOf);
      check("w11: call sites invoke $direct",
          countDirectScalarInvokes(cm, c.cg().className) >= 1, "no $direct invoke");
      Fiber f = runEntry(c, "w11go", 2, List.of("int", "int"), List.of("int"),
          new long[] {40L, 2L}, new Object[0]);
      check("w11: $direct call is exact", f.w[0] == 42L, "w0=" + f.w[0]);
      check("w11: $direct leaves no depth", f.directDepth == 0, "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w11: $direct module compiles and runs", false, String.valueOf(t));
    }
  }

  private static final Ident NIL_ID = conIdent("w11Nil");
  private static final Ident CONS_ID = conIdent("w11Cons");
  private static final Constructor NIL_CTOR =
      new Constructor(NIL_ID, null, 0, 0, List.of(), null);
  private static final Constructor CONS_CTOR =
      new Constructor(CONS_ID, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null);

  /**
   * {@code sumGo xs acc} with one word and one lifted formal (scalar lanes):
   * the wrap call engages {@code $direct}, and with nearly no fuel the loop
   * backedge yields through the open scalar frame and resumes exactly.
   */
  private static Bind sumGoBind(Ident sumGo) {
    Ident xs = lid("w11xs");
    Ident acc = lid("w11acc");
    Ident bxs = lid("w11bxs");
    Ident x = lid("w11x");
    Ident xr = lid("w11xr");
    Ident s = lid("w11s");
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
    return Con.make(consInfo, new long[] {head}, new Object[] {tail});
  }

  private static Object intList(Info nilInfo, Info consInfo, int n) {
    Object tail = Con.make(nilInfo, new long[0], new Object[0]);
    for (int i = n - 1; i >= 0; i--) {
      tail = consCell(consInfo, i, tail);
    }
    return tail;
  }

  private static void directFuelYieldResumes() {
    try {
      Ident sumGo = gid("w11sumGo");
      Ident wrap = gid("w11wrap");
      Ident wxs = lid("w11wxs");
      Ident wr = lid("w11wr");
      Expr wrapBody = new CaseE(new App(sumGo,
          List.of(new VarArg(wxs), new LitArg(intLit("0")))),
          localBinder(wr, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(wr, List.of()))));
      Bind wrapBind = fun(wrap, List.of(localBinder(wxs, List.of(Rep.LIFTED))),
          List.of(Rep.INT), wrapBody);
      Compiled c = compileDoc(doc(true, List.of(sumGoBind(sumGo), wrapBind),
          Map.of(NIL_ID.key(), NIL_CTOR, CONS_ID.key(), CONS_CTOR)));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w11: wrap engages the $direct shape",
          countDirectScalarInvokes(cm, c.cg().className) >= 1, "no $direct invoke");
      Info entry = linkEntry(c, "w11wrap", 1, List.of("lifted"), List.of("int"));
      Info nilInfo = Info.constructor("M:w11Nil", 0, new byte[0]);
      Info consInfo = Info.constructor("M:w11Cons", 1, new byte[] {Abi.REP_INT});
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        check("w11: wrap reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = intList(nilInfo, consInfo, 500);
      f.next = entry;
      f.fuel = 5L;
      f.yieldToScheduler = true;
      int yields = runToDone(f);
      check("w11: $direct fuel preemption yields and resumes", yields >= 1, "yields=" + yields);
      check("w11: fuel-preempted $direct run is exact", f.w[0] == 124750L, "w0=" + f.w[0]);
      check("w11: preemption leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w11: $direct wrap/sumGo compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * A chain of 40 one-word functions stays on the scalar fast path: frames
   * spill to the explicit stack past the depth cap while the Java stack
   * stays flat (no {@code StackOverflowError}) and the result is exact.
   */
  private static void directDeepChainSpills() {
    try {
      int depth = 40;
      List<Bind> binds = new ArrayList<>();
      for (int i = depth - 1; i >= 0; i--) {
        Ident fi = gid("w11c" + i);
        Ident arg = lid("w11ca" + i);
        Expr body;
        if (i == depth - 1) {
          body = new App(arg, List.of());
        } else {
          Ident r = lid("w11cr" + i);
          Ident callee = gid("w11c" + (i + 1));
          body = new CaseE(new App(callee, List.of(new VarArg(arg))),
              localBinder(r, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
        }
        binds.add(fun(fi, List.of(localBinder(arg, List.of(Rep.INT))), List.of(Rep.INT), body));
      }
      Compiled c = compileDoc(doc(true, binds, Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w11: deep chain engages the $direct shape",
          countDirectScalarInvokes(cm, c.cg().className) >= 1, "no $direct invoke");
      Fiber f = runEntry(c, "w11c0", 1, List.of("int"), List.of("int"),
          new long[] {7L}, new Object[0]);
      check("w11: deep $direct chain spills to the exact result", f.w[0] == 7L, "w0=" + f.w[0]);
      check("w11: deep chain leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w11: deep chain unwinds the explicit stack",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
    } catch (StackOverflowError e) {
      check("w11: deep chain stays off the Java stack", false, "StackOverflowError");
    } catch (Throwable t) {
      check("w11: deep chain compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * {@code boom p = raise# p} called non-tail from {@code goRaise}: the
   * {@code RAISE} status propagates through the scalar Java frames with the
   * explicit stack intact, and depth accounting is restored.
   */
  private static void directRaisePropagates() {
    try {
      Ident boom = gid("w11boom");
      Ident goRaise = gid("w11goRaise");
      Ident p = lid("w11p");
      Ident q = lid("w11q");
      Ident s = lid("w11s");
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
      check("w11: raising call engages the $direct shape",
          countDirectScalarInvokes(cm, c.cg().className) >= 1, "no $direct invoke");
      Info info = linkEntry(c, "w11goRaise", 1, List.of("lifted"), List.of("int"));
      Object payload = new Object();
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        check("w11: raise reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = payload;
      f.next = info;
      int status = Dispatcher.run(f);
      check("w11: raise inside $direct faults uncaught", status == Abi.FAULT
          && f.faultMessage() != null && f.faultMessage().contains("uncaught"),
          "status=" + status + " fault=" + f.faultMessage());
      check("w11: raise leaves no direct depth", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w11: raise unwinds the explicit stack",
          f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
          "w=" + f.stackDepthWords() + " r=" + f.stackDepthRefs());
    } catch (Throwable t) {
      check("w11: raise module compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * P1 BLOCK isolation for scalar sites: the post-park prohibition is an RTS
   * property (park zeroes depth before linking), and every scalar call site
   * keeps both BLOCK early-return guards ahead of its {@code leaveDirect}.
   *
   * <p>W14-3 amends the census, not the invariant: a call site diverted to a
   * same-class {@code $pure} worker is statusless (raw {@code long}/{@code
   * Object} return, no {@code Abi} status to guard), so its {@code
   * leaveDirect} needs no BLOCK guard. Such methods are skipped below; the
   * guard requirement still covers every status-observing site.
   */
  private static void directBlockPolicy() {
    try {
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1024, false);
      f.directDepth = 7;
      check("w11: BLOCK never grants a direct return", !f.tryDirectReturn(Abi.BLOCK, null),
          "granted");
      check("w11: BLOCK return preserves directDepth", f.directDepth == 7,
          "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w11: BLOCK sentinel runs", false, String.valueOf(t));
    }
    try {
      Ident add = gid("w11badd");
      Ident go = gid("w11bgo");
      Ident a = lid("w11ba");
      Ident b = lid("w11bb");
      Ident s = lid("w11bs");
      Bind addBind = fun(add,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT),
          new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
              List.of(Rep.INT), null));
      Expr goBody = new CaseE(new App(add, List.of(new VarArg(a), new VarArg(b))),
          localBinder(s, List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))));
      Bind goBind = fun(go,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT), goBody);
      Compiled c = compileDoc(doc(true, List.of(addBind, goBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w11: BLOCK-guard module engages the $direct shape",
          countDirectScalarInvokes(cm, c.cg().className) >= 1, "no $direct invoke");
      int sites = 0;
      boolean ok = true;
      boolean pureDiverted = false;
      for (MethodModel m : blockMethods(cm)) {
        List<CodeElement> code = codeOf(m);
        long leaves = code.stream()
            .filter(el -> el instanceof InvokeInstruction inv
                && inv.opcode() == Opcode.INVOKEVIRTUAL
                && inv.owner().asInternalName().equals("ghcjvm/rts/Fiber")
                && inv.name().stringValue().equals("leaveDirect"))
            .count();
        if (leaves == 0) {
          continue;
        }
        if (invokesPureWorker(code, c.cg().className)) {
          pureDiverted = true;
          continue;
        }
        long guards = countBlockGuards(code);
        sites += (int) leaves;
        if (guards < 2 * leaves) {
          ok = false;
        }
      }
      check("w11: BLOCK guards cover every scalar site",
          (sites > 0 && ok) || (sites == 0 && pureDiverted),
          "sites=" + sites + " ok=" + ok);
    } catch (Throwable t) {
      check("w11: BLOCK guard shape compiles", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------- switch dispatch

  private static boolean hasSwitch(ClassModel cm, boolean table) {
    for (MethodModel m : blockMethods(cm)) {
      for (CodeElement el : codeOf(m)) {
        if (table && el instanceof TableSwitchInstruction) {
          return true;
        }
        if (!table && el instanceof LookupSwitchInstruction) {
          return true;
        }
      }
    }
    return false;
  }

  private static long countSwitches(ClassModel cm, boolean table) {
    return countSwitchIn(cm, "", table);
  }

  /** Counts switch instructions in block methods whose name ends with {@code suffix}. */
  private static long countSwitchIn(ClassModel cm, String suffix, boolean table) {
    long n = 0;
    for (MethodModel m : blockMethods(cm)) {
      if (!m.methodName().stringValue().endsWith(suffix)) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (table && el instanceof TableSwitchInstruction) {
          n++;
        }
        if (!table && el instanceof LookupSwitchInstruction) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Dense tags {@code {0,1,2}} lower to {@code tableswitch}, sparse tags
   * {@code {0,100,200}} to {@code lookupswitch}; a two-alternative case
   * keeps the legacy chain. Results are exact through the switches.
   */
  private static void algSwitchDenseSparse() {
    try {
      Ident d0 = conIdent("w11D0");
      Ident d1 = conIdent("w11D1");
      Ident d2 = conIdent("w11D2");
      Ident s0 = conIdent("w11S0");
      Ident s1 = conIdent("w11S1");
      Ident s2 = conIdent("w11S2");
      Map<String, Constructor> ctors = Map.of(
          d0.key(), new Constructor(d0, null, 0, 1, List.of(Rep.INT), null),
          d1.key(), new Constructor(d1, null, 1, 1, List.of(Rep.INT), null),
          d2.key(), new Constructor(d2, null, 2, 1, List.of(Rep.INT), null),
          s0.key(), new Constructor(s0, null, 0, 1, List.of(Rep.INT), null),
          s1.key(), new Constructor(s1, null, 100, 1, List.of(Rep.INT), null),
          s2.key(), new Constructor(s2, null, 200, 1, List.of(Rep.INT), null),
          NIL_ID.key(), NIL_CTOR,
          CONS_ID.key(), CONS_CTOR);
      Ident dense = gid("w11dense");
      Ident sparse = gid("w11sparse");
      Ident two = gid("w11two");
      Ident v = lid("w11v");
      Ident w = lid("w11w");
      Ident x = lid("w11x");
      Bind denseBind = fun(dense, List.of(localBinder(v, List.of(Rep.LIFTED))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", d0, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new App(x, List.of())),
                  new Alt("data", d1, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
                          List.of(Rep.INT), null)),
                  new Alt("data", d2, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("2"))),
                          List.of(Rep.INT), null)),
                  new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
      Bind sparseBind = fun(sparse, List.of(localBinder(v, List.of(Rep.LIFTED))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", s0, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new App(x, List.of())),
                  new Alt("data", s1, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
                          List.of(Rep.INT), null)),
                  new Alt("data", s2, null, List.of(localBinder(x, List.of(Rep.INT))),
                      new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("2"))),
                          List.of(Rep.INT), null)),
                  new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
      Ident tx = lid("w11tx");
      Bind twoBind = fun(two, List.of(localBinder(tx, List.of(Rep.LIFTED))),
          List.of(Rep.INT),
          new CaseE(new App(tx, List.of()),
              localBinder(w, List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", NIL_ID, null, List.of(), new LitE(intLit("0"))),
                  new Alt("default", null, null, List.of(), new LitE(intLit("1"))))));
      Compiled c = compileDoc(doc(false, List.of(denseBind, sparseBind, twoBind), ctors));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      // Both the scalar entry and the cold slow-path return block switch;
      // the scalar entry is the hot path pinned here.
      check("w11: dense tags use tableswitch", countSwitchIn(cm, "$direct", true) == 1,
          "tables=" + countSwitchIn(cm, "$direct", true));
      check("w11: sparse tags use lookupswitch", countSwitchIn(cm, "$direct", false) == 1,
          "lookups=" + countSwitchIn(cm, "$direct", false));
      Info dInfo1 = Info.constructor("M:w11D1", 1, new byte[] {Abi.REP_INT});
      Info sInfo2 = Info.constructor("M:w11S2", 200, new byte[] {Abi.REP_INT});
      Fiber f = runEntry(c, "w11dense", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {Con.make(dInfo1, new long[] {40L}, new Object[0])});
      check("w11: dense switch dispatches exactly", f.w[0] == 41L, "w0=" + f.w[0]);
      f = runEntry(c, "w11sparse", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {Con.make(sInfo2, new long[] {40L}, new Object[0])});
      check("w11: sparse switch dispatches exactly", f.w[0] == 42L, "w0=" + f.w[0]);
      Info nilInfo = Info.constructor("M:w11Nil", 0, new byte[0]);
      f = runEntry(c, "w11two", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {Con.make(nilInfo, new long[0], new Object[0])});
      check("w11: two-alt case keeps the legacy chain result", f.w[0] == 0L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w11: alg switch module compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * Dense int keys lower to {@code tableswitch}, sparse keys (including a
   * char key) to {@code lookupswitch}; a 64-bit scrutinee outside int32 range
   * ({@code 0x1_0000_0001L}) hits the default with no aliasing.
   */
  private static void primSwitchDenseSparse() {
    try {
      Ident dense = gid("w11pdense");
      Ident sparse = gid("w11psparse");
      Ident two = gid("w11ptwo");
      Ident v = lid("w11pv");
      Ident w = lid("w11pw");
      Bind denseBind = fun(dense, List.of(localBinder(v, List.of(Rep.INT))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(
                  new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("10"))),
                  new Alt("lit", null, intLit("5"), List.of(), new LitE(intLit("50"))),
                  new Alt("lit", null, intLit("9"), List.of(), new LitE(intLit("90"))),
                  new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
      Lit charA = new Lit("char", null, "65", null, null, null, null, null);
      Bind sparseBind = fun(sparse, List.of(localBinder(v, List.of(Rep.INT))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(
                  new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("10"))),
                  new Alt("lit", null, charA, List.of(), new LitE(intLit("65"))),
                  new Alt("lit", null, intLit("100000"), List.of(), new LitE(intLit("7"))),
                  new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
      Bind twoBind = fun(two, List.of(localBinder(v, List.of(Rep.INT))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(
                  new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("10"))),
                  new Alt("default", null, null, List.of(), new LitE(intLit("-1"))))));
      Compiled c = compileDoc(doc(false, List.of(denseBind, sparseBind, twoBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w11: dense int keys use tableswitch", countSwitchIn(cm, "$direct", true) == 1,
          "tables=" + countSwitchIn(cm, "$direct", true));
      check("w11: sparse keys use lookupswitch", countSwitchIn(cm, "$direct", false) == 1,
          "lookups=" + countSwitchIn(cm, "$direct", false));
      Fiber f = runEntry(c, "w11pdense", 1, List.of("int"), List.of("int"),
          new long[] {5L}, new Object[0]);
      check("w11: dense prim switch is exact", f.w[0] == 50L, "w0=" + f.w[0]);
      f = runEntry(c, "w11psparse", 1, List.of("int"), List.of("int"),
          new long[] {65L}, new Object[0]);
      check("w11: char key switches exactly", f.w[0] == 65L, "w0=" + f.w[0]);
      f = runEntry(c, "w11pdense", 1, List.of("int"), List.of("int"),
          new long[] {0x1_0000_0001L}, new Object[0]);
      check("w11: 64-bit scrutinee does not alias int keys", f.w[0] == -1L, "w0=" + f.w[0]);
      f = runEntry(c, "w11psparse", 1, List.of("int"), List.of("int"),
          new long[] {0x1_0000_0001L}, new Object[0]);
      check("w11: 64-bit scrutinee misses lookupswitch too", f.w[0] == -1L, "w0=" + f.w[0]);
      f = runEntry(c, "w11ptwo", 1, List.of("int"), List.of("int"),
          new long[] {1L}, new Object[0]);
      check("w11: two-key prim case keeps the chain", f.w[0] == 10L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w11: prim switch module compiles and runs", false, String.valueOf(t));
    }
  }

  /**
   * Three double keys keep the legacy value-compare chain (float equality:
   * {@code -0.0 == 0.0}, NaN matches nothing — Goal 0022 A6).
   */
  private static void primFloatKeepsChain() {
    try {
      Ident d = gid("w11f");
      Ident v = lid("w11fv");
      Ident w = lid("w11fw");
      Lit d1 = new Lit("double", null, null,
          Long.toHexString(Double.doubleToLongBits(1.0)), null, null, null, null);
      Lit d2 = new Lit("double", null, null,
          Long.toHexString(Double.doubleToLongBits(2.0)), null, null, null, null);
      Lit d3 = new Lit("double", null, null,
          Long.toHexString(Double.doubleToLongBits(3.0)), null, null, null, null);
      Bind dBind = fun(d, List.of(localBinder(v, List.of(Rep.DOUBLE))),
          List.of(Rep.DOUBLE),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.DOUBLE)),
              new AltType("prim", 0, null, Rep.DOUBLE),
              List.of(
                  new Alt("lit", null, d1, List.of(), new LitE(d1)),
                  new Alt("lit", null, d2, List.of(), new LitE(d2)),
                  new Alt("lit", null, d3, List.of(), new LitE(d3)),
                  new Alt("default", null, null, List.of(), new LitE(d1)))));
      Compiled c = compileDoc(doc(false, List.of(dBind), Map.of()));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      check("w11: double keys keep the compare chain",
          countSwitches(cm, true) == 0 && countSwitches(cm, false) == 0,
          "tables=" + countSwitches(cm, true) + " lookups=" + countSwitches(cm, false));
      long twoBits = Double.doubleToLongBits(2.0);
      Fiber f = runEntry(c, "w11f", 1, List.of("double"), List.of("double"),
          new long[] {twoBits}, new Object[0]);
      check("w11: double dispatch matches by value", f.w[0] == twoBits, "w0=" + f.w[0]);
      long nanBits = Double.doubleToLongBits(Double.NaN);
      f = runEntry(c, "w11f", 1, List.of("double"), List.of("double"),
          new long[] {nanBits}, new Object[0]);
      check("w11: NaN matches nothing (default)", f.w[0] == Double.doubleToLongBits(1.0),
          "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w11: double case compiles and runs", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------- readFields

  /**
   * A two-field constructor binds both fields through a single checkcast;
   * the legacy path emitted one cast per field.
   */
  private static void singleCastReadFields() {
    try {
      Ident hd = gid("w11hd");
      Ident v = lid("w11hv");
      Ident w = lid("w11hw");
      Ident x = lid("w11hx");
      Ident xr = lid("w11hxr");
      Bind hdBind = fun(hd, List.of(localBinder(v, List.of(Rep.LIFTED))),
          List.of(Rep.INT),
          new CaseE(new App(v, List.of()),
              localBinder(w, List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(
                  new Alt("data", NIL_ID, null, List.of(), new LitE(intLit("0"))),
                  new Alt("data", CONS_ID, null,
                      List.of(localBinder(x, List.of(Rep.INT)),
                          localBinder(xr, List.of(Rep.LIFTED))),
                      new App(x, List.of())))));
      Compiled c = compileDoc(doc(false, List.of(hdBind),
          Map.of(NIL_ID.key(), NIL_CTOR, CONS_ID.key(), CONS_CTOR)));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      ClassDesc w1r1 = ClassDesc.of("ghcjvm.rts.Con$W1R1");
      long directShapeCasts = 0;
      long slowShapeCasts = 0;
      for (MethodModel m : blockMethods(cm)) {
        for (CodeElement el : codeOf(m)) {
          if (el instanceof TypeCheckInstruction tci
              && tci.opcode() == Opcode.CHECKCAST
              && tci.type().asSymbol().equals(w1r1)) {
            if (m.methodName().stringValue().contains("$direct")) {
              directShapeCasts++;
            } else {
              slowShapeCasts++;
            }
          }
        }
      }
      // The scalar entry casts the two-field constructor once instead of
      // once per field. (This proven-inline shape keeps no slow-path
      // return block; cold slow paths elsewhere keep the legacy shape and
      // are covered by execution across the suite.)
      check("w11: scalar entry casts two bound fields once", directShapeCasts == 1,
          "direct=" + directShapeCasts + " slow=" + slowShapeCasts);
      Info nilInfo = Info.constructor("M:w11Nil", 0, new byte[0]);
      Info consInfo = Info.constructor("M:w11Cons", 1, new byte[] {Abi.REP_INT});
      Fiber f = runEntry(c, "w11hd", 1, List.of("lifted"), List.of("int"),
          new long[0],
          new Object[] {consCell(consInfo, 11L, Con.make(nilInfo, new long[0], new Object[0]))});
      check("w11: single-cast fields read exactly", f.w[0] == 11L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w11: readFields module compiles and runs", false, String.valueOf(t));
    }
  }

  // --------------------------------------------------------------- flat Pap

  private static boolean hasInvoke(byte[] bytes, String owner, String name) {
    try {
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().get()) {
          if (el instanceof InvokeInstruction ii
              && ii.method().owner().asInternalName().equals(owner)
              && ii.method().name().stringValue().equals(name)) {
            return true;
          }
        }
      }
    } catch (Throwable t) {
      return false;
    }
    return false;
  }

  /**
   * W20-2: whether the class carries an {@code invokedynamic
   * FfiDowncallBootstrap.<name>} site with the exact zero-box {@code
   * (long x arity) -> long} call type the scalar foreign path emits.
   */
  private static boolean hasIndyArity(byte[] bytes, String bootName, int arity) {
    try {
      for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().get()) {
          if (el instanceof InvokeDynamicInstruction indy
              && indy.bootstrapMethod() != null
              && indy.bootstrapMethod().owner().equals(
                  ClassDesc.of("ghcjvm.rts.FfiDowncallBootstrap"))
              && indy.bootstrapMethod().methodName().equals(bootName)) {
            java.lang.constant.MethodTypeDesc type =
                java.lang.constant.MethodTypeDesc.ofDescriptor(
                    indy.type().stringValue());
            if (type.parameterCount() != arity
                || !type.returnType().equals(java.lang.constant.ConstantDescs.CD_long)) {
              continue;
            }
            boolean longsOnly = true;
            for (ClassDesc p : type.parameterList()) {
              longsOnly &= p.equals(java.lang.constant.ConstantDescs.CD_long);
            }
            if (longsOnly) {
              return true;
            }
          }
        }
      }
    } catch (Throwable t) {
      return false;
    }
    return false;
  }

  /**
   * Small captures build through the flat {@code Pap.of*} overloads with no
   * {@code unsafeSharingEnv} and no {@code seal}; a three-word capture keeps
   * the legacy path.
   */
  private static void flatPapEmission() {
    try {
      Ident add = gid("w11fadd");
      Ident k4 = gid("w11fk4");
      Ident vw = gid("w11fvw");
      Ident go = gid("w11fgo");
      Ident a = lid("w11fa");
      Ident b = lid("w11fb");
      Ident c = lid("w11fc");
      Ident d = lid("w11fd");
      Ident s1 = lid("w11fs1");
      Ident s2 = lid("w11fs2");
      Ident s = lid("w11fs");
      Ident x = lid("w11fx");
      Bind addBind = fun(add,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT),
          new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
              List.of(Rep.INT), null));
      Ident e = lid("w11fe");
      Ident ff = lid("w11ff");
      Bind k4Bind = fun(k4,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT)),
              localBinder(c, List.of(Rep.LIFTED)), localBinder(d, List.of(Rep.LIFTED)),
              localBinder(e, List.of(Rep.LIFTED)), localBinder(ff, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED), new App(c, List.of()));
      // Saturated call of a two-void-formal function undersaturated on the
      // second void: zero payload lanes, so the flat of0 path applies.
      Ident tok = extToken("GHC", "w11voidTok");
      Bind vwBind = new Bind(topBinder(vw, List.of(Rep.INT)),
          new Closure("reentrant", "none", List.of(),
              List.of(new Binder(lid("w11fv1"), List.of(), false),
                  new Binder(lid("w11fv2"), List.of(), false)),
              new LitE(intLit("7")), List.of(Rep.INT), false));
      Bind pap1Bind = new Bind(topBinder(gid("w11pap1"), List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new App(add, List.of(new LitArg(intLit("7")))), List.of(Rep.LIFTED), false));
      // A lifted box CAF thunk to capture by reference in pap2.
      Ident mkI = gid("w11mkI");
      Bind mkIBind = new Bind(topBinder(mkI, List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new ConE(intConIdent(), List.of(new LitArg(intLit("5"))), List.of()),
              List.of(Rep.LIFTED), false));
      Bind pap2Bind = new Bind(topBinder(gid("w11pap2"), List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new App(k4, List.of(new LitArg(intLit("1")), new LitArg(intLit("2")),
                  new VarArg(mkI), new VarArg(mkI))),
              List.of(Rep.LIFTED), false));
      Bind pap0Bind = new Bind(topBinder(gid("w11pap0"), List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new App(vw, List.of(new VarArg(tok))), List.of(Rep.LIFTED), false));
      Map<String, External> externals =
          Map.of(tok.key(), new External(tok, 0, "", "", List.of(), false));
      Doc flatDoc = new Doc("u", "M", List.of(),
          List.of(new BindGroup(false, List.of(addBind, k4Bind, vwBind, mkIBind, pap1Bind,
              pap2Bind, pap0Bind))),
          Map.of(intConIdent().key(),
              new Constructor(intConIdent(), null, 1, 1, List.of(Rep.INT), null)),
          Map.of(), externals,
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      Compiled fc = compileDoc(flatDoc);
      check("w11: (1,0) capture uses Pap.ofW1", hasInvoke(fc.bytes(), "ghcjvm/rts/Pap", "ofW1"),
          "no ofW1");
      check("w11: (2,2) capture uses Pap.ofW2R2",
          hasInvoke(fc.bytes(), "ghcjvm/rts/Pap", "ofW2R2"), "no ofW2R2");
      check("w11: (0,0) capture uses Pap.of0", hasInvoke(fc.bytes(), "ghcjvm/rts/Pap", "of0"),
          "no of0");
      check("w11: flat captures avoid unsafeSharingEnv",
          !hasInvoke(fc.bytes(), "ghcjvm/rts/Pap", "unsafeSharingEnv"), "legacy present");
      check("w11: flat captures avoid seal",
          !hasInvoke(fc.bytes(), "ghcjvm/rts/Pap", "seal"), "seal present");
      // Three-word capture keeps the legacy path.
      Ident add4 = gid("w11fadd4");
      Ident i1 = lid("w11fi1");
      Ident i2 = lid("w11fi2");
      Ident i3 = lid("w11fi3");
      Ident i4 = lid("w11fi4");
      Bind add4Bind = fun(add4,
          List.of(localBinder(i1, List.of(Rep.INT)), localBinder(i2, List.of(Rep.INT)),
              localBinder(i3, List.of(Rep.INT)), localBinder(i4, List.of(Rep.INT))),
          List.of(Rep.INT),
          new OpE(primop("+#"),
              List.of(new VarArg(i1), new VarArg(i2)),
              List.of(Rep.INT), null));
      Bind pap3Bind = new Bind(topBinder(gid("w11pap3"), List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new App(add4, List.of(new LitArg(intLit("1")), new LitArg(intLit("2")),
                  new LitArg(intLit("3")))),
              List.of(Rep.LIFTED), false));
      Compiled lc = compileDoc(doc(false, List.of(add4Bind, pap3Bind), Map.of()));
      check("w11: (3,0) capture keeps unsafeSharingEnv",
          hasInvoke(lc.bytes(), "ghcjvm/rts/Pap", "unsafeSharingEnv"), "missing");
      check("w11: (3,0) capture keeps seal",
          hasInvoke(lc.bytes(), "ghcjvm/rts/Pap", "seal"), "missing");
    } catch (Throwable t) {
      check("w11: flat Pap modules compile", false, String.valueOf(t));
    }
  }

  /**
   * A flat {@code ofW1} Pap applies end to end: {@code use = add 7} then
   * {@code go x = use x} answers {@code 7 + x}.
   */
  private static void flatPapExecution() {
    try {
      Ident add = gid("w11xadd");
      Ident use = gid("w11xuse");
      Ident go = gid("w11xgo");
      Ident a = lid("w11xa");
      Ident b = lid("w11xb");
      Ident x = lid("w11xx");
      Bind addBind = fun(add,
          List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT))),
          List.of(Rep.INT),
          new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
              List.of(Rep.INT), null));
      Bind useBind = new Bind(topBinder(use, List.of(Rep.LIFTED)),
          new Closure("updatable", "none", List.of(), List.of(),
              new App(add, List.of(new LitArg(intLit("7")))), List.of(Rep.LIFTED), false));
      Bind goBind = fun(go, List.of(localBinder(x, List.of(Rep.INT))), List.of(Rep.INT),
          new CaseE(new App(use, List.of(new VarArg(x))),
              localBinder(lid("w11xs"), List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new App(lid("w11xs"), List.of())))));
      Compiled c = compileDoc(doc(true, List.of(addBind, useBind, goBind), Map.of()));
      check("w11: execution module uses Pap.ofW1",
          hasInvoke(c.bytes(), "ghcjvm/rts/Pap", "ofW1"), "no ofW1");
      Fiber f = runEntry(c, "w11xgo", 1, List.of("int"), List.of("int"),
          new long[] {5L}, new Object[0]);
      check("w11: flat Pap applies exactly", f.w[0] == 12L, "w0=" + f.w[0]);
      check("w11: flat Pap leaves no depth", f.directDepth == 0, "depth=" + f.directDepth);
    } catch (Throwable t) {
      check("w11: flat Pap applies end to end", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------- unboxed FFI

  /**
   * W20-2: zero- to six-word calls (plus a void three-word call) link
   * through {@code invokedynamic FfiDowncallBootstrap.bootstrapPlan0..6}
   * with the exact zero-box {@code (long x arity) -> long} call type and an
   * inline {@code checkPostCall}; nothing takes the boxed plan, the
   * per-call plan overloads, or the legacy lookup. A real zero-arity call
   * ({@code getpid}) runs end to end through its site.
   */
  private static void unboxedFfiArity() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Ident tok = extToken("GHC", "w11voidTok");
      List<Bind> binds = new ArrayList<>();
      for (int n = 0; n <= 6; n++) {
        Ident fn = gid("w11f" + n);
        List<Binder> formals = new ArrayList<>();
        List<Arg> fargs = new ArrayList<>();
        if (n == 0) {
          // A zero-word call still takes a void formal (so the top-level
          // closure is a function, not a bare CAF); the op itself takes
          // only the global token, since non-token void actuals refuse.
          Ident s = lid("w11fs" + n);
          formals.add(new Binder(s, List.of(), false));
        }
        for (int i = 0; i < n; i++) {
          Ident a = lid("w11fa" + n + "_" + i);
          formals.add(localBinder(a, List.of(Rep.INT)));
          fargs.add(new VarArg(a));
        }
        fargs.add(new VarArg(tok));
        Op op = new Op("foreign", "w11label" + n, null, "ccall", "unsafe", "static",
            Boolean.TRUE);
        binds.add(fun(fn, formals, List.of(Rep.INT),
            new OpE(op, fargs, List.of(Rep.INT), null)));
      }
      {
        // Void three-word call: no result, still unboxed.
        Ident fn = gid("w11v3");
        List<Binder> formals = new ArrayList<>();
        List<Arg> fargs = new ArrayList<>();
        for (int i = 0; i < 3; i++) {
          Ident a = lid("w11va" + i);
          formals.add(localBinder(a, List.of(Rep.INT)));
          fargs.add(new VarArg(a));
        }
        fargs.add(new VarArg(tok));
        Op op = new Op("foreign", "w11vlabel", null, "ccall", "unsafe", "static",
            Boolean.TRUE);
        binds.add(fun(fn, formals, List.of(), new OpE(op, fargs, List.of(), null)));
      }
      Map<String, External> externals =
          Map.of(tok.key(), new External(tok, 0, "", "", List.of(), false));
      Doc ffiDoc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, binds)),
          Map.of(), Map.of(), externals,
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      Compiled c = compileDoc(ffiDoc);
      for (int k = 0; k <= 6; k++) {
        check("w11: arity shape links bootstrapPlan" + k,
            hasIndyArity(c.bytes(), "bootstrapPlan" + k, k), "missing bootstrapPlan" + k);
      }
      check("w11: void call keeps the inline post-call poll",
          hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "checkPostCall"), "missing checkPostCall");
      check("w11: no boxed plan call remains",
          !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan"), "boxed present");
      check("w11: no per-call plan overload remains",
          !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan0L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan1L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan2L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan3L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan4L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan5L")
              && !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeignPlan6L"),
          "plan-call present");
      check("w11: no legacy lookup remains",
          !hasInvoke(c.bytes(), "ghcjvm/rts/MallocOps", "invokeForeign"), "legacy present");
      // A real zero-word call executes through its indy site.
      Ident pid = gid("w11pid");
      Ident ps = lid("w11pids");
      Op pidOp = new Op("foreign", "getpid", null, "ccall", "unsafe", "static", Boolean.TRUE);
      Bind pidBind = fun(pid, List.of(new Binder(ps, List.of(), false)), List.of(Rep.INT),
          new OpE(pidOp, List.of(new VarArg(tok)), List.of(Rep.INT), null));
      Doc pidDoc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(pidBind))),
          Map.of(), Map.of(), externals,
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      Compiled pc = compileDoc(pidDoc);
      check("w11: getpid shape links bootstrapPlan0",
          hasIndyArity(pc.bytes(), "bootstrapPlan0", 0), "missing");
      Scheduler sched = new Scheduler(1);
      Info info = linkEntry(pc, "w11pid", 1, List.of(), List.of("int"));
      Fiber f = sched.newFiber(0);
      if (!f.reserve(0, 1)) {
        check("w11: getpid reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.next = info;
      int status = Dispatcher.run(f);
      check("w11: getpid runs through its indy site", status == Abi.DONE && f.w[0] > 0,
          "status=" + status + " pid=" + f.w[0]);
    } catch (Throwable t) {
      check("w11: unboxed FFI module compiles", false, String.valueOf(t));
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  // --------------------------------------------------- Base arith intrinsics

  private static Ident baseIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "GHC.Internal.Base");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "binding", "ghc-internal", "GHC.Internal.Base", "v", name,
        null, -1);
  }

  private static Ident intConIdent() {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "GHC.Internal.Types");
    m.put("name", "I#");
    m.put("ns", "d");
    m.put("unit", "ghc-internal");
    return new Ident(Json.render(m), "constructor", "ghc-internal", "GHC.Internal.Types", "d",
        "I#", null, -1);
  }

  private static final Ident IHASH = intConIdent();
  private static final Constructor I_CTOR =
      new Constructor(IHASH, null, 1, 1, List.of(Rep.INT), null);

  /** A published thunk resolving to {@code value} (evaluated indirection). */
  private static final class ConstBody extends Code {
    final Info self;

    ConstBody(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("w11-thunk entered");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk publishedThunk(Object value) {
    Thunk t = new Thunk(new ConstBody("w11-thunk").self);
    t.publish(value);
    return t;
  }

  private static CaseE intCase(Expr scrut, Ident binder, Expr rhs) {
    return new CaseE(scrut, localBinder(binder, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static CaseE intLitCase(Expr scrut, Ident binder, List<Alt> alts) {
    return new CaseE(scrut, localBinder(binder, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT), alts);
  }

  private static Alt litAlt(String value, Expr rhs) {
    return new Alt("lit", null, intLit(value), List.of(), rhs);
  }

  /** {@code I# x} construction of the already-computed word local. */
  private static Expr boxI(Ident x) {
    return new ConE(IHASH, List.of(new VarArg(x)), List.of());
  }

  /**
   * Reference body for {@code quotInt}/{@code remInt}, mirroring the pinned
   * boot-archive shape: force both {@code I#} boxes, apply the primop, box.
   */
  private static Bind baseQuotRemBind(String name, String primop) {
    Ident ds = lid("w11ds_" + name);
    Ident ds1 = lid("w11ds1_" + name);
    Ident wild = lid("w11wild_" + name);
    Ident wild1 = lid("w11wild1_" + name);
    Ident x = lid("w11x_" + name);
    Ident y = lid("w11y_" + name);
    Ident ds2 = lid("w11ds2_" + name);
    Expr inner = intCase(
        new OpE(primop(primop), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        ds2, boxI(ds2));
    Expr forceY = new CaseE(new App(ds1, List.of()),
        localBinder(wild1, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(y, List.of(Rep.INT))), inner)));
    Expr forceX = new CaseE(new App(ds, List.of()),
        localBinder(wild, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(x, List.of(Rep.INT))), forceY)));
    return new Bind(topBinder(baseIdent(name), List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(ds, List.of(Rep.LIFTED)),
                localBinder(ds1, List.of(Rep.LIFTED))),
            forceX, List.of(Rep.LIFTED), false));
  }

  /**
   * Reference floor-division body: {@code q = quotInt# x y}, {@code r =
   * remInt# x y}, adjust down by one when the nonzero remainder disagrees in
   * sign with the divisor.
   */
  private static Bind baseDivBind() {
    String name = "divInt";
    Ident ds = lid("w11ds_div");
    Ident ds1 = lid("w11ds1_div");
    Ident wild = lid("w11wild_div");
    Ident wild1 = lid("w11wild1_div");
    Ident x = lid("w11x_div");
    Ident y = lid("w11y_div");
    Ident q = lid("w11q_div");
    Ident r = lid("w11r_div");
    Ident rn = lid("w11rn_div");
    Ident yn = lid("w11yn_div");
    Ident opp = lid("w11opp_div");
    Ident qm = lid("w11qm_div");
    Expr adjust = intLitCase(
        new OpE(primop("/=#"), List.of(new VarArg(rn), new VarArg(yn)),
            List.of(Rep.INT), null),
        opp,
        List.of(litAlt("1", intCase(
            new OpE(primop("-#"), List.of(new VarArg(q), new LitArg(intLit("1"))),
                List.of(Rep.INT), null),
            qm, boxI(qm))),
            new Alt("default", null, null, List.of(), boxI(q))));
    Expr signY = intCase(
        new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        yn, adjust);
    Expr signR = intCase(
        new OpE(primop("<#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        rn, signY);
    // Exact division needs no adjustment (the zero remainder has no sign).
    Expr zeroR = intLitCase(
        new OpE(primop("==#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        lid("w11zr_div"),
        List.of(litAlt("1", boxI(q)),
            new Alt("default", null, null, List.of(), signR)));
    Expr remCase = intCase(
        new OpE(primop("remInt#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        r, zeroR);
    Expr quotCase = intCase(
        new OpE(primop("quotInt#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        q, remCase);
    Expr forceY = new CaseE(new App(ds1, List.of()),
        localBinder(wild1, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(y, List.of(Rep.INT))),
            quotCase)));
    Expr forceX = new CaseE(new App(ds, List.of()),
        localBinder(wild, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(x, List.of(Rep.INT))), forceY)));
    return new Bind(topBinder(baseIdent(name), List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(ds, List.of(Rep.LIFTED)),
                localBinder(ds1, List.of(Rep.LIFTED))),
            forceX, List.of(Rep.LIFTED), false));
  }

  /**
   * Reference floor-modulus body: same quotient/remainder prefix as {@code
   * divInt}, adding the divisor when the nonzero remainder disagrees in sign.
   */
  private static Bind baseModBind() {
    String name = "modInt";
    Ident ds = lid("w11ds_mod");
    Ident ds1 = lid("w11ds1_mod");
    Ident wild = lid("w11wild_mod");
    Ident wild1 = lid("w11wild1_mod");
    Ident x = lid("w11x_mod");
    Ident y = lid("w11y_mod");
    Ident q = lid("w11q_mod");
    Ident r = lid("w11r_mod");
    Ident rn = lid("w11rn_mod");
    Ident yn = lid("w11yn_mod");
    Ident opp = lid("w11opp_mod");
    Ident s = lid("w11s_mod");
    Expr adjust = intLitCase(
        new OpE(primop("/=#"), List.of(new VarArg(rn), new VarArg(yn)),
            List.of(Rep.INT), null),
        opp,
        List.of(litAlt("1", intCase(
            new OpE(primop("+#"), List.of(new VarArg(r), new VarArg(y)),
                List.of(Rep.INT), null),
            s, boxI(s))),
            new Alt("default", null, null, List.of(), boxI(r))));
    Expr signY = intCase(
        new OpE(primop("<#"), List.of(new VarArg(y), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        yn, adjust);
    Expr signR = intCase(
        new OpE(primop("<#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        rn, signY);
    // Exact division keeps the zero remainder as is.
    Expr zeroR = intLitCase(
        new OpE(primop("==#"), List.of(new VarArg(r), new LitArg(intLit("0"))),
            List.of(Rep.INT), null),
        lid("w11zr_mod"),
        List.of(litAlt("1", boxI(r)),
            new Alt("default", null, null, List.of(), signR)));
    Expr remCase = intCase(
        new OpE(primop("remInt#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        r, zeroR);
    Expr quotCase = intCase(
        new OpE(primop("quotInt#"), List.of(new VarArg(x), new VarArg(y)),
            List.of(Rep.INT), null),
        q, remCase);
    Expr forceY = new CaseE(new App(ds1, List.of()),
        localBinder(wild1, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(y, List.of(Rep.INT))),
            quotCase)));
    Expr forceX = new CaseE(new App(ds, List.of()),
        localBinder(wild, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", IHASH, null, List.of(localBinder(x, List.of(Rep.INT))), forceY)));
    return new Bind(topBinder(baseIdent(name), List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(ds, List.of(Rep.LIFTED)),
                localBinder(ds1, List.of(Rep.LIFTED))),
            forceX, List.of(Rep.LIFTED), false));
  }

  private record TwoModule(Compiled imp, Compiled base) {}

  /** Compile the importer M plus the Base stub and link both. */
  private static TwoModule compileTwo(Doc docM, Doc docBase) throws Exception {
    Map<String, Doc> program = Map.of("M", docM, "GHC.Internal.Base", docBase);
    Admission admission = new Admission(program);
    Map<String, Verdict> verdicts = new LinkedHashMap<>();
    for (Doc d : List.of(docM, docBase)) {
      for (Item item : d.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(d, b);
            if (v.refusal() != null) {
              throw new IllegalStateException(
                  "refused " + b.binder().id() + ": " + v.refusal());
            }
            verdicts.put(v.id().key(), v);
          }
        }
      }
    }
    Codegen cgM = new Codegen(admission, docM, verdicts);
    Codegen cgB = new Codegen(admission, docBase, verdicts);
    byte[] bytesM = cgM.compile();
    byte[] bytesB = cgB.compile();
    List<Verdict> orderM = new ArrayList<>();
    List<Verdict> orderB = new ArrayList<>();
    for (Verdict v : verdicts.values()) {
      if (v.id().module().equals("M")) {
        orderM.add(v);
      } else {
        orderB.add(v);
      }
    }
    return new TwoModule(new Compiled(cgM, bytesM, orderM), new Compiled(cgB, bytesB, orderB));
  }

  private static Info linkTwo(TwoModule t, String entry, int arity, List<String> argReps,
      List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(t.imp().cg().className + ".class", t.imp().bytes());
    files.put(t.imp().cg().className + ".link.json",
        t.imp().cg().manifest(t.imp().order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    files.put(t.base().cg().className + ".class", t.base().bytes());
    files.put(t.base().cg().className + ".link.json",
        t.base().cg().manifest(t.base().order())
            .getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link("M", entry, arity, argReps, resultReps);
  }

  private static Object iBox(Info infoI, long v) {
    return Con.make(infoI, new long[] {v}, new Object[0]);
  }

  private static Fiber runLifted(Info entry, Object[] refs) throws Exception {
    Fiber f = freshFiber();
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = entry;
    runToDone(f);
    return f;
  }

  /** Run capturing the outcome string (status or thrown failure) for comparison. */
  private static String runOutcome(Info entry, Object[] refs) {
    try {
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        return "RESERVE-FAIL " + f.faultMessage();
      }
      f.pushInfo(Stop.frame(0, 1));
      for (int i = 0; i < refs.length; i++) {
        f.r[i] = refs[i];
      }
      f.next = entry;
      runToDone(f);
      Object r = f.r[0];
      long w = r instanceof Con.W1 w1 ? w1.w0 : 0x4242424242424242L;
      return "DONE w0=" + w + " depth=" + f.directDepth;
    } catch (Throwable t) {
      return "THROW " + t.getClass().getName() + ": " + t.getMessage();
    }
  }

  /**
   * Cross-module {@code quotInt}/{@code remInt}/{@code divInt}/{@code modInt}:
   * evaluated {@code I#} arguments compute inline, thunks fall back to the
   * imported call, and zero/min-value divisors behave exactly like the
   * primop reference body.
   */
  private static void baseArithFastAndFallback() {
    try {
      Doc docBase = new Doc("ghc-internal", "GHC.Internal.Base", List.of(),
          List.of(new BindGroup(false, List.of(
              baseQuotRemBind("quotInt", "quotInt#"),
              baseQuotRemBind("remInt", "remInt#"),
              baseDivBind(),
              baseModBind()))),
          Map.of(IHASH.key(), I_CTOR), Map.of(), Map.of(),
          new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
      Ident p = lid("w11bp");
      Ident q = lid("w11bq");
      Ident s = lid("w11bs");
      List<Bind> callers = new ArrayList<>();
      for (String op : List.of("quotInt", "remInt", "divInt", "modInt")) {
        Ident go = gid("w11go" + op);
        callers.add(fun(go,
            List.of(localBinder(p, List.of(Rep.LIFTED)), localBinder(q, List.of(Rep.LIFTED))),
            List.of(Rep.LIFTED),
            new App(baseIdent(op), List.of(new VarArg(p), new VarArg(q)))));
      }
      // One non-tail caller: the result flows through a return frame.
      Ident gon = gid("w11goNQuot");
      callers.add(fun(gon,
          List.of(localBinder(p, List.of(Rep.LIFTED)), localBinder(q, List.of(Rep.LIFTED))),
          List.of(Rep.LIFTED),
          new CaseE(new App(baseIdent("quotInt"), List.of(new VarArg(p), new VarArg(q))),
              localBinder(s, List.of(Rep.LIFTED)),
              new AltType("alg", 0, null, null),
              List.of(new Alt("default", null, null, List.of(), new App(s, List.of()))))));
      Doc docM = new Doc("u", "M", List.of(), List.of(new BindGroup(false, callers)),
          Map.of(IHASH.key(), I_CTOR), Map.of(), Map.of(),
          new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
      TwoModule t = compileTwo(docM, docBase);
      check("w11: importer guards on Con.W1", countInstanceOfW1(t.imp().bytes()) >= 1,
          "no W1 guard");
      check("w11: importer allocates the result box",
          hasNew(t.imp().bytes(), "ghcjvm/rts/Con$W1"), "no W1 allocation");
      Info infoI = Info.constructor("ghc-internal.GHC.Internal.Types.I#", 1,
          new byte[] {Abi.REP_INT});
      Info goQ = linkTwo(t, "w11goquotInt", 2, List.of("lifted", "lifted"), List.of("lifted"));
      Info goR = linkTwo(t, "w11goremInt", 2, List.of("lifted", "lifted"), List.of("lifted"));
      Info goD = linkTwo(t, "w11godivInt", 2, List.of("lifted", "lifted"), List.of("lifted"));
      Info goM = linkTwo(t, "w11gomodInt", 2, List.of("lifted", "lifted"), List.of("lifted"));
      Info goNQ = linkTwo(t, "w11goNQuot", 2, List.of("lifted", "lifted"), List.of("lifted"));
      // Fast path: evaluated I# arguments.
      check("w11: quot fast", wOf(runLifted(goQ,
          new Object[] {iBox(infoI, 7L), iBox(infoI, 3L)})) == 2L, "quot 7 3");
      check("w11: rem fast", wOf(runLifted(goR,
          new Object[] {iBox(infoI, 7L), iBox(infoI, 3L)})) == 1L, "rem 7 3");
      check("w11: div fast is floor", wOf(runLifted(goD,
          new Object[] {iBox(infoI, -7L), iBox(infoI, 3L)})) == -3L, "div -7 3");
      check("w11: mod fast is floor", wOf(runLifted(goM,
          new Object[] {iBox(infoI, -7L), iBox(infoI, 3L)})) == 2L, "mod -7 3");
      check("w11: div fast mixed signs", wOf(runLifted(goD,
          new Object[] {iBox(infoI, 7L), iBox(infoI, -3L)})) == -3L, "div 7 -3");
      check("w11: mod fast mixed signs", wOf(runLifted(goM,
          new Object[] {iBox(infoI, 7L), iBox(infoI, -3L)})) == -2L, "mod 7 -3");
      check("w11: non-tail quot is exact", wOf(runLifted(goNQ,
          new Object[] {iBox(infoI, 7L), iBox(infoI, 3L)})) == 2L, "nontail quot");
      // Fallback: published-thunk arguments force through the imported call.
      check("w11: quot thunk fallback", wOf(runLifted(goQ,
          new Object[] {publishedThunk(iBox(infoI, 7L)), publishedThunk(iBox(infoI, 3L))}))
          == 2L, "thunk quot");
      check("w11: div thunk fallback is floor", wOf(runLifted(goD,
          new Object[] {publishedThunk(iBox(infoI, -7L)), publishedThunk(iBox(infoI, 3L))}))
          == -3L, "thunk div");
      // Fallback: MIN_VALUE / -1 overflows identically to the reference body.
      check("w11: quot MIN/-1 fallback", wOf(runLifted(goQ,
          new Object[] {iBox(infoI, Long.MIN_VALUE), iBox(infoI, -1L)})) == Long.MIN_VALUE,
          "quot MIN -1");
      check("w11: div MIN/-1 fallback", wOf(runLifted(goD,
          new Object[] {iBox(infoI, Long.MIN_VALUE), iBox(infoI, -1L)})) == Long.MIN_VALUE,
          "div MIN -1");
      // Fallback: zero divisor behaves exactly like the primop reference.
      String fastZero = runOutcome(goQ, new Object[] {iBox(infoI, 7L), iBox(infoI, 0L)});
      Doc refDoc = new Doc("u", "M", List.of(),
          List.of(new BindGroup(false, List.of(refQuotZeroBind()))),
          Map.of(IHASH.key(), I_CTOR), Map.of(), Map.of(),
          new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
      Compiled ref = compileDoc(refDoc);
      Info refEntry = linkEntry(ref, "w11qz", 2, List.of("int", "int"), List.of("lifted"));
      String refZero = runOutcomeWords(refEntry, new long[] {7L, 0L});
      check("w11: zero divisor matches the primop reference", fastZero.equals(refZero),
          "fast=" + fastZero + " ref=" + refZero);
    } catch (Throwable t) {
      check("w11: Base arith modules compile and run", false, String.valueOf(t));
    }
  }

  /**
   * W14-3: whether a method invokes a same-class {@code $pure} worker. Such
   * call sites are statusless (the worker returns a raw value, never an
   * {@code Abi} status), so no BLOCK guard can or must observe them.
   */
  private static boolean invokesPureWorker(List<CodeElement> code, String internalClass) {
    for (CodeElement el : code) {
      if (el instanceof InvokeInstruction inv
          && inv.opcode() == Opcode.INVOKEVIRTUAL
          && inv.owner().asInternalName().equals(internalClass)
          && inv.name().stringValue().contains("$pure")) {
        return true;
      }
    }
    return false;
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
        while (j < code.size() && code.get(j) instanceof java.lang.classfile.Label) {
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

  // ------------------------------------------------------------- arith helpers

  private static long wOf(Fiber f) {
    return ((Con.W1) f.r[0]).w0;
  }

  private static long countInstanceOfW1(byte[] bytes) {
    ClassDesc w1 = ClassDesc.of("ghcjvm.rts.Con$W1");
    long n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof TypeCheckInstruction tci
            && tci.opcode() == Opcode.INSTANCEOF
            && tci.type().asSymbol().equals(w1)) {
          n++;
        }
      }
    }
    return n;
  }

  private static boolean hasNew(byte[] bytes, String internalClass) {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof java.lang.classfile.instruction.NewObjectInstruction ni
            && ni.className().asInternalName().equals(internalClass)) {
          return true;
        }
      }
    }
    return false;
  }

  /** Primop-only reference: {@code qz x y = I# (quotInt# x y)}. */
  private static Bind refQuotZeroBind() {
    Ident qz = gid("w11qz");
    Ident x = lid("w11qzx");
    Ident y = lid("w11qzy");
    Ident r = lid("w11qzr");
    return fun(qz,
        List.of(localBinder(x, List.of(Rep.INT)), localBinder(y, List.of(Rep.INT))),
        List.of(Rep.LIFTED),
        intCase(
            new OpE(primop("quotInt#"), List.of(new VarArg(x), new VarArg(y)),
                List.of(Rep.INT), null),
            r, boxI(r)));
  }

  /** Word-argument run capturing the outcome string for comparison. */
  private static String runOutcomeWords(Info entry, long[] words) {
    try {
      Fiber f = freshFiber();
      if (!f.reserve(4, 8)) {
        return "RESERVE-FAIL " + f.faultMessage();
      }
      f.pushInfo(Stop.frame(0, 1));
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
      f.next = entry;
      runToDone(f);
      Object r = f.r[0];
      long w = r instanceof Con.W1 w1 ? w1.w0 : 0x4242424242424242L;
      return "DONE w0=" + w + " depth=" + f.directDepth;
    } catch (Throwable t) {
      return "THROW " + t.getClass().getName() + ": " + t.getMessage();
    }
  }
}
