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
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 3 codegen performance checks (task {@code WT-W3-CODEGEN}):
 * the evaluated-scrutinee fast path (W3-1), intra-method self-recursive
 * join points (W3-2), and the {@code quotRemWord2#} {@code high == 0}
 * fast path (W3-3), plus the negative and regression guards those
 * shapes must keep passing.
 *
 * <p>Positive ({@code +}) tests prove the new shape exists (bytecode
 * inspection) and runs exactly (fiber execution, fuel preemption).
 * Negative ({@code -}) tests feed lazy spines, PAPs, thunks evaluating
 * to PAPs, and deep nestings through the same emitters and prove exact
 * results with linear bytecode size.
 */
public final class Wave3CodegenPerfCheck {
  private Wave3CodegenPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    conFastPath();
    joinBackedge();
    quotRemFastPath();
    thunkSpine();
    papDefault();
    deepNest();
    branchingNest();
    closureBearingCaseNoBlockDuplication();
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
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conIdent(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", "u", "M", "d", name, null, -1);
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
    // Block methods are exactly b<N>: the scalar entry adapters (Wave 11)
    // and the 2-lane entry adapters (Wave 13) share the b<N> prefix but
    // are entry adapters, not outlined blocks.
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.matches("b[0-9]+")) {
        out.add(m);
      }
    }
    return out;
  }

  /**
   * Body-carrying methods for loop-feature scans: exact b<N> blocks plus
   * their scalar-entry twins. A direct-capable entry runs its whole body
   * (backedge, fuel poll, Con dispatch) in the twin while b<N> stays a thin
   * wrapper, so feature scans must see both spellings. Counts still use
   * blockMethods: adapters are not outlined blocks.
   */
  private static List<MethodModel> blockBodies(ClassModel cm) {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.matches("b[0-9]+") || name.matches("b[0-9]+[$]direct")) {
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
   * True when the method carries an intra-method loop backedge: a
   * {@code GOTO}/{@code GOTO_W} whose target precedes the branch. Loop
   * methods are also admitted to a {@code $direct} twin whose prologue
   * carries only forward gotos (Wave 33A), so any-goto scans double-count
   * the twin; backedge detection keeps the one-loop pins exact.
   */
  private static boolean hasBackedge(MethodModel m) {
    List<CodeElement> els = codeOf(m);
    Map<java.lang.classfile.Label, Integer> pos = new java.util.IdentityHashMap<>();
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof java.lang.classfile.Label l) {
        pos.put(l, i);
      }
    }
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof java.lang.classfile.instruction.BranchInstruction b
          && (b.opcode() == Opcode.GOTO || b.opcode() == Opcode.GOTO_W)) {
        Integer t = pos.get(b.target());
        if (t != null && t < i) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean hasFuelPoll(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
          && fi.field().name().stringValue().equals("fuel")) {
        return true;
      }
    }
    return false;
  }

  private static boolean hasInstanceofCon(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof TypeCheckInstruction t && t.opcode() == Opcode.INSTANCEOF
          && t.type().asInternalName().equals("ghcjvm/rts/Con")) {
        return true;
      }
    }
    return false;
  }

  private static long codeSize(MethodModel m) {
    if (m.code().isEmpty()) {
      return 0;
    }
    CodeModel code = m.code().get();
    return code.elementList().stream()
        .filter(e -> e instanceof java.lang.classfile.Instruction)
        .count();
  }

  /**
   * Link the compiled module through the production {@link Linker} and return
   * the entry {@link Info}.
   */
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

  private static Fiber freshFiber() {
    Scheduler sched = new Scheduler(1);
    return sched.newFiber(0);
  }

  // ---------------------------------------------------------------- W3-1 +

  private static final Ident NIL_ID = conIdent("Nil");
  private static final Ident CONS_ID = conIdent("Cons");
  private static final Constructor NIL_CTOR =
      new Constructor(NIL_ID, null, 0, 0, List.of(), null);
  private static final Constructor CONS_CTOR =
      new Constructor(CONS_ID, null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null);

  /**
   * Tail-recursive accumulator sum over a boxed list:
   * {@code sumGo xs acc = case xs of Nil -> acc; Cons x xr -> sumGo xr (acc + x)}.
   * The recursive call is in tail position inside the {@code Cons}
   * alternative, so after the W3-1 inline split the whole loop (case plus
   * backedge) lives in the entry block method.
   */
  private static Doc sumGoDoc() {
    Ident sumGo = gid("sumGo");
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
    Bind b = fun(sumGo,
        List.of(localBinder(xs, List.of(Rep.LIFTED)),
            localBinder(acc, List.of(Rep.INT))),
        List.of(Rep.INT), outer);
    return doc(true, List.of(b),
        Map.of(NIL_ID.key(), NIL_CTOR, CONS_ID.key(), CONS_CTOR));
  }

  private static Con consCell(Info consInfo, long head, Object tail) {
    return Con.make(consInfo, new long[] {head}, new Object[] {tail});
  }

  /** Build the evaluated list {@code [0, 1, ..., n-1]} newest-first. */
  private static Con intList(Info nilInfo, Info consInfo, int n) {
    Object tail = Con.make(nilInfo, new long[0], new Object[0]);
    for (int i = n - 1; i >= 0; i--) {
      tail = consCell(consInfo, i, tail);
    }
    return (Con) tail;
  }

  private static void conFastPath() {
    try {
      Compiled c = compileDoc(sumGoDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // The entry loop plus the (cold) enter-then-return block: no outlining.
      check("w31: sum loop is two blocks", blocks.size() == 2,
          "blocks=" + blocks.size());
      MethodModel loop = null;
      for (MethodModel b : blockBodies(cm)) {
        if (hasBackedge(b) && hasFuelPoll(b)) {
          loop = b;
        }
      }
      check("w31: one block carries the goto backedge and fuel poll", loop != null,
          "no loop block");
      check("w31: the loop block dispatches the Con inline",
          loop != null && hasInstanceofCon(loop), "no instanceof Con in loop");
      check("w31: loop block stays JIT-compilable", loop != null && codeSize(loop) <= 8000,
          loop == null ? "no loop" : "size=" + codeSize(loop));
      // Runtime: an evaluated 500-element spine sums exactly. The fast
      // path keeps every iteration in the loop block: no ENTER round trip.
      Info entry = linkEntry(c, "sumGo", 2, List.of("lifted", "int"), List.of("int"));
      Info nilInfo = Info.constructor("M:Nil", 0, new byte[0]);
      Info consInfo = Info.constructor("M:Cons", 1, new byte[0]);
      Fiber f = freshFiber();
      if (!f.reserve(1, 1)) {
        check("w31: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = intList(nilInfo, consInfo, 500);
      f.w[0] = 0L;
      f.next = entry;
      int yields = runToDone(f);
      check("w31: no yield on the fast path", yields == 0, "yields=" + yields);
      check("w31: evaluated spine sums exactly", f.w[0] == 124750L, "w0=" + f.w[0]);
      // Fuel preemption: with only 5 units the 500-step loop must yield and
      // resume through the scheduler with the exact result intact.
      Fiber g = freshFiber();
      if (!g.reserve(1, 1)) {
        check("w31: reserve (fuel)", false, g.faultMessage());
        return;
      }
      g.pushInfo(Stop.frame(1, 0));
      g.r[0] = intList(nilInfo, consInfo, 500);
      g.w[0] = 0L;
      g.next = entry;
      g.fuel = 5L;
      int fuelYields = runToDone(g);
      check("w31: fuel preemption yields and resumes", fuelYields >= 1,
          "yields=" + fuelYields);
      check("w31: fuel-preempted run sums exactly", g.w[0] == 124750L, "w0=" + g.w[0]);
    } catch (Throwable t) {
      check("w31: cons fast path compiles and runs", false, t.toString());
    }
  }

  // ---------------------------------------------------------------- W3-2 +

  private static final Ident BOX_ID = conIdent("Box");
  private static final Constructor BOX_CTOR =
      new Constructor(BOX_ID, null, 1, 1, List.of(Rep.INT), null);

  /**
   * A self-recursive join point threaded through a {@code prim} case and an
   * {@code alg} case: {@code j m a b k = case m of 0 -> a+b; _ -> case box
   * of Box x -> j (m-1) (b+x) a k}. The argument rotation {@code (d,t,a)}
   * exercises the threatened-destination temporary, {@code k} the identity
   * skip, and the {@code box} case the W3-1 inline split inside the join
   * body. The top-level wrapper is not recursive, so any intra-method
   * {@code goto} must be the join backedge.
   */
  private static Doc joinLoopDoc() {
    Ident runJoin = gid("runJoin");
    Ident n = lid("n");
    Ident accA = lid("accA");
    Ident accB = lid("accB");
    Ident keep = lid("keep");
    Ident box = lid("box");
    Ident j = lid("j");
    Ident m = lid("m");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident k = lid("k");
    Ident s = lid("s");
    Ident bb = lid("bb");
    Ident d = lid("d");
    Ident r = lid("r");
    Ident x = lid("x");
    CaseE base = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
            List.of(Rep.INT), null),
        localBinder(r, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    Ident t = lid("t");
    // Rotation (d, t, a): t = b + x is fresh, a still reads the old slot,
    // so the destination of b is read by a later source and must go
    // through a temporary; k is the identity skip.
    CaseE bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(b), new VarArg(x)),
            List.of(Rep.INT), null),
        localBinder(t, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(j, List.of(new VarArg(d), new VarArg(t), new VarArg(a),
                new VarArg(k))))));
    CaseE dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(m), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(d, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bump)));
    CaseE unbox = new CaseE(new App(box, List.of()),
        localBinder(bb, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", BOX_ID, null,
            List.of(localBinder(x, List.of(Rep.INT))), dec)));
    CaseE body = new CaseE(new App(m, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), base),
            new Alt("default", null, null, List.of(), unbox)));
    Bind join = new Bind(localBinder(j, List.of(Rep.INT)),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(m, List.of(Rep.INT)),
                localBinder(a, List.of(Rep.INT)),
                localBinder(b, List.of(Rep.INT)),
                localBinder(k, List.of(Rep.INT))),
            body, List.of(Rep.INT), false));
    LetE driver = new LetE(true, true, List.of(join),
        new App(j, List.of(new VarArg(n), new VarArg(accA), new VarArg(accB),
            new VarArg(keep))));
    Bind top = fun(runJoin,
        List.of(localBinder(n, List.of(Rep.INT)),
            localBinder(accA, List.of(Rep.INT)),
            localBinder(accB, List.of(Rep.INT)),
            localBinder(keep, List.of(Rep.INT)),
            localBinder(box, List.of(Rep.LIFTED))),
        List.of(Rep.INT), driver);
    return doc(false, List.of(top), Map.of(BOX_ID.key(), BOX_CTOR));
  }

  private static void joinBackedge() {
    try {
      Compiled c = compileDoc(joinLoopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // Entry wrapper, join loop, and the (cold) box enter-then-return.
      check("w32: join module is three blocks", blocks.size() == 3,
          "blocks=" + blocks.size());
      List<MethodModel> loopBlocks = new ArrayList<>();
      for (MethodModel b : blockBodies(cm)) {
        // Backedge only: the $direct twin prologue carries a forward goto
        // plus a fuel poll but no loop; counting it would double-count one
        // join as two loops (measured: b0$direct forward-only, b1 backedge).
        if (hasBackedge(b) && hasFuelPoll(b)) {
          loopBlocks.add(b);
        }
      }
      // The top-level wrapper only transfers to the join; exactly one
      // block (the join body) may carry an intra-method backedge.
      check("w32: exactly one block carries the join goto", loopBlocks.size() == 1,
          "loops=" + loopBlocks.size());
      check("w32: the join block dispatches the box Con inline",
          !loopBlocks.isEmpty() && hasInstanceofCon(loopBlocks.get(0)),
          "no instanceof Con in join block");
      // j(3,10,20,7) with box 3: (2,23,10,7) -> (1,13,23,7) ->
      // (0,26,13,7) -> 26+13 = 39. A sequential (non-parallel) shuffle
      // would read the overwritten slot and answer 58 instead.
      Info entry = linkEntry(c, "runJoin", 5,
          List.of("int", "int", "int", "int", "lifted"), List.of("int"));
      Info boxInfo = Info.constructor("M:Box", 1, new byte[0]);
      Fiber f = freshFiber();
      if (!f.reserve(2, 1)) {
        check("w32: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 3L;
      f.w[1] = 10L;
      f.w[2] = 20L;
      f.w[3] = 7L;
      f.r[0] = Con.make(boxInfo, new long[] {3L}, new Object[0]);
      f.next = entry;
      int yields = runToDone(f);
      check("w32: join rotation shuffles exactly", f.w[0] == 39L, "w0=" + f.w[0]);
      // Fuel preemption inside the join: exhaust, yield, resume from the
      // join block with registers intact.
      Fiber g = freshFiber();
      if (!g.reserve(2, 1)) {
        check("w32: reserve (fuel)", false, g.faultMessage());
        return;
      }
      g.pushInfo(Stop.frame(1, 0));
      g.w[0] = 40L;
      g.w[1] = 10L;
      g.w[2] = 20L;
      g.w[3] = 7L;
      g.r[0] = Con.make(boxInfo, new long[] {3L}, new Object[0]);
      g.next = entry;
      g.fuel = 3L;
      int fuelYields = runToDone(g);
      check("w32: join fuel preemption yields and resumes", fuelYields >= 1,
          "yields=" + fuelYields + " w0=" + g.w[0]);
      // j(40,...): exact rotation over 40 iterations with box 3.
      // Mirrors the correct parallel copy: newA = oldB + 3, newB = oldA.
      long a = 10L;
      long bNow = 20L;
      for (int i = 0; i < 40; i++) {
        long t = bNow + 3L;
        long na = t;
        long nb = a;
        a = na;
        bNow = nb;
      }
      check("w32: fuel-preempted join run is exact", g.w[0] == a + bNow,
          "w0=" + g.w[0] + " expected=" + (a + bNow) + " yields=" + yields);
    } catch (Throwable t) {
      check("w32: join backedge compiles and runs", false, t.toString());
    }
  }

  // ---------------------------------------------------------------- W3-3 +

  private interface QuotRem2 {
    long[] apply(long high, long low, long divisor) throws Throwable;
  }

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  /** Emit the production family emitter into a stub and return its handle. */
  private static MethodHandle emitQuotRem2() throws Throwable {
    Primops.Emitter emitter = new WordQuotRem2Family().emitters().get("quotRemWord2#");
    if (emitter == null) {
      throw new IllegalStateException("missing quotRemWord2# emitter");
    }
    int[] a = new int[] {0, 2, 4};
    int[] r = new int[] {6, 8};
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.Wave3QuotRem2"),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
                ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, a, r);
              cb.bipush(2);
              cb.newarray(java.lang.classfile.TypeKind.LONG);
              cb.dup();
              cb.iconst_0();
              cb.lload(r[0]);
              cb.lastore();
              cb.dup();
              cb.iconst_1();
              cb.lload(r[1]);
              cb.lastore();
              cb.areturn();
            }));
    ClassModel cm = ClassFile.of().parse(bytes);
    check("w33: fast path calls Long.divideUnsigned", hasLongCall(cm, "divideUnsigned"),
        "no divideUnsigned call");
    // Single-division fast path: q = divideUnsigned(low, d), then
    // r = low - q*d via LMUL/LSUB (exact unsigned arithmetic, one division
    // instead of two). Pin the multiply-subtract remainder, not a second
    // division call.
    check("w33: fast path derives the remainder by multiply-subtract",
        hasOpcode(cm, Opcode.LMUL) && hasOpcode(cm, Opcode.LSUB),
        "no LMUL/LSUB remainder");
    check("w33: full loop retained past the fast path", hasLongCall(cm, "compareUnsigned"),
        "no compareUnsigned call");
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class, long.class));
  }

  private static boolean hasLongCall(ClassModel cm, String name) {
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction i
            && i.opcode() == Opcode.INVOKESTATIC
            && i.owner().asInternalName().equals("java/lang/Long")
            && i.name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static boolean hasOpcode(ClassModel cm, Opcode opcode) {
    for (MethodModel m : cm.methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof java.lang.classfile.Instruction i && i.opcode() == opcode) {
          return true;
        }
      }
    }
    return false;
  }

  private static void quotRemCase(QuotRem2 op, long high, long low, long divisor,
      long expectedQ, long expectedR) throws Throwable {
    if (!(divisor != 0 && Long.compareUnsigned(high, divisor) < 0)) {
      throw new IllegalArgumentException("invalid triple in valid corpus");
    }
    BigInteger[] qr = unsigned(high).multiply(TWO64).add(unsigned(low))
        .divideAndRemainder(unsigned(divisor));
    if (qr[0].compareTo(TWO64) >= 0) {
      throw new IllegalArgumentException("quotient overflows 64 bits");
    }
    long[] got = op.apply(high, low, divisor);
    boolean ok = got[0] == expectedQ && got[1] == expectedR
        && got[0] == qr[0].longValue() && got[1] == qr[1].longValue();
    check("w33: quotRemWord2#(" + high + "," + low + "," + divisor + ")", ok,
        "got [" + got[0] + "," + got[1] + "] expected [" + expectedQ + "," + expectedR
            + "] biginteger [" + qr[0] + "," + qr[1] + "]");
  }

  private static void quotRemFastPath() {
    try {
      MethodHandle plain = emitQuotRem2();
      QuotRem2 op = (h, l, d) -> (long[]) plain.invokeExact(h, l, d);
      // hi == 0 fast-path vectors (exact hand-verified quotients).
      quotRemCase(op, 0L, 100L, 7L, 14L, 2L);
      quotRemCase(op, 0L, -1L, 3L, 6148914691236517205L, 0L);
      quotRemCase(op, 0L, 0L, 1L, 0L, 0L);
      // hi != 0 full-loop vectors (first hand-verified, rest BigInteger).
      quotRemCase(op, 1L, 0L, 2L, Long.MIN_VALUE, 0L);
      quotRemCase(op, 6L, 0x8000000000000005L, 7L,
          unsigned(6L).multiply(TWO64).add(unsigned(0x8000000000000005L))
              .divideAndRemainder(unsigned(7L))[0].longValue(),
          unsigned(6L).multiply(TWO64).add(unsigned(0x8000000000000005L))
              .divideAndRemainder(unsigned(7L))[1].longValue());
      quotRemCase(op, 0L, 0xFFFFFFFFFFFFFFFFL, 0x100000001L,
          unsigned(0L).multiply(TWO64).add(unsigned(0xFFFFFFFFFFFFFFFFL))
              .divideAndRemainder(unsigned(0x100000001L))[0].longValue(),
          unsigned(0L).multiply(TWO64).add(unsigned(0xFFFFFFFFFFFFFFFFL))
              .divideAndRemainder(unsigned(0x100000001L))[1].longValue());
    } catch (Throwable t) {
      check("w33: quotRemWord2# fast path emits and runs", false, t.toString());
    }
  }

  // ----------------------------------------------------------------- - lazy

  /** A thunk code that answers a fixed payload when forced. */
  private static final class ConstCode extends Code {
    private final Info self = Info.thunk(this, 0, "wave3-const");
    private Object payload;

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = payload;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Thunk constThunk(Object payload) {
    ConstCode code = new ConstCode();
    code.payload = payload;
    return new Thunk(code.self);
  }

  /**
   * Negative: a spine of unevaluated thunks (head included, tails nested)
   * through the same {@code sumGo} consumer. Every iteration takes the
   * {@code !(x instanceof Con)} slow path, forces the thunk, and must
   * produce the exact sum with no {@code ClassCastException}.
   */
  private static void thunkSpine() {
    try {
      Compiled c = compileDoc(sumGoDoc());
      Info entry = linkEntry(c, "sumGo", 2, List.of("lifted", "int"), List.of("int"));
      Info nilInfo = Info.constructor("M:Nil", 0, new byte[0]);
      Info consInfo = Info.constructor("M:Cons", 1, new byte[0]);
      Object nil = Con.make(nilInfo, new long[0], new Object[0]);
      Thunk tail2 = constThunk(consCell(consInfo, 30L, nil));
      Thunk tail1 = constThunk(consCell(consInfo, 20L, tail2));
      Thunk head = constThunk(consCell(consInfo, 10L, tail1));
      Fiber f = freshFiber();
      if (!f.reserve(1, 1)) {
        check("w3n: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.r[0] = head;
      f.w[0] = 0L;
      f.next = entry;
      int yields = runToDone(f);
      check("w3n: thunk spine sums exactly", f.w[0] == 60L,
          "w0=" + f.w[0] + " fault=" + f.faultMessage());
      check("w3n: forcing takes no yield", yields == 0, "yields=" + yields);
    } catch (Throwable t) {
      check("w3n: thunk spine forces cleanly", false, t.toString());
    }
  }

  // ------------------------------------------------------- - PAP / default

  private static Doc papDoc() {
    Ident p = lid("p");
    Ident x = lid("x");
    Ident bp = lid("bp");
    Ident bx = lid("bx");
    Ident v = lid("v");
    Bind papAlg = fun(gid("papAlg"), List.of(localBinder(p, List.of(Rep.LIFTED))),
        List.of(Rep.INT),
        new CaseE(new App(p, List.of()), localBinder(bp, List.of(Rep.LIFTED)),
            new AltType("alg", 0, null, null),
            List.of(new Alt("default", null, null, List.of(), new LitE(intLit("7"))))));
    Bind papPoly = fun(gid("papPoly"), List.of(localBinder(x, List.of(Rep.LIFTED))),
        List.of(Rep.INT),
        new CaseE(new App(x, List.of()), localBinder(bx, List.of(Rep.LIFTED)),
            new AltType("poly", 0, null, null),
            List.of(new Alt("default", null, null, List.of(), new LitE(intLit("9"))))));
    Bind ident = fun(gid("w3ident"), List.of(localBinder(v, List.of(Rep.LIFTED))),
        List.of(Rep.LIFTED), new App(v, List.of()));
    return doc(false, List.of(papAlg, papPoly, ident), Map.of());
  }

  private static long runPapCase(Compiled c, String entry, Object scrutinee) throws Exception {
    Info info = linkEntry(c, entry, 1, List.of("lifted"), List.of("int"));
    Fiber f = freshFiber();
    if (!f.reserve(1, 1)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    f.r[0] = scrutinee;
    f.w[0] = 0L;
    f.next = info;
    runToDone(f);
    return f.w[0];
  }

  /**
   * Regression (T5913/T7126): a {@code Pap} — and a thunk evaluating to a
   * {@code Pap} — through a default-only {@code alg} case and a
   * {@code poly} case. {@code instanceof Con} is false, so the value must
   * enter cleanly and bind without a {@code ClassCastException}.
   */
  private static void papDefault() {
    try {
      Compiled c = compileDoc(papDoc());
      Info identInfo = linkEntry(c, "w3ident", 1, List.of("lifted"), List.of("lifted"));
      Pap pap = Pap.ofFunction(identInfo);
      check("w3n: pap in default-only alg binds", runPapCase(c, "papAlg", pap) == 7L,
          "papAlg(pap)");
      check("w3n: pap in poly binds", runPapCase(c, "papPoly", pap) == 9L,
          "papPoly(pap)");
      check("w3n: thunk-to-pap in default-only alg binds",
          runPapCase(c, "papAlg", constThunk(pap)) == 7L, "papAlg(thunk)");
      check("w3n: thunk-to-pap in poly binds",
          runPapCase(c, "papPoly", constThunk(pap)) == 9L, "papPoly(thunk)");
    } catch (Throwable t) {
      check("w3n: pap default cases bind cleanly", false, t.toString());
    }
  }

  // --------------------------------------------------------- - deep nesting

  /**
   * Regression: six nested {@code alg} cases. The entry method carries all
   * six single-alternative levels inline (one {@code instanceof Con} each);
   * the slow path still outlines into fresh return blocks that take no
   * further inline split, so the module compiles and runs with small
   * bounded bytecode: no exponential duplication across the nesting.
   */
  private static void deepNest() {
    try {
      Ident deep = gid("deepNest");
      List<Binder> formals = new ArrayList<>();
      List<Ident> xs = new ArrayList<>();
      List<Ident> as = new ArrayList<>();
      List<Binder> abinders = new ArrayList<>();
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      for (int i = 1; i <= 6; i++) {
        Ident xi = lid("x" + i);
        Ident ai = lid("a" + i);
        Ident ci = conIdent("C" + i);
        xs.add(xi);
        as.add(ai);
        abinders.add(localBinder(ai, List.of(Rep.INT)));
        formals.add(localBinder(xi, List.of(Rep.LIFTED)));
        ctors.put(ci.key(), new Constructor(ci, null, i, 1, List.of(Rep.INT), null));
      }
      // Innermost first: s12 = a1+a2, s123 = s12+a3, ... ending in the sum.
      List<Ident> ss = new ArrayList<>();
      for (int i = 2; i <= 6; i++) {
        ss.add(lid("s1" + i));
      }
      Expr tail = new App(ss.get(ss.size() - 1), List.of());
      for (int i = 6; i >= 2; i--) {
        Arg left = i == 2 ? new VarArg(as.get(0)) : new VarArg(ss.get(i - 3));
        tail = new CaseE(
            new OpE(primop("+#"), List.of(left, new VarArg(as.get(i - 1))),
                List.of(Rep.INT), null),
            localBinder(ss.get(i - 2), List.of(Rep.INT)),
            new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(), tail)));
      }
      for (int i = 6; i >= 1; i--) {
        Ident ci = conIdent("C" + i);
        tail = new CaseE(new App(xs.get(i - 1), List.of()),
            localBinder(lid("b" + i), List.of(Rep.LIFTED)),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", ci, null, List.of(abinders.get(i - 1)), tail)));
      }
      Bind b = fun(deep, formals, List.of(Rep.INT), tail);
      Compiled c = compileDoc(doc(false, List.of(b), ctors));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // The entry method carries the fast path with one instanceof check
      // per nested level (six total); every outlined slow-path block
      // carries none, so no level is duplicated across fast and slow
      // copies.
      int inlineBlocks = 0;
      int inlineSplits = 0;
      for (MethodModel m : blocks) {
        int n = 0;
        for (CodeElement el : codeOf(m)) {
          if (el instanceof TypeCheckInstruction t && t.opcode() == Opcode.INSTANCEOF
              && t.type().asInternalName().equals("ghcjvm/rts/Con")) {
            n++;
          }
        }
        if (n > 0) {
          inlineBlocks++;
          inlineSplits += n;
        }
      }
      check("w3n: inline budget caps at six splits in one method",
          inlineBlocks == 1 && inlineSplits == 6,
          "blocks=" + inlineBlocks + " splits=" + inlineSplits);
      // No exponential duplication: six nested levels stay far below 2^6
      // block methods, and every one stays JIT-compilable.
      check("w3n: deep nest stays sub-exponential", blocks.size() < 64,
          "blocks=" + blocks.size());
      boolean small = true;
      for (MethodModel m : blocks) {
        if (codeSize(m) > 8000) {
          small = false;
        }
      }
      check("w3n: deep nest stays linear and JIT-compilable", small, "oversize block");
      Info entry = linkEntry(c, "deepNest", 6,
          List.of("lifted", "lifted", "lifted", "lifted", "lifted", "lifted"),
          List.of("int"));
      Fiber f = freshFiber();
      if (!f.reserve(0, 6)) {
        check("w3n: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      for (int i = 1; i <= 6; i++) {
        Info info = Info.constructor("M:C" + i, i, new byte[0]);
        f.r[i - 1] = Con.make(info, new long[] {(long) i * 10L}, new Object[0]);
      }
      f.next = entry;
      runToDone(f);
      check("w3n: deep nest sums exactly", f.w[0] == 210L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("w3n: deep nest compiles and runs", false, t.toString());
    }
  }

  // -------------------------------------------- - branching sibling budget

  /** Ten {@code +#} operations over the three level fields: {@code a1+a2+a3+36}. */
  private static Expr branchLeaf(Ident a1, Ident a2, Ident a3) {
    List<Ident> ss = new ArrayList<>();
    for (int i = 0; i < 10; i++) {
      ss.add(lid("n" + i));
    }
    Expr tail = new App(ss.get(9), List.of());
    List<Arg> lefts = new ArrayList<>();
    List<Arg> rights = new ArrayList<>();
    lefts.add(new VarArg(a1));
    rights.add(new VarArg(a2));
    lefts.add(new VarArg(ss.get(0)));
    rights.add(new VarArg(a3));
    for (int k = 1; k <= 8; k++) {
      lefts.add(new VarArg(ss.get(k)));
      rights.add(new LitArg(intLit(Integer.toString(k))));
    }
    for (int i = 9; i >= 0; i--) {
      tail = new CaseE(
          new OpE(primop("+#"), List.of(lefts.get(i), rights.get(i)),
              List.of(Rep.INT), null),
          localBinder(ss.get(i), List.of(Rep.INT)),
          new AltType("prim", 0, null, Rep.INT),
          List.of(new Alt("default", null, null, List.of(), tail)));
    }
    return tail;
  }

  /** One 6-way {@code alg} level over {@code scrut} binding {@code field}, sharing {@code body}. */
  private static CaseE branchLevel(Ident scrut, Ident binder, Ident field, Expr body) {
    List<Alt> alts = new ArrayList<>();
    for (int i = 1; i <= 6; i++) {
      alts.add(new Alt("data", conIdent("C" + i), null,
          List.of(localBinder(field, List.of(Rep.INT))), body));
    }
    return new CaseE(new App(scrut, List.of()),
        localBinder(binder, List.of(Rep.LIFTED)),
        new AltType("alg", 0, null, null), alts);
  }

  private static int inlineSplits(MethodModel m) {
    int n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof TypeCheckInstruction t && t.opcode() == Opcode.INSTANCEOF
          && t.type().asInternalName().equals("ghcjvm/rts/Con")) {
        n++;
      }
    }
    return n;
  }

  private static int codeLengthBytes(MethodModel m) {
    if (m.code().isEmpty()) {
      return 0;
    }
    CodeModel code = m.code().get();
    if (code instanceof CodeAttribute attr) {
      return attr.codeLength();
    }
    return (int) codeSize(m);
  }

  private static long runBranch(Compiled c, int t1, int t2, int t3) throws Exception {
    Info entry = linkEntry(c, "branchingNest", 3,
        List.of("lifted", "lifted", "lifted"), List.of("int"));
    Fiber f = freshFiber();
    if (!f.reserve(0, 3)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    int[] tags = new int[] {t1, t2, t3};
    for (int i = 0; i < 3; i++) {
      Info info = Info.constructor("M:C" + tags[i], tags[i], new byte[0]);
      f.r[i] = Con.make(info, new long[] {(long) tags[i] * 10L}, new Object[0]);
    }
    f.next = entry;
    runToDone(f);
    return f.w[0];
  }

  /**
   * Branching regression ([P1]): a 3-level tree of 6-way {@code alg} cases
   * ({@code C1}..{@code C6} at each level, 10 {@code +#} operations per
   * leaf). Without a cumulative per-method inline budget the siblings
   * re-arm the counter and emit {@code 1 + 6 + 36 = 43} inline splits into
   * a single method, overflowing the 64 KiB limit; with the cumulative
   * budget the entry method carries the level-1 six-way dispatch inline
   * (six splits) while deeper levels fan out to outlined blocks, so every
   * block method stays small while all branches evaluate exactly.
   */
  private static void branchingNest() {
    try {
      Ident branch = gid("branchingNest");
      Ident x1 = lid("x1");
      Ident x2 = lid("x2");
      Ident x3 = lid("x3");
      Ident a1 = lid("a1");
      Ident a2 = lid("a2");
      Ident a3 = lid("a3");
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      for (int i = 1; i <= 6; i++) {
        Ident ci = conIdent("C" + i);
        ctors.put(ci.key(), new Constructor(ci, null, i, 1, List.of(Rep.INT), null));
      }
      Expr leaf = branchLeaf(a1, a2, a3);
      Expr l3 = branchLevel(x3, lid("bb3"), a3, leaf);
      Expr l2 = branchLevel(x2, lid("bb2"), a2, l3);
      Expr l1 = branchLevel(x1, lid("bb1"), a1, l2);
      Bind b = fun(branch,
          List.of(localBinder(x1, List.of(Rep.LIFTED)),
              localBinder(x2, List.of(Rep.LIFTED)),
              localBinder(x3, List.of(Rep.LIFTED))),
          List.of(Rep.INT), l1);
      Compiled c = compileDoc(doc(false, List.of(b), ctors));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      int maxSplits = 0;
      for (MethodModel m : blocks) {
        int n = inlineSplits(m);
        if (n > maxSplits) {
          maxSplits = n;
        }
      }
      check("w3b: every block method inlines at most 6 splits", maxSplits <= 6,
          "maxInlineSplitsPerMethod=" + maxSplits);
      boolean small = true;
      int maxLen = 0;
      for (MethodModel m : blocks) {
        int len = codeLengthBytes(m);
        if (len > maxLen) {
          maxLen = len;
        }
        if (len >= 8000) {
          small = false;
        }
      }
      check("w3b: every block method stays under 8000 bytes", small,
          "maxCodeLength=" + maxLen);
      // Leaf answers a1+a2+a3+36 with payload i*10 per Ci.
      long first = runBranch(c, 1, 2, 3);
      check("w3b: first branches sum exactly", first == 96L, "got " + first);
      long last = runBranch(c, 6, 5, 4);
      check("w3b: last branches sum exactly", last == 186L, "got " + last);
      long repeat = runBranch(c, 6, 6, 6);
      check("w3b: repeated branch sums exactly", repeat == 216L, "got " + repeat);
    } catch (Throwable t) {
      check("w3b: branching nest compiles and runs", false, t.toString());
    }
  }

  /**
   * Regression (Data.Array.Base constant-pool overflow): an 8-level chain of
   * {@code alg} cases whose alternatives each bind a local {@code LetE}
   * thunk closure before forcing it at the next level. Inlining cases whose
   * alternatives allocate child closure/continuation blocks would duplicate
   * the remaining subtree at every split (exponential block count). The
   * tier-2 shared fast path instead carries the hot spine in the
   * {@code $direct} twin (five inline splits) with one outlined slow block
   * per remaining level and no block ever shared across methods (exact
   * block count 6: 1 entry forwarder + 5 slow blocks), and the chain
   * evaluates exactly.
   */
  private static void closureBearingCaseNoBlockDuplication() {
    try {
      Ident entryId = gid("closureChain");
      Ident x0 = lid("x0");
      Ident cBox = conIdent("CBox");
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      ctors.put(cBox.key(), new Constructor(cBox, null, 1, 1, List.of(Rep.INT), null));
      Ident curScrut = x0;
      List<Ident> scs = new ArrayList<>();
      scs.add(x0);
      for (int i = 1; i <= 8; i++) {
        scs.add(lid("th" + i));
      }
      List<Ident> payloads = new ArrayList<>();
      for (int i = 1; i <= 8; i++) {
        payloads.add(lid("p" + i));
      }
      Expr body = new App(payloads.get(7), List.of());
      for (int i = 8; i >= 1; i--) {
        Ident pi = payloads.get(i - 1);
        Expr nextStep;
        if (i == 8) {
          nextStep = body;
        } else {
          Ident thNext = scs.get(i);
          Ident pPlus = lid("pp" + i);
          Expr addOne = new CaseE(
              new OpE(primop("+#"), List.of(new VarArg(pi), new LitArg(intLit("1"))),
                  List.of(Rep.INT), null),
              localBinder(pPlus, List.of(Rep.INT)),
              new AltType("prim", 0, null, Rep.INT),
              List.of(new Alt("default", null, null, List.of(),
                  new ConE(cBox, List.of(new VarArg(pPlus)), List.of(List.of(Rep.INT))))));
          Bind thBind = new Bind(
              localBinder(thNext, List.of(Rep.LIFTED)),
              new Closure("updatable", "none", List.of(pi), List.of(),
                  addOne, List.of(Rep.LIFTED), true));
          nextStep = new LetE(false, false, List.of(thBind), body);
        }
        body = new CaseE(
            new App(scs.get(i - 1), List.of()),
            localBinder(lid("cb" + i), List.of(Rep.LIFTED)),
            new AltType("alg", 0, null, null),
            List.of(new Alt("data", cBox, null,
                List.of(localBinder(pi, List.of(Rep.INT))), nextStep)));
      }
      Bind b = fun(entryId, List.of(localBinder(x0, List.of(Rep.LIFTED))), List.of(Rep.INT), body);
      Compiled c = compileDoc(doc(false, List.of(b), ctors));
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // 1 thin entry forwarder + 5 outlined slow blocks = 6 block methods
      // (zero duplication: the hot spine lives in the $direct twin with
      // five inline splits, each remaining level outlined exactly once).
      check("w3c: closure-bearing case chain duplicates no blocks",
          blocks.size() == 6, "blocks=" + blocks.size());
      Info entry = linkEntry(c, "closureChain", 1, List.of("lifted"), List.of("int"));
      Fiber f = freshFiber();
      if (!f.reserve(0, 1)) {
        check("w3c: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      Info boxInfo = Info.constructor("M:CBox", 1, new byte[0]);
      f.r[0] = Con.make(boxInfo, new long[] {100L}, new Object[0]);
      f.next = entry;
      runToDone(f);
      check("w3c: closure-bearing case chain evaluates 100 + 7 = 107",
          f.w[0] == 107L, "got " + f.w[0]);
    } catch (Throwable t) {
      check("w3c: closure-bearing case chain compiles and runs", false, t.toString());
    }
  }
}
