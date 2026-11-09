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
import ghcjvm.compiler.Jstg.ConE;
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
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * WT-2 compiler performance: intra-method tail-loop and join-point lowering.
 *
 * <p>Architecture finding (Slice 1): {@code Codegen} has no
 * {@code label = target; goto loopTop} per-transition re-dispatch. Every
 * block is its own {@code b<label>} method; {@code run}/{@code runRange$k}
 * dispatch exactly once per block execution, and every intra-block
 * transition (case-alternative branches, the otherwise driver, and the
 * self-tail-call backedge with its fuel poll) is already a direct branch or
 * {@code goto} to a label bound in the same method. Cross-block transfers
 * ({@code transfer}/{@code backedge}/tail calls) deliberately bounce through
 * the dispatcher: the visit is a load-bearing safe-point (INV-RTS-002 async
 * delivery, capability inbox, stack-limit checks) and the fuel poll bounds
 * looping without consuming the Java stack. Rewiring those transfers into
 * direct {@code invokevirtual} chains would nest one Java frame per step for
 * up to {@code DEFAULT_FUEL} (65536) steps, trading the explicit Haskell
 * stack for the Java stack (INV-STACK-001/005), so it is not done. The tests
 * below lock the optimal shape in: no dispatch switch inside block methods,
 * direct-goto self-tail backedges, one switch per dispatcher entry.
 *
 * <p>Slice 2: self-tail-call argument shuffles skip identity parameters, and
 * Pap env fills cache the {@code Pap} array references in JVM locals instead
 * of reloading the fields per element. Slice 3: empty words/refs/reps lanes
 * load the module-owned shared empty arrays instead of allocating (and, for
 * {@code ConN}, re-cloning) a fresh empty array per construction.
 */
public final class DirectCallAndLoopPerfCheck {
  private DirectCallAndLoopPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    intraBlockDirectControl();
    mixIdentityPermutationFuel();
    sharedEmptyLanes();
    papFillCaching();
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

  private static long countOpcode(ClassModel cm, String method, Opcode op) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof Instruction i && i.opcode() == op) {
          n++;
        }
      }
    }
    return n;
  }

  private static long countGetfield(ClassModel cm, String method, String field) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
            && fi.field().name().stringValue().equals(field)) {
          n++;
        }
      }
    }
    return n;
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

  private static boolean declaresField(ClassModel cm, String field) {
    for (var f : cm.fields()) {
      if (f.fieldName().stringValue().equals(field)) {
        return true;
      }
    }
    return false;
  }

  /**
   * Link the compiled module through the production {@link Linker} (which
   * defines the class through the verifying {@code Loader}, builds the
   * real infos/statics/cons arrays, and checks the entry shape) and return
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

  /**
   * A self-recursive countdown loop. Its body stays in one block method: the
   * tail self-call is a direct {@code goto} to the loop head with a fuel
   * poll, never a dispatcher round-trip.
   */
  private static Doc loopDoc() {
    Ident down = gid("down");
    Ident n = lid("n");
    CaseE inner = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(lid("m"), List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(down, List.of(new VarArg(lid("m")))))));
    CaseE outer = new CaseE(new App(n, List.of()),
        localBinder(lid("s"), List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), inner)));
    Bind b = fun(down, List.of(localBinder(n, List.of(Rep.INT))), List.of(Rep.INT), outer);
    return doc(true, List.of(b), Map.of());
  }

  private static void intraBlockDirectControl() {
    try {
      Compiled c = compileDoc(loopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      long runSwitches = countOpcode(cm, "run", Opcode.TABLESWITCH)
          + countOpcode(cm, "run", Opcode.LOOKUPSWITCH);
      check("direct: run dispatches through one switch", runSwitches == 1,
          "switches=" + runSwitches);
      List<MethodModel> blocks = blockMethods(cm);
      check("direct: countdown loop is one block", blocks.size() == 1,
          "blocks=" + blocks.size());
      long innerSwitches = 0;
      long gotos = 0;
      long fuelPolls = 0;
      for (MethodModel b : blocks) {
        if (b.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : b.code().get()) {
          if (el instanceof Instruction i) {
            if (i.opcode() == Opcode.TABLESWITCH || i.opcode() == Opcode.LOOKUPSWITCH) {
              innerSwitches++;
            }
            if (i.opcode() == Opcode.GOTO) {
              gotos++;
            }
          }
          if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
              && fi.field().name().stringValue().equals("fuel")) {
            fuelPolls++;
          }
        }
      }
      check("direct: no dispatch switch inside block methods", innerSwitches == 0,
          "switches=" + innerSwitches);
      check("direct: self-tail backedge is an intra-method goto", gotos >= 1,
          "gotos=" + gotos);
      check("direct: backedge keeps the fuel safe-point poll", fuelPolls >= 1,
          "fuelPolls=" + fuelPolls);
      // Execution under the verifying loader: 100000 iterations cross the
      // 65536 fuel reset, so the run exercises both the goto fast path and
      // the yield-and-resume path; the dispatcher still owns the safe-point.
      Info entry = linkEntry(c, "down", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(1, 1)) {
        check("direct: countdown reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 100_000L;
      f.next = entry;
      // The driver resumes across scheduler quantum yields exactly as the
      // scheduler does: 100000 iterations cross one 65536 fuel reset, so
      // the run yields once and then completes.
      int status = Abi.YIELD;
      int yields = 0;
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f);
        if (status == Abi.YIELD) {
          yields++;
        }
      }
      check("direct: countdown loop runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("direct: countdown yields on fuel exhaustion", yields >= 1,
          "yields=" + yields);
      check("direct: countdown result is 0", f.w[0] == 0, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("direct: loop module compiles and runs", false, t.toString());
    }
  }

  /**
   * A five-parameter self-tail loop mixing every WT-2 Slice 2 path: {@code
   * keepWord} (word) and {@code keepRef} (lifted) stay in their own slots
   * across the backedge, while {@code swapA}/{@code swapB} permute as
   * {@code (swapB, swapA + keepWord)}. With {@code keepWord = 3},
   * {@code swapA = 1}, {@code swapB = 2}, each pair of steps adds 3 to both
   * accumulators, so 70,000 iterations yield {@code (105001, 105002)} and
   * the base case returns their sum 210003. The run crosses the 65536 fuel
   * reset, proving identity-skipped arguments survive the yield/resume
   * register spill as well as the in-block goto backedge.
   */
  private static Doc mixLoopDoc() {
    Ident mix = gid("mixLoop");
    Ident n = lid("n");
    Ident keepWord = lid("keepWord");
    Ident swapA = lid("swapA");
    Ident swapB = lid("swapB");
    Ident keepRef = lid("keepRef");
    Ident m = lid("m");
    Ident t = lid("t");
    Ident s = lid("s");
    Ident kr = lid("kr");
    OpE sum = new OpE(primop("+#"),
        List.of(new VarArg(swapA), new VarArg(swapB)),
        List.of(Rep.INT), null);
    // The base case re-enters keepRef (a Con) through a poly default: the
    // sum is only reachable when the identity-skipped reference survived
    // all 70,000 iterations and the final fuel resume intact.
    CaseE base = new CaseE(new App(keepRef, List.of()),
        localBinder(kr, List.of(Rep.LIFTED)),
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), sum)));
    App rec = new App(mix, List.of(new VarArg(m), new VarArg(keepWord),
        new VarArg(swapB), new VarArg(t), new VarArg(keepRef)));
    CaseE sumCase = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(swapA), new VarArg(keepWord)),
            List.of(Rep.INT), null),
        localBinder(t, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rec)));
    CaseE decCase = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), sumCase)));
    CaseE outer = new CaseE(new App(n, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), base),
            new Alt("default", null, null, List.of(), decCase)));
    Bind b = fun(mix,
        List.of(localBinder(n, List.of(Rep.INT)),
            localBinder(keepWord, List.of(Rep.INT)),
            localBinder(swapA, List.of(Rep.INT)),
            localBinder(swapB, List.of(Rep.INT)),
            localBinder(keepRef, List.of(Rep.LIFTED))),
        List.of(Rep.INT), outer);
    return doc(true, List.of(b), Map.of());
  }

  private static boolean isLocalStore(Opcode op) {
    String name = op.name();
    return name.equals("ASTORE") || name.startsWith("ASTORE_")
        || name.equals("LSTORE") || name.startsWith("LSTORE_");
  }

  private static boolean isAstore(Opcode op) {
    String name = op.name();
    return name.equals("ASTORE") || name.startsWith("ASTORE_");
  }

  private static void mixIdentityPermutationFuel() {
    try {
      Compiled c = compileDoc(mixLoopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // The poly base case enters keepRef, so the module has two blocks: the
      // self-recursive loop block (goto + fuel poll + shuffle) and the poly
      // enter-return block that computes the sum. The loop itself stays in
      // one method with a direct backedge.
      check("mix: loop plus poly base is two blocks", blocks.size() == 2,
          "blocks=" + blocks.size());
      MethodModel loop = null;
      for (MethodModel b : blocks) {
        if (b.code().isEmpty()) {
          continue;
        }
        boolean hasFuel = false;
        boolean hasGoto = false;
        for (CodeElement el : b.code().get()) {
          if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
              && fi.field().name().stringValue().equals("fuel")) {
            hasFuel = true;
          }
          if (el instanceof Instruction ins && ins.opcode() == Opcode.GOTO) {
            hasGoto = true;
          }
        }
        if (hasFuel && hasGoto) {
          loop = b;
        }
      }
      check("mix: one loop block carries goto and fuel poll", loop != null,
          "no loop block");
      if (loop != null && loop.code().isPresent()) {
        List<CodeElement> els = new ArrayList<>(loop.code().get().elementList());
        int lastFuel = -1;
        for (int i = 0; i < els.size(); i++) {
          CodeElement el = els.get(i);
          if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
              && fi.field().name().stringValue().equals("fuel")) {
            lastFuel = i;
          }
        }
        check("mix: backedge keeps the fuel safe-point poll", lastFuel >= 0,
            "no fuel GETFIELD");
        long writebacks = 0;
        long astoresAfter = 0;
        if (lastFuel >= 0) {
          for (int i = lastFuel + 1; i < els.size(); i++) {
            if (els.get(i) instanceof Instruction ins) {
              if (isLocalStore(ins.opcode())) {
                writebacks++;
              }
              if (isAstore(ins.opcode())) {
                astoresAfter++;
              }
            }
          }
        }
        check("mix: identity-skipped params need fewer writebacks than params",
            writebacks < 5, "writebacks=" + writebacks);
        check("mix: three changing words written back", writebacks == 3,
            "writebacks=" + writebacks);
        check("mix: no ref writeback (keepRef skipped)", astoresAfter == 0,
            "astores=" + astoresAfter);
      }
      // Execution: 70,000 iterations cross one 65536 fuel reset, so the run
      // yields once and resumes with keepWord/keepRef restored from registers.
      Info entry = linkEntry(c, "mixLoop", 5,
          List.of("int", "int", "int", "int", "lifted"), List.of("int"));
      Object sentinel = ghcjvm.rts.Con.make(
          ghcjvm.rts.Info.constructor("M:Keep", 1, new byte[0]),
          new long[0], new Object[0]);
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(8, 2)) {
        check("mix: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 70_000L;
      f.w[1] = 3L;
      f.w[2] = 1L;
      f.w[3] = 2L;
      f.r[0] = sentinel;
      f.next = entry;
      int status = Abi.YIELD;
      int yields = 0;
      while (status == Abi.YIELD) {
        status = Dispatcher.run(f);
        if (status == Abi.YIELD) {
          yields++;
        }
      }
      check("mix: loop runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("mix: loop yields on fuel exhaustion", yields >= 1, "yields=" + yields);
      // The base case sums only after entering keepRef, so this value proves
      // the permuted words, keepWord, and the identity-skipped reference all
      // survived the fuel yield and resume intact.
      check("mix: permuted sum is 210003", f.w[0] == 210_003L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("mix: loop module compiles and runs", false, t.toString());
    }
  }

  /**
   * An N-shape constructor with an empty words lane. The empty lane loads
   * the shared module array; no empty array is allocated per construction.
   */
  private static Doc tripleDoc() {
    Ident conId = conIdent("T3");
    Constructor t3 =
        new Constructor(conId, null, 0, 3, List.of(Rep.INT, Rep.INT, Rep.INT), null);
    Ident a = lid("a");
    Ident b = lid("b");
    Ident cc = lid("c");
    Bind mk = fun(gid("mk"),
        List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT)),
            localBinder(cc, List.of(Rep.INT))),
        List.of(Rep.LIFTED),
        new ConE(conId, List.of(new VarArg(a), new VarArg(b), new VarArg(cc)), List.of()));
    return doc(false, List.of(mk), Map.of(conId.key(), t3));
  }

  private static void sharedEmptyLanes() {
    try {
      Compiled c = compileDoc(tripleDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      check("empty: triple allocates in one block", blocks.size() == 1,
          "blocks=" + blocks.size());
      String block = blocks.isEmpty() ? ""
          : blocks.get(0).methodName().stringValue();
      long newArrays = countOpcode(cm, block, Opcode.NEWARRAY);
      long anewArrays = countOpcode(cm, block, Opcode.ANEWARRAY);
      check("empty: words lane still allocates its real array", newArrays == 1,
          "newarray=" + newArrays);
      check("empty: no empty refs array allocated", anewArrays == 0,
          "anewarray=" + anewArrays);
      long sharedLoads = countGetfield(cm, block, "emptyRefs");
      check("empty: empty refs lane loads the shared array", sharedLoads >= 1,
          "loads=" + sharedLoads);
      check("empty: module declares shared empty arrays",
          declaresField(cm, "emptyWords") && declaresField(cm, "emptyRefs")
              && declaresField(cm, "emptyReps"),
          "fields missing");
      // Execution: applying the constructor still builds the value.
      Info entry = linkEntry(c, "mk", 3, List.of("int", "int", "int"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(1, 1)) {
        check("empty: triple reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.w[0] = 7L;
      f.w[1] = 8L;
      f.w[2] = 9L;
      f.next = entry;
      int status = Dispatcher.run(f);
      check("empty: triple constructor runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      boolean isCon = f.r[0] instanceof ghcjvm.rts.Con;
      check("empty: triple constructor returns a Con", isCon,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("empty: triple module compiles and runs", false, t.toString());
    }
  }

  /**
   * An undersaturated application capturing two words. The Pap env fill
   * reads each array reference once from a local instead of reloading the
   * Pap field per element.
   */
  private static Doc papDoc() {
    Bind f = fun(gid("f"),
        List.of(localBinder(lid("a"), List.of(Rep.INT)),
            localBinder(lid("b"), List.of(Rep.INT)),
            localBinder(lid("c"), List.of(Rep.INT))),
        List.of(Rep.INT), new LitE(intLit("0")));
    Bind g = fun(gid("g"), List.of(localBinder(lid("d"), List.of(Rep.INT))),
        List.of(Rep.LIFTED),
        new App(gid("f"),
            List.of(new LitArg(intLit("1")), new LitArg(intLit("2")))));
    return doc(false, List.of(f, g), Map.of());
  }

  private static void papFillCaching() {
    try {
      Compiled c = compileDoc(papDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      int label = c.cg().targetLabels().get(gid("g").key());
      String block = "b" + label;
      long wordsLoads = countGetfield(cm, block, "words");
      long refsLoads = countGetfield(cm, block, "refs");
      long argRepsLoads = countGetfield(cm, block, "argReps");
      check("pap: Pap words array read once per construction", wordsLoads == 1,
          "loads=" + wordsLoads);
      check("pap: Pap argReps array read once per construction", argRepsLoads == 1,
          "loads=" + argRepsLoads);
      check("pap: empty refs lane emits no cache load", refsLoads == 0,
          "loads=" + refsLoads);
      // Execution: the undersaturated application still builds the Pap with
      // the captured words.
      Info entry = linkEntry(c, "g", 1, List.of("int"), List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(1, 1)) {
        check("pap: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.w[0] = 0L;
      f.next = entry;
      int status = Dispatcher.run(f);
      check("pap: undersaturated application runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      boolean isPap = f.r[0] instanceof Pap;
      check("pap: result is a Pap", isPap, "r0=" + f.r[0]);
      if (isPap) {
        Pap p = (Pap) f.r[0];
        check("pap: captured words are [1, 2]",
            p.words.length == 2 && p.words[0] == 1L && p.words[1] == 2L,
            "words=" + java.util.Arrays.toString(p.words));
      }
    } catch (Throwable t) {
      check("pap: undersat module compiles and runs", false, t.toString());
    }
  }
}
