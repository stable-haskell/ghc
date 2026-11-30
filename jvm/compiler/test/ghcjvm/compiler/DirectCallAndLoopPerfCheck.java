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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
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
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Pap;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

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
    localLetRecLoopWithCaptures();
    localLetRecCyclicSwap();
    mutualLetRecNoSpuriousLoop();
    ffiPlanPreResolved();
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

  /** Wave 10-4: per-block {@code Pap.descriptor(String)} call sites (must be zero: hoisted). */
  private static long countPapDescriptorCalls(ClassModel cm, String method) {
    long n = 0;
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get()) {
        if (el instanceof InvokeInstruction ii
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Pap")
            && ii.method().name().stringValue().equals("descriptor")) {
          n++;
        }
      }
    }
    return n;
  }

  /**
   * Per-block worker suffixes the emitter may add to a logical block's
   * method family. Disassembly evidence (loop/mutual/localrec docs):
   * {@code bN} is the thin register-reading wrapper (W11-1), {@code
   * bN$direct} the full body, {@code bN$sdirect} a 6-10-instruction
   * fuel-free static forwarder (Wave 22B), and {@code $pure}/{@code
   * $pureRec}/{@code $unboxed}/{@code $jvmDirect}/{@code $addr2} are
   * unboxed/speculative workers. None of them is a second logical block.
   */
  private static final Set<String> KNOWN_WORKER_SUFFIXES = Set.of(
      "$direct", "$sdirect", "$pure", "$pureRec", "$unboxed", "$jvmDirect", "$addr2");

  /** Logical-block family key for a method name ({@code bN...} to {@code N}), else null. */
  private static String blockFamily(String name) {
    if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
      int i = 1;
      while (i < name.length() && Character.isDigit(name.charAt(i))) {
        i++;
      }
      String rest = name.substring(i);
      if (rest.isEmpty() || rest.charAt(0) == '$') {
        return name.substring(1, i);
      }
    }
    return null;
  }

  private static List<MethodModel> blockMethods(ClassModel cm) {
    // One entry per logical block family: the body method ({@code
    // bN$direct} when present, else {@code bN} itself), in class order.
    // A family member with an unrecognized suffix is counted on its own
    // (fail closed): new outlining must trip the count pins, never hide
    // behind family grouping.
    Map<String, MethodModel> rep = new LinkedHashMap<>();
    Map<String, String> repName = new LinkedHashMap<>();
    List<MethodModel> extra = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      String key = blockFamily(name);
      if (key == null) {
        continue;
      }
      String suffix = name.contains("$") ? name.substring(name.indexOf('$')) : "";
      if (!suffix.isEmpty() && !KNOWN_WORKER_SUFFIXES.contains(suffix)) {
        extra.add(m);
        continue;
      }
      if (!rep.containsKey(key)) {
        rep.put(key, m);
        repName.put(key, name);
      } else if (name.equals("b" + key + "$direct")) {
        // W11-1 split: a b<N> with a b<N>$direct twin is a thin
        // register-reading wrapper; the logical block is the body method.
        rep.put(key, m);
        repName.put(key, name);
      }
    }
    List<MethodModel> out = new ArrayList<>(rep.values());
    out.addAll(extra);
    return out;
  }

  /**
   * True when the method lowers a self-loop: it contains a backward
   * intra-method {@code GOTO} (a jump to an earlier-bound label, i.e. the
   * backedge). Disassembly evidence: every self-recursive body in the
   * loop/mix/localrec/cyclic docs carries exactly one backward {@code
   * GOTO}; transfer-only bodies (mutual even/odd, top entries) carry only
   * forward guard branches, and wrappers/forwarders carry none. The
   * W24 {@code $jvmDirect} speculation prologue gate and the W27
   * block-exit transfer polls are forward-only fuel traffic, so they never
   * satisfy this predicate.
   */
  private static boolean hasBackedge(MethodModel m) {
    if (m.code().isEmpty()) {
      return false;
    }
    List<CodeElement> els = new ArrayList<>(m.code().get().elementList());
    Map<Label, Integer> bindings = new IdentityHashMap<>();
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof Label l) {
        bindings.put(l, i);
      }
    }
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof BranchInstruction bi && bi.opcode() == Opcode.GOTO) {
        Integer target = bindings.get(bi.target());
        if (target != null && target < i) {
          return true;
        }
      }
    }
    return false;
  }

  /**
   * W11-1 split: a direct-capable block's body lives in
   * {@code b<N>$direct} while {@code b<N>} is a thin register-reading
   * wrapper. Bytecode-shape assertions must inspect the body method: the
   * {@code $direct} twin when present, else {@code b<N>} itself.
   */
  private static String bodyMethod(ClassModel cm, String method) {
    for (MethodModel m : cm.methods()) {
      if (m.methodName().stringValue().equals(method + "$direct")) {
        return method + "$direct";
      }
    }
    return method;
  }

  /** W11-1 flat PAP: does {@code method} invoke {@code owner.name}? */
  private static boolean hasInvoke(ClassModel cm, String method, String owner, String name) {
    for (MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(method)) {
        continue;
      }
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
    return false;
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
      // Execution under the verifying loader: 100000 iterations would cross
      // the 65536 fuel reset on the legacy lane, so the run exercises both
      // the goto fast path and the yield-and-resume path.
      Info entry = linkEntry(c, "down", 1, List.of("int"), List.of("int"));
      // Deterministic switch-point era: this section runs first in a fresh
      // check JVM, but later sections must observe the globally dead guard
      // they see today, so the reset happens exactly once, here.
      RtsSwitchPoints.resetForTests();
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(1, 1)) {
        check("direct: countdown reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 100_000L;
      f.next = entry;
      // Wave 19 Track 4: the $direct twin's backedge takes the
      // SP_SINGLE_FIBER_UNBOUNDED fuel-skip guard while the loop's only
      // fiber is undisputed, so a lone fiber spends no fuel and crosses no
      // quantum. The driver still resumes to DONE with the exact result.
      check("direct: unbounded fast path holds", RtsSwitchPoints.isSingleFiberUnbounded(),
          "guard already dead");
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
      check("direct: unbounded fast path skips quantum yield", yields == 0,
          "yields=" + yields);
      check("direct: countdown result is 0", f.w[0] == 0, "w0=" + f.w[0]);
      // Falsified guard: a second spawned fiber retires the speculation, so
      // the same loop takes the legacy decrementing lane and must yield on
      // fuel exhaustion exactly as before. No reset afterwards: later
      // sections already run in the dead-guard era this creates, and
      // reviving the guard could only hide their quantum yields.
      RtsSwitchPoints.noteFiberSpawned();
      RtsSwitchPoints.noteFiberSpawned();
      check("direct: guard falsified", !RtsSwitchPoints.isSingleFiberUnbounded(),
          "guard still holds");
      Fiber f2 = sched.newFiber(0);
      if (!f2.reserve(1, 1)) {
        check("direct: countdown reserve (legacy lane)", false, f2.faultMessage());
        return;
      }
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 100_000L;
      f2.next = entry;
      int status2 = Abi.YIELD;
      int yields2 = 0;
      while (status2 == Abi.YIELD) {
        status2 = Dispatcher.run(f2);
        if (status2 == Abi.YIELD) {
          yields2++;
        }
      }
      check("direct: legacy lane runs to DONE", status2 == Abi.DONE,
          "status=" + status2 + " fault=" + f2.faultMessage());
      check("direct: legacy lane yields on fuel exhaustion", yields2 >= 1,
          "yields=" + yields2);
      check("direct: legacy lane result is 0", f2.w[0] == 0, "w0=" + f2.w[0]);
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

  private static Bind localFun(Ident id, List<Ident> free, List<Binder> formals,
      List<Rep> typeReps, Expr body) {
    return new Bind(localBinder(id, List.of(Rep.LIFTED)),
        new Closure("reentrant", "none", free, formals, body, typeReps, false));
  }

  /**
   * A local {@code LetRec} function value (a Pap, never a known function: the
   * driver captures it in a constructor, an OTHER use) looping 70,000 times
   * with two captured outer lexicals ({@code outerW}, {@code outerR}),
   * permuted accumulators ({@code swapA}, {@code swapB}), and one identity
   * parameter ({@code keepParam}). Each step maps {@code (a, b) -> (b, a +
   * outerW)}, so the pair sum grows by {@code outerW} per step; the base case
   * enters the captured reference (proving it survived) and answers the sum
   * plus the identity parameter plus the captured word.
   */
  private static Doc localLoopDoc() {
    Ident go = lid("go");
    Ident outerW = lid("outerW");
    Ident outerR = lid("outerR");
    Ident count = lid("count");
    Ident swapA = lid("swapA");
    Ident swapB = lid("swapB");
    Ident keepParam = lid("keepParam");
    Ident boxId = conIdent("Box1");
    Constructor box =
        new Constructor(boxId, null, 1, 1, List.of(Rep.LIFTED), null);
    Ident kr = lid("kr");
    Ident t1 = lid("t1");
    Ident t2 = lid("t2");
    OpE last = new OpE(primop("+#"),
        List.of(new VarArg(t2), new VarArg(outerW)), List.of(Rep.INT), null);
    CaseE addKeep = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(t1), new VarArg(keepParam)),
            List.of(Rep.INT), null),
        localBinder(t2, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), last)));
    CaseE addPair = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(swapA), new VarArg(swapB)),
            List.of(Rep.INT), null),
        localBinder(t1, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), addKeep)));
    CaseE base = new CaseE(new App(outerR, List.of()),
        localBinder(kr, List.of(Rep.LIFTED)),
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), addPair)));
    Ident m = lid("m");
    Ident t = lid("t");
    App rec = new App(go, List.of(new VarArg(m), new VarArg(swapB), new VarArg(t),
        new VarArg(keepParam)));
    CaseE bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(swapA), new VarArg(outerW)),
            List.of(Rep.INT), null),
        localBinder(t, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rec)));
    CaseE dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(count), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), bump)));
    Ident s = lid("s");
    CaseE goBody = new CaseE(new App(count, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), base),
            new Alt("default", null, null, List.of(), dec)));
    Bind goBind = localFun(go, List.of(outerW, outerR),
        List.of(localBinder(count, List.of(Rep.INT)),
            localBinder(swapA, List.of(Rep.INT)),
            localBinder(swapB, List.of(Rep.INT)),
            localBinder(keepParam, List.of(Rep.INT))),
        List.of(Rep.INT), goBody);
    Ident n = lid("n");
    Ident keep = lid("keep");
    Ident tmp = lid("box");
    LetE driver = new LetE(false, false,
        List.of(new Bind(localBinder(tmp, List.of(Rep.LIFTED)),
            new ConRhs("none", boxId, List.of(new VarArg(go)), List.of()))),
        new App(go, List.of(new VarArg(n), new LitArg(intLit("1")),
            new LitArg(intLit("2")), new VarArg(keep))));
    LetE top = new LetE(false, true, List.of(goBind), driver);
    Bind run = fun(gid("runLocal"),
        List.of(localBinder(outerW, List.of(Rep.INT)),
            localBinder(outerR, List.of(Rep.LIFTED)),
            localBinder(n, List.of(Rep.INT)),
            localBinder(keep, List.of(Rep.INT))),
        List.of(Rep.INT), top);
    return doc(false, List.of(run), Map.of(boxId.key(), box));
  }

  private static void localLetRecLoopWithCaptures() {
    try {
      Compiled c = compileDoc(localLoopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // The top entry, the go Pap block, and the poly enter-return block.
      check("localrec: top plus go plus enter-return is three blocks", blocks.size() == 3,
          "blocks=" + blocks.size());
      int fuelBlocks = 0;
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
        // Only a self-loop backedge's poll counts: a transfer-only body
        // (top entry) carries W27 block-exit poll traffic but no backedge.
        if (hasFuel && hasBackedge(b)) {
          fuelBlocks++;
        }
        if (hasFuel && hasGoto) {
          loop = b;
        }
      }
      check("localrec: exactly one block polls fuel (go's loop)", fuelBlocks == 1,
          "fuelBlocks=" + fuelBlocks);
      check("localrec: go block carries goto and fuel poll", loop != null,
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
        check("localrec: backedge keeps the fuel safe-point poll", lastFuel >= 0,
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
        check("localrec: three changing words written back", writebacks == 3,
            "writebacks=" + writebacks);
        check("localrec: identity param needs no writeback", writebacks < 4,
            "writebacks=" + writebacks);
        check("localrec: no ref writeback (outerR skipped)", astoresAfter == 0,
            "astores=" + astoresAfter);
      }
      // Execution: 70,000 iterations cross one 65536 fuel reset, so the run
      // yields once and resumes with the captures restored from registers.
      // Pair sum: 3 + 70000 * 3 = 210003; base answers sum + keep + outerW.
      Info entry = linkEntry(c, "runLocal", 4,
          List.of("int", "lifted", "int", "int"), List.of("int"));
      Object sentinel = ghcjvm.rts.Con.make(
          ghcjvm.rts.Info.constructor("M:Keep", 1, new byte[0]),
          new long[0], new Object[0]);
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(8, 2)) {
        check("localrec: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 3L;
      f.w[1] = 70_000L;
      f.w[2] = 5L;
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
      check("localrec: loop runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("localrec: loop yields on fuel exhaustion", yields >= 1, "yields=" + yields);
      check("localrec: result is 210011", f.w[0] == 210_011L, "w0=" + f.w[0]);
    } catch (Throwable t) {
      check("localrec: loop module compiles and runs", false, t.toString());
    }
  }

  /**
   * A genuine cyclic parameter swap in a local {@code LetRec} function value:
   * the self-tail-call passes {@code (b, a)} directly as {@code StgVarArg}s
   * with no precomputed temporary. A buggy sequential store without
   * temporaries ({@code a = b; b = a}) would clobber to {@code (b, b)} and
   * answer the wrong sum, so the execution result below discriminates the
   * shuffle: with {@code (a0, b0) = (1, 2)} and {@code outerW = 3}, an even
   * 70,000-iteration run answers {@code 1 + 2 + 3 = 6} while the clobbered
   * run would answer {@code 2 + 2 + 3 = 7}.
   */
  private static Doc cyclicSwapDoc() {
    Ident go = lid("go");
    Ident outerW = lid("outerW");
    Ident outerR = lid("outerR");
    Ident count = lid("count");
    Ident swapA = lid("swapA");
    Ident swapB = lid("swapB");
    Ident boxId = conIdent("BoxC");
    Constructor box =
        new Constructor(boxId, null, 1, 1, List.of(Rep.LIFTED), null);
    Ident kr = lid("kr");
    Ident t1 = lid("t1");
    OpE last = new OpE(primop("+#"),
        List.of(new VarArg(t1), new VarArg(outerW)), List.of(Rep.INT), null);
    CaseE addOuter = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(swapA), new VarArg(swapB)),
            List.of(Rep.INT), null),
        localBinder(t1, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), last)));
    CaseE base = new CaseE(new App(outerR, List.of()),
        localBinder(kr, List.of(Rep.LIFTED)),
        new AltType("poly", 0, null, null),
        List.of(new Alt("default", null, null, List.of(), addOuter)));
    Ident m = lid("m");
    Ident s = lid("s");
    // Direct (b, a) swap as StgVarArgs: no precomputed temporary.
    App rec = new App(go, List.of(new VarArg(m), new VarArg(swapB), new VarArg(swapA)));
    CaseE dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(count), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rec)));
    CaseE goBody = new CaseE(new App(count, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), base),
            new Alt("default", null, null, List.of(), dec)));
    Bind goBind = localFun(go, List.of(outerW, outerR),
        List.of(localBinder(count, List.of(Rep.INT)),
            localBinder(swapA, List.of(Rep.INT)),
            localBinder(swapB, List.of(Rep.INT))),
        List.of(Rep.INT), goBody);
    Ident n = lid("n");
    Ident tmp = lid("box");
    LetE driver = new LetE(false, false,
        List.of(new Bind(localBinder(tmp, List.of(Rep.LIFTED)),
            new ConRhs("none", boxId, List.of(new VarArg(go)), List.of()))),
        new App(go, List.of(new VarArg(n), new LitArg(intLit("1")),
            new LitArg(intLit("2")))));
    LetE top = new LetE(false, true, List.of(goBind), driver);
    Bind run = fun(gid("runCyclic"),
        List.of(localBinder(outerW, List.of(Rep.INT)),
            localBinder(outerR, List.of(Rep.LIFTED)),
            localBinder(n, List.of(Rep.INT))),
        List.of(Rep.INT), top);
    return doc(false, List.of(run), Map.of(boxId.key(), box));
  }

  private static void localLetRecCyclicSwap() {
    try {
      Compiled c = compileDoc(cyclicSwapDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      check("cyclic: top plus go plus enter-return is three blocks", blocks.size() == 3,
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
      check("cyclic: go block carries goto and fuel poll", loop != null,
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
        check("cyclic: backedge keeps the fuel safe-point poll", lastFuel >= 0,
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
        check("cyclic: three changing words written back", writebacks == 3,
            "writebacks=" + writebacks);
        check("cyclic: no ref writeback (outerR skipped)", astoresAfter == 0,
            "astores=" + astoresAfter);
      }
      // Execution: 70,000 even swaps return to (1, 2); the base answers
      // 1 + 2 + 3 = 6. Sequential stores without temporaries would clobber
      // the first step to (2, 2) and stick there, answering 2 + 2 + 3 = 7.
      Info entry = linkEntry(c, "runCyclic", 3,
          List.of("int", "lifted", "int"), List.of("int"));
      Object sentinel = ghcjvm.rts.Con.make(
          ghcjvm.rts.Info.constructor("M:Keep", 1, new byte[0]),
          new long[0], new Object[0]);
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(8, 2)) {
        check("cyclic: reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = 3L;
      f.w[1] = 70_000L;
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
      check("cyclic: loop runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      check("cyclic: loop yields on fuel exhaustion", yields >= 1, "yields=" + yields);
      check("cyclic: cyclic (b,a) swap answers 6", f.w[0] == 6L, "w0=" + f.w[0]);
      // Negative control: the sequential-clobber answer (b, b) = (2, 2)
      // would be 7, so 6 proves the shuffle used temporaries.
      long clobbered = 2L + 2L + 3L;
      check("cyclic: sequential clobber would answer 7, not 6", clobbered == 7L && f.w[0] != clobbered,
          "w0=" + f.w[0] + " clobbered=" + clobbered);
    } catch (Throwable t) {
      check("cyclic: swap module compiles and runs", false, t.toString());
    }
  }

  /**
   * Two mutually recursive local function values. Neither calls itself, so no
   * block may lower a self loop: the absence of fuel polls proves non-self
   * calls never jump to a self loop header, while the run proves the
   * trampoline still computes the exact parity.
   */
  private static Doc mutualLoopDoc() {
    Ident even = lid("even");
    Ident odd = lid("odd");
    Ident x = lid("x");
    Ident y = lid("y");
    Ident m = lid("m");
    Ident s = lid("s");
    Ident boxId = conIdent("Box2");
    Constructor box =
        new Constructor(boxId, null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
    App callOdd = new App(odd, List.of(new VarArg(m)));
    CaseE evenDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), callOdd)));
    CaseE evenBody = new CaseE(new App(x, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), evenDec)));
    Bind evenBind = localFun(even, List.of(odd),
        List.of(localBinder(x, List.of(Rep.INT))), List.of(Rep.INT), evenBody);
    App callEven = new App(even, List.of(new VarArg(m)));
    CaseE oddDec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(y), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(m, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), callEven)));
    CaseE oddBody = new CaseE(new App(y, List.of()),
        localBinder(s, List.of(Rep.INT)),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), oddDec)));
    Bind oddBind = localFun(odd, List.of(even),
        List.of(localBinder(y, List.of(Rep.INT))), List.of(Rep.INT), oddBody);
    Ident n = lid("n");
    Ident tmp = lid("pair");
    LetE driver = new LetE(false, false,
        List.of(new Bind(localBinder(tmp, List.of(Rep.LIFTED)),
            new ConRhs("none", boxId, List.of(new VarArg(even), new VarArg(odd)),
                List.of()))),
        new App(even, List.of(new VarArg(n))));
    LetE top = new LetE(false, true, List.of(evenBind, oddBind), driver);
    Bind run = fun(gid("runParity"),
        List.of(localBinder(n, List.of(Rep.INT))), List.of(Rep.INT), top);
    return doc(false, List.of(run), Map.of(boxId.key(), box));
  }

  private static void mutualLetRecNoSpuriousLoop() {
    try {
      Compiled c = compileDoc(mutualLoopDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      // The top entry plus the even and odd Pap blocks; no enter-return block
      // (every call is a tail Pap apply, nothing is entered).
      check("mutual: top plus even plus odd is three blocks", blocks.size() == 3,
          "blocks=" + blocks.size());
      long fuelPolls = 0;
      for (MethodModel b : blocks) {
        if (b.code().isEmpty()) {
          continue;
        }
        // Only backedge polls count: the W24 $jvmDirect speculation
        // prologue gate and the W27 transfer polls are forward-only fuel
        // traffic, not self-loop backedges (see hasBackedge).
        if (!hasBackedge(b)) {
          continue;
        }
        for (CodeElement el : b.code().get()) {
          if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
              && fi.field().name().stringValue().equals("fuel")) {
            fuelPolls++;
          }
        }
      }
      check("mutual: no block polls fuel (no self loops)", fuelPolls == 0,
          "fuelPolls=" + fuelPolls);
      Info entry = linkEntry(c, "runParity", 1, List.of("int"), List.of("int"));
      for (long arg : new long[] {20_000L, 19_999L}) {
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        if (!f.reserve(1, 1)) {
          check("mutual: reserve", false, f.faultMessage());
          return;
        }
        f.pushInfo(Stop.frame(1, 0));
        f.w[0] = arg;
        f.next = entry;
        int status = Dispatcher.run(f);
        check("mutual: parity runs to DONE for " + arg, status == Abi.DONE,
            "status=" + status + " fault=" + f.faultMessage());
        long want = arg % 2 == 0 ? 1L : 0L;
        check("mutual: parity of " + arg + " is " + want, f.w[0] == want,
            "w0=" + f.w[0]);
      }
    } catch (Throwable t) {
      check("mutual: module compiles and runs", false, t.toString());
    }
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

  /**
   * W20-2: three static user-FFI calls across the two scalar lanes: {@code
   * abs} (a single word argument with a word result) and {@code srand} (a
   * void result) link through {@code invokedynamic FfiDowncallBootstrap}
   * with the exact zero-box {@code (long)->long} type and an inline {@code
   * checkPostCall}; {@code difftime} (a {@code double} result rides the
   * long lane but is not a word) stays on the unboxed 2L plan overload.
   * Every probed symbol still declares its own module-level {@code
   * FFI_PLAN_<N>} field.
   */
  private static Doc ffiPlanDoc() {
    Ident tok = extToken("GHC", "voidTok");
    Ident x = lid("x");
    Op absOp = new Op("foreign", "abs", null, "ccall", "unsafe", "static", Boolean.TRUE);
    OpE absCall = new OpE(absOp, List.of(new VarArg(x), new VarArg(tok)),
        List.of(Rep.INT32), null);
    Bind absBind = fun(gid("callAbs"), List.of(localBinder(x, List.of(Rep.INT32))),
        List.of(Rep.INT32), absCall);
    Ident seed = lid("seed");
    Op srandOp = new Op("foreign", "srand", null, "ccall", "unsafe", "static", Boolean.TRUE);
    OpE srandCall = new OpE(srandOp, List.of(new VarArg(seed), new VarArg(tok)),
        List.of(), null);
    Bind srandBind = fun(gid("callSeed"), List.of(localBinder(seed, List.of(Rep.WORD32))),
        List.of(), srandCall);
    Ident end = lid("end");
    Ident start = lid("start");
    Op diffOp = new Op("foreign", "difftime", null, "ccall", "unsafe", "static", Boolean.TRUE);
    OpE diffCall = new OpE(diffOp,
        List.of(new VarArg(end), new VarArg(start), new VarArg(tok)),
        List.of(Rep.DOUBLE), null);
    Bind diffBind = fun(gid("callDiff"),
        List.of(localBinder(end, List.of(Rep.INT64)),
            localBinder(start, List.of(Rep.INT64))),
        List.of(Rep.DOUBLE), diffCall);
    Map<String, External> externals = Map.of(tok.key(),
        new External(tok, 0, "", "", List.of(), false));
    return new Doc("u", "M", List.of(),
        List.of(new BindGroup(false, List.of(absBind, srandBind, diffBind))), Map.of(),
        Map.of(), externals, new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static long runWordFun(Compiled c, String name, List<String> argReps,
      List<String> resultReps, long[] words) throws Exception {
    Info entry = linkEntry(c, name, words.length, argReps, resultReps);
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(words.length, 1)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    System.arraycopy(words, 0, f.w, 0, words.length);
    f.next = entry;
    int status = Dispatcher.run(f);
    if (status != Abi.DONE) {
      throw new IllegalStateException(
          name + " status=" + status + " fault=" + f.faultMessage());
    }
    return f.w[0];
  }

  private static void ffiPlanPreResolved() {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Compiled c = compileDoc(ffiPlanDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      for (String field : List.of("FFI_PLAN_0", "FFI_PLAN_1", "FFI_PLAN_2")) {
        check("ffiplan: module declares " + field, declaresField(cm, field),
            "no " + field + " field");
      }
      long planLoads = 0;
      boolean sawBoxed = false;
      boolean sawLegacy = false;
      boolean saw2L = false;
      boolean sawPostCall = false;
      int indy1L = 0;
      for (MethodModel m : blockMethods(cm)) {
        if (m.code().isEmpty()) {
          continue;
        }
        for (CodeElement el : m.code().get()) {
          if (el instanceof FieldInstruction fi
              && (fi.opcode() == Opcode.GETSTATIC || fi.opcode() == Opcode.PUTSTATIC)
              && fi.field().name().stringValue().startsWith("FFI_PLAN_")) {
            planLoads++;
          }
          if (el instanceof InvokeInstruction ii
              && ii.method().owner().asInternalName().equals("ghcjvm/rts/MallocOps")) {
            String name = ii.method().name().stringValue();
            if (name.equals("invokeForeignPlan")) {
              sawBoxed = true;
            }
            if (name.equals("invokeForeignPlan2L")) {
              saw2L = true;
            }
            if (name.equals("invokeForeign")) {
              sawLegacy = true;
            }
            if (name.equals("checkPostCall")) {
              sawPostCall = true;
            }
          }
          if (el instanceof InvokeDynamicInstruction indy
              && indy.bootstrapMethod() != null
              && indy.bootstrapMethod().owner().equals(
                  java.lang.constant.ClassDesc.of("ghcjvm.rts.FfiDowncallBootstrap"))
              && indy.bootstrapMethod().methodName().equals("bootstrapPlan1")
              && indy.type().stringValue().equals("(J)J")) {
            indy1L++;
          }
        }
      }
      // Only the double-lane call still loads a cached plan field; the
      // scalar calls link through indy sites and need no field at runtime.
      check("ffiplan: plan lane still loads its cached plan field", planLoads >= 1,
          "planLoads=" + planLoads);
      check("ffiplan: scalar calls link zero-box indy sites", indy1L >= 2,
          "indy1L=" + indy1L);
      check("ffiplan: void call keeps the inline post-call poll, not the boxed call",
          !sawBoxed && sawPostCall, "boxed=" + sawBoxed + " postCall=" + sawPostCall);
      check("ffiplan: single-word call links the zero-box indy site", indy1L >= 1,
          "no bootstrapPlan1 (J)J site");
      check("ffiplan: two-word double call uses the unboxed two-arg overload", saw2L,
          "no invokeForeignPlan2L");
      check("ffiplan: no legacy per-call lookup on the plan paths", !sawLegacy,
          "legacy invokeForeign emitted");
      // Execution through the production linker (which also proves the
      // <clinit>-free class passes Loader.check) and dispatcher.
      check("ffiplan: abs of -12345 is 12345",
          runWordFun(c, "callAbs", List.of("int32"), List.of("int32"),
              new long[] {-12345L}) == 12345L,
          "abs mismatch");
      // A throw here fails the whole check via the catch below, so reaching
      // the next line proves the void call ran clean to DONE.
      runWordFun(c, "callSeed", List.of("word32"), List.of(), new long[] {42L});
      check("ffiplan: srand void call runs to DONE", true, "srand threw");
      check("ffiplan: difftime of 100 and 30 is 70",
          runWordFun(c, "callDiff", List.of("int64", "int64"), List.of("double"),
              new long[] {100L, 30L}) == Double.doubleToLongBits(70.0),
          "difftime mismatch");
    } catch (Throwable t) {
      check("ffiplan: plan module compiles and runs", false, t.toString());
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
  }

  /**
   * A W3-shape constructor (W21-1: three words allocate flat, zero arrays).
   * No lane array is allocated per construction at all.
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

  /**
   * An N-shape constructor (five words) with an empty refs lane. The empty
   * lane loads the shared module array; no empty array is allocated per
   * construction.
   */
  private static Doc quintDoc() {
    Ident conId = conIdent("T5");
    Constructor t5 = new Constructor(conId, null, 0, 5,
        List.of(Rep.INT, Rep.INT, Rep.INT, Rep.INT, Rep.INT), null);
    Ident a = lid("a");
    Ident b = lid("b");
    Ident c = lid("c");
    Ident d = lid("d");
    Ident e = lid("e");
    Bind mk = fun(gid("mk5"),
        List.of(localBinder(a, List.of(Rep.INT)), localBinder(b, List.of(Rep.INT)),
            localBinder(c, List.of(Rep.INT)), localBinder(d, List.of(Rep.INT)),
            localBinder(e, List.of(Rep.INT))),
        List.of(Rep.LIFTED),
        new ConE(conId,
            List.of(new VarArg(a), new VarArg(b), new VarArg(c), new VarArg(d),
                new VarArg(e)),
            List.of()));
    return doc(false, List.of(mk), Map.of(conId.key(), t5));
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
      // W21-1: the (3,0) triple is a flat W3 now, so neither lane allocates.
      check("empty: W3 triple allocates no words array", newArrays == 0,
          "newarray=" + newArrays);
      check("empty: W3 triple allocates no refs array", anewArrays == 0,
          "anewarray=" + anewArrays);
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
      boolean isW3 = f.r[0] instanceof ghcjvm.rts.Con.W3 w3
          && w3.word(0) == 7L && w3.word(1) == 8L && w3.word(2) == 9L;
      check("empty: triple constructor returns a W3 with its words", isW3,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("empty: triple module compiles and runs", false, t.toString());
    }
    try {
      Compiled c = compileDoc(quintDoc());
      ClassModel cm = ClassFile.of().parse(c.bytes());
      List<MethodModel> blocks = blockMethods(cm);
      check("empty: quint allocates in one block", blocks.size() == 1,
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
      // Execution: applying the constructor still builds the value.
      Info entry = linkEntry(c, "mk5", 5, List.of("int", "int", "int", "int", "int"),
          List.of("lifted"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(5, 1)) {
        check("empty: quint reserve", false, f.faultMessage());
        return;
      }
      f.pushInfo(Stop.frame(0, 1));
      f.w[0] = 7L;
      f.w[1] = 8L;
      f.w[2] = 9L;
      f.w[3] = 10L;
      f.w[4] = 11L;
      f.next = entry;
      int status = Dispatcher.run(f);
      check("empty: quint constructor runs to DONE", status == Abi.DONE,
          "status=" + status + " fault=" + f.faultMessage());
      boolean isConN = f.r[0] instanceof ghcjvm.rts.Con.ConN nn
          && nn.word(0) == 7L && nn.word(4) == 11L;
      check("empty: quint constructor returns a ConN with its words", isConN,
          "r0=" + f.r[0]);
    } catch (Throwable t) {
      check("empty: quint module compiles and runs", false, t.toString());
    }
  }

  /**
   * An undersaturated application capturing two words. The small capture
   * builds through the flat {@code Pap.ofW2} overload with no array fill;
   * the hoisted argReps template still loads from the module instance once.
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
      String block = bodyMethod(cm, "b" + label);
      long wordsLoads = countGetfield(cm, block, "words");
      long refsLoads = countGetfield(cm, block, "refs");
      long argRepsLoads = countGetfield(cm, block, "argReps");
      check("pap: flat capture builds through Pap.ofW2",
          hasInvoke(cm, block, "ghcjvm/rts/Pap", "ofW2"), "no ofW2");
      check("pap: flat capture avoids unsafeSharingEnv",
          !hasInvoke(cm, block, "ghcjvm/rts/Pap", "unsafeSharingEnv"), "legacy present");
      check("pap: flat capture avoids seal",
          !hasInvoke(cm, block, "ghcjvm/rts/Pap", "seal"), "seal present");
      check("pap: flat capture needs no Pap.words field read", wordsLoads == 0,
          "loads=" + wordsLoads);
      // Wave 10-4: the argReps lane arrives pre-populated from the hoisted
      // module template, so no per-construction Pap.argReps() accessor or
      // bastore remains; the template itself loads from the instance once.
      check("pap: Pap argReps needs no per-construction field read", argRepsLoads == 0,
          "loads=" + argRepsLoads);
      long templateLoads = countGetfield(cm, block, "papRepTemplates");
      check("pap: argReps template loads from the module instance", templateLoads >= 1,
          "loads=" + templateLoads);
      long descriptorCalls = countPapDescriptorCalls(cm, block);
      check("pap: no per-call Pap.descriptor lookup", descriptorCalls == 0,
          "calls=" + descriptorCalls);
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
            p.wordCount() == 2 && p.wordAt(0) == 1L && p.wordAt(1) == 2L,
            "count=" + p.wordCount());
      }
    } catch (Throwable t) {
      check("pap: undersat module compiles and runs", false, t.toString());
    }
  }
}
