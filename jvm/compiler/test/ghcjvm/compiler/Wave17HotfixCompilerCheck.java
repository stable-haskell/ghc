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
import ghcjvm.compiler.Jstg.LetE;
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
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.NewObjectInstruction;
import java.lang.classfile.instruction.StoreInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 17 hotfix 2 check (TODO line 68): phase-ordering, budget/join/EA
 * guards, and {@code $pureRec}/self-tail preemption for
 * {@link RegionEscapeLowering} and {@link SccSupermethodLowering}.
 *
 * <ul>
 *   <li>Test 1: mutual and self-recursive {@code $pureRec} SCCs (a
 *   tak-style self recursion and a 2-function pure scalar SCC) keep their
 *   {@code $pureRec} workers and are NOT swallowed into {@code scc$}.
 *   Exact results, with the worker on the hot path.</li>
 *   <li>Test 2: an admitted allocating 2-function SCC keeps direct
 *   intra-arm {@code goto} on self-tail calls {@code f_i -> f_i} (zero
 *   state store, zero {@code tableswitch} dispatch) while cross-member
 *   {@code f_i -> f_j} transitions route through the dispatch head, with
 *   exact fuel-yield suspension parity across the kill switch.</li>
 *   <li>Test 3: document-level {@link RegionEscapeLowering} runs before the
 *   purity/SCC/budget pre-passes: {@code $direct} emission is preserved on
 *   callers with local closures and joins, a divergent multi-join group
 *   keeps its shared state machine (no partial scalarization), and
 *   {@code Con.boxInt} C2 escape-analysis emission is preserved
 *   ({@link Wave16ConBoxEscapeCheck} stays green).</li>
 * </ul>
 */
public final class Wave17HotfixCompilerCheck {
  private Wave17HotfixCompilerCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  public static int run() {
    FAILURES.clear();
    try {
      pureRecPreemption();
    } catch (Throwable t) {
      check("whf: pureRec preemption runs", false, String.valueOf(t));
    }
    try {
      sccSelfLoop();
    } catch (Throwable t) {
      check("whf: scc self-loop runs", false, String.valueOf(t));
    }
    try {
      regionOrdering();
    } catch (Throwable t) {
      check("whf: region ordering runs", false, String.valueOf(t));
    }
    try {
      int n = Wave16ConBoxEscapeCheck.run();
      check("whf: Wave16ConBoxEscapeCheck stays green", n == 0, "failures=" + n);
    } catch (Throwable t) {
      check("whf: Wave16ConBoxEscapeCheck runs", false, String.valueOf(t));
    }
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

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> WORD = List.of(Rep.WORD);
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("whf: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("whf: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private record RunResult(Fiber fiber, int yields, int status) {}

  private static RunResult runToDone(Fiber f) {
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunResult(f, yields, status);
  }

  private static Fiber freshFiber(long fuel) throws Exception {
    Fiber f = new Fiber(fuel, 1 << 20, false);
    f.yieldToScheduler = true;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    return f;
  }

  private static RunResult runEntry(Compiled c, String module, String entry,
      List<String> argReps, List<String> resultReps, long[] words, long fuel) throws Exception {
    Fiber f = freshFiber(fuel);
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int k = 0; k < words.length; k++) {
      f.w[k] = words[k];
    }
    f.next = linkEntry(c, module, entry, argReps.size(), argReps, resultReps);
    return runToDone(f);
  }

  // ------------------------------------------------------- classfile inspection

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static List<MethodModel> methodsOf(byte[] bytes) throws Exception {
    return new ArrayList<>(ClassFile.of().parse(bytes).methods());
  }

  private static List<MethodModel> sccMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      if (m.methodName().stringValue().startsWith("scc$")) {
        out.add(m);
      }
    }
    return out;
  }

  private static List<MethodModel> pureRecMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      if (m.methodName().stringValue().contains("$pureRec")) {
        out.add(m);
      }
    }
    return out;
  }

  private static List<MethodModel> directMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      if (m.methodName().stringValue().endsWith("$direct")) {
        out.add(m);
      }
    }
    return out;
  }

  private static int tableSwitchCount(MethodModel m) {
    int n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof TableSwitchInstruction) {
        n++;
      }
    }
    return n;
  }

  /**
   * Stores to JVM local slot 2 inside an {@code scc$} method. Slot 2 is the
   * union state word by construction; only a cross-member
   * {@code sccTransition} stores it (the state constant is never an
   * identity move). A direct intra-arm self-loop never touches it.
   */
  private static int stateSlotStores(MethodModel m) {
    int n = 0;
    for (CodeElement el : codeOf(m)) {
      if (el instanceof StoreInstruction st && st.slot() == 2) {
        n++;
      }
    }
    return n;
  }

  /**
   * Partition the {@code GOTO}s of one method by target: those whose target
   * label is bound after the first {@code TABLESWITCH} (intra-arm loops)
   * versus at or before it (the dispatch head). Returns
   * {@code [postSwitch, preSwitch]}. Labels that never appear as binding
   * elements are reported as unknown.
   */
  private record GotoTargets(int postSwitch, int preSwitch, int unknown) {}

  private static GotoTargets gotoTargets(MethodModel m) {
    List<CodeElement> els = codeOf(m);
    int tsIdx = -1;
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof TableSwitchInstruction) {
        tsIdx = i;
        break;
      }
    }
    if (tsIdx < 0) {
      return new GotoTargets(0, 0, 0);
    }
    IdentityHashMap<Label, Integer> boundAt = new IdentityHashMap<>();
    for (int i = 0; i < els.size(); i++) {
      if (els.get(i) instanceof Label l) {
        boundAt.putIfAbsent(l, i);
      }
    }
    int post = 0;
    int pre = 0;
    int unknown = 0;
    for (CodeElement el : els) {
      if (el instanceof BranchInstruction br && br.opcode() == Opcode.GOTO) {
        Integer at = boundAt.get(br.target());
        if (at == null) {
          unknown++;
        } else if (at > tsIdx) {
          post++;
        } else {
          pre++;
        }
      }
    }
    return new GotoTargets(post, pre, unknown);
  }

  /**
   * Heap {@code Con} materializations in the whole class: one allocation
   * site emits one {@code new}; a {@code Con.boxInt}/{@code boxChar}
   * helper call also counts (it is the non-scalar-replaceable seam).
   */
  private static int conAllocs(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : methodsOf(bytes)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof NewObjectInstruction ni
            && ni.className().asInternalName().startsWith("ghcjvm/rts/Con$")) {
          n++;
        } else if (el instanceof InvokeInstruction inv) {
          String owner = inv.method().owner().asInternalName();
          String name = inv.method().name().stringValue();
          if (owner.equals("ghcjvm/rts/Con")
              && (name.equals("boxInt") || name.equals("boxChar"))) {
            n++;
          }
        }
      }
    }
    return n;
  }

  /** W21-1 escape-aware seam sites ({@code Con.boxIntW1} invokes). */
  private static int boxIntW1Calls(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : methodsOf(bytes)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && inv.method().name().stringValue().equals("boxIntW1")) {
          n++;
        }
      }
    }
    return n;
  }

  /** Fresh {@code new Con.W1} allocations in bytecode (direct leg). */
  private static int freshConW1(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : methodsOf(bytes)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof NewObjectInstruction ni
            && ni.className().asInternalName().equals("ghcjvm/rts/Con$W1")) {
          n++;
        }
      }
    }
    return n;
  }

  /** Whether the uncached {@code Con.boxInt} seam is used. */
  private static boolean hasBoxInt(byte[] bytes) throws Exception {
    for (MethodModel m : methodsOf(bytes)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Con")
            && inv.method().name().stringValue().equals("boxInt")) {
          return true;
        }
      }
    }
    return false;
  }

  // ------------------------------------------------- Test 1: $pureRec preemption

  /** tak(12,8,4) reference. */
  private static long takRef(long x, long y, long z) {
    if (x <= y) {
      return y;
    }
    return takRef(takRef(x - 1, y, z), takRef(y - 1, z, x), takRef(z - 1, x, y));
  }

  private static Bind takBind(String module) {
    Ident tak = gid("u", module, "whfTak");
    Ident x = lid("whfx");
    Ident y = lid("whfy");
    Ident z = lid("whfz");
    Ident t = lid("whft");
    Ident x1 = lid("whfx1");
    Ident y1 = lid("whfy1");
    Ident z1 = lid("whfz1");
    Ident a = lid("whfa");
    Ident b = lid("whfb");
    Ident c = lid("whfc");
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
    return new Bind(topBinder(tak, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(x, INT), localBinder(y, INT), localBinder(z, INT)), body, INT,
            false));
  }

  /** Tail-mutual pure pair over {@code Int#}. */
  private static List<Bind> evenOddBinds(String module) {
    Ident even = gid("u", module, "whfEven");
    Ident odd = gid("u", module, "whfOdd");
    Ident n = lid("whfen");
    Ident m = lid("whfom");
    Ident n1 = lid("whfen1");
    Ident m1 = lid("whfom1");
    Expr evenBody = new CaseE(new App(n, List.of()),
        localBinder(lid("whfet"), INT), new AltType("prim", 0, null, Rep.INT),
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
        localBinder(lid("whfot"), INT), new AltType("prim", 0, null, Rep.INT),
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

  /** Entry driver calling {@code target} with raw words, returning the word result. */
  private static Bind goWord(String module, String goName, String target, int arity) {
    Ident go = gid("u", module, goName);
    Ident tgt = gid("u", module, target);
    List<Binder> bs = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < arity; i++) {
      Ident v = lid("whfgo" + goName + i);
      bs.add(localBinder(v, INT));
      args.add(new VarArg(v));
    }
    Ident r = lid("whfgo" + goName + "r");
    Expr body = new CaseE(new App(tgt, args),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(r, List.of()))));
    return fun(go, bs, INT, body);
  }

  private static void pureRecPreemption() throws Exception {
    // Self-recursive tak-style SCC: single function, so never an SCC plan by
    // size, but it must keep its $pureRec worker (no scc$ anywhere).
    List<Bind> takBinds = new ArrayList<>();
    takBinds.add(takBind("WHF1"));
    takBinds.add(goWord("WHF1", "whfGoTak", "whfTak", 3));
    Compiled tak = compileDoc(docOf("WHF1", takBinds, true, Map.of()));
    checkLoader(tak, "whf tak module");
    check("whf: tak emits no scc$ method", sccMethods(tak.bytes()).isEmpty(),
        "found " + sccMethods(tak.bytes()).size());
    check("whf: tak keeps one $pureRec worker",
        pureRecMethods(tak.bytes()).size() == 1,
        "n=" + pureRecMethods(tak.bytes()).size());
    RunResult rtak = runEntry(tak, "WHF1", "whfGoTak",
        List.of("int", "int", "int"), List.of("int"), new long[] {12L, 8L, 4L},
        Abi.DEFAULT_FUEL);
    check("whf: tak run reaches DONE", rtak.status() == Abi.DONE, "st=" + rtak.status());
    check("whf: tak(12,8,4) is exact", rtak.fiber().w[0] == takRef(12L, 8L, 4L),
        "w0=" + rtak.fiber().w[0]);
    // Mutual pure scalar SCC: the exact shape SccSupermethodLowering would
    // otherwise swallow (2 members, uniform scalar lanes, mutual tails).
    List<Bind> eoBinds = new ArrayList<>(evenOddBinds("WHF2"));
    eoBinds.add(goWord("WHF2", "whfGoEven", "whfEven", 1));
    Compiled eo = compileDoc(docOf("WHF2", eoBinds, true, Map.of()));
    checkLoader(eo, "whf even/odd module");
    check("whf: pure mutual SCC emits no scc$ method", sccMethods(eo.bytes()).isEmpty(),
        "found " + sccMethods(eo.bytes()).size());
    check("whf: pure mutual SCC keeps two $pureRec workers",
        pureRecMethods(eo.bytes()).size() == 2,
        "n=" + pureRecMethods(eo.bytes()).size());
    RunResult reo = runEntry(eo, "WHF2", "whfGoEven",
        List.of("int"), List.of("int"), new long[] {20L}, Abi.DEFAULT_FUEL);
    check("whf: even/odd run reaches DONE", reo.status() == Abi.DONE, "st=" + reo.status());
    check("whf: even(20) is exact", reo.fiber().w[0] == 1L, "w0=" + reo.fiber().w[0]);
  }

  // ------------------------------------------------- Test 2: scc self-loop goto

  private static OpE varLitOp(String op, Ident a, String lit) {
    return new OpE(primop(op), List.of(new VarArg(a), new LitArg(intLit(lit))), INT, null);
  }

  private static CaseE primCase(Expr scrut, Ident binder, Alt... alts) {
    return new CaseE(scrut, localBinder(binder, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(alts));
  }

  private static Alt litAlt(String lit, Expr rhs) {
    return new Alt("lit", null, intLit(lit), List.of(), rhs);
  }

  private static Alt defaultAlt(Expr rhs) {
    return new Alt("default", null, null, List.of(), rhs);
  }

  private static CaseE ifOne(Expr test, Ident binder, Expr whenOne, Expr whenOther) {
    return primCase(test, binder, litAlt("1", whenOne), defaultAlt(whenOther));
  }

  private static Constructor boxCtor(String module) {
    return new Constructor(conIdent("u", module, "WHFBox"), null, 1, 1, INT, null);
  }

  /**
   * Allocating 2-function SCC where every member has both a self-tail and a
   * cross-tail: {@code f} self-loops on odd {@code n} and crosses to
   * {@code g} on even {@code n} (and dually), allocating a {@code Box} at
   * the base so {@code $pureRec} cannot apply.
   */
  private static Doc selfCrossDoc(String module) {
    Ident box = conIdent("u", module, "WHFBox");
    Ident f = gid("u", module, "whfF");
    Ident g = gid("u", module, "whfG");
    Ident go = gid("u", module, "whfGoSC");
    Ident n = lid("whfsn");
    Ident acc = lid("whfsacc");
    Ident t0 = lid("whfst0");
    Ident ob = lid("whfsob");
    Ident t1 = lid("whfst1");
    Ident nm = lid("whfsnm");
    Ident ap = lid("whfsap");
    Ident m = lid("whfsm");
    Ident v = lid("whfsv");
    Ident w = lid("whfsw");
    java.util.function.BiFunction<Ident, Ident, Expr> member =
        (self, other) -> ifOne(varLitOp("==#", n, "0"), t0,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            primCase(varLitOp("andI#", n, "1"), ob,
                defaultAlt(ifOne(varLitOp("==#", ob, "1"), t1,
                    new App(self, List.of(new VarArg(nm), new VarArg(ap))),
                    new App(other, List.of(new VarArg(nm), new VarArg(ap)))))));
    // NOTE: decrement binders wrap the member step, so the step references
    // already-bound case binders.
    java.util.function.BiFunction<Ident, Ident, Expr> bodyOf =
        (self, other) -> primCase(varLitOp("-#", n, "1"), nm,
            defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
                defaultAlt(member.apply(self, other)))));
    Bind fBind = fun(f, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        bodyOf.apply(f, g));
    Ident ga = lid("whfsga");
    Bind gBind = fun(g, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), lid("whfsgt0"),
            primCase(varLitOp("+#", acc, "100"), ga,
                defaultAlt(new ConE(box, List.of(new VarArg(ga)), List.of(INT)))),
            bodyOf.apply(g, f)));
    Bind goBind = fun(go, List.of(localBinder(m, INT)), INT,
        new CaseE(new App(f, List.of(new VarArg(m), new LitArg(intLit("0")))),
            localBinder(w, LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", box, null, List.of(localBinder(v, INT)),
                new App(v, List.of())))));
    Map<String, Constructor> ctors = Map.of(box.key(), boxCtor(module));
    return new Doc("u", module, List.of(),
        List.of(new BindGroup(true, List.of(fBind, gBind)),
            new BindGroup(false, List.of(goBind))),
        ctors, Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static long oracleFG(long m) {
    // f(n,acc): n==0 -> acc; odd -> f(n-1,acc+1); even -> g(n-1,acc+1).
    // g(n,acc): n==0 -> acc+100; odd -> g(n-1,acc+1); even -> f(n-1,acc+1).
    boolean inF = true;
    long n = m;
    long acc = 0;
    while (true) {
      if (n == 0) {
        return inF ? acc : acc + 100;
      }
      boolean odd = (n & 1) == 1;
      n--;
      acc++;
      if (inF && !odd) {
        inF = false;
      } else if (!inF && !odd) {
        inF = true;
      }
    }
  }

  /**
   * Compile with the SCC switch forced, isolating the {@code scc$} path
   * from W24 {@code $jvmDirect} preemption: small (≤6-formal) SCC members
   * now take per-member speculative workers first ("never swallow a
   * {@code $jvmDirect} function into {@code scc$}"), so under default
   * flags no {@code scc$} method forms for these fixtures. Pinning
   * {@code ghcjvm.codegen.jvmDirect=false} here exercises the live
   * {@code scc$} path in every shape and runtime leg below; the default-flag
   * preemption itself is pinned once in {@link #sccSelfLoop} and in the
   * foundation triad.
   */
  private static Compiled compileWithScc(Doc doc, boolean enabled) throws Exception {
    String key = "ghcjvm.sccSupermethod";
    String prev = System.getProperty(key);
    String jdKey = "ghcjvm.codegen.jvmDirect";
    String jdPrev = System.getProperty(jdKey);
    System.setProperty(key, enabled ? "true" : "false");
    System.setProperty(jdKey, "false");
    try {
      return compileDoc(doc);
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
      if (jdPrev == null) {
        System.clearProperty(jdKey);
      } else {
        System.setProperty(jdKey, jdPrev);
      }
    }
  }

  private static Compiled compileWithRegion(Doc doc, boolean enabled) throws Exception {
    String key = "ghcjvm.regionEscape";
    String prev = System.getProperty(key);
    System.setProperty(key, enabled ? "true" : "false");
    try {
      return compileDoc(doc);
    } finally {
      if (prev == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, prev);
      }
    }
  }

  private static List<String> directNames(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      String name = m.methodName().stringValue();
      if (name.endsWith("$direct")) {
        out.add(name);
      }
    }
    out.sort(String::compareTo);
    return out;
  }

  /** True when some method contains a TABLESWITCH spanning exactly [low, high]. */
  private static boolean hasTableSwitchSpan(byte[] bytes, int low, int high) throws Exception {
    for (MethodModel m : methodsOf(bytes)) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof TableSwitchInstruction ts
            && ts.lowValue() == low && ts.highValue() == high) {
          return true;
        }
      }
    }
    return false;
  }

  private static void sccSelfLoop() throws Exception {
    String module = "WHF3";
    Compiled on = compileWithScc(selfCrossDoc(module), true);
    Compiled off = compileWithScc(selfCrossDoc(module), false);
    checkLoader(on, "whf self-cross enabled module");
    checkLoader(off, "whf self-cross disabled module");
    List<MethodModel> sccs = sccMethods(on.bytes());
    check("whf: self-cross SCC emits one scc$ method", sccs.size() == 1,
        "found " + sccs.size());
    check("whf: disabled mode emits no scc$ method", sccMethods(off.bytes()).isEmpty(),
        "found " + sccMethods(off.bytes()).size());
    if (!sccs.isEmpty()) {
      MethodModel scc = sccs.get(0);
      check("whf: scc$ keeps the tableswitch dispatch", tableSwitchCount(scc) >= 1,
          "switches=" + tableSwitchCount(scc));
      // Two cross-member transitions (f->g, g->f) store the state word;
      // the two self-loops (f->f, g->g) must not: direct intra-arm gotos.
      check("whf: only cross transitions store the state word",
          stateSlotStores(scc) == 2, "stores=" + stateSlotStores(scc));
      GotoTargets gt = gotoTargets(scc);
      System.out.println(
          "whf: scc$ goto targets post=" + gt.postSwitch() + " pre=" + gt.preSwitch()
              + " unknown=" + gt.unknown());
      check("whf: goto targets resolve through labels", gt.unknown() == 0,
          "unknown=" + gt.unknown());
      check("whf: self-loops goto intra-arm labels", gt.postSwitch() >= 2,
          "post=" + gt.postSwitch());
      check("whf: cross transitions goto the dispatch head", gt.preSwitch() >= 1,
          "pre=" + gt.preSwitch());
    }
    long oracle = oracleFG(10L);
    RunResult ron = runEntry(on, module, "whfGoSC",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    RunResult roff = runEntry(off, module, "whfGoSC",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: enabled run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status());
    check("whf: self-cross result is exact", ron.fiber().w[0] == oracle,
        "w0=" + ron.fiber().w[0] + " oracle=" + oracle);
    check("whf: self-cross parity across the kill switch",
        ron.fiber().w[0] == roff.fiber().w[0],
        "on=" + ron.fiber().w[0] + " off=" + roff.fiber().w[0]);
    // Fuel-yield suspension parity: tiny quantum forces many yields with
    // live union slots on both self and cross transitions.
    long bigOracle = oracleFG(10_000L);
    RunResult yon = runEntry(on, module, "whfGoSC",
        List.of("int"), List.of("int"), new long[] {10_000L}, 64L);
    RunResult yoff = runEntry(off, module, "whfGoSC",
        List.of("int"), List.of("int"), new long[] {10_000L}, 64L);
    check("whf: low-fuel enabled run reaches DONE", yon.status() == Abi.DONE,
        "st=" + yon.status());
    check("whf: low-fuel run suspends and resumes", yon.yields() >= 1,
        "yields=" + yon.yields());
    check("whf: low-fuel result is exact", yon.fiber().w[0] == bigOracle,
        "w0=" + yon.fiber().w[0] + " oracle=" + bigOracle);
    check("whf: low-fuel parity across the kill switch",
        yon.fiber().w[0] == yoff.fiber().w[0],
        "on=" + yon.fiber().w[0] + " off=" + yoff.fiber().w[0]);
    // W24 division of labor under default flags: small SCC members take
    // per-member $jvmDirect workers first, so no scc$ method forms even
    // with the supermethod switch on. The preempted module stays exact
    // and matches the isolated scc$ path above.
    Compiled jd = compileDoc(selfCrossDoc(module));
    checkLoader(jd, "whf self-cross default-flags module");
    check("whf: default flags preempt scc$ for $jvmDirect",
        sccMethods(jd.bytes()).isEmpty(), "scc$ emitted");
    boolean hasJvmDirect = false;
    for (MethodModel mm : methodsOf(jd.bytes())) {
      if (mm.methodName().stringValue().contains("$jvmDirect")) {
        hasJvmDirect = true;
      }
    }
    check("whf: default flags emit $jvmDirect workers", hasJvmDirect, "none");
    RunResult rjd = runEntry(jd, module, "whfGoSC",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: preempted run reaches DONE", rjd.status() == Abi.DONE,
        "st=" + rjd.status());
    check("whf: preempted run matches the scc$ path",
        rjd.fiber().w[0] == oracle, "w0=" + rjd.fiber().w[0]);
  }

  // ------------------------------------------------- Test 3: region ordering

  /**
   * Caller with a local closure in scope making a non-tail call: the
   * binder-free helper inlines (zero added locals) while {@code $direct}
   * admission stays identical with the rewrite on or off.
   */
  private static Doc directCallerDoc(String module) {
    Ident add2 = gid("u", module, "whfAdd2");
    Ident go = gid("u", module, "whfGoDC");
    Ident a = lid("whfdca");
    Ident b = lid("whfdcb");
    Ident n = lid("whfdcn");
    Ident h = lid("whfdch");
    Ident x = lid("whfdcx");
    Ident t1 = lid("whfdct1");
    Ident t2 = lid("whfdct2");
    Ident r = lid("whfdcr");
    Bind add2Bind = fun(add2, List.of(localBinder(a, INT), localBinder(b, INT)), INT,
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null));
    Bind hBind = new Bind(localBinder(h, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)),
            new OpE(primop("+#"), List.of(new VarArg(x), new LitArg(intLit("1"))), INT, null),
            INT, false));
    // A-normal calls of h sit directly in scrutinee position (never under
    // a nested closure), so the helper is inlining-eligible.
    Expr goBody = new LetE(false, false, List.of(hBind),
        new CaseE(new App(h, List.of(new VarArg(n))),
            localBinder(t1, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new CaseE(new App(h, List.of(new VarArg(n))),
                    localBinder(t2, INT), new AltType("prim", 0, null, Rep.INT),
                    List.of(new Alt("default", null, null, List.of(),
                        new CaseE(
                            new App(add2, List.of(new VarArg(t1), new VarArg(t2))),
                            localBinder(r, INT),
                            new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new OpE(primop("+#"),
                                    List.of(new VarArg(r), new VarArg(n)), INT, null)))))))))));
    Bind goBind = fun(go, List.of(localBinder(n, INT)), INT, goBody);
    return docOf(module, List.of(add2Bind, goBind), false, Map.of());
  }

  /**
   * Binder-heavy helper: {@code k(x) = case x-#1 of t -> t+#2} adds one
   * fresh binder when inlined. Called in scrutinee position it must NOT
   * inline (the duplicated binder would bloat the live continuation);
   * called in tail position it inlines freely.
   */
  private static Doc scrutineeCallDoc(String module, boolean tailCall) {
    Ident k = lid("whfks");
    Ident go = gid("u", module, tailCall ? "whfGoKT" : "whfGoKS");
    Ident x = lid("whfkx");
    Ident t = lid("whfkt");
    Ident n = lid("whfkn");
    Ident r = lid("whfkr");
    Bind kBind = new Bind(localBinder(k, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)),
            new CaseE(new OpE(primop("-#"), List.of(new VarArg(x), new LitArg(intLit("1"))),
                INT, null),
                localBinder(t, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new OpE(primop("+#"), List.of(new VarArg(t), new LitArg(intLit("2"))),
                        INT, null)))),
            INT, false));
    Expr call = new App(k, List.of(new VarArg(n)));
    Expr tail = tailCall ? call
        : new CaseE(call, localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new OpE(primop("+#"), List.of(new VarArg(r), new LitArg(intLit("1"))),
                    INT, null))));
    // k is a LOCAL closure (bound by the let's group), so the rewrite
    // pipeline (and its slot/frame guard) actually applies to it. A
    // top-level binding would never be inlining-eligible.
    Expr goBody = new LetE(false, false, List.of(kBind), tail);
    return docOf(module,
        List.of(fun(go, List.of(localBinder(n, INT)), INT, goBody)), false, Map.of());
  }

  private static void directCallBudget() throws Exception {
    RegionEscapeLowering.drainStats();
    Compiled on = compileWithRegion(directCallerDoc("WHF4"), true);
    RegionEscapeLowering.Stats onStats = RegionEscapeLowering.drainStats();
    checkLoader(on, "whf direct-caller enabled module");
    Compiled off = compileWithRegion(directCallerDoc("WHF4"), false);
    checkLoader(off, "whf direct-caller disabled module");
    check("whf: local helper inlines with the rewrite on",
        onStats.inlinedClosures() >= 1, String.valueOf(onStats));
    // The rewrite inlines the local helper, so exactly its $direct twin
    // disappears with the block; every surviving entry keeps its $direct
    // twin in both modes (the old blind equality failed once small local
    // closures gained $direct twins of their own).
    List<String> onDirects = directNames(on.bytes());
    List<String> offDirects = directNames(off.bytes());
    check("whf: rewrite only removes the inlined helper $direct",
        offDirects.containsAll(onDirects) && offDirects.size() == onDirects.size() + 1,
        "on=" + onDirects + " off=" + offDirects);
    check("whf: caller and callee keep $direct",
        directNames(on.bytes()).size() >= 2, String.valueOf(directNames(on.bytes())));
    RunResult ron = runEntry(on, "WHF4", "whfGoDC",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    RunResult roff = runEntry(off, "WHF4", "whfGoDC",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: direct-caller run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status());
    check("whf: direct-caller result is exact", ron.fiber().w[0] == 32L,
        "w0=" + ron.fiber().w[0]);
    check("whf: direct-caller parity across the kill switch",
        ron.fiber().w[0] == roff.fiber().w[0],
        "on=" + ron.fiber().w[0] + " off=" + roff.fiber().w[0]);
    // Guard pin: the binder-heavy helper must not inline into a scrutinee.
    RegionEscapeLowering.drainStats();
    Compiled scrut = compileWithRegion(scrutineeCallDoc("WHF5A", false), true);
    RegionEscapeLowering.Stats scrutStats = RegionEscapeLowering.drainStats();
    checkLoader(scrut, "whf scrutinee-call module");
    check("whf: scrutinee call does not inline the binder-heavy helper",
        scrutStats.inlinedClosures() == 0, String.valueOf(scrutStats));
    Compiled scrutOff = compileWithRegion(scrutineeCallDoc("WHF5A", false), false);
    check("whf: scrutinee $direct set identical with rewrite on/off",
        directNames(scrut.bytes()).equals(directNames(scrutOff.bytes())),
        "on=" + directNames(scrut.bytes()) + " off=" + directNames(scrutOff.bytes()));
    RunResult rscrut = runEntry(scrut, "WHF5A", "whfGoKS",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: scrutinee result is exact", rscrut.fiber().w[0] == 12L,
        "w0=" + rscrut.fiber().w[0]);
    // Control: the same helper in tail position still inlines.
    RegionEscapeLowering.drainStats();
    Compiled tail = compileWithRegion(scrutineeCallDoc("WHF5B", true), true);
    RegionEscapeLowering.Stats tailStats = RegionEscapeLowering.drainStats();
    checkLoader(tail, "whf tail-call module");
    check("whf: tail call still inlines the helper", tailStats.inlinedClosures() >= 1,
        String.valueOf(tailStats));
    RunResult rtail = runEntry(tail, "WHF5B", "whfGoKT",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: tail-call result is exact", rtail.fiber().w[0] == 11L,
        "w0=" + rtail.fiber().w[0]);
  }

  // --------------------------------------------- divergent multi-join machine

  private static Constructor cellCtor(String module) {
    return new Constructor(conIdent("u", module, "WHFCell"), null, 1, 1, INT, null);
  }

  /**
   * Two mutually tail-recursive joins with identical lane shapes where only
   * {@code j1}'s reference formal is scalarization-eligible: {@code j1}
   * scrutinizes its box-carried state, while {@code j2} merely forwards its
   * formal. A partial scalarization would diverge the lane shapes and break
   * the shared state machine, so the whole group must keep its legacy form
   * and still lower through one machine.
   */
  private static Doc divergentJoinDoc(String module) {
    Ident cell = conIdent("u", module, "WHFCell");
    Ident j1 = lid("whfmj1");
    Ident j2 = lid("whfmj2");
    Ident s = lid("whfmjs");
    Ident i = lid("whfmji");
    Ident t = lid("whfmjt");
    Ident k = lid("whfmjk");
    Ident w = lid("whfmjw");
    Ident w1 = lid("whfmjw1");
    Ident w2 = lid("whfmjw2");
    Ident i1 = lid("whfmji1");
    Ident k1 = lid("whfmjk1");
    Ident b0a = lid("whfmjb0a");
    Ident b0b = lid("whfmjb0b");
    Ident b1 = lid("whfmjb1");
    Ident m = lid("whfmjm");
    Ident t50a = lid("whfmjt50a");
    Ident t50b = lid("whfmjt50b");
    Ident t50c = lid("whfmjt50c");
    Ident bx = lid("whfmjbx");
    Expr j1Step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(w1), new LitArg(intLit("1"))), INT, null),
        localBinder(w2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new CaseE(
                new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))),
                    INT, null),
                localBinder(i1, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(new Alt("default", null, null, List.of(),
                    new LetE(false, false,
                        List.of(new Bind(localBinder(b1, LIFTED),
                            new ConRhs("none", cell, List.of(new VarArg(w2)), List.of()))),
                        new App(j1, List.of(new VarArg(b1), new VarArg(i1))))))))));
    // j1's base hands a fresh box to j2 (a cross edge that carries a
    // constructor temp, never j1's own formal, so j1 stays fully
    // scalarization-eligible while j2 is not).
    Expr j1Base = new LetE(false, false,
        List.of(new Bind(localBinder(bx, LIFTED),
            new ConRhs("none", cell, List.of(new VarArg(w1)), List.of()))),
        new App(j2, List.of(new VarArg(bx), new VarArg(i))));
    Expr j1Body = new CaseE(new App(s, List.of()), localBinder(w, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", cell, null, List.of(localBinder(w1, INT)),
            ifOne(varLitOp(">=#", i, "50"), t50b, j1Base, j1Step))));
    Bind j1Bind = new Bind(localBinder(j1, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(s, LIFTED), localBinder(i, INT)), j1Body, INT, false));
    Expr j2Body = ifOne(varLitOp(">=#", k, "50"), t50c, new App(k, List.of()),
        new CaseE(new OpE(primop("+#"), List.of(new VarArg(k), new LitArg(intLit("1"))),
            INT, null),
            localBinder(k1, INT), new AltType("prim", 0, null, Rep.INT),
            List.of(new Alt("default", null, null, List.of(),
                new App(j2, List.of(new VarArg(t), new VarArg(k1)))))));
    Bind j2Bind = new Bind(localBinder(j2, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(t, LIFTED), localBinder(k, INT)), j2Body, INT, false));
    Expr entry = new LetE(false, false,
        List.of(new Bind(localBinder(b0a, LIFTED),
            new ConRhs("none", cell, List.of(new VarArg(m)), List.of()))),
        new LetE(false, false,
            List.of(new Bind(localBinder(b0b, LIFTED),
                new ConRhs("none", cell, List.of(new VarArg(m)), List.of()))),
            ifOne(varLitOp(">=#", m, "7"), t50a,
                new App(j1, List.of(new VarArg(b0a), new LitArg(intLit("0")))),
                new App(j2, List.of(new VarArg(b0b), new LitArg(intLit("0")))))));
    Expr goBody = new LetE(true, true, List.of(j1Bind, j2Bind), entry);
    Bind goBind = fun(gid("u", module, "whfGoMJ"), List.of(localBinder(m, INT)), INT, goBody);
    return docOf(module, List.of(goBind), false,
        Map.of(cell.key(), cellCtor(module)));
  }

  private static void multiJoinPreserved() throws Exception {
    RegionEscapeLowering.drainStats();
    Compiled on = compileWithRegion(divergentJoinDoc("WHF6"), true);
    RegionEscapeLowering.Stats onStats = RegionEscapeLowering.drainStats();
    checkLoader(on, "whf divergent-join enabled module");
    Compiled off = compileWithRegion(divergentJoinDoc("WHF6"), false);
    checkLoader(off, "whf divergent-join disabled module");
    // The divergent group must not partially scalarize ...
    check("whf: divergent join group does not scalarize",
        onStats.scalarizedJoins() == 0, String.valueOf(onStats));
    // ... and both modes still lower it through one shared machine, whose
    // two-member dispatch is the only TABLESWITCH over [0, 1].
    check("whf: shared join machine forms with the rewrite on",
        hasTableSwitchSpan(on.bytes(), 0, 1), "no [0,1] switch");
    check("whf: shared join machine forms with the rewrite off",
        hasTableSwitchSpan(off.bytes(), 0, 1), "no [0,1] switch");
    RunResult r1 = runEntry(on, "WHF6", "whfGoMJ",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    RunResult r2 = runEntry(on, "WHF6", "whfGoMJ",
        List.of("int"), List.of("int"), new long[] {-1L}, Abi.DEFAULT_FUEL);
    check("whf: join run reaches DONE", r1.status() == Abi.DONE, "st=" + r1.status());
    check("whf: j1 path result is exact", r1.fiber().w[0] == 50L, "w0=" + r1.fiber().w[0]);
    check("whf: j2 path result is exact", r2.fiber().w[0] == 50L, "w0=" + r2.fiber().w[0]);
    RunResult roff = runEntry(off, "WHF6", "whfGoMJ",
        List.of("int"), List.of("int"), new long[] {10L}, Abi.DEFAULT_FUEL);
    check("whf: join parity across the kill switch",
        r1.fiber().w[0] == roff.fiber().w[0],
        "on=" + r1.fiber().w[0] + " off=" + roff.fiber().w[0]);
  }

  // --------------------------------------------- box-seam escape analysis

  private static Ident boxIIdent() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Constructor boxIDesc() {
    return new Constructor(boxIIdent(), null, 1, 1, INT, null);
  }

  /**
   * A {@code let x = I#(w)} scrutinized hot but returned once cold is a
   * SINKABLE shape that must stay legacy for the region-escape decision
   * (single cold escape, nothing sunk, case-only use folds), while the
   * emitted boxes follow the W21-1 escape-aware seam: both escaping boxes
   * route through {@code Con.boxIntW1} (zero-alloc in range, fresh inside
   * the seam out of range), never a direct {@code new Con.W1} in bytecode
   * and never the uncached {@code boxInt} helper.
   */
  private static Doc boxSeamDoc(String module) {
    Map<String, Constructor> ctors = Map.of(boxIIdent().key(), boxIDesc());
    Ident go = gid("u", module, "whfGoBX");
    Ident w = lid("whfbxw");
    Ident c = lid("whfbxc");
    Ident x = lid("whfbxx");
    Ident vb = lid("whfbxvb");
    Ident v = lid("whfbxv");
    Ident y = lid("whfbxy");
    Ident cb = lid("whfbxcb");
    Ident uh = lid("whfbxuh");
    Ident u = lid("whfbxu");
    Ident fld = lid("whfbxf");
    Expr inner = new CaseE(new App(c, List.of()), localBinder(cb, INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(y, List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(new App(y, List.of()), localBinder(uh, LIFTED),
                    new AltType("alg", 0, null, null),
                    List.of(new Alt("data", boxIIdent(), null,
                        List.of(localBinder(fld, INT)),
                        new CaseE(
                            new OpE(primop("+#"),
                                List.of(new VarArg(fld), new LitArg(intLit("1"))), INT, null),
                            localBinder(u, INT),
                            new AltType("prim", 0, null, Rep.INT),
                            List.of(new Alt("default", null, null, List.of(),
                                new ConE(boxIIdent(), List.of(new VarArg(u)),
                                    List.of(INT)))))))))));
    Expr body = new CaseE(new App(x, List.of()), localBinder(vb, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", boxIIdent(), null, List.of(localBinder(v, INT)),
            new LetE(false, false,
                List.of(new Bind(localBinder(y, LIFTED),
                    new ConRhs("none", boxIIdent(), List.of(new VarArg(v)), List.of()))),
                inner))));
    Expr goBody = new LetE(false, false,
        List.of(new Bind(localBinder(x, LIFTED),
            new ConRhs("none", boxIIdent(), List.of(new VarArg(w)), List.of()))),
        body);
    Bind goBind = fun(go, List.of(localBinder(w, INT), localBinder(c, INT)), LIFTED, goBody);
    return docOf(module, List.of(goBind), false, ctors);
  }

  private static void boxSeamPreserved() throws Exception {
    Map<String, Constructor> ctors = Map.of(boxIIdent().key(), boxIDesc());
    Ident x = lid("whfcsx");
    Ident v = lid("whfcsv");
    Ident c = lid("whfcsc");
    Bind boxBind = new Bind(localBinder(x, LIFTED),
        new ConRhs("none", boxIIdent(), List.of(new VarArg(v)), List.of()));
    // Single cold whole-value escape: must stay legacy for the box seam.
    Expr sinkBody = new CaseE(new App(c, List.of()), localBinder(lid("whfcscb"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("1"), List.of(), new App(x, List.of())),
            new Alt("default", null, null, List.of(),
                new CaseE(new App(x, List.of()), localBinder(lid("whfcsw"), LIFTED),
                    new AltType("alg", 0, null, null),
                    List.of(new Alt("data", boxIIdent(), null,
                        List.of(localBinder(v, INT)), new App(v, List.of())))))));
    RegionEscapeLowering.Decision dSink =
        RegionEscapeLowering.classifyLetCon(boxBind, List.of(), sinkBody, ctors);
    check("whf: single-escape I# stays legacy",
        dSink.outcome() == RegionEscapeLowering.Outcome.ESCAPING, String.valueOf(dSink));
    // Case-only use: still folds away entirely.
    Expr virtBody = new CaseE(new App(x, List.of()), localBinder(lid("whfcsv2"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", boxIIdent(), null, List.of(localBinder(v, INT)),
            new App(v, List.of()))));
    RegionEscapeLowering.Decision dVirt =
        RegionEscapeLowering.classifyLetCon(boxBind, List.of(), virtBody, ctors);
    check("whf: case-only I# still folds",
        dVirt.outcome() == RegionEscapeLowering.Outcome.VIRTUAL, String.valueOf(dVirt));
    // End to end: the legacy box and the hot-arm materialization both
    // escape, so both route through the boxIntW1 seam (two seam sites,
    // zero fresh Con.W1 in bytecode, never the uncached boxInt helper).
    RegionEscapeLowering.drainStats();
    Compiled on = compileWithRegion(boxSeamDoc("WHF7"), true);
    RegionEscapeLowering.Stats onStats = RegionEscapeLowering.drainStats();
    checkLoader(on, "whf box-seam module");
    check("whf: box-seam compile sinks nothing",
        onStats.sunkLets() == 0, String.valueOf(onStats));
    check("whf: case-only box folds", onStats.foldedLets() >= 1, String.valueOf(onStats));
    check("whf: box module routes both escaping boxes through boxIntW1",
        boxIntW1Calls(on.bytes()) == 2, "sites=" + boxIntW1Calls(on.bytes()));
    check("whf: box module emits no fresh Con.W1 in bytecode",
        freshConW1(on.bytes()) == 0, "fresh=" + freshConW1(on.bytes()));
    check("whf: box module never takes the uncached boxInt seam",
        !hasBoxInt(on.bytes()), "boxInt present");
    Info info = linkEntry(on, "WHF7", "whfGoBX", 2,
        List.of("int", "int"), List.of("lifted"));
    Fiber fcold = freshFiber(Abi.DEFAULT_FUEL);
    fcold.pushInfo(Stop.frame(0, 1));
    fcold.w[0] = 300L;
    fcold.w[1] = 1L;
    fcold.next = info;
    RunResult rcold = runToDone(fcold);
    check("whf: cold path reaches DONE", rcold.status() == Abi.DONE, "st=" + rcold.status());
    check("whf: cold path returns the legacy box",
        rcold.fiber().r[0] instanceof Con.W1 w1 && w1.w0 == 300L,
        String.valueOf(rcold.fiber().r[0]));
    Fiber fhot = freshFiber(Abi.DEFAULT_FUEL);
    fhot.pushInfo(Stop.frame(0, 1));
    fhot.w[0] = 300L;
    fhot.w[1] = 0L;
    fhot.next = info;
    RunResult rhot = runToDone(fhot);
    check("whf: hot path reaches DONE", rhot.status() == Abi.DONE, "st=" + rhot.status());
    check("whf: hot path boxes the incremented payload",
        rhot.fiber().r[0] instanceof Con.W1 w1 && w1.w0 == 301L,
        String.valueOf(rhot.fiber().r[0]));
  }

  private static void regionOrdering() throws Exception {
    try {
      directCallBudget();
    } catch (Throwable t) {
      check("whf: directCallBudget runs", false, String.valueOf(t));
    }
    try {
      multiJoinPreserved();
    } catch (Throwable t) {
      check("whf: multiJoinPreserved runs", false, String.valueOf(t));
    }
    try {
      boxSeamPreserved();
    } catch (Throwable t) {
      check("whf: boxSeamPreserved runs", false, String.valueOf(t));
    }
  }
}
