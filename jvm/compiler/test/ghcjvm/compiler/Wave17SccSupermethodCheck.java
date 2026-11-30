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
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 17-3 check (TODO line 69): resumable multi-function top-level SCC
 * supermethods.
 *
 * <p>Proves, over hand-built JSTG modules with mutually tail-recursive
 * top-level SCCs (the general stateful/allocating/parser SCCs that
 * {@code $pure} cannot handle):
 *
 * <ul>
 *   <li>Test 1: a 2-function allocating SCC and a 3-function list-scanning
 *   SCC compile to a {@code scc$<id>} method with a {@code TABLESWITCH}
 *   dispatch whose arms are entered through the members' normal
 *   {@code b<N>}/{@code b<N>$direct} entrypoints (forwarders), with exact
 *   output parity against {@code -Dghcjvm.sccSupermethod=false}.</li>
 *   <li>Test 2: fuel exhaustion mid-SCC yields cooperatively across
 *   {@code fuel = 64} quanta while a concurrent sibling fiber interleaves,
 *   with exact results, no starvation, and clean resume at whichever SCC
 *   member yielded.</li>
 *   <li>Test 3: a synchronous {@code raise#} inside an SCC arm unwinds
 *   through the {@code scc$} Java frame (uncaught: {@code FAULT} plus
 *   payload; caught: a {@code CatchFrame} handler runs), and a non-tail
 *   suspending call inside a member suspends/resumes with the explicit
 *   stack intact (INV-STACK-001..005).</li>
 *   <li>Test 4: a warm {@code ns/op} benchmark of a 3-state mutual
 *   tail-call scanner ({@code 1_000_000} transitions) in both modes, with
 *   the measured speedup printed.</li>
 * </ul>
 */
public final class Wave17SccSupermethodCheck {
  private Wave17SccSupermethodCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    gate();
    twoFunctionScc();
    threeStateScc();
    fuelAndSibling();
    raiseUnwind();
    catchThroughScc();
    nonTailSuspension();
    benchmark();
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
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Ident boxId(String module) {
    return conIdent("u", module, "Box");
  }

  private static Ident pairId(String module) {
    return conIdent("u", module, "LP");
  }

  private static Ident intBoxId() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "I#");
  }

  private static Ident nilId(String module) {
    return conIdent("u", module, "Nil");
  }

  private static Ident consId(String module) {
    return conIdent("u", module, "Cons");
  }

  private static Constructor boxCtor(String module) {
    return new Constructor(boxId(module), null, 1, 1, INT, null);
  }

  private static Constructor pairCtor(String module) {
    return new Constructor(pairId(module), null, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null);
  }

  private static Constructor intBoxCtor() {
    return new Constructor(intBoxId(), null, 1, 1, INT, null);
  }

  private static Constructor nilCtor(String module) {
    return new Constructor(nilId(module), null, 0, 0, List.of(), null);
  }

  private static Constructor consCtor(String module) {
    return new Constructor(consId(module), null, 1, 2, List.of(Rep.INT, Rep.LIFTED), null);
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Bind thunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Bind staticCon(Ident id, Ident con, List<Arg> args) {
    return new Bind(topBinder(id, LIFTED), new ConRhs("none", con, args, List.of()));
  }

  // ------------------------------------------------------------ compile harness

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

  /** Compile {@code doc} with the supermethod switch forced to {@code enabled}. */
  private static Compiled compileWith(Doc doc, boolean enabled) throws Exception {
    String prev = System.getProperty("ghcjvm.sccSupermethod");
    System.setProperty("ghcjvm.sccSupermethod", enabled ? "true" : "false");
    try {
      return compileDoc(doc);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.sccSupermethod");
      } else {
        System.setProperty("ghcjvm.sccSupermethod", prev);
      }
    }
  }

  /**
   * Compile with the supermethod switch forced while isolating the
   * {@code scc$} path from W24 {@code $jvmDirect} preemption (small
   * word/ref members take per-member speculative workers first, so under
   * default flags no {@code scc$} method forms for the scanner, suspend,
   * and bench fixtures). The default-flag preemption itself is pinned in
   * {@code Wave17HotfixCompilerCheck} and the foundation triad.
   */
  private static Compiled compileWithIsolated(Doc doc, boolean enabled) throws Exception {
    String prev = System.getProperty("ghcjvm.sccSupermethod");
    String jdPrev = System.getProperty("ghcjvm.codegen.jvmDirect");
    System.setProperty("ghcjvm.sccSupermethod", enabled ? "true" : "false");
    System.setProperty("ghcjvm.codegen.jvmDirect", "false");
    try {
      return compileDoc(doc);
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.sccSupermethod");
      } else {
        System.setProperty("ghcjvm.sccSupermethod", prev);
      }
      if (jdPrev == null) {
        System.clearProperty("ghcjvm.codegen.jvmDirect");
      } else {
        System.setProperty("ghcjvm.codegen.jvmDirect", jdPrev);
      }
    }
  }

  private static Ident voidToken(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors) {
    return docOf(module, groups, ctors, Map.of());
  }

  private static Doc docOf(String module, List<BindGroup> groups, Map<String, Constructor> ctors,
      Map<String, External> externals) {
    return new Doc("u", module, List.of(), new ArrayList<Item>(groups), ctors,
        Map.of(), externals,
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  private static List<MethodModel> methodsOf(byte[] bytes) throws Exception {
    ClassModel cm = ClassFile.of().parse(bytes);
    return new ArrayList<>(cm.methods());
  }

  /** All {@code scc$<id>} methods in the class. */
  private static List<MethodModel> sccMethods(byte[] bytes) throws Exception {
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      if (m.methodName().stringValue().startsWith("scc$")) {
        out.add(m);
      }
    }
    return out;
  }

  /** {@code b<N>$direct} methods that forward into any {@code scc$} method. */
  private static List<MethodModel> sccForwarders(byte[] bytes) throws Exception {
    List<String> sccNames = new ArrayList<>();
    for (MethodModel m : sccMethods(bytes)) {
      sccNames.add(m.methodName().stringValue());
    }
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : methodsOf(bytes)) {
      String name = m.methodName().stringValue();
      if (!name.endsWith("$direct")) {
        continue;
      }
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction inv
            && sccNames.contains(inv.method().name().stringValue())) {
          out.add(m);
          break;
        }
      }
    }
    return out;
  }

  private static boolean hasTableSwitch(MethodModel m) {
    for (CodeElement el : codeOf(m)) {
      if (el instanceof TableSwitchInstruction) {
        return true;
      }
    }
    return false;
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w17: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w17: " + what + " passes Loader.check", false, String.valueOf(rej));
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

  private record RunResult(Fiber fiber, int yields, int status) {}

  /** Run to a terminal status across scheduler-quantum yields; counts yields. */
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
    // Surface scheduler-quantum yields to the driver (the standard harness
    // idiom): without it the dispatcher refuels and continues internally.
    f.yieldToScheduler = true;
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    return f;
  }

  private static RunResult runEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps, long[] words, Object[] refs, long fuel)
      throws Exception {
    Fiber f = freshFiber(fuel);
    boolean wordResult = resultReps.size() == 1 && resultReps.get(0).equals("int");
    f.pushInfo(wordResult ? Stop.frame(1, 0) : Stop.frame(0, 1));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = linkEntry(c, module, entry, arity, argReps, resultReps);
    return runToDone(f);
  }

  // ------------------------------------------------------------ shared builders

  private static OpE varOp(String op, Ident a, Ident b) {
    return new OpE(primop(op), List.of(new VarArg(a), new VarArg(b)), INT, null);
  }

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

  /** {@code case scrut of { 1 -> whenOne; _ -> whenOther }} on an Int# test. */
  private static CaseE ifOne(Expr test, Ident binder, Expr whenOne, Expr whenOther) {
    return primCase(test, binder, litAlt("1", whenOne), defaultAlt(whenOther));
  }

  // ------------------------------------------------------------ Test 0: gate

  /**
   * The {@code ghcjvm.sccSupermethod} master switch: on by default, read
   * dynamically per compilation so harnesses can A/B both modes in one JVM.
   */
  private static void gate() {
    String prev = System.getProperty("ghcjvm.sccSupermethod");
    try {
      System.clearProperty("ghcjvm.sccSupermethod");
      check("w17: supermethod lowering is enabled by default", SccSupermethodLowering.isEnabled(),
          "disabled by default");
      System.setProperty("ghcjvm.sccSupermethod", "false");
      check("w17: ghcjvm.sccSupermethod=false disables", !SccSupermethodLowering.isEnabled(),
          "still enabled");
      System.setProperty("ghcjvm.sccSupermethod", "true");
      check("w17: ghcjvm.sccSupermethod=true enables", SccSupermethodLowering.isEnabled(),
          "disabled when true");
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.sccSupermethod");
      } else {
        System.setProperty("ghcjvm.sccSupermethod", prev);
      }
    }
  }

  // ------------------------------------------------- Test 1: SCC shapes

  /**
   * {@code evenAcc}/{@code oddAcc} mutually tail-recursive over
   * {@code Int#}, allocating a {@code (I# acc, I# n)} pair at the base:
   * the general allocating SCC shape {@code $pure} cannot handle.
   */
  private static Doc evenOddDoc(String module) {
    Ident even = gid("u", module, "evenAcc");
    Ident odd = gid("u", module, "oddAcc");
    Ident go = gid("u", module, "goA");
    Ident n = lid("w17n");
    Ident acc = lid("w17acc");
    Ident dum = lid("w17dum");
    Ident t = lid("w17t");
    Ident nm = lid("w17nm");
    Ident ap = lid("w17ap");
    Ident ba = lid("w17ba");
    Ident bn = lid("w17bn");
    Ident p = lid("w17p");
    Ident q = lid("w17q");
    Ident a = lid("w17a");
    Ident b = lid("w17b");
    Expr pairBase = new LetE(false, false,
        List.of(thunk(localBinder(ba, LIFTED),
            new ConE(boxId(module), List.of(new VarArg(acc)), List.of(INT)))),
        new LetE(false, false,
            List.of(thunk(localBinder(bn, LIFTED),
                new ConE(boxId(module), List.of(new VarArg(n)), List.of(INT)))),
            new ConE(pairId(module), List.of(new VarArg(ba), new VarArg(bn)),
                List.of(LIFTED, LIFTED))));
    Expr evenStep = primCase(varLitOp("-#", n, "1"), nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(odd, List.of(new VarArg(nm), new VarArg(ap)))))));
    Expr oddStep = primCase(varLitOp("-#", n, "1"), nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(even, List.of(new VarArg(nm), new VarArg(ap)))))));
    Bind evenBind = fun(even, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t, pairBase, evenStep));
    Bind oddBind = fun(odd, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t, pairBase, oddStep));
    // Entry takes the countdown so one module serves small and big runs.
    // Case binders (LIFTED scrutinee holders) and alternative binders
    // (unboxed fields) use distinct idents with matching lanes.
    Ident pw = lid("w17pw");
    Ident ca = lid("w17ca");
    Ident cb = lid("w17cb");
    Expr unwrapN = new CaseE(
        new App(even, List.of(new VarArg(dum), new LitArg(intLit("0")))),
        localBinder(pw, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", pairId(module), null,
            List.of(localBinder(p, LIFTED), localBinder(q, LIFTED)),
            new CaseE(new App(p, List.of()), localBinder(ca, LIFTED),
                new AltType("alg", 0, null, null),
                List.of(new Alt("data", boxId(module), null, List.of(localBinder(a, INT)),
                    new CaseE(new App(q, List.of()), localBinder(cb, LIFTED),
                        new AltType("alg", 0, null, null),
                        List.of(new Alt("data", boxId(module), null, List.of(localBinder(b, INT)),
                            varOp("+#", a, b))))))))));
    Bind goBind = fun(go, List.of(localBinder(dum, INT)), INT, unwrapN);
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module),
        pairId(module).key(), pairCtor(module));
    return docOf(module,
        List.of(new BindGroup(true, List.of(evenBind, oddBind)),
            new BindGroup(false, List.of(goBind))),
        ctors);
  }

  private static void twoFunctionScc() {
    try {
      String module = "W17A";
      Doc doc = evenOddDoc(module);
      Compiled on = compileWith(doc, true);
      Compiled off = compileWith(doc, false);
      checkLoader(on, "w17a enabled module");
      checkLoader(off, "w17a disabled module");
      List<MethodModel> sccs = sccMethods(on.bytes());
      check("w17: 2-function SCC emits one scc$ method", sccs.size() == 1,
          "found " + sccs.size());
      if (!sccs.isEmpty()) {
        check("w17: scc$ method dispatches via TABLESWITCH", hasTableSwitch(sccs.get(0)),
            sccs.get(0).methodName().stringValue());
      }
      List<MethodModel> fwds = sccForwarders(on.bytes());
      check("w17: both b<N>$direct entries forward into scc$", fwds.size() == 2,
          "found " + fwds.size());
      check("w17: disabled mode emits no scc$ method", sccMethods(off.bytes()).isEmpty(),
          "found " + sccMethods(off.bytes()).size());
      RunResult ron = runEntry(on, module, "goA", 1, List.of("int"), List.of("int"),
          new long[] {10L}, new Object[0], Abi.DEFAULT_FUEL);
      RunResult roff = runEntry(off, module, "goA", 1, List.of("int"), List.of("int"),
          new long[] {10L}, new Object[0], Abi.DEFAULT_FUEL);
      check("w17: enabled run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status());
      check("w17: disabled run reaches DONE", roff.status() == Abi.DONE, "st=" + roff.status());
      // evenAcc(10, 0) threads acc 0..10 and pairs (I# 10, I# 0): 10 + 0.
      check("w17: enabled result is exact", ron.fiber().w[0] == 10L, "w0=" + ron.fiber().w[0]);
      check("w17: output parity across the kill switch", ron.fiber().w[0] == roff.fiber().w[0],
          "on=" + ron.fiber().w[0] + " off=" + roff.fiber().w[0]);
    } catch (Throwable t) {
      check("w17: two-function SCC", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Test 1b: 3-state scanner

  private static Info nilInfo(String module) {
    return Info.constructor(module + ":Nil", 0, new byte[0]);
  }

  private static Info consInfo(String module) {
    return Info.constructor(module + ":Cons", 1, new byte[] {Abi.REP_INT, Abi.REP_REF});
  }

  private static Con nilCell(String module) {
    return Con.make(nilInfo(module), new long[0], new Object[0]);
  }

  private static Con consCell(String module, long y, Object ys) {
    return Con.make(consInfo(module), new long[] {y}, new Object[] {ys});
  }

  /**
   * {@code stateA -> stateB -> stateC -> stateA} finite-state tokenizer over
   * a list of {@code Int#}, accumulating a token count: a 3-cycle no
   * single-function loop or {@code $pure} worker can express.
   */
  private static Doc scannerDoc(String module) {
    Ident a = gid("u", module, "stateA");
    Ident b = gid("u", module, "stateB");
    Ident c = gid("u", module, "stateC");
    Ident go = gid("u", module, "goS");
    Ident xs = lid("w17xs");
    Ident acc = lid("w17acc");
    Ident s = lid("w17s");
    Ident y = lid("w17y");
    Ident ys = lid("w17ys");
    Ident t = lid("w17st");
    Ident ap = lid("w17sap");
    java.util.function.BiFunction<String, Expr, Expr> addK = (k, cont) -> primCase(
        new OpE(primop("+#"), List.of(new VarArg(acc), new LitArg(intLit(k))), INT, null), ap,
        defaultAlt(cont));
    Expr aStep = ifOne(varLitOp("==#", y, "0"), t,
        addK.apply("1", new App(b, List.of(new VarArg(ys), new VarArg(ap)))),
        addK.apply("0", new App(c, List.of(new VarArg(ys), new VarArg(ap)))));
    Expr aBody = new CaseE(new App(xs, List.of()), localBinder(s, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", nilId(module), null, List.of(), new App(acc, List.of())),
            new Alt("data", consId(module), null,
                List.of(localBinder(y, INT), localBinder(ys, LIFTED)), aStep)));
    Expr bBody = new CaseE(new App(xs, List.of()), localBinder(s, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", nilId(module), null, List.of(), new App(acc, List.of())),
            new Alt("data", consId(module), null,
                List.of(localBinder(y, INT), localBinder(ys, LIFTED)),
                addK.apply("2", new App(c, List.of(new VarArg(ys), new VarArg(ap)))))));
    Expr cBody = new CaseE(new App(xs, List.of()), localBinder(s, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", nilId(module), null, List.of(), new App(acc, List.of())),
            new Alt("data", consId(module), null,
                List.of(localBinder(y, INT), localBinder(ys, LIFTED)),
                addK.apply("3", new App(a, List.of(new VarArg(ys), new VarArg(ap)))))));
    Bind aBind = fun(a, List.of(localBinder(xs, LIFTED), localBinder(acc, INT)), INT, aBody);
    Bind bBind = fun(b, List.of(localBinder(xs, LIFTED), localBinder(acc, INT)), INT, bBody);
    Bind cBind = fun(c, List.of(localBinder(xs, LIFTED), localBinder(acc, INT)), INT, cBody);
    Bind goBind = fun(go, List.of(localBinder(xs, LIFTED)), INT,
        new App(a, List.of(new VarArg(xs), new LitArg(intLit("0")))));
    Map<String, Constructor> ctors = Map.of(nilId(module).key(), nilCtor(module),
        consId(module).key(), consCtor(module));
    return docOf(module, List.of(new BindGroup(true, List.of(aBind, bBind, cBind)),
        new BindGroup(false, List.of(goBind))), ctors);
  }

  private static void threeStateScc() {
    try {
      String module = "W17B";
      Doc doc = scannerDoc(module);
      Compiled on = compileWithIsolated(doc, true);
      Compiled off = compileWithIsolated(doc, false);
      checkLoader(on, "w17b enabled module");
      checkLoader(off, "w17b disabled module");
      List<MethodModel> sccs = sccMethods(on.bytes());
      check("w17: 3-state SCC emits one scc$ method", sccs.size() == 1,
          "found " + sccs.size());
      if (!sccs.isEmpty()) {
        check("w17: 3-state scc$ dispatches via TABLESWITCH", hasTableSwitch(sccs.get(0)),
            sccs.get(0).methodName().stringValue());
      }
      List<MethodModel> fwds = sccForwarders(on.bytes());
      check("w17: all three b<N>$direct entries forward into scc$", fwds.size() == 3,
          "found " + fwds.size());
      // [1,0,2,0,3]: A -C(0)-> C -A(3)-> A -C(0)-> C -A(3)-> A -C(0)-> C(nil) = 6.
      Object list = consCell(module, 1, consCell(module, 0,
          consCell(module, 2, consCell(module, 0, consCell(module, 3, nilCell(module))))));
      RunResult ron = runEntry(on, module, "goS", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {list}, Abi.DEFAULT_FUEL);
      RunResult roff = runEntry(off, module, "goS", 1, List.of("lifted"), List.of("int"),
          new long[0], new Object[] {list}, Abi.DEFAULT_FUEL);
      check("w17: scanner run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status());
      check("w17: scanner result is exact", ron.fiber().w[0] == 6L, "w0=" + ron.fiber().w[0]);
      check("w17: scanner parity across the kill switch", ron.fiber().w[0] == roff.fiber().w[0],
          "on=" + ron.fiber().w[0] + " off=" + roff.fiber().w[0]);
    } catch (Throwable t) {
      check("w17: three-state SCC", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Test 2: fuel + sibling

  /**
   * {@code 100_000} mutual transitions across {@code fuel = 64} quanta,
   * round-robin interleaved with a concurrent sibling fiber running its own
   * countdown: exact results on both sides, yields on both sides, and clean
   * resume at whichever SCC member yielded.
   */
  private static void fuelAndSibling() {
    try {
      String module = "W17F";
      Ident sib = gid("u", module, "sib");
      Ident n = lid("w17fn");
      Ident t = lid("w17ft");
      Ident nm = lid("w17fnm");
      Bind sibBind = fun(sib, List.of(localBinder(n, INT)), INT,
          ifOne(varLitOp("==#", n, "0"), t, new App(n, List.of()),
              primCase(varLitOp("-#", n, "1"), nm,
                  defaultAlt(new App(sib, List.of(new VarArg(nm)))))));
      Doc pairDoc = evenOddDoc(module);
      List<BindGroup> groups = new ArrayList<>();
      for (Item item : pairDoc.bindings()) {
        groups.add((BindGroup) item);
      }
      groups.add(new BindGroup(false, List.of(sibBind)));
      Doc doc = docOf(module, groups, pairDoc.constructors());
      Compiled on = compileWith(doc, true);
      checkLoader(on, "w17f enabled module");
      check("w17: fuel module emits one scc$ method", sccMethods(on.bytes()).size() == 1,
          "found " + sccMethods(on.bytes()).size());
      Fiber f1 = freshFiber(64);
      f1.pushInfo(Stop.frame(1, 0));
      f1.w[0] = 100_000L;
      f1.next = linkEntry(on, module, "goA", 1, List.of("int"), List.of("int"));
      Fiber f2 = freshFiber(64);
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 50_000L;
      f2.next = linkEntry(on, module, "sib", 1, List.of("int"), List.of("int"));
      boolean done1 = false;
      boolean done2 = false;
      int y1 = 0;
      int y2 = 0;
      int steps = 0;
      while (!done1 || !done2) {
        if (steps++ > 1_000_000) {
          throw new IllegalStateException("interleave did not converge");
        }
        if (!done1) {
          int st = Dispatcher.run(f1);
          if (st == Abi.YIELD) {
            y1++;
          } else if (st == Abi.DONE) {
            done1 = true;
          } else {
            throw new IllegalStateException("fiber1 status " + st + " fault=" + f1.faultMessage());
          }
        }
        if (!done2) {
          int st = Dispatcher.run(f2);
          if (st == Abi.YIELD) {
            y2++;
          } else if (st == Abi.DONE) {
            done2 = true;
          } else {
            throw new IllegalStateException("fiber2 status " + st + " fault=" + f2.faultMessage());
          }
        }
      }
      check("w17: mid-SCC fiber reaches DONE", done1, "not done");
      check("w17: sibling fiber reaches DONE (no starvation)", done2, "not done");
      check("w17: mid-SCC fiber yielded across quanta", y1 > 0, "yields=" + y1);
      check("w17: sibling fiber yielded across quanta", y2 > 0, "yields=" + y2);
      // evenAcc(100_000, 0) pairs (I# 100_000, I# 0): the entry adds them.
      check("w17: mid-SCC result is exact", f1.w[0] == 100_000L, "w0=" + f1.w[0]);
      check("w17: sibling result is exact", f2.w[0] == 0L, "w0=" + f2.w[0]);
      System.out.println("w17: yields main=" + y1 + " sibling=" + y2);
    } catch (Throwable t) {
      check("w17: fuel and sibling", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Test 3: unwind + suspend

  /**
   * Members whose base case is {@code raise#}: a synchronous raise inside
   * an SCC arm must unwind through the {@code scc$} Java frame via the
   * normal {@code Abi.RAISE} path (INV-STACK-001..005), faulting uncaught
   * with its payload, and identically with the switch off.
   */
  private static Doc raiseDoc(String module) {
    Ident rA = gid("u", module, "rA");
    Ident rB = gid("u", module, "rB");
    Ident go = gid("u", module, "goR");
    Ident ex = gid("u", module, "exS");
    Ident n = lid("w17rn");
    Ident acc = lid("w17racc");
    Ident dum = lid("w17rdum");
    Ident t = lid("w17rt");
    Ident nm = lid("w17rnm");
    Ident ap = lid("w17rap");
    OpE boom = new OpE(primop("raise#"), List.of(new VarArg(ex)), List.of(Rep.INT), null);
    Expr aStep = primCase(varLitOp("-#", n, "1"), nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(rB, List.of(new VarArg(nm), new VarArg(ap)))))));
    Expr bStep = primCase(varLitOp("-#", n, "1"), nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(rA, List.of(new VarArg(nm), new VarArg(ap)))))));
    Bind aBind = fun(rA, List.of(localBinder(n, INT), localBinder(acc, INT)), INT,
        ifOne(varLitOp("==#", n, "0"), t, boom, aStep));
    Bind bBind = fun(rB, List.of(localBinder(n, INT), localBinder(acc, INT)), INT,
        ifOne(varLitOp("==#", n, "0"), t, boom, bStep));
    Bind goBind = fun(go, List.of(localBinder(dum, INT)), INT,
        new App(rA, List.of(new VarArg(dum), new LitArg(intLit("0")))));
    Bind exBind = staticCon(ex, boxId(module), List.of(new LitArg(intLit("7"))));
    Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
    return docOf(module, List.of(new BindGroup(false, List.of(exBind)),
        new BindGroup(true, List.of(aBind, bBind)), new BindGroup(false, List.of(goBind))), ctors);
  }

  private static void raiseUnwind() {
    try {
      String module = "W17R";
      Doc doc = raiseDoc(module);
      Compiled on = compileWith(doc, true);
      Compiled off = compileWith(doc, false);
      checkLoader(on, "w17r enabled module");
      check("w17: raise module emits one scc$ method", sccMethods(on.bytes()).size() == 1,
          "found " + sccMethods(on.bytes()).size());
      Fiber f1 = freshFiber(Abi.DEFAULT_FUEL);
      f1.pushInfo(Stop.frame(1, 0));
      f1.w[0] = 3L;
      f1.next = linkEntry(on, module, "goR", 1, List.of("int"), List.of("int"));
      int st1 = Dispatcher.run(f1);
      while (st1 == Abi.YIELD) {
        st1 = Dispatcher.run(f1);
      }
      check("w17: uncaught raise inside scc$ faults", st1 == Abi.FAULT, "st=" + st1);
      check("w17: raise payload survives the scc$ unwind", f1.raised != null,
          "raised=null fault=" + f1.faultMessage());
      Fiber f2 = freshFiber(Abi.DEFAULT_FUEL);
      f2.pushInfo(Stop.frame(1, 0));
      f2.w[0] = 3L;
      f2.next = linkEntry(off, module, "goR", 1, List.of("int"), List.of("int"));
      int st2 = Dispatcher.run(f2);
      while (st2 == Abi.YIELD) {
        st2 = Dispatcher.run(f2);
      }
      check("w17: raise parity across the kill switch",
          st2 == st1 && (f2.raised != null) == (f1.raised != null), "st=" + st2);
    } catch (Throwable t) {
      check("w17: raise unwind", false, String.valueOf(t));
    }
  }

  /**
   * A {@code CatchFrame} pushed by {@code catch#} in the entry unrolls an
   * SCC that yields mid-flight and then raises: the handler runs and the
   * caught value is exact. Proves range unwind plus resume-through-scc$
   * before the raise.
   */
  private static void catchThroughScc() {
    try {
      String module = "W17C";
      Ident rA = gid("u", module, "rA");
      Ident rB = gid("u", module, "rB");
      Ident h = gid("u", module, "hC");
      Ident actT = gid("u", module, "actT");
      Ident go = gid("u", module, "goC");
      Ident ex = gid("u", module, "exS");
      Ident n = lid("w17cn");
      Ident acc = lid("w17cacc");
      Ident dum = lid("w17cdum");
      Ident t = lid("w17ct");
      Ident nm = lid("w17cnm");
      Ident ap = lid("w17cap");
      Ident e = lid("w17ce");
      Ident sTok = voidToken(module, "w17cst");
      Expr aStep = primCase(varLitOp("-#", n, "1"), nm,
          defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
              defaultAlt(new App(rB, List.of(new VarArg(nm), new VarArg(ap)))))));
      Expr bStep = primCase(varLitOp("-#", n, "1"), nm,
          defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
              defaultAlt(new App(rA, List.of(new VarArg(nm), new VarArg(ap)))))));
      // Members return the pair scaffolding type (LIFTED) so the raise# arm
      // typechecks: the raise arm never returns normally.
      OpE boomL = new OpE(primop("raise#"), List.of(new VarArg(ex)), LIFTED, null);
      Bind aBind = fun(rA, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
          ifOne(varLitOp("==#", n, "0"), t, boomL, aStep));
      Bind bBind = fun(rB, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
          ifOne(varLitOp("==#", n, "0"), t, boomL, bStep));
      Bind exBind = staticCon(ex, boxId(module), List.of(new LitArg(intLit("7"))));
      Bind actBind = thunk(topBinder(actT, LIFTED),
          new App(rA, List.of(new LitArg(intLit("5000")), new LitArg(intLit("0")))));
      // The compiled handler takes the exception plus the state token
      // (`\e s -> ...`, ADR 0018 S1): the trampoline applies the exception
      // by lane and the pending void frame supplies the state token.
      Ident hs = lid("w17chs");
      Bind hBind = fun(h, List.of(localBinder(e, LIFTED), new Binder(hs, List.of(), false)),
          LIFTED,
          new ConE(boxId(module), List.of(new LitArg(intLit("99"))), List.of(INT)));
      Expr caught = new OpE(primop("catch#"),
          List.of(new VarArg(actT), new VarArg(h), new VarArg(sTok)), LIFTED, null);
      Bind goBind = fun(go, List.of(localBinder(dum, INT)), LIFTED, caught);
      Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
      Doc doc = docOf(module,
          List.of(new BindGroup(false, List.of(exBind)),
              new BindGroup(true, List.of(aBind, bBind)),
              new BindGroup(false, List.of(actBind, hBind, goBind))),
          ctors, Map.of(sTok.key(), new External(sTok, 0, "", "", List.of(), false)));
      Compiled on = compileWith(doc, true);
      Compiled off = compileWith(doc, false);
      checkLoader(on, "w17c enabled module");
      check("w17: catch module emits one scc$ method", sccMethods(on.bytes()).size() == 1,
          "found " + sccMethods(on.bytes()).size());
      RunResult ron = runEntry(on, module, "goC", 1, List.of("int"), List.of("lifted"),
          new long[] {0L}, new Object[0], 64);
      check("w17: caught run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status()
          + " fault=" + ron.fiber().faultMessage());
      check("w17: handler ran before the raise (yields first)", ron.yields() > 0,
          "yields=" + ron.yields());
      boolean boxOk = ron.fiber().r[0] instanceof Con.W1 w1 && w1.w0 == 99L;
      check("w17: handler value is exact", boxOk, "r0=" + ron.fiber().r[0]);
      RunResult roff = runEntry(off, module, "goC", 1, List.of("int"), List.of("lifted"),
          new long[] {0L}, new Object[0], 64);
      boolean offOk = roff.fiber().r[0] instanceof Con.W1 w2 && w2.w0 == 99L;
      check("w17: catch parity across the kill switch",
          roff.status() == Abi.DONE && offOk, "st=" + roff.status() + " r0=" + roff.fiber().r[0]);
    } catch (Throwable t) {
      check("w17: catch through SCC", false, String.valueOf(t));
    }
  }

  /**
   * A non-tail suspending call inside a member: the callee yields mid-call,
   * the yield propagates out of {@code scc$} with the member frame pushed,
   * and resume completes the member and tails back into the SCC with the
   * exact result (INV-STACK-001..005).
   */
  private static void nonTailSuspension() {
    try {
      String module = "W17S";
      Ident sA = gid("u", module, "sA");
      Ident sB = gid("u", module, "sB");
      Ident tick = gid("u", module, "tick");
      Ident go = gid("u", module, "goS");
      Ident n = lid("w17sn");
      Ident acc = lid("w17sacc");
      Ident dum = lid("w17sdum");
      Ident t = lid("w17st");
      Ident k = lid("w17sk");
      Ident nm = lid("w17snm");
      Ident ap = lid("w17sap");
      Ident tk = lid("w17stk");
      Ident z = lid("w17sz");
      Ident zb = gid("u", module, "zbS");
      // tick(k, z): self-recursive countdown; the ignored LIFTED parameter
      // keeps it a heap-stateful loop the $pure worker cannot absorb, so it
      // really yields mid-call across fuel quanta.
      Bind tickBind = fun(tick, List.of(localBinder(k, INT), localBinder(z, LIFTED)), INT,
          ifOne(varLitOp("==#", k, "0"), t, new LitE(intLit("1")),
              primCase(varLitOp("-#", k, "1"), nm,
                  defaultAlt(new App(tick, List.of(new VarArg(nm), new VarArg(z)))))));
      // sA: tick(200, zb) in non-tail position, then tail to sB.
      Expr sATail = primCase(new App(tick, List.of(new LitArg(intLit("200")), new VarArg(zb))),
          tk,
          defaultAlt(primCase(varLitOp("-#", n, "1"), nm,
              defaultAlt(primCase(varOp("+#", acc, tk), ap,
                  defaultAlt(new App(sB, List.of(new VarArg(nm), new VarArg(ap)))))))));
      Bind aBind = fun(sA, List.of(localBinder(n, INT), localBinder(acc, INT)), INT,
          ifOne(varLitOp("==#", n, "0"), t, new App(acc, List.of()), sATail));
      Expr sBStep = primCase(varLitOp("-#", n, "1"), nm,
          defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
              defaultAlt(new App(sA, List.of(new VarArg(nm), new VarArg(ap)))))));
      Bind bBind = fun(sB, List.of(localBinder(n, INT), localBinder(acc, INT)), INT,
          ifOne(varLitOp("==#", n, "0"), t, new App(acc, List.of()), sBStep));
      Bind goBind = fun(go, List.of(localBinder(dum, INT)), INT,
          new App(sA, List.of(new VarArg(dum), new LitArg(intLit("0")))));
      Bind zbBind = staticCon(zb, boxId(module), List.of(new LitArg(intLit("7"))));
      Map<String, Constructor> ctors = Map.of(boxId(module).key(), boxCtor(module));
      Doc doc = docOf(module,
          List.of(new BindGroup(false, List.of(zbBind, tickBind)),
              new BindGroup(true, List.of(aBind, bBind)),
              new BindGroup(false, List.of(goBind))),
          ctors);
      Compiled on = compileWithIsolated(doc, true);
      Compiled off = compileWithIsolated(doc, false);
      checkLoader(on, "w17s enabled module");
      check("w17: suspend module emits one scc$ method", sccMethods(on.bytes()).size() == 1,
          "found " + sccMethods(on.bytes()).size());
      // sA(3,0): tick -> sB(2,1) -> sA(1,2) -> tick -> sB(0,3) -> 3.
      RunResult ron = runEntry(on, module, "goS", 1, List.of("int"), List.of("int"),
          new long[] {3L}, new Object[0], 64);
      check("w17: suspended run reaches DONE", ron.status() == Abi.DONE, "st=" + ron.status()
          + " fault=" + ron.fiber().faultMessage());
      check("w17: suspension yielded mid-SCC", ron.yields() > 0, "yields=" + ron.yields());
      check("w17: suspended result is exact", ron.fiber().w[0] == 3L, "w0=" + ron.fiber().w[0]);
      RunResult roff = runEntry(off, module, "goS", 1, List.of("int"), List.of("int"),
          new long[] {3L}, new Object[0], 64);
      check("w17: suspension parity across the kill switch",
          roff.status() == Abi.DONE && roff.fiber().w[0] == 3L,
          "st=" + roff.status() + " w0=" + roff.fiber().w[0]);
    } catch (Throwable t) {
      check("w17: non-tail suspension", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Test 4: benchmark

  /**
   * Warm {@code ns/op} comparison of a 3-state mutual tail-call countdown
   * ({@code 1_000_000} transitions) with the supermethod on vs off. The
   * hot cross-function tails stay in one JVM method (goto) when enabled
   * and bounce through the {@code Dispatcher} when disabled.
   *
   * <p>W17-HF2: the base case boxes the accumulator once per run so the
   * members stay allocating (and hence SCC-owned) now that mutual/self
   * {@code $pureRec} recursion is excluded from {@code scc$} plans. The
   * hot countdown loop itself is unchanged primop word arithmetic, and the
   * driver unboxes, so the measured transitions and all assertions below
   * keep their meaning.
   */
  private static Doc benchDoc(String module) {
    Ident box = boxId(module);
    Ident a = gid("u", module, "tA");
    Ident b = gid("u", module, "tB");
    Ident c = gid("u", module, "tC");
    Ident go = gid("u", module, "goP");
    Ident n = lid("w17pn");
    Ident acc = lid("w17pacc");
    Ident dum = lid("w17pdum");
    Ident t = lid("w17pt");
    Ident nm = lid("w17pnm");
    Ident ap = lid("w17pap");
    Ident w = lid("w17pw");
    Ident v = lid("w17pv");
    java.util.function.BiFunction<Ident, Expr, Expr> stepTo = (target, cont) -> primCase(
        varLitOp("-#", n, "1"), nm,
        defaultAlt(primCase(varLitOp("+#", acc, "1"), ap,
            defaultAlt(new App(target, List.of(new VarArg(nm), new VarArg(ap)))))));
    Bind aBind = fun(a, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            stepTo.apply(b, null)));
    Bind bBind = fun(b, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            stepTo.apply(c, null)));
    Bind cBind = fun(c, List.of(localBinder(n, INT), localBinder(acc, INT)), LIFTED,
        ifOne(varLitOp("==#", n, "0"), t,
            new ConE(box, List.of(new VarArg(acc)), List.of(INT)),
            stepTo.apply(a, null)));
    Bind goBind = fun(go, List.of(localBinder(dum, INT)), INT,
        new CaseE(new App(a, List.of(new VarArg(dum), new LitArg(intLit("0")))),
            localBinder(w, LIFTED), new AltType("alg", 0, null, null),
            List.of(new Alt("data", box, null, List.of(localBinder(v, INT)),
                new App(v, List.of())))));
    Map<String, Constructor> ctors = Map.of(box.key(), boxCtor(module));
    return docOf(module, List.of(new BindGroup(true, List.of(aBind, bBind, cBind)),
        new BindGroup(false, List.of(goBind))), ctors);
  }

  private static long timeEntry(Compiled c, String module, long n) throws Exception {
    Info info = linkEntry(c, module, "goP", 1, List.of("int"), List.of("int"));
    // Warmup (JIT + inline caches) before measuring.
    for (int i = 0; i < 2; i++) {
      Fiber f = freshFiber(Abi.DEFAULT_FUEL);
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = n;
      f.next = info;
      RunResult r = runToDone(f);
      if (r.status() != Abi.DONE || r.fiber().w[0] != n) {
        throw new IllegalStateException("bench wrong result w0=" + r.fiber().w[0]);
      }
    }
    long best = Long.MAX_VALUE;
    for (int i = 0; i < 3; i++) {
      Fiber f = freshFiber(Abi.DEFAULT_FUEL);
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = n;
      f.next = info;
      long start = System.nanoTime();
      RunResult r = runToDone(f);
      long took = System.nanoTime() - start;
      if (r.status() != Abi.DONE || r.fiber().w[0] != n) {
        throw new IllegalStateException("bench wrong result w0=" + r.fiber().w[0]);
      }
      best = Math.min(best, took);
    }
    return best;
  }

  private static void benchmark() {
    try {
      String module = "W17P";
      long n = 1_000_000L;
      Doc doc = benchDoc(module);
      Compiled on = compileWithIsolated(doc, true);
      Compiled off = compileWithIsolated(doc, false);
      checkLoader(on, "w17p enabled module");
      check("w17: bench module emits one scc$ method", sccMethods(on.bytes()).size() == 1,
          "found " + sccMethods(on.bytes()).size());
      check("w17: bench module forwarders cover all members",
          sccForwarders(on.bytes()).size() == 3, "found " + sccForwarders(on.bytes()).size());
      long onNs = timeEntry(on, module, n);
      long offNs = timeEntry(off, module, n);
      double onOp = (double) onNs / n;
      double offOp = (double) offNs / n;
      double speedup = offOp / onOp;
      System.out.println(String.format(
          "w17: bench scc=on %.2f ns/op, scc=off %.2f ns/op, speedup %.2fx (%d transitions)",
          onOp, offOp, speedup, n));
      check("w17: bench enabled result sane", onNs > 0 && offNs > 0, "non-positive time");
    } catch (Throwable t) {
      check("w17: benchmark", false, String.valueOf(t));
    }
  }
}
