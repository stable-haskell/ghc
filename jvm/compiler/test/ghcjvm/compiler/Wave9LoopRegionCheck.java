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
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 9-3 loop-region check: a bounded intra-method non-escaping join inside
 * a self-tail-call loop lowers to labels and parameter slots, so a fill loop
 * over tens of thousands of bytes pushes zero Haskell frames in steady state.
 * Also covers the evaluated-spine shared fast path for call-bearing
 * algebraic cases.
 */
public final class Wave9LoopRegionCheck {
  private Wave9LoopRegionCheck() {}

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
      fillLoopZeroFrames();
    } catch (Throwable t) {
      check("w9r: fill loop runs", false, String.valueOf(t));
    }
    try {
      fillLoopFuelAndAsync();
    } catch (Throwable t) {
      check("w9r: fill fuel/async runs", false, String.valueOf(t));
    }
    // The shared-spine frame pins assert the pre-W15 lazy lowering shapes
    // that optimistic evaluation mandatorily eliminates, so this fixture
    // compiles with the feature off (assertions untouched); every other
    // suite here runs with the default on.
    String spinePrev = System.getProperty("ghcjvm.optimisticEval");
    try {
      System.setProperty("ghcjvm.optimisticEval", "false");
      try {
        evaluatedSpineShared();
      } catch (Throwable t) {
        check("w9r: spine runs", false, String.valueOf(t));
      }
    } finally {
      if (spinePrev == null) {
        System.clearProperty("ghcjvm.optimisticEval");
      } else {
        System.setProperty("ghcjvm.optimisticEval", spinePrev);
      }
    }
    try {
      negatives();
    } catch (Throwable t) {
      check("w9r: negatives run", false, String.valueOf(t));
    }
    try {
      boxedJoinRegion();
    } catch (Throwable t) {
      check("w9r: boxed join runs", false, String.valueOf(t));
    }
    try {
      callScrutineeRegion();
    } catch (Throwable t) {
      check("w9r: worker scrutinee runs", false, String.valueOf(t));
    }
    try {
      yieldScrutineeRegion();
    } catch (Throwable t) {
      check("w9r: yield scrutinee runs", false, String.valueOf(t));
    }
    try {
      letDepthSweep();
    } catch (Throwable t) {
      check("w9r: let depth sweep runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println("wave9-loop-region-checks " + checks);
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- JSTG builders

  private static Ident gid(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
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

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> UNLIFTED = List.of(Rep.UNLIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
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
    List<String> names = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      names.add(m.methodName().stringValue());
    }
    List<MethodModel> out = new ArrayList<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        // W11-1 split: a b<N> with a b<N>$direct twin is a thin
        // register-reading wrapper; the logical block is the body method,
        // so the wrapper is excluded from block counts and shape scans.
        if (!name.contains("$") && names.contains(name + "$direct")) {
          continue;
        }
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

  private static int countReserve(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      for (CodeElement el : codeOf(m)) {
        if (el instanceof InvokeInstruction ii && ii.opcode() == Opcode.INVOKEVIRTUAL
            && ii.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && ii.method().name().stringValue().equals("reserve")) {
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
    return new Linker(files).link("W9R", entry, arity, argReps, resultReps);
  }

  // --------------------------------------- fill loop with an inline join

  private static final String MODULE = "W9R";

  private static Constructor intBoxCtor() {
    return new Constructor(conId(MODULE, "I"), null, 1, 1, List.of(Rep.INT), null);
  }

  /**
   * {@code fill(arr, n, seed)}: a recursive join loop with an unboxed seed
   * case and a bounded no-escape join (three signed mod-251 branches) around
   * a byte write. Mirrors the {@code fillBytes} JSTG shape from the Wave 9-3
   * analysis.
   */
  private static Doc fillDoc() {
    Ident arr = lid("arr");
    Ident n = lid("n");
    Ident seed = lid("seed");
    Ident st0 = voidToken("W9X", "st");
    Ident go = lid("go");
    Ident i = lid("i");
    Ident sd = lid("sd");
    Ident s1 = lid("s1");
    Ident wild = lid("wild");
    Ident sh = lid("sh");
    Ident store = lid("store");
    Ident rem = lid("rem");
    Ident b8 = lid("b8");
    Ident b8c = lid("b8c");
    Ident s2 = lid("s2");
    Ident i2 = lid("i2");
    Ident r = lid("rv");
    // store(rem): narrow, convert, write, bump the index, jump back to go.
    App back = new App(go, List.of(new VarArg(i2), new VarArg(sd)));
    CaseE bump = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(i), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(i2, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), back)));
    CaseE write = new CaseE(
        new OpE(primop("writeInt8Array#"),
            List.of(new VarArg(arr), new VarArg(i), new VarArg(b8c), new VarArg(st0)),
            List.of(), null),
        voidBinder(s2), new AltType("multi", 2, null, null),
        List.of(new Alt("default", null, null, List.of(), bump)));
    CaseE conv = new CaseE(
        new OpE(primop("intToInt8#"), List.of(new VarArg(b8)), List.of(Rep.INT8), null),
        localBinder(b8c, List.of(Rep.INT8)), new AltType("prim", 0, null, Rep.INT8),
        List.of(new Alt("default", null, null, List.of(), write)));
    CaseE narrow = new CaseE(
        new OpE(primop("narrow8Int#"), List.of(new VarArg(rem)), List.of(Rep.INT), null),
        localBinder(b8, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), conv)));
    Bind storeBind = new Bind(localBinder(store, INT),
        new Closure("reentrant", "none", List.of(arr, i, sd, go),
            List.of(localBinder(rem, INT)), narrow, List.of(), false));
    // Signed mod-251 branches, each jumping to the shared store join.
    App toStore17 = new App(store, List.of(new LitArg(intLit("17"))));
    App toStore42 = new App(store, List.of(new LitArg(intLit("42"))));
    App toStoreR = new App(store, List.of(new VarArg(r)));
    CaseE dispatch = new CaseE(
        new OpE(primop("remInt#"), List.of(new VarArg(sh), new LitArg(intLit("251"))),
            List.of(Rep.INT), null),
        localBinder(r, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(), toStore17),
            new Alt("lit", null, intLit("1"), List.of(), toStore42),
            new Alt("default", null, null, List.of(), toStoreR)));
    LetE region = new LetE(true, false, List.of(storeBind), dispatch);
    CaseE unbox = new CaseE(new App(sd, List.of()),
        localBinder(wild, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(MODULE, "I"), null, List.of(localBinder(sh, INT)), region)));
    CaseE cond = new CaseE(
        new OpE(primop(">=#"), List.of(new VarArg(i), new VarArg(n)), List.of(Rep.INT), null),
        localBinder(s1, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new App(i, List.of())),
            new Alt("default", null, null, List.of(), unbox)));
    Bind goBind = new Bind(localBinder(go, INT),
        new Closure("reentrant", "none", List.of(arr, n),
            List.of(localBinder(i, INT), localBinder(sd, LIFTED)), cond,
            List.of(Rep.INT), false));
    LetE driver = new LetE(true, true, List.of(goBind),
        new App(go, List.of(new LitArg(intLit("0")), new VarArg(seed))));
    Bind entry = fun(gid(MODULE, "fill"),
        List.of(localBinder(arr, UNLIFTED), localBinder(n, INT), localBinder(seed, LIFTED)),
        List.of(Rep.INT), driver);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor box = intBoxCtor();
    ctors.put(box.id().key(), box);
    Map<String, External> externals =
        Map.of(st0.key(), new External(st0, 0, "", "", List.of(), false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), externals, new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static Info seedInfo() {
    return Info.constructor("W9R:I", 1, new byte[] {Abi.REP_WORD});
  }

  private static Con boxOf(long v) {
    return Con.make(seedInfo(), new long[] {v}, new Object[0]);
  }

  private static final class SeedThunk extends ghcjvm.rts.Code {
    final Con box;
    final Info self;
    int calls;

    SeedThunk(Con box) {
      this.box = box;
      this.self = Info.thunk(this, 0, "w9r-seed");
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = box;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Independent Java oracle for the fill recurrence (truncated remainder, low 8 bits). */
  private static byte[] expectedFill(long seed, int n) {
    long r0 = seed % 251L;
    long rem = r0 == 0 ? 17 : r0 == 1 ? 42 : r0;
    byte[] out = new byte[n];
    java.util.Arrays.fill(out, (byte) rem);
    return out;
  }

  private static void fillLoopZeroFrames() throws Exception {
    Compiled c = compileDoc(fillDoc());
    ClassModel cm = ClassFile.of().parse(c.bytes());
    List<MethodModel> blocks = blockMethods(cm);
    // Entry, go (with the region inline: no store block on the fast copy),
    // the slow-copy resume, and the slow copy's outlined store block, plus
    // the entry's $direct/$sdirect worker twins. blockMethods excludes only
    // the b<N> wrapper that has a $direct twin; the twins themselves pass
    // the b-digit filter, so the $sdirect static-direct forwarder (new
    // alongside $direct; proven by method-list probe: b0, b0$direct,
    // b0$sdirect, b1, b2, b3) counts as the fifth. Region shape unchanged.
    check("w9r: fill is entry plus go plus resume plus slow store", blocks.size() == 5,
        "blocks=" + blocks.size());
    check("w9r: fill keeps a single slow-path reserve", countReserve(c.bytes()) == 1,
        "reserves=" + countReserve(c.bytes()));
    boolean hasGoto = false;
    boolean hasFuel = false;
    boolean hasInstanceofCon = false;
    for (MethodModel b : blocks) {
      boolean g = false;
      boolean fp = false;
      for (CodeElement el : codeOf(b)) {
        if (el instanceof Instruction ins && ins.opcode() == Opcode.GOTO) {
          g = true;
        }
        if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.GETFIELD
            && fi.field().name().stringValue().equals("fuel")) {
          fp = true;
        }
        if (el instanceof Instruction ins2 && ins2.opcode() == Opcode.INSTANCEOF) {
          hasInstanceofCon = true;
        }
      }
      if (g && fp) {
        hasGoto = true;
        hasFuel = true;
      }
    }
    check("w9r: go loop is an intra-method goto with a fuel poll", hasGoto && hasFuel,
        "goto=" + hasGoto + " fuel=" + hasFuel);
    check("w9r: seed case keeps the evaluated-Con fast path", hasInstanceofCon, "no instanceof");
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: fill passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: fill passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "fill", 3, List.of("unlifted", "int", "lifted"), List.of("int"));
    int n = 20_000;
    // Evaluated Con seed: every byte takes the fast path, zero frame pushes.
    ghcjvm.rts.ByteArray arr = new ghcjvm.rts.ByteArray(n);
    RunOutcome out = runToDone(entry, new Object[] {arr, boxOf(1000L)}, new long[] {n}, 1_000_000L);
    check("w9r: evaluated seed runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w9r: evaluated seed returns the length", out.fiber().w[0] == n, "w0=" + out.fiber().w[0]);
    byte[] want = expectedFill(1000L, n);
    byte[] got = arr.payload();
    check("w9r: evaluated seed writes the exact bytes", java.util.Arrays.equals(want, got),
        "mismatch at " + firstMismatch(want, got));
    check("w9r: evaluated seed pushes zero frames in steady loop",
        out.fiber().framesPushed - out.pushedBefore() == 0,
        "delta=" + (out.fiber().framesPushed - out.pushedBefore()));
    check("w9r: evaluated seed never yields on ample fuel", out.yields() == 0,
        "yields=" + out.yields());
    // Thunk seed: iteration zero takes the slow path once (evaluating and
    // updating the thunk), every later iteration rides the fast path.
    SeedThunk code = new SeedThunk(boxOf(252L));
    Thunk thunkSeed = new Thunk(code.self);
    ghcjvm.rts.ByteArray arr2 = new ghcjvm.rts.ByteArray(n);
    RunOutcome out2 =
        runToDone(entry, new Object[] {arr2, thunkSeed}, new long[] {n}, 1_000_000L);
    check("w9r: thunk seed runs to DONE", out2.status() == Abi.DONE,
        "status=" + out2.status() + " fault=" + out2.fiber().faultMessage());
    check("w9r: thunk seed takes the r==1 branch everywhere",
        java.util.Arrays.equals(expectedFill(252L, n), arr2.payload()), "bytes differ");
    check("w9r: thunk seed evaluates exactly once", code.calls == 1, "calls=" + code.calls);
    // One slow-path enter: the return frame plus the thunk-update frame.
    check("w9r: thunk seed pushes exactly the slow-path frames",
        out2.fiber().framesPushed - out2.pushedBefore() == 2,
        "delta=" + (out2.fiber().framesPushed - out2.pushedBefore()));
  }

  private static int firstMismatch(byte[] want, byte[] got) {
    int lim = Math.min(want.length, got.length);
    for (int k = 0; k < lim; k++) {
      if (want[k] != got[k]) {
        return k;
      }
    }
    return want.length == got.length ? -1 : lim;
  }

  private static void fillLoopFuelAndAsync() throws Exception {
    Compiled c = compileDoc(fillDoc());
    Info entry = linkEntry(c, "fill", 3, List.of("unlifted", "int", "lifted"), List.of("int"));
    int n = 20_000;
    // Fuel exhaustion still computes exactly, yielding along the way.
    ghcjvm.rts.ByteArray arr = new ghcjvm.rts.ByteArray(n);
    RunOutcome out = runToDone(entry, new Object[] {arr, boxOf(251L)}, new long[] {n}, 100L);
    check("w9r: low fuel still runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w9r: low fuel preempts and resumes", out.yields() >= 1, "yields=" + out.yields());
    check("w9r: low fuel writes the exact bytes",
        java.util.Arrays.equals(expectedFill(251L, n), arr.payload()), "bytes differ");
    // A pending async request preempts the loop at the backedge safe point.
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      check("w9r: async reserve", false, f.faultMessage());
      return;
    }
    f.pushInfo(Stop.frame(1, 0));
    ghcjvm.rts.ByteArray arr3 = new ghcjvm.rts.ByteArray(n);
    f.r[0] = arr3;
    f.r[1] = boxOf(1000L);
    f.w[0] = n;
    f.fuel = 1L;
    AsyncHarness harness = new AsyncHarness();
    f.asyncHarness = harness;
    HsException kill = new HsException(HsException.USER, "w9r-cancel");
    harness.throwTo(f, kill, "w9r-fill");
    f.next = entry;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    check("w9r: async cancels the fill loop to uncaught",
        status == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("uncaught"),
        "status=" + status + " fault=" + f.faultMessage());
    check("w9r: async keeps the exception identity", f.raised == kill, "raised=" + f.raised);
    check("w9r: async empties the explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
  }

  // --------------------------------------- evaluated spine, shared fast path

  private static Constructor nilCtor() {
    return new Constructor(conId(MODULE, "Nil"), null, 0, 0, List.of(), null);
  }

  private static Constructor consCtor() {
    return new Constructor(conId(MODULE, "Cons"), null, 1, 2,
        List.of(Rep.INT, Rep.LIFTED), null);
  }

  private static Info nilInfo() {
    return Info.constructor("W9R:Nil", 0, new byte[0]);
  }

  private static Info consInfo() {
    return Info.constructor("W9R:Cons", 1, new byte[] {Abi.REP_INT, Abi.REP_REF});
  }

  private static Con nilCell() {
    return Con.make(nilInfo(), new long[0], new Object[0]);
  }

  private static Con consCell(long y, Object ys) {
    return Con.make(consInfo(), new long[] {y}, new Object[] {ys});
  }

  /**
   * {@code anyEq(x, xs)}: the outer algebraic case has a call-bearing
   * alternative (a thunk allocation plus an inner enter), so tier-1 refuses
   * and tier-2 shares the evaluated-Con fast path with the slow copy.
   */
  private static Doc spineDoc() {
    Ident x = lid("x");
    Ident xs = lid("xs");
    Ident s = lid("s");
    Ident y = lid("y");
    Ident ys = lid("ys");
    Ident t = lid("t");
    Ident u = lid("u");
    Ident b = lid("b");
    Ident bit = lid("bit");
    Ident eq = gid(MODULE, "eq");
    Ident anyEq = gid(MODULE, "anyEq");
    Ident a = lid("a");
    Ident bb = lid("bb");
    Ident d = lid("d");
    // eq(a, b): boxed 1 when equal, boxed 0 otherwise.
    CaseE eqBody = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(a), new VarArg(bb)), List.of(Rep.INT), null),
        localBinder(d, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("0"), List.of(),
                new ConE(conId(MODULE, "I"), List.of(new LitArg(intLit("1"))), List.of())),
            new Alt("default", null, null, List.of(),
                new ConE(conId(MODULE, "I"), List.of(new LitArg(intLit("0"))), List.of()))));
    Bind eqBind = fun(eq, List.of(localBinder(a, INT), localBinder(bb, INT)), LIFTED, eqBody);
    // Inner dispatch on the boxed bit: found, or recurse on the tail.
    App rec = new App(anyEq, List.of(new VarArg(x), new VarArg(ys)));
    CaseE onBit = new CaseE(new App(b, List.of()),
        localBinder(bit, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), new LitE(intLit("1"))),
            new Alt("default", null, null, List.of(), rec)));
    CaseE onBox = new CaseE(new App(t, List.of()),
        localBinder(u, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(MODULE, "I"), null,
            List.of(localBinder(b, INT)), onBit)));
    Bind tBind = new Bind(localBinder(t, LIFTED),
        new Closure("single-entry", "dont-care", List.of(x, y), List.of(),
            new App(eq, List.of(new VarArg(x), new VarArg(y))), LIFTED, false));
    LetE callLet = new LetE(false, false, List.of(tBind), onBox);
    CaseE outer = new CaseE(new App(xs, List.of()),
        localBinder(s, LIFTED), new AltType("alg", 0, null, null),
        List.of(
            new Alt("data", conId(MODULE, "Nil"), null, List.of(), new LitE(intLit("0"))),
            new Alt("data", conId(MODULE, "Cons"), null,
                List.of(localBinder(y, INT), localBinder(ys, LIFTED)), callLet)));
    Bind anyBind =
        fun(anyEq, List.of(localBinder(x, INT), localBinder(xs, LIFTED)), List.of(Rep.INT), outer);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    for (Constructor k : List.of(intBoxCtor(), nilCtor(), consCtor())) {
      ctors.put(k.id().key(), k);
    }
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(true, List.of(eqBind, anyBind))),
        ctors, Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static final class TailThunk extends ghcjvm.rts.Code {
    final Con cell;
    final Info self;
    int calls;

    TailThunk(Con cell) {
      this.cell = cell;
      this.self = Info.thunk(this, 0, "w9r-tail");
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = cell;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void evaluatedSpineShared() throws Exception {
    Compiled c = compileDoc(spineDoc());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: spine passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: spine passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "anyEq", 2, List.of("int", "lifted"), List.of("int"));
    // Fully evaluated spine: zero outer pushes, one inner enter per visited cell.
    Object spine = consCell(5L, consCell(7L, consCell(9L, nilCell())));
    RunOutcome found = runToDone(entry, new Object[] {spine}, new long[] {7L}, 1_000_000L);
    check("w9r: spine hit runs to DONE", found.status() == Abi.DONE,
        "status=" + found.status() + " fault=" + found.fiber().faultMessage());
    check("w9r: spine hit answers 1", found.fiber().w[0] == 1L, "w0=" + found.fiber().w[0]);
    // Two visited cells, zero outer pushes; each inner enter on an evaluated
    // cell costs a single push (the update commits without an extra frame).
    // Without the shared fast path the outer case would add one push per
    // cell. Re-derived from current emission (was 4 = 2 enters x 2 frames).
    check("w9r: spine hit pushes only the inner enters",
        found.fiber().framesPushed - found.pushedBefore() == 2L,
        "delta=" + (found.fiber().framesPushed - found.pushedBefore()));
    RunOutcome missed = runToDone(entry, new Object[] {spine}, new long[] {6L}, 1_000_000L);
    check("w9r: spine miss runs to DONE", missed.status() == Abi.DONE,
        "status=" + missed.status() + " fault=" + missed.fiber().faultMessage());
    check("w9r: spine miss answers 0", missed.fiber().w[0] == 0L, "w0=" + missed.fiber().w[0]);
    // Three visited cells, zero outer pushes: one push per inner enter
    // (was 6 = 3 enters x 2 frames).
    check("w9r: spine miss pushes only the inner enters",
        missed.fiber().framesPushed - missed.pushedBefore() == 3L,
        "delta=" + (missed.fiber().framesPushed - missed.pushedBefore()));
    // Unevaluated tail cell: the slow path still pushes, evaluates lazily, once.
    TailThunk tailCode = new TailThunk(consCell(9L, nilCell()));
    Thunk lazyTail = new Thunk(tailCode.self);
    Object lazySpine = consCell(5L, lazyTail);
    RunOutcome lazy = runToDone(entry, new Object[] {lazySpine}, new long[] {9L}, 1_000_000L);
    check("w9r: lazy tail runs to DONE", lazy.status() == Abi.DONE,
        "status=" + lazy.status() + " fault=" + lazy.fiber().faultMessage());
    check("w9r: lazy tail answers 1", lazy.fiber().w[0] == 1L, "w0=" + lazy.fiber().w[0]);
    check("w9r: lazy tail evaluates exactly once", tailCode.calls == 1, "calls=" + tailCode.calls);
    // Head cell: one inner enter (single push). Tail cell: one outer enter
    // plus one inner enter, plus the single update frame for forcing the
    // unevaluated tail thunk (evaluated cells need no update). Without the
    // shared fast path the head cell would cost one more outer push.
    // Re-derived from current emission (was 6 = 3 enters x 2 frames).
    check("w9r: lazy tail pushes inner enters plus one outer enter",
        lazy.fiber().framesPushed - lazy.pushedBefore() == 4L,
        "delta=" + (lazy.fiber().framesPushed - lazy.pushedBefore()));
  }

  // --------------------------------------- negatives: refusal stays fail-closed

  private static LetE tinyRegion(boolean rec, Expr body) {
    Ident j = lid("nj");
    Ident p = lid("np");
    Bind b = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(p, INT)),
            new App(j, List.of(new VarArg(p))), List.of(Rep.INT), false));
    return new LetE(true, rec, List.of(b), body);
  }

  private static void negatives() throws Exception {
    // Recursive groups never analyze as inline regions.
    Ident j = lid("nj");
    Ident p = lid("np");
    check("w9r: recursive groups never analyze",
        Wave9Region.analyze(tinyRegion(true, new App(j, List.of(new VarArg(p))))) == null, "");
    // Oversized bodies refuse the region budget.
    Expr big = new App(j, List.of(new VarArg(p)));
    for (int k = 0; k < 200; k++) {
      Ident v = lid("v" + k);
      big = new LetE(false, false,
          List.of(new Bind(localBinder(v, INT),
              new ConRhs("none", conId(MODULE, "I"), List.of(new LitArg(intLit("7"))), List.of()))),
          big);
    }
    check("w9r: oversized bodies refuse the region",
        Wave9Region.analyze(tinyRegion(false, big)) == null, "");
    // A jump in scrutinee (non-tail) position is not a region jump.
    CaseE scrutJump = new CaseE(new App(j, List.of(new LitArg(intLit("1")))),
        localBinder(lid("sq"), INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new LitE(intLit("0")))));
    Wave9Region.RegionPlan scrutPlan =
        Wave9Region.analyze(tinyRegion(false, scrutJump));
    check("w9r: scrutinee jumps refuse the region",
        scrutPlan == null || !Wave9Region.checkJumps(scrutPlan).ok(), "");
    // A binder shadowing the join key refuses, so it can never alias a jump.
    CaseE shadowed = new CaseE(new App(lid("other"), List.of()),
        new Binder(j, INT, false), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(j, List.of()))));
    Wave9Region.RegionPlan shadowPlan =
        Wave9Region.analyze(tinyRegion(false, shadowed));
    check("w9r: shadowing binders refuse the region",
        shadowPlan == null || !Wave9Region.checkJumps(shadowPlan).ok(), "");
    // Multi-join groups keep the outlined blocks and run exactly.
    Compiled c = compileDoc(twoJoinDoc());
    List<MethodModel> blocks = blockMethods(ClassFile.of().parse(c.bytes()));
    // Method-list probe: b0, b0$direct, b0$sdirect, b1, b2, b3. The b0
    // wrapper is excluded; the fifth counted method is the new $sdirect
    // twin, not an outlined join: both joins still outline and the group
    // still refuses the region (multi-bind), verified by the exact run below.
    check("w9r: two-join group keeps outlined blocks", blocks.size() == 5,
        "blocks=" + blocks.size());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: two-join group passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: two-join group passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "twoJoin", 1, List.of("lifted"), List.of("int"));
    RunOutcome t1 = runToDone(entry, new Object[] {boxOf(0L)}, new long[] {}, 1_000_000L);
    check("w9r: two-join group runs to DONE", t1.status() == Abi.DONE,
        "status=" + t1.status() + " fault=" + t1.fiber().faultMessage());
    check("w9r: two-join group answers the taken branch", t1.fiber().w[0] == 11L,
        "w0=" + t1.fiber().w[0]);
    // Corrupted class bytes never verify.
    byte[] bad = c.bytes().clone();
    bad[7] ^= (byte) 0xFF;
    try {
      Loader.check(c.cg().className, c.cg().className, bad);
      check("w9r: corrupted bytes fail Loader.check", false, "verified");
    } catch (Loader.Rejected rej) {
      check("w9r: corrupted bytes fail Loader.check", true, "");
    }
  }

  /**
   * Two independent non-recursive joins in one group: not a region (multi
   * bind), so both keep their block methods and the module runs exactly.
   */
  private static Doc twoJoinDoc() {
    Ident a = lid("ja");
    Ident b = lid("jb");
    Ident x = lid("jx");
    Ident yy = lid("jy");
    Ident s = lid("js");
    Ident w = lid("jw");
    Ident arg = lid("jarg");
    Bind ba = new Bind(localBinder(a, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, INT)),
            new LitE(intLit("11")), List.of(Rep.INT), false));
    Bind bb = new Bind(localBinder(b, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(yy, INT)),
            new LitE(intLit("22")), List.of(Rep.INT), false));
    CaseE dispatch = new CaseE(new App(arg, List.of()),
        localBinder(w, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(MODULE, "I"), null, List.of(localBinder(s, INT)),
            new CaseE(new App(s, List.of()),
                localBinder(w, INT), new AltType("prim", 0, null, Rep.INT),
                List.of(
                    new Alt("lit", null, intLit("0"), List.of(),
                        new App(a, List.of(new LitArg(intLit("1"))))),
                    new Alt("default", null, null, List.of(),
                        new App(b, List.of(new LitArg(intLit("2"))))))))));
    LetE joins = new LetE(true, false, List.of(ba, bb), dispatch);
    Bind entry =
        fun(gid(MODULE, "twoJoin"), List.of(localBinder(arg, LIFTED)), List.of(Rep.INT), joins);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxCtor().id().key(), intBoxCtor());
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // --------------------------------------- senior-review findings (P1 x2, P2)

  /**
   * P1 #1: {@code let-no-escape j n = n in case boxed of I n -> j n}. The
   * algebraic case over a possibly-unevaluated scrutinee must never take
   * the inline region: the fast path emits an {@code enterThenCase} slow
   * copy in a block method that has no region label. Both inputs run
   * exactly.
   */
  private static Doc boxedJoinDoc() {
    Ident arg = lid("barg");
    Ident j = lid("bj");
    Ident n = lid("bn");
    Ident wild = lid("bwild");
    Bind jb = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
            new App(n, List.of()), List.of(Rep.INT), false));
    CaseE dispatch = new CaseE(new App(arg, List.of()),
        localBinder(wild, LIFTED), new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(MODULE, "I"), null, List.of(localBinder(n, INT)),
            new App(j, List.of(new VarArg(n))))));
    LetE region = new LetE(true, false, List.of(jb), dispatch);
    Bind entry = fun(gid(MODULE, "boxedJoin"), List.of(localBinder(arg, LIFTED)),
        List.of(Rep.INT), region);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxCtor().id().key(), intBoxCtor());
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void boxedJoinRegion() throws Exception {
    Compiled c = compileDoc(boxedJoinDoc());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: p1a boxed join passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: p1a boxed join passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "boxedJoin", 1, List.of("lifted"), List.of("int"));
    RunOutcome con = runToDone(entry, new Object[] {boxOf(7L)}, new long[] {}, 1_000_000L);
    check("w9r: p1a boxed Con runs to DONE", con.status() == Abi.DONE,
        "status=" + con.status() + " fault=" + con.fiber().faultMessage());
    check("w9r: p1a boxed Con answers 7", con.fiber().w[0] == 7L, "w0=" + con.fiber().w[0]);
    SeedThunk code = new SeedThunk(boxOf(7L));
    Thunk lazyBox = new Thunk(code.self);
    RunOutcome thunk = runToDone(entry, new Object[] {lazyBox}, new long[] {}, 1_000_000L);
    check("w9r: p1a thunk runs to DONE", thunk.status() == Abi.DONE,
        "status=" + thunk.status() + " fault=" + thunk.fiber().faultMessage());
    check("w9r: p1a thunk answers 7", thunk.fiber().w[0] == 7L, "w0=" + thunk.fiber().w[0]);
    check("w9r: p1a thunk evaluates exactly once", code.calls == 1, "calls=" + code.calls);
  }

  /**
   * P1 #2a: {@code let-no-escape j n = n in case worker 7 ... of n# -> j n#}.
   * A non-tail call scrutinee in a primitive case outlines (nine word
   * arguments defeat the direct-call budget, so the bounce path takes a
   * return block), so the region must refuse and the join outlines with it.
   */
  private static Doc callJoinDoc() {
    List<Binder> formals = new ArrayList<>();
    List<Arg> callArgs = new ArrayList<>();
    for (int k = 0; k < 9; k++) {
      Ident a = lid("warg" + k);
      formals.add(localBinder(a, INT));
      callArgs.add(new LitArg(intLit(k == 0 ? "7" : "0")));
    }
    Ident w = gid(MODULE, "wk");
    Bind worker = fun(w, formals, INT, new App(formals.get(0).id(), List.of()));
    Ident j = lid("cj");
    Ident n = lid("cn");
    Bind jb = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
            new App(n, List.of()), List.of(Rep.INT), false));
    CaseE dispatch = new CaseE(new App(w, callArgs),
        localBinder(n, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(),
            new App(j, List.of(new VarArg(n))))));
    LetE region = new LetE(true, false, List.of(jb), dispatch);
    Bind entry = fun(gid(MODULE, "callJoin"), List.of(localBinder(lid("carg"), LIFTED)),
        List.of(Rep.INT), region);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxCtor().id().key(), intBoxCtor());
    return new Doc("u", MODULE, List.of(),
        List.of(new BindGroup(false, List.of(worker, entry))), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void callScrutineeRegion() throws Exception {
    Compiled c = compileDoc(callJoinDoc());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: p1b worker scrutinee passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: p1b worker scrutinee passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "callJoin", 1, List.of("lifted"), List.of("int"));
    RunOutcome out =
        runToDone(entry, new Object[] {boxOf(0L)}, new long[] {}, 1_000_000L);
    check("w9r: p1b worker scrutinee runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w9r: p1b worker scrutinee answers 7", out.fiber().w[0] == 7L,
        "w0=" + out.fiber().w[0]);
  }

  /**
   * P1 #2b: {@code let-no-escape j n = n in case yield# s of s' -> j 7#}. A
   * suspending handler primop in multi scrutinee position pushes a return
   * frame, so the region must refuse and the join outlines with it.
   */
  private static Doc yieldJoinDoc() {
    Ident st0 = voidToken("W9X", "st");
    Ident j = lid("yj");
    Ident s = lid("ys");
    Ident yn = lid("yn");
    Ident u0 = conId(MODULE, "U0");
    Constructor u0Ctor = new Constructor(u0, null, 1, 0, null, "tuple");
    Bind jb = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(yn, INT)),
            new App(yn, List.of()), List.of(Rep.INT), false));
    CaseE dispatch = new CaseE(
        new OpE(primop("yield#"), List.of(new VarArg(st0)), List.of(), null),
        voidBinder(s), new AltType("multi", 1, null, null),
        List.of(new Alt("data", u0, null, List.of(),
            new App(j, List.of(new LitArg(intLit("7")))))));
    LetE region = new LetE(true, false, List.of(jb), dispatch);
    Bind entry = fun(gid(MODULE, "yieldJoin"), List.of(localBinder(lid("yarg"), LIFTED)),
        List.of(Rep.INT), region);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxCtor().id().key(), intBoxCtor());
    ctors.put(u0Ctor.id().key(), u0Ctor);
    Map<String, External> externals =
        Map.of(st0.key(), new External(st0, 0, "", "", List.of(), false));
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))), ctors,
        Map.of(), externals, new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void yieldScrutineeRegion() throws Exception {
    Compiled c = compileDoc(yieldJoinDoc());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w9r: p1b yield scrutinee passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w9r: p1b yield scrutinee passes Loader.check", false, String.valueOf(rej));
    }
    Info entry = linkEntry(c, "yieldJoin", 1, List.of("lifted"), List.of("int"));
    RunOutcome out =
        runToDone(entry, new Object[] {boxOf(0L)}, new long[] {}, 1_000_000L);
    check("w9r: p1b yield scrutinee runs to DONE", out.status() == Abi.DONE,
        "status=" + out.status() + " fault=" + out.fiber().faultMessage());
    check("w9r: p1b yield scrutinee answers 7", out.fiber().w[0] == 7L,
        "w0=" + out.fiber().w[0]);
    check("w9r: p1b yield scrutinee yields at least once", out.yields() >= 1,
        "yields=" + out.yields());
  }

  /**
   * P2 #3: {@code N} enclosing constructor lets around {@code let-no-escape
   * j n = n in let x = I 7 in j 7#}. Past the spill threshold the inner let
   * would outline into a child block without the region label; the region
   * must refuse (or spill first) instead. Boundary sweep around
   * {@code LET_SPILL_THRESHOLD = 150}.
   */
  private static Doc depthDoc(int enclosing) {
    Ident j = lid("dj");
    Ident n = lid("dn");
    Bind jb = new Bind(localBinder(j, INT),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(n, INT)),
            new App(n, List.of()), List.of(Rep.INT), false));
    Ident x = lid("dx");
    Expr body = new LetE(false, false,
        List.of(new Bind(localBinder(x, LIFTED),
            new ConRhs("none", conId(MODULE, "I"), List.of(new LitArg(intLit("7"))),
                List.of()))),
        new App(j, List.of(new LitArg(intLit("7")))));
    LetE region = new LetE(true, false, List.of(jb), body);
    Expr e = region;
    for (int k = 0; k < enclosing; k++) {
      Ident v = lid("dw" + k);
      e = new LetE(false, false,
          List.of(new Bind(localBinder(v, LIFTED),
              new ConRhs("none", conId(MODULE, "I"), List.of(new LitArg(intLit("7"))),
                  List.of()))),
          e);
    }
    Bind entry = fun(gid(MODULE, "depth" + enclosing),
        List.of(localBinder(lid("darg"), LIFTED)), List.of(Rep.INT), e);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(intBoxCtor().id().key(), intBoxCtor());
    return new Doc("u", MODULE, List.of(), List.of(new BindGroup(false, List.of(entry))),
        ctors, Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private static void letDepthSweep() throws Exception {
    for (int enclosing : new int[] {148, 149, 150, 151}) {
      Compiled c = compileDoc(depthDoc(enclosing));
      try {
        Loader.check(c.cg().className, c.cg().className, c.bytes());
        check("w9r: p2 depth " + enclosing + " passes Loader.check", true, "");
      } catch (Loader.Rejected rej) {
        check("w9r: p2 depth " + enclosing + " passes Loader.check", false,
            String.valueOf(rej));
      }
      Info entry =
          linkEntry(c, "depth" + enclosing, 1, List.of("lifted"), List.of("int"));
      RunOutcome out =
          runToDone(entry, new Object[] {boxOf(0L)}, new long[] {}, 1_000_000L);
      check("w9r: p2 depth " + enclosing + " runs to DONE", out.status() == Abi.DONE,
          "status=" + out.status() + " fault=" + out.fiber().faultMessage());
      check("w9r: p2 depth " + enclosing + " answers 7", out.fiber().w[0] == 7L,
          "w0=" + out.fiber().w[0]);
    }
  }

  private record RunOutcome(Fiber fiber, int status, int yields, long pushedBefore) {}

  private static RunOutcome runToDone(Info entry, Object[] refs, long[] words, long fuel) {
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(8, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(Stop.frame(1, 0));
    if (refs != null) {
      System.arraycopy(refs, 0, f.r, 0, refs.length);
    }
    if (words != null) {
      System.arraycopy(words, 0, f.w, 0, words.length);
    }
    f.fuel = fuel;
    f.next = entry;
    long pushedBefore = f.framesPushed;
    int status = Dispatcher.run(f);
    int yields = 0;
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    return new RunOutcome(f, status, yields, pushedBefore);
  }
}
