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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.AsyncReq;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.ApStack;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.LitE;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 8-3 continuation and proven-WHNF codegen checks (task {@code WT-W8-3}):
 * cases on statically proven WHNF scrutinees skip {@code Abi.ENTER} with no
 * return block, evaluated-thunk indirections take the inline fast path, and
 * unevaluated or black-holed thunks keep the enter path with its update and
 * black-hole semantics.
 *
 * <p>Positive ({@code +}) legs prove the new shape exists (return-block and
 * reserve counts) and runs exactly (fiber execution). Negative ({@code -})
 * legs feed unevaluated thunks, black holes, low fuel, async cancellation,
 * deep nesting, and deep recursion through the same emitters and prove exact
 * results with bounded bytecode and a flat Java stack (INV-STACK-001..005).
 */
public final class Wave8ContinuationCheck {
  private Wave8ContinuationCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      provenLetCon();
      wrapperTwoArg();
      evaluatedThunkIndirection();
      lowFuel();
      asyncCancelInCaseLoop();
      deepNestingSmallJavaStack();
      deepRecursionStackGrowth();
      recLetConThunkCapture();
      recLetConPapCapture();
      pureRepeatKnot();
      pureMutualKnot();
      mixedRecConStillRefused();
      globalShapedStreamKnot();
      labelTaintedKnotRefused();
      wideNestedSwitchMethodSize();
      wideNestedPrimSwitchMethodSize();
      wideNestedUnliftedPolyPrimSwitchMethodSize();
      thunkFastPathProof();
      joinPapCapturePositive();
    } catch (Throwable t) {
      check("w8: no unexpected exception", false, String.valueOf(t));
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE8-CONTINUATION-CHECK: PASS (" + checks + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("WAVE8-CONTINUATION-CHECK: FAILURES=" + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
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
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", null, "v", name, null, 0);
  }

  /** Module-bearing internal-top ident ({@code module.name#ord}), as a
   *  localized top-level recursive group (stream CAF) keeps. */
  private static Ident iid(String module, String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", module, "v", name, null, ord);
  }

  private static Ident conId(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(ghcjvm.rts.Json.render(m), "constructor", "u", module, "d", name, null, -1);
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

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static Constructor wConstructor(String module) {
    return new Constructor(conId(module, "W"), null, 1, 1, List.of(Rep.INT), null);
  }

  /** Boxed single-word constructor application {@code W(v)}. */
  private static ConE conW(String module, Arg arg) {
    return new ConE(conId(module, "W"), List.of(arg), List.of());
  }

  /** {@code case v of { W f -> rhs }}, no default (total on W at runtime). */
  private static CaseE caseW(String module, Ident scrut, Ident binder, Ident field, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "W"), null, List.of(localBinder(field, INT)), rhs)));
  }

  private static CaseE primDefault(Expr scrut, Ident binder, Expr rhs) {
    return new CaseE(scrut, localBinder(binder, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), rhs)));
  }

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  private static Doc doc(String module, boolean rec, List<Bind> binds, Constructor w) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(w.id().key(), w);
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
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

  // ------------------------------------------------------- classfile probes

  private static List<MethodModel> blockMethods(ClassModel cm) {
    // Logical blocks: one BlockSpec emits a b<N> family — the Fiber dispatch
    // method plus zero or more scalar/worker twins (b<N>$direct,
    // b<N>$sdirect, b<N>$pure, b<N>$pureRec, b<N>$unboxed, b<N>$jvmDirect,
    // b<N>$addr2). The previous filter excluded only a bare b<N> shadowed by
    // a $direct twin but counted every twin itself, so one logical block
    // scored as two (W8A's single b0 family: b0$direct + b0$sdirect). Group
    // by base label and return one representative per family (the bare b<N>
    // when present), so counts track logical return blocks, not twins.
    Map<String, MethodModel> byBase = new LinkedHashMap<>();
    for (MethodModel m : cm.methods()) {
      String name = m.methodName().stringValue();
      if (name.length() > 1 && name.charAt(0) == 'b' && Character.isDigit(name.charAt(1))) {
        int d = name.indexOf('$');
        String base = d < 0 ? name : name.substring(0, d);
        MethodModel prev = byBase.get(base);
        if (prev == null
            || (prev.methodName().stringValue().contains("$") && !name.contains("$"))) {
          byBase.put(base, m);
        }
      }
    }
    return new ArrayList<>(byBase.values());
  }

  /** Maximum Code_attribute code_length over all methods (-1 when none). */
  private static int maxCodeLength(ClassModel cm) {
    int max = -1;
    for (MethodModel m : cm.methods()) {
      if (m.code().isPresent() && m.code().get() instanceof CodeAttribute attr) {
        max = Math.max(max, attr.codeLength());
      }
    }
    return max;
  }

  private static List<CodeElement> codeOf(MethodModel m) {
    if (m.code().isEmpty()) {
      return List.of();
    }
    return new ArrayList<>(m.code().get().elementList());
  }

  /** Counts {@code Fiber.reserve} invocations (enter/spill sites) in the class. */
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

  // ------------------------------------------------------------- execution

  private record RunOutcome(Object value, long word, Fiber fiber, int status, int yields) {}

  private static Info linkEntry(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    return new Linker(files).link(module, entry, arity, argReps, resultReps);
  }

  private static RunOutcome runEntry(Info entry, Object[] refs, long[] words, long fuel,
      boolean checking) {
    Fiber f = new Fiber(fuel, 1 << 20, checking);
    // Result lanes: a lifted result rides one ref lane, a word result one word lane.
    f.pushInfo(Stop.frame(refs == null ? 1 : 0, refs == null ? 0 : 1));
    if (refs != null) {
      for (int i = 0; i < refs.length; i++) {
        f.r[i] = refs[i];
      }
    }
    if (words != null) {
      for (int i = 0; i < words.length; i++) {
        f.w[i] = words[i];
      }
    }
    f.next = entry;
    // Bare fibers (no scheduler) silently resume inside Dispatcher.run:
    // YIELD resets fuel and continues, so the preemption count lives in
    // f.yields, not in returned statuses (cf. scheduler fibers in W3-1).
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    int yields = (int) f.yields;
    // Every runEntry caller expects a lifted result; read it unconditionally
    // (nullary entries pass no ref args but still return a ref).
    Object value = f.r[0];
    return new RunOutcome(value, f.w[0], f, status, yields);
  }

  private static Info wInfo() {
    return Info.constructor("W8W", 1, new byte[] {Abi.REP_WORD});
  }

  private static Con wCon(long v) {
    return Con.make(wInfo(), new long[] {v}, new Object[0]);
  }

  private static boolean isW(Object o, long v) {
    return o instanceof Con.W1 w && w.wordCount() == 1 && w.word(0) == v;
  }

  // ------------------------------------------------- leg 1: proven let-Con

  /** {@code entry() = let y = W(5) in case y of { W b -> W(b+1) }}. */
  private static Compiled provenModule(String module) throws Exception {
    Ident y = lid("y");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(b), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr body = caseW(module, y, lid("wild"), b, tail);
    Bind letY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s"), List.of())), LIFTED,
        new LetE(false, false, List.of(letY), body));
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  /** Baseline: {@code entry(x) = case x of { W b -> W(b+1) }} (x a formal). */
  private static Compiled formalModule(String module) throws Exception {
    Ident x = lid("x");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(b), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr body = caseW(module, x, lid("wild"), b, tail);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED, body);
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  private static void provenLetCon() throws Exception {
    Compiled c = provenModule("W8A");
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int blocks = blockMethods(cm).size();
    int reserves = countReserve(c.bytes());
    check("w8a: proven let-Con needs no return block", blocks == 1, "blocks=" + blocks);
    check("w8a: proven let-Con needs no reserve", reserves == 0, "reserves=" + reserves);
    Info entry = linkEntry(c, "W8A", "entry", 1, List.of(), List.of("lifted"));
    RunOutcome out = runEntry(entry, new Object[0], null, 1000, true);
    check("w8a: proven let-Con runs exactly",
        out.status == Abi.DONE && isW(out.value, 6L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());

    Compiled base = formalModule("W8Ab");
    int baseBlocks = blockMethods(ClassFile.of().parse(base.bytes())).size();
    int baseReserves = countReserve(base.bytes());
    check("w8a: formal scrutinee keeps its return block", baseBlocks >= 2,
        "blocks=" + baseBlocks);
    check("w8a: formal scrutinee keeps its reserve", baseReserves >= 1,
        "reserves=" + baseReserves);
    Info baseEntry = linkEntry(base, "W8Ab", "entry", 1, List.of("lifted"), List.of("lifted"));
    RunOutcome bout = runEntry(baseEntry, new Object[] {wCon(5L)}, null, 1000, true);
    check("w8a: formal baseline runs exactly",
        bout.status == Abi.DONE && isW(bout.value, 6L),
        "status=" + bout.status + " value=" + bout.value);
    check("w8a: proven removes the bounce", blocks < baseBlocks && reserves < baseReserves,
        blocks + " vs " + baseBlocks + " blocks, " + reserves + " vs " + baseReserves + " reserves");
  }

  // ------------------------------------------------- leg 2: two-arg wrapper

  /**
   * {@code entry(x) = let y = W(7) in case x of { W a -> case y of { W b ->
   * W(a+b) } }}: the word-bitops:wrapper shape with a statically known
   * second box.
   */
  private static Compiled wrapperModule(String module) throws Exception {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr inner = caseW(module, y, lid("wild2"), b, tail);
    Expr outer = caseW(module, x, lid("wild1"), a, inner);
    Bind letY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("7"))), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED,
        new LetE(false, false, List.of(letY), outer));
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  /** Baseline: both boxes are formal parameters (dynamically forced). */
  private static Compiled wrapperFormalModule(String module) throws Exception {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr inner = caseW(module, y, lid("wild2"), b, tail);
    Expr outer = caseW(module, x, lid("wild1"), a, inner);
    Bind entry = fun(gid(module, "entry"),
        List.of(localBinder(x, LIFTED), localBinder(y, LIFTED)), LIFTED, outer);
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  /** Both boxes let-bound: no ENTER at all. */
  private static Compiled wrapperBothLetModule(String module) throws Exception {
    Ident x = lid("x");
    Ident y = lid("y");
    Ident a = lid("a");
    Ident b = lid("b");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)), List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr inner = caseW(module, y, lid("wild2"), b, tail);
    Expr outer = caseW(module, x, lid("wild1"), a, inner);
    Bind letX = new Bind(localBinder(x, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("3"))), List.of()));
    Bind letY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("7"))), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s"), List.of())), LIFTED,
        new LetE(false, false, List.of(letX),
            new LetE(false, false, List.of(letY), outer)));
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  /**
   * Thunk body returning a fixed Con (the update frame publishes it). The
   * run count is the honest ENTER witness: a body runs only when ENTER
   * evaluates its thunk, so exactly-once means exactly one evaluation.
   */
  private static final class ValueBody extends Code {
    private final Con value;
    private final Info self;
    int calls;

    ValueBody(Con value) {
      this.value = value;
      this.self = Info.thunk(this, 0, "w8-value");
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void wrapperTwoArg() throws Exception {
    Compiled c = wrapperModule("W8B");
    int reserves = countReserve(c.bytes());
    check("w8b: wrapper spills exactly one return frame", reserves == 1,
        "reserves=" + reserves);
    Info entry = linkEntry(c, "W8B", "entry", 1, List.of("lifted"), List.of("lifted"));
    ValueBody xb = new ValueBody(wCon(3L));
    Thunk x = new Thunk(xb.self);
    RunOutcome out = runEntry(entry, new Object[] {x}, null, 1000, true);
    check("w8b: thunk-first wrapper runs exactly",
        out.status == Abi.DONE && isW(out.value, 10L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
    check("w8b: first box evaluates exactly once", xb.calls == 1 && out.yields == 0,
        "calls=" + xb.calls + " yields=" + out.yields);
    check("w8b: first box updates in place", x.stateAcquire() == Thunk.INDIRECTION,
        "state=" + x.stateAcquire());

    Compiled both = wrapperFormalModule("W8Bb");
    int bothReserves = countReserve(both.bytes());
    // Two dynamic forces spill (outer + inner), plus the entry fast copy's
    // own inner slow path: strictly more static spill sites than the proven
    // single-site wrapper above.
    check("w8b: formal baseline spills more", bothReserves >= 2 && bothReserves > reserves,
        "reserves=" + bothReserves + " vs " + reserves);
    Info bothEntry =
        linkEntry(both, "W8Bb", "entry", 2, List.of("lifted", "lifted"), List.of("lifted"));
    ValueBody bxb = new ValueBody(wCon(3L));
    ValueBody byb = new ValueBody(wCon(7L));
    Thunk bx = new Thunk(bxb.self);
    Thunk by = new Thunk(byb.self);
    RunOutcome bout = runEntry(bothEntry, new Object[] {bx, by}, null, 1000, true);
    check("w8b: formal baseline runs exactly",
        bout.status == Abi.DONE && isW(bout.value, 10L),
        "status=" + bout.status + " value=" + bout.value);
    check("w8b: baseline evaluates each box once", bxb.calls == 1 && byb.calls == 1,
        "calls=" + bxb.calls + "," + byb.calls);

    Compiled let2 = wrapperBothLetModule("W8Bc");
    check("w8b: both-let wrapper spills nothing", countReserve(let2.bytes()) == 0,
        "reserves=" + countReserve(let2.bytes()));
    Info let2Entry = linkEntry(let2, "W8Bc", "entry", 1, List.of(), List.of("lifted"));
    RunOutcome lout = runEntry(let2Entry, new Object[0], null, 1000, true);
    check("w8b: both-let wrapper runs exactly",
        lout.status == Abi.DONE && isW(lout.value, 10L),
        "status=" + lout.status + " value=" + lout.value);
  }

  // ----------------------------------- leg 3: evaluated thunk indirections

  /** Thunk body that suspends mid-evaluation, leaving a real black hole. */
  private static final class Suspend extends Code {
    private final Info self = Info.thunk(this, 0, "w8-suspend");

    @Override
    public int run(int label, Fiber f) {
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class EnterThunk extends Code {
    private final Thunk thunk;
    private final Info self;

    EnterThunk(Thunk thunk) {
      this.thunk = thunk;
      this.self = Info.block(this, 0, Abi.FUNCTION, "w8-enter-thunk", 0, 0, 0, 0);
    }

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = thunk;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * P2 #3: one-frame ApStack resume fixture. Pops its own frame, delivers a
   * fixed Con, and returns — the ordinary RETURN_POINT contract every
   * return frame honors (like Stop), so resuming it above the thunk UPDATE
   * frame publishes the Con into the suspended thunk exactly once.
   */
  private static final class ResumeCon extends Code {
    private final Con value;
    private final Info self;

    ResumeCon(Con value) {
      this.value = value;
      this.self = Info.block(this, 0, Abi.RETURN_POINT, "w8-resume", 0, 0, 0, 0);
    }

    Info frame() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // this frame
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void evaluatedThunkIndirection() throws Exception {
    Compiled c = formalModule("W8C");
    // The slow path is preserved: one return block, one reserve.
    check("w8c: slow path still emitted", blockMethods(ClassFile.of().parse(c.bytes())).size() == 2
        && countReserve(c.bytes()) == 1,
        "blocks/reserves changed");
    Info entry = linkEntry(c, "W8C", "entry", 1, List.of("lifted"), List.of("lifted"));

    // +: evaluated indirection over a Con dispatches inline with exact results.
    // (Fast-vs-slow is unobservable post-hoc by design — ENTER on a settled
    // indirection has no side effects — so the bounce reduction rests on the
    // static counts above while exactness pins the inline semantics.)
    ValueBody db = new ValueBody(wCon(9L));
    Thunk done = new Thunk(db.self);
    done.publish(wCon(9L));
    check("w8c: published fixture is an indirection", done.stateAcquire() == Thunk.INDIRECTION,
        "state=" + done.stateAcquire());
    RunOutcome dout = runEntry(entry, new Object[] {done}, null, 1000, true);
    check("w8c: evaluated indirection runs exactly",
        dout.status == Abi.DONE && isW(dout.value, 10L),
        "status=" + dout.status + " value=" + dout.value);
    check("w8c: published body never re-runs", db.calls == 0, "calls=" + db.calls);

    // -: an unevaluated thunk still enters (and updates exactly once).
    ValueBody lb = new ValueBody(wCon(9L));
    Thunk lazy = new Thunk(lb.self);
    RunOutcome lout = runEntry(entry, new Object[] {lazy}, null, 1000, true);
    check("w8c: unevaluated thunk runs exactly",
        lout.status == Abi.DONE && isW(lout.value, 10L),
        "status=" + lout.status + " value=" + lout.value);
    check("w8c: unevaluated thunk evaluates once", lb.calls == 1, "calls=" + lb.calls);
    check("w8c: thunk updated in place", lazy.stateAcquire() == Thunk.INDIRECTION,
        "state=" + lazy.stateAcquire());

    // -: a black-holed thunk still enters and parks (never dispatches).
    Thunk blackholed = new Thunk(new Suspend().self);
    Fiber owner = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    owner.pushInfo(Stop.frame(0, 0));
    owner.next = new EnterThunk(blackholed).entry();
    int os = Dispatcher.run(owner);
    check("w8c: owner suspends mid-evaluation",
        os == Abi.BLOCK && blackholed.stateAcquire() == Thunk.BLACKHOLE,
        "status=" + os + " state=" + blackholed.stateAcquire());
    Fiber waiter = new Fiber(1000, 1 << 20, false);
    waiter.pushInfo(Stop.frame(0, 1));
    waiter.r[0] = blackholed;
    waiter.next = entry;
    int ws = Dispatcher.run(waiter);
    check("w8c: black hole parks the waiter",
        ws == Abi.BLOCK && waiter.blockedOn == blackholed
            && blackholed.stateAcquire() == Thunk.BLACKHOLE,
        "status=" + ws + " blockedOn=" + waiter.blockedOn);
  }

  // ------------------------------------------------- leg 4: low fuel (1)

  /**
   * {@code loop(n, x) = case x of { W b -> case n of { 0# -> W(b);
   * _ -> case -#(n,1) of m -> loop(m, x) } }}: a tight case loop forcing
   * the same box every iteration.
   */
  private static Compiled loopModule(String module) throws Exception {
    Ident n = lid("n");
    Ident x = lid("x");
    Ident b = lid("b");
    Ident m = lid("m");
    Ident loop = gid(module, "loop");
    Expr tail = primDefault(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        List.of(Rep.INT), null), m, new App(loop, List.of(new VarArg(m), new VarArg(x))));
    Expr onN = new CaseE(new App(n, List.of()), localBinder(lid("u"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), conW(module, new VarArg(b))),
            new Alt("default", null, null, List.of(), tail)));
    Expr body = caseW(module, x, lid("wild"), b, onN);
    Bind entry = fun(loop, List.of(localBinder(n, INT), localBinder(x, LIFTED)), LIFTED, body);
    return compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
  }

  private static void lowFuel() throws Exception {
    Compiled c = loopModule("W8D");
    Info entry = linkEntry(c, "W8D", "loop", 2, List.of("int", "lifted"), List.of("lifted"));
    ValueBody xb = new ValueBody(wCon(5L));
    Thunk x = new Thunk(xb.self);
    RunOutcome out = runEntry(entry, new Object[] {x}, new long[] {50L}, 1000, true);
    check("w8d: case loop runs exactly",
        out.status == Abi.DONE && isW(out.value, 5L),
        "status=" + out.status + " value=" + out.value);
    check("w8d: loop evaluates the box once", xb.calls == 1 && out.yields == 0,
        "calls=" + xb.calls + " yields=" + out.yields);

    ValueBody yb = new ValueBody(wCon(5L));
    Thunk y = new Thunk(yb.self);
    RunOutcome fuelOut = runEntry(entry, new Object[] {y}, new long[] {50L}, 1, true);
    check("w8d: fuel=1 loop still runs exactly",
        fuelOut.status == Abi.DONE && isW(fuelOut.value, 5L),
        "status=" + fuelOut.status + " value=" + fuelOut.value);
    check("w8d: fuel=1 preempts and resumes", fuelOut.yields >= 1,
        "yields=" + fuelOut.yields);
  }

  // -------------------------------------- leg 5: async cancel in case loop

  /** Thunk body that enqueues one throwTo against its own fiber, then returns. */
  private static final class PendingCase extends Code {
    private final AsyncHarness harness;
    private final HsException kill;
    private final Con con;
    private final Info self = Info.thunk(this, 0, "w8-pending");
    int calls;
    AsyncReq req;

    PendingCase(AsyncHarness harness, HsException kill, Con con) {
      this.harness = harness;
      this.kill = kill;
      this.con = con;
    }

    @Override
    public int run(int label, Fiber f) {
      calls++;
      if (req == null) {
        req = harness.throwTo(f, kill, "w8-cancel");
      }
      f.r[0] = con;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void asyncCancelInCaseLoop() throws Exception {
    Compiled c = loopModule("W8E");
    Info entry = linkEntry(c, "W8E", "loop", 2, List.of("int", "lifted"), List.of("lifted"));
    HsException kill = new HsException(HsException.USER, "w8-cancel");
    AsyncHarness harness = new AsyncHarness();
    PendingCase body = new PendingCase(harness, kill, wCon(5L));
    Thunk thunk = new Thunk(body.self);
    Fiber f = new Fiber(1, 1 << 20, true);
    f.asyncHarness = harness;
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = 50L;
    f.r[0] = thunk;
    f.next = entry;
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    check("w8e: async cancels the case loop to uncaught",
        status == Abi.FAULT && f.faultMessage() != null && f.faultMessage().contains("uncaught"),
        "status=" + status + " fault=" + f.faultMessage());
    check("w8e: async keeps the exception identity", f.raised == kill, "raised=" + f.raised);
    check("w8e: body ran once (delivery preempts repeat)", body.calls == 1,
        "calls=" + body.calls);
    check("w8e: async empties the explicit stack",
        f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
        "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
    check("w8e: harness recorded the request", harness.lastRaised() == body.req,
        "lastRaised=" + harness.lastRaised());
  }

  // --------------------------------- leg 6: deep nesting, small Java stack

  private static void deepNestingSmallJavaStack() throws Exception {
    String module = "W8F";
    Ident y = lid("y");
    Expr inner = conW(module, new LitArg(intLit("42")));
    for (int i = 60; i >= 1; i--) {
      inner = caseW(module, y, lid("w" + i), lid("f" + i), inner);
    }
    Bind letY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("1"))), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s"), List.of())), LIFTED,
        new LetE(false, false, List.of(letY), inner));
    Compiled c = compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
    ClassModel cm = ClassFile.of().parse(c.bytes());
    int blocks = blockMethods(cm).size();
    // The proven node-budget size guard (MAX_PROVEN_CASE/METHOD_NODES,
    // recursive since the W8N/W8O blowup fixes) now splits deep proven
    // chains into one small return block per ~1-2 cases: 43 logical blocks
    // for these 60 cases, each ~1.3 KiB max. The old <=10 pin predates that
    // guard, so pin bounded splitting plus every method far under 64 KiB.
    check("w8f: 60 nested proven cases split boundedly", blocks <= 64, "blocks=" + blocks);
    int longest = maxCodeLength(cm);
    check("w8f: every split method stays far under 64 KiB",
        longest <= 8192, "maxCodeLength=" + longest);
    Info entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    AtomicReference<RunOutcome> result = new AtomicReference<>();
    AtomicReference<Throwable> error = new AtomicReference<>();
    Thread t = new Thread(null, () -> {
      try {
        result.set(runEntry(entryInfo, new Object[0], null, 100000, false));
      } catch (Throwable th) {
        error.set(th);
      }
    }, "w8-deep", 256 * 1024);
    t.start();
    t.join();
    check("w8f: small Java stack survives", error.get() == null, String.valueOf(error.get()));
    RunOutcome out = result.get();
    check("w8f: deep nesting runs exactly",
        out != null && out.status == Abi.DONE && isW(out.value, 42L),
        "out=" + (out == null ? null : out.status + " " + out.value));
  }

  // --------------------------------- leg 7: deep recursion, stack growth

  /**
   * {@code sum(n) = case n of { 0# -> 0#; _ -> case -#(n,1) of k ->
   * case sum(k) of m -> m +# 1 }}: non-tail recursion growing the explicit
   * stack (INV-STACK: the Java stack stays flat).
   */
  private static void deepRecursionStackGrowth() throws Exception {
    String module = "W8G";
    Ident n = lid("n");
    Ident k = lid("k");
    Ident m = lid("m");
    Ident s = lid("s");
    Ident sum = gid(module, "sum");
    Expr add = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(m), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s, new App(s, List.of()));
    Expr rec = new CaseE(new App(sum, List.of(new VarArg(k))), localBinder(m, INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), add)));
    Expr dec = primDefault(new OpE(primop("-#"), List.of(new VarArg(n), new LitArg(intLit("1"))),
        List.of(Rep.INT), null), k, rec);
    Expr body = new CaseE(new App(n, List.of()), localBinder(lid("u"), INT),
        new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("lit", null, intLit("0"), List.of(), new LitE(intLit("0"))),
            new Alt("default", null, null, List.of(), dec)));
    Bind entry = fun(sum, List.of(localBinder(n, INT)), INT, body);
    Compiled c = compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
    Info entryInfo = linkEntry(c, module, "sum", 1, List.of("int"), List.of("int"));
    Fiber f = new Fiber(100000, 1 << 20, false, 64);
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = 2000L;
    f.next = entryInfo;
    int yields = 0;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      yields++;
      status = Dispatcher.run(f);
    }
    check("w8g: deep recursion sums exactly", status == Abi.DONE && f.w[0] == 2000L,
        "status=" + status + " w0=" + f.w[0] + " fault=" + f.faultMessage());
  }

  // ------------------------------------------------- P1: rec letrec captures

  private static Constructor boxConstructor(String module) {
    return new Constructor(conId(module, "Box"), null, 1, 1, List.of(Rep.LIFTED), null);
  }

  private static ConE conBox(String module, Arg arg) {
    return new ConE(conId(module, "Box"), List.of(arg), List.of());
  }

  private static CaseE caseBox(String module, Ident scrut, Ident binder, Ident field, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "Box"), null, List.of(localBinder(field, LIFTED)), rhs)));
  }

  private static Doc docMulti(String module, boolean rec, List<Bind> binds,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors, Map.of(),
        Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }

  /** P1-: rec group with a constructor and a thunk capturing it. */
  private static Compiled recThunkModule(String module) throws Exception {
    Ident y = lid("y");
    Ident t = lid("t");
    Ident b = lid("b");
    Ident s = lid("s");
    Ident r = lid("r");
    Expr thunkTail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(b), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr thunkBody = caseW(module, y, lid("wild"), b, thunkTail);
    Bind bindY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))), List.of()));
    Bind bindT = new Bind(localBinder(t, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr outer = caseW(module, t, lid("wild2"), r, conW(module, new VarArg(r)));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindY, bindT), outer));
    return compileDoc(doc(module, true, List.of(entry), wConstructor(module)));
  }

  private static void recLetConThunkCapture() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Compiled c;
      try {
        c = recThunkModule("W8H");
      } catch (Throwable th) {
        check("w8h: rec thunk capture compiles (ffi on)", false, String.valueOf(th));
        return;
      }
      Info entry;
      try {
        entry = linkEntry(c, "W8H", "entry", 1, List.of(), List.of("lifted"));
      } catch (Throwable th) {
        check("w8h: rec thunk capture links", false, String.valueOf(th));
        return;
      }
      RunOutcome out;
      try {
        out = runEntry(entry, new Object[0], null, 1000, true);
      } catch (ClassCastException cce) {
        check("w8h: rec thunk capture never CCEs", false, String.valueOf(cce));
        return;
      }
      check("w8h: rec thunk capture never CCEs", true, "");
      check("w8h: rec thunk capture runs exactly",
          out.status == Abi.DONE && isW(out.value, 6L),
          "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
    try {
      recThunkModule("W8Hd");
      check("w8h: rec constructors refuse by default", false, "compiled without ffi flag");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      check("w8h: rec constructors refuse by default",
          msg.contains("recursive let-bound constructors"), msg);
      check("w8h: default refusal is never a CCE", !msg.contains("ClassCastException"), msg);
    } catch (Throwable th) {
      check("w8h: default refusal is never a CCE",
          !String.valueOf(th).contains("ClassCastException"), String.valueOf(th));
    }
  }

  /** P1-: rec group with a constructor and a Pap capturing it (via Box). */
  private static Compiled recPapModule(String module) throws Exception {
    Ident y = lid("y");
    Ident f = lid("f");
    Ident bx = lid("bx");
    Ident x = lid("x");
    Ident b = lid("b");
    Ident s = lid("s");
    Ident fp = lid("fp");
    Ident r = lid("r");
    Expr papTail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(b), new VarArg(x)),
            List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr papBody = caseW(module, y, lid("wild"), b, papTail);
    Bind bindY = new Bind(localBinder(y, LIFTED),
        new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))), List.of()));
    Bind bindF = new Bind(localBinder(f, LIFTED),
        new Closure("reentrant", "none", List.of(y), List.of(localBinder(x, INT)), papBody, LIFTED,
            false));
    Bind bindB = new Bind(localBinder(bx, LIFTED),
        new ConRhs("dont-care", conId(module, "Box"), List.of(new VarArg(f)), List.of()));
    Expr apply = new App(fp, List.of(new LitArg(intLit("1"))));
    Expr inner = new CaseE(apply, localBinder(lid("wildI"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "W"), null, List.of(localBinder(r, INT)),
            conW(module, new VarArg(r)))));
    Expr outer = caseBox(module, bx, lid("wildB"), fp, inner);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindY, bindF, bindB), outer));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor w = wConstructor(module);
    Constructor box = boxConstructor(module);
    ctors.put(w.id().key(), w);
    ctors.put(box.id().key(), box);
    return compileDoc(docMulti(module, true, List.of(entry), ctors));
  }

  private static void recLetConPapCapture() throws Exception {
    String prev = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Compiled c;
      try {
        c = recPapModule("W8I");
      } catch (Throwable th) {
        check("w8i: rec Pap capture compiles (ffi on)", false, String.valueOf(th));
        return;
      }
      Info entry;
      try {
        entry = linkEntry(c, "W8I", "entry", 1, List.of(), List.of("lifted"));
      } catch (Throwable th) {
        check("w8i: rec Pap capture links", false, String.valueOf(th));
        return;
      }
      RunOutcome out;
      try {
        out = runEntry(entry, new Object[0], null, 1000, true);
      } catch (ClassCastException cce) {
        check("w8i: rec Pap capture never CCEs", false, String.valueOf(cce));
        return;
      }
      check("w8i: rec Pap capture never CCEs", true, "");
      check("w8i: rec Pap capture runs exactly",
          out.status == Abi.DONE && isW(out.value, 6L),
          "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
    } finally {
      if (prev == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prev);
      }
    }
    try {
      recPapModule("W8Id");
      check("w8i: rec constructors refuse by default", false, "compiled without ffi flag");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      check("w8i: rec constructors refuse by default",
          msg.contains("recursive let-bound constructors"), msg);
      check("w8i: default refusal is never a CCE", !msg.contains("ClassCastException"), msg);
    } catch (Throwable th) {
      check("w8i: default refusal is never a CCE",
          !String.valueOf(th).contains("ClassCastException"), String.valueOf(th));
    }
  }

  // --------------------------------- P1+: pure constructor knots (w182)

  /** Two-field cons cell {@code Cons(head#, tail)} for knot tests. */
  private static Constructor consConstructor(String module) {
    return new Constructor(conId(module, "Cons"), null, 1, 2,
        List.of(Rep.INT, Rep.LIFTED), null);
  }

  /** {@code case v of { Cons h t -> rhs }}, field order head then tail. */
  private static CaseE caseCons(String module, Ident scrut, Ident binder,
      Ident head, Ident tail, Expr rhs) {
    return new CaseE(new App(scrut, List.of()), localBinder(binder, LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "Cons"), null,
            List.of(localBinder(head, INT), localBinder(tail, LIFTED)), rhs)));
  }

  private static Map<String, Constructor> consCtors(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    ctors.put(consConstructor(module).id().key(), consConstructor(module));
    return ctors;
  }

  /**
   * Regression ({@code arr010}/{@code arr017} {@code repeat} blocker):
   * {@code entry() = let xs = Cons(5, xs) in case xs of Cons h t ->
   * case t of Cons h2 _ -> W(h2 +# 1)}. The single-constructor recursive
   * group is a pure Haskell knot: it must admit with NO user-FFI flag and
   * chase the published cycle to {@code W(6)}. Before the fix this exact
   * shape refused with {@code recursive let-bound constructors}.
   */
  private static void pureRepeatKnot() throws Exception {
    String module = "W8L";
    Ident xs = lid("xs");
    Ident h = lid("h");
    Ident t = lid("t");
    Ident h2 = lid("h2");
    Ident s = lid("s");
    Expr tail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(h2), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s, conW(module, new VarArg(s)));
    Expr inner = caseCons(module, t, lid("wild2"), h2, lid("tt"), tail);
    Expr outer = caseCons(module, xs, lid("wild"), h, t, inner);
    Bind bindXs = new Bind(localBinder(xs, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("5")), new VarArg(xs)), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindXs), outer));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, true, List.of(entry), consCtors(module)));
    } catch (IllegalStateException refused) {
      check("w8l: pure repeat knot admits without user FFI", false, String.valueOf(refused.getMessage()));
      return;
    }
    check("w8l: pure repeat knot admits without user FFI", true, "");
    Info entryInfo;
    try {
      entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      check("w8l: repeat knot links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo, new Object[0], null, 1000, true);
    } catch (ClassCastException cce) {
      check("w8l: repeat knot never CCEs", false, String.valueOf(cce));
      return;
    }
    check("w8l: repeat knot never CCEs", true, "");
    check("w8l: repeat knot chases the cycle exactly",
        out.status == Abi.DONE && isW(out.value, 6L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  /**
   * Positive: a mutual pure knot {@code xs = Cons(5, ys); ys = Cons(6, xs)}
   * admits with no user-FFI flag and both heads project exactly
   * ({@code W((5 +# 6) +# 1) = W(12)}). Boundary of the new gate: every
   * member is a constructor, so no captured environment can smuggle FFI.
   */
  private static void pureMutualKnot() throws Exception {
    String module = "W8M";
    Ident xs = lid("xs");
    Ident ys = lid("ys");
    Ident h = lid("h");
    Ident h2 = lid("h2");
    Ident s1 = lid("s1");
    Ident s2 = lid("s2");
    Expr done = conW(module, new VarArg(s2));
    Expr step2 = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(s1), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        s2, done);
    Expr step1 = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(h), new VarArg(h2)),
            List.of(Rep.INT), null),
        s1, step2);
    Expr inner = caseCons(module, ys, lid("wild2"), h2, lid("tt2"), step1);
    Expr outer = caseCons(module, xs, lid("wild"), h, lid("tt"), inner);
    Bind bindXs = new Bind(localBinder(xs, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("5")), new VarArg(ys)), List.of()));
    Bind bindYs = new Bind(localBinder(ys, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("6")), new VarArg(xs)), List.of()));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindXs, bindYs), outer));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, true, List.of(entry), consCtors(module)));
    } catch (IllegalStateException refused) {
      check("w8m: mutual pure knot admits without user FFI", false, String.valueOf(refused.getMessage()));
      return;
    }
    check("w8m: mutual pure knot admits without user FFI", true, "");
    Info entryInfo;
    try {
      entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      check("w8m: mutual knot links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo, new Object[0], null, 1000, true);
    } catch (ClassCastException cce) {
      check("w8m: mutual knot never CCEs", false, String.valueOf(cce));
      return;
    }
    check("w8m: mutual knot never CCEs", true, "");
    check("w8m: mutual knot projects both heads exactly",
        out.status == Abi.DONE && isW(out.value, 12L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  /**
   * Negative: a MIXED recursive group (constructor plus thunk, the
   * {@code recThunkModule} shape) still refuses by default with {@code
   * recursive let-bound constructors} and never CCEs. Fail-closed per
   * INV-FFI-001..003: captured thunk environments may smuggle arbitrary
   * user FFI, so the flag gate stays for exactly these groups.
   */
  private static void mixedRecConStillRefused() throws Exception {
    try {
      recThunkModule("W8Ln");
      check("w8ln: mixed rec group still refuses by default", false, "compiled without ffi flag");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      check("w8ln: mixed rec group still refuses by default",
          msg.contains("recursive let-bound constructors"), msg);
      check("w8ln: mixed refusal is never a CCE", !msg.contains("ClassCastException"), msg);
    } catch (Throwable th) {
      check("w8ln: mixed refusal is never a CCE",
          !String.valueOf(th).contains("ClassCastException"), String.valueOf(th));
    }
  }

  /**
   * Regression (w265, {@code Signal.$czerO#0} / {@code repeat} pixel
   * blocker): a mixed stream knot whose let binders keep
   * module-bearing internal-top idents, as a top-level recursive group
   * localized into a {@code letrec} does:
   * {@code xs = Cons(5, ys); ys = thunk(case xs of Cons h _ -> Cons(h+1, xs))}.
   * Entry chases three cells around the real cycle:
   * {@code W((5 +# 6) +# 5) = W(16)}. Before the fix the sibling scan
   * dropped every global-shaped reference, found no cycle, and refused
   * with {@code recursive let-bound constructors} (and value vetting
   * refused the scoped binders as unknown program bindings).
   */
  private static void globalShapedStreamKnot() throws Exception {
    String module = "W8S";
    Ident xs = iid(module, "$czerO", 0);
    Ident ys = iid(module, "$czerO1", 1);
    Expr thunkTail = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(lid("h")), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        lid("s"), new ConE(conId(module, "Cons"),
            List.of(new VarArg(lid("s")), new VarArg(xs)), List.of()));
    Expr thunkBody = caseCons(module, xs, lid("wild"), lid("h"), lid("tt"), thunkTail);
    Bind bindXs = new Bind(localBinder(xs, LIFTED),
        new ConRhs("dont-care", conId(module, "Cons"),
            List.of(new LitArg(intLit("5")), new VarArg(ys)), List.of()));
    Bind bindYs = new Bind(localBinder(ys, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr sum2 = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(lid("s1")), new VarArg(lid("h2"))),
            List.of(Rep.INT), null),
        lid("s2"), conW(module, new VarArg(lid("s2"))));
    Expr sum1 = primDefault(
        new OpE(primop("+#"), List.of(new VarArg(lid("h0")), new VarArg(lid("h1"))),
            List.of(Rep.INT), null),
        lid("s1"), sum2);
    Expr third = caseCons(module, lid("t1"), lid("wild2"), lid("h2"), lid("t2"), sum1);
    Expr second = caseCons(module, lid("t0"), lid("wild1"), lid("h1"), lid("t1"), third);
    Expr outer = caseCons(module, xs, lid("wild0"), lid("h0"), lid("t0"), second);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindXs, bindYs), outer));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, true, List.of(entry), consCtors(module)));
    } catch (IllegalStateException refused) {
      check("w8s: global-shaped stream knot admits without user FFI", false,
          String.valueOf(refused.getMessage()));
      return;
    }
    check("w8s: global-shaped stream knot admits without user FFI", true, "");
    Info entryInfo;
    try {
      entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      check("w8s: stream knot links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo, new Object[0], null, 1000, true);
    } catch (ClassCastException cce) {
      check("w8s: stream knot never CCEs", false, String.valueOf(cce));
      return;
    }
    check("w8s: stream knot never CCEs", true, "");
    check("w8s: stream knot chases the cycle exactly",
        out.status == Abi.DONE && isW(out.value, 16L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  /**
   * Negative (w265): a genuine cycle smuggling a static data label
   * (user FFI) through a constructor field still refuses fail-closed
   * by the per-member label vetting, never a CCE, even though the knot
   * gate itself steps aside.
   */
  private static void labelTaintedKnotRefused() throws Exception {
    String module = "W8T";
    Ident x = iid(module, "$tainted", 0);
    Ident y = iid(module, "$tainted1", 1);
    Constructor a = new Constructor(conId(module, "A"), null, 1, 2,
        List.of(Rep.ADDR, Rep.LIFTED), null);
    Lit label = new Lit("label", null, null, null, null, null, "w265_ffi_probe", "data");
    Bind bindX = new Bind(localBinder(x, LIFTED),
        new ConRhs("dont-care", conId(module, "A"),
            List.of(new LitArg(label), new VarArg(y)), List.of()));
    Expr thunkBody = new CaseE(new App(x, List.of()), localBinder(lid("wild"), LIFTED),
        new AltType("alg", 0, null, null),
        List.of(new Alt("data", conId(module, "A"), null,
            List.of(localBinder(lid("af"), List.of(Rep.ADDR)), localBinder(lid("al"), LIFTED)),
            conW(module, new LitArg(intLit("1"))))));
    Bind bindY = new Bind(localBinder(y, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(), thunkBody, LIFTED, false));
    Expr outer = caseW(module, y, lid("wild2"), lid("r"), conW(module, new VarArg(lid("r"))));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, true, List.of(bindX, bindY), outer));
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(wConstructor(module).id().key(), wConstructor(module));
    ctors.put(a.id().key(), a);
    try {
      compileDoc(docMulti(module, true, List.of(entry), ctors));
      check("w8t: label-tainted cyclic knot refuses", false, "compiled without ffi flag");
    } catch (IllegalStateException refused) {
      String msg = String.valueOf(refused.getMessage());
      check("w8t: label-tainted cyclic knot refuses", msg.contains("label"), msg);
      check("w8t: label refusal is never a CCE", !msg.contains("ClassCastException"), msg);
    } catch (Throwable th) {
      check("w8t: label refusal is never a CCE",
          !String.valueOf(th).contains("ClassCastException"), String.valueOf(th));
    }
  }

  // ------------------------------------------------- P2: wide nested switch

  private static void wideNestedSwitchMethodSize() throws Exception {
    String module = "W8J";
    int outerArms = 7;
    int innerArms = 1000;
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor w = wConstructor(module);
    ctors.put(w.id().key(), w);
    List<Ident> tags = new ArrayList<>();
    for (int i = 0; i < innerArms; i++) {
      Ident ci = conId(module, "C" + i);
      tags.add(ci);
      ctors.put(ci.key(), new Constructor(ci, null, i + 1, 0, List.of(), null));
    }
    Ident oy = lid("oy");
    Ident iy = lid("iy");
    Bind bindOy = new Bind(localBinder(oy, LIFTED),
        new ConRhs("dont-care", tags.get(3), List.of(), List.of()));
    Bind bindIy = new Bind(localBinder(iy, LIFTED),
        new ConRhs("dont-care", tags.get(500), List.of(), List.of()));
    List<Alt> outerAlts = new ArrayList<>();
    for (int i = 0; i < outerArms; i++) {
      List<Alt> innerAlts = new ArrayList<>();
      for (int j = 0; j < innerArms; j++) {
        Expr rhs = conW(module, new LitArg(intLit(String.valueOf((long) i * 1000 + j))));
        innerAlts.add(new Alt("data", tags.get(j), null, List.of(), rhs));
      }
      CaseE inner = new CaseE(new App(iy, List.of()), localBinder(lid("wi" + i), LIFTED),
          new AltType("alg", 0, null, null), innerAlts);
      outerAlts.add(new Alt("data", tags.get(i), null, List.of(), inner));
    }
    CaseE outer = new CaseE(new App(oy, List.of()), localBinder(lid("wo"), LIFTED),
        new AltType("alg", 0, null, null), outerAlts);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, false, List.of(bindOy),
            new LetE(false, false, List.of(bindIy), outer)));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, false, List.of(entry), ctors));
    } catch (Throwable th) {
      check("w8j: wide nested switch compiles", false, String.valueOf(th));
      return;
    }
    check("w8j: wide nested switch compiles", true, "");
    ClassModel cm;
    try {
      cm = ClassFile.of().parse(c.bytes());
    } catch (Throwable th) {
      check("w8j: wide nested switch parses as valid classfile", false, String.valueOf(th));
      return;
    }
    check("w8j: wide nested switch parses as valid classfile", true, "");
    int blocks = blockMethods(cm).size();
    check("w8j: wide nested switch splits into return blocks (never one merged method)",
        blocks >= 8, "blocks=" + blocks);
    Info entryInfo;
    try {
      entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      check("w8j: wide nested switch links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo, new Object[0], null, 100000, true);
    } catch (Throwable th) {
      check("w8j: wide nested switch runs without CCE", false, String.valueOf(th));
      return;
    }
    check("w8j: wide nested switch runs exactly",
        out.status == Abi.DONE && isW(out.value, 3500L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  // --------------------------------- P2: nested-primitive blowup

  /**
   * P2 #1: 7 known-WHNF algebraic arms, each holding a 1-arm known-WHNF
   * algebraic case whose right-hand side is a primitive DEFAULT leading to
   * a 1,000-arm primitive switch. Primitive switches always emit inline
   * (no skip charge, no return block), so the shallow per-case counter
   * cannot see the ~7,000 hidden alternatives: all 8 skips were consumed
   * yet one {@code b0} method held 403,354 bytes. The recursive counter
   * must force the nested dispatches into return blocks so every method
   * stays far under 64 KiB while the program still runs exactly.
   */
  private static void wideNestedPrimSwitchMethodSize() throws Exception {
    String module = "W8N";
    int outerArms = 7;
    int innerArms = 1000;
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor w = wConstructor(module);
    ctors.put(w.id().key(), w);
    List<Ident> tags = new ArrayList<>();
    for (int i = 0; i < innerArms; i++) {
      Ident ci = conId(module, "C" + i);
      tags.add(ci);
      // C500 carries the primitive field the middle switch discriminates on;
      // every other tag is nullary.
      List<Rep> fields = i == 500 ? List.of(Rep.INT) : List.of();
      ctors.put(ci.key(), new Constructor(ci, null, i + 1, fields.size(), fields, null));
    }
    Ident oy = lid("oy");
    Ident iy = lid("iy");
    Bind bindOy = new Bind(localBinder(oy, LIFTED),
        new ConRhs("dont-care", tags.get(3), List.of(), List.of()));
    Bind bindIy = new Bind(localBinder(iy, LIFTED),
        new ConRhs("dont-care", tags.get(500), List.of(new LitArg(intLit("3"))), List.of()));
    List<Alt> outerAlts = new ArrayList<>();
    for (int i = 0; i < outerArms; i++) {
      List<Alt> bigAlts = new ArrayList<>();
      for (int j = 0; j < innerArms; j++) {
        Expr rhs = conW(module, new LitArg(intLit(String.valueOf((long) i * 1000 + j))));
        bigAlts.add(new Alt("lit", null, intLit(String.valueOf(j)), List.of(), rhs));
      }
      bigAlts.add(new Alt("default", null, null, List.of(),
          conW(module, new LitArg(intLit("777777")))));
      Ident f = lid("f" + i);
      Ident sv = lid("sv" + i);
      // Primitive DEFAULT leading to the 1,000-arm primitive switch.
      Expr big = new CaseE(new App(sv, List.of()), localBinder(lid("u" + i), INT),
          new AltType("prim", 0, null, Rep.INT), bigAlts);
      Expr mid = primDefault(new App(f, List.of()), sv, big);
      // 1-arm known-WHNF algebraic case over the middle primitive switch.
      CaseE inner = new CaseE(new App(iy, List.of()), localBinder(lid("wi" + i), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", tags.get(500), null, List.of(localBinder(f, INT)), mid)));
      outerAlts.add(new Alt("data", tags.get(i), null, List.of(), inner));
    }
    CaseE outer = new CaseE(new App(oy, List.of()), localBinder(lid("wo"), LIFTED),
        new AltType("alg", 0, null, null), outerAlts);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
        new LetE(false, false, List.of(bindOy),
            new LetE(false, false, List.of(bindIy), outer)));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, false, List.of(entry), ctors));
    } catch (Throwable th) {
      check("w8n: nested-primitive switch compiles", false, String.valueOf(th));
      return;
    }
    check("w8n: nested-primitive switch compiles", true, "");
    ClassModel cm;
    try {
      cm = ClassFile.of().parse(c.bytes());
    } catch (Throwable th) {
      check("w8n: nested-primitive switch parses as valid classfile", false, String.valueOf(th));
      return;
    }
    check("w8n: nested-primitive switch parses as valid classfile", true, "");
    int blocks = blockMethods(cm).size();
    check("w8n: nested-primitive switch splits into return blocks (never one merged method)",
        blocks >= 8, "blocks=" + blocks);
    Info entryInfo;
    try {
      entryInfo = linkEntry(c, module, "entry", 1, List.of(), List.of("lifted"));
    } catch (Throwable th) {
      check("w8n: nested-primitive switch links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo, new Object[0], null, 100000, true);
    } catch (Throwable th) {
      check("w8n: nested-primitive switch runs without CCE", false, String.valueOf(th));
      return;
    }
    check("w8n: nested-primitive switch runs exactly",
        out.status == Abi.DONE && isW(out.value, 3003L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  // --------------------------------- P2: unlifted-poly wrapper blowup

  /**
   * P2 #2: 7 known-WHNF algebraic arms, each holding a 1-arm known-WHNF
   * algebraic case whose right-hand side is an UNLIFTED {@code poly}
   * DEFAULT wrapper leading to a 1,000-arm primitive switch. The wrapper's
   * binder is UNLIFTED, so {@code bindAndDispatch} sets {@code noEnter} and
   * bypasses {@code allowProvenSkip}/{@code enterThenCase} entirely,
   * emitting its DEFAULT body inline with zero skip/node charge: the old
   * header-only {@code alg}/{@code poly} shortcut in {@code
   * provenCaseNodes} then merged all 7,000 primitive arms into one {@code
   * b0} method (over 64 KiB). Counting every {@code poly} wrapper
   * transitively forces each 1-arm middle case over its node budget into a
   * return block, so every method stays far under 64 KiB while the program
   * still runs exactly. The UNLIFTED value arrives as an entry formal (a
   * heap {@code ByteArray}), so Admission needs no FFI flags.
   */
  private static void wideNestedUnliftedPolyPrimSwitchMethodSize() throws Exception {
    String module = "W8O";
    int outerArms = 7;
    int innerArms = 1000;
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor w = wConstructor(module);
    ctors.put(w.id().key(), w);
    List<Ident> tags = new ArrayList<>();
    for (int i = 0; i < innerArms; i++) {
      Ident ci = conId(module, "C" + i);
      tags.add(ci);
      // C500 carries the primitive field the primitive switch discriminates
      // on; every other tag is nullary.
      List<Rep> fields = i == 500 ? List.of(Rep.INT) : List.of();
      ctors.put(ci.key(), new Constructor(ci, null, i + 1, fields.size(), fields, null));
    }
    Ident oy = lid("oy");
    Ident iy = lid("iy");
    Ident u0 = lid("u0");
    Bind bindOy = new Bind(localBinder(oy, LIFTED),
        new ConRhs("dont-care", tags.get(3), List.of(), List.of()));
    Bind bindIy = new Bind(localBinder(iy, LIFTED),
        new ConRhs("dont-care", tags.get(500), List.of(new LitArg(intLit("3"))), List.of()));
    List<Alt> outerAlts = new ArrayList<>();
    for (int i = 0; i < outerArms; i++) {
      List<Alt> bigAlts = new ArrayList<>();
      for (int j = 0; j < innerArms; j++) {
        Expr rhs = conW(module, new LitArg(intLit(String.valueOf((long) i * 1000 + j))));
        bigAlts.add(new Alt("lit", null, intLit(String.valueOf(j)), List.of(), rhs));
      }
      bigAlts.add(new Alt("default", null, null, List.of(),
          conW(module, new LitArg(intLit("777777")))));
      Ident f = lid("f" + i);
      Ident sv = lid("sv" + i);
      // Primitive DEFAULT leading to the 1,000-arm primitive switch.
      Expr big = new CaseE(new App(sv, List.of()), localBinder(lid("u" + i), INT),
          new AltType("prim", 0, null, Rep.INT), bigAlts);
      Expr mid = primDefault(new App(f, List.of()), sv, big);
      // UNLIFTED poly DEFAULT wrapper over the entry formal: noEnter holds,
      // so the gate is bypassed and mid+big emit inline wherever this lands.
      Expr poly = new CaseE(new App(u0, List.of()),
          localBinder(lid("wu" + i), List.of(Rep.UNLIFTED)),
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), mid)));
      // 1-arm known-WHNF algebraic case over the unlifted-poly wrapper.
      CaseE inner = new CaseE(new App(iy, List.of()), localBinder(lid("wi" + i), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", tags.get(500), null, List.of(localBinder(f, INT)), poly)));
      outerAlts.add(new Alt("data", tags.get(i), null, List.of(), inner));
    }
    CaseE outer = new CaseE(new App(oy, List.of()), localBinder(lid("wo"), LIFTED),
        new AltType("alg", 0, null, null), outerAlts);
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(u0, List.of(Rep.UNLIFTED))), LIFTED,
        new LetE(false, false, List.of(bindOy),
            new LetE(false, false, List.of(bindIy), outer)));
    Compiled c;
    try {
      c = compileDoc(docMulti(module, false, List.of(entry), ctors));
    } catch (Throwable th) {
      check("w8o: unlifted-poly switch compiles", false, String.valueOf(th));
      return;
    }
    check("w8o: unlifted-poly switch compiles", true, "");
    ClassModel cm;
    try {
      cm = ClassFile.of().parse(c.bytes());
    } catch (Throwable th) {
      check("w8o: unlifted-poly switch parses as valid classfile", false, String.valueOf(th));
      return;
    }
    check("w8o: unlifted-poly switch parses as valid classfile", true, "");
    int blocks = blockMethods(cm).size();
    check("w8o: unlifted-poly switch splits into return blocks (never one merged method)",
        blocks >= 8, "blocks=" + blocks);
    Info entryInfo;
    try {
      entryInfo =
          linkEntry(c, module, "entry", 1, List.of("unlifted"), List.of("lifted"));
    } catch (Throwable th) {
      check("w8o: unlifted-poly switch links", false, String.valueOf(th));
      return;
    }
    RunOutcome out;
    try {
      out = runEntry(entryInfo,
          new Object[] {ghcjvm.rts.ByteArrayOps.newByteArray(8)}, null, 100000, true);
    } catch (Throwable th) {
      check("w8o: unlifted-poly switch runs without CCE", false, String.valueOf(th));
      return;
    }
    check("w8o: unlifted-poly switch runs exactly",
        out.status == Abi.DONE && isW(out.value, 3003L),
        "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
  }

  // --------------------------------- P2: fast-path execution proof

  private static Compiled boxIdentityModule(String module) throws Exception {
    Ident x = lid("x");
    Ident wild = lid("wild");
    Ident b = lid("b");
    Expr body = caseW(module, x, wild, b, conBox(module, new VarArg(wild)));
    Bind entry = fun(gid(module, "entry"), List.of(localBinder(x, LIFTED)), LIFTED, body);
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    Constructor w = wConstructor(module);
    Constructor box = boxConstructor(module);
    ctors.put(w.id().key(), w);
    ctors.put(box.id().key(), box);
    return compileDoc(docMulti(module, false, List.of(entry), ctors));
  }

  private static Con unboxOne(Object value, String what) throws Exception {
    if (!(value instanceof Con bx)) {
      check("w8k: " + what + " returns a Box", false, String.valueOf(value));
      throw new IllegalStateException("not a Box: " + value);
    }
    check("w8k: " + what + " Box carries one ref", bx.refCount() == 1,
        "refs=" + bx.refCount());
    Object payload = bx.ref(0);
    check("w8k: " + what + " Box holds a Con (never a Thunk)", payload instanceof Con,
        String.valueOf(payload));
    check("w8k: " + what + " Box never holds a Thunk wrapper", !(payload instanceof Thunk),
        String.valueOf(payload));
    return (Con) payload;
  }

  private static void thunkFastPathProof() throws Exception {
    Compiled c = boxIdentityModule("W8K");
    check("w8k: slow path still emitted",
        blockMethods(ClassFile.of().parse(c.bytes())).size() == 2 && countReserve(c.bytes()) == 1,
        "blocks/reserves changed");
    Info entry = linkEntry(c, "W8K", "entry", 1, List.of("lifted"), List.of("lifted"));

    // Thunk is final, so ENTERs cannot be counted by subclassing. The runtime
    // proof instead uses four independent observables: (a) body-evaluation
    // counts (an evaluated indirection runs its body zero times, an
    // unevaluated thunk exactly once — strictly fewer); (b) binder identity
    // (the case binder receives the unwrapped Con payload instance, never
    // the Thunk wrapper); (c) special payloads (a Raising payload raises via
    // ENTER and an ApStack payload is claimed to BLACKHOLE via ENTER —
    // neither dispatches inline, and neither CCEs); (d) the direct
    // single-step status below (the evaluated step never returns ENTER and
    // pushes no frame, the unevaluated step returns ENTER plus its frame).
    // Together with the static shape (fast-path guards plus one preserved
    // slow path) this proves the inline path is taken for evaluated Cons
    // and rejected otherwise.
    ValueBody db = new ValueBody(wCon(9L));
    Thunk done = new Thunk(db.self);
    Con payload = wCon(9L);
    done.publish(payload);
    check("w8k: published fixture is an indirection", done.stateAcquire() == Thunk.INDIRECTION,
        "state=" + done.stateAcquire());
    RunOutcome dout = runEntry(entry, new Object[] {done}, null, 1000, true);
    check("w8k: evaluated indirection runs exactly",
        dout.status == Abi.DONE && dout.value instanceof Con,
        "status=" + dout.status + " value=" + dout.value);
    check("w8k: evaluated indirection never evaluates the body", db.calls == 0,
        "calls=" + db.calls);
    Con got = unboxOne(dout.value, "evaluated indirection");
    check("w8k: binder receives the unwrapped Con instance (== payload, never the Thunk)",
        got == payload, "got=" + got + " payload=" + payload);

    ValueBody lb = new ValueBody(wCon(9L));
    Thunk lazy = new Thunk(lb.self);
    RunOutcome lout = runEntry(entry, new Object[] {lazy}, null, 1000, true);
    check("w8k: unevaluated thunk runs exactly",
        lout.status == Abi.DONE && lout.value instanceof Con,
        "status=" + lout.status + " value=" + lout.value);
    check("w8k: unevaluated thunk evaluates once", lb.calls == 1, "calls=" + lb.calls);
    check("w8k: fast path evaluates strictly fewer times than the slow path",
        db.calls < lb.calls, db.calls + " vs " + lb.calls);
    Con gotLazy = unboxOne(lout.value, "unevaluated thunk");
    check("w8k: unevaluated binder is a Con (never a Thunk)",
        ((Object) gotLazy) instanceof Con && !(((Object) gotLazy) instanceof Thunk),
        String.valueOf(gotLazy));

    // P2 #2: direct single-step proof that the evaluated indirection takes
    // the generated inline fast path. Body-call counts alone also pass on
    // the slow path (Thunk.enter on a settled indirection never re-runs the
    // body either), so step the generated entry block exactly once with Stop
    // on the stack: the inline fast path runs the whole case plus arm body
    // in that one step (Abi.RETURN with the result, no new frame), while the
    // unevaluated thunk takes the slow path (Abi.ENTER plus its return
    // frame) on step 1.
    {
      ValueBody sdb = new ValueBody(wCon(9L));
      Thunk sdone = new Thunk(sdb.self);
      sdone.publish(wCon(9L));
      Fiber sf = new Fiber(1000, 1 << 20, false);
      sf.pushInfo(Stop.frame(0, 1));
      sf.r[0] = sdone;
      sf.next = entry;
      int sfirst = entry.code.run(entry.label, sf);
      check("w8k: evaluated indirection skips ENTER on step 1",
          sfirst != Abi.ENTER, "firstStatus=" + sfirst);
      check("w8k: evaluated step 1 returns with the Boxed result (never ENTER)",
          sfirst == Abi.RETURN && sf.r[0] instanceof Con,
          "firstStatus=" + sfirst + " r0=" + sf.r[0]);
      check("w8k: evaluated fast path pushes no RETURN_POINT frame",
          sf.stackDepthRefs() == 1 && sf.topInfo().kind == Abi.STOP,
          "refs=" + sf.stackDepthRefs() + " top=" + sf.topInfo().name);
      check("w8k: evaluated single step never evaluates the body", sdb.calls == 0,
          "calls=" + sdb.calls);
    }
    {
      ValueBody slb = new ValueBody(wCon(9L));
      Thunk slazy = new Thunk(slb.self);
      Fiber uf = new Fiber(1000, 1 << 20, false);
      uf.pushInfo(Stop.frame(0, 1));
      uf.r[0] = slazy;
      uf.next = entry;
      int ufirst = entry.code.run(entry.label, uf);
      check("w8k: unevaluated thunk returns ENTER on step 1",
          ufirst == Abi.ENTER, "firstStatus=" + ufirst);
      check("w8k: unevaluated slow path pushes its return frame",
          uf.stackDepthRefs() == 2 && uf.topInfo().kind == Abi.RETURN_POINT,
          "refs=" + uf.stackDepthRefs() + " top=" + uf.topInfo().name);
      check("w8k: unevaluated step 1 never evaluates the body yet", slb.calls == 0,
          "calls=" + slb.calls);
    }

    HsException boom = new HsException(HsException.USER, "w8k-boom");
    Thunk raising = new Thunk(new ValueBody(wCon(1L)).self);
    raising.publishRaise(boom);
    check("w8k: raising fixture is an indirection", raising.stateAcquire() == Thunk.INDIRECTION,
        "state=" + raising.stateAcquire());
    Fiber rf = new Fiber(1000, 1 << 20, true);
    rf.pushInfo(Stop.frame(0, 1));
    rf.r[0] = raising;
    rf.next = entry;
    int rs = Dispatcher.run(rf);
    while (rs == Abi.YIELD) {
      rs = Dispatcher.run(rf);
    }
    check("w8k: raising payload never CCEs",
        rf.faultMessage() == null || !rf.faultMessage().contains("ClassCastException"),
        "fault=" + rf.faultMessage());
    check("w8k: raising payload raises (never dispatches)",
        (rs == Abi.RAISE || rs == Abi.FAULT) && rf.raised == boom,
        "status=" + rs + " raised=" + rf.raised + " fault=" + rf.faultMessage());

    // P2 #3: ApStack entries never dispatch inline: the same instanceof-Con
    // guard that rejects RaiseClosure (proven above via the raising run)
    // rejects an ApStack payload to the slow path. The old revision entered
    // the suspension directly, bypassing the generated bytecode entirely;
    // this leg instead routes a genuinely resumable one-frame ApStack
    // through the compiled entry as r[0]: Dispatcher.run must take the
    // generated slow Abi.ENTER path (never a CCE), resume the stack above
    // the thunk UPDATE frame, update the thunk to the resumed Con, and
    // return the exact CaseE arm output for it.
    Thunk suspended = new Thunk(new ValueBody(wCon(2L)).self);
    Con resumed = wCon(77L);
    suspended.publishApStack(new ApStack(
        List.of(new ApStack.FrameSnap(new ResumeCon(resumed).frame(), new long[0], new Object[0]))));
    check("w8k: apstack fixture is an indirection", suspended.stateAcquire() == Thunk.INDIRECTION,
        "state=" + suspended.stateAcquire());
    Fiber ef = new Fiber(1000, 1 << 20, false);
    ef.pushInfo(Stop.frame(0, 1));
    ef.r[0] = suspended;
    ef.next = entry;
    int es = Dispatcher.run(ef);
    while (es == Abi.YIELD) {
      es = Dispatcher.run(ef);
    }
    check("w8k: apstack through entry never CCEs",
        ef.faultMessage() == null || !ef.faultMessage().contains("ClassCastException"),
        "fault=" + ef.faultMessage());
    check("w8k: apstack through entry runs exactly",
        es == Abi.DONE && ef.r[0] instanceof Con,
        "status=" + es + " r0=" + ef.r[0] + " fault=" + ef.faultMessage());
    Con gotSuspended = null;
    try {
      gotSuspended = unboxOne(ef.r[0], "apstack through entry");
    } catch (IllegalStateException bad) {
      check("w8k: apstack through entry returns a Box", false, String.valueOf(bad));
    }
    check("w8k: apstack through entry returns the arm output for the resumed Con",
        gotSuspended == resumed, "got=" + gotSuspended + " resumed=" + resumed);
    check("w8k: apstack through entry updates the thunk to the resumed Con",
        suspended.stateAcquire() == Thunk.INDIRECTION && suspended.payload() == resumed,
        "state=" + suspended.stateAcquire() + " payload=" + suspended.payload());
  }

  // --------------------------------- join + Pap capture positives

  private static void joinPapCapturePositive() throws Exception {
    {
      String module = "W8L";
      Ident y = lid("y");
      Ident b = lid("b");
      Ident j = lid("j");
      Expr joinBody = caseW(module, y, lid("wild"), b, primDefault(
          new OpE(primop("+#"), List.of(new VarArg(b), new LitArg(intLit("1"))),
              List.of(Rep.INT), null),
          lid("s"), conW(module, new VarArg(lid("s")))));
      Bind bindY = new Bind(localBinder(y, LIFTED),
          new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))), List.of()));
      Bind joinBind = new Bind(localBinder(j, LIFTED),
          new Closure("reentrant", "none", List.of(), List.of(), joinBody, LIFTED, false));
      Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
          new LetE(false, false, List.of(bindY),
              new LetE(true, false, List.of(joinBind), new App(j, List.of()))));
      Compiled cc = compileDoc(doc(module, false, List.of(entry), wConstructor(module)));
      Info ei = linkEntry(cc, module, "entry", 1, List.of(), List.of("lifted"));
      RunOutcome out = runEntry(ei, new Object[0], null, 1000, true);
      check("w8l: join captures proven WHNF and runs exactly",
          out.status == Abi.DONE && isW(out.value, 6L),
          "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
    }
    {
      String module = "W8M";
      Ident y = lid("y");
      Ident f = lid("f");
      Ident bx = lid("bx");
      Ident x = lid("x");
      Ident b = lid("b");
      Ident s = lid("s");
      Ident fp = lid("fp");
      Ident r = lid("r");
      Expr papTail = primDefault(
          new OpE(primop("+#"), List.of(new VarArg(b), new VarArg(x)),
              List.of(Rep.INT), null),
          s, conW(module, new VarArg(s)));
      Expr papBody = caseW(module, y, lid("wild"), b, papTail);
      Bind bindY = new Bind(localBinder(y, LIFTED),
          new ConRhs("dont-care", conId(module, "W"), List.of(new LitArg(intLit("5"))), List.of()));
      Bind bindF = new Bind(localBinder(f, LIFTED),
          new Closure("reentrant", "none", List.of(y), List.of(localBinder(x, INT)), papBody,
              LIFTED, false));
      Bind bindB = new Bind(localBinder(bx, LIFTED),
          new ConRhs("dont-care", conId(module, "Box"), List.of(new VarArg(f)), List.of()));
      Expr apply = new App(fp, List.of(new LitArg(intLit("1"))));
      Expr inner = new CaseE(apply, localBinder(lid("wildI"), LIFTED),
          new AltType("alg", 0, null, null),
          List.of(new Alt("data", conId(module, "W"), null, List.of(localBinder(r, INT)),
              conW(module, new VarArg(r)))));
      Expr outer = caseBox(module, bx, lid("wildB"), fp, inner);
      Bind entry = fun(gid(module, "entry"), List.of(localBinder(lid("s0"), List.of())), LIFTED,
          new LetE(false, false, List.of(bindY),
              new LetE(false, false, List.of(bindF),
                  new LetE(false, false, List.of(bindB), outer))));
      Map<String, Constructor> ctors = new LinkedHashMap<>();
      Constructor w = wConstructor(module);
      Constructor box = boxConstructor(module);
      ctors.put(w.id().key(), w);
      ctors.put(box.id().key(), box);
      Compiled cc = compileDoc(docMulti(module, false, List.of(entry), ctors));
      Info ei = linkEntry(cc, module, "entry", 1, List.of(), List.of("lifted"));
      RunOutcome out = runEntry(ei, new Object[0], null, 1000, true);
      check("w8m: Pap captures proven WHNF and runs exactly",
          out.status == Abi.DONE && isW(out.value, 6L),
          "status=" + out.status + " value=" + out.value + " fault=" + out.fiber.faultMessage());
    }
  }
}
