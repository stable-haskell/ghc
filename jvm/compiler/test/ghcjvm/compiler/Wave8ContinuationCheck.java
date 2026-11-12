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
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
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
    int blocks = blockMethods(ClassFile.of().parse(c.bytes())).size();
    check("w8f: 60 nested proven cases stay in few blocks", blocks <= 10, "blocks=" + blocks);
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
}
