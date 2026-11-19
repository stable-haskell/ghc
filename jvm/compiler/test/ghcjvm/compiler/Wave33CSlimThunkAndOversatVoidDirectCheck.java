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
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Wave 33C check: array-free wide updating thunks plus direct oversaturated
 * {@code [VOID]} calls with an inline {@code applyVoid} epilogue.
 *
 * <ul>
 *   <li>Pillar 1: the five wide flat updating-thunk shapes ({@code (2,0)},
 *   {@code (0,3)}, {@code (1,2)}, {@code (2,1)}, {@code (2,2)}) allocate
 *   through {@code Thunk.ofWord2 / ofRef3 / ofWord1Ref2 / ofWord2Ref1 /
 *   ofWord2Ref2} (non-recursive) or fill through {@code setEnvWord2 /
 *   setEnvRef3 / setEnvWord1Ref2 / setEnvWord2Ref1 / setEnvWord2Ref2}
 *   (recursive {@code letrec}) with zero {@code newarray}/{@code anewarray},
 *   evaluate exactly, memoize, clear on publish, and survive revert; the
 *   sealed {@code Thunk} taxonomy keeps its shape for
 *   {@code WaveCasSlice3CausalJfrCheck}.</li>
 *   <li>Pillar 2: tail and non-tail oversaturated known {@code [VOID]} calls
 *   (same-module and cross-module) run the callee directly with the void
 *   frame pre-pushed and consume it inline — zero dispatcher bounces on the
 *   grant path — with exact result parity in checking mode, on decline, and
 *   under the legacy kill switch.</li>
 * </ul>
 *
 * <p>Run in both modes: {@code java ... ghcjvm.compiler.Wave33CSlimThunkAndOversatVoidDirectCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true}.
 */
@SuppressWarnings("try") // PropGuard try-with-resources: close() is the whole point.
public final class Wave33CSlimThunkAndOversatVoidDirectCheck {
  private Wave33CSlimThunkAndOversatVoidDirectCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int checks;

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    checks = 0;
    wideFactoriesRts();
    wideSettersRts();
    wideSealedRefusalsRts();
    wideRtsKillSwitch();
    widePermittedShape();
    wideNonRecursiveCodegen();
    wideRecursiveCodegen();
    wideCodegenKillSwitch();
    oversatTailSameModule();
    oversatNonTailSameModule();
    oversatCrossModule();
    oversatCatchRaise();
    oversatKillSwitch();
    oversatDeclineParity();
    oversatTryConsumeUnit();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("WAVE33C-CHECK: FAILURES=" + n);
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
    System.out.println("WAVE33C-CHECK: PASS (" + checks + " checks)");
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

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static final class PropGuard implements AutoCloseable {
    private final String key;
    private final String saved;

    PropGuard(String key, String value) {
      this.key = key;
      this.saved = System.getProperty(key);
      System.setProperty(key, value);
    }

    @Override
    public void close() {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  // ---------------------------------------------------------- JSTG builders

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INTS = List.of(Rep.INT);

  private static Ident lid(String name, int ord) {
    // Canonical key must be canonical JSON (Codegen re-parses it).
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name + "#" + ord);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, ord);
  }

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder voidBinder(String name, int ord) {
    return new Binder(lid(name, ord), List.of(), false);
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

  private static Bind localThunk(Binder binder, Expr body) {
    return new Bind(binder,
        new Closure("updatable", "none", List.of(), List.of(), body, LIFTED, false));
  }

  private static Doc docOf(String module, List<Bind> binds, boolean rec,
      Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(rec, binds)), ctors,
        Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(Doc doc, Map<String, Doc> extraModules) throws Exception {
    Map<String, Doc> all = new LinkedHashMap<>();
    all.put(doc.module(), doc);
    if (extraModules != null) {
      all.putAll(extraModules);
    }
    Admission admission = new Admission(all);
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

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("w33c: " + what + " passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33c: " + what + " passes Loader.check", false, String.valueOf(rej));
    }
  }

  private static Map<String, byte[]> filesOf(Compiled c) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(StandardCharsets.UTF_8));
    return files;
  }

  private static Info linkSingle(Compiled c, String module, String entry, int arity,
      List<String> argReps, List<String> resultReps) throws Exception {
    return new Linker(filesOf(c)).link(module, entry, arity, argReps, resultReps);
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static List<String> thunkInvokes(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals("ghcjvm/rts/Thunk")) {
          out.add(inv.method().name().stringValue());
        }
      }
    }
    return out;
  }

  private static int countArrayNews(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof Instruction in
            && (in.opcode() == Opcode.NEWARRAY || in.opcode() == Opcode.ANEWARRAY)) {
          n++;
        }
      }
    }
    return n;
  }

  private static List<String> indyApplyCalls(byte[] bytes) throws Exception {
    List<String> out = new ArrayList<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : m.code().get().elementList()) {
        if (el instanceof InvokeDynamicInstruction indy) {
          java.lang.constant.DirectMethodHandleDesc bsm = indy.bootstrapMethod();
          if (bsm != null && bsm.owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))) {
            out.add(indy.name().stringValue());
          }
        }
      }
    }
    return out;
  }

  private static final class Probe extends Code {
    int runs;
    final Object result;

    Probe(Object result) {
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  private static Info probeInfo(Probe p, String name) {
    return Info.thunk(p, 0, name);
  }

  /** Raising action: sets {@code f.raised} and returns {@code RAISE}. */
  private static final class RaiseAction extends Code {
    final HsException ex;
    private final Info self;

    RaiseAction(HsException ex) {
      this.ex = ex;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "w33c-raise", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      f.raised = ex;
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info intBoxInfo() {
    return Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
  }

  private static Con intCon(long v) {
    return Con.make(intBoxInfo(), new long[] {v}, new Object[0]);
  }

  private record ThunkCalls(List<String> factories, List<String> fills, int arrayNews) {}

  private static ThunkCalls thunkCalls(MethodModel m) {
    List<String> factories = new ArrayList<>();
    List<String> fills = new ArrayList<>();
    int arrayNews = 0;
    if (m.code().isEmpty()) {
      return new ThunkCalls(factories, fills, arrayNews);
    }
    for (CodeElement el : m.code().get().elementList()) {
      if (el instanceof Instruction in
          && (in.opcode() == Opcode.NEWARRAY || in.opcode() == Opcode.ANEWARRAY)) {
        arrayNews++;
      }
      if (el instanceof InvokeInstruction ii
          && "ghcjvm/rts/Thunk".equals(ii.method().owner().asInternalName())) {
        String name = ii.method().name().stringValue();
        if (ii.opcode() == Opcode.INVOKESTATIC && name.startsWith("of")) {
          factories.add(name);
        }
        if (ii.opcode() == Opcode.INVOKEVIRTUAL && name.startsWith("setEnv")) {
          fills.add(name);
        }
      }
    }
    return new ThunkCalls(List.copyOf(factories), List.copyOf(fills), arrayNews);
  }

  private static int methodArrayNewsFor(byte[] bytes, String thunkName) throws Exception {
    int total = 0;
    boolean found = false;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      ThunkCalls calls = thunkCalls(m);
      if (calls.factories().contains(thunkName) || calls.fills().contains(thunkName)) {
        found = true;
        total += calls.arrayNews();
      }
    }
    if (!found) {
      throw new IllegalStateException("no method invokes Thunk." + thunkName);
    }
    return total;
  }

  // ------------------------------------------------- Pillar 1: RTS carriers

  private static void wideFactoriesRts() {
    try {
      Probe probe = new Probe(intCon(1));
      Info info = probeInfo(probe, "w33c-wide");
      Object a = new Object();
      Object b = new Object();
      Object c = new Object();

      Thunk w2 = Thunk.ofWord2(info, 11L, 22L);
      check("w33c: ofWord2 is N", w2 instanceof Thunk.N, String.valueOf(w2.getClass()));
      check("w33c: ofWord2 lanes", w2.wordCount() == 2 && w2.refCount() == 0
          && w2.wordAt(0) == 11L && w2.wordAt(1) == 22L
          && w2.words().length == 2 && w2.words()[0] == 11L && w2.words()[1] == 22L
          && w2.refs().length == 0, "bad w2 lanes");
      Fiber fW2 = freshFiber();
      w2.enter(fW2);
      check("w33c: ofWord2 registers", fW2.w[0] == 11L && fW2.w[1] == 22L && fW2.r[0] == null,
          "w0=" + fW2.w[0]);

      Thunk r3 = Thunk.ofRef3(info, a, b, c);
      check("w33c: ofRef3 is N", r3 instanceof Thunk.N, String.valueOf(r3.getClass()));
      check("w33c: ofRef3 lanes", r3.wordCount() == 0 && r3.refCount() == 3
          && r3.refAt(0) == a && r3.refAt(1) == b && r3.refAt(2) == c
          && r3.refs().length == 3 && r3.words().length == 0, "bad r3 lanes");
      Fiber fR3 = freshFiber();
      r3.enter(fR3);
      check("w33c: ofRef3 registers",
          fR3.r[0] == a && fR3.r[1] == b && fR3.r[2] == c, "bad r3 regs");

      Thunk w1r2 = Thunk.ofWord1Ref2(info, 7L, a, b);
      check("w33c: ofWord1Ref2 is N", w1r2 instanceof Thunk.N,
          String.valueOf(w1r2.getClass()));
      check("w33c: ofWord1Ref2 lanes", w1r2.wordCount() == 1 && w1r2.refCount() == 2
          && w1r2.wordAt(0) == 7L && w1r2.refAt(0) == a && w1r2.refAt(1) == b,
          "bad w1r2 lanes");
      Fiber fW1R2 = freshFiber();
      w1r2.enter(fW1R2);
      check("w33c: ofWord1Ref2 registers",
          fW1R2.w[0] == 7L && fW1R2.r[0] == a && fW1R2.r[1] == b, "bad w1r2 regs");

      Thunk w2r1 = Thunk.ofWord2Ref1(info, 8L, 9L, a);
      check("w33c: ofWord2Ref1 is N", w2r1 instanceof Thunk.N,
          String.valueOf(w2r1.getClass()));
      check("w33c: ofWord2Ref1 lanes", w2r1.wordCount() == 2 && w2r1.refCount() == 1
          && w2r1.wordAt(0) == 8L && w2r1.wordAt(1) == 9L && w2r1.refAt(0) == a,
          "bad w2r1 lanes");
      Fiber fW2R1 = freshFiber();
      w2r1.enter(fW2R1);
      check("w33c: ofWord2Ref1 registers",
          fW2R1.w[0] == 8L && fW2R1.w[1] == 9L && fW2R1.r[0] == a, "bad w2r1 regs");

      Thunk w2r2 = Thunk.ofWord2Ref2(info, 1L, 2L, a, b);
      check("w33c: ofWord2Ref2 is N", w2r2 instanceof Thunk.N,
          String.valueOf(w2r2.getClass()));
      check("w33c: ofWord2Ref2 lanes", w2r2.wordCount() == 2 && w2r2.refCount() == 2
          && w2r2.wordAt(0) == 1L && w2r2.wordAt(1) == 2L
          && w2r2.refAt(0) == a && w2r2.refAt(1) == b, "bad w2r2 lanes");
      Fiber fW2R2 = freshFiber();
      w2r2.enter(fW2R2);
      check("w33c: ofWord2Ref2 registers",
          fW2R2.w[0] == 1L && fW2R2.w[1] == 2L && fW2R2.r[0] == a && fW2R2.r[1] == b,
          "bad w2r2 regs");

      // Bounds: out-of-range lanes throw exactly like the array carriers.
      boolean wordGone = false;
      try {
        w2.wordAt(2);
      } catch (IndexOutOfBoundsException expected) {
        wordGone = true;
      }
      check("w33c: ofWord2 wordAt(2) throws", wordGone, "no throw");
      boolean refGone = false;
      try {
        r3.refAt(3);
      } catch (IndexOutOfBoundsException expected) {
        refGone = true;
      }
      check("w33c: ofRef3 refAt(3) throws", refGone, "no throw");
      boolean w1r2WordGone = false;
      try {
        w1r2.wordAt(1);
      } catch (IndexOutOfBoundsException expected) {
        w1r2WordGone = true;
      }
      check("w33c: ofWord1Ref2 wordAt(1) throws", w1r2WordGone, "no throw");
    } catch (Throwable t) {
      check("w33c: wide factories RTS", false, String.valueOf(t));
    }
  }

  private static void wideSettersRts() {
    try {
      Probe probe = new Probe(intCon(2));
      Info info = probeInfo(probe, "w33c-wide-set");
      Object a = new Object();
      Object b = new Object();

      Thunk w2 = new Thunk(info);
      w2.setEnvWord2(3L, 4L);
      check("w33c: setEnvWord2 lanes",
          w2.wordCount() == 2 && w2.refCount() == 0 && w2.wordAt(1) == 4L, "bad");
      Fiber f = freshFiber();
      w2.enter(f);
      check("w33c: setEnvWord2 registers", f.w[0] == 3L && f.w[1] == 4L && f.r[0] == null,
          "bad regs");

      Thunk r3 = new Thunk(info);
      r3.setEnvRef3(a, b, a);
      check("w33c: setEnvRef3 lanes",
          r3.refCount() == 3 && r3.refAt(2) == a, "bad");
      Fiber f2 = freshFiber();
      r3.enter(f2);
      check("w33c: setEnvRef3 registers",
          f2.r[0] == a && f2.r[1] == b && f2.r[2] == a, "bad regs");

      Thunk w1r2 = new Thunk(info);
      w1r2.setEnvWord1Ref2(5L, a, b);
      check("w33c: setEnvWord1Ref2 lanes",
          w1r2.wordCount() == 1 && w1r2.refCount() == 2 && w1r2.wordAt(0) == 5L
              && w1r2.refAt(1) == b,
          "bad");

      Thunk w2r1 = new Thunk(info);
      w2r1.setEnvWord2Ref1(6L, 7L, b);
      check("w33c: setEnvWord2Ref1 lanes",
          w2r1.wordCount() == 2 && w2r1.refCount() == 1 && w2r1.wordAt(0) == 6L
              && w2r1.refAt(0) == b,
          "bad");

      Thunk w2r2 = new Thunk(info);
      w2r2.setEnvWord2Ref2(8L, 9L, a, b);
      Fiber f3 = freshFiber();
      w2r2.enter(f3);
      check("w33c: setEnvWord2Ref2 registers",
          f3.w[0] == 8L && f3.w[1] == 9L && f3.r[0] == a && f3.r[1] == b, "bad regs");

      // Memoization: the body runs once across two forces; publish clears.
      Con result = intCon(33);
      Probe counting = new Probe(result);
      Info cinfo = probeInfo(counting, "w33c-memo");
      Thunk memo = Thunk.ofWord2Ref1(cinfo, 1L, 2L, a);
      Fiber mf1 = freshFiber();
      check("w33c: memo first enter claims", memo.enter(mf1) == Abi.CONTINUE
          && mf1.w[0] == 1L && mf1.w[1] == 2L && mf1.r[0] == a, "claim failed");
      int bst = memo.info.code.run(0, mf1);
      check("w33c: memo body runs once", bst == Abi.RETURN && counting.runs == 1
          && mf1.r[0] == result, "st=" + bst + " runs=" + counting.runs);
      memo.publish(result);
      check("w33c: memo published clears env", memo.stateAcquire() == Thunk.INDIRECTION
          && memo.payload() == result && memo.refCount() == 0 && memo.wordCount() == 0
          && memo.refs().length == 0 && memo.words().length == 0, "env kept");
      Fiber mf2 = freshFiber();
      memo.enter(mf2);
      check("w33c: memo second force runs once", counting.runs == 1
          && memo.payload() == result, "runs=" + counting.runs);

      // Revert keeps the knot (INV-HEAP-002 / L4): slot0 survives owner death.
      Thunk knot = new Thunk(info);
      knot.setEnvWord2Ref2(9L, 10L, a, b);
      Fiber kf = freshFiber();
      check("w33c: revert claim loads env", knot.enter(kf) == Abi.CONTINUE
          && kf.w[0] == 9L && kf.w[1] == 10L && kf.r[0] == a && kf.r[1] == b,
          "claim failed");
      knot.revertBlackhole();
      check("w33c: revert preserves env",
          knot.stateAcquire() == Thunk.UNEVALUATED && knot.wordCount() == 2
              && knot.refCount() == 2 && knot.wordAt(0) == 9L && knot.refAt(1) == b,
          "env lost");
      Fiber kf2 = freshFiber();
      check("w33c: re-enter after revert", knot.enter(kf2) == Abi.CONTINUE
          && kf2.w[0] == 9L && kf2.w[1] == 10L && kf2.r[0] == a && kf2.r[1] == b,
          "re-enter failed");
    } catch (Throwable t) {
      check("w33c: wide setters RTS", false, String.valueOf(t));
    }
  }

  private static void wideSealedRefusalsRts() {
    try {
      Probe probe = new Probe(intCon(3));
      Info info = probeInfo(probe, "w33c-sealed");
      Object a = new Object();
      Object b = new Object();
      int refused = 0;
      Thunk[] sealed = {
          Thunk.ofRef1(info, a), Thunk.ofRef2(info, a, b), Thunk.ofWord1(info, 1L),
          Thunk.ofWord1Ref1(info, 1L, a),
          Thunk.selector(info, a, 0), new Thunk.SingleEntry(info),
      };
      for (Thunk t : sealed) {
        try {
          t.setEnvWord2(1L, 2L);
        } catch (IllegalStateException expected) {
          refused++;
        }
        try {
          t.setEnvRef3(a, b, a);
        } catch (IllegalStateException expected) {
          refused++;
        }
        try {
          t.setEnvWord1Ref2(1L, a, b);
        } catch (IllegalStateException expected) {
          refused++;
        }
        try {
          t.setEnvWord2Ref1(1L, 2L, a);
        } catch (IllegalStateException expected) {
          refused++;
        }
        try {
          t.setEnvWord2Ref2(1L, 2L, a, b);
        } catch (IllegalStateException expected) {
          refused++;
        }
      }
      check("w33c: sealed shapes refuse wide setters", refused == sealed.length * 5,
          "refused=" + refused + " want=" + (sealed.length * 5));
      // Post-entry mutation still refuses (requireUnclaimed).
      Thunk live = Thunk.ofWord2Ref1(info, 1L, 2L, a);
      live.enter(freshFiber());
      boolean claimed = false;
      try {
        live.setEnvWord2(3L, 4L);
      } catch (IllegalStateException expected) {
        claimed = true;
      }
      check("w33c: post-entry wide setter refuses", claimed, "no throw");
    } catch (Throwable t) {
      check("w33c: sealed refusals RTS", false, String.valueOf(t));
    }
  }

  private static void wideRtsKillSwitch() {
    try {
      Probe probe = new Probe(intCon(4));
      Info info = probeInfo(probe, "w33c-kill");
      Object a = new Object();
      try (PropGuard g = new PropGuard("ghcjvm.rts.wideFlatThunk", "false")) {
        Thunk t = Thunk.of(info, new long[] {1L, 2L}, new Object[] {a});
        check("w33c: killed of() stays N", t instanceof Thunk.N, String.valueOf(t.getClass()));
        check("w33c: killed of() lanes", t.wordCount() == 2 && t.refCount() == 1
            && t.wordAt(1) == 2L && t.refAt(0) == a, "bad lanes");
        Fiber f = freshFiber();
        t.enter(f);
        check("w33c: killed of() registers", f.w[0] == 1L && f.w[1] == 2L && f.r[0] == a,
            "bad regs");
        Thunk s = new Thunk(info);
        s.setEnv(new long[] {5L}, new Object[] {a, a});
        check("w33c: killed setEnv lanes",
            s.wordCount() == 1 && s.refCount() == 2 && s.wordAt(0) == 5L, "bad lanes");
      }
      check("w33c: RTS gate defaults on", Thunk.isWideFlatThunkEnabled(), "gate off by default");
    } catch (Throwable t) {
      check("w33c: RTS kill switch", false, String.valueOf(t));
    }
  }

  private static void widePermittedShape() {
    try {
      Set<Class<?>> seen = new HashSet<>();
      Deque<Class<?>> queue = new ArrayDeque<>();
      queue.add(Thunk.class);
      while (!queue.isEmpty()) {
        Class<?> c = queue.removeFirst();
        if (!seen.add(c)) {
          continue;
        }
        Class<?>[] children = c.getPermittedSubclasses();
        if (children != null) {
          for (Class<?> child : children) {
            queue.add(child);
          }
        }
      }
      Set<String> names = new HashSet<>();
      for (Class<?> c : seen) {
        names.add(c.getName());
      }
      Set<String> want = Set.of("ghcjvm.rts.Thunk", "ghcjvm.rts.Thunk$R1",
          "ghcjvm.rts.Thunk$R2", "ghcjvm.rts.Thunk$W1", "ghcjvm.rts.Thunk$W1R1",
          "ghcjvm.rts.Thunk$N", "ghcjvm.rts.Thunk$SingleEntry",
          "ghcjvm.rts.Thunk$Selector", "ghcjvm.rts.Thunk$SingleEntry$R2",
          "ghcjvm.rts.Thunk$SingleEntry$R3", "ghcjvm.rts.Thunk$SingleEntry$W1",
          "ghcjvm.rts.Thunk$SingleEntry$W2", "ghcjvm.rts.Thunk$SingleEntry$W1R1",
          "ghcjvm.rts.Thunk$SingleEntry$W2R1", "ghcjvm.rts.Thunk$SingleEntry$W2R2",
          "ghcjvm.rts.Thunk$SingleEntry$W1R2");
      check("w33c: permitted Thunk taxonomy unchanged", names.equals(want),
          "seen=" + names);
      boolean noEnv = true;
      for (String n : names) {
        if (n.contains("Env")) {
          noEnv = false;
        }
      }
      check("w33c: no Env carrier in taxonomy", noEnv, "leak");
      // Base fields unchanged: caf, info, slot0, stateOrPayload.
      Set<String> fields = new HashSet<>();
      for (java.lang.reflect.Field f : Thunk.class.getDeclaredFields()) {
        if (!f.isSynthetic() && !java.lang.reflect.Modifier.isStatic(f.getModifiers())) {
          fields.add(f.getName());
        }
      }
      check("w33c: Thunk instance fields unchanged",
          fields.equals(Set.of("caf", "info", "slot0", "stateOrPayload")),
          String.valueOf(fields));
    } catch (Throwable t) {
      check("w33c: permitted shape", false, String.valueOf(t));
    }
  }

  // ------------------------------------------ Pillar 1: codegen emission

  private record WideShape(String suffix, List<String> wordReps, List<String> refReps,
      String factory, String setter) {}

  private static final List<WideShape> WIDE_SHAPES = List.of(
      new WideShape("W2", List.of("int", "int"), List.of(), "ofWord2", "setEnvWord2"),
      new WideShape("R3", List.of(), List.of("lifted", "lifted", "lifted"), "ofRef3",
          "setEnvRef3"),
      new WideShape("W1R2", List.of("int"), List.of("lifted", "lifted"), "ofWord1Ref2",
          "setEnvWord1Ref2"),
      new WideShape("W2R1", List.of("int", "int"), List.of("lifted"), "ofWord2Ref1",
          "setEnvWord2Ref1"),
      new WideShape("W2R2", List.of("int", "int"), List.of("lifted", "lifted"),
          "ofWord2Ref2", "setEnvWord2Ref2"));

  private static List<Rep> repsOf(List<String> reps) {
    List<Rep> out = new ArrayList<>();
    for (String r : reps) {
      out.add(r.equals("int") ? Rep.INT : Rep.LIFTED);
    }
    return out;
  }

  private static List<List<Rep>> argRepsOf(List<String> wordReps, List<String> refReps) {
    List<List<Rep>> out = new ArrayList<>();
    for (String r : wordReps) {
      out.add(List.of(Rep.INT));
    }
    for (String r : refReps) {
      out.add(List.of(Rep.LIFTED));
    }
    return out;
  }

  /**
   * Escape library for the non-recursive wide-flat test: {@code use5} takes
   * five opaque values and forces each through a case chain, returning the
   * last. Compiled separately, so the caller cannot fold the lets away: every
   * thunk escapes to an unknown callee and must be heap-allocated.
   */
  private static Doc wideEscapeLib() {
    String module = "W33CNL";
    Ident a = lid("a", 0);
    Ident b = lid("b", 1);
    Ident c = lid("c", 2);
    Ident d = lid("d", 3);
    Ident e = lid("e", 4);
    Ident s = lid("s", 5);
    Expr force = new App(e, List.of());
    int ord = 6;
    for (Ident v : List.of(d, c, b, a)) {
      Ident u = lid("u" + ord, ord);
      ord++;
      force = new CaseE(new App(v, List.of()), localBinder(u, LIFTED),
          new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(), force)));
    }
    List<Binder> formals = List.of(localBinder(a, LIFTED), localBinder(b, LIFTED),
        localBinder(c, LIFTED), localBinder(d, LIFTED), localBinder(e, LIFTED),
        new Binder(s, List.of(), false));
    Bind use = fun(gid("u", module, "use5"), formals, LIFTED, force);
    return docOf(module, List.of(use), false, Map.of());
  }

  /**
   * Caller for the non-recursive wide-flat test: all five wide shapes as
   * nested lets escaping to the opaque {@code use5}. A same-module case
   * chain would be folded to direct construction (no Thunk at all); the
   * cross-module call keeps every let heap-allocated, so each shape
   * allocates through its flat factory under {@code wideFlatThunk=true} and
   * through general {@code setEnv} otherwise.
   */
  private static Doc wideEscapeCaller() {
    String module = "W33CNQ";
    Ident boxW2 = conIdent("u", module, "BoxW2");
    Ident boxR3 = conIdent("u", module, "BoxR3");
    Ident boxW1R2 = conIdent("u", module, "BoxW1R2");
    Ident boxW2R1 = conIdent("u", module, "BoxW2R1");
    Ident boxW2R2 = conIdent("u", module, "BoxW2R2");
    Map<String, Constructor> ctors = Map.of(boxW2.key(),
        new Constructor(boxW2, null, 1, 2, List.of(Rep.INT, Rep.INT), null),
        boxR3.key(), new Constructor(boxR3, null, 1, 3,
            List.of(Rep.LIFTED, Rep.LIFTED, Rep.LIFTED), null),
        boxW1R2.key(), new Constructor(boxW1R2, null, 1, 3,
            List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), null),
        boxW2R1.key(), new Constructor(boxW2R1, null, 1, 3,
            List.of(Rep.INT, Rep.INT, Rep.LIFTED), null),
        boxW2R2.key(), new Constructor(boxW2R2, null, 1, 4,
            List.of(Rep.INT, Rep.INT, Rep.LIFTED, Rep.LIFTED), null));
    Ident w1 = lid("w1", 0);
    Ident w2 = lid("w2", 1);
    Ident r1 = lid("r1", 2);
    Ident r2 = lid("r2", 3);
    Ident r3 = lid("r3", 4);
    Ident s = lid("s", 5);
    Ident a = lid("a", 6);
    Ident b = lid("b", 7);
    Ident c = lid("c", 8);
    Ident d = lid("d", 9);
    Ident e = lid("e", 10);
    Bind ba = localThunk(localBinder(a, LIFTED),
        new ConE(boxW2, List.of(new VarArg(w1), new VarArg(w2)),
            List.of(List.of(Rep.INT), List.of(Rep.INT))));
    Bind bb = localThunk(localBinder(b, LIFTED),
        new ConE(boxR3, List.of(new VarArg(r1), new VarArg(r2), new VarArg(r3)),
            List.of(LIFTED, LIFTED, LIFTED)));
    Bind bc = localThunk(localBinder(c, LIFTED),
        new ConE(boxW1R2, List.of(new VarArg(w1), new VarArg(r1), new VarArg(r2)),
            List.of(List.of(Rep.INT), LIFTED, LIFTED)));
    Bind bd = localThunk(localBinder(d, LIFTED),
        new ConE(boxW2R1, List.of(new VarArg(w1), new VarArg(w2), new VarArg(r1)),
            List.of(List.of(Rep.INT), List.of(Rep.INT), LIFTED)));
    Bind be = localThunk(localBinder(e, LIFTED),
        new ConE(boxW2R2,
            List.of(new VarArg(w1), new VarArg(w2), new VarArg(r1), new VarArg(r2)),
            List.of(List.of(Rep.INT), List.of(Rep.INT), LIFTED, LIFTED)));
    List<Binder> formals = List.of(localBinder(w1, List.of(Rep.INT)),
        localBinder(w2, List.of(Rep.INT)), localBinder(r1, LIFTED),
        localBinder(r2, LIFTED), localBinder(r3, LIFTED),
        new Binder(s, List.of(), false));
    Ident use5 = gid("u", "W33CNL", "use5");
    Expr body = new App(use5, List.of(new VarArg(a), new VarArg(b), new VarArg(c),
        new VarArg(d), new VarArg(e), new VarArg(s)));
    Expr nested = new LetE(false, false, List.of(be), body);
    nested = new LetE(false, false, List.of(bd), nested);
    nested = new LetE(false, false, List.of(bc), nested);
    nested = new LetE(false, false, List.of(bb), nested);
    nested = new LetE(false, false, List.of(ba), nested);
    Bind entry = fun(gid("u", module, "entry"), formals, LIFTED, nested);
    return docOf(module, List.of(entry), false, ctors);
  }

  private static void wideNonRecursiveCodegen() {
    // optimisticEval=false keeps the ConE lets lazy: the Tier-1 eager fold
    // would otherwise evaluate these total bodies inline with zero Thunk
    // allocation, leaving nothing for the flat factories to allocate. The
    // lazy path under test (flat factories vs general setEnv) is orthogonal
    // to that fold, which Wave15's own suite pins.
    try (PropGuard g = new PropGuard("ghcjvm.codegen.wideFlatThunk", "true");
        PropGuard eager = new PropGuard("ghcjvm.optimisticEval", "false")) {
      Doc lib = wideEscapeLib();
      Doc caller = wideEscapeCaller();
      Map<String, Doc> extra = Map.of(lib.module(), lib);
      Compiled lc = compileDoc(lib, Map.of(caller.module(), caller));
      checkLoader(lc, "W33CNL escape lib");
      Compiled c = compileDoc(caller, extra);
      checkLoader(c, "W33CNQ wide flat");
      List<String> invokes = thunkInvokes(c.bytes());
      for (WideShape shape : WIDE_SHAPES) {
        check("w33c: W33CNQ emits " + shape.factory(),
            invokes.contains(shape.factory()), String.valueOf(invokes));
        check("w33c: W33CNQ " + shape.factory() + " zero arrays",
            methodArrayNewsFor(c.bytes(), shape.factory()) == 0, "arrays present");
      }
      check("w33c: W33CNQ keeps no setEnv",
          invokes.stream().noneMatch(n -> n.equals("setEnv")), String.valueOf(invokes));
      Map<String, byte[]> files = new LinkedHashMap<>(filesOf(lc));
      files.putAll(filesOf(c));
      Info[] pair = new Linker(files).linkUnion("W33CNQ", "entry", 6,
          List.of("int", "int", "lifted", "lifted", "lifted"), List.of("lifted"),
          "W33CNL", "use5", 6,
          List.of("lifted", "lifted", "lifted", "lifted", "lifted"),
          List.of("lifted"));
      Object o1 = new Object();
      Object o2 = new Object();
      Object o3 = new Object();
      Fiber f = freshFiber();
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = o1;
      f.r[1] = o2;
      f.r[2] = o3;
      f.w[0] = 41L;
      f.w[1] = 42L;
      f.next = pair[0];
      int status = pump(f);
      Object got = f.r[0];
      check("w33c: W33CNQ evaluates",
          status == Abi.DONE && f.faultMessage() == null
              && checkWideCon(got, new long[] {41L, 42L}, new Object[] {o1, o2}),
          "status=" + status + " got=" + got);
    } catch (Throwable t) {
      check("w33c: wide non-recursive codegen", false, String.valueOf(t));
    }
  }

  private static boolean checkWideCon(Object got, long[] words, Object[] refs) {
    if (!(got instanceof Con c)) {
      return false;
    }
    if (c.wordCount() != words.length || c.refCount() != refs.length) {
      return false;
    }
    for (int i = 0; i < words.length; i++) {
      if (c.word(i) != words[i]) {
        return false;
      }
    }
    for (int i = 0; i < refs.length; i++) {
      if (c.ref(i) != refs[i]) {
        return false;
      }
    }
    return true;
  }

  /** Pack(a, b) shape check for the oversaturated fixtures: a 2-ref Con. */
  private static boolean checkPack(Object got, Object r0, Object r1) {
    return got instanceof Con c && c.wordCount() == 0 && c.refCount() == 2
        && c.ref(0) == r0 && c.ref(1) == r1;
  }

  private static Object runEntry(Info entry, Object[] refs, long[] words) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static void wideRecursiveCodegen() {
    try (PropGuard g = new PropGuard("ghcjvm.codegen.wideFlatThunk", "true")) {
      String module = "W33CRC";
      // letrec: t1 = BoxW2R2(w1, w2, r1, t2); t2 = BoxW1R2(w2, t1, r2); force t1.
      Ident box22 = conIdent("u", module, "BoxW2R2");
      Ident box12 = conIdent("u", module, "BoxW1R2");
      Constructor c22 = new Constructor(box22, null, 1, 4,
          List.of(Rep.INT, Rep.INT, Rep.LIFTED, Rep.LIFTED), null);
      Constructor c12 = new Constructor(box12, null, 1, 3,
          List.of(Rep.INT, Rep.LIFTED, Rep.LIFTED), null);
      Ident w1 = lid("w1", 0);
      Ident w2 = lid("w2", 1);
      Ident r1 = lid("r1", 2);
      Ident r2 = lid("r2", 3);
      Ident s = lid("s", 4);
      Ident t1 = lid("t1", 5);
      Ident t2 = lid("t2", 6);
      Bind b1 = localThunk(localBinder(t1, LIFTED),
          new ConE(box22,
              List.of(new VarArg(w1), new VarArg(w2), new VarArg(r1), new VarArg(t2)),
              List.of(List.of(Rep.INT), List.of(Rep.INT), List.of(Rep.LIFTED),
                  List.of(Rep.LIFTED))));
      Bind b2 = localThunk(localBinder(t2, LIFTED),
          new ConE(box12, List.of(new VarArg(w2), new VarArg(t1), new VarArg(r2)),
              List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.LIFTED))));
      List<Binder> formals = List.of(localBinder(w1, List.of(Rep.INT)),
          localBinder(w2, List.of(Rep.INT)), localBinder(r1, LIFTED), localBinder(r2, LIFTED),
          new Binder(s, List.of(), false));
      Bind entry = fun(gid("u", module, "entry"), formals, LIFTED,
          new LetE(false, true, List.of(b1, b2), new App(t1, List.of())));
      Doc doc = docOf(module, List.of(entry), true,
          Map.of(box22.key(), c22, box12.key(), c12));
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, module + " wide recursive");
      List<String> invokes = thunkInvokes(c.bytes());
      check("w33c: rec emits setEnvWord2Ref2", invokes.contains("setEnvWord2Ref2"),
          String.valueOf(invokes));
      check("w33c: rec emits setEnvWord1Ref2", invokes.contains("setEnvWord1Ref2"),
          String.valueOf(invokes));
      check("w33c: rec keeps no general setEnv",
          invokes.stream().noneMatch(n -> n.equals("setEnv")), String.valueOf(invokes));
      check("w33c: rec setEnvWord2Ref2 zero arrays",
          methodArrayNewsFor(c.bytes(), "setEnvWord2Ref2") == 0, "arrays present");
      check("w33c: rec setEnvWord1Ref2 zero arrays",
          methodArrayNewsFor(c.bytes(), "setEnvWord1Ref2") == 0, "arrays present");
      Info info = linkSingle(c, module, "entry", 5,
          List.of("int", "int", "lifted", "lifted"), List.of("lifted"));
      Object o1 = new Object();
      Object o2 = new Object();
      Object got = runEntry(info, new Object[] {o1, o2}, new long[] {11L, 22L});
      boolean evalOk = got instanceof Con cc && cc.wordCount() == 2 && cc.refCount() == 2
          && cc.word(0) == 11L && cc.word(1) == 22L && cc.ref(0) == o1
          && cc.ref(1) instanceof Thunk;
      check("w33c: rec evaluates with knot", evalOk, String.valueOf(got));
    } catch (Throwable t) {
      check("w33c: wide recursive codegen", false, String.valueOf(t));
    }
  }

  // ------------------------------------------ Pillar 2: oversat [VOID] direct

  private static Doc oversatSameModule() {
    String module = "W33CS";
    // w2 packs its two arguments (arity 3 with a trailing void formal).
    // f returns the undersaturated Pap w2[a, b]; the trailing VOID step
    // saturates it and runs w2$direct synchronously with zero Haskell-stack
    // traffic, so the whole oversaturated call completes inline.
    Ident pack = conIdent("u", module, "Pack");
    Ident w2 = gid("u", module, "w2");
    Ident wa = lid("wa", 10);
    Ident wb = lid("wb", 11);
    Ident ws = lid("ws", 12);
    Bind w2b = fun(w2,
        List.of(localBinder(wa, LIFTED), localBinder(wb, LIFTED),
            new Binder(ws, List.of(), false)),
        LIFTED,
        new ConE(pack, List.of(new VarArg(wa), new VarArg(wb)),
            List.of(LIFTED, LIFTED)));
    Ident f = gid("u", module, "f");
    Ident a = lid("a", 0);
    Ident b = lid("b", 1);
    Bind fb = fun(f, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
        new App(w2, List.of(new VarArg(a), new VarArg(b))));
    Ident p = lid("p", 2);
    Ident x = lid("x", 3);
    Ident s = lid("s", 4);
    List<Binder> goFormals = List.of(localBinder(p, LIFTED), localBinder(x, LIFTED),
        new Binder(s, List.of(), false));
    Bind goT = fun(gid("u", module, "goT"), goFormals, LIFTED,
        new App(f, List.of(new VarArg(p), new VarArg(x), new VarArg(s))));
    Ident u = lid("u", 5);
    Bind goC = fun(gid("u", module, "goC"), goFormals, LIFTED,
        new CaseE(new App(f, List.of(new VarArg(p), new VarArg(x), new VarArg(s))),
            localBinder(u, LIFTED), new AltType("poly", 0, null, null),
            List.of(new Alt("default", null, null, List.of(),
                new App(u, List.of())))));
    Constructor packCtor = new Constructor(pack, null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    return docOf(module, List.of(w2b, fb, goT, goC), false,
        Map.of(pack.key(), packCtor));
  }

  private static void checkOversatEmission(byte[] bytes, String what, boolean tail) {
    try {
      check("w33c: " + what + " emits tryEnterBoundedTail/tryEnterDirect",
          hasInvoke(bytes, "ghcjvm/rts/Fiber",
              tail ? "tryEnterBoundedTail" : "tryEnterDirect"),
          "missing grant");
    } catch (Throwable t) {
      check("w33c: " + what + " emission scan", false, String.valueOf(t));
    }
    try {
      check("w33c: " + what + " emits tryConsumeVoidReturn",
          hasInvoke(bytes, "ghcjvm/rts/Fiber", "tryConsumeVoidReturn"), "missing consume");
    } catch (Throwable t) {
      check("w33c: " + what + " emission scan", false, String.valueOf(t));
    }
    try {
      check("w33c: " + what + " emits indy applyVoid",
          indyApplyCalls(bytes).contains("applyVoid"), "no applyVoid");
    } catch (Throwable t) {
      check("w33c: " + what + " emission scan", false, String.valueOf(t));
    }
    if (!tail) {
      try {
        check("w33c: " + what + " emits unknown-return epilogue",
            hasInvoke(bytes, "ghcjvm/rts/Fiber", "tryDirectUnknownReturn"), "missing");
      } catch (Throwable t) {
        check("w33c: " + what + " emission scan", false, String.valueOf(t));
      }
    }
  }

  private static Object runOversatEntry(Info entry, Object pap, Object x) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = pap;
    f.r[1] = x;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static void wideCodegenKillSwitch() {
    try {
      Doc lib = wideEscapeLib();
      Doc caller = wideEscapeCaller();
      Map<String, Doc> extra = Map.of(lib.module(), lib);
      // Same eager-off rationale as above: reach the lazy allocation path so
      // the wide-flat gate alone selects factories vs general setEnv.
      try (PropGuard g = new PropGuard("ghcjvm.codegen.wideFlatThunk", "false");
          PropGuard eager = new PropGuard("ghcjvm.optimisticEval", "false")) {
        Compiled lc = compileDoc(lib, Map.of(caller.module(), caller));
        checkLoader(lc, "W33CNL escape lib legacy");
        Compiled c = compileDoc(caller, extra);
        checkLoader(c, "W33CNQ legacy");
        List<String> invokes = thunkInvokes(c.bytes());
        check("w33c: killed keeps setEnv", invokes.contains("setEnv"),
            String.valueOf(invokes));
        for (WideShape shape : WIDE_SHAPES) {
          check("w33c: killed emits no " + shape.factory(),
              !invokes.contains(shape.factory()), String.valueOf(invokes));
        }
        Map<String, byte[]> files = new LinkedHashMap<>(filesOf(lc));
        files.putAll(filesOf(c));
        Info[] pair = new Linker(files).linkUnion("W33CNQ", "entry", 6,
            List.of("int", "int", "lifted", "lifted", "lifted"), List.of("lifted"),
            "W33CNL", "use5", 6,
            List.of("lifted", "lifted", "lifted", "lifted", "lifted"),
            List.of("lifted"));
        Object o1 = new Object();
        Object o2 = new Object();
        Object o3 = new Object();
        Fiber f = freshFiber();
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = o1;
        f.r[1] = o2;
        f.r[2] = o3;
        f.w[0] = 41L;
        f.w[1] = 42L;
        f.next = pair[0];
        int status = pump(f);
        Object got = f.r[0];
        check("w33c: killed evaluates",
            status == Abi.DONE && f.faultMessage() == null
                && checkWideCon(got, new long[] {41L, 42L}, new Object[] {o1, o2}),
            "status=" + status + " got=" + got);
      }
      // Wide gate unset (legacy emission) with the same eager-off reach: the
      // lazy path must use general setEnv. True-default folding behavior is
      // Wave15's own suite; Wave6 pins the raw-pipeline default emission.
      Compiled d;
      try (PropGuard eager2 = new PropGuard("ghcjvm.optimisticEval", "false")) {
        d = compileDoc(caller, Map.of(lib.module(), lib));
      }
      List<String> dinvokes = thunkInvokes(d.bytes());
      check("w33c: wideoff keeps setEnv", dinvokes.contains("setEnv"),
          String.valueOf(dinvokes));
      check("w33c: wideoff emits no wide factory",
          WIDE_SHAPES.stream().noneMatch(ws -> dinvokes.contains(ws.factory())),
          String.valueOf(dinvokes));
    } catch (Throwable t) {
      check("w33c: wide codegen kill switch", false, String.valueOf(t));
    }
  }

  private static void oversatTailSameModule() {
    try {
      Doc doc = oversatSameModule();
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "oversat same-module tail");
      checkOversatEmission(c.bytes(), "same tail", true);
      Info goT = linkSingle(c, "W33CS", "goT", 3, List.of("lifted", "lifted"),
          List.of("lifted"));
      Object pap = new Object();
      Object x = new Object();
      // Checking-mode dispatcher parity: the legacy bounce path packs exact.
      Object boxed = runOversatEntry(goT, pap, x);
      check("w33c: tail checking result", checkPack(boxed, pap, x),
          "r0=" + boxed);
      // Fast path, zero dispatcher bounces: drive the entry block directly on
      // a scheduled fiber with the fast runtime armed. The whole transfer —
      // grant, direct call, void consume, inline apply — completes inline.
      Object pap2 = new Object();
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        // newFiber already carries Stop.frame(0, 0): no second Stop push.
        f.r[0] = pap2;
        f.r[1] = x;
        int st = goT.code.run(goT.label, f);
        check("w33c: tail direct completes inline",
            st == Abi.RETURN && checkPack(f.r[0], pap2, x), "st=" + st);
        check("w33c: tail direct leaves stacks clean",
            f.stackDepthRefs() == 1 && f.stackDepthWords() == 0,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      }
    } catch (Throwable t) {
      check("w33c: oversat tail same-module", false, String.valueOf(t));
    }
  }

  private static void oversatNonTailSameModule() {
    try {
      Doc doc = oversatSameModule();
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "oversat same-module non-tail");
      checkOversatEmission(c.bytes(), "same non-tail", false);
      Info goC = linkSingle(c, "W33CS", "goC", 3, List.of("lifted", "lifted"),
          List.of("lifted"));
      Object pap = new Object();
      Object x = new Object();
      Object boxed = runOversatEntry(goC, pap, x);
      check("w33c: non-tail checking result", checkPack(boxed, pap, x),
          "r0=" + boxed);
      // Zero-bounce inline path on an unscheduled fiber (tryEnterDirect needs
      // no scheduler): the return frame and void frame are consumed inline.
      Object pap2 = new Object();
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        f.pushInfo(Stop.frame(0, 1));
        f.r[0] = pap2;
        f.r[1] = x;
        int st = goC.code.run(goC.label, f);
        check("w33c: non-tail direct completes inline",
            st == Abi.RETURN && checkPack(f.r[0], pap2, x), "st=" + st);
        check("w33c: non-tail direct leaves stacks clean",
            f.stackDepthRefs() == 1 && f.stackDepthWords() == 0,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      }
    } catch (Throwable t) {
      check("w33c: oversat non-tail same-module", false, String.valueOf(t));
    }
  }

  private static void oversatCrossModule() {
    try {
      Doc lib = oversatLibModule();
      Doc caller = oversatCrossModule("W33CX", gid("u", "W33CL", "f"));
      Map<String, Doc> extra = Map.of(lib.module(), lib);
      Compiled lc = compileDoc(lib, Map.of(caller.module(), caller));
      checkLoader(lc, "oversat lib module");
      Compiled xc = compileDoc(caller, extra);
      checkLoader(xc, "oversat cross module");
      checkOversatEmission(xc.bytes(), "cross tail+case", true);
      Map<String, byte[]> files = new LinkedHashMap<>(filesOf(lc));
      files.putAll(filesOf(xc));
      Info[] pair = new Linker(files).linkUnion("W33CX", "goTX", 3,
          List.of("lifted", "lifted"), List.of("lifted"), "W33CL", "f", 2,
          List.of("lifted", "lifted"), List.of("lifted"));
      Info goTX = pair[0];
      Object pap = new Object();
      Object x = new Object();
      Object boxed = runOversatEntry(goTX, pap, x);
      check("w33c: cross tail checking result", checkPack(boxed, pap, x),
          "r0=" + boxed);
      // Cross-module inline path on a scheduled fiber.
      Object pap2 = new Object();
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        // newFiber already carries Stop.frame(0, 0): no second Stop push.
        f.r[0] = pap2;
        f.r[1] = x;
        int st = goTX.code.run(goTX.label, f);
        check("w33c: cross tail direct completes inline",
            st == Abi.RETURN && checkPack(f.r[0], pap2, x), "st=" + st);
      }
      // Cross-module non-tail: the return frame plus void frame are consumed
      // inline on an unscheduled fiber, mirroring the same-module case.
      Info[] pair2 = new Linker(files).linkUnion("W33CX", "goCX", 3,
          List.of("lifted", "lifted"), List.of("lifted"), "W33CL", "f", 2,
          List.of("lifted", "lifted"), List.of("lifted"));
      Info goCX = pair2[0];
      Object pap3 = new Object();
      Object boxed3 = runOversatEntry(goCX, pap3, x);
      check("w33c: cross case checking result", checkPack(boxed3, pap3, x),
          "r0=" + boxed3);
      Object pap4 = new Object();
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        g.pushInfo(Stop.frame(0, 1));
        g.r[0] = pap4;
        g.r[1] = x;
        int st2 = goCX.code.run(goCX.label, g);
        check("w33c: cross case direct completes inline",
            st2 == Abi.RETURN && checkPack(g.r[0], pap4, x), "st=" + st2);
        check("w33c: cross case direct leaves stacks clean",
            g.stackDepthRefs() == 1 && g.stackDepthWords() == 0,
            "refs=" + g.stackDepthRefs() + " words=" + g.stackDepthWords());
      }
    } catch (Throwable t) {
      check("w33c: oversat cross-module", false, String.valueOf(t));
    }
  }

  private static Doc oversatLibModule() {
    String module = "W33CL";
    Ident pack = conIdent("u", module, "Pack");
    Ident w2 = gid("u", module, "w2");
    Ident wa = lid("wa", 10);
    Ident wb = lid("wb", 11);
    Ident ws = lid("ws", 12);
    Bind w2b = fun(w2,
        List.of(localBinder(wa, LIFTED), localBinder(wb, LIFTED),
            new Binder(ws, List.of(), false)),
        LIFTED,
        new ConE(pack, List.of(new VarArg(wa), new VarArg(wb)),
            List.of(LIFTED, LIFTED)));
    Ident f = gid("u", module, "f");
    Ident a = lid("a", 0);
    Ident b = lid("b", 1);
    Bind fb = fun(f, List.of(localBinder(a, LIFTED), localBinder(b, LIFTED)), LIFTED,
        new App(w2, List.of(new VarArg(a), new VarArg(b))));
    Constructor packCtor = new Constructor(pack, null, 1, 2,
        List.of(Rep.LIFTED, Rep.LIFTED), null);
    return docOf(module, List.of(w2b, fb), false, Map.of(pack.key(), packCtor));
  }

  private static Doc oversatCrossModule(String module, Ident f) {
    Ident p = lid("p", 2);
    Ident x = lid("x", 3);
    Ident s = lid("s", 4);
    List<Binder> goFormals = List.of(localBinder(p, LIFTED), localBinder(x, LIFTED),
        new Binder(s, List.of(), false));
    Bind goTX = fun(gid("u", module, "goTX"), goFormals, LIFTED,
        new App(f, List.of(new VarArg(p), new VarArg(x), new VarArg(s))));
    Ident u = lid("u", 5);
    Bind goCX = fun(gid("u", module, "goCX"), goFormals, LIFTED,
        new CaseE(new App(f, List.of(new VarArg(p), new VarArg(x), new VarArg(s))),
            localBinder(u, LIFTED), new AltType("poly", 0, null, null),
            List.of(new Alt("default", null, null, List.of(),
                new App(u, List.of())))));
    return docOf(module, List.of(goTX, goCX), false, Map.of());
  }

  private static void oversatCatchRaise() {
    try {
      Doc doc = oversatCatchModule();
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "oversat catch module");
      checkOversatEmission(c.bytes(), "catch act", true);
      Info goCatch = linkSingle(c, "W33CH", "goCatch", 2, List.of("int"),
          List.of("lifted"));
      Object boxed = runCatchEntry(goCatch, 400L);
      check("w33c: catch handler maps raise to 480", boxed instanceof Con cc
          && cc.wordCount() == 1 && cc.word(0) == 480L, String.valueOf(boxed));
      // Synchronous inline raise: driving the action block directly returns
      // RAISE with the exception installed — no dispatcher involved.
      Info act = linkSingle(c, "W33CH", "act", 1, List.of(), List.of("lifted"));
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        f.pushInfo(Stop.frame(0, 1));
        int st = act.code.run(act.label, f);
        check("w33c: catch act raises inline", st == Abi.RAISE && f.raised != null
            && f.raised.tag().equals(HsException.USER),
            "st=" + st + " raised=" + f.raised);
      }
    } catch (Throwable t) {
      check("w33c: oversat catch raise", false, String.valueOf(t));
    }
  }

  private static Doc oversatCatchModule() {
    String module = "W33CH";
    // thrower e = raise# e (arity 1; called with one trailing VOID actual).
    Ident thrower = gid("u", module, "thrower");
    Ident e = lid("e", 0);
    Bind throwerB = fun(thrower, List.of(localBinder(e, LIFTED)), LIFTED,
        new OpE(primop("raise#"), List.of(new VarArg(e)), LIFTED, null));
    // excCaf: the exception payload (top-level thunk).
    Ident excCaf = gid("u", module, "excCaf");
    Ident box = conIdent("u", module, "BoxE");
    Constructor boxCtor =
        new Constructor(box, null, 1, 1, List.of(Rep.INT), null);
    Bind excB = new Bind(topBinder(excCaf, LIFTED),
        new Closure("updatable", "none", List.of(), List.of(),
            new ConE(box, List.<Arg>of(new LitArg(intLit("80"))),
                List.of(List.of(Rep.INT))),
            LIFTED, false));
    // act s = thrower excCaf s (tail oversaturated [VOID]).
    Ident s = lid("s", 1);
    List<Binder> actFormals = List.of(new Binder(s, List.of(), false));
    Bind actB = fun(gid("u", module, "act"), actFormals, LIFTED,
        new App(thrower, List.of(new VarArg(excCaf), new VarArg(s))));
    // handler h ex s = case ex of Box hv -> Box hv (identity unpack).
    Ident he = lid("he", 2);
    Ident hs = lid("hs", 3);
    Ident hv = lid("hv", 4);
    Ident scrH = lid("scrH", 5);
    List<Arg> hconArgs = List.of(new VarArg(hv));
    Expr hcon = new ConE(box, hconArgs, List.of(List.of(Rep.INT)));
    Alt halt =
        new Alt("data", box, null, List.of(localBinder(hv, List.of(Rep.INT))), hcon);
    Expr hbody = new CaseE(new App(he, List.of()), localBinder(scrH, LIFTED),
        new AltType("alg", 0, box, null), List.of(halt));
    Bind hB = fun(gid("u", module, "hdl"),
        List.of(localBinder(he, LIFTED), new Binder(hs, List.of(), false)), LIFTED,
        hbody);
    // goCatch base s = case catch# act hdl s of Box v -> Box (base + v).
    Ident base = lid("base", 6);
    Ident gs = lid("gs", 7);
    Ident scrC = lid("scrC", 8);
    Ident cv = lid("cv", 9);
    Ident sumB = lid("sum", 10);
    Expr boxed =
        new ConE(box, List.of(new VarArg(sumB)), List.of(List.of(Rep.INT)));
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(cv), new VarArg(base)),
            List.of(Rep.INT), null),
        localBinder(sumB, List.of(Rep.INT)), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), boxed)));
    Bind goB = fun(gid("u", module, "goCatch"),
        List.of(localBinder(base, List.of(Rep.INT)), new Binder(gs, List.of(), false)),
        LIFTED,
        new CaseE(
            new OpE(primop("catch#"),
                List.of(new VarArg(gid("u", module, "act")),
                    new VarArg(gid("u", module, "hdl")), new VarArg(gs)),
                LIFTED, null),
            localBinder(scrC, LIFTED), new AltType("alg", 0, box, null),
            List.of(new Alt("data", box, null, List.of(localBinder(cv, List.of(Rep.INT))),
                add))));
    return docOf(module, List.of(throwerB, excB, actB, hB, goB), false,
        Map.of(box.key(), boxCtor));
  }

  private static Object runCatchEntry(Info entry, long base) {
    Fiber f = new Fiber(1000, 1 << 20, true);
    f.pushInfo(Stop.frame(0, 1));
    f.w[0] = base;
    f.next = entry;
    int status = pump(f);
    if (status != Abi.DONE || f.faultMessage() != null) {
      throw new IllegalStateException(
          "entry failed status=" + status + " fault=" + f.faultMessage());
    }
    return f.r[0];
  }

  private static void oversatKillSwitch() {
    try {
      Doc doc = oversatSameModule();
      try (PropGuard g = new PropGuard("ghcjvm.codegen.directOversatVoid", "false")) {
        Compiled c = compileDoc(doc, Map.of());
        checkLoader(c, "oversat kill-switch module");
        check("w33c: killed emits no tryConsumeVoidReturn",
            !hasInvoke(c.bytes(), "ghcjvm/rts/Fiber", "tryConsumeVoidReturn"),
            "fast path leaks");
        // tryEnterBoundedTail is shared pre-existing infrastructure (bounded
        // tail calls, enterThenCase): its presence does not indicate a
        // direct-oversat-void fast path. tryConsumeVoidReturn above is the
        // Pillar-2-specific marker.
        Info goT = linkSingle(c, "W33CS", "goT", 3, List.of("lifted", "lifted"),
            List.of("lifted"));
        Object pap = new Object();
        Object x = new Object();
        Object boxed = runOversatEntry(goT, pap, x);
        check("w33c: killed legacy result exact", checkPack(boxed, pap, x),
            "r0=" + boxed);
      }
    } catch (Throwable t) {
      check("w33c: oversat kill switch", false, String.valueOf(t));
    }
  }

  /**
   * Poll-armed decline parity: with {@code pollFlags} set, the grant still
   * succeeds and the direct callee packs synchronously, but
   * {@code tryConsumeVoidReturn} declines (zeroing fuel per its contract).
   * The status bounces with the return frame (non-tail) and void frame
   * intact for the dispatcher — the same resume image the legacy bounce
   * path produces — and the already-computed result sits in {@code r[0]}.
   */
  private static void oversatDeclineParity() {
    try {
      Doc doc = oversatSameModule();
      Compiled c = compileDoc(doc, Map.of());
      checkLoader(c, "oversat decline module");
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        Info goT = linkSingle(c, "W33CS", "goT", 3, List.of("lifted", "lifted"),
            List.of("lifted"));
        Object pap = new Object();
        Object x = new Object();
        Scheduler sched = new Scheduler(1);
        Fiber f = sched.newFiber(0);
        // newFiber already carries Stop.frame(0, 0): no second Stop push.
        f.r[0] = pap;
        f.r[1] = x;
        f.pollFlags = 1;
        int st = goT.code.run(goT.label, f);
        check("w33c: tail decline bounces status", st == Abi.RETURN, "st=" + st);
        check("w33c: tail decline keeps void frame", f.stackDepthRefs() == 2,
            "refs=" + f.stackDepthRefs());
        check("w33c: tail decline zeroes fuel", f.fuel == 0L, "fuel=" + f.fuel);
        check("w33c: tail decline skips apply",
            f.r[0] instanceof Pap unentered && unentered.arityLeft == 1,
            "r0=" + f.r[0]);
        Info goC = linkSingle(c, "W33CS", "goC", 3, List.of("lifted", "lifted"),
            List.of("lifted"));
        Object pap2 = new Object();
        Fiber g = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
        g.pushInfo(Stop.frame(0, 1));
        g.r[0] = pap2;
        g.r[1] = x;
        g.pollFlags = 1;
        int st2 = goC.code.run(goC.label, g);
        check("w33c: non-tail decline bounces status", st2 == Abi.RETURN,
            "st=" + st2);
        check("w33c: non-tail decline keeps frames", g.stackDepthRefs() == 3,
            "refs=" + g.stackDepthRefs());
        check("w33c: non-tail decline zeroes fuel", g.fuel == 0L, "fuel=" + g.fuel);
        check("w33c: non-tail decline skips apply",
            g.r[0] instanceof Pap unentered2 && unentered2.arityLeft == 1,
            "r0=" + g.r[0]);
      }
    } catch (Throwable t) {
      check("w33c: oversat decline parity", false, String.valueOf(t));
    }
  }

  private static void oversatTryConsumeUnit() {
    try {
      try (PropGuard fast = new PropGuard("ghcjvm.fastRuntime", "true")) {
        // Grant: void frame exactly at the expected depth on a fresh fiber.
        Fiber f = new Fiber(1000, 1 << 20, false);
        int base = f.stackDepthRefs();
        f.pushInfo(ApplyFrame.voidFrame());
        int depth = f.stackDepthRefs();
        check("w33c: consume grants on clean stack",
            f.tryConsumeVoidReturn(depth) && f.stackDepthRefs() == base,
            "depth=" + f.stackDepthRefs());
        // Decline: an inner frame above the void marker leaves it alone.
        Fiber g = new Fiber(1000, 1 << 20, false);
        g.pushInfo(ApplyFrame.voidFrame());
        int vdepth = g.stackDepthRefs();
        g.pushR(new Object());
        int disturbed = g.stackDepthRefs();
        check("w33c: consume declines on inner frame",
            !g.tryConsumeVoidReturn(vdepth) && g.stackDepthRefs() == disturbed,
            "stack disturbed");
        // Decline: wrong expected depth.
        Fiber h = new Fiber(1000, 1 << 20, false);
        h.pushInfo(ApplyFrame.voidFrame());
        int hdepth = h.stackDepthRefs();
        check("w33c: consume declines on wrong depth",
            !h.tryConsumeVoidReturn(hdepth + 1) && h.stackDepthRefs() == hdepth,
            "stack disturbed");
        // Decline: poll flags armed zeroes fuel and keeps the frame.
        Fiber p = new Fiber(1000, 1 << 20, false);
        p.pushInfo(ApplyFrame.voidFrame());
        int pdepth = p.stackDepthRefs();
        long fuelBefore = p.fuel;
        p.pollFlags = 1;
        check("w33c: consume declines on poll",
            !p.tryConsumeVoidReturn(pdepth) && p.fuel == 0L
                && p.stackDepthRefs() == pdepth,
            "fuel=" + p.fuel);
        check("w33c: poll armed from live fuel", fuelBefore > 0, "no fuel");
        // Decline: checking fiber keeps the frame for the dispatcher.
        Fiber ck = new Fiber(1000, 1 << 20, true);
        ck.pushInfo(ApplyFrame.voidFrame());
        int ckdepth = ck.stackDepthRefs();
        check("w33c: consume declines when checking",
            !ck.tryConsumeVoidReturn(ckdepth) && ck.stackDepthRefs() == ckdepth,
            "frame consumed");
        // Decline: exhausted fuel keeps the frame.
        Fiber low = new Fiber(1, 1 << 20, false);
        low.pushInfo(ApplyFrame.voidFrame());
        int ldepth = low.stackDepthRefs();
        check("w33c: consume declines on low fuel",
            !low.tryConsumeVoidReturn(ldepth) && low.stackDepthRefs() == ldepth,
            "frame consumed");
      }
      // Fast gate off: even a clean stack declines.
      try (PropGuard slow = new PropGuard("ghcjvm.fastRuntime", "false")) {
        Fiber s = new Fiber(1000, 1 << 20, false);
        s.pushInfo(ApplyFrame.voidFrame());
        int sdepth = s.stackDepthRefs();
        check("w33c: consume declines without fast runtime",
            !s.tryConsumeVoidReturn(sdepth) && s.stackDepthRefs() == sdepth,
            "frame consumed");
      }
    } catch (Throwable t) {
      check("w33c: tryConsume unit", false, String.valueOf(t));
    }
  }
}
