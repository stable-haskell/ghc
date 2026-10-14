// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.FiberState;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.constant.ClassDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused {@code yield#} slice check (Goal 0024 concurrency T0).
 *
 * <p>Modes: {@code family} (default) drives the production {@link
 * ConcurrencyFamily} {@code yield#} handler through test-local registration
 * (frozen shapes, not live wiring): shape/lane guards plus tail/non-tail
 * emit (class verification + the RC-2 next-before-yield bytecode order)
 * and exec (YIELD through the dispatcher, re-dispatch resumes to DONE;
 * non-tail proves resume into the return frame with live vars intact).
 * {@code registered} proves live {@code Primops.spec} shape, control-effect
 * flag, direct admission (good shape admits, malformed shapes refuse), and
 * Codegen handler wiring (post-coordinator; fails on the parent with {@code
 * unsupported primop}, which is the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <classes> ghcjvm.compiler.ConcurrencyCheck [family|registered]}.
 */
public final class ConcurrencyCheck {
  private static final Ident STATE = localIdent("state", 1);
  private static final Ident OUTER = localIdent("outer", 2);
  private static final ConcurrencyFamily FAMILY = new ConcurrencyFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("yield#");
  /** Non-tail marker stamped by the resumed continuation; tail sentinel below. */
  private static final long MARK = 987654321L;
  private static final long SENTINEL = 12345L;
  private static int checks;

  private ConcurrencyCheck() {}

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void check(String name, boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail.isEmpty() ? name : name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation(List<Arg> args) {
    return new OpE(new Op("primop", "yield#", null, null, null, null, null),
        args, List.of(), null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(STATE)));
  }

  private static Doc document(String module, List<Jstg.Item> bindings) {
    return new Doc("yield-test", module, List.of(), bindings,
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static Codegen codegen(String module) throws Admission.Inconsistent {
    Doc doc = document(module, List.of());
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(OUTER.key(), new Codegen.Local(9, true));
    m.zeroWidth.add(STATE.key());
    m.next = 10;
    return m;
  }

  private static void refused(String name, OpE op, String diagnostic) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null), context(cg));
      throw new AssertionError(name + ": handler accepted invalid shape");
    } catch (Codegen.Failure expected) {
      check(name, diagnostic.equals(expected.getMessage()));
    }
  }

  private static void admitted(String name, OpE op) throws Exception {
    Codegen cg = codegen("Guard");
    // The skeletal method has no CodeBuilder, so emission past the guards
    // cannot complete (NPE/IAE proves the guards admitted); only a
    // Codegen.Failure means the guard refused. Full emission is covered
    // by the tail/non-tail exec tests below.
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null), context(cg));
    } catch (Codegen.Failure failure) {
      throw new AssertionError(name + ": handler refused admittable shape: "
          + failure.getMessage());
    } catch (NullPointerException | IllegalArgumentException pastGuards) {
      // Expected: reached emission with the skeletal method.
    }
    check(name, true);
  }

  private static void guards() throws Exception {
    Primops.Spec localSpec = new Primops.Spec(1, 1,
        List.of(Rep.VOID), List.of(Rep.VOID),
        FAMILY.emitters().get("yield#"));
    check("local-spec-shape", localSpec.arity() == 1 && localSpec.results() == 1
        && localSpec.argSlots() == 0 && localSpec.resultSlots() == 0
        && !localSpec.argIsRef(0) && !localSpec.resultIsRef(0));
    check("local-handler-registration", FAMILY.id().equals("concurrency")
        && FAMILY.handlers().keySet().equals(Set.of("yield#"))
        && FAMILY.codegenOwned().equals(FAMILY.handlers().keySet())
        && FAMILY.controlEffects().equals(Set.of()));
    try {
      localSpec.emitter().emit(null, new int[0], new int[0]);
      throw new AssertionError("ordinary emitter must refuse");
    } catch (IllegalStateException expected) {
      check("ordinary-emitter-refusal",
          "blocking yield primop must be emitted by Codegen".equals(expected.getMessage()));
    }
    String shape = "yield# expects a State# argument";
    refused("arity-zero", operation(List.of()), shape);
    refused("arity-two", operation(List.of(new VarArg(STATE), new VarArg(STATE))), shape);
    refused("state-int-lane", operation(List.of(new VarArg(OUTER))), shape);
    refused("state-lit", operation(List.of(
        new LitArg(new Lit("number", "int", "7", null, null, null, null, null)))), shape);
    admitted("state-var", operation());
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void loadOuter(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
    cb.ldc(0);
    cb.aaload();
    cb.astore(9);
  }

  /** Non-tail continuation: stamp the marker, proving resume ran the frame. */
  private static void outerBody(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(0);
    cb.ldc(MARK);
    cb.lastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private record Emitted(byte[] bytes, Code code) {}

  private static Emitted emit(boolean tail) throws Exception {
    String module = tail ? "Tail" : "NonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local yield " + module);
    // Live-extent lanes: the body reads r[0] (outer); the State# token is void.
    entry.wordArgs = 0;
    entry.refArgs = 1;
    entry.formalArity = 1;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "outer continuation");
      outer.refArgs = 1;
      outer.body = ConcurrencyCheck::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER), List.of());
    }
    entry.body = cb -> {
      loadOuter(cb);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("yield-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failure) {
            throw new IllegalStateException(failure);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("yield handler failed class verification: " + errors);
    }
    Code code = (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    return new Emitted(bytes, code);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(ConcurrencyCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /**
   * RC-2 static proof: the f.next store precedes the YIELD ireturn, and the
   * yielded status constant is Abi.YIELD. Scoped per method: non-tail
   * emission has several methods (entry + continuation), so the ordering
   * must hold within the entry method holding the next-store.
   */
  private static void order(String tag, byte[] bytes) {
    int put = -1;
    int yieldConst = -1;
    boolean ordered = false;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      Optional<CodeModel> code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int idx = 0;
      int mPut = -1;
      int mYield = -1;
      int mRet = -1;
      for (CodeElement el : code.get()) {
        if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.PUTFIELD
            && fi.field().name().stringValue().equals("next")) {
          if (mPut < 0) {
            mPut = idx;
          }
        }
        if (el instanceof ConstantInstruction ci
            && ci.constantValue() instanceof Integer i && i == Abi.YIELD) {
          if (mYield < 0) {
            mYield = idx;
          }
        }
        if (el instanceof CodeElement ce && opcodeOf(ce) == Opcode.IRETURN) {
          if (mRet < 0) {
            mRet = idx;
          }
        }
        idx++;
      }
      if (mPut >= 0) {
        put = mPut;
      }
      if (mYield >= 0) {
        yieldConst = mYield;
      }
      if (mPut >= 0 && mRet >= 0 && mPut < mRet) {
        ordered = true;
      }
    }
    check(tag + ": f.next stored", put >= 0);
    check(tag + ": YIELD constant loaded", yieldConst >= 0);
    check(tag + ": next-before-yield (RC-2)", ordered);
  }

  private static Opcode opcodeOf(CodeElement el) {
    if (el instanceof java.lang.classfile.Instruction ins) {
      return ins.opcode();
    }
    return null;
  }

  private static Fiber fiberWith(Scheduler s, long sentinel, Object outer) {
    Fiber fiber = new Fiber(1000, 1000, true);
    fiber.capId = 0;
    fiber.yieldToScheduler = true;
    fiber.asyncHarness = s.caps.get(0).async;
    fiber.scheduler = s;
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    fiber.pushInfo(Stop.frame(0, 1));
    fiber.w[0] = sentinel;
    fiber.r[0] = outer;
    return fiber;
  }

  private static void runEmit(boolean tail) throws Exception {
    String tag = tail ? "tail" : "non-tail";
    Emitted emitted = emit(tail);
    check(tag + ": emits and verifies", true);
    order(tag, emitted.bytes());
    Scheduler s = new Scheduler(1);
    Object outer = new Object();
    Fiber fiber = fiberWith(s, SENTINEL, outer);
    fiber.next = emitted.code().info(0);
    int status = Dispatcher.run(fiber);
    check(tag + ": YIELDs (no RC-2 fault)", status == Abi.YIELD,
        status + " fault=" + fiber.faultMessage());
    check(tag + ": counted one yield", fiber.yields == 1, "yields=" + fiber.yields);
    check(tag + ": still runnable", fiber.state == FiberState.RUNNING,
        String.valueOf(fiber.state));
    // Registers do not survive the yield: only the pushed return frame carries
    // the non-tail continuation's OUTER. Clearing r[0] mid-yield proves the
    // resume below restores it from the frame rather than the register.
    fiber.r[0] = null;
    int resume = Dispatcher.run(fiber);
    // DONE status proves the resume ran to the Stop frame; the
    // RUNNING->DONE state transition is the existing scheduler runOne
    // DONE arm's job (untouched here), not the dispatcher's.
    check(tag + ": resumes to DONE", resume == Abi.DONE,
        "status=" + resume + " state=" + fiber.state);
    check(tag + ": stack empty",
        fiber.stackDepthRefs() == 0 && fiber.stackDepthWords() == 0,
        "refs=" + fiber.stackDepthRefs() + " words=" + fiber.stackDepthWords());
    if (tail) {
      check("tail: word register untouched", fiber.w[0] == SENTINEL, "w[0]=" + fiber.w[0]);
    } else {
      check("non-tail: resumed into the return frame", fiber.w[0] == MARK,
          "w[0]=" + fiber.w[0]);
      check("non-tail: frame carried OUTER", fiber.r[0] == outer,
          "r[0]=" + fiber.r[0]);
    }
    s.shutdown();
  }

  private static void familyMode() throws Exception {
    guards();
    runEmit(true);
    runEmit(false);
    System.out.println("concurrency-checks " + checks);
  }

  // Registered (live) helpers: direct Admission, no JSTG docs needed.

  private static Ident top(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", "M");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", "M", "v", name, null, -1);
  }

  private static Ident local(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, -1);
  }

  private static Bind opBody(Expr body, List<Binder> args) {
    Ident f = top("f");
    Binder fb = new Binder(f, List.of(Rep.INT), true);
    List<Binder> params = args.isEmpty()
        ? List.of(new Binder(local("dummy"), List.of(Rep.INT), false))
        : args;
    Closure cl = new Closure("reentrant", "none", List.of(), params, body, List.of(Rep.INT), false);
    return new Bind(fb, cl);
  }

  private static Verdict admit(Bind bind) {
    Doc doc = new Doc("u", "M", List.of(),
        List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static void registeredMode() throws Exception {
    // Pre-wiring this throws IllegalArgumentException("unsupported primop …")
    // on the first spec, which is the failing-first red.
    Primops.Spec spec = Primops.spec("yield#");
    check("registered-supported", Primops.supported("yield#"));
    check("registered-shape", spec.arity() == 1 && spec.results() == 1
        && spec.argReps().equals(List.of(Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID)));
    check("registered-control", !Primops.isControlEffect("yield#"));
    check("registered-poly", !Primops.argRepPoly("yield#", 0)
        && !Primops.resultRepPoly("yield#", 0));
    // Good shape admits (state void, no non-void results).
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE good = new OpE(primop("yield#"),
        List.of(new VarArg(local("s"))), List.of(), null);
    Verdict goodVerdict = admit(opBody(good, List.of(sB)));
    check("registered-admits", goodVerdict.refusal() == null);
    // Explicit VOID lane also matches the void Spec position.
    Binder vB = new Binder(local("s"), List.of(Rep.VOID), false);
    OpE voidLane = new OpE(primop("yield#"),
        List.of(new VarArg(local("s"))), List.of(), null);
    check("registered-admits-void-rep", admit(opBody(voidLane, List.of(vB))).refusal() == null);
    // Wrong arity / result count / lanes refuse.
    refuseArity(List.of(), "with 0 arguments, arity 1", "arity-0");
    refuseArity(List.of(new VarArg(local("s")), new VarArg(local("s"))),
        "with 2 arguments, arity 1", "arity-2");
    refuseResult(List.of(Rep.INT), "with 1 results, expected 0 non-void", "result-count-1");
    refuseStateLane(List.of(Rep.INT), "argument 0 expects void (State#)", "state-int");
    refuseStateLane(List.of(Rep.LIFTED), "argument 0 expects void (State#)", "state-lifted");
    // Codegen handler wiring present.
    Field handlersField = Codegen.class.getDeclaredField("HANDLERS");
    handlersField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Handler> handlers = (Map<String, Handler>) handlersField.get(null);
    check("registered-handler-wired", handlers.containsKey("yield#"));
    System.out.println("concurrency-registered " + checks);
  }

  private static void refuseArity(List<Arg> args, String needle, String label) {
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("yield#"), args, List.of(), null);
    Verdict v = admit(opBody(op, List.of(sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseResult(List<Rep> results, String needle, String label) {
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("yield#"),
        List.of(new VarArg(local("s"))), results, null);
    Verdict v = admit(opBody(op, List.of(sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseStateLane(List<Rep> reps, String needle, String label) {
    Binder sB = new Binder(local("s"), reps, false);
    OpE op = new OpE(primop("yield#"),
        List.of(new VarArg(local("s"))), List.of(), null);
    Verdict v = admit(opBody(op, List.of(sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  /** Run frontend/compiler output per native corpus line (reg_suite haskell-diff). */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("YieldEntry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("cannot reserve STOP frame");
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      // Yield-aware resume: the handler returns Abi.YIELD with f.next set
      // to the continuation; re-run until DONE. The cap is a hang guard
      // (corpus arms yield at most 7 times each).
      int status = Dispatcher.run(fiber);
      int resumes = 0;
      while (status == Abi.YIELD) {
        if (++resumes > 10000) {
          throw new AssertionError("yield resume loop exceeded cap: " + line);
        }
        status = Dispatcher.run(fiber);
      }
      if (status != Abi.DONE) {
        throw new AssertionError("Haskell execution failed: " + line + " status " + status);
      }
      if (fiber.w[0] != expected) {
        throw new AssertionError("native/JVM mismatch: " + line + " got " + fiber.w[0]);
      }
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    if (count != 4) {
      throw new AssertionError("incomplete native corpus: " + count);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args[0];
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}
