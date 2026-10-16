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
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.TimerService;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;

/**
 * Focused {@code delay#} slice check (Goal 0024 D1).
 *
 * <p>Modes: {@code family} (default) drives the production {@link
 * DelayFamily} {@code delay#} handler through test-local registration
 * (frozen shapes, not live wiring): shape/lane guards plus tail/non-tail
 * emit (class verification + the RC-2 next-before-call bytecode order)
 * and exec (BLOCK through the dispatcher, VIRTUAL never-early legs,
 * fire through the owned step loop, resume to DONE; non-tail proves
 * resume into the return frame). {@code registered} proves live {@code
 * Primops.spec} shape, control-effect flag, direct admission (good shape
 * admits, malformed shapes refuse), and Codegen handler wiring
 * (post-coordinator; fails on the parent with {@code unsupported
 * primop}, which is the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.DelayEmitCheck [family|registered]}.
 */
public final class DelayEmitCheck {
  private static final Ident US = localIdent("us", 0);
  private static final Ident STATE = localIdent("state", 1);
  private static final Ident OUTER = localIdent("outer", 2);
  private static final DelayFamily FAMILY = new DelayFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("delay#");
  /** Microseconds for exec (2500us -> 3ms); non-tail marker below. */
  private static final long MICROS = 2500L;
  private static final long MARK = 987654321L;
  private static int checks;

  private DelayEmitCheck() {}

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
    return new OpE(new Op("primop", "delay#", null, null, null, null, null),
        args, List.of(), null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(US), new VarArg(STATE)));
  }

  private static Doc document(String module, List<Jstg.Item> bindings) {
    return new Doc("delay-test", module, List.of(), bindings,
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

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean usRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(US.key(), new Codegen.Local(4, usRef));
    m.locals.put(OUTER.key(), new Codegen.Local(9, true));
    m.zeroWidth.add(STATE.key());
    m.next = 10;
    return m;
  }

  private static void refused(String name, OpE op, boolean usRef, String diagnostic) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null, usRef), context(cg));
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
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null, false), context(cg));
    } catch (Codegen.Failure failure) {
      throw new AssertionError(name + ": handler refused admittable shape: "
          + failure.getMessage());
    } catch (NullPointerException | IllegalArgumentException pastGuards) {
      // Expected: reached emission with the skeletal method.
    }
    check(name, true);
  }

  private static void guards() throws Exception {
    Primops.Spec localSpec = new Primops.Spec(2, 1,
        List.of(Rep.INT, Rep.VOID), List.of(Rep.VOID),
        FAMILY.emitters().get("delay#"));
    check("local-spec-shape", localSpec.arity() == 2 && localSpec.results() == 1
        && localSpec.argSlots() == 1 && localSpec.resultSlots() == 0
        && !localSpec.argIsRef(0) && !localSpec.resultIsRef(0));
    check("local-handler-registration", FAMILY.id().equals("delay")
        && FAMILY.handlers().keySet().equals(Set.of("delay#"))
        && FAMILY.codegenOwned().equals(FAMILY.handlers().keySet())
        && FAMILY.controlEffects().equals(Set.of()));
    try {
      localSpec.emitter().emit(null, new int[] {4}, new int[0]);
      throw new AssertionError("ordinary emitter must refuse");
    } catch (IllegalStateException expected) {
      check("ordinary-emitter-refusal",
          "blocking delay primop must be emitted by Codegen".equals(expected.getMessage()));
    }
    String shape = "delay# expects Int# and State# arguments";
    List<Arg> args = operation().args();
    refused("arity-one", operation(args.subList(0, 1)), false, shape);
    refused("arity-three", operation(List.of(args.get(0), args.get(1), args.get(0))),
        false, shape);
    refused("us-ref-lane", operation(), true, "delay# expects an Int# word local");
    admitted("us-var", operation());
    admitted("us-const", operation(List.of(
        new LitArg(new Lit("number", "int", "1500", null, null, null, null, null)),
        new VarArg(STATE))));
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void loadMicros(CodeBuilder cb) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "w", ClassDesc.ofDescriptor("[J"));
    cb.ldc(0);
    cb.laload();
    cb.lstore(4);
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
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local delay " + module);
    // Live-extent lanes: the body reads w[0] (micros) and r[0] (outer).
    entry.wordArgs = 1;
    entry.refArgs = 1;
    entry.formalArity = 2;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "outer continuation");
      outer.refArgs = 1;
      outer.body = DelayEmitCheck::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER), List.of());
    }
    entry.body = cb -> {
      loadMicros(cb);
      loadOuter(cb);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, false), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("delay-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failure) {
            throw new IllegalStateException(failure);
          }
        });
    String internalName = Codegen.classNameOf("delay-test", module);
    try {
      ghcjvm.rts.Loader.check(internalName, internalName, bytes);
    } catch (ghcjvm.rts.Loader.Rejected e) {
      throw new AssertionError("delay handler failed production loader confinement: " + e.getMessage());
    }
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("delay handler failed class verification: " + errors);
    }
    Code code = (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
    return new Emitted(bytes, code);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(DelayEmitCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /** RC-2 static proof: the f.next store precedes the Delay.delayUs call. */
  private static void order(String tag, byte[] bytes) {
    int idx = 0;
    int put = -1;
    int call = -1;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      Optional<CodeModel> code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      for (CodeElement el : code.get()) {
        if (el instanceof FieldInstruction fi && fi.opcode() == Opcode.PUTFIELD
            && fi.field().name().stringValue().equals("next")) {
          if (put < 0) {
            put = idx;
          }
        }
        if (el instanceof InvokeInstruction ii && ii.opcode() == Opcode.INVOKESTATIC
            && ii.method().name().stringValue().equals("delayUs")) {
          if (call < 0) {
            call = idx;
          }
        }
        idx++;
      }
    }
    check(tag + ": f.next stored", put >= 0);
    check(tag + ": delayUs called", call >= 0);
    check(tag + ": next-before-call (RC-2)", put >= 0 && call >= 0 && put < call);
  }

  private static Fiber fiberWith(Scheduler s, long micros, Object outer) {
    Fiber fiber = new Fiber(1000, 1000, true);
    fiber.capId = 0;
    fiber.yieldToScheduler = true;
    fiber.asyncHarness = s.caps.get(0).async;
    fiber.scheduler = s;
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    fiber.pushInfo(Stop.frame(0, 1));
    fiber.w[0] = micros;
    fiber.r[0] = outer;
    return fiber;
  }

  private static void runEmit(boolean tail) throws Exception {
    String tag = tail ? "tail" : "non-tail";
    Emitted emitted = emit(tail);
    check(tag + ": emits and verifies", true);
    order(tag, emitted.bytes());
    Scheduler s = new Scheduler(1);
    TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
    s.attachTimers(ts);
    Object outer = new Object();
    Fiber fiber = fiberWith(s, MICROS, outer);
    fiber.next = emitted.code().info(0);
    // Each exec uses a fresh scheduler: stepCapability leaves the carrier
    // bound (unbind is RTS-package-only), and bindings are per-capability.
    int status = Dispatcher.run(fiber);
    check(tag + ": BLOCKs (no RC-2 fault)", status == Abi.BLOCK,
        status + " fault=" + fiber.faultMessage());
    check(tag + ": parked", fiber.state == FiberState.BLOCKED,
        String.valueOf(fiber.state));
    // Registers do not survive the park: only the pushed return frame carries
    // the non-tail continuation's OUTER. Clearing r[0] mid-park proves the
    // resume below restores it from the frame rather than the register.
    fiber.r[0] = null;
    ts.advanceVirtual(2L);
    check(tag + ": no fire before 3ms",
        !s.trace.contains("timer-fire"), s.trace.toString());
    ts.advanceVirtual(1L);
    check(tag + ": fires at 3ms", s.trace.contains("timer-fire"), s.trace.toString());
    int guard = 10;
    while (fiber.state != FiberState.DONE && guard-- > 0) {
      s.stepCapability(0);
    }
    check(tag + ": resumes to DONE", fiber.state == FiberState.DONE,
        String.valueOf(fiber.state));
    check(tag + ": stack empty",
        fiber.stackDepthRefs() == 0 && fiber.stackDepthWords() == 0,
        "refs=" + fiber.stackDepthRefs() + " words=" + fiber.stackDepthWords());
    if (tail) {
      check("tail: word register untouched", fiber.w[0] == MICROS, "w[0]=" + fiber.w[0]);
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
    System.out.println("delayemit-checks " + checks);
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
    Primops.Spec spec = Primops.spec("delay#");
    check("registered-supported", Primops.supported("delay#"));
    check("registered-shape", spec.arity() == 2 && spec.results() == 1
        && spec.argReps().equals(List.of(Rep.INT, Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID)));
    check("registered-control", !Primops.isControlEffect("delay#"));
    check("registered-poly", !Primops.argRepPoly("delay#", 0)
        && !Primops.argRepPoly("delay#", 1)
        && !Primops.resultRepPoly("delay#", 0));
    // Good shape admits (us INT, state void, no non-void results).
    Binder usB = new Binder(local("us"), List.of(Rep.INT), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE good = new OpE(primop("delay#"),
        List.of(new VarArg(local("us")), new VarArg(local("s"))),
        List.of(), null);
    Verdict goodVerdict = admit(opBody(good, List.of(usB, sB)));
    check("registered-admits", goodVerdict.refusal() == null);
    // Wrong arity / result count / lanes refuse.
    refuseArity(List.of(new VarArg(local("us"))), "with 1 arguments, arity 2", "arity-1");
    refuseArity(List.of(new VarArg(local("us")), new VarArg(local("s")), new VarArg(local("us"))),
        "with 3 arguments, arity 2", "arity-3");
    refuseResult(List.of(Rep.INT), "with 1 results, expected 0 non-void", "result-count-1");
    refuseUsLane(List.of(Rep.LIFTED), "argument 0 expects INT, got [LIFTED]", "us-lifted");
    refuseUsLane(List.of(), "argument 0 is zero-width", "us-void");
    refuseStateLane();
    // Codegen handler wiring present.
    Field handlersField = Codegen.class.getDeclaredField("HANDLERS");
    handlersField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Handler> handlers = (Map<String, Handler>) handlersField.get(null);
    check("registered-handler-wired", handlers.containsKey("delay#"));
    System.out.println("delayemit-registered " + checks);
  }

  private static void refuseArity(List<Arg> args, String needle, String label) {
    Binder usB = new Binder(local("us"), List.of(Rep.INT), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("delay#"), args, List.of(), null);
    Verdict v = admit(opBody(op, List.of(usB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseResult(List<Rep> results, String needle, String label) {
    Binder usB = new Binder(local("us"), List.of(Rep.INT), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("delay#"),
        List.of(new VarArg(local("us")), new VarArg(local("s"))), results, null);
    Verdict v = admit(opBody(op, List.of(usB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseUsLane(List<Rep> reps, String needle, String label) {
    Binder usB = new Binder(local("us"), reps, false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("delay#"),
        List.of(new VarArg(local("us")), new VarArg(local("s"))), List.of(), null);
    Verdict v = admit(opBody(op, List.of(usB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseStateLane() {
    Binder usB = new Binder(local("us"), List.of(Rep.INT), false);
    Binder sB = new Binder(local("s"), List.of(Rep.INT), false);
    OpE op = new OpE(primop("delay#"),
        List.of(new VarArg(local("us")), new VarArg(local("s"))), List.of(), null);
    Verdict v = admit(opBody(op, List.of(usB, sB)));
    check("registered-state-int",
        v.refusal() != null && v.refusal().contains("argument 1 expects void (State#)"));
  }

  public static void main(String[] args) throws Exception {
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
