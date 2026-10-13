// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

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
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused {@code clearCCS#} slice check (Goal 0024 P5, C6 implementable).
 *
 * <p>Modes: {@code family} (default) drives the production {@link CcsFamily}
 * {@code clearCCS#} handler through test-local registration (frozen shapes,
 * not live wiring): shape/lane guards plus transparent-apply exec (value
 * identity tail/non-tail, raised-exception identity, block/yield status
 * propagation, bottom-action entry). {@code registered} proves live
 * {@code Primops.spec} shape, control-effect flag, direct admission
 * (good shape admits, malformed shapes refuse), and Codegen handler wiring
 * (post-coordinator; fails on the parent with {@code unsupported primop},
 * which is the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.CcsClearCheck [family|registered]}.
 */
public final class CcsClearCheck {
  private static final Ident ACTION = localIdent("action", 0);
  private static final Ident STATE = localIdent("state", 1);
  private static final Ident OUTER = localIdent("outer", 2);
  private static final CcsFamily FAMILY = new CcsFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("clearCCS#");
  private static int checks;

  private CcsClearCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", "clearCCS#", null, null, null, null, null),
        args, results, null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(ACTION), new VarArg(STATE)), List.of(Rep.LIFTED));
  }

  private static Doc document(String module, List<Jstg.Item> bindings) {
    return new Doc("clearccs-test", module, List.of(), bindings,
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

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean actionRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(ACTION.key(), new Codegen.Local(4, actionRef));
    m.locals.put(OUTER.key(), new Codegen.Local(9, true));
    m.zeroWidth.add(STATE.key());
    m.next = 10;
    return m;
  }

  private static void refused(String name, OpE op, boolean actionRef, String diagnostic) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null, actionRef), context(cg));
      throw new AssertionError(name + ": handler accepted invalid shape");
    } catch (Codegen.Failure expected) {
      check(name, diagnostic.equals(expected.getMessage()));
    }
  }

  private static void admitted(String name, OpE op) throws Exception {
    Codegen cg = codegen("Guard");
    // Result-poly: any single non-void declared result passes the guards.
    // The skeletal method has no CodeBuilder, so emission past the guards
    // cannot complete (NPE/IAE proves the guards admitted); only a
    // Codegen.Failure means the guard refused. Full emission is covered
    // by the tail/non-tail exec tests below.
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null, true), context(cg));
    } catch (Codegen.Failure failure) {
      throw new AssertionError(name + ": handler refused admittable shape: "
          + failure.getMessage());
    } catch (NullPointerException | IllegalArgumentException pastGuards) {
      // Expected: reached emission with the skeletal method.
    }
    check(name, true);
  }

  private static void guards() throws Exception {
    Primops.Spec localSpec = new Primops.Spec(2, 2,
        List.of(Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        FAMILY.emitters().get("clearCCS#"));
    check("local-spec-shape", localSpec.arity() == 2 && localSpec.results() == 2
        && localSpec.argSlots() == 1 && localSpec.resultSlots() == 1
        && localSpec.argIsRef(0) && localSpec.resultIsRef(1));
    check("local-handler-registration", FAMILY.id().equals("ccs")
        && FAMILY.handlers().keySet().equals(Set.of("clearCCS#"))
        && FAMILY.codegenOwned().equals(FAMILY.handlers().keySet())
        && FAMILY.controlEffects().equals(Set.of("clearCCS#")));
    try {
      localSpec.emitter().emit(null, new int[] {4}, new int[] {9});
      throw new AssertionError("ordinary emitter must refuse");
    } catch (IllegalStateException expected) {
      check("ordinary-emitter-refusal",
          "clearCCS# must be emitted by Codegen".equals(expected.getMessage()));
    }
    String shape = "clearCCS# expects two arguments and one non-void result";
    List<Arg> args = operation().args();
    refused("arity-one", operation(args.subList(0, 1), List.of(Rep.LIFTED)), true, shape);
    refused("arity-three", operation(List.of(args.get(0), args.get(1), args.get(0)),
        List.of(Rep.LIFTED)), true, shape);
    refused("result-empty", operation(args, List.of()), true, shape);
    admitted("result-word", operation(args, List.of(Rep.WORD)));
    refused("result-void", operation(args, List.of(Rep.VOID)), true, shape);
    admitted("result-unlifted", operation(args, List.of(Rep.UNLIFTED)));
    admitted("result-addr", operation(args, List.of(Rep.ADDR)));
    refused("result-pair", operation(args, List.of(Rep.LIFTED, Rep.LIFTED)), true, shape);
    refused("action-word-lane", operation(), false,
        "clearCCS# expects a reference-lane action local");
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void loadReference(CodeBuilder cb, int register, int slot) {
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
    cb.ldc(register);
    cb.aaload();
    cb.astore(slot);
  }

  /** Preserve both the returned value and the saved outer reference in one result. */
  private static void outerBody(CodeBuilder cb) {
    cb.ldc(2);
    cb.anewarray(CD_Object);
    cb.astore(4);
    for (int i = 0; i < 2; i++) {
      cb.aload(4);
      cb.ldc(i);
      cb.aload(1);
      cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
      cb.ldc(i);
      cb.aaload();
      cb.aastore();
    }
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
    cb.ldc(1);
    cb.aconst_null();
    cb.aastore();
    cb.aload(1);
    cb.getfield(EmitterSupport.CD_FIBER, "r", ClassDesc.ofDescriptor("[Ljava/lang/Object;"));
    cb.ldc(0);
    cb.aload(4);
    cb.aastore();
    cb.ldc(Abi.RETURN);
    cb.ireturn();
  }

  private static Code emit(boolean tail) throws Exception {
    String module = tail ? "Tail" : "NonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local clearCCS " + module);
    entry.refArgs = 2;
    entry.formalArity = 2;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "outer continuation");
      outer.refArgs = 2;
      outer.body = CcsClearCheck::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER), List.of(Rep.LIFTED));
    }
    entry.body = cb -> {
      loadReference(cb, 0, 4);
      loadReference(cb, 1, 9);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("clearccs-test", module)), clb -> {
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
      throw new AssertionError("clearCCS handler failed class verification: " + errors);
    }
    return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(CcsClearCheck.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /** A real one-void-formal action returning a lifted result. */
  private static final class ValueAction extends Code {
    int calls;
    private final Object result;
    private final Info entry;

    ValueAction(Object result) {
      this.result = result;
      entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "one-void action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      Arrays.fill(fiber.r, null);
      Arrays.fill(fiber.w, 0L);
      fiber.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Action raising a fixed exception (transparency: identity propagates). */
  private static final class RaiseAction extends Code {
    int calls;
    private final HsException ex;
    private final Info entry;

    RaiseAction(HsException ex) {
      this.ex = ex;
      entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "raise action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      return fiber.raise(ex);
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Action returning BLOCK (transparency: status propagates). */
  private static final class BlockAction extends Code {
    int calls;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "block action", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      return Abi.BLOCK;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Action returning YIELD (transparency: status propagates). */
  private static final class YieldAction extends Code {
    int calls;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "yield action", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      return Abi.YIELD;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Bottom (error) action: faults iff entered (entry proof for divergence). */
  private static final class BottomAction extends Code {
    int calls;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "bottom action", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber fiber) {
      calls++;
      return fiber.fault("clear bottom entered");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Fiber fiberWith(Object actionInfo, Object outer) {
    Fiber fiber = new Fiber(1000, 1000, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    fiber.pushInfo(Stop.frame(0, 1));
    fiber.r[0] = actionInfo;
    fiber.r[1] = outer;
    return fiber;
  }

  private static void runValue(boolean tail) throws Exception {
    Code generated = emit(tail);
    Object result = new Object();
    Object outer = new Object();
    ValueAction action = new ValueAction(result);
    Fiber fiber = fiberWith(action.info(0), outer);
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check(tail ? "tail-value-identity" : "non-tail-value-outer",
        status == Abi.DONE && action.calls == 1 && (tail ? fiber.r[0] == result
            : fiber.r[0] instanceof Object[] pair && pair.length == 2
                && pair[0] == result && pair[1] == outer));
    check(tail ? "tail-value-stack" : "non-tail-value-stack",
        fiber.stackDepthRefs() == 0 && fiber.stackDepthWords() == 0);
  }

  private static void runRaise(boolean tail) throws Exception {
    Code generated = emit(tail);
    Object payload = new Object();
    HsException ex = new HsException("user", payload);
    Object outer = new Object();
    RaiseAction action = new RaiseAction(ex);
    Fiber fiber = fiberWith(action.info(0), outer);
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check(tail ? "tail-raise-identity" : "non-tail-raise-identity",
        status == Abi.FAULT && action.calls == 1 && fiber.raised == ex
            && fiber.faultMessage() != null && fiber.faultMessage().contains("uncaught user"));
  }

  private static void runBlock(boolean tail) throws Exception {
    Code generated = emit(tail);
    Object outer = new Object();
    BlockAction action = new BlockAction();
    Fiber fiber = fiberWith(action.info(0), outer);
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check(tail ? "tail-block-propagates" : "non-tail-block-propagates",
        status == Abi.BLOCK && action.calls == 1);
  }

  private static void runYield(boolean tail) throws Exception {
    Code generated = emit(tail);
    Object outer = new Object();
    YieldAction action = new YieldAction();
    Fiber fiber = fiberWith(action.info(0), outer);
    fiber.yieldToScheduler = true;
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check(tail ? "tail-yield-propagates" : "non-tail-yield-propagates",
        status == Abi.YIELD && action.calls == 1);
  }

  private static void runBottom() throws Exception {
    Code generated = emit(true);
    Object outer = new Object();
    BottomAction action = new BottomAction();
    Fiber fiber = fiberWith(action.info(0), outer);
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check("bottom-entered", status == Abi.FAULT && action.calls == 1
        && fiber.faultMessage() != null && fiber.faultMessage().contains("clear bottom entered"));
  }

  private static void familyMode() throws Exception {
    guards();
    runValue(true);
    runValue(false);
    runRaise(true);
    runRaise(false);
    runBlock(true);
    runBlock(false);
    runYield(true);
    runYield(false);
    runBottom();
    System.out.println("ccsclear-checks " + checks);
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
    Primops.Spec spec = Primops.spec("clearCCS#");
    check("registered-supported", Primops.supported("clearCCS#"));
    check("registered-shape", spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(List.of(Rep.LIFTED, Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED)));
    check("registered-control", Primops.isControlEffect("clearCCS#"));
    // Result `a` is a bare type variable in the pinned signature, so the
    // A1 bare-var rule derives res_poly[1]=True (tagToEnum#/catch#/
    // keepAlive# precedent); this corrects C6 §5's no-poly line.
    check("registered-poly", !Primops.argRepPoly("clearCCS#", 0)
        && !Primops.argRepPoly("clearCCS#", 1)
        && !Primops.resultRepPoly("clearCCS#", 0)
        && Primops.resultRepPoly("clearCCS#", 1));
    // Good shape admits (action LIFTED, state void, result LIFTED).
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE good = new OpE(primop("clearCCS#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))),
        List.of(Rep.LIFTED), null);
    Verdict goodVerdict = admit(opBody(good, List.of(actB, sB)));
    check("registered-admits", goodVerdict.refusal() == null);
    // Wrong arity / result count / result rep / lanes refuse.
    refuseArity(List.of(new VarArg(local("act"))), "with 1 arguments, arity 2", "arity-1");
    refuseArity(List.of(new VarArg(local("act")), new VarArg(local("s")), new VarArg(local("act"))),
        "with 3 arguments, arity 2", "arity-3");
    refuseResult(List.of(), "with 0 results, expected 1 non-void", "result-count-0");
    refuseResult(List.of(Rep.LIFTED, Rep.LIFTED), "with 2 results, expected 1 non-void", "result-count-2");
    // Result `a` is poly (bare-var rule): any non-void result lane admits.
    admitResult(List.of(Rep.INT), "result-int");
    admitResult(List.of(Rep.ADDR), "result-addr");
    admitResult(List.of(Rep.UNLIFTED), "result-unlifted");
    refuseActionLane(List.of(Rep.INT), "argument 0 expects LIFTED, got [INT]", "action-int");
    refuseActionLane(List.of(Rep.ADDR), "argument 0 expects LIFTED, got [ADDR]", "action-addr");
    refuseActionLane(List.of(Rep.UNLIFTED), "argument 0 expects LIFTED, got [UNLIFTED]", "action-unlifted");
    refuseActionLane(List.of(), "argument 0 is zero-width", "action-void");
    refuseStateLane();
    // Codegen handler wiring present.
    Field handlersField = Codegen.class.getDeclaredField("HANDLERS");
    handlersField.setAccessible(true);
    @SuppressWarnings("unchecked")
    Map<String, Handler> handlers = (Map<String, Handler>) handlersField.get(null);
    check("registered-handler-wired", handlers.containsKey("clearCCS#"));
    System.out.println("ccsclear-registered " + checks);
  }

  private static void refuseArity(List<Arg> args, String needle, String label) {
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("clearCCS#"), args, List.of(Rep.LIFTED), null);
    Verdict v = admit(opBody(op, List.of(actB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseResult(List<Rep> results, String needle, String label) {
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("clearCCS#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))), results, null);
    Verdict v = admit(opBody(op, List.of(actB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void admitResult(List<Rep> results, String label) {
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(), false);
    OpE op = new OpE(primop("clearCCS#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))), results, null);
    Verdict v = admit(opBody(op, List.of(actB, sB)));
    check("registered-" + label, v.refusal() == null);
  }

  private static void refuseActionLane(List<Rep> reps, String needle, String label) {
    Binder actB = new Binder(local("act"), reps, false);
    Binder sB = new Binder(local("s"), List.of(), false);
    // Void action binder still needs a var; Admission reports zero-width.
    OpE op = new OpE(primop("clearCCS#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))), List.of(Rep.LIFTED), null);
    Verdict v = admit(opBody(op, List.of(actB, sB)));
    check("registered-" + label, v.refusal() != null && v.refusal().contains(needle));
  }

  private static void refuseStateLane() {
    Binder actB = new Binder(local("act"), List.of(Rep.LIFTED), false);
    Binder sB = new Binder(local("s"), List.of(Rep.INT), false);
    OpE op = new OpE(primop("clearCCS#"),
        List.of(new VarArg(local("act")), new VarArg(local("s"))), List.of(Rep.LIFTED), null);
    Verdict v = admit(opBody(op, List.of(actB, sB)));
    check("registered-state-int",
        v.refusal() != null && v.refusal().contains("argument 1 expects void (State#)"));
  }

  /**
   * Execute the actual frontend/compiler fixture (reg_suite haskell-diff).
   * Uses explicit throws, never {@code check} (which prints ok-lines that
   * would pollute the compared stdout).
   */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            if (files.putIfAbsent(entry.getName(), input.readAllBytes()) != null) {
              throw new AssertionError("duplicate program entry " + entry.getName());
            }
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("CcsClearExec", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    if (expected.size() != 1) {
      throw new AssertionError("native corpus has " + expected.size() + " lines, expected 1");
    }
    Fiber fiber = new Fiber(100_000, 1000, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP frame");
    }
    fiber.pushInfo(Stop.frame(1, 0));
    fiber.w[0] = 0;
    fiber.next = entry;
    if (Dispatcher.run(fiber) != Abi.DONE) {
      throw new AssertionError("compiled Haskell execution failed");
    }
    if (fiber.faultMessage() != null) {
      throw new AssertionError("compiled Haskell fault: " + fiber.faultMessage());
    }
    String actual = Long.toString(fiber.w[0]);
    if (!expected.get(0).equals(actual)) {
      throw new AssertionError("native/JVM mismatch: expected=" + expected.get(0)
          + " actual=" + actual);
    }
    System.out.println(actual);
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
