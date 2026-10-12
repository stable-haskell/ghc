// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

// Partial, test-local registration of the actual handler. The existing private
// CtxAdapter and return-block builder are used without modifying shared source.
// Live Spec/dispatch, full Admission and checked Loader qualification are separate.
import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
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
import ghcjvm.rts.Info;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;

public final class KeepAliveEmitRun {
  private static final Ident KEPT = local("kept", 0);
  private static final Ident STATE = local("state", 1);
  private static final Ident ACTION = local("action", 2);
  private static final Ident OUTER = local("outer", 3);
  private static final KeepAliveFamily FAMILY = new KeepAliveFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("keepAlive#");
  private static int cases;

  private KeepAliveEmitRun() {}

  private static Ident local(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", "keepAlive#", null, null, null, null, null),
        args, results, null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(KEPT), new VarArg(STATE), new VarArg(ACTION)),
        List.of(Rep.LIFTED));
  }

  private static Doc document(String module, List<Jstg.Item> bindings) {
    return new Doc("keepalive-test", module, List.of(), bindings,
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    cases++;
    System.out.println("ok " + name);
  }

  private static void parentRed() throws Admission.Inconsistent {
    Ident entry = new Ident("parent-entry", "value", "keepalive-test", "ParentRed",
        "var", "entry", null, 0);
    Bind bind = new Bind(new Binder(entry, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), List.of(
            new Binder(KEPT, List.of(Rep.UNLIFTED), false),
            new Binder(STATE, List.of(Rep.VOID), false),
            new Binder(ACTION, List.of(Rep.LIFTED), false)), operation(),
            List.of(Rep.LIFTED), false));
    Doc doc = document("ParentRed", List.of(new BindGroup(false, List.of(bind))));
    Admission.Verdict verdict = new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind);
    boolean unsupported = false;
    try {
      Primops.spec("keepAlive#");
    } catch (IllegalArgumentException expected) {
      unsupported = "unsupported primop keepAlive#".equals(expected.getMessage());
    }
    check("parent-unsupported-red", unsupported
        && "primop keepAlive# is not supported".equals(verdict.refusal()));
    System.out.println("parent-refusal " + verdict.refusal());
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

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean keptRef,
      boolean actionRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    // These deliberately differ from register indices and ordinary argument slots.
    m.locals.put(KEPT.key(), new Codegen.Local(4, keptRef));
    m.locals.put(ACTION.key(), new Codegen.Local(9, actionRef));
    m.locals.put(OUTER.key(), new Codegen.Local(12, true));
    m.zeroWidth.add(STATE.key());
    m.next = 13;
    return m;
  }

  private static void refused(String name, OpE op, boolean keptRef, boolean actionRef,
      String diagnostic) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      HANDLER.lower(op, new Codegen.Tail(), method(cg, null, keptRef, actionRef), context(cg));
      throw new AssertionError(name + ": handler accepted invalid physical shape");
    } catch (Codegen.Failure expected) {
      check(name, diagnostic.equals(expected.getMessage()));
    }
  }

  private static void guards() throws Exception {
    Primops.Spec localSpec = new Primops.Spec(3, 1,
        List.of(Rep.LIFTED, Rep.VOID, Rep.LIFTED), List.of(Rep.LIFTED),
        FAMILY.emitters().get("keepAlive#"));
    check("local-spec-void-erasure", localSpec.arity() == 3 && localSpec.argSlots() == 2
        && localSpec.resultSlots() == 1 && localSpec.argIsRef(0) && localSpec.argIsRef(2));
    check("local-handler-registration", FAMILY.id().equals("keepalive")
        && FAMILY.handlers().keySet().equals(Set.of("keepAlive#"))
        && FAMILY.codegenOwned().equals(FAMILY.handlers().keySet())
        && FAMILY.controlEffects().equals(Set.of("keepAlive#")));
    try {
      localSpec.emitter().emit(null, new int[] {4, 9}, new int[] {12});
      throw new AssertionError("ordinary emitter must refuse");
    } catch (IllegalStateException expected) {
      check("ordinary-emitter-refusal",
          "keepAlive# must be emitted by Codegen".equals(expected.getMessage()));
    }
    String shape = "keepAlive# expects three arguments and one lifted result";
    List<Arg> args = operation().args();
    refused("arity-two", operation(args.subList(0, 2), List.of(Rep.LIFTED)), true, true, shape);
    refused("arity-four", operation(List.of(args.get(0), args.get(1), args.get(2), args.get(0)),
        List.of(Rep.LIFTED)), true, true, shape);
    refused("result-empty", operation(args, List.of()), true, true, shape);
    refused("result-word", operation(args, List.of(Rep.WORD)), true, true, shape);
    refused("result-void", operation(args, List.of(Rep.VOID)), true, true, shape);
    refused("result-unlifted", operation(args, List.of(Rep.UNLIFTED)), true, true, shape);
    refused("result-pair", operation(args, List.of(Rep.LIFTED, Rep.LIFTED)), true, true, shape);
    String physical = "keepAlive# expects reference-lane kept and action locals";
    refused("kept-word-lane", operation(), false, true, physical);
    refused("action-word-lane", operation(), true, false, physical);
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
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local keepAlive " + module);
    entry.refArgs = 3;
    entry.formalArity = 3;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "outer continuation");
      outer.refArgs = 2;
      outer.body = KeepAliveEmitRun::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER), List.of(Rep.LIFTED));
    }
    entry.body = cb -> {
      loadReference(cb, 0, 4);
      loadReference(cb, 1, 9);
      loadReference(cb, 2, 12);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, true, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("keepalive-test", module)), clb -> {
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
      throw new AssertionError("actual keepAlive handler failed class verification: " + errors);
    }
    return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(KeepAliveEmitRun.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  /** A real one-VOID-formal action; it never holds a reference to the kept operand. */
  private static final class Action extends Code {
    private final Object result;
    private final int expectedDepth;
    private final Info entry;

    Action(Object result, int expectedDepth) {
      this.result = result;
      this.expectedDepth = expectedDepth;
      entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "one-void action", 0, 0, 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber fiber) {
      if (fiber.stackDepthRefs() != expectedDepth) {
        throw new AssertionError("missing keeper/continuation frame: " + fiber.stackSummary());
      }
      // Destroy incoming registers so the outer value must come from the real return frame.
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

  private static void run(boolean tail) throws Exception {
    Code generated = emit(tail);
    Object kept = new Object(); // Passing an arbitrary reference must not cast or force it.
    Object result = new Object();
    Object outer = new Object();
    Fiber fiber = new Fiber(1000, 1000, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("cannot reserve STOP");
    }
    fiber.pushInfo(Stop.frame(0, 1));
    fiber.r[0] = kept;
    fiber.r[1] = new Action(result, tail ? 3 : 5).info(0);
    fiber.r[2] = outer;
    fiber.next = generated.info(0);
    int status = Dispatcher.run(fiber);
    check(tail ? "tail-reference-identity" : "non-tail-reference-and-outer",
        status == Abi.DONE && (tail ? fiber.r[0] == result
            : fiber.r[0] instanceof Object[] pair && pair.length == 2
                && pair[0] == result && pair[1] == outer));
    check(tail ? "tail-stack-clean" : "non-tail-stack-clean",
        fiber.stackDepthRefs() == 0 && fiber.stackDepthWords() == 0);
  }

  public static void main(String[] args) throws Exception {
    if (args.length == 1 && "--parent-red".equals(args[0])) {
      parentRed();
      return;
    }
    guards();
    if (args.length == 1 && "--guards-only".equals(args[0])) {
      System.out.println("local-handler-guard-cases " + cases);
      return;
    }
    // Resolve the real helper. Its absence is a failure, never a fabricated implementation.
    Method helper = Class.forName("ghcjvm.rts.KeepAlive")
        .getMethod("apply", Fiber.class, Object.class, Object.class);
    if (helper.getReturnType() != int.class) {
      throw new AssertionError("frozen KeepAlive.apply descriptor mismatch");
    }
    run(true);
    run(false);
    System.out.println("local-handler-emitrun-cases " + cases);
  }
}
