// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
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
import ghcjvm.rts.PromptFrame;
import ghcjvm.rts.PromptTag;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Prepared local-family handler/classfile checks; not shared registration.
 * Uses the existing compiler-test private Codegen harness, never product hooks.
 * All Java execution remains pending.
 */
public final class PromptEmitCheck {
  private PromptEmitCheck() {}

  private static final PromptTagFamily FAMILY = new PromptTagFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("prompt#");
  private static final Ident TAG = ident("tag");
  private static final Ident ACTION = ident("action");
  private static final Ident STATE = ident("state");
  private static final Ident OUTER = ident("outer");
  private static final Ident WORD = ident("word");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final long SENTINEL = 0x123456789abcdef0L;
  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", "prompt#", null, null, null, null, null), args, results, null);
  }

  private static OpE operation() {
    return operation(List.of(new VarArg(TAG), new VarArg(ACTION), new VarArg(STATE)),
        List.of(Rep.LIFTED));
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("prompt-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean tagRef, boolean actionRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(TAG.key(), new Codegen.Local(4, tagRef));
    m.locals.put(ACTION.key(), new Codegen.Local(6, actionRef));
    m.locals.put(OUTER.key(), new Codegen.Local(9, true));
    m.locals.put(WORD.key(), new Codegen.Local(10, false));
    m.zeroWidth.add(STATE.key());
    m.next = 12;
    return m;
  }

  private static void refused(OpE op, boolean tagRef, boolean actionRef, int stateMode,
      String reason) throws Exception {
    Codegen cg = codegen("Guard");
    Codegen.Method m = method(cg, null, tagRef, actionRef);
    if (stateMode == 1) {
      m.locals.put(STATE.key(), new Codegen.Local(12, false));
    } else if (stateMode == 2) {
      m.zeroWidth.clear();
    }
    try {
      HANDLER.lower(op, new Codegen.Tail(), m, context(cg));
      throw new AssertionError("invalid handler input accepted");
    } catch (Codegen.Failure expected) {
      check("handler refusal: " + reason, expected.getMessage().contains(reason));
    }
  }

  private static void guards() throws Exception {
    check("exact handler/effect ownership", FAMILY.id().equals("prompttag")
        && FAMILY.handlers().keySet().equals(Set.of("prompt#"))
        && FAMILY.codegenOwned().equals(Set.of("prompt#"))
        && FAMILY.controlEffects().equals(Set.of("prompt#"))
        && FAMILY.emitters().keySet().equals(Set.of("newPromptTag#", "prompt#")));
    Primops.Spec spec = new Primops.Spec(3, 2,
        List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        FAMILY.emitters().get("prompt#"));
    check("fixed logical versus physical shape", spec.arity() == 3 && spec.results() == 2
        && spec.argSlots() == 2 && spec.resultSlots() == 1
        && spec.argIsRef(0) && spec.argIsRef(1) && spec.resultIsRef(1));
    try {
      spec.emitter().emit(null, new int[] {4, 6}, new int[] {9});
      throw new AssertionError("plain prompt emitter accepted");
    } catch (IllegalStateException expected) {
      check("plain emitter refuses", expected.getMessage().equals("prompt# must be emitted by Codegen"));
    }
    List<Arg> args = operation().args();
    refused(operation(args.subList(0, 2), List.of(Rep.LIFTED)), true, true, 0, "three arguments");
    refused(operation(List.of(args.get(0), args.get(1), args.get(2), args.get(2)),
        List.of(Rep.LIFTED)), true, true, 0, "three arguments");
    for (List<Rep> bad : List.of(List.<Rep>of(), List.of(Rep.WORD), List.of(Rep.UNLIFTED),
        List.of(Rep.ADDR), List.of(Rep.VOID), List.of(Rep.VOID, Rep.LIFTED),
        List.of(Rep.LIFTED, Rep.LIFTED))) {
      refused(operation(args, bad), true, true, 0, "one lifted result");
    }
    refused(operation(), false, true, 0, "reference-lane tag and action");
    refused(operation(), true, false, 0, "reference-lane tag and action");
    refused(operation(), true, true, 1, "zero-width State#");
    refused(operation(), true, true, 2, "zero-width State#");
    try {
      FAMILY.handlers().put("prompt#", HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException immutable) {
      checks++;
    }
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register); cb.aaload(); cb.astore(local);
  }

  /** Return a test tuple containing the actual result and both restored lanes. */
  private static void outerBody(CodeBuilder cb) {
    cb.iconst_3(); cb.anewarray(ConstantDescs.CD_Object); cb.astore(4);
    for (int i = 0; i < 2; i++) {
      cb.aload(4); cb.ldc(i); cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS);
      cb.ldc(i); cb.aaload(); cb.aastore();
    }
    cb.aload(4); cb.iconst_2(); cb.aload(1); cb.getfield(CD_FIBER, "w", CD_WORDS);
    cb.iconst_0(); cb.laload();
    cb.invokestatic(ClassDesc.of("java.lang.Long"), "valueOf",
        MethodTypeDesc.of(ClassDesc.of("java.lang.Long"), ConstantDescs.CD_long));
    cb.aastore();
    cb.aload(1); cb.invokevirtual(CD_FIBER, "clearResultBank", MethodTypeDesc.of(ConstantDescs.CD_void));
    cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS); cb.iconst_0(); cb.aload(4); cb.aastore();
    cb.ldc(Abi.RETURN); cb.ireturn();
  }

  private record Generated(Code code, byte[] bytes) {}

  private static Generated emit(boolean tail) throws Exception {
    String module = tail ? "PromptTail" : "PromptNonTail";
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 1;
    entry.refArgs = 3;
    entry.formalArity = 4;
    Codegen.Cont continuation;
    if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-prompt continuation");
      outer.wordArgs = 1;
      outer.refArgs = 2;
      outer.body = PromptEmitCheck::outerBody;
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER, WORD), List.of(Rep.LIFTED));
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4);
      loadRef(cb, 1, 6);
      loadRef(cb, 2, 9);
      cb.aload(1); cb.getfield(CD_FIBER, "w", CD_WORDS); cb.iconst_0(); cb.laload(); cb.lstore(10);
      try {
        HANDLER.lower(operation(), continuation, method(cg, cb, true, true), ctx);
      } catch (Codegen.Failure failure) {
        throw new IllegalStateException(failure);
      }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("prompt-test", module)), clb -> {
          try {
            build.invoke(cg, clb);
          } catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("generated classfile verifies " + tail, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
        .filter(Instruction.class::isInstance).filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/PromptTagOps"))
        .toList();
    check("one exact helper invocation " + tail, calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals("prompt")
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"));
    return new Generated((Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]), bytes);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() { super(PromptEmitCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static final class Action extends Code {
    private final PromptTag tag;
    private final Object value;
    private final Object outer;
    private final boolean tail;
    private final boolean yield;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION, "emitted-prompt-action", 0, 0, 1, 0, 0);
    private final Info resume = Info.block(this, 1, Abi.RETURN_POINT, "emitted-prompt-yield", 0, 0, 0, 0);
    private int calls;

    Action(PromptTag tag, Object value, Object outer, boolean tail, boolean yield) {
      this.tag = tag; this.value = value; this.outer = outer; this.tail = tail; this.yield = yield;
    }

    @Override public int run(int label, Fiber f) {
      try {
        List<StackClone.Frame> stack = StackClone.snapshot(f, 1000).framesTopFirst();
        check("real delimiter/tag above enclosing continuation", stack.getFirst().info() == PromptFrame.frame()
            && stack.getFirst().refs().length == 1 && stack.getFirst().refs()[0] == tag);
        if (!tail) {
          StackClone.Frame saved = stack.get(1);
          check("non-tail enclosing frame precedes helper push", saved.info().kind == Abi.RETURN_POINT
              && saved.refs().length == 1 && saved.refs()[0] == outer
              && saved.words().length == 1 && saved.words()[0] == SENTINEL);
        }
      } catch (StackClone.CloneFailedException failed) {
        throw new AssertionError(failed);
      }
      if (label == 0) {
        calls++;
        if (yield) {
          f.next = resume;
          return Abi.YIELD;
        }
      }
      f.r[0] = value;
      return Abi.RETURN;
    }

    @Override public Info info(int label) { return label == 0 ? entry : resume; }
  }

  private static void execution(boolean tail, boolean yield) throws Exception {
    Generated generated = emit(tail);
    PromptTag tag = PromptTag.fresh();
    Object result = new Object();
    Object outer = new Object();
    Action action = new Action(tag, result, outer, tail, yield);
    Fiber f = new Fiber(1000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.r[0] = tag; f.r[1] = action.entry; f.r[2] = outer; f.w[0] = SENTINEL;
    f.next = generated.code().info(0);
    f.yieldToScheduler = true;
    if (yield) {
      check("generated prompt reaches YIELD", Dispatcher.run(f) == Abi.YIELD
          && f.yields == 1 && action.calls == 1 && f.topInfo() == PromptFrame.frame());
    }
    check("generated prompt returns", Dispatcher.run(f) == Abi.DONE
        && action.calls == 1 && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    if (tail) {
      check("tail lifted identity preserved", f.r[0] == result);
    } else {
      check("post-prompt continuation restores both lanes", f.r[0] instanceof Object[] tuple
          && tuple.length == 3 && tuple[0] == result && tuple[1] == outer
          && tuple[2] instanceof Long word && word.longValue() == SENTINEL);
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length > 1 || (args.length == 1
        && !args[0].equals("family") && !args[0].equals("registered"))) {
      throw new IllegalArgumentException("usage: PromptEmitCheck [family|registered]");
    }
    guards();
    for (boolean tail : List.of(false, true)) {
      for (boolean yield : List.of(false, true)) {
        execution(tail, yield);
      }
    }
    if (args.length == 1 && args[0].equals("registered")) {
      Primops.Spec spec = Primops.spec("prompt#");
      check("registered exact prompt logical shape", spec.arity() == 3 && spec.results() == 2
          && spec.argReps().equals(List.of(Rep.UNLIFTED, Rep.LIFTED, Rep.VOID))
          && spec.resultReps().equals(List.of(Rep.VOID, Rep.LIFTED))
          && spec.emitter() == FAMILY.emitters().get("prompt#") && Primops.isControlEffect("prompt#"));
    }
    System.out.println("PromptEmitCheck PASS " + checks);
  }
}
