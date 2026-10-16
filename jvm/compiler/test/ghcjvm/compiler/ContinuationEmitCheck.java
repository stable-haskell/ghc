// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Apply;
import ghcjvm.rts.ApplyFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Pap;
import ghcjvm.rts.PromptFrame;
import ghcjvm.rts.PromptTag;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.Stop;
import ghcjvm.rts.VecCarrier;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Local-family classfile/capture/resume preparation, not registered admission.
 * The existing private Codegen harness is read reflectively; no registry or
 * Spec is fabricated or changed. New family/check execution remains pending.
 */
public final class ContinuationEmitCheck {
  private ContinuationEmitCheck() {}

  private static final ContinuationFamily FAMILY = new ContinuationFamily();
  private static final Handler HANDLER = FAMILY.handlers().get("control0#");
  private static final Ident TAG = ident("tag");
  private static final Ident HANDLER_ARG = ident("handler");
  private static final Ident STATE = ident("state");
  private static final Ident OUTER = ident("outer");
  private static final Ident WORD = ident("word");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_REFS = ConstantDescs.CD_Object.arrayType();
  private static final ClassDesc CD_WORDS = ConstantDescs.CD_long.arrayType();
  private static final ClassDesc CD_LONG = ClassDesc.of("java.lang.Long");
  private static final long SENTINEL = 0x123456789abcdef0L;
  private static final List<Rep> VOID = List.of();
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> MIXED = List.of(Rep.INT, Rep.DOUBLE, Rep.LIFTED);
  private static final List<Rep> VECTOR = List.of(Rep.FLOAT, Rep.vec(2, "double"));
  private static int checks;
  private static int modules;

  private static void check(String why, boolean ok) {
    if (!ok) { throw new AssertionError(why); }
    checks++;
  }

  private static Ident ident(String name) {
    return new Ident(name, "value", null, null, "var", name, null, 0);
  }

  private static OpE operation(List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", "control0#", null, null, null, null, null),
        args, results, null);
  }

  private static OpE operation(List<Rep> results) {
    return operation(List.of(new VarArg(TAG), new VarArg(HANDLER_ARG), new VarArg(STATE)), results);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("continuation-test", name, List.of(), List.of(), Map.of(), Map.of(),
        Map.of(), new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, CodeBuilder cb, boolean tagRef,
      boolean handlerRef, int stateMode) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(TAG.key(), new Codegen.Local(4, tagRef));
    m.locals.put(HANDLER_ARG.key(), new Codegen.Local(6, handlerRef));
    m.locals.put(OUTER.key(), new Codegen.Local(9, true));
    m.locals.put(WORD.key(), new Codegen.Local(10, false));
    if (stateMode != 2) { m.zeroWidth.add(STATE.key()); }
    if (stateMode == 1) { m.locals.put(STATE.key(), new Codegen.Local(12, false)); }
    m.next = 14;
    return m;
  }

  private static void refused(OpE op, Codegen.Cont k, boolean tagRef, boolean handlerRef,
      int stateMode, String reason) throws Exception {
    Codegen cg = codegen("Guard");
    try {
      HANDLER.lower(op, k, method(cg, null, tagRef, handlerRef, stateMode), context(cg));
      throw new AssertionError("invalid handler input accepted: " + reason);
    } catch (Codegen.Failure expected) {
      check("handler refusal: " + reason, expected.getMessage().contains(reason));
    }
  }

  private static void refused(OpE op, String reason) throws Exception {
    refused(op, new Codegen.Tail(), true, true, 0, reason);
  }

  private static Lit integer(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Codegen.Scrut scrut(List<Rep> results, boolean dataAlternative) {
    List<Binder> fields = new ArrayList<>();
    for (int i = 0; i < results.size(); i++) {
      fields.add(new Binder(ident("result" + i), List.of(results.get(i)), false));
    }
    Alt alt = new Alt(dataAlternative ? "data" : "default", null, null, fields,
        new LitE(integer("42")));
    return new Codegen.Scrut(new CaseE(operation(results),
        new Binder(ident("tuple"), List.of(), false),
        new AltType("multi", results.size(), null, null), List.of(alt)), new Codegen.Tail());
  }

  private static void guards() throws Exception {
    check("exact family ownership", FAMILY.id().equals("continuation")
        && FAMILY.handlers().keySet().equals(Set.of("control0#"))
        && FAMILY.emitters().keySet().equals(Set.of("control0#"))
        && FAMILY.codegenOwned().equals(Set.of("control0#"))
        && FAMILY.controlEffects().equals(Set.of("control0#")));
    try {
      FAMILY.emitters().get("control0#").emit(null, new int[] {4, 6}, new int[0]);
      throw new AssertionError("ordinary control0 emitter accepted");
    } catch (IllegalStateException expected) {
      check("ordinary emitter refuses", expected.getMessage().equals("control0# must be emitted by Codegen"));
    }
    try {
      FAMILY.handlers().put("control0#", HANDLER);
      throw new AssertionError("mutable handler map");
    } catch (UnsupportedOperationException expected) { checks++; }
    try {
      FAMILY.emitters().clear();
      throw new AssertionError("mutable emitter map");
    } catch (UnsupportedOperationException expected) { checks++; }
    List<Arg> args = operation(VOID).args();
    refused(operation(args.subList(0, 2), VOID), "three logical arguments");
    refused(operation(List.of(args.get(0), args.get(1), args.get(2), args.get(2)), VOID),
        "three logical arguments");
    refused(new OpE(new Op("foreign", "control0#", null, null, null, null, null), args, VOID, null),
        "three logical arguments");
    refused(new OpE(new Op("primop", "prompt#", null, null, null, null, null), args, VOID, null),
        "three logical arguments");
    refused(operation(VOID), new Codegen.Tail(), false, true, 0, "reference-lane");
    refused(operation(VOID), new Codegen.Tail(), true, false, 0, "reference-lane");
    refused(operation(VOID), new Codegen.Tail(), true, true, 1, "zero-width State#");
    refused(operation(VOID), new Codegen.Tail(), true, true, 2, "zero-width State#");
    refused(operation(List.of(args.get(0), args.get(1), new LitArg(integer("0"))), VOID),
        "zero-width State#");
    refused(operation(List.of(args.get(0), new LitArg(integer("0")), args.get(2)), VOID),
        "reference-lane");
    refused(operation(List.of(Rep.VOID)), "concrete normalized result lanes");
    refused(operation(List.of(Rep.VOID, Rep.LIFTED)), "concrete normalized result lanes");
    refused(operation(List.of(Rep.BOXED)), "concrete normalized result lanes");
    refused(operation(Collections.nCopies(Abi.REGISTER_CAPACITY + 1, Rep.INT)),
        "registers per bank");
    refused(operation(Collections.nCopies(Abi.REGISTER_CAPACITY + 1, Rep.LIFTED)),
        "registers per bank");
    refused(operation(MIXED), new Codegen.ToBlock(0, List.of(), List.of(Rep.INT, Rep.LIFTED)),
        true, true, 0, "differs from its continuation");
    refused(operation(VOID), new Codegen.ToBlock(0, List.of(), List.of(Rep.VOID)),
        true, true, 0, "differs from its continuation");
    refused(operation(MIXED), scrut(List.of(Rep.WORD, Rep.DOUBLE, Rep.LIFTED), true),
        true, true, 0, "differs from its continuation");
    refused(operation(MIXED), scrut(MIXED, false), true, true, 0, "without a data alternative");
    // Exact adjacent limits: a 64-value bundle is lawful with 32 in EACH bank.
    List<Rep> maximum = new ArrayList<>(Collections.nCopies(Abi.REGISTER_CAPACITY, Rep.INT));
    maximum.addAll(Collections.nCopies(Abi.REGISTER_CAPACITY, Rep.LIFTED));
    emit(maximum, true, null);
    emit(maximum.subList(1, maximum.size()), true, null); // 31W/32R
    emit(maximum.subList(0, maximum.size() - 1), true, null); // 32W/31R
    // Both empty and concrete mixed multi-case receiver paths build real frames.
    emit(VOID, false, scrut(VOID, true));
    emit(MIXED, false, scrut(MIXED, true));
  }

  private static Codegen.BlockSpec block(Codegen cg, int kind, String name)
      throws ReflectiveOperationException {
    Method method = Codegen.class.getDeclaredMethod("newBlock", int.class, String.class);
    method.setAccessible(true);
    return (Codegen.BlockSpec) method.invoke(cg, kind, name);
  }

  private static int count(List<Rep> reps, boolean refs) {
    return (int) reps.stream().filter(rep -> rep.isRef() == refs).count();
  }

  private static void loadRef(CodeBuilder cb, int register, int local) {
    cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS);
    cb.ldc(register); cb.aaload(); cb.astore(local);
  }

  /** Observe each actual bank lane and both restored caller sentinels. */
  private static void outerBody(CodeBuilder cb, List<Rep> reps) {
    int words = count(reps, false);
    int refs = count(reps, true);
    cb.ldc(words + refs + 2); cb.anewarray(ConstantDescs.CD_Object); cb.astore(4);
    for (int i = 0; i <= words; i++) {
      cb.aload(4); cb.ldc(i); cb.aload(1); cb.getfield(CD_FIBER, "w", CD_WORDS);
      cb.ldc(i); cb.laload();
      cb.invokestatic(CD_LONG, "valueOf", MethodTypeDesc.of(CD_LONG, ConstantDescs.CD_long));
      cb.aastore();
    }
    for (int i = 0; i <= refs; i++) {
      cb.aload(4); cb.ldc(words + 1 + i); cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS);
      cb.ldc(i); cb.aaload(); cb.aastore();
    }
    cb.aload(1); cb.invokevirtual(CD_FIBER, "clearResultBank", MethodTypeDesc.of(ConstantDescs.CD_void));
    cb.aload(1); cb.getfield(CD_FIBER, "r", CD_REFS); cb.iconst_0(); cb.aload(4); cb.aastore();
    cb.ldc(Abi.RETURN); cb.ireturn();
  }

  private static Code emit(List<Rep> reps, boolean tail, Codegen.Cont explicit) throws Exception {
    String module = "Continuation" + modules++;
    Codegen cg = codegen(module);
    CodegenCtx ctx = context(cg);
    Codegen.BlockSpec entry = block(cg, Abi.FUNCTION, "local " + module);
    entry.wordArgs = 1; entry.refArgs = 3;
    entry.formalArity = 5; // tag, handler, caller REF, caller WORD, State VOID
    Codegen.Cont continuation;
    if (explicit != null) {
      continuation = explicit;
    } else if (tail) {
      continuation = new Codegen.Tail();
    } else {
      Codegen.BlockSpec outer = block(cg, Abi.JOIN, "post-control0 continuation");
      outer.wordArgs = count(reps, false) + 1;
      outer.refArgs = count(reps, true) + 1;
      outer.body = cb -> outerBody(cb, reps);
      continuation = new Codegen.ToBlock(outer.label, List.of(OUTER, WORD), reps);
    }
    entry.body = cb -> {
      loadRef(cb, 0, 4); loadRef(cb, 1, 6); loadRef(cb, 2, 9);
      cb.aload(1); cb.getfield(CD_FIBER, "w", CD_WORDS); cb.iconst_0(); cb.laload(); cb.lstore(10);
      try {
        HANDLER.lower(operation(reps), continuation, method(cg, cb, true, true, 0), ctx);
      } catch (Codegen.Failure failure) { throw new IllegalStateException(failure); }
    };
    Method build = Codegen.class.getDeclaredMethod("buildClass", ClassBuilder.class);
    build.setAccessible(true);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.ofInternalName(Codegen.classNameOf("continuation-test", module)), clb -> {
          try { build.invoke(cg, clb); }
          catch (IllegalAccessException | InvocationTargetException failed) {
            throw new IllegalStateException(failed);
          }
        });
    ProbeLoader loader = new ProbeLoader();
    Class<?> generated = loader.define(bytes);
    var errors = ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(
        ClassHierarchyResolver.ofClassLoading(loader))).verify(bytes);
    check("classfile verifies " + module + " " + errors, errors.isEmpty());
    List<InvokeInstruction> calls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream())
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast)
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/ContinuationOps"))
        .toList();
    check("one exact control0 helper call", calls.size() == 1
        && calls.getFirst().opcode() == Opcode.INVOKESTATIC
        && calls.getFirst().method().name().stringValue().equals("control0")
        && calls.getFirst().method().type().stringValue()
            .equals("(Lghcjvm/rts/Fiber;Lghcjvm/rts/PromptTag;Ljava/lang/Object;)I"));
    return (Code) generated.getConstructor(Info[].class, Object[].class, Info[].class)
        .newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() { super(ContinuationEmitCheck.class.getClassLoader()); }
    Class<?> define(byte[] bytes) { return defineClass(null, bytes, 0, bytes.length); }
  }

  private static final class StoreHandler extends Code {
    private final Object result = new Object();
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "emitted-control-handler", 0, 1, 2, 0, 0);
    private Pap continuation;
    private int calls;
    @Override public int run(int label, Fiber f) {
      check("handler receives real two-formal Pap", f.r[0] instanceof Pap pap && pap.arityLeft == 2);
      continuation = (Pap) f.r[0]; calls++;
      f.clearResultBank(); f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return entry; }
  }

  /** An existing caller receiver for a tail operation, not an inserted delimiter. */
  private static final class TailReceiver extends Code {
    private final Info frame;
    private int calls;
    TailReceiver(List<Rep> reps) {
      frame = Info.block(this, 0, Abi.RETURN_POINT, "emitted-tail-caller",
          count(reps, false), count(reps, true), 1, 1);
    }
    @Override public int run(int label, Fiber f) {
      f.popR(); Object saved = f.popR(); long word = f.popW(); calls++;
      Object[] result = new Object[frame.wordArgs + frame.refArgs + 2];
      for (int i = 0; i < frame.wordArgs; i++) { result[i] = Long.valueOf(f.w[i]); }
      result[frame.wordArgs] = Long.valueOf(word);
      for (int i = 0; i < frame.refArgs; i++) { result[frame.wordArgs + 1 + i] = f.r[i]; }
      result[result.length - 1] = saved;
      f.clearResultBank(); f.r[0] = result;
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return frame; }
  }

  private static List<StackClone.Frame> stack(Fiber f) {
    try { return StackClone.snapshot(f, 1000).framesTopFirst(); }
    catch (StackClone.CloneFailedException failed) { throw new AssertionError(failed); }
  }

  private static final class Action extends Code {
    private final long[] words;
    private final Object[] refs;
    private final Object outer;
    private final boolean yield;
    private final Info entry = Info.blockWithFormal(this, 0, Abi.FUNCTION,
        "emitted-resume-action", 0, 0, 1, 0, 0);
    private final Info resume = Info.block(this, 1, Abi.RETURN_POINT,
        "emitted-resume-yield", 0, 0, 0, 0);
    private int calls;
    Action(long[] words, Object[] refs, Object outer, boolean yield) {
      this.words = words.clone(); this.refs = refs.clone(); this.outer = outer; this.yield = yield;
    }
    @Override public int run(int label, Fiber f) {
      List<StackClone.Frame> frames = stack(f);
      StackClone.Frame receiver = frames.getFirst();
      check("only captured receiver above invoker Stop", frames.size() == 2
          && receiver.info().kind == Abi.RETURN_POINT && frames.get(1).info().kind == Abi.STOP);
      check("full bundle and both caller banks were captured", receiver.info().wordArgs == words.length
          && receiver.info().refArgs == refs.length && receiver.words().length == 1
          && receiver.words()[0] == SENTINEL && receiver.refs().length == 1
          && receiver.refs()[0] == outer);
      check("no phantom/stale action reference lanes", Arrays.stream(f.r).allMatch(value -> value == null));
      if (label == 0) {
        calls++;
        if (yield) { f.next = resume; return Abi.YIELD; }
      }
      Arrays.fill(f.w, 0L); f.clearResultBank();
      System.arraycopy(words, 0, f.w, 0, words.length);
      System.arraycopy(refs, 0, f.r, 0, refs.length);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return label == 0 ? entry : resume; }
  }

  private static final class Invoke extends Code {
    private final Pap continuation;
    private final Info action;
    private final Info entry = Info.block(this, 0, Abi.FUNCTION, "emitted-invoke", 0, 0, 0, 0);
    Invoke(Pap continuation, Info action) { this.continuation = continuation; this.action = action; }
    @Override public int run(int label, Fiber f) {
      if (!f.reserve(0, 1)) { return f.reserveFailed(); }
      f.pushInfo(ApplyFrame.voidFrame());
      return Apply.applyRef(f, continuation, action);
    }
    @Override public Info info(int label) { return entry; }
  }

  private static void execution(List<Rep> reps, boolean tail) throws Exception {
    Code generated = emit(reps, tail, null);
    PromptTag tag = PromptTag.fresh();
    StoreHandler handler = new StoreHandler();
    Object outer = new Object();
    TailReceiver caller = new TailReceiver(reps);
    Fiber f = new Fiber(10_000, 1000, true);
    f.pushInfo(Stop.frame(0, 1));
    f.pushR(tag); f.pushInfo(PromptFrame.frame());
    if (tail) { f.pushW(SENTINEL); f.pushR(outer); f.pushInfo(caller.frame); }
    f.r[0] = tag; f.r[1] = handler.entry; f.r[2] = outer; f.w[0] = SENTINEL;
    f.next = generated.info(0);
    int aborted = Dispatcher.run(f);
    check("emitted abort returns handler result: " + f.faultMessage(), aborted == Abi.DONE
        && f.r[0] == handler.result && handler.calls == 1 && caller.calls == 0
        && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0);
    for (int invocation = 0; invocation < 2; invocation++) {
      long raw = invocation == 0 ? Long.MIN_VALUE : 0x7ff8000000000123L;
      long[] words = reps.equals(MIXED) ? new long[] {-73L - invocation, raw}
          : reps.equals(VECTOR) ? new long[] {invocation == 0 ? 0x80000000L : 0x7fc00123L}
          : new long[0];
      Object payload = reps.equals(VECTOR)
          ? VecCarrier.of(VecCarrier.Kind.F64x2, new long[] {raw, invocation + 3L}) : new Object();
      Object[] refs = count(reps, true) == 0 ? new Object[0] : new Object[] {payload};
      Action action = new Action(words, refs, outer, invocation == 1);
      Fiber resumed = new Fiber(10_000, 1000, true);
      resumed.pushInfo(Stop.frame(0, 1));
      resumed.next = new Invoke(handler.continuation, action.entry).entry;
      resumed.yieldToScheduler = true;
      if (invocation == 1) {
        check("actual supplied action yields", Dispatcher.run(resumed) == Abi.YIELD
            && resumed.yields == 1 && action.calls == 1);
      }
      int status = Dispatcher.run(resumed);
      check("actual Pap resumption completes: " + resumed.faultMessage(), status == Abi.DONE
          && action.calls == 1 && resumed.stackDepthWords() == 0 && resumed.stackDepthRefs() == 0);
      check("receiver returns individual observations", resumed.r[0] instanceof Object[]);
      Object[] result = (Object[]) resumed.r[0];
      check("no phantom result lanes", result.length == words.length + refs.length + 2);
      for (int i = 0; i < words.length; i++) {
        check("each word/raw FP lane survives", result[i] instanceof Long value && value.longValue() == words[i]);
      }
      check("caller word survives", result[words.length] instanceof Long value && value.longValue() == SENTINEL);
      for (int i = 0; i < refs.length; i++) {
        check("each reference/vector lane retains identity", result[words.length + 1 + i] == refs[i]);
      }
      check("caller reference survives", result[result.length - 1] == outer);
    }
    check("multi-shot caller frame reused without original execution", !tail || caller.calls == 2);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) { throw new IllegalArgumentException("usage: ContinuationEmitCheck"); }
    guards();
    for (List<Rep> reps : List.of(VOID, LIFTED, MIXED, VECTOR)) {
      execution(reps, true); execution(reps, false);
    }
    System.out.println("ContinuationEmitCheck PASS " + checks);
  }
}
