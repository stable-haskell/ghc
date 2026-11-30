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
import ghcjvm.rts.AnnotateStackFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Pap;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeDynamicInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Family contract, handler bytecode, and execution checks for the annotateStack# slice. */
public final class AnnotateStackEmitCheck {
  private static final Ident ANNOTATION = localIdent("annotation", 0);
  private static final Ident ACTION = localIdent("action", 1);
  private static final Ident STATE = localIdent("state", 2);
  private static final AnnotateStackFamily FAMILY = new AnnotateStackFamily();
  private static int checks;

  private AnnotateStackEmitCheck() {}

  private static void require(boolean ok, String why) {
    if (!ok) throw new AssertionError(why);
    checks++;
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation() {
    return operation(List.of(Rep.LIFTED));
  }

  private static OpE operation(List<Rep> results) {
    List<Arg> args = List.of(new VarArg(ANNOTATION), new VarArg(ACTION), new VarArg(STATE));
    return new OpE(new Op("primop", "annotateStack#", null, null, null, null, null),
        args, results, null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("annotatestack-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, java.lang.classfile.CodeBuilder cb,
      boolean annotationRef, boolean actionRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(ANNOTATION.key(), new Codegen.Local(2, annotationRef));
    m.locals.put(ACTION.key(), new Codegen.Local(3, actionRef));
    m.zeroWidth.add(STATE.key());
    m.next = 4;
    return m;
  }

  /** Minimal action body for probe execution (formal 1, void only). */
  private static final class ProbeAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "probeAction", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = "probe-result";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Probe action that also plants a stale upper ref lane. */
  private static final class StaleAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "staleAction", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = "stale-r0";
      f.r[1] = "stale-r1";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void familyContract() {
    require(FAMILY.id().equals("annotatestack"), "family identity");
    require(FAMILY.handlers().keySet().equals(Set.of("annotateStack#"))
        && FAMILY.codegenOwned().equals(Set.of("annotateStack#"))
        && FAMILY.controlEffects().equals(Set.of("annotateStack#")), "handler ownership/effects");
    require(FAMILY.emitters().keySet().equals(Set.of("annotateStack#")), "ordinary emitter inventory");
    try {
      FAMILY.emitters().get("annotateStack#").emit(null, new int[0], new int[0]);
      throw new AssertionError("annotateStack# ordinary emitter accepted");
    } catch (IllegalStateException expected) {
      require(expected.getMessage().contains("must be emitted by Codegen"), "refusal reason");
    }
    Info frame = AnnotateStackFrame.frame();
    require(frame.kind == Abi.RETURN_POINT && "<annotate>".equals(frame.name), "frame identity");
    require(frame.wordArgs == 0 && frame.refArgs == 0, "void site forwards 0W/0R");
    require(frame.wordSlots == 0 && frame.refSlots == 1, "frame slots");
    Info site = AnnotateStackFrame.frameFor(1, 1);
    require(site.code == frame.code && site.wordArgs == 1 && site.refArgs == 1
        && site.wordSlots == 0 && site.refSlots == 1, "per-site geometry shares code/slots");
    require(AnnotateStackFrame.isFrame(site) && AnnotateStackFrame.isFrame(frame),
        "per-site discriminator");
  }

  private static void rejectedShapes() throws Exception {
    Handler handler = FAMILY.handlers().get("annotateStack#");
    Codegen cg = codegen("AnnotateStackShape");
    CodegenCtx ctx = context(cg);
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, false, true), ctx);
      throw new AssertionError("word-lane annotation accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference-lane annotation and action locals"),
          "word-lane annotation refusal: " + expected.getMessage());
    }
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, true, false), ctx);
      throw new AssertionError("word-lane action accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference-lane annotation and action locals"),
          "word-lane action refusal: " + expected.getMessage());
    }
    List<Rep> tooMany = new ArrayList<>();
    for (int i = 0; i <= Abi.REGISTER_CAPACITY; i++) {
      tooMany.add(Rep.LIFTED);
    }
    try {
      handler.lower(operation(tooMany), new Codegen.Tail(), method(cg, null, true, true), ctx);
      throw new AssertionError("oversize result geometry accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("out of range"),
          "oversize geometry refusal: " + expected.getMessage());
    }
  }

  private static byte[] emit(OpE op) throws Exception {
    Codegen cg = codegen("AnnotateStackEmit");
    CodegenCtx ctx = context(cg);
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.AnnotateStackHandlerProbe"),
        clb -> clb.withMethodBody("run", descriptor, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              try {
                FAMILY.handlers().get(op.op().name()).lower(op, new Codegen.Tail(),
                    method(cg, cb, true, true), ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "handler bytecode verifies: " + errors);
    return bytes;
  }

  private static List<Instruction> instructions(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
  }

  /** Integer constants (ldc and intrinsic forms) strictly before {@code endIndex}. */
  private static List<Integer> intConstantsBefore(List<Instruction> code, int endIndex) {
    List<Integer> out = new ArrayList<>();
    for (Instruction ins : code.subList(0, endIndex)) {
      if (ins instanceof ConstantInstruction ci && ci.constantValue() instanceof Integer i) {
        out.add(i);
      }
    }
    return out;
  }

  private static InvokeInstruction pushCall(List<Instruction> code) {
    List<InvokeInstruction> calls = code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast).toList();
    List<InvokeInstruction> pushes = calls.stream()
        .filter(call -> call.method().owner().asInternalName()
                .equals("ghcjvm/rts/AnnotateStackFrame")
            && call.method().name().stringValue().equals("push"))
        .toList();
    require(pushes.size() == 1, "one AnnotateStackFrame.push call");
    return pushes.get(0);
  }

  private static void pushGeometry(List<Rep> results, int words, int refs) throws Exception {
    List<Instruction> code = instructions(emit(operation(results)));
    InvokeInstruction push = pushCall(code);
    require(push.opcode() == Opcode.INVOKESTATIC
        && push.typeSymbol().equals(MethodTypeDesc.of(ConstantDescs.CD_boolean,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object,
            ConstantDescs.CD_int, ConstantDescs.CD_int)),
        "push exact static descriptor");
    int pushIndex = code.indexOf(push);
    List<Integer> loaded = code.subList(0, pushIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    require(loaded.equals(List.of(1, 2)), "push exact load order");
    require(intConstantsBefore(code, pushIndex).equals(List.of(words, refs)),
        "push exact site geometry " + words + "W/" + refs + "R");
  }

  private static void handlerBytecode() throws Exception {
    // Exact per-site geometry from the operation's result lanes: one word
    // register per non-void non-reference lane, one reference register per
    // non-void reference lane, zero width per void lane.
    pushGeometry(List.of(Rep.LIFTED), 0, 1);
    pushGeometry(List.of(Rep.INT, Rep.WORD, Rep.LIFTED, Rep.UNLIFTED), 2, 2);
    pushGeometry(List.of(), 0, 0);
    pushGeometry(List.of(Rep.VOID, Rep.LIFTED), 0, 1);
    List<Instruction> code = instructions(emit(operation()));
    List<InvokeInstruction> calls = code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast).toList();
    int pushIndex = code.indexOf(pushCall(code));
    // Regression (darwin-5 job-0085): Codegen.enterNullary emits the
    // ADR-0012 §1a invokedynamic site bootstrapped by ApplyBootstrap
    // (same (Fiber, Object)->int shape as the legacy Apply.applyVoid);
    // generated code no longer names Apply directly.
    List<InvokeDynamicInstruction> enters = code.stream()
        .filter(InvokeDynamicInstruction.class::isInstance)
        .map(InvokeDynamicInstruction.class::cast)
        .filter(indy -> indy.bootstrapMethod() != null
            && indy.bootstrapMethod().owner().equals(ClassDesc.of("ghcjvm.rts.ApplyBootstrap"))
            && indy.bootstrapMethod().methodName().equals("bootstrapVoid")
            && indy.name().stringValue().equals("applyVoid")
            && indy.type().stringValue().equals(
                MethodTypeDesc.of(ConstantDescs.CD_int, ClassDesc.of("ghcjvm.rts.Fiber"),
                    ConstantDescs.CD_Object).descriptorString()))
        .toList();
    require(enters.size() == 1, "one ApplyBootstrap.bootstrapVoid applyVoid indy call");
    require(code.indexOf(enters.get(0)) > pushIndex, "enter follows push");
    require(calls.stream().noneMatch(call ->
        call.method().owner().asInternalName().equals("ghcjvm/rts/Apply")),
        "no legacy invokestatic Apply call");
    require(calls.stream().anyMatch(call -> call.method().name().stringValue()
        .equals("reserveFailed")), "reserve-failure branch");
    require(code.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast)
        .noneMatch(field -> field.field().name().stringValue().equals("mask")),
        "no mask transition at emit");
    require(calls.stream().noneMatch(call -> {
      String owner = call.method().owner().asInternalName();
      return owner.equals("ghcjvm/rts/CatchFrame") || owner.equals("ghcjvm/rts/MaskFrame")
          || owner.equals("ghcjvm/rts/CatchStmFrame");
    }), "no other frame install");
  }

  private static Fiber checkingFiber(int words, int refs) {
    Fiber fiber = new Fiber(64, 64, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("stop reserve: " + fiber.faultMessage());
    }
    fiber.pushInfo(Stop.frame(words, refs));
    fiber.mask = Abi.MASKED_INTERRUPTIBLE;
    return fiber;
  }

  private static void execution() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(emit(operation()), true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class));
    ProbeAction action = new ProbeAction();
    Object annotation = "probe-annotation";
    Object actionPap = Pap.ofFunction(action.self);
    // Layout: the probe installs the (0,1) site frame for the [LIFTED] probe.
    Fiber laid = checkingFiber(0, 1);
    int status = (int) run.invokeExact(new Object(), laid, annotation, actionPap);
    require(status == Abi.CONTINUE && laid.next == action.self, "probe enters action");
    require(AnnotateStackFrame.isFrame(laid.topInfo()), "probe installs an annotate frame");
    require(laid.topInfo().wordArgs == 0 && laid.topInfo().refArgs == 1,
        "probe installs the site geometry");
    require(laid.mask == Abi.MASKED_INTERRUPTIBLE, "probe leaves mask alone");
    require(laid.stackSummary().contains("<annotate>"), "frame walks: " + laid.stackSummary());
    Info installed = laid.topInfo();
    require(laid.popR() == installed, "slot order info");
    require(laid.popR() == annotation, "slot order annotation");
    require(laid.stackDepthRefs() == 1 && laid.stackDepthWords() == 0, "slots restored");
    // Positive: the emitted site runs the action and forwards the result
    // through the real dispatcher.
    Fiber fiber = checkingFiber(0, 1);
    status = (int) run.invokeExact(new Object(), fiber, annotation, actionPap);
    require(status == Abi.CONTINUE, "second probe enters");
    fiber.w[0] = 0x5A5AL;
    status = Dispatcher.run(fiber);
    require(status == Abi.DONE, "dispatcher completes: " + fiber.faultMessage());
    require("probe-result".equals(fiber.r[0]), "ref result intact");
    require(fiber.w[0] == 0x5A5AL, "word result intact");
    require(fiber.mask == Abi.MASKED_INTERRUPTIBLE, "dispatcher leaves mask alone");
    require(fiber.stackDepthRefs() == 0 && fiber.stackDepthWords() == 0, "stack drained");
    // Negative: a stale upper lane faults at the emitted site geometry.
    Fiber stale = checkingFiber(0, 1);
    Object stalePap = Pap.ofFunction(new StaleAction().self);
    status = (int) run.invokeExact(new Object(), stale, annotation, stalePap);
    require(status == Abi.CONTINUE, "stale probe enters");
    status = Dispatcher.run(stale);
    require(status == Abi.FAULT, "stale lane faults");
    require(stale.faultMessage() != null
        && stale.faultMessage().contains("reference register 1"), "fault names the lane");
    require(stale.faultMessage() != null && stale.faultMessage().contains("<annotate>"),
        "fault names the frame");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: AnnotateStackEmitCheck");
    }
    familyContract();
    rejectedShapes();
    handlerBytecode();
    execution();
    System.out.println("AnnotateStackEmitCheck: " + checks + " checks passed");
  }
}
