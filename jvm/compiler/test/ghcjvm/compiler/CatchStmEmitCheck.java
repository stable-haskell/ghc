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
import ghcjvm.rts.CatchStmFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Pap;
import ghcjvm.rts.StmTxn;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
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

/** Family contract, handler bytecode, and execution checks for the catchSTM# slice. */
public final class CatchStmEmitCheck {
  private static final Ident ACTION = localIdent("action", 0);
  private static final Ident HANDLER = localIdent("handler", 1);
  private static final Ident STATE = localIdent("state", 2);
  private static final CatchStmFamily FAMILY = new CatchStmFamily();
  private static int checks;

  private CatchStmEmitCheck() {}

  private static void require(boolean ok, String why) {
    if (!ok) throw new AssertionError(why);
    checks++;
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation() {
    List<Arg> args = List.of(new VarArg(ACTION), new VarArg(HANDLER), new VarArg(STATE));
    return new OpE(new Op("primop", "catchSTM#", null, null, null, null, null),
        args, List.of(Rep.LIFTED), null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("catchstm-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, java.lang.classfile.CodeBuilder cb,
      boolean actionRef, boolean handlerRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(ACTION.key(), new Codegen.Local(2, actionRef));
    m.locals.put(HANDLER.key(), new Codegen.Local(3, handlerRef));
    m.zeroWidth.add(STATE.key());
    m.next = 4;
    return m;
  }

  /** Minimal STM action body for probe execution (formal 1, void only). */
  private static final class ProbeAction extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "probeAction", 0, 0, 1, 0, 0);
    int runs;

    @Override
    public int run(int label, Fiber f) {
      runs++;
      f.r[0] = "probe-result";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Minimal handler body for probe execution (formal 2, exception plus void). */
  private static final class ProbeHandler extends Code {
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "probeHandler", 0, 1, 2, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = "probe-handled";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void familyContract() {
    require(FAMILY.id().equals("catchstm"), "family identity");
    require(FAMILY.handlers().keySet().equals(Set.of("catchSTM#"))
        && FAMILY.codegenOwned().equals(Set.of("catchSTM#"))
        && FAMILY.controlEffects().equals(Set.of("catchSTM#")), "handler ownership/effects");
    require(FAMILY.emitters().keySet().equals(Set.of("catchSTM#")), "ordinary emitter inventory");
    try {
      FAMILY.emitters().get("catchSTM#").emit(null, new int[0], new int[0]);
      throw new AssertionError("catchSTM# ordinary emitter accepted");
    } catch (IllegalStateException expected) {
      require(expected.getMessage().contains("must be emitted by Codegen"), "refusal reason");
    }
    Info frame = CatchStmFrame.frame();
    require(frame.kind == Abi.RETURN_POINT && "<catchStm>".equals(frame.name), "frame identity");
    require(frame.wordArgs == 0 && frame.refArgs == 1, "frame forwards 0W/1R");
    require(frame.wordSlots == 0 && frame.refSlots == 3, "frame slots");
  }

  private static void rejectedShapes() throws Exception {
    Handler handler = FAMILY.handlers().get("catchSTM#");
    Codegen cg = codegen("CatchStmShape");
    CodegenCtx ctx = context(cg);
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, false, true), ctx);
      throw new AssertionError("word-lane action accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference-lane action and handler locals"),
          "word-lane action refusal: " + expected.getMessage());
    }
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, true, false), ctx);
      throw new AssertionError("word-lane handler accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference-lane action and handler locals"),
          "word-lane handler refusal: " + expected.getMessage());
    }
  }

  private static byte[] emit() throws Exception {
    Codegen cg = codegen("CatchStmEmit");
    CodegenCtx ctx = context(cg);
    OpE op = operation();
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.CatchStmHandlerProbe"),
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

  private static void handlerBytecode() throws Exception {
    List<Instruction> code = instructions(emit());
    List<InvokeInstruction> calls = code.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast).toList();
    List<InvokeInstruction> pushes = calls.stream()
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/CatchStmFrame")
            && call.method().name().stringValue().equals("push"))
        .toList();
    require(pushes.size() == 1, "one CatchStmFrame.push call");
    InvokeInstruction push = pushes.get(0);
    require(push.opcode() == Opcode.INVOKESTATIC
        && push.typeSymbol().equals(MethodTypeDesc.of(ConstantDescs.CD_boolean,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_Object)),
        "push exact static descriptor");
    int pushIndex = code.indexOf(push);
    List<Integer> loaded = code.subList(0, pushIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    require(loaded.equals(List.of(1, 2, 3)), "push exact load order");
    // ADR 0012 §1a: unknown generic application leaves Codegen as
    // invokedynamic bootstrapped by ApplyBootstrap (same (Fiber, Object)->int
    // shape as Apply.applyVoid); generated code no longer names Apply directly.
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
      return owner.equals("ghcjvm/rts/CatchFrame") || owner.equals("ghcjvm/rts/MaskFrame");
    }), "no catch/mask frame install");
  }

  private static void execution() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(emit(), true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class));
    Fiber fiber = new Fiber(64, 64, false);
    StmTxn parent = new StmTxn(new ArrayList<>());
    fiber.currentTxn = parent;
    fiber.mask = Abi.MASKED_INTERRUPTIBLE;
    ProbeAction action = new ProbeAction();
    ProbeHandler handler = new ProbeHandler();
    Object actionPap = Pap.ofFunction(action.self);
    Object handlerPap = Pap.ofFunction(handler.self);
    int status = (int) run.invokeExact(new Object(), fiber, actionPap, handlerPap);
    require(status == Abi.CONTINUE && fiber.next == action.self, "probe enters action");
    require(fiber.topInfo() == CatchStmFrame.frame(), "probe installs frame");
    StmTxn child = fiber.currentTxn;
    require(child != null && child != parent && child.parent() == parent, "probe installs child");
    require(fiber.mask == Abi.MASKED_INTERRUPTIBLE, "probe leaves mask alone");
    require(fiber.stackSummary().contains("<catchStm>"), "frame walks: " + fiber.stackSummary());
    require(fiber.popR() == CatchStmFrame.frame(), "slot order info");
    require(fiber.popR() == handlerPap, "slot order handler");
    require(fiber.popR() == actionPap, "slot order action");
    require(fiber.popR() == parent, "slot order parent");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: CatchStmEmitCheck");
    }
    familyContract();
    rejectedShapes();
    handlerBytecode();
    execution();
    System.out.println("CatchStmEmitCheck: " + checks + " checks passed");
  }
}
