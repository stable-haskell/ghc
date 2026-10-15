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
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.NandResume;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** Local family, handler bytecode, and bank-seeding checks for the NAND slice. */
public final class NandEmitCheck {
  private static final Ident CARRIER = localIdent("carrier", 0);
  private static final Ident INDEX = localIdent("index", 1);
  private static final Ident OPERAND = localIdent("operand", 2);
  private static final Ident STATE = localIdent("state", 3);
  private static final NandFamily FAMILY = new NandFamily();
  private static int checks;

  private NandEmitCheck() {}

  private static void require(boolean ok, String why) {
    if (!ok) throw new AssertionError(why);
    checks++;
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation(boolean array, List<Arg> args, List<Rep> results) {
    return new OpE(new Op("primop", array ? "fetchNandIntArray#" : "fetchNandWordAddr#",
        null, null, null, null, null), args, results, null);
  }

  private static List<Arg> args(boolean array) {
    return array
        ? List.of(new VarArg(CARRIER), new VarArg(INDEX), new VarArg(OPERAND), new VarArg(STATE))
        : List.of(new VarArg(CARRIER), new VarArg(OPERAND), new VarArg(STATE));
  }

  private static List<Rep> result(boolean array) {
    return array ? List.of(Rep.INT) : List.of(Rep.WORD);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("nand-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, java.lang.classfile.CodeBuilder cb,
      boolean array, boolean carrierRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(CARRIER.key(), new Codegen.Local(2, carrierRef));
    if (array) {
      m.locals.put(INDEX.key(), new Codegen.Local(3, false));
      m.locals.put(OPERAND.key(), new Codegen.Local(5, false));
    } else {
      m.locals.put(OPERAND.key(), new Codegen.Local(5, false));
    }
    m.zeroWidth.add(STATE.key());
    m.next = 7;
    return m;
  }

  private static void familyContract() {
    Set<String> names = Set.of("fetchNandWordAddr#", "fetchNandIntArray#");
    require(FAMILY.id().equals("nand"), "family identity");
    require(FAMILY.handlers().keySet().equals(names)
        && FAMILY.codegenOwned().equals(names)
        && FAMILY.controlEffects().isEmpty(), "handler ownership/effects");
    require(FAMILY.emitters().keySet().equals(names), "ordinary emitter inventory");
    require(result(false).equals(List.of(Rep.WORD)) && result(true).equals(List.of(Rep.INT)),
        "JSTG resultReps contains only non-void result lanes");
    for (String name : names) {
      try {
        FAMILY.emitters().get(name).emit(null, new int[0], new int[0]);
        throw new AssertionError(name + " ordinary emitter accepted");
      } catch (IllegalStateException expected) {
        require(expected.getMessage().contains("must be emitted by Codegen"),
            name + " refusal reason");
      }
    }
    require(NandResume.addrFrame().kind == Abi.RETURN_POINT
        && NandResume.addrFrame().wordArgs == 3 && NandResume.addrFrame().refArgs == 1,
        "Addr resume ABI");
    require(NandResume.arrayFrame().kind == Abi.RETURN_POINT
        && NandResume.arrayFrame().wordArgs == 3 && NandResume.arrayFrame().refArgs == 1,
        "array resume ABI");
  }

  private static void rejectedShapes() throws Exception {
    Handler addr = FAMILY.handlers().get("fetchNandWordAddr#");
    for (boolean array : List.of(false, true)) {
      Handler handler = FAMILY.handlers().get(array
          ? "fetchNandIntArray#" : "fetchNandWordAddr#");
      Codegen cg = codegen("NandShape" + array);
      CodegenCtx ctx = context(cg);
      List<Arg> good = args(array);
      try {
        handler.lower(operation(array, good.subList(0, good.size() - 1), result(array)),
            new Codegen.Tail(), method(cg, null, array, true), ctx);
        throw new AssertionError("short argument list accepted");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("invalid argument or result shape"),
            "wrong arity refusal: " + expected.getMessage());
      }
      try {
        handler.lower(operation(array, good, List.of(Rep.VOID)), new Codegen.Tail(),
            method(cg, null, array, true), ctx);
        throw new AssertionError("wrong result shape accepted");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("invalid argument or result shape"),
            "wrong result refusal: " + expected.getMessage());
      }
      try {
        handler.lower(operation(array, good,
            array ? List.of(Rep.VOID, Rep.INT) : List.of(Rep.VOID, Rep.WORD)),
            new Codegen.Tail(), method(cg, null, array, true), ctx);
        throw new AssertionError("logical State# result leaked into JSTG resultReps");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("invalid argument or result shape"),
            "void result lane refusal: " + expected.getMessage());
      }
      try {
        handler.lower(operation(array, good, result(array)), new Codegen.Tail(),
            method(cg, null, array, false), ctx);
        throw new AssertionError("word-lane carrier accepted");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("reference-lane carrier"),
            "wrong carrier refusal: " + expected.getMessage());
      }
      Codegen.Method stateLocal = method(cg, null, array, true);
      stateLocal.locals.put(STATE.key(), new Codegen.Local(9, false));
      try {
        handler.lower(operation(array, good, result(array)), new Codegen.Tail(), stateLocal, ctx);
        throw new AssertionError("slotted State# accepted");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("zero-width State#"),
            "slotted State# refusal: " + expected.getMessage());
      }
      Codegen.Method unboundState = method(cg, null, array, true);
      unboundState.zeroWidth.remove(STATE.key());
      try {
        handler.lower(operation(array, good, result(array)), new Codegen.Tail(), unboundState, ctx);
        throw new AssertionError("unbound local State# accepted");
      } catch (Codegen.Failure expected) {
        require(expected.getMessage().contains("zero-width State#"),
            "unbound State# refusal: " + expected.getMessage());
      }
    }
  }

  private static byte[] emit(boolean array) throws Exception {
    Codegen cg = codegen(array ? "NandArray" : "NandAddr");
    CodegenCtx ctx = context(cg);
    List<Arg> arguments = args(array);
    OpE op = operation(array, arguments, result(array));
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_long,
        ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.NandHandlerProbe" + (array ? "Array" : "Addr")),
        clb -> clb.withMethodBody("run", descriptor, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              try {
                FAMILY.handlers().get(op.op().name()).lower(op, new Codegen.Tail(),
                    method(cg, cb, array, true), ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "handler bytecode verifies " + array + ": " + errors);
    return bytes;
  }

  private static List<Instruction> instructions(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(Instruction.class::isInstance).map(Instruction.class::cast).toList();
  }

  private static void handlerBytecode(boolean array) throws Throwable {
    String suffix = array ? "array" : "addr";
    byte[] bytes = emit(array);
    List<Instruction> instructions = instructions(bytes);
    List<InvokeInstruction> calls = instructions.stream()
        .filter(InvokeInstruction.class::isInstance).map(InvokeInstruction.class::cast).toList();
    require(calls.stream().filter(call -> call.method().name().stringValue()
        .equals("clearResultBank")).count() == 1, suffix + " clears stale result references");
    require(calls.stream().filter(call -> call.method().owner().asInternalName()
        .equals("ghcjvm/rts/NandResume")
        && call.method().name().stringValue().equals(array ? "arrayFrame" : "addrFrame")).count()
        == 1, suffix + " installs its resume descriptor once");
    require(instructions.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast)
        .filter(field -> field.opcode() == Opcode.PUTFIELD
            && field.field().name().stringValue().equals("next")).count() == 1,
        suffix + " stores next continuation once");
    require(calls.stream().noneMatch(call -> call.method().owner().asInternalName()
        .equals("ghcjvm/rts/AtomicNandOps")), suffix + " does no CX in generated caller");

    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class,
            long.class, long.class));
    Fiber fiber = new Fiber(64, 64, true);
    Object carrier = new Object();
    Object stale = new Object();
    fiber.r[0] = stale;
    fiber.r[1] = stale;
    fiber.w[0] = -99;
    fiber.w[1] = -99;
    fiber.w[2] = -99;
    long index = array ? 7 : 0;
    long operand = 0xA0B1C2D3E4F50617L;
    int status = (int) run.invokeExact(new Object(), fiber, carrier, index, operand);
    Info expected = array ? NandResume.arrayFrame() : NandResume.addrFrame();
    require(status == Abi.CONTINUE && fiber.next == expected, suffix + " enters resume");
    require(fiber.r[0] == carrier && fiber.r[1] == null
        && expected.refArgs == 1, suffix + " seeds exact reference extent");
    require(fiber.w[0] == operand && fiber.w[1] == index && fiber.w[2] == 0,
        suffix + " seeds operand/index/initial witness");
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: NandEmitCheck");
    }
    familyContract();
    handlerBytecode(false);
    handlerBytecode(true);
    rejectedShapes();
    System.out.println("NandEmitCheck: " + checks + " checks passed");
  }
}
