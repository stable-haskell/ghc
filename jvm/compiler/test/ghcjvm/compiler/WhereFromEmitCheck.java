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
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.IpeOps;
import ghcjvm.rts.IpeRegistry;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.StackClone;
import ghcjvm.rts.StackDecodeItbl;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.TypeCheckInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Family contract, Spec mirror, handler bytecode, and execution checks for
 * the {@code whereFrom#} slice.
 *
 * <p>The Spec shape below is a LOCAL mirror only: this slice registers
 * nothing in {@code Primops} (integrator-owned). Execution legs reuse the
 * {@code IpeCheck} frame-snapshot key recipe plus reflective test-only
 * heap-info attachment (production wiring is Linker-owned); provenance
 * vectors are explicit synthetic fiction.
 */
public final class WhereFromEmitCheck {
  private static final Ident CLOSURE = localIdent("closure", 0);
  private static final Ident OUT = localIdent("out", 1);
  private static final Ident STATE = localIdent("state", 2);
  private static final WhereFromFamily FAMILY = new WhereFromFamily();
  private static int checks;

  private WhereFromEmitCheck() {}

  private static void require(boolean ok, String why) {
    if (!ok) throw new AssertionError(why);
    checks++;
  }

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static OpE operation() {
    List<Arg> args = List.of(new VarArg(CLOSURE), new VarArg(OUT), new VarArg(STATE));
    return new OpE(new Op("primop", "whereFrom#", null, null, null, null, null),
        args, List.of(Rep.INT), null);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("wherefrom-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg, java.lang.classfile.CodeBuilder cb,
      boolean closureRef, boolean outRef) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.locals.put(CLOSURE.key(), new Codegen.Local(2, closureRef));
    m.locals.put(OUT.key(), new Codegen.Local(3, outRef));
    m.zeroWidth.add(STATE.key());
    m.next = 4;
    return m;
  }

  private static void familyContract() {
    require(FAMILY.id().equals("wherefrom"), "family identity");
    require(FAMILY.handlers().keySet().equals(Set.of("whereFrom#"))
        && FAMILY.codegenOwned().equals(Set.of("whereFrom#"))
        && FAMILY.controlEffects().isEmpty(), "handler ownership, no control effect");
    require(FAMILY.emitters().keySet().equals(Set.of("whereFrom#")), "emitter inventory");
    try {
      FAMILY.emitters().get("whereFrom#").emit(null, new int[0], new int[0]);
      throw new AssertionError("whereFrom# ordinary emitter accepted");
    } catch (IllegalStateException expected) {
      require(expected.getMessage().contains("must be emitted by Codegen"), "refusal reason");
    }
  }

  /**
   * Local Spec mirror of the exact integrator row (now registered): {@code
   * (3, 2, [LIFTED, ADDR, VOID], [VOID, INT])} — 2 REF args plus VOID,
   * result 1 word. The registered row must match the mirror exactly.
   */
  private static void specMirror() {
    Primops.Spec mirror = new Primops.Spec(3, 2,
        List.of(Rep.LIFTED, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.INT),
        FAMILY.emitters().get("whereFrom#"));
    require(mirror.arity() == 3 && mirror.results() == 2, "mirror arity/results");
    require(mirror.argSlots() == 2 && mirror.resultSlots() == 1, "mirror slot counts");
    require(mirror.argIsRef(0) && mirror.argIsRef(1) && !mirror.argIsRef(2),
        "mirror arg lanes 2xREF+VOID");
    require(!mirror.resultIsRef(0) && !mirror.resultIsRef(1), "mirror result lanes VOID+word");
    require(Primops.supported("whereFrom#"), "integrator-owned Spec registered");
    Primops.Spec reg = Primops.spec("whereFrom#");
    require(reg.arity() == 3 && reg.results() == 2
        && reg.argSlots() == mirror.argSlots() && reg.resultSlots() == mirror.resultSlots()
        && reg.argIsRef(0) && reg.argIsRef(1) && !reg.argIsRef(2)
        && !reg.resultIsRef(0) && !reg.resultIsRef(1),
        "registered row matches mirror exactly");
  }

  private static void rejectedShapes() throws Exception {
    Handler handler = FAMILY.handlers().get("whereFrom#");
    Codegen cg = codegen("WhereFromShape");
    CodegenCtx ctx = context(cg);
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, false, true), ctx);
      throw new AssertionError("word-lane closure accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference local"),
          "word-lane closure refusal: " + expected.getMessage());
    }
    try {
      handler.lower(operation(), new Codegen.Tail(), method(cg, null, true, false), ctx);
      throw new AssertionError("word-lane out buffer accepted");
    } catch (Codegen.Failure expected) {
      require(expected.getMessage().contains("reference local"),
          "word-lane out refusal: " + expected.getMessage());
    }
  }

  private static byte[] emit() throws Exception {
    Codegen cg = codegen("WhereFromEmit");
    CodegenCtx ctx = context(cg);
    OpE op = operation();
    MethodTypeDesc descriptor = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
        ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WhereFromHandlerProbe"),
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
    List<InvokeInstruction> whereFrom = calls.stream()
        .filter(call -> call.method().owner().asInternalName().equals("ghcjvm/rts/WhereFromOps")
            && call.method().name().stringValue().equals("whereFrom"))
        .toList();
    require(whereFrom.size() == 1, "one WhereFromOps.whereFrom call");
    InvokeInstruction call = whereFrom.get(0);
    require(call.opcode() == Opcode.INVOKESTATIC
        && call.typeSymbol().equals(MethodTypeDesc.of(ConstantDescs.CD_int,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Addr"))),
        "whereFrom exact static descriptor");
    int callIndex = code.indexOf(call);
    List<Integer> loaded = code.subList(0, callIndex).stream()
        .filter(LoadInstruction.class::isInstance).map(LoadInstruction.class::cast)
        .map(LoadInstruction::slot).toList();
    require(loaded.equals(List.of(1, 2, 3)), "whereFrom exact load order");
    require(code.subList(0, callIndex).stream()
        .filter(TypeCheckInstruction.class::isInstance).map(TypeCheckInstruction.class::cast)
        .anyMatch(cast -> cast.opcode() == Opcode.CHECKCAST
            && cast.type().asSymbol().equals(ClassDesc.of("ghcjvm.rts.Addr"))),
        "out lane checkcast to Addr");
    // Straight-line shape: exactly one FAULT branch, no YIELD arm, no
    // f.next install, no park/reserve.
    long branches = code.stream().filter(i -> i.opcode() == Opcode.IF_ICMPNE).count();
    require(branches == 1, "single FAULT dispatch branch");
    long returns = code.stream().filter(i -> i.opcode() == Opcode.IRETURN).count();
    require(returns == 2, "FAULT plus tail-RETURN exits");
    require(code.stream().noneMatch(i -> i.opcode() == Opcode.PUTFIELD), "no f.next install");
    require(calls.stream().noneMatch(i -> {
      String name = i.method().name().stringValue();
      return name.equals("park") || name.equals("reserve") || name.equals("reserveFailed");
    }), "no bounce/park/reserve calls");
  }

  private static Addr[] keyPair(Info frameInfo) throws Throwable {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    if (!f.reserve(frameInfo.wordSlots, frameInfo.refSlots + 1)) {
      throw new AssertionError("reserve failed for " + frameInfo.name);
    }
    for (int i = 0; i < frameInfo.wordSlots; i++) {
      f.pushW(0x1000L + i);
    }
    for (int i = 0; i < frameInfo.refSlots; i++) {
      f.pushR(new Object());
    }
    f.pushInfo(frameInfo);
    StackClone.Snapshot snap = StackClone.snapshot(f);
    StackClone.Segment seg = snap.segment(0);
    Fiber rf = new Fiber(Abi.DEFAULT_FUEL, 1 << 20, true);
    rf.pushInfo(Stop.frame(0, 1));
    StackDecodeItbl.getInfoTableAddrs(rf, seg, 0);
    return new Addr[] {(Addr) rf.r[0], (Addr) rf.r[1]};
  }

  /** Test-only synthetic heap-info binding (production wiring is Linker-owned). */
  private static Con conFor(Addr structAddr, Addr keyAddr) throws Exception {
    Info info = Info.constructor("Probe", 1, new byte[] {Abi.REP_INT});
    Method attach = Info.class.getDeclaredMethod("attachHeapInfo", Info.HeapInfo.class);
    attach.setAccessible(true);
    attach.invoke(info, new Info.HeapInfo(
        structAddr, keyAddr, Info.constrNativeType(0, 1), 0, 0, 1, new int[] {8}));
    return Con.make(info, new long[] {7L}, new Object[0]);
  }

  private static byte[] snapBytes(NativeSegment seg) {
    byte[] out = new byte[(int) seg.byteSize()];
    for (int i = 0; i < out.length; i++) {
      out[i] = seg.getByte(i);
    }
    return out;
  }

  private static void execution() throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(emit(), true);
    MethodHandle run = lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class));
    Addr[] hitPair = keyPair(Stop.frame(20, 1));
    Addr[] missPair = keyPair(Stop.frame(21, 1));
    require(StackDecodeItbl.lookupImageByKey(hitPair[1]) != null, "emit hit key resolves");
    require(StackDecodeItbl.lookupImageByKey(missPair[1]) != null, "emit miss key resolves");
    IpeRegistry.publish(hitPair[1], "syn-emit-table", "SynEmit", "syn-emit-probe",
        "syn-unit-emit", "Syn.Mod.Emit", "synthetic/Emit.hs", "3:3-4:4", 0x0E7717);
    Con hitProbe = conFor(hitPair[0], hitPair[1]);
    Con missProbe = conFor(missPair[0], missPair[1]);
    // Hit: RETURN, flag delivered to f.w[0], buffer filled.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapBytes(out);
      Fiber fiber = new Fiber(64, 64, false);
      int status = (int) run.invokeExact(new Object(), fiber, (Object) hitProbe, (Object) out.addr(0));
      require(status == Abi.RETURN, "emit hit status");
      require(fiber.w[0] == 1, "emit hit flag delivered");
      require(!Arrays.equals(before, snapBytes(out)), "emit hit buffer filled");
    }
    // Miss: RETURN, flag 0, buffer untouched.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      out.fill(0, IpeOps.ENT_BYTES, (byte) 0x5A);
      byte[] before = snapBytes(out);
      Fiber fiber = new Fiber(64, 64, false);
      int status =
          (int) run.invokeExact(new Object(), fiber, (Object) missProbe, (Object) out.addr(0));
      require(status == Abi.RETURN, "emit miss status");
      require(fiber.w[0] == 0, "emit miss flag delivered");
      require(Arrays.equals(before, snapBytes(out)), "emit miss buffer untouched");
    }
    // Refusals: constructor without heap info, and a thunk carrier.
    try (NativeSegment out = new NativeSegment(IpeOps.ENT_BYTES)) {
      Addr outBuf = out.addr(0);
      Fiber bare = new Fiber(64, 64, false);
      Con noHeap = Con.make(
          Info.constructor("Probe", 1, new byte[] {Abi.REP_INT}), new long[] {7L}, new Object[0]);
      int bareStatus = (int) run.invokeExact(new Object(), bare, (Object) noHeap, (Object) outBuf);
      require(bareStatus == Abi.FAULT
          && bare.faultMessage() != null && bare.faultMessage().contains("REFUSED"),
          "emit no-heapinfo refusal");
      Fiber thunkFiber = new Fiber(64, 64, false);
      int thunkStatus = (int) run.invokeExact(
          new Object(), thunkFiber, (Object) Thunk.linkHolder(), (Object) outBuf);
      require(thunkStatus == Abi.FAULT
          && thunkFiber.faultMessage() != null && thunkFiber.faultMessage().contains("REFUSED"),
          "emit thunk refusal");
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: WhereFromEmitCheck");
    }
    familyContract();
    specMirror();
    rejectedShapes();
    handlerBytecode();
    execution();
    System.out.println("WhereFromEmitCheck: " + checks + " checks passed");
  }
}
