// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.util.List;
import java.util.Map;
import java.util.Set;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;

/** Verifies exact four-name emitter routing, descriptors, slots, and bytecode. */
public final class NarrowAddrCasFamilyCheck {
  private static int checks;
  private NarrowAddrCasFamilyCheck() {}
  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
  }

  private static MethodHandle stub(String primop, String method, int[] args, int result)
      throws Exception {
    NarrowAddrCasFamily family = new NarrowAddrCasFamily();
    Primops.Emitter emitter = family.emitters().get(primop);
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.NarrowAddrCasStub" + method);
    MethodTypeDesc type = MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long);
    byte[] bytes = ClassFile.of().build(owner, cb -> cb.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          // Relocate every input and poison the original slots to detect bad slot selection.
          code.aload(0); code.astore(6);
          code.lload(1); code.lstore(8);
          code.lload(3); code.lstore(10);
          code.aconst_null(); code.astore(0);
          code.lconst_0(); code.lstore(1);
          code.ldc(0xDEADBEEFCAFEL); code.lstore(3);
          emitter.emit(code, args, new int[] {result});
          code.lload(result); code.lreturn();
        }));
    check("verify-" + primop, ClassFile.of().verify(bytes).isEmpty());
    List<Instruction> code = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(b -> b.elementStream())
        .filter(e -> e instanceof Instruction).map(e -> (Instruction) e).toList();
    List<InvokeInstruction> calls = code.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check("single-call-" + primop, calls.size() == 1);
    InvokeInstruction call = calls.getFirst();
    check("static-helper-" + primop, call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asInternalName().equals("ghcjvm/rts/NarrowAddrCasOps")
        && call.method().name().stringValue().equals(method)
        && call.typeSymbol().equals(MethodTypeDesc.of(CD_long,
            ClassDesc.of("ghcjvm.rts.Addr"), CD_long, CD_long)));
    int callIndex = code.indexOf(call);
    int lastStore = -1;
    for (int i = 0; i < callIndex; i++) {
      if (code.get(i) instanceof java.lang.classfile.instruction.StoreInstruction) lastStore = i;
    }
    List<Integer> loaded = code.subList(lastStore + 1, callIndex).stream()
        .filter(java.lang.classfile.instruction.LoadInstruction.class::isInstance)
        .map(e -> ((java.lang.classfile.instruction.LoadInstruction) e).slot()).toList();
    check("argument-order-" + primop, loaded.equals(List.of(6, 8, 10)));
    List<Integer> stored = code.subList(callIndex + 1, code.size()).stream()
        .filter(java.lang.classfile.instruction.StoreInstruction.class::isInstance)
        .map(e -> ((java.lang.classfile.instruction.StoreInstruction) e).slot()).toList();
    check("result-slot-" + primop, stored.equals(List.of(result)));
    Class<?> hidden = MethodHandles.lookup().defineHiddenClass(bytes, true).lookupClass();
    return MethodHandles.lookup().findStatic(hidden, "run",
        MethodType.methodType(long.class, Object.class, long.class, long.class));
  }

  public static void main(String[] args) throws Throwable {
    NarrowAddrCasFamily family = new NarrowAddrCasFamily();
    Set<String> expected = Set.of("atomicCasWord32Addr#", "atomicCasWord64Addr#",
        "atomicCasWord8Addr#", "atomicCasWord16Addr#");
    check("identity", family.id().equals("narrowaddrcas"));
    check("exact-emitters", family.emitters().keySet().equals(expected));
    check("no-handler-effects", family.handlers().isEmpty() && family.codegenOwned().isEmpty()
        && family.controlEffects().isEmpty());
    check("empty-handlers", family.handlers().equals(Map.of()));
    MethodHandle cas32 = stub("atomicCasWord32Addr#", "casWord32", new int[] {6, 8, 10}, 12);
    MethodHandle cas64 = stub("atomicCasWord64Addr#", "casWord64", new int[] {6, 8, 10}, 12);
    MethodHandle cas8 = stub("atomicCasWord8Addr#", "casWord8", new int[] {6, 8, 10}, 12);
    MethodHandle cas16 = stub("atomicCasWord16Addr#", "casWord16", new int[] {6, 8, 10}, 12);
    try (NativeSegment segment = new NativeSegment(8)) {
      Addr addr = segment.addr(0);
      segment.setByte(0, (byte) 0x78);
      segment.setByte(1, (byte) 0x56);
      segment.setByte(2, (byte) 0x34);
      segment.setByte(3, (byte) 0x92);
      Object address = addr;
      check("emitted-word32-route", (long) cas32.invokeExact(address,
          0x1_92345678L, 0x1_FEDCBA98L) == 0x92345678L);
      check("emitted-word32-store", segment.getByte(0) == (byte) 0x98
          && segment.getByte(3) == (byte) 0xFE);
      segment.segment().set(java.lang.foreign.ValueLayout.JAVA_LONG, 0, 0x1122334455667788L);
      check("emitted-word64-route", (long) cas64.invokeExact(address,
          0x1122334455667788L, 0x8877665544332211L) == 0x1122334455667788L);
      check("emitted-word64-store", segment.segment().get(java.lang.foreign.ValueLayout.JAVA_LONG, 0)
          == 0x8877665544332211L);
      // Mid-span narrow lanes through the emitted stubs (win, loss, truncation).
      segment.setByte(1, (byte) 0xAA);
      Object one = segment.addr(1);
      check("emitted-word8-route",
          (long) cas8.invokeExact(one, 0xAAL, 0x55L) == 0xAAL);
      check("emitted-word8-store", segment.getByte(1) == (byte) 0x55);
      check("emitted-word8-loss",
          (long) cas8.invokeExact(one, 0xAAL, 0xFFL) == 0x55L);
      check("emitted-word8-loss-no-store", segment.getByte(1) == (byte) 0x55);
      segment.setByte(2, (byte) 0x80);
      Object two = segment.addr(2);
      check("emitted-word8-trunc",
          (long) cas8.invokeExact(two, 0x1_80L, 0x1_FFL) == 0x80L
              && segment.getByte(2) == (byte) 0xFF);
      segment.setShort(4, (short) 0xAAAA);
      Object four = segment.addr(4);
      check("emitted-word16-route",
          (long) cas16.invokeExact(four, 0xAAAAL, 0x5555L) == 0xAAAAL);
      check("emitted-word16-store", segment.getShort(4) == (short) 0x5555);
      check("emitted-word16-loss",
          (long) cas16.invokeExact(four, 0xAAAAL, 0x1234L) == 0x5555L);
      check("emitted-word16-loss-no-store", segment.getShort(4) == (short) 0x5555);
      segment.setShort(6, (short) 0x8000);
      Object six = segment.addr(6);
      check("emitted-word16-trunc",
          (long) cas16.invokeExact(six, 0x1_8000L, 0x1_FFFFL) == 0x8000L
              && segment.getShort(6) == (short) 0xFFFF);
    }
    // Envelope-tail positive acceptance through the emitted stubs: valid
    // in-span lanes whose cover reaches into the padded envelope.
    try (NativeSegment tail5 = new NativeSegment(5)) {
      tail5.setByte(4, (byte) 0xA5);
      tail5.setByte(3, (byte) 0x5A);
      Object at4 = tail5.addr(4);
      check("emitted-tail8-witness",
          (long) cas8.invokeExact(at4, 0xA5L, 0x3CL) == 0xA5L);
      check("emitted-tail8-store", tail5.getByte(4) == (byte) 0x3C);
      check("emitted-tail8-neighbor", tail5.getByte(3) == (byte) 0x5A);
      check("emitted-tail8-loss",
          (long) cas8.invokeExact(at4, 0x00L, 0xFFL) == 0x3CL);
      check("emitted-tail8-loss-no-store", tail5.getByte(4) == (byte) 0x3C);
    }
    try (NativeSegment tail6 = new NativeSegment(6)) {
      tail6.setShort(4, (short) 0xA5A5);
      tail6.setShort(2, (short) 0x5A5A);
      Object at4 = tail6.addr(4);
      check("emitted-tail16-witness",
          (long) cas16.invokeExact(at4, 0xA5A5L, 0x3C3CL) == 0xA5A5L);
      check("emitted-tail16-store", tail6.getShort(4) == (short) 0x3C3C);
      check("emitted-tail16-neighbor", tail6.getShort(2) == (short) 0x5A5A);
      check("emitted-tail16-loss",
          (long) cas16.invokeExact(at4, 0x0000L, 0x1234L) == 0x3C3CL);
      check("emitted-tail16-loss-no-store", tail6.getShort(4) == (short) 0x3C3C);
    }
    try (NativeSegment tiny1 = new NativeSegment(1)) {
      tiny1.setByte(0, (byte) 0xA5);
      Object at0 = tiny1.addr(0);
      check("emitted-tiny8-witness",
          (long) cas8.invokeExact(at0, 0xA5L, 0x3CL) == 0xA5L);
      check("emitted-tiny8-store", tiny1.getByte(0) == (byte) 0x3C);
      check("emitted-tiny8-loss",
          (long) cas8.invokeExact(at0, 0x00L, 0xFFL) == 0x3CL);
      check("emitted-tiny8-loss-no-store", tiny1.getByte(0) == (byte) 0x3C);
    }
    try (NativeSegment tiny2 = new NativeSegment(2)) {
      tiny2.setShort(0, (short) 0xA5A5);
      Object at0 = tiny2.addr(0);
      check("emitted-tiny16-witness",
          (long) cas16.invokeExact(at0, 0xA5A5L, 0x3C3CL) == 0xA5A5L);
      check("emitted-tiny16-store", tiny2.getShort(0) == (short) 0x3C3C);
      check("emitted-tiny16-loss",
          (long) cas16.invokeExact(at0, 0x0000L, 0x1234L) == 0x3C3CL);
      check("emitted-tiny16-loss-no-store", tiny2.getShort(0) == (short) 0x3C3C);
    }
    System.out.println("narrowaddrcas-family-checks " + checks);
  }
}
