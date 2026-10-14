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

/** Verifies exact two-name emitter routing, descriptors, slots, and bytecode. */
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
    Set<String> expected = Set.of("atomicCasWord32Addr#", "atomicCasWord64Addr#");
    check("identity", family.id().equals("narrowaddrcas"));
    check("exact-emitters", family.emitters().keySet().equals(expected));
    check("no-handler-effects", family.handlers().isEmpty() && family.codegenOwned().isEmpty()
        && family.controlEffects().isEmpty());
    check("empty-handlers", family.handlers().equals(Map.of()));
    MethodHandle cas32 = stub("atomicCasWord32Addr#", "casWord32", new int[] {6, 8, 10}, 12);
    MethodHandle cas64 = stub("atomicCasWord64Addr#", "casWord64", new int[] {6, 8, 10}, 12);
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
    }
    System.out.println("narrowaddrcas-family-checks " + checks);
  }
}
