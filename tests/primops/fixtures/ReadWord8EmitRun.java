// SPDX-License-Identifier: Apache-2.0
// PRIMOP-FAM-READWORD8 emit-run probe: drives the readWord8OffAddr# Spec
// emitter (not Addr directly) against a native segment with index != 0.
// Compiled at test time by test_readword8_emitrun.py against the built
// jars; mirrors the WHC-1 CompilerAbiCheck emit-and-run case. Values
// mirror the readword8-* MemCheck pins and the native conformance twins.
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;

public final class ReadWord8EmitRun {
  private ReadWord8EmitRun() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /**
   * Emit a {@code (ref, long) -> long} OffAddr-read Spec and invoke it.
   * Slots mirror the WHC-1 stub: ref@0, long@1, result@3.
   */
  private static long emitAndRunReadWord8OffAddr(Primops.Spec rd, Object addr, long ix)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("ReadWord8ExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("rd", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // a[0]=ref slot 0, a[1]=long slot 1
        rd.emitter().emit(cb, new int[] {0, 1}, new int[] {3});
        cb.lload(3);
        cb.lreturn();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return (long) lookup.findStatic(lookup.lookupClass(), "rd",
            java.lang.invoke.MethodType.methodType(long.class, Object.class, long.class))
        .invoke(addr, ix);
  }

  public static void main(String[] args) throws Throwable {
    Primops.Spec s = Primops.spec("readWord8OffAddr#");
    try (NativeSegment seg = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        seg.setByte(i, (byte) i);
      }
      check("emitrun-ix-2", emitAndRunReadWord8OffAddr(s, seg.addr(0), 2L) == 2L, "ix=2");
      check("emitrun-base1-ix1",
          emitAndRunReadWord8OffAddr(s, seg.addr(1), 1L) == 2L, "base+1 ix=1");
      check("emitrun-base12-ix0",
          emitAndRunReadWord8OffAddr(s, seg.addr(12), 0L) == 12L, "base+12 ix=0");
    }
    try (NativeSegment seg = new NativeSegment(8)) {
      byte[] sign = {(byte) 0xFF, (byte) 0x80, 0x00, 0x7F, 0x41, 0x42, 0x43, 0x44};
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, sign[i]);
      }
      Addr base = seg.addr(0);
      check("emitrun-zx-ff", emitAndRunReadWord8OffAddr(s, base, 0L) == 255L, "0xFF");
      check("emitrun-zx-80", emitAndRunReadWord8OffAddr(s, base, 1L) == 128L, "0x80");
      check("emitrun-zx-00", emitAndRunReadWord8OffAddr(s, base, 2L) == 0L, "0x00");
      check("emitrun-zx-7f", emitAndRunReadWord8OffAddr(s, base, 3L) == 127L, "0x7F");
    }
    if (failures > 0) {
      System.out.println("emitrun failed: " + failures);
      System.exit(1);
    }
    System.out.println("emitrun-cases 7");
  }
}
