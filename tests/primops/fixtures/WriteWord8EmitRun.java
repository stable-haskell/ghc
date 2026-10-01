// SPDX-License-Identifier: Apache-2.0
// WRITEWORD8 emit-run probe: drives the writeWord8OffAddr# Spec
// emitter (not Addr directly) against a writable native segment.
// Compiled at test time by test_writeword8_emitrun.py against the built
// jars; mirrors the READWORD8 ReadWord8EmitRun probe. Values mirror the
// writeword8-* MemCheck pins and the native conformance twins.
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassBuilder;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandles;

public final class WriteWord8EmitRun {
  private WriteWord8EmitRun() {}

  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  /**
   * Emit a {@code (ref, long, long) -> void} OffAddr-write Spec and invoke it.
   * Slots: ref@0, offset long@1, value long@3; the State# result is
   * zero-width so no result slot is passed.
   */
  private static void emitAndRunWriteWord8OffAddr(Primops.Spec wr, Object addr, long ix, long v)
      throws Throwable {
    ClassDesc cd = ClassDesc.of("WriteWord8ExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(
        ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"),
        ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, (ClassBuilder clb) -> {
      clb.withMethodBody("wr", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
        // a[0]=ref slot 0, a[1]=long slot 1, a[2]=long slot 3
        wr.emitter().emit(cb, new int[] {0, 1, 3}, new int[0]);
        cb.return_();
      });
    });
    MethodHandles.Lookup lookup = MethodHandles.lookup()
        .defineHiddenClass(bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    lookup.findStatic(lookup.lookupClass(), "wr",
            java.lang.invoke.MethodType.methodType(void.class, Object.class, long.class, long.class))
        .invoke(addr, ix, v);
  }

  /** Zero a segment explicitly, so no case can pass on allocator state. */
  private static void zero(NativeSegment seg, int size) {
    for (int i = 0; i < size; i++) {
      seg.setByte(i, (byte) 0);
    }
  }

  /**
   * Verify {@code want} (unsigned) landed at {@code at} and every other byte
   * is still zero. Returns the failure detail, or null when the case passes.
   */
  private static String verifyOnly(NativeSegment seg, int size, int at, int want) {
    for (int i = 0; i < size; i++) {
      int got = seg.getByte(i) & 0xFF;
      int w = (i == at) ? want : 0;
      if (got != w) {
        return "byte[" + i + "]=" + got + " want " + w;
      }
    }
    return null;
  }

  private static void runCase(Primops.Spec s, String name, long baseOff, long ix, long v,
      int at, int want) throws Throwable {
    try (NativeSegment seg = new NativeSegment(16)) {
      zero(seg, 16);
      Addr base = seg.addr(baseOff);
      emitAndRunWriteWord8OffAddr(s, base, ix, v);
      String detail = verifyOnly(seg, 16, at, want);
      check(name, detail == null, detail == null ? "" : detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    Primops.Spec s = Primops.spec("writeWord8OffAddr#");
    // Small value first: both WW8-1 mutants die here with clean FAIL lines
    // (offset-0 lands 5 at byte 0; the lane swap lands 3 at byte 5).
    runCase(s, "emitrun-off3-val05", 0, 3L, 5L, 3, 5);
    runCase(s, "emitrun-off-0", 0, 0L, 0x41L, 0, 0x41);
    runCase(s, "emitrun-off-15", 0, 15L, 0x7EL, 15, 0x7E);
    runCase(s, "emitrun-base8-ix0", 8, 0L, 0xFFL, 8, 0xFF);
    runCase(s, "emitrun-val-80", 0, 1L, 0x80L, 1, 0x80);
    runCase(s, "emitrun-wide-1ab", 0, 4L, 0x1ABL, 4, 0xAB);
    if (failures > 0) {
      System.out.println("emitrun failed: " + failures);
      System.exit(1);
    }
    System.out.println("emitrun-cases 6");
  }
}
