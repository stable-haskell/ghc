// SPDX-License-Identifier: Apache-2.0
// Local Spec probe of the actual IndexCharFamily emitter. This does not
// establish live Primops registration or end-to-end Haskell admission.
import ghcjvm.compiler.IndexCharFamily;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.Arrays;
import java.util.List;

public final class IndexCharEmitRun {
  private IndexCharEmitRun() {}

  /**
   * Emit once with Addr at slot 4, offset at slot 6 and result at slot 10.
   * Arguments at slots 0 and 1 hold decoys, so fixed argument slots cannot
   * accidentally pass. The result slot starts with a sentinel to catch a
   * fixed store elsewhere.
   */
  private static MethodHandle emit(Primops.Spec spec) throws IllegalAccessException,
      NoSuchMethodException {
    ClassDesc cd = ClassDesc.of("IndexCharExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cd, clb ->
        clb.withMethodBody("read", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.lload(1);
          cb.lstore(6);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(19L);
          cb.lstore(1);
          cb.ldc(-777L);
          cb.lstore(10);
          spec.emitter().emit(cb, new int[] {4, 6}, new int[] {10});
          cb.lload(10);
          cb.lreturn();
        }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("generated indexChar stub failed classfile verification: " + errors);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "read",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  private static long read(MethodHandle emitted, Addr addr, long offset) throws Throwable {
    return (long) emitted.invokeExact((Object) addr, offset);
  }

  private static void value(MethodHandle emitted, String name, Addr addr, long offset,
      long expected) throws Throwable {
    long actual = read(emitted, addr, offset);
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + ", got " + actual);
    }
    System.out.println("ok " + name);
  }

  private static void refused(MethodHandle emitted, String name, Addr addr, long offset,
      String diagnostic) throws Throwable {
    try {
      read(emitted, addr, offset);
      throw new AssertionError(name + ": expected refusal");
    } catch (IllegalStateException expected) {
      if (!expected.getMessage().equals(diagnostic)) {
        throw new AssertionError(name + ": wrong refusal: " + expected.getMessage());
      }
    }
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    // Exercise the candidate family directly until the integration owner
    // registers its reviewed shape. This is the actual production emitter,
    // with the frozen two-argument, one-result contract, not a copied lambda.
    Primops.Spec local = new Primops.Spec(2, 1, List.of(Rep.ADDR, Rep.INT),
        List.of(Rep.WORD), new IndexCharFamily().emitters().get("indexCharOffAddr#"));
    MethodHandle emitted = emit(local);
    byte[] payload = {0x41, (byte) 0x80, (byte) 0xFF, 0x00, 0x5A};
    Addr base = Addr.staticBytes(payload);
    value(emitted, "nonzero-index", base, 4L, 0x5A);
    value(emitted, "shifted-base-negative-offset", base.plus(3L), -2L, 0x80);
    value(emitted, "unsigned-80", base, 1L, 128L);
    value(emitted, "unsigned-ff", base, 2L, 255L);
    value(emitted, "embedded-zero", base, 3L, 0L);
    value(emitted, "end-virtual-nul", base, 5L, 0L);
    value(emitted, "shifted-end-virtual-nul", base.plus(5L), 0L, 0L);
    value(emitted, "empty-virtual-nul", Addr.staticBytes(new byte[0]), 0L, 0L);
    if (!Arrays.equals(base.staticPayload(), payload)
        || !Arrays.equals(base.plus(3L).staticPayload(), new byte[] {0x00, 0x5A})) {
      throw new AssertionError("payload changed or a literal NUL was appended");
    }
    System.out.println("ok payload-unchanged");
    refused(emitted, "before-base", base, -1L,
        "REFUSED: indexCharOffAddr# at -1 over a static literal of 5 bytes");
    refused(emitted, "past-terminator", base, 6L,
        "REFUSED: indexCharOffAddr# at 6 over a static literal of 5 bytes");
    refused(emitted, "pure-profile", Addr.pure(0L), 0L,
        "REFUSED: indexCharOffAddr# on a PURE Addr (static literals only)");
    try (NativeSegment segment = new NativeSegment(1L)) {
      segment.setByte(0L, (byte) 0x41);
      refused(emitted, "native-profile", segment.addr(0L), 0L,
          "REFUSED: indexCharOffAddr# on a NATIVE Addr (static literals only)");
    }
    System.out.println("local-spec-emitrun-cases 13");
  }
}
