// SPDX-License-Identifier: Apache-2.0
// Local Spec probe of the actual family emitter and frozen RTS helper.
// Live Primops registration and native Haskell qualification are separate.
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.MutableByteArrayContentsFamily;
import ghcjvm.compiler.Primops;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;

public final class MutableContentsEmitRun {
  private MutableContentsEmitRun() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    System.out.println("ok " + name);
  }

  /** Ref argument at slot 4, ref result at slot 8; slot 0 holds a decoy. */
  private static MethodHandle emit(Primops.Spec spec) throws IllegalAccessException,
      NoSuchMethodException {
    ClassDesc cd = ClassDesc.of("MutableContentsExactStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.of("java.lang.Object"),
        ClassDesc.of("java.lang.Object"));
    byte[] bytes = ClassFile.of().build(cd, clb ->
        clb.withMethodBody("contents", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.ldc("wrong argument slot");
          cb.astore(0);
          cb.aconst_null();
          cb.astore(8);
          spec.emitter().emit(cb, new int[] {4}, new int[] {8});
          cb.aload(8);
          cb.areturn();
        }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("generated contents stub failed verification: " + errors);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "contents",
        MethodType.methodType(Object.class, Object.class));
  }

  private static Addr contents(MethodHandle emitted, Object input) throws Throwable {
    Object result = (Object) emitted.invokeExact(input);
    if (!(result instanceof Addr addr)) {
      throw new AssertionError("contents emitter did not store an Addr result: " + result);
    }
    return addr;
  }

  private static void refused(MethodHandle emitted, String name, Object input,
      Class<? extends RuntimeException> type, String message) throws Throwable {
    try {
      contents(emitted, input);
      throw new AssertionError(name + ": expected refusal");
    } catch (RuntimeException expected) {
      if (expected.getClass() != type || !message.equals(expected.getMessage())) {
        throw new AssertionError(name + ": wrong refusal: " + expected);
      }
    }
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    // Fail explicitly against pre-bridge RTS jars; a fake helper cannot prove
    // this lowering, and a missing runtime dependency must never read PASS.
    var helper = ByteArrayOps.class.getMethod("mutableByteArrayContents", Object.class);
    if (helper.getReturnType() != Addr.class) {
      throw new AssertionError("frozen mutableByteArrayContents descriptor mismatch");
    }
    Primops.Spec local = new Primops.Spec(1, 1, List.of(Rep.UNLIFTED), List.of(Rep.ADDR),
        new MutableByteArrayContentsFamily().emitters().get("mutableByteArrayContents#"));
    MethodHandle emitted = emit(local);
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(8L);
    ByteArrayOps.writeWord8(pinned, 3L, 0x80L);
    Addr first = contents(emitted, pinned);
    check("native-carrier", first.profile == Addr.Profile.NATIVE && first.token == 0L
        && first.owner instanceof NativeSegment segment && segment.byteSize() == 8L);
    check("array-to-address", (first.readInt8Off(3L) & 0xff) == 128);
    first.writeInt8Off(4L, (byte) 0xff);
    check("address-to-array", ByteArrayOps.indexWord8(pinned, 4L) == 255L);
    Addr repeated = contents(emitted, pinned);
    check("repeat-owner", first.owner == repeated.owner && first.eq(repeated));
    first.writeInt8Off(5L, (byte) 0x41);
    check("repeat-alias", repeated.readInt8Off(5L) == 0x41
        && ByteArrayOps.indexWord8(pinned, 5L) == 0x41L);
    ByteArray mutableAlias = pinned.freeze().thaw();
    Addr alias = contents(emitted, mutableAlias);
    check("shared-mutable-alias", alias.owner == first.owner && alias.eq(first));

    ByteArray empty = ByteArrayOps.newPinnedByteArray(0L);
    Addr emptyAddr = contents(emitted, empty);
    check("zero-length-owner", emptyAddr.profile == Addr.Profile.NATIVE
        && emptyAddr.owner instanceof NativeSegment segment && segment.byteSize() == 0L
        && emptyAddr.owner == contents(emitted, empty).owner);
    try {
      emptyAddr.readInt8Off(0L);
      throw new AssertionError("zero-length read must be out of bounds");
    } catch (IndexOutOfBoundsException expected) {
      System.out.println("ok zero-length-bounds");
    }

    refused(emitted, "invalid-type", "invalid", IllegalArgumentException.class,
        "not a ByteArray: invalid");
    refused(emitted, "null-input", null, IllegalArgumentException.class,
        "not a ByteArray: null");
    refused(emitted, "frozen-pinned", pinned.freeze(), IllegalStateException.class, "frozen");
    ByteArray unpinned = ByteArrayOps.newByteArray(8L);
    ByteArrayOps.writeWord8(unpinned, 3L, 0x80L);
    ByteArray frozenUnpinned = unpinned.freeze();
    refused(emitted, "frozen-unpinned", frozenUnpinned, IllegalStateException.class, "frozen");
    refused(emitted, "unpinned-input", unpinned, IllegalStateException.class,
        "REFUSED: mutableByteArrayContents# on unpinned ByteArray");
    check("refusal-pin-state", pinned.isPinned() && !unpinned.isPinned()
        && !frozenUnpinned.isPinned() && ByteArrayOps.indexWord8(unpinned, 3L) == 128L);
    System.out.println("local-spec-emitrun-cases 14");
  }
}
