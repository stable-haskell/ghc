// SPDX-License-Identifier: Apache-2.0
// Local Spec probe of the actual immutable family emitter and RTS helpers.
// Live registration and native/Haskell qualification are separate checks.
import ghcjvm.compiler.ByteArrayContentsFamily;
import ghcjvm.compiler.Jstg.Rep;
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

public final class ByteContentsEmitRun {
  private ByteContentsEmitRun() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    System.out.println("ok " + name);
  }

  /** Ref argument at slot 4, ref result at slot 8; slot 0 holds a decoy. */
  private static MethodHandle emit(Primops.Spec spec) throws IllegalAccessException,
      NoSuchMethodException {
    ClassDesc cd = ClassDesc.of("ByteContentsExactStub");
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
      throw new AssertionError("generated immutable contents stub failed verification: " + errors);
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
    // Resolve the actual frozen helper before checking the emitted call.
    var helper = ByteArrayOps.class.getMethod("byteArrayContents", Object.class);
    if (helper.getReturnType() != Addr.class) {
      throw new AssertionError("frozen byteArrayContents descriptor mismatch");
    }
    Primops.Spec local = new Primops.Spec(1, 1, List.of(Rep.UNLIFTED), List.of(Rep.ADDR),
        new ByteArrayContentsFamily().emitters().get("byteArrayContents#"));
    MethodHandle emitted = emit(local);

    ByteArray before = ByteArrayOps.newPinnedByteArray(8L);
    ByteArrayOps.writeWord8(before, 3L, 0x80L);
    ByteArray frozenBefore = before.freeze();
    Addr first = contents(emitted, frozenBefore);
    check("native-carrier-before", first.profile == Addr.Profile.NATIVE && first.token == 0L
        && first.owner instanceof NativeSegment segment && segment.byteSize() == 8L);
    check("freeze-before-bytes", (first.readInt8Off(3L) & 0xff) == 128);
    Addr mutableBefore = ByteArrayOps.mutableByteArrayContents(before);
    check("freeze-before-shared-owner", first.owner == mutableBefore.owner && first.eq(mutableBefore));
    ByteArrayOps.writeWord8(before, 4L, 0xffL);
    check("array-write-alias", (first.readInt8Off(4L) & 0xff) == 255);
    first.writeInt8Off(5L, (byte) 0x41);
    check("pointer-write-alias", ByteArrayOps.indexWord8(before, 5L) == 65L
        && ByteArrayOps.indexWord8(frozenBefore, 5L) == 65L);
    Addr repeated = contents(emitted, frozenBefore);
    check("repeat-frozen-owner", first.owner == repeated.owner && first.eq(repeated));

    ByteArray after = ByteArrayOps.newPinnedByteArray(8L);
    Addr mutableAfter = ByteArrayOps.mutableByteArrayContents(after);
    ByteArray frozenAfter = after.freeze();
    Addr immutableAfter = contents(emitted, frozenAfter);
    check("freeze-after-shared-owner", mutableAfter.owner == immutableAfter.owner
        && mutableAfter.eq(immutableAfter));
    immutableAfter.writeInt8Off(1L, (byte) 0xfe);
    check("freeze-after-pointer-alias", ByteArrayOps.indexWord8(after, 1L) == 254L
        && ByteArrayOps.indexWord8(frozenAfter, 1L) == 254L);

    ByteArray empty = ByteArrayOps.newPinnedByteArray(0L);
    Addr emptyAddr = contents(emitted, empty.freeze());
    check("zero-length-owner", emptyAddr.profile == Addr.Profile.NATIVE
        && emptyAddr.owner instanceof NativeSegment segment && segment.byteSize() == 0L
        && emptyAddr.owner == ByteArrayOps.mutableByteArrayContents(empty).owner);
    try {
      emptyAddr.readInt8Off(0L);
      throw new AssertionError("zero-length read must be out of bounds");
    } catch (IndexOutOfBoundsException expected) {
      System.out.println("ok zero-length-read");
    }
    try {
      emptyAddr.writeInt8Off(0L, (byte) 1);
      throw new AssertionError("zero-length write must be out of bounds");
    } catch (IndexOutOfBoundsException expected) {
      System.out.println("ok zero-length-write");
    }

    refused(emitted, "invalid-type", "invalid", IllegalArgumentException.class,
        "not a ByteArray: invalid");
    refused(emitted, "null-input", null, IllegalArgumentException.class,
        "not a ByteArray: null");
    ByteArray invalidPinned = ByteArrayOps.newPinnedByteArray(8L);
    ByteArrayOps.writeWord8(invalidPinned, 3L, 0x80L);
    refused(emitted, "mutable-pinned", invalidPinned, IllegalStateException.class,
        "REFUSED: byteArrayContents# on mutable ByteArray");
    ByteArray unpinned = ByteArrayOps.newByteArray(8L);
    ByteArrayOps.writeWord8(unpinned, 3L, 0x80L);
    refused(emitted, "mutable-unpinned", unpinned, IllegalStateException.class,
        "REFUSED: byteArrayContents# on mutable ByteArray");
    ByteArray frozenUnpinned = unpinned.freeze();
    refused(emitted, "frozen-unpinned", frozenUnpinned, IllegalStateException.class,
        "REFUSED: byteArrayContents# on unpinned ByteArray");
    check("refusal-pin-state", invalidPinned.isPinned() && !invalidPinned.isFrozen()
        && invalidPinned.payload()[3] == (byte) 0x80 && !unpinned.isPinned()
        && !frozenUnpinned.isPinned() && frozenUnpinned.isFrozen()
        && ByteArrayOps.indexWord8(unpinned, 3L) == 128L);
    System.out.println("local-spec-emitrun-cases 17");
  }
}
