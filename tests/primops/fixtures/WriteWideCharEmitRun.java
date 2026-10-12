// SPDX-License-Identifier: Apache-2.0
import ghcjvm.compiler.Primops;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.WriteWideCharFamily;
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
import java.util.Set;

/** Focused checks of the production emitter and writable address helper. */
public final class WriteWideCharEmitRun {
  private WriteWideCharEmitRun() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static Primops.Spec familySpec() {
    WriteWideCharFamily family = new WriteWideCharFamily();
    check("family-identity", family.id().equals("writewidechar"));
    check("family-single-emitter",
        family.emitters().keySet().equals(Set.of("writeWideCharOffAddr#")));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    // Expected formal shape comes from the pinned GHC declaration, not a
    // JVM output. Registration is checked separately against the live Spec.
    return new Primops.Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        family.emitters().get("writeWideCharOffAddr#"));
  }

  private static void shape(Primops.Spec spec) {
    check("spec-registered", spec != null);
    check("spec-formals", spec.arity() == 4 && spec.results() == 1);
    check("spec-reps", spec.argReps().equals(
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID))
        && spec.resultReps().equals(List.of(Rep.VOID)));
    check("spec-physical-slots", spec.argSlots() == 3 && spec.resultSlots() == 0);
  }

  private static MethodHandle emittedWrite(Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("WriteWideCharExactStub");
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("write", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          // Relocate every operand: hardcoded argument slots must fail.
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.lload(3);
          code.lstore(13);
          // The original parameters must not remain a second valid input.
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          code.lconst_0();
          code.lstore(3);
          spec.emitter().emit(code, new int[] {7, 9, 13}, new int[0]);
          code.return_();
        }));
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "write",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }

  private static void fill(NativeSegment seg) {
    for (long i = 0; i < seg.byteSize(); i++) {
      seg.setByte(i, (byte) 0x5a);
    }
  }

  private static void contents(String name, NativeSegment seg, int at, long value) {
    for (int i = 0; i < seg.byteSize(); i++) {
      int want = i >= at && i < at + 4
          ? (int) (value >>> ((i - at) * 8)) & 0xff : 0x5a;
      check(name + "-byte-" + i, (seg.getByte(i) & 0xff) == want);
    }
  }

  private static void store(MethodHandle write, String name, long base, long index,
      long value, int at) throws Throwable {
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg);
      Addr addr = seg.addr(base);
      write.invokeExact((Object) addr, index, value);
      contents(name, seg, at, value);
      check(name + "-roundtrip", addr.readWideCharOff(index) == (value & 0xffffffffL));
    }
  }

  private static void rejected(MethodHandle write, String name, Addr addr, long index,
      Class<? extends Throwable> expected) throws Throwable {
    try {
      write.invokeExact((Object) addr, index, 0x41L);
    } catch (Throwable failure) {
      if (!expected.isInstance(failure)) {
        throw failure;
      }
      check(name, true);
      return;
    }
    throw new AssertionError(name + " did not refuse");
  }

  private static void badSpan(MethodHandle write, String name, long base, long index)
      throws Throwable {
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg);
      rejected(write, name, seg.addr(base), index, IndexOutOfBoundsException.class);
      for (int i = 0; i < 16; i++) {
        check(name + "-unchanged-" + i, (seg.getByte(i) & 0xff) == 0x5a);
      }
    }
  }

  private static void storage(MethodHandle write) throws Throwable {
    store(write, "scaled-index", 0, 2, 0x41, 8);
    store(write, "zero", 0, 0, 0, 0);
    store(write, "high-bits", 0, 1, 0xfedcba98L, 4);
    store(write, "truncate", 0, 1, 0x12345678abcdef01L, 4);
    store(write, "unaligned", 1, 1, 128578, 5);
    store(write, "last-span", 0, 3, 0x10ffff, 12);
    store(write, "adjusted-base", 8, 0, 0x7f, 8);
    store(write, "legal-negative-index", 8, -1, 0x1234, 4);
    badSpan(write, "negative-span", 0, -1);
    badSpan(write, "short-span", 13, 0);
    badSpan(write, "past-end", 0, 4);
    badSpan(write, "multiply-overflow", 0, Long.MAX_VALUE);
    badSpan(write, "multiply-underflow", 0, Long.MIN_VALUE);
    badSpan(write, "add-overflow", Long.MAX_VALUE, 1);
    badSpan(write, "add-underflow", Long.MIN_VALUE, -1);
    rejected(write, "pure-refused", Addr.pure(0), 0, IllegalStateException.class);
    rejected(write, "static-refused", Addr.staticBytes(new byte[] {1, 2, 3, 4}), 0,
        IllegalStateException.class);
    NativeSegment seg = new NativeSegment(4);
    Addr closed = seg.addr(0);
    seg.close();
    rejected(write, "closed-refused", closed, 0, IllegalStateException.class);
  }

  private static void alias(MethodHandle write) throws Throwable {
    ByteArray array = ByteArrayOps.newPinnedByteArray(16);
    // Reflection keeps this probe compilable before the separately owned
    // contents bridge lands. Absence fails this test; it never skips it.
    Addr addr = (Addr) ByteArrayOps.class.getMethod("mutableByteArrayContents", Object.class)
        .invoke(null, array);
    write.invokeExact((Object) addr, 1L, 128578L);
    check("addr-write-visible-to-array", ByteArrayOps.indexWideChar(array, 1) == 128578);
    ByteArrayOps.writeWideChar(array, 2, 0x1234);
    check("array-write-visible-to-addr", addr.readWideCharOff(2) == 0x1234);
    check("alias-element-neighbors", ByteArrayOps.indexWideChar(array, 1) == 128578);
  }

  private static void nativeBytes() throws Throwable {
    ByteArray array = ByteArrayOps.newPinnedByteArray(16);
    Addr addr = (Addr) ByteArrayOps.class.getMethod("mutableByteArrayContents", Object.class)
        .invoke(null, array);
    Primops.Spec spec = new Primops.Spec(4, 1,
        List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID),
        new WriteWideCharFamily().emitters().get("writeWideCharOffAddr#"));
    emittedWrite(spec).invokeExact((Object) addr, 1L, 128578L);
    System.out.println("(" + ByteArrayOps.indexChar(array, 4) + ","
        + ByteArrayOps.indexChar(array, 5) + "," + ByteArrayOps.indexChar(array, 6)
        + "," + ByteArrayOps.indexChar(array, 7) + ")");
  }

  public static void main(String[] args) throws Throwable {
    // This fails on the source parent with NoSuchMethodException, before
    // any native allocation or emitter execution.
    Addr.class.getMethod("writeWideCharOff", long.class, long.class);
    String mode = args.length == 0 ? "registered" : args[0];
    if (mode.equals("native-bytes")) {
      nativeBytes();
      return;
    }
    Primops.Spec spec = mode.equals("registered")
        ? Primops.spec("writeWideCharOffAddr#") : familySpec();
    shape(spec);
    MethodHandle write = emittedWrite(spec);
    if (mode.equals("alias")) {
      alias(write);
    } else if (mode.equals("family") || mode.equals("registered")) {
      storage(write);
    } else {
      throw new IllegalArgumentException("unknown probe mode " + mode);
    }
    System.out.println("writewidechar-checks " + checks);
  }
}
