// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Focused OffAddr slice check (Goal 0024 P3, C3 GO/GO-R): the 18
 * read/write/index emitters over frozen {@code Addr} helpers.
 *
 * <p>Modes: {@code family} (default) emits the production {@link
 * OffAddrFamily} emitters through local Specs (frozen shapes from C3
 * section 4, not live registration) with relocated slots and decoys,
 * verifies each stub, and runs positive, element-vs-byte, unaligned,
 * LE, truncation, and fail-closed negative cases. {@code registered}
 * proves live {@code Primops.spec} shapes and admission (post-coordinator
 * wiring; fails on the parent with the admission refusal, which is the
 * failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.OffAddrCheck [family|registered]}.
 * Native access: FFM requires {@code --enable-native-access=ALL-UNNAMED}
 * on the launching JVM where the test runner confines modules.
 */
public final class OffAddrCheck {
  private OffAddrCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "readInt8OffAddr#", "writeInt8OffAddr#",
      "readCharOffAddr#", "writeCharOffAddr#",
      "readWord8OffAddrAsChar#", "writeWord8OffAddrAsChar#",
      "readInt32OffAddr#", "readWord32OffAddr#",
      "writeInt32OffAddr#", "writeWord32OffAddr#",
      "readFloatOffAddr#", "writeFloatOffAddr#",
      "indexInt8OffAddr#", "indexWord8OffAddr#", "indexWord8OffAddrAsChar#",
      "indexInt32OffAddr#", "indexWord32OffAddr#", "indexFloatOffAddr#");

  private static void familyIdentity() {
    OffAddrFamily family = new OffAddrFamily();
    check("family-identity", family.id().equals("offaddr"));
    check("family-18-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec(String name) {
    OffAddrFamily family = new OffAddrFamily();
    Primops.Emitter e = family.emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return switch (name) {
      case "readInt8OffAddr#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT8), e);
      case "writeInt8OffAddr#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.INT8, Rep.VOID), List.of(Rep.VOID), e);
      case "readCharOffAddr#", "readWord8OffAddrAsChar#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), e);
      case "writeCharOffAddr#", "writeWord8OffAddrAsChar#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), e);
      case "readInt32OffAddr#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32), e);
      case "readWord32OffAddr#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32), e);
      case "writeInt32OffAddr#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID), e);
      case "writeWord32OffAddr#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID), e);
      case "readFloatOffAddr#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT), e);
      case "writeFloatOffAddr#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID), e);
      case "indexInt8OffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT8), e);
      case "indexWord8OffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD8), e);
      case "indexWord8OffAddrAsChar#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD), e);
      case "indexInt32OffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT32), e);
      case "indexWord32OffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD32), e);
      case "indexFloatOffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.FLOAT), e);
      default -> throw new AssertionError("unexpected " + name);
    };
  }

  private static void specShapes() {
    for (String name : NAMES) {
      Primops.Spec s = localSpec(name);
      boolean read = name.startsWith("read");
      boolean write = name.startsWith("write");
      boolean index = name.startsWith("index");
      if (read) {
        check("shape-" + name, s.arity() == 3 && s.results() == 2
            && s.argSlots() == 2 && s.resultSlots() == 1);
      } else if (write) {
        check("shape-" + name, s.arity() == 4 && s.results() == 1
            && s.argSlots() == 3 && s.resultSlots() == 0);
      } else if (index) {
        check("shape-" + name, s.arity() == 2 && s.results() == 1
            && s.argSlots() == 2 && s.resultSlots() == 1);
      } else {
        throw new AssertionError(name);
      }
    }
  }

  /** Emit a (ref, long) -> long read/index stub with relocated slots. */
  private static MethodHandle emitRead(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrReadStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("J"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("rd", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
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
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(long.class, Object.class, long.class));
  }

  /** Emit a (ref, long, long) -> void write stub with relocated slots. */
  private static MethodHandle emitWrite(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddrWriteStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ClassDesc.ofDescriptor("V"),
        ClassDesc.of("java.lang.Object"), ClassDesc.ofDescriptor("J"),
        ClassDesc.ofDescriptor("J"));
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("wr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.lload(3);
          code.lstore(13);
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          code.lconst_0();
          code.lstore(3);
          spec.emitter().emit(code, new int[] {7, 9, 13}, new int[0]);
          code.return_();
        }));
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, long.class));
  }

  private static long read(MethodHandle mh, Addr addr, long off) throws Throwable {
    return (long) mh.invokeExact((Object) addr, off);
  }

  private static void write(MethodHandle mh, Addr addr, long off, long v) throws Throwable {
    mh.invokeExact((Object) addr, off, v);
  }

  private static void fill(NativeSegment seg, int v) {
    for (long i = 0; i < seg.byteSize(); i++) {
      seg.setByte(i, (byte) v);
    }
  }

  private static void int8Group() throws Throwable {
    MethodHandle rd = emitRead("RInt8", localSpec("readInt8OffAddr#"));
    MethodHandle wr = emitWrite("WInt8", localSpec("writeInt8OffAddr#"));
    MethodHandle ix = emitRead("IInt8", localSpec("indexInt8OffAddr#"));
    // Sign extension.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      write(wr, base, 0, 0xFFL);
      check("int8-ff-sign", read(rd, base, 0) == -1L);
      check("int8-ff-index", read(ix, base, 0) == -1L);
      write(wr, base, 1, 0x80L);
      check("int8-80-sign", read(rd, base, 1) == -128L);
      write(wr, base, 2, 0x7FL);
      check("int8-7f", read(rd, base, 2) == 127L);
      write(wr, base, 3, 0L);
      check("int8-00", read(rd, base, 3) == 0L);
      // Truncation: high bits ignored, low8 stored.
      write(wr, base, 4, 0x123456789ABCDEFFL);
      check("int8-truncate-byte", (seg.getByte(4) & 0xFF) == 0xFF);
      check("int8-truncate-read", read(rd, base, 4) == -1L);
      // Byte offset, no scaling: offset 2 touches byte 2 only.
      fill(seg, 0);
      write(wr, seg.addr(0), 2, 0x41L);
      check("int8-byte-offset", seg.getByte(2) == (byte) 0x41
          && seg.getByte(1) == 0 && seg.getByte(3) == 0 && seg.getByte(8) == 0);
      // Base+offset: base 1 + off 1 = byte 2.
      fill(seg, 0);
      write(wr, seg.addr(1), 1, 0x42L);
      check("int8-base-plus-off", seg.getByte(2) == (byte) 0x42);
      // Unaligned-tolerant: odd offsets work (8-bit trivially aligned).
      write(wr, seg.addr(1), 0, 0x43L);
      check("int8-unaligned-base1", read(rd, seg.addr(1), 0) == 0x43L);
      // Index purity: same load as read.
      for (long o = 0; o < 8; o++) {
        write(wr, base, o, 0x10 + o);
      }
      for (long o = 0; o < 8; o++) {
        check("int8-index-eq-read-" + o, read(ix, base, o) == read(rd, base, o));
      }
    }
    // Fail-closed: OOB refuses (FFM span fault).
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      try {
        read(rd, base, 16);
        throw new AssertionError("int8-past-end-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int8-past-end-read", true);
      }
      try {
        write(wr, base, 16, 1);
        throw new AssertionError("int8-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int8-past-end-write", true);
      }
      check("int8-past-end-unchanged", seg.getByte(15) == (byte) 0x5a);
      try {
        read(rd, base, -1);
        throw new AssertionError("int8-negative-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int8-negative-read", true);
      }
      try {
        write(wr, base, -1, 1);
        throw new AssertionError("int8-negative-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int8-negative-write", true);
      }
    }
    // Profiles: pure/static/closed refuse.
    try {
      read(rd, Addr.pure(0), 0);
      throw new AssertionError("int8-pure-read did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-pure-read", true);
    }
    try {
      write(wr, Addr.pure(0), 0, 1);
      throw new AssertionError("int8-pure-write did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-pure-write", true);
    }
    Addr st = Addr.staticBytes(new byte[] {1, 2, 3, 4});
    try {
      read(rd, st, 0);
      throw new AssertionError("int8-static-read did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-static-read", true);
    }
    try {
      write(wr, st, 0, 1);
      throw new AssertionError("int8-static-write did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-static-write", true);
    }
    NativeSegment closedSeg = new NativeSegment(4);
    Addr closed = closedSeg.addr(0);
    closedSeg.close();
    try {
      read(rd, closed, 0);
      throw new AssertionError("int8-closed-read did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-closed-read", true);
    }
    try {
      write(wr, closed, 0, 1);
      throw new AssertionError("int8-closed-write did not refuse");
    } catch (IllegalStateException expected) {
      check("int8-closed-write", true);
    }
  }

  private static void charGroup() throws Throwable {
    MethodHandle rdChar = emitRead("RChar", localSpec("readCharOffAddr#"));
    MethodHandle wrChar = emitWrite("WChar", localSpec("writeCharOffAddr#"));
    MethodHandle rdAsChar = emitRead("RWord8AsChar", localSpec("readWord8OffAddrAsChar#"));
    MethodHandle wrAsChar = emitWrite("WWord8AsChar", localSpec("writeWord8OffAddrAsChar#"));
    MethodHandle ixWord8 = emitRead("IWord8", localSpec("indexWord8OffAddr#"));
    MethodHandle ixAsChar = emitRead("IWord8AsChar", localSpec("indexWord8OffAddrAsChar#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Zero extension into WORD lane.
      write(wrChar, base, 0, 0xFFL);
      check("char-ff-zero", read(rdChar, base, 0) == 255L);
      check("char-aschar-same", read(rdAsChar, base, 0) == 255L);
      check("char-index-word8", read(ixWord8, base, 0) == 255L);
      check("char-index-aschar", read(ixAsChar, base, 0) == 255L);
      write(wrChar, base, 1, 0x80L);
      check("char-80-zero", read(rdChar, base, 1) == 128L);
      write(wrAsChar, base, 2, 0x41L);
      check("char-aschar-write", read(rdChar, base, 2) == 0x41L);
      // Truncation to low8.
      write(wrChar, base, 3, 0x123456789ABCDE41L);
      check("char-truncate", read(rdChar, base, 3) == 0x41L
          && (seg.getByte(3) & 0xFF) == 0x41);
      // Byte offset, no scaling.
      fill(seg, 0);
      write(wrChar, seg.addr(0), 2, 0x5AL);
      check("char-byte-offset", seg.getByte(2) == (byte) 0x5A && seg.getByte(8) == 0);
      write(wrAsChar, seg.addr(1), 1, 0x5BL);
      check("char-aschar-base-plus-off", seg.getByte(2) == (byte) 0x5B);
      // Unaligned base.
      write(wrChar, seg.addr(1), 0, 0x43L);
      check("char-unaligned", read(rdChar, seg.addr(1), 0) == 0x43L);
    }
    // Fail-closed negatives for all six char/word8-as-char emitters.
    try (NativeSegment seg = new NativeSegment(8)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      for (MethodHandle mh : List.of(rdChar, rdAsChar, ixWord8, ixAsChar)) {
        try {
          read(mh, base, 8);
          throw new AssertionError("char-past-end-read did not refuse");
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("char-past-end-read-x4", true);
      for (MethodHandle mh : List.of(wrChar, wrAsChar)) {
        try {
          write(mh, base, 8, 1);
          throw new AssertionError("char-past-end-write did not refuse");
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("char-past-end-write-x2", true);
      check("char-past-end-unchanged", seg.getByte(7) == (byte) 0x5a);
    }
    try {
      read(rdChar, Addr.pure(7), 0);
      throw new AssertionError("char-pure did not refuse");
    } catch (IllegalStateException expected) {
      check("char-pure-refused", true);
    }
    NativeSegment cs = new NativeSegment(4);
    Addr c = cs.addr(0);
    cs.close();
    try {
      write(wrChar, c, 0, 1);
      throw new AssertionError("char-closed did not refuse");
    } catch (IllegalStateException expected) {
      check("char-closed-refused", true);
    }
  }

  private static void int32Group() throws Throwable {
    MethodHandle rdS = emitRead("RInt32", localSpec("readInt32OffAddr#"));
    MethodHandle rdU = emitRead("RWord32", localSpec("readWord32OffAddr#"));
    MethodHandle wrS = emitWrite("WInt32", localSpec("writeInt32OffAddr#"));
    MethodHandle wrU = emitWrite("WWord32", localSpec("writeWord32OffAddr#"));
    MethodHandle ixS = emitRead("IInt32", localSpec("indexInt32OffAddr#"));
    MethodHandle ixU = emitRead("IWord32", localSpec("indexWord32OffAddr#"));
    // Element scaling, LE, sign/zero extension, truncation, unaligned.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Index 2 -> bytes 8..11 (element x4), LE 0x01020304 -> 04 03 02 01.
      write(wrS, base, 2, 0x01020304L);
      check("int32-scaled-index", seg.getByte(8) == (byte) 0x04
          && seg.getByte(9) == (byte) 0x03 && seg.getByte(10) == (byte) 0x02
          && seg.getByte(11) == (byte) 0x01);
      check("int32-neighbors", seg.getByte(7) == (byte) 0x5a && seg.getByte(12) == (byte) 0x5a
          && seg.getByte(2) == (byte) 0x5a);
      check("int32-roundtrip-signed", read(rdS, base, 2) == 0x01020304L);
      check("int32-roundtrip-unsigned", read(rdU, base, 2) == 0x01020304L);
      check("int32-index-eq", read(ixS, base, 2) == read(rdS, base, 2)
          && read(ixU, base, 2) == read(rdU, base, 2));
      // Sign vs zero extension.
      write(wrS, base, 0, 0xFFFFFFFFL);
      check("int32-ffff-signed", read(rdS, base, 0) == -1L);
      check("int32-ffff-unsigned", read(rdU, base, 0) == 4294967295L);
      write(wrU, base, 1, 0x80000000L);
      check("word32-8000-signed", read(rdS, base, 1) == -2147483648L);
      check("word32-8000-unsigned", read(rdU, base, 1) == 2147483648L);
      // Truncation: high 32 ignored.
      write(wrS, base, 3, 0x1234567887654321L);
      check("int32-truncate", read(rdU, base, 3) == 0x87654321L);
      check("int32-truncate-signed", read(rdS, base, 3) == (long) 0x87654321);
      // Unaligned: base 1 + index 1 -> byte 5.
      fill(seg, 0);
      write(wrU, seg.addr(1), 1, 0x0A0B0C0DL);
      check("int32-unaligned-base1-ix1", seg.getByte(5) == (byte) 0x0D
          && seg.getByte(6) == (byte) 0x0C && seg.getByte(7) == (byte) 0x0B
          && seg.getByte(8) == (byte) 0x0A);
      check("int32-unaligned-read", read(rdU, seg.addr(1), 1) == 0x0A0B0C0DL);
      // Legal negative index: base 8 + index -1 -> byte 4.
      fill(seg, 0);
      write(wrS, seg.addr(8), -1, 0x1234L);
      check("int32-legal-negative-index", seg.getByte(4) == (byte) 0x34
          && seg.getByte(5) == (byte) 0x12);
      check("int32-legal-negative-read", read(rdS, seg.addr(8), -1) == 0x1234L);
    }
    // Fail-closed: span, overflow, profiles. Writes leave memory unchanged.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Past-end: index 4 -> byte 16, needs 16..19.
      try {
        read(rdS, base, 4);
        throw new AssertionError("int32-past-end-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-past-end-read", true);
      }
      try {
        write(wrS, base, 4, 1);
        throw new AssertionError("int32-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-past-end-write", true);
      }
      // Short span: base 13 -> bytes 13..16, byte 16 OOB.
      try {
        read(rdU, seg.addr(13), 0);
        throw new AssertionError("int32-short-span-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-short-span-read", true);
      }
      try {
        write(wrU, seg.addr(13), 0, 1);
        throw new AssertionError("int32-short-span-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-short-span-write", true);
      }
      // Negative span: index -1 at base 0 -> byte -4.
      try {
        read(rdS, base, -1);
        throw new AssertionError("int32-negative-span did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-negative-span", true);
      }
      // Multiply overflow/underflow.
      try {
        read(rdS, base, Long.MAX_VALUE);
        throw new AssertionError("int32-mul-overflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-mul-overflow", true);
      }
      try {
        read(rdS, base, Long.MIN_VALUE);
        throw new AssertionError("int32-mul-underflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-mul-underflow", true);
      }
      // Add overflow: base near MAX + index 1.
      try (NativeSegment big = new NativeSegment(16)) {
        Addr nearMax = big.addr(0).plus(Long.MAX_VALUE);
        try {
          read(rdS, nearMax, 1);
          throw new AssertionError("int32-add-overflow did not refuse");
        } catch (IndexOutOfBoundsException | IllegalStateException expected) {
          check("int32-add-overflow", true);
        }
      }
      // Index emitters refuse identically.
      try {
        read(ixS, base, 4);
        throw new AssertionError("int32-index-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-index-past-end", true);
      }
      try {
        read(ixU, base, 4);
        throw new AssertionError("word32-index-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("word32-index-past-end", true);
      }
      for (int i = 0; i < 16; i++) {
        if (seg.getByte(i) != (byte) 0x5a) {
          throw new AssertionError("int32-refused-write-mutated-" + i);
        }
      }
      check("int32-refused-writes-unchanged", true);
    }
    try {
      read(rdS, Addr.pure(0), 0);
      throw new AssertionError("int32-pure did not refuse");
    } catch (IllegalStateException expected) {
      check("int32-pure-refused", true);
    }
    try {
      write(wrU, Addr.staticBytes(new byte[8]), 0, 1);
      throw new AssertionError("word32-static did not refuse");
    } catch (IllegalStateException expected) {
      check("word32-static-refused", true);
    }
    NativeSegment cs = new NativeSegment(8);
    Addr c = cs.addr(0);
    cs.close();
    try {
      read(rdU, c, 0);
      throw new AssertionError("word32-closed did not refuse");
    } catch (IllegalStateException expected) {
      check("word32-closed-refused", true);
    }
  }

  private static void floatGroup() throws Throwable {
    MethodHandle rdF = emitRead("RFloat", localSpec("readFloatOffAddr#"));
    MethodHandle wrF = emitWrite("WFloat", localSpec("writeFloatOffAddr#"));
    MethodHandle ixF = emitRead("IFloat", localSpec("indexFloatOffAddr#"));
    MethodHandle rdU = emitRead("RWord32F", localSpec("readWord32OffAddr#"));
    // Bit-exact vectors: raw bits preserved, incl -0.0 vs +0.0 and NaNs.
    // Oracle uses Float.intBitsToFloat (bit reinterpret, no arithmetic).
    long[] bits = {
      0x3F800000L, 0xBF800000L, 0x00000000L, 0x80000000L,
      0x7F800000L, 0xFF800000L, 0x7FC00000L, 0x7F800001L,
      0x40490FDBl, 0xC0490FDBl, 0x00000001L, 0xFFFFFFFFL,
    };
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      for (int i = 0; i < bits.length; i++) {
        write(wrF, base, i, bits[i]);
        long got = read(rdF, base, i);
        check("float-bitexact-" + Long.toHexString(bits[i]), got == bits[i]);
        check("float-index-eq-" + i, read(ixF, base, i) == bits[i]);
        check("float-word32-alias-" + i, read(rdU, base, i) == bits[i]);
        float f = Float.intBitsToFloat((int) bits[i]);
        int back = Float.floatToRawIntBits(f);
        check("float-oracle-roundtrip-" + i, (back & 0xFFFFFFFFL) == bits[i]);
      }
      // LE layout: 1.0f = 0x3F800000 -> bytes 00 00 80 3F.
      fill(seg, 0);
      write(wrF, base, 0, 0x3F800000L);
      check("float-le-1.0", seg.getByte(0) == (byte) 0x00 && seg.getByte(1) == (byte) 0x00
          && seg.getByte(2) == (byte) 0x80 && seg.getByte(3) == (byte) 0x3F);
      // Element scaling: index 1 -> byte 4.
      fill(seg, 0x5a);
      write(wrF, base, 1, 0x40490FDBL);
      check("float-scaled-index", seg.getByte(4) == (byte) 0xDB
          && seg.getByte(5) == (byte) 0x0F && seg.getByte(6) == (byte) 0x49
          && seg.getByte(7) == (byte) 0x40 && seg.getByte(1) == (byte) 0x5a);
      // Unaligned: base 1 + index 1 -> byte 5.
      fill(seg, 0);
      write(wrF, seg.addr(1), 1, 0x3F800000L);
      check("float-unaligned", seg.getByte(5) == (byte) 0x00
          && seg.getByte(8) == (byte) 0x3F);
      check("float-unaligned-read", read(rdF, seg.addr(1), 1) == 0x3F800000L);
    }
    // Fail-closed mirrors the 32-bit word path (same helper).
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      try {
        read(rdF, base, 4);
        throw new AssertionError("float-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-past-end", true);
      }
      try {
        write(wrF, base, 4, 0x3F800000L);
        throw new AssertionError("float-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-past-end-write", true);
      }
      try {
        read(ixF, base, Long.MAX_VALUE);
        throw new AssertionError("float-mul-overflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-mul-overflow", true);
      }
      check("float-refused-unchanged", seg.getByte(15) == (byte) 0x5a);
    }
    try {
      read(rdF, Addr.pure(0), 0);
      throw new AssertionError("float-pure did not refuse");
    } catch (IllegalStateException expected) {
      check("float-pure-refused", true);
    }
  }

  private static void elementVsByte() throws Throwable {
    MethodHandle wr8 = emitWrite("EVB8", localSpec("writeInt8OffAddr#"));
    MethodHandle rd8 = emitRead("EVBR8", localSpec("readInt8OffAddr#"));
    MethodHandle wr32 = emitWrite("EVB32", localSpec("writeWord32OffAddr#"));
    MethodHandle rd32 = emitRead("EVBR32", localSpec("readWord32OffAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // 8-bit at offset 4 touches byte 4 only.
      write(wr8, base, 4, 0xAAL);
      check("evb-8bit-byte4", (seg.getByte(4) & 0xFF) == 0xAA
          && seg.getByte(5) == 0 && seg.getByte(7) == 0);
      // 32-bit at index 1 touches bytes 4..7 (element x4), overwriting.
      write(wr32, base, 1, 0x11223344L);
      check("evb-32bit-index1-bytes4to7", (seg.getByte(4) & 0xFF) == 0x44
          && (seg.getByte(5) & 0xFF) == 0x33 && (seg.getByte(6) & 0xFF) == 0x22
          && (seg.getByte(7) & 0xFF) == 0x11);
      // Low byte of the LE word reads back through the 8-bit path.
      check("evb-alias-lowbyte", (read(rd8, base, 4) & 0xFF) == 0x44);
      check("evb-word32-roundtrip", read(rd32, base, 1) == 0x11223344L);
      // 8-bit index 1 would be byte 1, 32-bit index 1 is byte 4: distinct.
      fill(seg, 0);
      write(wr8, base, 1, 0xBBL);
      write(wr32, base, 1, 0x01020304L);
      check("evb-distinct", (seg.getByte(1) & 0xFF) == 0xBB
          && (seg.getByte(4) & 0xFF) == 0x04);
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    int8Group();
    charGroup();
    int32Group();
    floatGroup();
    elementVsByte();
    System.out.println("offaddr-checks " + checks);
  }

  private static void registeredMode() {
    // Post-coordinator wiring: all 18 Specs registered with frozen shapes.
    // Pre-wiring this throws IllegalArgumentException("unsupported primop …")
    // on the first name, which is the failing-first red.
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = Primops.spec(name);
      Primops.Spec local = localSpec(name);
      if (s.arity() != local.arity() || s.results() != local.results()
          || !s.argReps().equals(local.argReps())
          || !s.resultReps().equals(local.resultReps())) {
        throw new AssertionError("registered shape skew " + name);
      }
      System.out.println("ok registered-" + name);
    }
    System.out.println("offaddr-registered 18");
  }

  /** Run frontend/compiler output per native corpus line (reg_suite haskell-diff). */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var jarEntry = entries.nextElement();
        if (!jarEntry.isDirectory()) {
          try (var input = jar.getInputStream(jarEntry)) {
            files.put(jarEntry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("OffAddrEntry", "entry", 1, List.of("int"), List.of("int"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      String[] parts = line.split(" ");
      long arg = Long.parseLong(parts[0]);
      long expected = Long.parseLong(parts[1]);
      Fiber fiber = new Fiber(100_000, 1000, true);
      silent(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = arg;
      fiber.next = entry;
      silent(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      silent(fiber.w[0] == expected, "native/JVM mismatch: " + line + " got " + fiber.w[0]);
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    silent(count == 41, "incomplete native corpus: " + count);
  }

  private static void silent(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    String mode = args.length == 0 ? "family" : args[0];
    if (mode.equals("family")) {
      familyMode();
    } else if (mode.equals("registered")) {
      registeredMode();
    } else {
      throw new IllegalArgumentException("unknown mode " + mode);
    }
  }
}

