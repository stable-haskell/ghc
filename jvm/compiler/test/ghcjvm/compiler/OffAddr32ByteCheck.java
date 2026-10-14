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
 * Focused OffAddr 32-bit byte-offset slice check (Goal 0024 P7, BUILD policy):
 * the 12 {@code Word8OffAddrAs*} byte-offset read/write/index emitters plus
 * {@code indexWideCharOffAddr#} (element index) over frozen {@code Addr} helpers.
 *
 * <p>Modes: {@code family} (default) emits the production {@link
 * OffAddr32ByteFamily} emitters through local Specs (frozen shapes, not live
 * registration) with relocated slots and decoys, verifies each stub, and runs
 * positive, element-vs-byte, unaligned, LE, Int32-sign, float-bits, and
 * fail-closed negative cases. {@code registered} proves live {@code Primops.spec}
 * shapes and admission (post-coordinator wiring; fails on the parent with the
 * admission refusal, which is the failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.OffAddr32ByteCheck [family|registered]}.
 * Native access: FFM requires {@code --enable-native-access=ALL-UNNAMED}
 * on the launching JVM where the test runner confines modules.
 */
public final class OffAddr32ByteCheck {
  private OffAddr32ByteCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "readWord8OffAddrAsWideChar#", "writeWord8OffAddrAsWideChar#",
      "indexWord8OffAddrAsWideChar#",
      "readWord8OffAddrAsInt32#", "writeWord8OffAddrAsInt32#",
      "indexWord8OffAddrAsInt32#",
      "readWord8OffAddrAsWord32#", "writeWord8OffAddrAsWord32#",
      "indexWord8OffAddrAsWord32#",
      "readWord8OffAddrAsFloat#", "writeWord8OffAddrAsFloat#",
      "indexWord8OffAddrAsFloat#",
      "indexWideCharOffAddr#");

  private static void familyIdentity() {
    OffAddr32ByteFamily family = new OffAddr32ByteFamily();
    check("family-identity", family.id().equals("offaddr32byte"));
    check("family-13-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Primops.Spec localSpec(String name) {
    OffAddr32ByteFamily family = new OffAddr32ByteFamily();
    Primops.Emitter e = family.emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return switch (name) {
      case "readWord8OffAddrAsWideChar#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD), e);
      case "writeWord8OffAddrAsWideChar#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.WORD, Rep.VOID), List.of(Rep.VOID), e);
      case "indexWord8OffAddrAsWideChar#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD), e);
      case "readWord8OffAddrAsInt32#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT32), e);
      case "writeWord8OffAddrAsInt32#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.INT32, Rep.VOID), List.of(Rep.VOID), e);
      case "indexWord8OffAddrAsInt32#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT32), e);
      case "readWord8OffAddrAsWord32#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.WORD32), e);
      case "writeWord8OffAddrAsWord32#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.WORD32, Rep.VOID), List.of(Rep.VOID), e);
      case "indexWord8OffAddrAsWord32#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD32), e);
      case "readWord8OffAddrAsFloat#" -> new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.FLOAT), e);
      case "writeWord8OffAddrAsFloat#" -> new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.FLOAT, Rep.VOID), List.of(Rep.VOID), e);
      case "indexWord8OffAddrAsFloat#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.FLOAT), e);
      case "indexWideCharOffAddr#" -> new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.WORD), e);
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
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr32ByteReadStub" + tag);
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
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr32ByteWriteStub" + tag);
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

  private static void wideCharGroup() throws Throwable {
    MethodHandle rdW = emitRead("RWideChar", localSpec("readWord8OffAddrAsWideChar#"));
    MethodHandle wrW = emitWrite("WWideChar", localSpec("writeWord8OffAddrAsWideChar#"));
    MethodHandle ixW = emitRead("IWideChar", localSpec("indexWord8OffAddrAsWideChar#"));
    MethodHandle ixElem = emitRead("IWideElem", localSpec("indexWideCharOffAddr#"));
    // Byte-offset positives: LE, no scaling, zero extension, truncation, unaligned.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // U+1F600 at byte offset 0: LE bytes 00 F6 01 00.
      write(wrW, base, 0, 0x1F600L);
      check("widechar-1f600-roundtrip", read(rdW, base, 0) == 0x1F600L);
      check("widechar-1f600-index", read(ixW, base, 0) == 0x1F600L);
      check("widechar-1f600-le", seg.getByte(0) == (byte) 0x00
          && seg.getByte(1) == (byte) 0xF6 && seg.getByte(2) == (byte) 0x01
          && seg.getByte(3) == (byte) 0x00);
      check("widechar-1f600-neighbors", seg.getByte(4) == (byte) 0x5a);
      // Byte offset 1 touches bytes 1..4 (no x4 scaling).
      fill(seg, 0x5a);
      write(wrW, base, 1, 0x41424344L);
      check("widechar-byte-offset1", seg.getByte(0) == (byte) 0x5a
          && seg.getByte(1) == (byte) 0x44 && seg.getByte(2) == (byte) 0x43
          && seg.getByte(3) == (byte) 0x42 && seg.getByte(4) == (byte) 0x41
          && seg.getByte(5) == (byte) 0x5a);
      check("widechar-byte-offset1-read", read(rdW, base, 1) == 0x41424344L);
      // High-bit zero extension (mask, not sign): 0xFFFFFFFF -> 4294967295.
      write(wrW, base, 0, 0xFFFFFFFFL);
      check("widechar-ffff-zero", read(rdW, base, 0) == 4294967295L);
      check("widechar-ffff-index", read(ixW, base, 0) == 4294967295L);
      // Truncation: high 32 ignored.
      write(wrW, base, 8, 0x1234567887654321L);
      check("widechar-truncate", read(rdW, base, 8) == 0x87654321L);
      // Unaligned: base 1 + offset 1 -> byte 2.
      fill(seg, 0);
      write(wrW, seg.addr(1), 1, 0x0A0B0C0DL);
      check("widechar-unaligned-base1-off1", seg.getByte(2) == (byte) 0x0D
          && seg.getByte(3) == (byte) 0x0C && seg.getByte(4) == (byte) 0x0B
          && seg.getByte(5) == (byte) 0x0A);
      check("widechar-unaligned-read", read(rdW, seg.addr(1), 1) == 0x0A0B0C0DL);
      // Legal negative offset: base 8 + offset -4 -> byte 4.
      fill(seg, 0);
      write(wrW, seg.addr(8), -4, 0x1234L);
      check("widechar-legal-negative-off", seg.getByte(4) == (byte) 0x34
          && seg.getByte(5) == (byte) 0x12);
      check("widechar-legal-negative-read", read(rdW, seg.addr(8), -4) == 0x1234L);
      // Index purity: same load as read.
      for (long o = 0; o < 4; o++) {
        write(wrW, base, o * 4, 0x100 + o);
      }
      for (long o = 0; o < 4; o++) {
        check("widechar-index-eq-read-" + o, read(ixW, base, o * 4) == read(rdW, base, o * 4));
      }
    }
    // Element indexWideCharOffAddr#: index scales x4 (R-32).
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Byte write at offset 4, element read at index 1: alias (bytes 4..7).
      write(wrW, base, 4, 0x1F601L);
      check("widechar-elem-alias", read(ixElem, base, 1) == 0x1F601L);
      check("widechar-elem-le", seg.getByte(4) == (byte) 0x01
          && seg.getByte(5) == (byte) 0xF6 && seg.getByte(6) == (byte) 0x01
          && seg.getByte(7) == (byte) 0x00);
      check("widechar-elem-neighbors", seg.getByte(3) == (byte) 0x5a
          && seg.getByte(8) == (byte) 0x5a);
      // Element index 0 reads bytes 0..3; byte offset 0 and element 0 agree there.
      write(wrW, base, 0, 0x42L);
      check("widechar-elem0-eq-byte0", read(ixElem, base, 0) == read(rdW, base, 0));
      // Element unaligned: base 1 + index 1 -> byte 5.
      fill(seg, 0);
      write(wrW, seg.addr(1), 4, 0x0A0B0C0DL);
      check("widechar-elem-unaligned", read(ixElem, seg.addr(1), 1) == 0x0A0B0C0DL);
    }
    // Fail-closed: span, overflow, profiles. Writes leave memory unchanged.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      try {
        read(rdW, base, 16);
        throw new AssertionError("widechar-past-end-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-past-end-read", true);
      }
      try {
        write(wrW, base, 16, 1);
        throw new AssertionError("widechar-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-past-end-write", true);
      }
      try {
        read(ixW, base, 16);
        throw new AssertionError("widechar-past-end-index did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-past-end-index", true);
      }
      try {
        read(rdW, seg.addr(13), 0);
        throw new AssertionError("widechar-short-span did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-short-span", true);
      }
      try {
        write(wrW, seg.addr(13), 0, 1);
        throw new AssertionError("widechar-short-span-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-short-span-write", true);
      }
      try {
        read(rdW, base, -1);
        throw new AssertionError("widechar-negative did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-negative", true);
      }
      // Add overflow: base near MAX + offset 1.
      try (NativeSegment big = new NativeSegment(16)) {
        Addr nearMax = big.addr(0).plus(Long.MAX_VALUE);
        try {
          read(rdW, nearMax, 1);
          throw new AssertionError("widechar-add-overflow did not refuse");
        } catch (IndexOutOfBoundsException | IllegalStateException expected) {
          check("widechar-add-overflow", true);
        }
      }
      // Element arms: past-end index 4, mul overflow.
      try {
        read(ixElem, base, 4);
        throw new AssertionError("widechar-elem-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-elem-past-end", true);
      }
      try {
        read(ixElem, base, Long.MAX_VALUE);
        throw new AssertionError("widechar-elem-mul-overflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-elem-mul-overflow", true);
      }
      try {
        read(ixElem, base, Long.MIN_VALUE);
        throw new AssertionError("widechar-elem-mul-underflow did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("widechar-elem-mul-underflow", true);
      }
      for (int i = 0; i < 16; i++) {
        if (seg.getByte(i) != (byte) 0x5a) {
          throw new AssertionError("widechar-refused-write-mutated-" + i);
        }
      }
      check("widechar-refused-writes-unchanged", true);
    }
    try {
      read(rdW, Addr.pure(0), 0);
      throw new AssertionError("widechar-pure did not refuse");
    } catch (IllegalStateException expected) {
      check("widechar-pure-refused", true);
    }
    try {
      write(wrW, Addr.staticBytes(new byte[8]), 0, 1);
      throw new AssertionError("widechar-static did not refuse");
    } catch (IllegalStateException expected) {
      check("widechar-static-refused", true);
    }
    NativeSegment cs = new NativeSegment(8);
    Addr c = cs.addr(0);
    cs.close();
    try {
      read(ixElem, c, 0);
      throw new AssertionError("widechar-elem-closed did not refuse");
    } catch (IllegalStateException expected) {
      check("widechar-elem-closed-refused", true);
    }
  }

  private static void int32Word32Group() throws Throwable {
    MethodHandle rdS = emitRead("RWord8Int32", localSpec("readWord8OffAddrAsInt32#"));
    MethodHandle wrS = emitWrite("WWord8Int32", localSpec("writeWord8OffAddrAsInt32#"));
    MethodHandle ixS = emitRead("IWord8Int32", localSpec("indexWord8OffAddrAsInt32#"));
    MethodHandle rdU = emitRead("RWord8Word32", localSpec("readWord8OffAddrAsWord32#"));
    MethodHandle wrU = emitWrite("WWord8Word32", localSpec("writeWord8OffAddrAsWord32#"));
    MethodHandle ixU = emitRead("IWord8Word32", localSpec("indexWord8OffAddrAsWord32#"));
    // Byte-offset positives: LE, no scaling, sign/zero extension, truncation, unaligned.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Offset 2 -> bytes 2..5 (byte, NOT element x4), LE 0x01020304.
      write(wrS, base, 2, 0x01020304L);
      check("int32-byte-offset2", seg.getByte(2) == (byte) 0x04
          && seg.getByte(3) == (byte) 0x03 && seg.getByte(4) == (byte) 0x02
          && seg.getByte(5) == (byte) 0x01);
      check("int32-byte-neighbors", seg.getByte(1) == (byte) 0x5a
          && seg.getByte(6) == (byte) 0x5a && seg.getByte(8) == (byte) 0x5a);
      check("int32-byte-roundtrip-signed", read(rdS, base, 2) == 0x01020304L);
      check("int32-byte-roundtrip-unsigned", read(rdU, base, 2) == 0x01020304L);
      check("int32-byte-index-eq", read(ixS, base, 2) == read(rdS, base, 2)
          && read(ixU, base, 2) == read(rdU, base, 2));
      // Sign vs zero extension.
      write(wrS, base, 0, 0xFFFFFFFFL);
      check("int32-ffff-signed", read(rdS, base, 0) == -1L);
      check("int32-ffff-unsigned", read(rdU, base, 0) == 4294967295L);
      check("int32-ffff-index-signed", read(ixS, base, 0) == -1L);
      check("int32-ffff-index-unsigned", read(ixU, base, 0) == 4294967295L);
      write(wrU, base, 4, 0x80000000L);
      check("word32-8000-signed", read(rdS, base, 4) == -2147483648L);
      check("word32-8000-unsigned", read(rdU, base, 4) == 2147483648L);
      // Truncation: high 32 ignored.
      write(wrS, base, 8, 0x1234567887654321L);
      check("int32-truncate", read(rdU, base, 8) == 0x87654321L);
      check("int32-truncate-signed", read(rdS, base, 8) == (long) 0x87654321);
      // Unaligned: base 1 + offset 1 -> byte 2.
      fill(seg, 0);
      write(wrU, seg.addr(1), 1, 0x0A0B0C0DL);
      check("int32-unaligned-base1-off1", seg.getByte(2) == (byte) 0x0D
          && seg.getByte(3) == (byte) 0x0C && seg.getByte(4) == (byte) 0x0B
          && seg.getByte(5) == (byte) 0x0A);
      check("int32-unaligned-read", read(rdU, seg.addr(1), 1) == 0x0A0B0C0DL);
      check("int32-unaligned-signed", read(rdS, seg.addr(1), 1) == 0x0A0B0C0DL);
      // Legal negative offset: base 8 + offset -4 -> byte 4.
      fill(seg, 0);
      write(wrS, seg.addr(8), -4, 0x1234L);
      check("int32-legal-negative-off", seg.getByte(4) == (byte) 0x34
          && seg.getByte(5) == (byte) 0x12);
      check("int32-legal-negative-read", read(rdS, seg.addr(8), -4) == 0x1234L);
      // Index purity across lanes.
      for (long o = 0; o < 4; o++) {
        write(wrS, base, o * 4, -100 - o);
      }
      for (long o = 0; o < 4; o++) {
        check("int32-index-eq-read-" + o, read(ixS, base, o * 4) == read(rdS, base, o * 4)
            && read(ixU, base, o * 4) == read(rdU, base, o * 4));
      }
    }
    // Fail-closed: span, add overflow, profiles. Writes leave memory unchanged.
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      try {
        read(rdS, base, 16);
        throw new AssertionError("int32-past-end-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-past-end-read", true);
      }
      try {
        write(wrS, base, 16, 1);
        throw new AssertionError("int32-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-past-end-write", true);
      }
      try {
        read(rdU, seg.addr(13), 0);
        throw new AssertionError("word32-short-span-read did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("word32-short-span-read", true);
      }
      try {
        write(wrU, seg.addr(13), 0, 1);
        throw new AssertionError("word32-short-span-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("word32-short-span-write", true);
      }
      try {
        read(rdS, base, -1);
        throw new AssertionError("int32-negative-span did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-negative-span", true);
      }
      try (NativeSegment big = new NativeSegment(16)) {
        Addr nearMax = big.addr(0).plus(Long.MAX_VALUE);
        try {
          read(rdS, nearMax, 1);
          throw new AssertionError("int32-add-overflow did not refuse");
        } catch (IndexOutOfBoundsException | IllegalStateException expected) {
          check("int32-add-overflow", true);
        }
      }
      try {
        read(ixS, base, 16);
        throw new AssertionError("int32-index-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("int32-index-past-end", true);
      }
      try {
        read(ixU, base, 16);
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
    MethodHandle rdF = emitRead("RWord8Float", localSpec("readWord8OffAddrAsFloat#"));
    MethodHandle wrF = emitWrite("WWord8Float", localSpec("writeWord8OffAddrAsFloat#"));
    MethodHandle ixF = emitRead("IWord8Float", localSpec("indexWord8OffAddrAsFloat#"));
    MethodHandle rdU = emitRead("RWord8UForFloat", localSpec("readWord8OffAddrAsWord32#"));
    // Bit-exact vectors: raw bits preserved, incl -0.0 vs +0.0 and NaNs.
    // Oracle uses Float.intBitsToFloat (bit reinterpret, no arithmetic).
    long[] bits = {
      0x3F800000L, 0xBF800000L, 0x00000000L, 0x80000000L,
      0x7F800000L, 0xFF800000L, 0x7FC00000L, 0x7F800001L,
      0x40490FDBL, 0xC0490FDBL, 0x00000001L, 0xFFFFFFFFL,
    };
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      for (int i = 0; i < bits.length; i++) {
        long off = (long) i * 4;
        write(wrF, base, off, bits[i]);
        long got = read(rdF, base, off);
        check("float-bitexact-" + Long.toHexString(bits[i]), got == bits[i]);
        check("float-index-eq-" + i, read(ixF, base, off) == bits[i]);
        check("float-word32-alias-" + i, read(rdU, base, off) == bits[i]);
        float f = Float.intBitsToFloat((int) bits[i]);
        int back = Float.floatToRawIntBits(f);
        check("float-oracle-roundtrip-" + i, (back & 0xFFFFFFFFL) == bits[i]);
      }
      // LE layout: 1.0f = 0x3F800000 -> bytes 00 00 80 3F.
      fill(seg, 0);
      write(wrF, base, 0, 0x3F800000L);
      check("float-le-1.0", seg.getByte(0) == (byte) 0x00 && seg.getByte(1) == (byte) 0x00
          && seg.getByte(2) == (byte) 0x80 && seg.getByte(3) == (byte) 0x3F);
      // Byte offset (no scaling): offset 1 -> bytes 1..4, byte 0 untouched.
      fill(seg, 0x5a);
      write(wrF, base, 1, 0x40490FDBL);
      check("float-byte-offset1", seg.getByte(0) == (byte) 0x5a
          && seg.getByte(1) == (byte) 0xDB && seg.getByte(2) == (byte) 0x0F
          && seg.getByte(3) == (byte) 0x49 && seg.getByte(4) == (byte) 0x40
          && seg.getByte(5) == (byte) 0x5a);
      // Unaligned: base 1 + offset 1 -> byte 2.
      fill(seg, 0);
      write(wrF, seg.addr(1), 1, 0x3F800000L);
      check("float-unaligned", seg.getByte(2) == (byte) 0x00
          && seg.getByte(5) == (byte) 0x3F);
      check("float-unaligned-read", read(rdF, seg.addr(1), 1) == 0x3F800000L);
      // Legal negative offset: base 8 + offset -4 -> byte 4.
      fill(seg, 0);
      write(wrF, seg.addr(8), -4, 0xBF800000L);
      check("float-legal-negative", read(rdF, seg.addr(8), -4) == 0xBF800000L);
    }
    // Fail-closed mirrors the 32-bit word path (same helper).
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      try {
        read(rdF, base, 16);
        throw new AssertionError("float-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-past-end", true);
      }
      try {
        write(wrF, base, 16, 0x3F800000L);
        throw new AssertionError("float-past-end-write did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-past-end-write", true);
      }
      try {
        read(rdF, seg.addr(13), 0);
        throw new AssertionError("float-short-span did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-short-span", true);
      }
      try (NativeSegment big = new NativeSegment(16)) {
        Addr nearMax = big.addr(0).plus(Long.MAX_VALUE);
        try {
          read(rdF, nearMax, 1);
          throw new AssertionError("float-add-overflow did not refuse");
        } catch (IndexOutOfBoundsException | IllegalStateException expected) {
          check("float-add-overflow", true);
        }
      }
      try {
        read(ixF, base, 16);
        throw new AssertionError("float-index-past-end did not refuse");
      } catch (IndexOutOfBoundsException expected) {
        check("float-index-past-end", true);
      }
      check("float-refused-unchanged", seg.getByte(15) == (byte) 0x5a);
    }
    try {
      read(rdF, Addr.pure(0), 0);
      throw new AssertionError("float-pure did not refuse");
    } catch (IllegalStateException expected) {
      check("float-pure-refused", true);
    }
    NativeSegment cs = new NativeSegment(8);
    Addr c = cs.addr(0);
    cs.close();
    try {
      write(wrF, c, 0, 0x3F800000L);
      throw new AssertionError("float-closed did not refuse");
    } catch (IllegalStateException expected) {
      check("float-closed-refused", true);
    }
  }

  private static void elementVsByte() throws Throwable {
    MethodHandle wrByte = emitWrite("EVBByte", localSpec("writeWord8OffAddrAsWord32#"));
    MethodHandle rdByte = emitRead("EVBRByte", localSpec("readWord8OffAddrAsWord32#"));
    MethodHandle ixByte = emitRead("EVBIByte", localSpec("indexWord8OffAddrAsWord32#"));
    MethodHandle ixElem = emitRead("EVBIElem", localSpec("indexWideCharOffAddr#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Byte offset 1 touches bytes 1..4 (x1); element index 1 is bytes 4..7 (x4).
      write(wrByte, base, 1, 0x11223344L);
      check("evb-byte1-layout", seg.getByte(0) == 0
          && (seg.getByte(1) & 0xFF) == 0x44 && (seg.getByte(2) & 0xFF) == 0x33
          && (seg.getByte(3) & 0xFF) == 0x22 && (seg.getByte(4) & 0xFF) == 0x11
          && seg.getByte(5) == 0);
      // Element views of the same bytes: index 0 = bytes 0..3, index 1 = bytes 4..7.
      check("evb-elem0-sees-low3", read(ixElem, base, 0) == 0x22334400L);
      check("evb-elem1-sees-high1", read(ixElem, base, 1) == 0x00000011L);
      // Byte read/index at offset 1 round-trip the full word.
      check("evb-byte-roundtrip", read(rdByte, base, 1) == 0x11223344L);
      check("evb-byte-index-eq", read(ixByte, base, 1) == 0x11223344L);
      // Alias: byte offset 4 and element index 1 are the same 4 bytes.
      fill(seg, 0);
      write(wrByte, base, 4, 0xAABBCCDDL);
      check("evb-alias-elem1", read(ixElem, base, 1) == 0xAABBCCDDL);
      check("evb-alias-byte4", read(rdByte, base, 4) == 0xAABBCCDDL);
      // Distinct: byte offset 1 (byte 1) vs element index 1 (byte 4).
      fill(seg, 0);
      write(wrByte, base, 1, 0x01020304L);
      check("evb-distinct", (seg.getByte(1) & 0xFF) == 0x04
          && (seg.getByte(4) & 0xFF) == 0x01
          && read(ixElem, base, 1) == 0x00000001L
          && read(rdByte, base, 1) == 0x01020304L);
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    wideCharGroup();
    int32Word32Group();
    floatGroup();
    elementVsByte();
    System.out.println("offaddr32byte-checks " + checks);
  }

  private static void registeredMode() {
    // Post-coordinator wiring: all 13 Specs registered with frozen shapes.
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
    System.out.println("offaddr32byte-registered 13");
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
    Info entry = linker.link("OffAddr32ByteEntry", "entry", 1, List.of("int"), List.of("int"));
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
    silent(count == 16, "incomplete native corpus: " + count);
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
