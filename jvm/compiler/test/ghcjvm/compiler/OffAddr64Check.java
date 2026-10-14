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
 * Focused 64-bit OffAddr slice check (Goal 0024 P6, BUILD policy): the 30
 * element and Word8As read/write/index emitters over frozen {@code Addr}
 * helpers.
 *
 * <p>Modes: {@code family} (default) emits the production {@link
 * OffAddr64Family} emitters through local Specs (frozen shapes, not live
 * registration) with relocated slots and decoys, verifies each stub, and
 * runs positive, element-vs-byte, unaligned, LE, signed/unsigned,
 * double bit-pattern, and fail-closed negative cases. {@code registered}
 * proves live {@code Primops.spec} shapes and admission (post-coordinator
 * wiring; fails on the parent with the admission refusal, which is the
 * failing-first red).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <classes> ghcjvm.compiler.OffAddr64Check [family|registered]}.
 * Native access: FFM requires {@code --enable-native-access=ALL-UNNAMED}
 * on the launching JVM where the test runner confines modules.
 */
public final class OffAddr64Check {
  private OffAddr64Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "readIntOffAddr#", "writeIntOffAddr#", "indexIntOffAddr#",
      "readWordOffAddr#", "writeWordOffAddr#", "indexWordOffAddr#",
      "readInt64OffAddr#", "writeInt64OffAddr#", "indexInt64OffAddr#",
      "readWord64OffAddr#", "writeWord64OffAddr#", "indexWord64OffAddr#",
      "readDoubleOffAddr#", "writeDoubleOffAddr#", "indexDoubleOffAddr#",
      "readWord8OffAddrAsInt#", "writeWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#",
      "readWord8OffAddrAsWord#", "writeWord8OffAddrAsWord#", "indexWord8OffAddrAsWord#",
      "readWord8OffAddrAsInt64#", "writeWord8OffAddrAsInt64#", "indexWord8OffAddrAsInt64#",
      "readWord8OffAddrAsWord64#", "writeWord8OffAddrAsWord64#", "indexWord8OffAddrAsWord64#",
      "readWord8OffAddrAsDouble#", "writeWord8OffAddrAsDouble#", "indexWord8OffAddrAsDouble#");

  private static void familyIdentity() {
    OffAddr64Family family = new OffAddr64Family();
    check("family-identity", family.id().equals("offaddr64"));
    check("family-30-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
  }

  private static Rep laneOf(String name) {
    String base = name;
    if (base.startsWith("read")) {
      base = base.substring("read".length());
    } else if (base.startsWith("write")) {
      base = base.substring("write".length());
    } else if (base.startsWith("index")) {
      base = base.substring("index".length());
    } else {
      throw new AssertionError("unexpected " + name);
    }
    if (base.startsWith("Word8OffAddrAs")) {
      base = base.substring("Word8OffAddrAs".length());
    } else if (base.endsWith("OffAddr#")) {
      base = base.substring(0, base.length() - "OffAddr#".length());
    } else {
      throw new AssertionError("unexpected " + name);
    }
    if (base.endsWith("#")) {
      base = base.substring(0, base.length() - 1);
    }
    return switch (base) {
      case "Int" -> Rep.INT;
      case "Word" -> Rep.WORD;
      case "Int64" -> Rep.INT64;
      case "Word64" -> Rep.WORD64;
      case "Double" -> Rep.DOUBLE;
      default -> throw new AssertionError("unexpected lane " + name);
    };
  }

  private static Primops.Spec localSpec(String name) {
    OffAddr64Family family = new OffAddr64Family();
    Primops.Emitter e = family.emitters().get(name);
    if (e == null) {
      throw new AssertionError("missing emitter " + name);
    }
    Rep lane = laneOf(name);
    if (name.startsWith("read")) {
      return new Primops.Spec(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, lane), e);
    } else if (name.startsWith("write")) {
      return new Primops.Spec(4, 1,
          List.of(Rep.ADDR, Rep.INT, lane, Rep.VOID), List.of(Rep.VOID), e);
    } else if (name.startsWith("index")) {
      return new Primops.Spec(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(lane), e);
    }
    throw new AssertionError("unexpected " + name);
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
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr64ReadStub" + tag);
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
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OffAddr64WriteStub" + tag);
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

  private static final class Stubs {
    final MethodHandle read;
    final MethodHandle write;
    final MethodHandle index;
    Stubs(MethodHandle read, MethodHandle write, MethodHandle index) {
      this.read = read;
      this.write = write;
      this.index = index;
    }
  }

  private static Stubs stubs(String tag, String rd, String wr, String ix) throws Exception {
    return new Stubs(emitRead("R" + tag, localSpec(rd)),
        emitWrite("W" + tag, localSpec(wr)), emitRead("I" + tag, localSpec(ix)));
  }

  private static void elementGroup() throws Throwable {
    Stubs i = stubs("Int64", "readIntOffAddr#", "writeIntOffAddr#", "indexIntOffAddr#");
    Stubs w = stubs("Word64", "readWordOffAddr#", "writeWordOffAddr#", "indexWordOffAddr#");
    Stubs i64 = stubs("I64", "readInt64OffAddr#", "writeInt64OffAddr#", "indexInt64OffAddr#");
    Stubs w64 = stubs("W64", "readWord64OffAddr#", "writeWord64OffAddr#", "indexWord64OffAddr#");
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Index 1 -> bytes 8..15 (element x8), LE 0x0102030405060708.
      write(i64.write, base, 1, 0x0102030405060708L);
      check("int64-scaled-index", seg.getByte(8) == (byte) 0x08
          && seg.getByte(9) == (byte) 0x07 && seg.getByte(10) == (byte) 0x06
          && seg.getByte(11) == (byte) 0x05 && seg.getByte(12) == (byte) 0x04
          && seg.getByte(13) == (byte) 0x03 && seg.getByte(14) == (byte) 0x02
          && seg.getByte(15) == (byte) 0x01);
      check("int64-neighbors", seg.getByte(7) == (byte) 0x5a && seg.getByte(16) == (byte) 0x5a
          && seg.getByte(1) == (byte) 0x5a);
      check("int64-roundtrip", read(i64.read, base, 1) == 0x0102030405060708L);
      // All five lanes share the 8-byte cells: alias reads agree bitwise.
      check("lanes-alias-int", read(i.read, base, 1) == 0x0102030405060708L);
      check("lanes-alias-word", read(w.read, base, 1) == 0x0102030405060708L);
      check("lanes-alias-word64", read(w64.read, base, 1) == 0x0102030405060708L);
      // Index purity: same load as read (F-P1) on every lane.
      check("int-index-eq-read", read(i.index, base, 1) == read(i.read, base, 1));
      check("word-index-eq-read", read(w.index, base, 1) == read(w.read, base, 1));
      check("int64-index-eq-read", read(i64.index, base, 1) == read(i64.read, base, 1));
      check("word64-index-eq-read", read(w64.index, base, 1) == read(w64.read, base, 1));
      // Signed vs unsigned readings of shared bit patterns (64-bit lanes
      // preserve all bits; Int/Word differ only in interpretation).
      write(i.write, base, 0, -1L);
      check("int-ffff-signed", read(i.read, base, 0) == -1L);
      check("int64-ffff-signed", read(i64.read, base, 0) == -1L);
      check("word-ffff-unsigned", Long.toUnsignedString(read(w.read, base, 0))
          .equals("18446744073709551615"));
      check("word64-ffff-unsigned", Long.toUnsignedString(read(w64.read, base, 0))
          .equals("18446744073709551615"));
      check("word-index-ffff", Long.toUnsignedString(read(w.index, base, 0))
          .equals("18446744073709551615"));
      write(w64.write, base, 2, 0x8000000000000000L);
      check("int64-min-signed", read(i64.read, base, 2) == Long.MIN_VALUE);
      check("word64-min-unsigned", Long.toUnsignedString(read(w64.read, base, 2))
          .equals("9223372036854775808"));
      check("int-min-signed", read(i.read, base, 2) == Long.MIN_VALUE);
      // Full-width round-trips incl Long.MIN_VALUE / Long.MAX_VALUE.
      long[] corners = {Long.MIN_VALUE, Long.MAX_VALUE, 0L, 1L, -2L, 0x7FFFFFFFFFFFFFFFL};
      for (int k = 0; k < corners.length; k++) {
        write(i.write, base, 0, corners[k]);
        check("int-corner-" + k, read(i.read, base, 0) == corners[k]
            && read(i.index, base, 0) == corners[k]);
        write(w64.write, base, 3, corners[k]);
        check("word64-corner-" + k, read(w64.read, base, 3) == corners[k]
            && read(w64.index, base, 3) == corners[k]);
      }
      // Unaligned: base 1 + index 1 -> byte 9.
      fill(seg, 0);
      write(w.write, seg.addr(1), 1, 0x0A0B0C0D0E0F1011L);
      check("int64-unaligned-base1-ix1", seg.getByte(9) == (byte) 0x11
          && seg.getByte(10) == (byte) 0x10 && seg.getByte(15) == (byte) 0x0B
          && seg.getByte(16) == (byte) 0x0A);
      check("int64-unaligned-read", read(w.read, seg.addr(1), 1) == 0x0A0B0C0D0E0F1011L);
      check("int64-unaligned-index", read(w.index, seg.addr(1), 1) == 0x0A0B0C0D0E0F1011L);
      // Legal negative index: base 16 + index -1 -> byte 8.
      fill(seg, 0);
      write(i64.write, seg.addr(16), -1, 0x1122334455667788L);
      check("int64-legal-negative-index", seg.getByte(8) == (byte) 0x88
          && seg.getByte(15) == (byte) 0x11);
      check("int64-legal-negative-read",
          read(i64.read, seg.addr(16), -1) == 0x1122334455667788L);
    }
  }

  private static void word8AsGroup() throws Throwable {
    Stubs ai = stubs("AsInt", "readWord8OffAddrAsInt#",
        "writeWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#");
    Stubs aw = stubs("AsWord", "readWord8OffAddrAsWord#",
        "writeWord8OffAddrAsWord#", "indexWord8OffAddrAsWord#");
    Stubs ai64 = stubs("AsI64", "readWord8OffAddrAsInt64#",
        "writeWord8OffAddrAsInt64#", "indexWord8OffAddrAsInt64#");
    Stubs aw64 = stubs("AsW64", "readWord8OffAddrAsWord64#",
        "writeWord8OffAddrAsWord64#", "indexWord8OffAddrAsWord64#");
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Byte offset, no scaling: offset 1 -> bytes 1..8, LE.
      write(ai64.write, base, 1, 0x0102030405060708L);
      check("as64-byte-offset", seg.getByte(1) == (byte) 0x08
          && seg.getByte(2) == (byte) 0x07 && seg.getByte(7) == (byte) 0x02
          && seg.getByte(8) == (byte) 0x01);
      check("as64-neighbors", seg.getByte(0) == (byte) 0x5a && seg.getByte(9) == (byte) 0x5a);
      check("as64-roundtrip", read(ai64.read, base, 1) == 0x0102030405060708L);
      // Lane aliases agree bitwise; index agrees with read (F-P1).
      check("as-lanes-alias", read(ai.read, base, 1) == 0x0102030405060708L
          && read(aw.read, base, 1) == 0x0102030405060708L
          && read(aw64.read, base, 1) == 0x0102030405060708L);
      check("as-index-eq", read(ai.index, base, 1) == read(ai.read, base, 1)
          && read(aw.index, base, 1) == read(aw.read, base, 1)
          && read(ai64.index, base, 1) == read(ai64.read, base, 1)
          && read(aw64.index, base, 1) == read(aw64.read, base, 1));
      // Signed vs unsigned readings of the all-ones pattern.
      write(ai.write, base, 16, -1L);
      check("as-int-signed", read(ai.read, base, 16) == -1L);
      check("as-word-unsigned", Long.toUnsignedString(read(aw.read, base, 16))
          .equals("18446744073709551615"));
      // Base+offset: base 1 + offset 1 = byte 2.
      fill(seg, 0);
      write(aw.write, seg.addr(1), 1, 0xA1A2A3A4A5A6A7A8L);
      check("as-base-plus-off", seg.getByte(2) == (byte) 0xA8
          && seg.getByte(9) == (byte) 0xA1);
      check("as-base-plus-read", read(aw.read, seg.addr(1), 1) == 0xA1A2A3A4A5A6A7A8L);
      // Unaligned odd byte offsets work (F-E1).
      for (long off = 0; off < 8; off++) {
        write(ai64.write, base, off, 0x1000000000000000L + off);
        check("as-unaligned-" + off,
            read(ai64.read, base, off) == 0x1000000000000000L + off
                && read(ai64.index, base, off) == 0x1000000000000000L + off);
      }
      // Legal negative offset: base 8 + offset -8 -> byte 0.
      fill(seg, 0);
      write(aw64.write, seg.addr(8), -8, 0x1122334455667788L);
      check("as-legal-negative", seg.getByte(0) == (byte) 0x88
          && read(aw64.read, seg.addr(8), -8) == 0x1122334455667788L);
    }
  }

  private static void doubleGroup() throws Throwable {
    Stubs d = stubs("Double", "readDoubleOffAddr#",
        "writeDoubleOffAddr#", "indexDoubleOffAddr#");
    Stubs ad = stubs("AsDouble", "readWord8OffAddrAsDouble#",
        "writeWord8OffAddrAsDouble#", "indexWord8OffAddrAsDouble#");
    Stubs w64 = stubs("W64D", "readWord64OffAddr#",
        "writeWord64OffAddr#", "indexWord64OffAddr#");
    // Bit-exact vectors: raw bits preserved, incl +0.0 vs -0.0,
    // subnormals, infinities, and NaNs. Oracle uses
    // Double.longBitsToDouble / doubleToRawLongBits (bit reinterpret).
    long[] bits = {
      0x3FF0000000000000L, 0xBFF0000000000000L,
      0x0000000000000000L, 0x8000000000000000L,
      0x7FF0000000000000L, 0xFFF0000000000000L,
      0x7FF8000000000000L, 0x7FF0000000000001L,
      0x400921FB54442D18L, 0xC00921FB54442D18L,
      0x0000000000000001L, 0x000FFFFFFFFFFFFFL,
      0x0010000000000000L, 0xFFFFFFFFFFFFFFFFL,
    };
    try (NativeSegment seg = new NativeSegment(160)) {
      Addr base = seg.addr(0);
      for (int k = 0; k < bits.length; k++) {
        write(d.write, base, k, bits[k]);
        long got = read(d.read, base, k);
        check("double-bitexact-" + Long.toHexString(bits[k]), got == bits[k]);
        check("double-index-eq-" + k, read(d.index, base, k) == bits[k]);
        check("double-word64-alias-" + k, read(w64.read, base, k) == bits[k]);
        double f = Double.longBitsToDouble(bits[k]);
        long back = Double.doubleToRawLongBits(f);
        check("double-oracle-roundtrip-" + k, back == bits[k]);
        // Word8As twin at the same byte address aliases bitwise.
        check("double-as-alias-" + k, read(ad.read, base, (long) k * 8) == bits[k]);
        check("double-as-index-" + k, read(ad.index, base, (long) k * 8) == bits[k]);
      }
      // LE layout: 1.0 = 0x3FF0000000000000 -> 00 00 00 00 00 00 F0 3F.
      fill(seg, 0);
      write(d.write, base, 0, 0x3FF0000000000000L);
      check("double-le-1.0", seg.getByte(0) == (byte) 0x00 && seg.getByte(5) == (byte) 0x00
          && seg.getByte(6) == (byte) 0xF0 && seg.getByte(7) == (byte) 0x3F);
      // Element scaling: index 1 -> byte 8.
      fill(seg, 0x5a);
      write(d.write, base, 1, 0x400921FB54442D18L);
      check("double-scaled-index", seg.getByte(8) == (byte) 0x18
          && seg.getByte(15) == (byte) 0x40 && seg.getByte(1) == (byte) 0x5a);
      // Unaligned: base 1 + index 1 -> byte 9; Word8As odd offset 3.
      fill(seg, 0);
      write(d.write, seg.addr(1), 1, 0x3FF0000000000000L);
      check("double-unaligned", seg.getByte(9) == (byte) 0x00
          && seg.getByte(16) == (byte) 0x3F);
      check("double-unaligned-read",
          read(d.read, seg.addr(1), 1) == 0x3FF0000000000000L);
      write(ad.write, base, 3, 0xBFF0000000000000L);
      check("double-as-unaligned", read(ad.read, base, 3) == 0xBFF0000000000000L
          && read(ad.index, base, 3) == 0xBFF0000000000000L);
    }
  }

  private static void elementVsByte() throws Throwable {
    Stubs e = stubs("EVBE", "readInt64OffAddr#",
        "writeInt64OffAddr#", "indexInt64OffAddr#");
    Stubs b = stubs("EVBB", "readWord8OffAddrAsWord64#",
        "writeWord8OffAddrAsWord64#", "indexWord8OffAddrAsWord64#");
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Element index 1 touches bytes 8..15 (x8 scaling).
      write(e.write, base, 1, 0x0102030405060708L);
      check("evb-element-index1-bytes8to15", seg.getByte(8) == (byte) 0x08
          && seg.getByte(15) == (byte) 0x01 && seg.getByte(1) == 0);
      // Word8As offset 1 touches bytes 1..8 (no scaling): distinct cells.
      write(b.write, base, 1, 0x1112131415161718L);
      check("evb-byte-offset1-bytes1to8", seg.getByte(1) == (byte) 0x18
          && seg.getByte(8) == (byte) 0x11);
      // Element index 0 (bytes 0..7) aliases Word8As offset 0.
      fill(seg, 0);
      write(e.write, base, 0, 0xA1A2A3A4A5A6A7A8L);
      check("evb-alias-index0-off0", read(b.read, base, 0) == 0xA1A2A3A4A5A6A7A8L
          && read(b.index, base, 0) == 0xA1A2A3A4A5A6A7A8L);
      // Element index 1 (bytes 8..15) aliases Word8As offset 8.
      write(e.write, base, 1, 0x0B0C0D0E0F101112L);
      check("evb-alias-index1-off8", read(b.read, base, 8) == 0x0B0C0D0E0F101112L);
      write(b.write, base, 8, 0x2122232425262728L);
      check("evb-alias-writeback", read(e.read, base, 1) == 0x2122232425262728L
          && read(e.index, base, 1) == 0x2122232425262728L);
      // Element index 1 vs Word8As offset 1 are distinct (byte 8 vs byte 1).
      fill(seg, 0);
      write(e.write, base, 1, 0x0102030405060708L);
      write(b.write, base, 1, 0x1112131415161718L);
      check("evb-distinct", seg.getByte(1) == (byte) 0x18
          && seg.getByte(15) == (byte) 0x01 && seg.getByte(9) == (byte) 0x07);
    }
  }

  private static void negatives() throws Throwable {
    // Every one of the 30 emitters gets at least one OOB arm (F-B1).
    java.util.Map<String, MethodHandle> loads = new java.util.LinkedHashMap<>();
    java.util.Map<String, MethodHandle> stores = new java.util.LinkedHashMap<>();
    int tag = 0;
    for (String name : NAMES.stream().sorted().toList()) {
      String t = "N" + (tag++);
      if (name.startsWith("write")) {
        stores.put(name, emitWrite(t, localSpec(name)));
      } else {
        loads.put(name, emitRead(t, localSpec(name)));
      }
    }
    check("neg-all30-covered", loads.size() == 20 && stores.size() == 10);
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Past-end: element index 4 -> byte 32 (needs 32..39); byte offset 32.
      for (var en : loads.entrySet()) {
        boolean isElement = !en.getKey().contains("Word8OffAddrAs");
        long bad = isElement ? 4 : 32;
        try {
          read(en.getValue(), base, bad);
          throw new AssertionError("past-end-read did not refuse " + en.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("neg-past-end-read-x20", true);
      for (var en : stores.entrySet()) {
        boolean isElement = !en.getKey().contains("Word8OffAddrAs");
        long bad = isElement ? 4 : 32;
        try {
          write(en.getValue(), base, bad, 1);
          throw new AssertionError("past-end-write did not refuse " + en.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("neg-past-end-write-x10", true);
      // Short span: base 25, 8-byte access needs 25..32 (byte 32 OOB).
      for (var en : loads.entrySet()) {
        try {
          read(en.getValue(), seg.addr(25), 0);
          throw new AssertionError("short-span-read did not refuse " + en.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("neg-short-span-read-x20", true);
      for (var en : stores.entrySet()) {
        try {
          write(en.getValue(), seg.addr(25), 0, 1);
          throw new AssertionError("short-span-write did not refuse " + en.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("neg-short-span-write-x10", true);
      // Negative span: base 0 + index/offset -1 (byte -8 / byte -1).
      for (var en : loads.entrySet()) {
        try {
          read(en.getValue(), base, -1);
          throw new AssertionError("negative-span did not refuse " + en.getKey());
        } catch (IndexOutOfBoundsException expected) {
          // counted below
        }
      }
      check("neg-negative-span-x20", true);
      // Multiply overflow/underflow (element x8): MAX/MIN indices.
      // Byte-offset loads take a MAX offset instead (span fault, no scaling).
      for (var en : loads.entrySet()) {
        if (en.getKey().contains("Word8OffAddrAs")) {
          try {
            read(en.getValue(), base, Long.MAX_VALUE);
            throw new AssertionError("max-offset did not refuse " + en.getKey());
          } catch (IndexOutOfBoundsException expected) {
            // counted below
          }
          continue;
        }
        for (long bad : new long[] {Long.MAX_VALUE, Long.MIN_VALUE}) {
          try {
            read(en.getValue(), base, bad);
            throw new AssertionError("mul-overflow did not refuse " + en.getKey());
          } catch (IndexOutOfBoundsException expected) {
            // counted below
          }
        }
      }
      check("neg-mul-overflow-element-x10", true);
      // Add overflow: base near Long.MAX_VALUE + index/offset 1.
      try (NativeSegment big = new NativeSegment(16)) {
        Addr nearMax = big.addr(0).plus(Long.MAX_VALUE);
        for (var en : loads.entrySet()) {
          try {
            read(en.getValue(), nearMax, 1);
            throw new AssertionError("add-overflow did not refuse " + en.getKey());
          } catch (IndexOutOfBoundsException | IllegalStateException expected) {
            // counted below
          }
        }
        check("neg-add-overflow-x20", true);
      }
      // Refused writes left memory unchanged (bytewise).
      for (int k = 0; k < 32; k++) {
        if (seg.getByte(k) != (byte) 0x5a) {
          throw new AssertionError("refused-write-mutated-" + k);
        }
      }
      check("neg-refused-writes-unchanged", true);
    }
    // Profiles: pure/static/closed refuse on both element and byte-offset paths.
    MethodHandle elemRd = loads.get("readInt64OffAddr#");
    MethodHandle elemWr = stores.get("writeInt64OffAddr#");
    MethodHandle atRd = loads.get("readWord8OffAddrAsWord64#");
    MethodHandle atWr = stores.get("writeWord8OffAddrAsWord64#");
    try {
      read(elemRd, Addr.pure(0), 0);
      throw new AssertionError("pure-element-read did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-pure-element-read", true);
    }
    try {
      write(elemWr, Addr.pure(0), 0, 1);
      throw new AssertionError("pure-element-write did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-pure-element-write", true);
    }
    try {
      read(atRd, Addr.pure(7), 0);
      throw new AssertionError("pure-byte-read did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-pure-byte-read", true);
    }
    try {
      write(atWr, Addr.pure(7), 0, 1);
      throw new AssertionError("pure-byte-write did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-pure-byte-write", true);
    }
    Addr st = Addr.staticBytes(new byte[16]);
    try {
      read(elemRd, st, 0);
      throw new AssertionError("static-element-read did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-static-element-read", true);
    }
    try {
      write(atWr, st, 0, 1);
      throw new AssertionError("static-byte-write did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-static-byte-write", true);
    }
    NativeSegment cs = new NativeSegment(32);
    Addr closed = cs.addr(0);
    cs.close();
    try {
      read(atRd, closed, 0);
      throw new AssertionError("closed-byte-read did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-closed-byte-read", true);
    }
    try {
      write(elemWr, closed, 0, 1);
      throw new AssertionError("closed-element-write did not refuse");
    } catch (IllegalStateException expected) {
      check("neg-closed-element-write", true);
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    elementGroup();
    word8AsGroup();
    doubleGroup();
    elementVsByte();
    negatives();
    System.out.println("offaddr64-checks " + checks);
  }

  private static void registeredMode() {
    // Post-coordinator wiring: all 30 Specs registered with frozen shapes.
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
    System.out.println("offaddr64-registered 30");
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
    Info entry = linker.link("OffAddr64Entry", "entry", 1, List.of("int"), List.of("int"));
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
    silent(count == 32, "incomplete native corpus: " + count);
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
