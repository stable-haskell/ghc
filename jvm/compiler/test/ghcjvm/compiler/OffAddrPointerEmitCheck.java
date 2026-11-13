// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Goal 0024 Q2 offaddr-pointer lane (L2a) emit check: the 7 {@link
 * OffAddrPointerFamily} emitters through local Specs (frozen shapes, not
 * live registration) with relocated slots and decoys. Every stub is
 * verified, its exact RTS call shape is asserted from the classfile
 * (index reads call {@code Addr.readAddrOff}; Word8As views call {@code
 * OffAddrPointerOps}; {@code addr2Int#} is a lone {@code getfield token}
 * with zero invokes; {@code int2Addr#} is a lone {@code Addr.pure} call),
 * and behavior is run: zero-cell null loads, raw-poke unregistered
 * refusals with exact messages, Word8As scale probes, installing-store
 * write-then-read honesty (registered roundtrip with exact owner and
 * offset), bit-exact coercion roundtrips, and fail-closed negatives on
 * every emitter.
 *
 * <p>Registered-cell roundtrips via the explicit install API live in
 * {@code ghcjvm.rts.OffAddrPointerCheck} (same underlying methods this
 * check pins the emitters to); typed stores register inline since Goal
 * 0024 Iconv18, so this check also covers their write-then-read
 * roundtrip. Refusal fixtures and the inline
 * admission battery are regime-aware: pre-integration every admission
 * refuses naming the missing support, post-integration malformed shapes
 * refuse as shape mismatches.
 *
 * <p>Modes: default runs {@code family} + {@code refusals}; {@code
 * registered} proves live {@code Primops.spec} shapes and positive
 * admission (post-coordinator wiring; red on the parent, which is the
 * failing-first signal). Run: {@code timeout 120 java -Xmx1g
 * --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.compiler.OffAddrPointerEmitCheck [family|refusals|registered]}
 * from the repository root (fixtures resolve relative to it).
 */
public final class OffAddrPointerEmitCheck {
  private OffAddrPointerEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "indexAddrOffAddr#", "writeAddrOffAddr#",
      "indexWord8OffAddrAsAddr#", "readWord8OffAddrAsAddr#", "writeWord8OffAddrAsAddr#",
      "addr2Int#", "int2Addr#");

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static final Map<String, Shape> SHAPES = Map.of(
      "indexAddrOffAddr#", new Shape(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR)),
      "writeAddrOffAddr#", new Shape(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)),
      "indexWord8OffAddrAsAddr#", new Shape(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR)),
      "readWord8OffAddrAsAddr#", new Shape(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      "writeWord8OffAddrAsAddr#", new Shape(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)),
      "addr2Int#", new Shape(1, 1, List.of(Rep.ADDR), List.of(Rep.INT)),
      "int2Addr#", new Shape(1, 1, List.of(Rep.INT), List.of(Rep.ADDR)));

  private static final List<String> REFUSE_FIXTURES = List.of(
      "OapRefuseArity.jstg.json", "OapRefuseLane.jstg.json",
      "OapRefuseResult.jstg.json", "OapRefuseState.jstg.json");

  private static void familyIdentity() {
    OffAddrPointerFamily family = new OffAddrPointerFamily();
    check("family-identity", family.id().equals("offaddrpointer"));
    check("family-7-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    // F-P1: the Word8As index issues the same load as the stateful read.
    check("family-fp1-shared-load",
        family.emitters().get("readWord8OffAddrAsAddr#")
            == family.emitters().get("indexWord8OffAddrAsAddr#"));
  }

  private static Primops.Spec localSpec(String name) {
    Shape shape = SHAPES.get(name);
    if (shape == null) {
      throw new AssertionError("unknown op " + name);
    }
    Primops.Emitter emitter = new OffAddrPointerFamily().emitters().get(name);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(shape.arity(), shape.results(), shape.args(), shape.res(), emitter);
  }

  private static void specShapes() {
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = localSpec(name);
      Shape shape = SHAPES.get(name);
      int argSlots = 0;
      for (Rep r : shape.args()) {
        if (!r.isVoid()) {
          argSlots++;
        }
      }
      int resultSlots = 0;
      for (Rep r : shape.res()) {
        if (!r.isVoid()) {
          resultSlots++;
        }
      }
      check("shape-" + name, s.arity() == shape.arity() && s.results() == shape.results()
          && s.argSlots() == argSlots && s.resultSlots() == resultSlots);
    }
  }

  private static long rtsInvokes(byte[] bytes, String owner, String method) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  private static long allInvokes(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction)
        .count();
  }

  private static long tokenGetfields(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof FieldInstruction field
            && field.opcode() == Opcode.GETFIELD
            && field.field().owner().asInternalName().equals("ghcjvm/rts/Addr")
            && field.field().name().stringValue().equals("token"))
        .count();
  }

  private static MethodHandles.Lookup hidden(byte[] bytes, String tag) throws Exception {
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    return MethodHandles.lookup().defineHiddenClass(bytes, true);
  }

  /** Emit an (Object, long) -> Object[] read/index stub with relocated slots. */
  private static MethodHandle emitRead(String tag, Primops.Spec spec, String owner, String method)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OapReadStub" + tag);
    ClassDesc obj = ConstantDescs.CD_Object;
    MethodTypeDesc type = MethodTypeDesc.of(obj.arrayType(), obj, ConstantDescs.CD_long);
    MethodTypeDesc valueOf = MethodTypeDesc.of(ConstantDescs.CD_Long, ConstantDescs.CD_long);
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
          cb.ldc(0x123456789abcdef0L);
          cb.lstore(12);
          cb.ldc(0x0fedcba987654321L);
          cb.lstore(14);
          spec.emitter().emit(cb, new int[] {4, 6}, new int[] {10});
          cb.iconst_3();
          cb.anewarray(obj);
          cb.dup();
          cb.iconst_0();
          cb.aload(10);
          cb.aastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(12);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.dup();
          cb.iconst_2();
          cb.lload(14);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.areturn();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-single-rts-call " + method, rtsInvokes(bytes, owner, method) == 1);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(Object[].class, Object.class, long.class));
  }

  /** Emit an (Object, long, Object) -> void write stub with relocated slots. */
  private static MethodHandle emitWrite(String tag, Primops.Spec spec, String method)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OapWriteStub" + tag);
    ClassDesc obj = ConstantDescs.CD_Object;
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_void, obj,
        ConstantDescs.CD_long, obj);
    byte[] bytes = ClassFile.of().build(cls, cb -> cb.withMethodBody("wr", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          code.aload(0);
          code.astore(7);
          code.lload(1);
          code.lstore(9);
          code.aload(3);
          code.astore(12);
          code.aconst_null();
          code.astore(0);
          code.lconst_0();
          code.lstore(1);
          code.aconst_null();
          code.astore(3);
          spec.emitter().emit(code, new int[] {7, 9, 12}, new int[0]);
          code.return_();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-single-rts-call " + method,
        rtsInvokes(bytes, "ghcjvm/rts/OffAddrPointerOps", method) == 1
            && allInvokes(bytes) == 1);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
  }

  /** Emit an (Object) -> long addr2Int# stub; asserts zero invokes. */
  private static MethodHandle emitAddr2Int(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OapC2IStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("c", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(-777L);
          cb.lstore(6);
          spec.emitter().emit(cb, new int[] {4}, new int[] {6});
          cb.lload(6);
          cb.lreturn();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-no-rts-call", allInvokes(bytes) == 0);
    check(tag + "-lone-token-getfield", tokenGetfields(bytes) == 1);
    return lookup.findStatic(lookup.lookupClass(), "c",
        MethodType.methodType(long.class, Object.class));
  }

  /** Emit a (long) -> Object int2Addr# stub; asserts a lone Addr.pure call. */
  private static MethodHandle emitInt2Addr(String tag, Primops.Spec spec) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.OapI2CStub" + tag);
    MethodTypeDesc type = MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("c", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Sole long parameter lives in slots 0-1 (no receiver, no ref arg).
          cb.lload(0);
          cb.lstore(6);
          cb.lconst_0();
          cb.lstore(0);
          spec.emitter().emit(cb, new int[] {6}, new int[] {10});
          cb.aload(10);
          cb.areturn();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-lone-pure-call",
        rtsInvokes(bytes, "ghcjvm/rts/Addr", "pure") == 1 && allInvokes(bytes) == 1);
    return lookup.findStatic(lookup.lookupClass(), "c",
        MethodType.methodType(Object.class, long.class));
  }

  private static Object[] readCells(MethodHandle mh, Addr addr, long off) throws Throwable {
    return (Object[]) mh.invokeExact((Object) addr, off);
  }

  private static Addr readAddr(MethodHandle mh, Addr addr, long off) throws Throwable {
    Object[] cells = readCells(mh, addr, off);
    if (!cells[1].equals(0x123456789abcdef0L) || !cells[2].equals(0x0fedcba987654321L)) {
      throw new AssertionError("result slot neighbors clobbered");
    }
    return (Addr) cells[0];
  }

  private static void writeAddr(MethodHandle mh, Addr addr, long off, Addr v) throws Throwable {
    mh.invokeExact((Object) addr, off, (Object) v);
  }

  private static Addr int2Addr(MethodHandle mh, long v) throws Throwable {
    Object raw = (Object) mh.invokeExact(v);
    return (Addr) raw;
  }

  private static void fill(NativeSegment seg, int v) {
    for (long i = 0; i < seg.byteSize(); i++) {
      seg.setByte(i, (byte) v);
    }
  }

  private record Stubs(MethodHandle indexAddr, MethodHandle writeAddr, MethodHandle indexWord8,
      MethodHandle readWord8, MethodHandle writeWord8, MethodHandle addr2Int,
      MethodHandle int2Addr) {}

  private static Stubs stubs() throws Exception {
    return new Stubs(
        emitRead("IndexAddr", localSpec("indexAddrOffAddr#"), "ghcjvm/rts/Addr", "readAddrOff"),
        emitWrite("WriteAddr", localSpec("writeAddrOffAddr#"), "writeAddrOff"),
        emitRead("IndexWord8", localSpec("indexWord8OffAddrAsAddr#"),
            "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt"),
        emitRead("ReadWord8", localSpec("readWord8OffAddrAsAddr#"),
            "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt"),
        emitWrite("WriteWord8", localSpec("writeWord8OffAddrAsAddr#"), "writeAddrOffAt"),
        emitAddr2Int("Addr2Int", localSpec("addr2Int#")),
        emitInt2Addr("Int2Addr", localSpec("int2Addr#")));
  }

  private static void zeroCells(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Zero words load as null on all three read/index emitters (no
      // registration needed for the zero rule).
      Addr a = readAddr(s.indexAddr(), base, 0);
      check("zero-indexAddr-null", a.eq(Addr.nullAddr())
          && a.profile() == Addr.Profile.PURE && a.token == 0);
      Addr b = readAddr(s.readWord8(), base, 0);
      check("zero-readWord8-null", b.eq(Addr.nullAddr())
          && b.profile() == Addr.Profile.PURE && b.token == 0);
      Addr c = readAddr(s.indexWord8(), base, 8);
      check("zero-indexWord8-null", c.eq(Addr.nullAddr()));
      Addr d = readAddr(s.indexAddr(), seg.addr(8), 1);
      check("zero-indexAddr-based-null", d.eq(Addr.nullAddr()));
    }
  }

  private static void unregisteredRefusals(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(8)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Nonzero words with no trusted table refuse on every read emitter.
      seg.setLong(0, target.baseAddress());
      seg.setLong(8, target.baseAddress());
      seg.setLong(16, 0x1234567890abcdefL);
      for (String[] arm : new String[][] {
          {"indexAddr", "0"}, {"readWord8", "0"}, {"indexWord8", "0"},
          {"indexAddr", "1"}, {"readWord8", "8"}, {"indexWord8", "8"},
          {"indexAddr", "2"}}) {
        MethodHandle mh = switch (arm[0]) {
          case "indexAddr" -> s.indexAddr();
          case "readWord8" -> s.readWord8();
          default -> s.indexWord8();
        };
        long off = Long.parseLong(arm[1]);
        try {
          readAddr(mh, base, off);
          throw new AssertionError("unregistered did not refuse " + arm[0] + " " + off);
        } catch (IllegalStateException e) {
          if (e.getMessage() == null || !e.getMessage().contains("unregistered pointer cell")) {
            throw new AssertionError("unregistered wrong message " + e);
          }
        }
      }
      check("unregistered-x7", true);
    }
  }

  private static void unalignedRefusals(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(32)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Every unaligned offset refuses on both Word8As read emitters, over
      // zero words included (shape checks precede the zero rule).
      for (long off : new long[] {1, 2, 3, 4, 5, 6, 7, 9, 15, 17, Long.MAX_VALUE}) {
        for (MethodHandle mh : new MethodHandle[] {s.readWord8(), s.indexWord8()}) {
          try {
            readAddr(mh, base, off);
            throw new AssertionError("unaligned did not refuse " + off);
          } catch (IllegalStateException e) {
            if (e.getMessage() == null || !e.getMessage().contains("unaligned byte offset")) {
              throw new AssertionError("unaligned wrong message " + e);
            }
          }
        }
      }
      check("unaligned-x22", true);
    }
  }

  private static void writeHonesty(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(16)) {
      fill(seg, 0);
      Addr base = seg.addr(0);
      // Emitted element write stores absolute bits and registers the typed
      // cell (installing F-A2 store since Goal 0024 Iconv18); the emitted
      // read loads it back with exact owner and offset. Raw words poked
      // past the typed store still refuse (unregisteredRefusals below).
      writeAddr(s.writeAddr(), base, 1, target.addr(4));
      check("honest-elem-bits", seg.getLong(8) == target.baseAddress() + 4);
      Addr elem = readAddr(s.indexAddr(), base, 1);
      check("honest-elem-registered owner=" + elem.owner + " token=" + elem.token,
          elem.profile() == Addr.Profile.NATIVE
              && elem.owner == target && elem.token == 4);
      writeAddr(s.writeWord8(), base, 16, target.addr(0));
      check("honest-at-bits", seg.getLong(16) == target.baseAddress());
      Addr at = readAddr(s.readWord8(), base, 16);
      check("honest-at-registered owner=" + at.owner + " token=" + at.token,
          at.profile() == Addr.Profile.NATIVE
              && at.owner == target && at.token == 0);
      // Null writes store zero and read back null on both views.
      writeAddr(s.writeAddr(), base, 0, Addr.nullAddr());
      check("honest-elem-null", seg.getLong(0) == 0
          && readAddr(s.indexAddr(), base, 0).eq(Addr.nullAddr()));
      writeAddr(s.writeWord8(), base, 24, Addr.nullAddr());
      check("honest-at-null", seg.getLong(24) == 0
          && readAddr(s.readWord8(), base, 24).eq(Addr.nullAddr())
          && readAddr(s.indexWord8(), base, 24).eq(Addr.nullAddr()));
      // Pure values store token bits verbatim.
      writeAddr(s.writeAddr(), base, 3, Addr.pure(0x77L));
      check("honest-pure-bits", seg.getLong(24) == 0x77L);
    }
  }

  private static void scaleProbes(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(32);
        NativeSegment target = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      // Element index 1 touches bytes 8..15 (x8 scaling).
      fill(seg, 0);
      writeAddr(s.writeAddr(), base, 1, target.addr(0));
      check("scale-elem-index1", seg.getByte(1) == 0 && seg.getLong(8) == target.baseAddress());
      // Word8As offset 8 touches the same cell (alias); offset 1 does not.
      fill(seg, 0);
      writeAddr(s.writeWord8(), base, 8, target.addr(0));
      check("scale-at8-alias", seg.getLong(8) == target.baseAddress()
          && seg.getByte(1) == 0);
      fill(seg, 0);
      writeAddr(s.writeWord8(), base, 1, Addr.pure(0x0102030405060708L));
      check("scale-at1-distinct", seg.getByte(1) == (byte) 0x08
          && seg.getByte(8) == (byte) 0x01 && seg.getByte(0) == 0 && seg.getByte(9) == 0);
      // Reads agree on the alias cell: offset 8 == index 1 (both null here).
      fill(seg, 0);
      check("scale-read-alias", readAddr(s.readWord8(), base, 8).eq(Addr.nullAddr())
          && readAddr(s.indexAddr(), base, 1).eq(Addr.nullAddr()));
    }
  }

  private static void coercions(Stubs s) throws Throwable {
    // int2Addr#: every long maps to the pure token with identical bits.
    long[] corners = {0L, 1L, -1L, 2L, -2L, 0x123456789abcdef0L,
        Long.MIN_VALUE, Long.MAX_VALUE, 0x8000000000000000L, 0x00000000ffffffffL};
    for (int k = 0; k < corners.length; k++) {
      Addr got = int2Addr(s.int2Addr(), corners[k]);
      check("coerce-int2addr-" + k,
          got.profile() == Addr.Profile.PURE && got.token == corners[k] && got.owner == null);
    }
    // addr2Int#: pure tokens read back exactly (roundtrip both orders).
    for (int k = 0; k < corners.length; k++) {
      Addr pure = Addr.pure(corners[k]);
      long back = (long) s.addr2Int().invokeExact((Object) pure);
      check("coerce-pure-roundtrip-" + k, back == corners[k]);
      Addr there = int2Addr(s.int2Addr(), back);
      check("coerce-there-back-" + k, there.eq(pure) && there.token == corners[k]);
    }
    check("coerce-null-roundtrip",
        (long) s.addr2Int().invokeExact((Object) Addr.nullAddr()) == 0
            && int2Addr(s.int2Addr(), 0L).eq(Addr.nullAddr()));
    // Target-defined (documented, pinned): native/static addresses yield
    // the relocation-independent offset token, not a machine address.
    try (NativeSegment seg = new NativeSegment(16)) {
      check("coerce-native-offsets",
          (long) s.addr2Int().invokeExact((Object) seg.addr(0)) == 0
              && (long) s.addr2Int().invokeExact((Object) seg.addr(5)) == 5
              && (long) s.addr2Int().invokeExact((Object) seg.addr(8)) == 8);
    }
    Addr lit = Addr.staticBytes(new byte[] {9, 8, 7});
    check("coerce-static-offsets",
        (long) s.addr2Int().invokeExact((Object) lit) == 0
            && (long) s.addr2Int().invokeExact((Object) lit.plus(3)) == 3);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  /** Every read/index/write emitter gets span/overflow/negative arms (F-B1). */
  private static void negatives(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(16)) {
      fill(seg, 0x5a);
      Addr base = seg.addr(0);
      // Past-end: element index 2 -> byte 16; byte offset 16.
      expect("neg-indexAddr-past-end", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), base, 2));
      expect("neg-readWord8-past-end", IndexOutOfBoundsException.class,
          () -> readAddr(s.readWord8(), base, 16));
      expect("neg-indexWord8-past-end", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexWord8(), base, 16));
      expect("neg-writeAddr-past-end", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeAddr(), base, 2, Addr.nullAddr()));
      expect("neg-writeWord8-past-end", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeWord8(), base, 16, Addr.nullAddr()));
      // Short span: base 9 + element 0; base 1 + byte offset 8.
      expect("neg-indexAddr-short", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), seg.addr(9), 0));
      expect("neg-readWord8-short", IndexOutOfBoundsException.class,
          () -> readAddr(s.readWord8(), seg.addr(1), 8));
      expect("neg-writeWord8-short", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeWord8(), seg.addr(9), 0, Addr.nullAddr()));
      // Negative out-of-span.
      expect("neg-indexAddr-negative", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), base, -1));
      expect("neg-readWord8-negative", IndexOutOfBoundsException.class,
          () -> readAddr(s.readWord8(), base, -8));
      expect("neg-writeAddr-negative", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeAddr(), base, -1, Addr.nullAddr()));
      // Element scale overflow/underflow.
      expect("neg-indexAddr-mulmax", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), base, Long.MAX_VALUE));
      expect("neg-indexAddr-mulmin", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), base, Long.MIN_VALUE));
      expect("neg-writeAddr-mulmin", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeAddr(), base, Long.MIN_VALUE, Addr.nullAddr()));
      // Word8As extremes: MAX is unaligned (refusal), MAX-7 and MIN are
      // aligned span faults.
      expect("neg-readWord8-max-unaligned", IllegalStateException.class,
          () -> readAddr(s.readWord8(), base, Long.MAX_VALUE));
      expect("neg-indexWord8-max7-span", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexWord8(), base, Long.MAX_VALUE - 7));
      expect("neg-readWord8-min-span", IndexOutOfBoundsException.class,
          () -> readAddr(s.readWord8(), base, Long.MIN_VALUE));
      // Add overflow: token near MAX + element 1 / byte offset 8.
      Addr nearMax = base.plus(Long.MAX_VALUE);
      expect("neg-indexAddr-add-overflow", IndexOutOfBoundsException.class,
          () -> readAddr(s.indexAddr(), nearMax, 1));
      expect("neg-readWord8-add-overflow", IndexOutOfBoundsException.class,
          () -> readAddr(s.readWord8(), nearMax, 8));
      expect("neg-writeAddr-add-overflow", IndexOutOfBoundsException.class,
          () -> writeAddr(s.writeAddr(), nearMax, 1, Addr.nullAddr()));
      // Refused writes left memory unchanged (bytewise).
      boolean clean = true;
      for (long i = 0; i < 16; i++) {
        clean &= seg.getByte(i) == (byte) 0x5a;
      }
      check("neg-refused-writes-unchanged", clean);
    }
  }

  private static void profilesClosed(Stubs s) throws Throwable {
    try (NativeSegment seg = new NativeSegment(16);
        NativeSegment target = new NativeSegment(8)) {
      Addr live = target.addr(0);
      // Pure bases refuse on all four memory emitters.
      expect("prof-pure-indexAddr", IllegalStateException.class,
          () -> readAddr(s.indexAddr(), Addr.pure(0), 0));
      expect("prof-pure-readWord8", IllegalStateException.class,
          () -> readAddr(s.readWord8(), Addr.pure(7), 0));
      expect("prof-pure-writeAddr", IllegalStateException.class,
          () -> writeAddr(s.writeAddr(), Addr.pure(0), 0, live));
      expect("prof-pure-writeWord8", IllegalStateException.class,
          () -> writeAddr(s.writeWord8(), Addr.pure(0), 0, live));
      // Static bases refuse on all four memory emitters.
      Addr st = Addr.staticBytes(new byte[16]);
      expect("prof-static-indexAddr", IllegalStateException.class,
          () -> readAddr(s.indexAddr(), st, 0));
      expect("prof-static-readWord8", IllegalStateException.class,
          () -> readAddr(s.readWord8(), st, 0));
      expect("prof-static-writeAddr", IllegalStateException.class,
          () -> writeAddr(s.writeAddr(), st, 0, Addr.nullAddr()));
      expect("prof-static-writeWord8", IllegalStateException.class,
          () -> writeAddr(s.writeWord8(), st, 0, Addr.nullAddr()));
      // Closed bases refuse on all four memory emitters.
      NativeSegment cs = new NativeSegment(16);
      Addr closed = cs.addr(0);
      cs.close();
      expect("prof-closed-indexAddr", IllegalStateException.class,
          () -> readAddr(s.indexAddr(), closed, 0));
      expect("prof-closed-readWord8", IllegalStateException.class,
          () -> readAddr(s.readWord8(), closed, 0));
      expect("prof-closed-writeAddr", IllegalStateException.class,
          () -> writeAddr(s.writeAddr(), closed, 0, Addr.nullAddr()));
      expect("prof-closed-writeWord8", IllegalStateException.class,
          () -> writeAddr(s.writeWord8(), closed, 0, Addr.nullAddr()));
      // Static and closed VALUES refuse on both write emitters.
      Addr staticValue = Addr.staticBytes(new byte[] {1});
      expect("prof-static-value-writeAddr", IllegalStateException.class,
          () -> writeAddr(s.writeAddr(), seg.addr(0), 0, staticValue));
      expect("prof-static-value-writeWord8", IllegalStateException.class,
          () -> writeAddr(s.writeWord8(), seg.addr(0), 0, staticValue));
      NativeSegment vt = new NativeSegment(8);
      Addr closedValue = vt.addr(0);
      vt.close();
      expect("prof-closed-value-writeAddr", IllegalStateException.class,
          () -> writeAddr(s.writeAddr(), seg.addr(0), 0, closedValue));
      expect("prof-closed-value-writeWord8", IllegalStateException.class,
          () -> writeAddr(s.writeWord8(), seg.addr(0), 0, closedValue));
      // Coercions are total: no profile refuses.
      check("prof-coerce-total",
          (long) s.addr2Int().invokeExact((Object) Addr.pure(3)) == 3
              && int2Addr(s.int2Addr(), -9L).token == -9L);
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    Stubs s = stubs();
    zeroCells(s);
    unregisteredRefusals(s);
    unalignedRefusals(s);
    writeHonesty(s);
    scaleProbes(s);
    coercions(s);
    negatives(s);
    profilesClosed(s);
    System.out.println("offaddrpointer-emit-checks " + checks);
  }

  // ---- Admission battery + fixtures (regime-aware, MinMax shape). ----

  private static String admit(String op, List<Rep> argReps, List<Rep> docResults) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Rep rep = argReps.get(i);
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, i);
      // State# actuals carry empty reps (the zero-width JSTG encoding).
      params.add(new Binder(id, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(id));
    }
    if (params.isEmpty()) {
      // A closure with no arguments refuses before the primop shape is
      // reached; keep one dummy parameter so the battery always exercises
      // the primop path itself (the MinMax single-parameter precedent).
      Ident dummy = new Ident("dummy", "binding", null, null, "v", "xd", null, 99);
      params.add(new Binder(dummy, List.of(Rep.INT), false));
    }
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        args, docResults, null);
    Rep first = argReps.stream().filter(r -> !r.isVoid()).findFirst().orElse(Rep.INT);
    List<Rep> topReps = docResults.isEmpty() ? List.of(first) : docResults;
    Bind bind = new Bind(new Binder(top, topReps, true),
        new Closure("reentrant", "none", List.of(), params, body, topReps, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static List<Rep> docResults(String op) {
    List<Rep> out = new ArrayList<>();
    for (Rep r : SHAPES.get(op).res()) {
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  /** Malformed shapes must be refused in both wiring regimes (refusal-preservation). */
  private static void checkRefused(String name, String op, String refusal) {
    check(name + "-refused", refusal != null);
    if (Primops.supported(op)) {
      check(name + "-shape-mismatch", !refusal.contains("is not supported"));
    } else {
      check(name + "-missing-support", refusal.contains("is not supported"));
    }
  }

  private static void refusalBattery(String op) {
    Shape shape = SHAPES.get(op);
    List<Rep> docRes = docResults(op);
    String tag = "refuse-" + op;
    checkRefused(tag + "-zero-args", op, admit(op, List.of(), docRes));
    List<Rep> surplus = new ArrayList<>(shape.args());
    surplus.add(shape.args().get(shape.args().size() - 1));
    checkRefused(tag + "-surplus-args", op, admit(op, surplus, docRes));
    if (!docRes.isEmpty()) {
      checkRefused(tag + "-zero-results", op, admit(op, shape.args(), List.of()));
      List<Rep> tooMany = new ArrayList<>(docRes);
      tooMany.add(docRes.get(0));
      checkRefused(tag + "-surplus-results", op, admit(op, shape.args(), tooMany));
      List<Rep> wrongRes = new ArrayList<>(docRes);
      wrongRes.set(wrongRes.size() - 1,
          wrongRes.get(wrongRes.size() - 1) == Rep.INT ? Rep.ADDR : Rep.INT);
      checkRefused(tag + "-wrong-result-lane", op, admit(op, shape.args(), wrongRes));
    }
    List<Rep> wrongArg = new ArrayList<>(shape.args());
    int lane = wrongArg.stream().filter(r -> !r.isVoid()).findFirst().isPresent()
        ? shape.args().indexOf(
            wrongArg.stream().filter(r -> !r.isVoid()).findFirst().orElseThrow())
        : -1;
    if (lane >= 0) {
      wrongArg.set(lane, wrongArg.get(lane) == Rep.INT ? Rep.ADDR : Rep.INT);
      checkRefused(tag + "-wrong-arg-lane", op, admit(op, wrongArg, docRes));
    }
    // Stateful ops additionally refuse a missing State# token (arity - 1).
    if (shape.args().contains(Rep.VOID)) {
      List<Rep> noState = new ArrayList<>(shape.args());
      noState.remove(noState.size() - 1);
      checkRefused(tag + "-missing-state", op, admit(op, noState, docRes));
    }
  }

  private static Path fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/offaddrpointer/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/offaddrpointer/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /** Pin the committed positive fixture shapes without needing Spec wiring. */
  private static void pinPositiveFixture() throws Exception {
    Doc doc = readFixture("OapPositive.jstg.json");
    Map<String, Shape> seen = new HashMap<>();
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-" + bind.binder().id().name() + "-is-primop",
            body instanceof OpE op && op.op().k().equals("primop"));
        OpE op = (OpE) body;
        Shape shape = SHAPES.get(op.op().name());
        check("positive-claims-slice-op-" + op.op().name(), shape != null);
        check("positive-" + op.op().name() + "-arg-count",
            op.args().size() == shape.arity());
        check("positive-" + op.op().name() + "-result-lanes",
            op.resultReps().equals(docResults(op.op().name())));
        List<Rep> params = ((Closure) bind.rhs()).args().stream()
            .flatMap(b -> b.reps().stream()).toList();
        List<Rep> wantArgs = new ArrayList<>();
        for (Rep r : shape.args()) {
          if (!r.isVoid()) {
            wantArgs.add(r);
          }
        }
        check("positive-" + op.op().name() + "-argument-lanes", params.equals(wantArgs));
        check("positive-" + op.op().name() + "-closure-results",
            ((Closure) bind.rhs()).typeReps().equals(docResults(op.op().name())));
        seen.put(op.op().name(), shape);
      }
    }
    check("positive-covers-all-7-ops", seen.keySet().equals(SHAPES.keySet()));
  }

  private static void refusalsMode() throws Exception {
    for (String op : NAMES.stream().sorted().toList()) {
      refusalBattery(op);
    }
    int files = 0;
    for (String name : REFUSE_FIXTURES) {
      Doc doc = readFixture(name);
      check(name + "-single-bind-group", doc.bindings().size() == 1);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          String refusal =
              new Admission(Map.of("MOap", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture-" + name + "-" + op, op, refusal);
          files++;
        }
      }
    }
    check("four-refusal-fixtures-consumed", files == 4);
    pinPositiveFixture();
    System.out.println("offaddrpointer refusals passed: inline shape refusals, "
        + "4 fixture refusals, positive shapes pinned");
  }

  private static void registeredMode() throws Exception {
    // Post-coordinator wiring: all 7 Specs registered with frozen shapes,
    // and the positive fixture admits. Pre-wiring Primops.spec throws
    // IllegalArgumentException("unsupported primop ..."), the failing-first red.
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = Primops.spec(name);
      Primops.Spec local = localSpec(name);
      check("registered-" + name, s.arity() == local.arity()
          && s.results() == local.results()
          && s.argReps().equals(local.argReps())
          && s.resultReps().equals(local.resultReps()));
    }
    Doc doc = readFixture("OapPositive.jstg.json");
    int accepted = 0;
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MOap", doc)).admitBind(doc, bind).refusal();
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-admits-" + ((OpE) body).op().name(), refusal == null);
        accepted++;
      }
    }
    check("positive-admits-all-7-binds", accepted == 7);
    System.out.println("offaddrpointer-registered 7");
  }

  public static void main(String[] args) throws Throwable {
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("refusals")));
    if (!simple) {
      System.err.println("usage: OffAddrPointerEmitCheck [family|refusals|registered]");
      System.exit(2);
      throw new AssertionError("unreachable");
    }
    String mode = args.length == 0 ? "both" : args[0];
    if (mode.equals("registered")) {
      registeredMode();
      return;
    }
    if (mode.equals("both") || mode.equals("family")) {
      familyMode();
    }
    if (mode.equals("both") || mode.equals("refusals")) {
      refusalsMode();
    }
  }
}
