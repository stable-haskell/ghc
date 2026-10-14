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
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.StablePtrOps;
import ghcjvm.rts.StableTable;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.TypeCheckInstruction;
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
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Goal 0024 L-StablePtr emit check: the 12 {@link StablePtrCellFamily}
 * emitters through local Specs (frozen shapes, not live registration) with
 * relocated slots and decoys. Every stub is verified, its exact RTS call
 * shape is asserted from the classfile (each emitter calls the matching
 * {@code StablePtrCells} entrypoint and nothing else), the checkcast
 * discipline is pinned (bytearray stubs carry zero checkcasts; offaddr
 * stubs cast the base only, never the carrier value), and behavior is run:
 * unregistered refusals over zero bytes (no zero rule), guest
 * write-then-read roundtrips with identical carriers, unaligned-tolerant
 * Word8As, element/byte scale probes, F-P1 index/read agreement,
 * stale-after-free loads, deRef/eq observables, and fail-closed negatives
 * on every emitter.
 *
 * <p>Unlike the F-A2 lanes, guest writes register cells (bytes-untouched),
 * so write-then-read roundtrips work through the emitted stubs without any
 * package-private install API. Bulk-installer setup, F-A2 cross-kind
 * loads, and GC retention live in {@code ghcjvm.rts.StablePtrCellCheck}
 * instead. Refusal fixtures and the inline admission battery are
 * regime-aware: pre-integration every admission refuses naming the missing
 * support, post-integration malformed shapes refuse as shape mismatches.
 *
 * <p>Modes: default runs {@code family} + {@code refusals}; {@code
 * registered} proves live {@code Primops.spec} shapes and positive
 * admission (post-coordinator wiring; red on the parent, which is the
 * failing-first signal). Run: {@code timeout 120 java -Xmx1g
 * --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.compiler.StablePtrCellEmitCheck [family|refusals|registered]}
 * from the repository root (fixtures resolve relative to it).
 */
public final class StablePtrCellEmitCheck {
  private StablePtrCellEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "indexStablePtrArray#", "readStablePtrArray#", "writeStablePtrArray#",
      "indexWord8ArrayAsStablePtr#", "readWord8ArrayAsStablePtr#",
      "writeWord8ArrayAsStablePtr#",
      "indexStablePtrOffAddr#", "readStablePtrOffAddr#", "writeStablePtrOffAddr#",
      "indexWord8OffAddrAsStablePtr#", "readWord8OffAddrAsStablePtr#",
      "writeWord8OffAddrAsStablePtr#");

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  // StablePtr# positions ride the ADDR lane (the S1 "carriers ride the ADDR
  // lane" Spec convention); emitters pass them as plain Objects with no
  // checkcast and the RTS validates.
  private static final Map<String, Shape> SHAPES = Map.ofEntries(
      Map.entry("indexStablePtrArray#", new Shape(2, 1,
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR))),
      Map.entry("readStablePtrArray#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
      Map.entry("writeStablePtrArray#", new Shape(4, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID))),
      Map.entry("indexWord8ArrayAsStablePtr#", new Shape(2, 1,
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR))),
      Map.entry("readWord8ArrayAsStablePtr#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
      Map.entry("writeWord8ArrayAsStablePtr#", new Shape(4, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID))),
      Map.entry("indexStablePtrOffAddr#", new Shape(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR))),
      Map.entry("readStablePtrOffAddr#", new Shape(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
      Map.entry("writeStablePtrOffAddr#", new Shape(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID))),
      Map.entry("indexWord8OffAddrAsStablePtr#", new Shape(2, 1,
          List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR))),
      Map.entry("readWord8OffAddrAsStablePtr#", new Shape(3, 2,
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR))),
      Map.entry("writeWord8OffAddrAsStablePtr#", new Shape(4, 1,
          List.of(Rep.ADDR, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID))));

  private static final List<String> REFUSE_FIXTURES = List.of(
      "SpcRefuseArity.jstg.json", "SpcRefuseLane.jstg.json",
      "SpcRefuseResult.jstg.json", "SpcRefuseState.jstg.json");

  private static void familyIdentity() {
    StablePtrCellFamily family = new StablePtrCellFamily();
    check("family-identity", family.id().equals("stableptrcell"));
    check("family-12-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    // All 12 entries present and distinct (F-P1 index/read sharing lives at
    // the RTS level — distinct entries delegating to one shared load — so
    // the family keeps one emitter per primop).
    check("family-12-distinct", family.emitters().size() == 12
        && family.emitters().values().stream().allMatch(e -> e != null));
  }

  private static Primops.Spec localSpec(String name) {
    Shape shape = SHAPES.get(name);
    if (shape == null) {
      throw new AssertionError("unknown op " + name);
    }
    Primops.Emitter emitter = new StablePtrCellFamily().emitters().get(name);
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

  private static long checkcasts(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof TypeCheckInstruction check
            && check.opcode() == Opcode.CHECKCAST)
        .count();
  }

  private static MethodHandles.Lookup hidden(byte[] bytes, String tag) throws Exception {
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    return MethodHandles.lookup().defineHiddenClass(bytes, true);
  }

  /** Emit an (Object, long) -> Object[] read/index stub with relocated slots. */
  private static MethodHandle emitRead(String tag, Primops.Spec spec, String method,
      long wantCheckcasts) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.SpcReadStub" + tag);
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
    check(tag + "-single-rts-call " + method,
        rtsInvokes(bytes, "ghcjvm/rts/StablePtrCells", method) == 1);
    check(tag + "-checkcasts-" + wantCheckcasts, checkcasts(bytes) == wantCheckcasts);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(Object[].class, Object.class, long.class));
  }

  /** Emit an (Object, long, Object) -> void write stub with relocated slots. */
  private static MethodHandle emitWrite(String tag, Primops.Spec spec, String method,
      long wantCheckcasts) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.SpcWriteStub" + tag);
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
        rtsInvokes(bytes, "ghcjvm/rts/StablePtrCells", method) == 1
            && allInvokes(bytes) == 1);
    check(tag + "-checkcasts-" + wantCheckcasts, checkcasts(bytes) == wantCheckcasts);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
  }

  private static Object[] readCells(MethodHandle mh, Object carrier, long off) throws Throwable {
    return (Object[]) mh.invokeExact(carrier, off);
  }

  private static Object readCell(MethodHandle mh, Object carrier, long off) throws Throwable {
    Object[] cells = readCells(mh, carrier, off);
    if (!cells[1].equals(0x123456789abcdef0L) || !cells[2].equals(0x0fedcba987654321L)) {
      throw new AssertionError("result slot neighbors clobbered");
    }
    return cells[0];
  }

  private static void writeCell(MethodHandle mh, Object carrier, long off, Object v)
      throws Throwable {
    mh.invokeExact(carrier, off, v);
  }

  private record Stubs(MethodHandle baIndex, MethodHandle baRead, MethodHandle baWrite,
      MethodHandle baIndexAt, MethodHandle baReadAt, MethodHandle baWriteAt,
      MethodHandle offIndex, MethodHandle offRead, MethodHandle offWrite,
      MethodHandle offIndexAt, MethodHandle offReadAt, MethodHandle offWriteAt) {}

  private static Stubs stubs() throws Exception {
    // Bytearray stubs carry zero checkcasts (carrier and value are plain
    // Objects, validated inside the RTS); offaddr stubs cast the base only.
    return new Stubs(
        emitRead("BaIndex", localSpec("indexStablePtrArray#"), "indexStablePtrArray", 0),
        emitRead("BaRead", localSpec("readStablePtrArray#"), "readStablePtrArray", 0),
        emitWrite("BaWrite", localSpec("writeStablePtrArray#"), "writeStablePtrArray", 0),
        emitRead("BaIndexAt", localSpec("indexWord8ArrayAsStablePtr#"),
            "indexWord8ArrayAsStablePtr", 0),
        emitRead("BaReadAt", localSpec("readWord8ArrayAsStablePtr#"),
            "readWord8ArrayAsStablePtr", 0),
        emitWrite("BaWriteAt", localSpec("writeWord8ArrayAsStablePtr#"),
            "writeWord8ArrayAsStablePtr", 0),
        emitRead("OffIndex", localSpec("indexStablePtrOffAddr#"), "indexStablePtrOffAddr", 1),
        emitRead("OffRead", localSpec("readStablePtrOffAddr#"), "readStablePtrOffAddr", 1),
        emitWrite("OffWrite", localSpec("writeStablePtrOffAddr#"), "writeStablePtrOffAddr", 1),
        emitRead("OffIndexAt", localSpec("indexWord8OffAddrAsStablePtr#"),
            "indexWord8OffAddrAsStablePtr", 1),
        emitRead("OffReadAt", localSpec("readWord8OffAddrAsStablePtr#"),
            "readWord8OffAddrAsStablePtr", 1),
        emitWrite("OffWriteAt", localSpec("writeWord8OffAddrAsStablePtr#"),
            "writeWord8OffAddrAsStablePtr", 1));
  }

  private static ByteArray frozenPinned(int n) {
    return new ByteArray(n, true).freeze();
  }

  /**
   * Zero bytes with no registration refuse on all 8 read/index emitters:
   * there is no zero rule and no StablePtr null word. Unaligned offsets
   * refuse as unregistered too, never as an alignment fault.
   */
  private static void unregisteredRefusals(Stubs s) throws Throwable {
    ByteArray mutable = new ByteArray(32, true);
    ByteArray frozen = frozenPinned(32);
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      Object[][] arms = {
          {s.baRead(), mutable, 0L}, {s.baReadAt(), mutable, 0L},
          {s.baIndex(), frozen, 0L}, {s.baIndexAt(), frozen, 0L},
          {s.offRead(), base, 0L}, {s.offReadAt(), base, 0L},
          {s.offIndex(), base, 0L}, {s.offIndexAt(), base, 0L},
          {s.baRead(), mutable, 3L}, {s.offRead(), base, 2L},
          {s.baReadAt(), mutable, 1L}, {s.baIndexAt(), frozen, 3L},
          {s.offReadAt(), base, 5L}, {s.offIndexAt(), base, 7L}};
      for (Object[] arm : arms) {
        MethodHandle mh = (MethodHandle) arm[0];
        Object carrier = arm[1];
        long off = (long) arm[2];
        try {
          readCell(mh, carrier, off);
          throw new AssertionError("unregistered did not refuse " + off);
        } catch (IllegalStateException ex) {
          if (ex.getMessage() == null || !ex.getMessage().contains("unregistered lifted cell")) {
            throw new AssertionError("unregistered wrong message " + ex);
          }
        }
      }
      check("unregistered-x14", true);
    }
  }

  /**
   * Guest write-then-read roundtrips through the emitted stubs: every
   * write registers its cell, and every read returns the identical
   * carrier. F-P1: the index emitters agree with the read emitters.
   */
  private static void writeReadRoundtrips(Stubs s) throws Throwable {
    StableTable.StablePtr a = StableTable.RUNTIME.mkPtr(41);
    StableTable.StablePtr b = StableTable.RUNTIME.mkPtr(7);
    StableTable.StablePtr c = StableTable.RUNTIME.mkPtr(9);
    StableTable.StablePtr d = StableTable.RUNTIME.mkPtr(11);
    try {
      ByteArray carrier = new ByteArray(32, true);
      writeCell(s.baWrite(), carrier, 1, a);
      check("roundtrip-ba-elem", readCell(s.baRead(), carrier, 1) == a);
      writeCell(s.baWriteAt(), carrier, 16, b);
      check("roundtrip-ba-at", readCell(s.baReadAt(), carrier, 16) == b);
      // F-P1: the frozen view of the same array indexes the written cells.
      ByteArray frozen = carrier.freeze();
      check("roundtrip-ba-index", readCell(s.baIndex(), frozen, 1) == a);
      check("roundtrip-ba-indexAt", readCell(s.baIndexAt(), frozen, 16) == b);
      try (NativeSegment seg = new NativeSegment(32)) {
        Addr base = seg.addr(0);
        writeCell(s.offWrite(), base, 0, c);
        check("roundtrip-off-elem", readCell(s.offRead(), base, 0) == c);
        check("roundtrip-off-index", readCell(s.offIndex(), base, 0) == c);
        writeCell(s.offWriteAt(), base, 16, d);
        check("roundtrip-off-at", readCell(s.offReadAt(), base, 16) == d);
        check("roundtrip-off-indexAt", readCell(s.offIndexAt(), base, 16) == d);
        // deRef/eq observables through stub-loaded carriers.
        check("roundtrip-deref", StablePtrOps.deRef(readCell(s.offRead(), base, 0)).equals(9));
        check("roundtrip-eq",
            StablePtrOps.equal(readCell(s.baRead(), carrier, 1),
                readCell(s.baIndex(), frozen, 1)) == 1L
                && StablePtrOps.equal(readCell(s.baRead(), carrier, 1),
                    readCell(s.baReadAt(), carrier, 16)) == 0L);
      }
    } finally {
      StableTable.RUNTIME.free(a.id);
      StableTable.RUNTIME.free(b.id);
      StableTable.RUNTIME.free(c.id);
      StableTable.RUNTIME.free(d.id);
    }
  }

  /**
   * Word8As is unaligned-tolerant (contrast F-A2): every byte offset with
   * a full 8-byte in-span cell roundtrips through the emitted stubs.
   */
  private static void word8Tolerant(Stubs s) throws Throwable {
    StableTable.StablePtr p = StableTable.RUNTIME.mkPtr(1);
    StableTable.StablePtr q = StableTable.RUNTIME.mkPtr(2);
    try {
      for (long off : new long[] {1, 2, 3, 4, 5, 6, 7, 9, 15, 17, 23}) {
        ByteArray carrier = new ByteArray(32, true);
        try (NativeSegment seg = new NativeSegment(32)) {
          Addr base = seg.addr(0);
          writeCell(s.baWriteAt(), carrier, off, p);
          if (readCell(s.baReadAt(), carrier, off) != p) {
            throw new AssertionError("bytearray unaligned lost " + off);
          }
          if (readCell(s.baIndexAt(), carrier.freeze(), off) != p) {
            throw new AssertionError("bytearray unaligned index lost " + off);
          }
          writeCell(s.offWriteAt(), base, off, q);
          if (readCell(s.offReadAt(), base, off) != q) {
            throw new AssertionError("offaddr unaligned lost " + off);
          }
          if (readCell(s.offIndexAt(), base, off) != q) {
            throw new AssertionError("offaddr unaligned index lost " + off);
          }
        }
      }
      check("word8-tolerant-x44", true);
    } finally {
      StableTable.RUNTIME.free(p.id);
      StableTable.RUNTIME.free(q.id);
    }
  }

  /**
   * Element index 1 aliases byte offset 8 (one cell, two views); byte
   * offset 1 is a distinct cell from element index 0.
   */
  private static void scaleProbes(Stubs s) throws Throwable {
    StableTable.StablePtr a = StableTable.RUNTIME.mkPtr(1);
    StableTable.StablePtr b = StableTable.RUNTIME.mkPtr(2);
    try {
      ByteArray carrier = new ByteArray(32, true);
      writeCell(s.baWrite(), carrier, 1, a);
      check("scale-ba-alias", readCell(s.baReadAt(), carrier, 8) == a
          && readCell(s.baRead(), carrier, 1) == a);
      ByteArray other = new ByteArray(32, true);
      writeCell(s.baWriteAt(), other, 1, b);
      check("scale-ba-distinct", readCell(s.baReadAt(), other, 1) == b);
      try {
        readCell(s.baRead(), other, 0);
        throw new AssertionError("scale byte1 visible at elem0");
      } catch (IllegalStateException ex) {
        check("scale-ba-elem0-unreg",
            ex.getMessage() != null && ex.getMessage().contains("unregistered lifted cell"));
      }
      try (NativeSegment seg = new NativeSegment(32)) {
        Addr base = seg.addr(0);
        writeCell(s.offWrite(), base, 1, a);
        check("scale-off-alias", readCell(s.offReadAt(), base, 8) == a
            && readCell(s.offIndex(), base, 1) == a);
      }
      try (NativeSegment seg = new NativeSegment(32)) {
        Addr base = seg.addr(0);
        writeCell(s.offWriteAt(), base, 1, b);
        check("scale-off-distinct", readCell(s.offReadAt(), base, 1) == b);
        try {
          readCell(s.offRead(), base, 0);
          throw new AssertionError("scale off byte1 visible at elem0");
        } catch (IllegalStateException ex) {
          check("scale-off-elem0-unreg",
              ex.getMessage() != null && ex.getMessage().contains("unregistered lifted cell"));
        }
      }
    } finally {
      StableTable.RUNTIME.free(a.id);
      StableTable.RUNTIME.free(b.id);
    }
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

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure,
          failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  /** Every read/index/write emitter gets span/overflow/negative arms (F-B1). */
  private static void negatives(Stubs s) throws Throwable {
    StableTable.StablePtr v = StableTable.RUNTIME.mkPtr(0);
    try {
      ByteArray carrier = new ByteArray(16, true);
      ByteArray frozen = frozenPinned(16);
      ByteArray narrow = new ByteArray(12, true);
      // Past-end: element index 2 -> byte 16; byte offset 16.
      expect("neg-baRead-past-end", IndexOutOfBoundsException.class,
          () -> readCell(s.baRead(), carrier, 2));
      expect("neg-baIndex-past-end", IndexOutOfBoundsException.class,
          () -> readCell(s.baIndex(), frozen, 2));
      expect("neg-baReadAt-past-end", IndexOutOfBoundsException.class,
          () -> readCell(s.baReadAt(), carrier, 16));
      expect("neg-baIndexAt-past-end", IndexOutOfBoundsException.class,
          () -> readCell(s.baIndexAt(), frozen, 16));
      expect("neg-baWrite-past-end", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWrite(), carrier, 2, v));
      expect("neg-baWriteAt-past-end", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWriteAt(), carrier, 16, v));
      // Partial cell: 12-byte carrier, cell at 8 needs bytes 8..15.
      expect("neg-baRead-partial", IndexOutOfBoundsException.class,
          () -> readCell(s.baRead(), narrow, 1));
      expect("neg-baReadAt-partial", IndexOutOfBoundsException.class,
          () -> readCell(s.baReadAt(), narrow, 8));
      expect("neg-baWriteAt-partial", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWriteAt(), narrow, 8, v));
      // Negative out-of-span.
      expect("neg-baRead-negative", IndexOutOfBoundsException.class,
          () -> readCell(s.baRead(), carrier, -1));
      expect("neg-baIndex-negative", IndexOutOfBoundsException.class,
          () -> readCell(s.baIndex(), frozen, -1));
      expect("neg-baReadAt-negative", IndexOutOfBoundsException.class,
          () -> readCell(s.baReadAt(), carrier, -8));
      expect("neg-baWrite-negative", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWrite(), carrier, -1, v));
      // Element scale overflow/underflow.
      expect("neg-baRead-mulmax", IndexOutOfBoundsException.class,
          () -> readCell(s.baRead(), carrier, Long.MAX_VALUE));
      expect("neg-baIndex-mulmin", IndexOutOfBoundsException.class,
          () -> readCell(s.baIndex(), frozen, Long.MIN_VALUE));
      expect("neg-baWrite-mulmin", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWrite(), carrier, Long.MIN_VALUE, v));
      // Word8As extremes are span faults, never alignment refusals.
      expect("neg-baReadAt-max", IndexOutOfBoundsException.class,
          () -> readCell(s.baReadAt(), carrier, Long.MAX_VALUE));
      expect("neg-baReadAt-min", IndexOutOfBoundsException.class,
          () -> readCell(s.baReadAt(), carrier, Long.MIN_VALUE));
      expect("neg-baWriteAt-max", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWriteAt(), carrier, Long.MAX_VALUE, v));
      // Logical span: shrink first (no cells), then past-logical cells
      // refuse even though the owner allocation still covers them.
      ByteArray grown = new ByteArray(32, true);
      grown.pin();
      grown.shrink(16);
      expectMsg("neg-baWrite-logical", IndexOutOfBoundsException.class, "logical span",
          () -> writeCell(s.baWrite(), grown, 2, v));
      expectMsg("neg-baRead-logical", IndexOutOfBoundsException.class, "logical span",
          () -> readCell(s.baRead(), grown, 3));
      try (NativeSegment seg = new NativeSegment(16)) {
        Addr base = seg.addr(0);
        expect("neg-offRead-past-end", IndexOutOfBoundsException.class,
            () -> readCell(s.offRead(), base, 2));
        expect("neg-offIndex-past-end", IndexOutOfBoundsException.class,
            () -> readCell(s.offIndex(), base, 2));
        expect("neg-offReadAt-past-end", IndexOutOfBoundsException.class,
            () -> readCell(s.offReadAt(), base, 16));
        expect("neg-offIndexAt-past-end", IndexOutOfBoundsException.class,
            () -> readCell(s.offIndexAt(), base, 16));
        expect("neg-offWrite-past-end", IndexOutOfBoundsException.class,
            () -> writeCell(s.offWrite(), base, 2, v));
        expect("neg-offWriteAt-past-end", IndexOutOfBoundsException.class,
            () -> writeCell(s.offWriteAt(), base, 16, v));
        expect("neg-offReadAt-partial", IndexOutOfBoundsException.class,
            () -> readCell(s.offReadAt(), base, 9));
        expect("neg-offRead-negative", IndexOutOfBoundsException.class,
            () -> readCell(s.offRead(), base, -1));
        expect("neg-offReadAt-negative", IndexOutOfBoundsException.class,
            () -> readCell(s.offReadAt(), base, -1));
        expect("neg-offWrite-negative", IndexOutOfBoundsException.class,
            () -> writeCell(s.offWrite(), base, -1, v));
        expect("neg-offRead-mulmax", IndexOutOfBoundsException.class,
            () -> readCell(s.offRead(), base, Long.MAX_VALUE));
        expect("neg-offWrite-mulmin", IndexOutOfBoundsException.class,
            () -> writeCell(s.offWrite(), base, Long.MIN_VALUE, v));
        expect("neg-offReadAt-max", IndexOutOfBoundsException.class,
            () -> readCell(s.offReadAt(), base, Long.MAX_VALUE));
        expect("neg-offReadAt-min", IndexOutOfBoundsException.class,
            () -> readCell(s.offReadAt(), base, Long.MIN_VALUE));
        // Token add overflow: base near MAX + index 1.
        Addr high = seg.addr(Long.MAX_VALUE - 4);
        expectMsg("neg-offRead-add-overflow", IndexOutOfBoundsException.class,
            "addr+offset overflow", () -> readCell(s.offRead(), high, 1));
      }
      // Refused writes publish nothing and store no bytes: a later load
      // refuses as unregistered and the payload is still zero.
      expect("neg-refused-write", IndexOutOfBoundsException.class,
          () -> writeCell(s.baWrite(), carrier, 99, v));
      expectMsg("neg-refused-write-unreg", IllegalStateException.class,
          "unregistered lifted cell", () -> readCell(s.baRead(), carrier, 0));
      check("neg-refused-writes-unchanged", carrier.readInt64(0) == 0L);
    } finally {
      StableTable.RUNTIME.free(v.id);
    }
  }

  private static void carrierProfiles(Stubs s) throws Throwable {
    StableTable.StablePtr v = StableTable.RUNTIME.mkPtr(0);
    try {
      ByteArray mutablePinned = new ByteArray(16, true);
      ByteArray frozenPinned = frozenPinned(16);
      ByteArray heapMutable = new ByteArray(16);
      ByteArray heapFrozen = new ByteArray(16).freeze();
      // Mutable carriers refuse on the index pair; frozen carriers refuse
      // on the read/write quads; heap carriers refuse everywhere.
      expectMsg("prof-mutable-baIndex", IllegalStateException.class, "on mutable",
          () -> readCell(s.baIndex(), mutablePinned, 0));
      expectMsg("prof-mutable-baIndexAt", IllegalStateException.class, "on mutable",
          () -> readCell(s.baIndexAt(), mutablePinned, 0));
      expectMsg("prof-frozen-baRead", IllegalStateException.class, "frozen",
          () -> readCell(s.baRead(), frozenPinned, 0));
      expectMsg("prof-frozen-baReadAt", IllegalStateException.class, "frozen",
          () -> readCell(s.baReadAt(), frozenPinned, 0));
      expectMsg("prof-frozen-baWrite", IllegalStateException.class, "frozen",
          () -> writeCell(s.baWrite(), frozenPinned, 0, v));
      expectMsg("prof-frozen-baWriteAt", IllegalStateException.class, "frozen",
          () -> writeCell(s.baWriteAt(), frozenPinned, 0, v));
      expectMsg("prof-heap-baIndex", IllegalStateException.class, "unpinned",
          () -> readCell(s.baIndex(), heapFrozen, 0));
      expectMsg("prof-heap-baRead", IllegalStateException.class, "unpinned",
          () -> readCell(s.baRead(), heapMutable, 0));
      expectMsg("prof-heap-baWrite", IllegalStateException.class, "unpinned",
          () -> writeCell(s.baWrite(), heapMutable, 0, v));
      expectMsg("prof-heap-baReadAt", IllegalStateException.class, "unpinned",
          () -> readCell(s.baReadAt(), heapMutable, 0));
      // Foreign carriers refuse as not-a-carrier on all six emitters.
      expect("prof-foreign-baIndex", IllegalArgumentException.class,
          () -> readCell(s.baIndex(), "nope", 0));
      expect("prof-foreign-baRead", IllegalArgumentException.class,
          () -> readCell(s.baRead(), "nope", 0));
      expect("prof-foreign-baWrite", IllegalArgumentException.class,
          () -> writeCell(s.baWrite(), "nope", 0, v));
      expect("prof-foreign-baIndexAt", IllegalArgumentException.class,
          () -> readCell(s.baIndexAt(), "nope", 0));
      expect("prof-foreign-baReadAt", IllegalArgumentException.class,
          () -> readCell(s.baReadAt(), "nope", 0));
      expect("prof-foreign-baWriteAt", IllegalArgumentException.class,
          () -> writeCell(s.baWriteAt(), "nope", 0, v));
      try (NativeSegment seg = new NativeSegment(16)) {
        Addr pure = Addr.pure(8L);
        Addr staticBase = Addr.staticBytes(new byte[16]);
        NativeSegment vt = new NativeSegment(8);
        Addr closedBase = vt.addr(0);
        vt.close();
        // Null/pure/static/closed bases refuse on all six offaddr emitters
        // with RTS causes (null passes the base checkcast, then refuses).
        Object[][] bases = {
            {null, "null base Addr"}, {pure, "wrong-profile"},
            {staticBase, "static Addr"}, {closedBase, "closed or missing"}};
        MethodHandle[] reads = {s.offIndex(), s.offRead(), s.offIndexAt(), s.offReadAt()};
        MethodHandle[] writes = {s.offWrite(), s.offWriteAt()};
        for (Object[] arm : bases) {
          final Object base = arm[0];
          String cause = (String) arm[1];
          for (MethodHandle mh : reads) {
            try {
              readCell(mh, base, 0);
              throw new AssertionError("bad base read accepted");
            } catch (IllegalStateException ex) {
              if (ex.getMessage() == null || !ex.getMessage().contains(cause)) {
                throw new AssertionError("bad base read wrong cause " + ex);
              }
            }
          }
          for (MethodHandle mh : writes) {
            try {
              writeCell(mh, base, 0, v);
              throw new AssertionError("bad base write accepted");
            } catch (IllegalStateException ex) {
              if (ex.getMessage() == null || !ex.getMessage().contains(cause)) {
                throw new AssertionError("bad base write wrong cause " + ex);
              }
            }
          }
        }
        check("prof-offaddr-bases-x24", true);
        // Non-Addr bases fail the emitter's base checkcast.
        MethodHandle[] allOff = {s.offIndex(), s.offRead(), s.offIndexAt(), s.offReadAt()};
        for (MethodHandle mh : allOff) {
          expect("prof-base-cast-read", ClassCastException.class,
              () -> readCell(mh, "nope", 0));
        }
        expect("prof-base-cast-write", ClassCastException.class,
            () -> writeCell(s.offWrite(), "nope", 0, v));
        expect("prof-base-cast-writeAt", ClassCastException.class,
            () -> writeCell(s.offWriteAt(), "nope", 0, v));
        // Impostor VALUES refuse inside the RTS validator on all four
        // write emitters — never a ClassCastException (no value checkcast).
        Addr base = seg.addr(0);
        ByteArray carrier = new ByteArray(16, true);
        Object[] impostors = {"sp", Addr.nullAddr(), 42L};
        MethodHandle[] baWrites = {s.baWrite(), s.baWriteAt()};
        MethodHandle[] offWrites = {s.offWrite(), s.offWriteAt()};
        for (Object impostor : impostors) {
          final Object bad = impostor;
          for (MethodHandle mh : baWrites) {
            expectMsg("prof-impostor-ba", IllegalStateException.class,
                "non-StablePtr carrier", () -> writeCell(mh, carrier, 0, bad));
          }
          for (MethodHandle mh : offWrites) {
            expectMsg("prof-impostor-off", IllegalStateException.class,
                "non-StablePtr carrier", () -> writeCell(mh, base, 0, bad));
          }
        }
        // Null values refuse with cause on all four write emitters.
        for (MethodHandle mh : baWrites) {
          expectMsg("prof-null-value-ba", IllegalStateException.class,
              "null carrier", () -> writeCell(mh, carrier, 0, null));
        }
        for (MethodHandle mh : offWrites) {
          expectMsg("prof-null-value-off", IllegalStateException.class,
              "null carrier", () -> writeCell(mh, base, 0, null));
        }
      }
    } finally {
      StableTable.RUNTIME.free(v.id);
    }
  }

  /** Stale-after-free refuses through the emitted read/index stubs. */
  private static void staleLoads(Stubs s) throws Throwable {
    StableTable.StablePtr a = StableTable.RUNTIME.mkPtr(1);
    StableTable.StablePtr b = StableTable.RUNTIME.mkPtr(2);
    ByteArray carrier = new ByteArray(32, true);
    writeCell(s.baWrite(), carrier, 0, a);
    ByteArray frozen = carrier.freeze();
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      writeCell(s.offWrite(), base, 1, b);
      check("stale-setup", readCell(s.baRead(), carrier, 0) == a
          && readCell(s.offRead(), base, 1) == b);
      StableTable.RUNTIME.free(a.id);
      StableTable.RUNTIME.free(b.id);
      expectMsg("stale-baRead", IllegalStateException.class, "stale StablePtr",
          () -> readCell(s.baRead(), carrier, 0));
      expectMsg("stale-baIndex", IllegalStateException.class, "stale StablePtr",
          () -> readCell(s.baIndex(), frozen, 0));
      expectMsg("stale-offRead", IllegalStateException.class, "stale StablePtr",
          () -> readCell(s.offRead(), base, 1));
      expectMsg("stale-offIndex", IllegalStateException.class, "stale StablePtr",
          () -> readCell(s.offIndex(), base, 1));
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    Stubs s = stubs();
    unregisteredRefusals(s);
    writeReadRoundtrips(s);
    word8Tolerant(s);
    scaleProbes(s);
    negatives(s);
    carrierProfiles(s);
    staleLoads(s);
    System.out.println("stableptrcell-emit-checks " + checks);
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
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/stableptrcell/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/stableptrcell/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /** Pin the committed positive fixture shapes without needing Spec wiring. */
  private static void pinPositiveFixture() throws Exception {
    Doc doc = readFixture("SpcPositive.jstg.json");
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
    check("positive-covers-all-12-ops", seen.keySet().equals(SHAPES.keySet()));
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
              new Admission(Map.of("MSpc", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture-" + name + "-" + op, op, refusal);
          files++;
        }
      }
    }
    check("four-refusal-fixtures-consumed", files == 4);
    pinPositiveFixture();
    System.out.println("stableptrcell refusals passed: inline shape refusals, "
        + "4 fixture refusals, positive shapes pinned");
  }

  private static void registeredMode() throws Exception {
    // Post-coordinator wiring: all 12 Specs registered with frozen shapes,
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
    Doc doc = readFixture("SpcPositive.jstg.json");
    int accepted = 0;
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MSpc", doc)).admitBind(doc, bind).refusal();
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-admits-" + ((OpE) body).op().name(), refusal == null);
        accepted++;
      }
    }
    check("positive-admits-all-12-binds", accepted == 12);
    System.out.println("stableptrcell-registered 12");
  }

  public static void main(String[] args) throws Throwable {
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("refusals")));
    if (!simple) {
      System.err.println("usage: StablePtrCellEmitCheck [family|refusals|registered]");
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
