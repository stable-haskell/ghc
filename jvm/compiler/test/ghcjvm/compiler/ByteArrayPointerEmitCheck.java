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
import java.lang.classfile.ClassFile;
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
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * Goal 0024 Q2 bytearray-pointer lane (L2b) emit check: the 6 {@link
 * ByteArrayPointerFamily} emitters through local Specs (frozen shapes, not
 * live registration) with relocated slots and decoys. Every stub is
 * verified, its exact RTS call shape is asserted from the classfile (reads
 * call the matching {@code ByteArrayPointerOps} entrypoint and nothing
 * else), and behavior is run: zero-cell null loads, unregistered refusals
 * with exact messages, Word8As scale probes, write-then-read honesty,
 * carrier-resolution refusals, and fail-closed negatives on every emitter.
 *
 * <p>Registered-cell roundtrips need the package-private install API, so
 * they live in {@code ghcjvm.rts.ByteArrayPointerCheck} (same underlying
 * methods this check pins the emitters to); this check covers everything
 * reachable without registration. Refusal fixtures and the inline
 * admission battery are regime-aware: pre-integration every admission
 * refuses naming the missing support, post-integration malformed shapes
 * refuse as shape mismatches.
 *
 * <p>Modes: default runs {@code family} + {@code refusals}; {@code
 * registered} proves live {@code Primops.spec} shapes and positive
 * admission (post-coordinator wiring; red on the parent, which is the
 * failing-first signal). Run: {@code timeout 120 java -Xmx1g
 * --enable-native-access=ALL-UNNAMED -cp <classes>
 * ghcjvm.compiler.ByteArrayPointerEmitCheck [family|refusals|registered]}
 * from the repository root (fixtures resolve relative to it).
 */
public final class ByteArrayPointerEmitCheck {
  private ByteArrayPointerEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final Set<String> NAMES = Set.of(
      "indexAddrArray#", "readAddrArray#", "writeAddrArray#",
      "indexWord8ArrayAsAddr#", "readWord8ArrayAsAddr#", "writeWord8ArrayAsAddr#");

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static final Map<String, Shape> SHAPES = Map.of(
      "indexAddrArray#", new Shape(2, 1,
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR)),
      "readAddrArray#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      "writeAddrArray#", new Shape(4, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)),
      "indexWord8ArrayAsAddr#", new Shape(2, 1,
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR)),
      "readWord8ArrayAsAddr#", new Shape(3, 2,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      "writeWord8ArrayAsAddr#", new Shape(4, 1,
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)));

  private static final List<String> REFUSE_FIXTURES = List.of(
      "BapRefuseArity.jstg.json", "BapRefuseLane.jstg.json",
      "BapRefuseResult.jstg.json", "BapRefuseState.jstg.json");

  private static void familyIdentity() {
    ByteArrayPointerFamily family = new ByteArrayPointerFamily();
    check("family-identity", family.id().equals("bytearraypointer"));
    check("family-6-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    // Deliberate non-F-P1 split: index resolves frozen pinned carriers
    // while read resolves mutable pinned carriers, so the emitters differ.
    check("family-index-read-distinct",
        family.emitters().get("indexAddrArray#")
            != family.emitters().get("readAddrArray#")
            && family.emitters().get("indexWord8ArrayAsAddr#")
                != family.emitters().get("readWord8ArrayAsAddr#"));
  }

  private static Primops.Spec localSpec(String name) {
    Shape shape = SHAPES.get(name);
    if (shape == null) {
      throw new AssertionError("unknown op " + name);
    }
    Primops.Emitter emitter = new ByteArrayPointerFamily().emitters().get(name);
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

  private static MethodHandles.Lookup hidden(byte[] bytes, String tag) throws Exception {
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    return MethodHandles.lookup().defineHiddenClass(bytes, true);
  }

  /** Emit an (Object, long) -> Object[] read/index stub with relocated slots. */
  private static MethodHandle emitRead(String tag, Primops.Spec spec, String method)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.BapReadStub" + tag);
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
        rtsInvokes(bytes, "ghcjvm/rts/ByteArrayPointerOps", method) == 1);
    return lookup.findStatic(lookup.lookupClass(), "rd",
        MethodType.methodType(Object[].class, Object.class, long.class));
  }

  /** Emit an (Object, long, Object) -> void write stub with relocated slots. */
  private static MethodHandle emitWrite(String tag, Primops.Spec spec, String method)
      throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.BapWriteStub" + tag);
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
        rtsInvokes(bytes, "ghcjvm/rts/ByteArrayPointerOps", method) == 1
            && allInvokes(bytes) == 1);
    return lookup.findStatic(lookup.lookupClass(), "wr",
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
  }

  private static Object[] readCells(MethodHandle mh, Object carrier, long off) throws Throwable {
    return (Object[]) mh.invokeExact(carrier, off);
  }

  private static Addr readAddr(MethodHandle mh, Object carrier, long off) throws Throwable {
    Object[] cells = readCells(mh, carrier, off);
    if (!cells[1].equals(0x123456789abcdef0L) || !cells[2].equals(0x0fedcba987654321L)) {
      throw new AssertionError("result slot neighbors clobbered");
    }
    return (Addr) cells[0];
  }

  private static void writeAddr(MethodHandle mh, Object carrier, long off, Addr v)
      throws Throwable {
    mh.invokeExact(carrier, off, (Object) v);
  }

  private record Stubs(MethodHandle indexAddr, MethodHandle readAddr, MethodHandle writeAddr,
      MethodHandle indexWord8, MethodHandle readWord8, MethodHandle writeWord8) {}

  private static Stubs stubs() throws Exception {
    return new Stubs(
        emitRead("IndexAddr", localSpec("indexAddrArray#"), "indexAddrArray"),
        emitRead("ReadAddr", localSpec("readAddrArray#"), "readAddrArray"),
        emitWrite("WriteAddr", localSpec("writeAddrArray#"), "writeAddrArray"),
        emitRead("IndexWord8", localSpec("indexWord8ArrayAsAddr#"), "indexWord8ArrayAsAddr"),
        emitRead("ReadWord8", localSpec("readWord8ArrayAsAddr#"), "readWord8ArrayAsAddr"),
        emitWrite("WriteWord8", localSpec("writeWord8ArrayAsAddr#"), "writeWord8ArrayAsAddr"));
  }

  private static ByteArray frozenPinned(int n) {
    return new ByteArray(n, true).freeze();
  }

  private static void zeroCells(Stubs s) throws Throwable {
    ByteArray mutable = new ByteArray(32, true);
    ByteArray frozen = frozenPinned(32);
    // Zero words load as null on all four read/index emitters (no
    // registration needed for the zero rule).
    Addr a = readAddr(s.indexAddr(), frozen, 0);
    check("zero-indexAddr-null", a.eq(Addr.nullAddr())
        && a.profile() == Addr.Profile.PURE && a.token == 0);
    Addr b = readAddr(s.readAddr(), mutable, 0);
    check("zero-readAddr-null", b.eq(Addr.nullAddr())
        && b.profile() == Addr.Profile.PURE && b.token == 0);
    Addr c = readAddr(s.readWord8(), mutable, 8);
    check("zero-readWord8-null", c.eq(Addr.nullAddr()));
    Addr d = readAddr(s.indexWord8(), frozen, 8);
    check("zero-indexWord8-null", d.eq(Addr.nullAddr()));
    Addr e = readAddr(s.readAddr(), mutable, 3);
    check("zero-readAddr-index3-null", e.eq(Addr.nullAddr()));
  }

  private static void unregisteredRefusals(Stubs s) throws Throwable {
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray mutable = new ByteArray(32, true);
      ByteArray pre = new ByteArray(32, true);
      // Nonzero words with no trusted table refuse on every read emitter.
      mutable.writeInt64(0, target.baseAddress());
      mutable.writeInt64(8, target.baseAddress());
      mutable.writeInt64(16, 0x1234567890abcdefL);
      pre.writeInt64(0, target.baseAddress());
      pre.writeInt64(8, target.baseAddress());
      ByteArray frozen = pre.freeze();
      Object[][] arms = {
          {s.readAddr(), mutable, 0L}, {s.readWord8(), mutable, 0L},
          {s.readAddr(), mutable, 1L}, {s.readWord8(), mutable, 8L},
          {s.indexAddr(), frozen, 0L}, {s.indexWord8(), frozen, 0L},
          {s.indexAddr(), frozen, 1L}, {s.indexWord8(), frozen, 8L},
          {s.readAddr(), mutable, 2L}};
      for (Object[] arm : arms) {
        MethodHandle mh = (MethodHandle) arm[0];
        Object carrier = arm[1];
        long off = (long) arm[2];
        try {
          readAddr(mh, carrier, off);
          throw new AssertionError("unregistered did not refuse " + off);
        } catch (IllegalStateException ex) {
          if (ex.getMessage() == null || !ex.getMessage().contains("unregistered pointer cell")) {
            throw new AssertionError("unregistered wrong message " + ex);
          }
        }
      }
      check("unregistered-x9", true);
    }
  }

  private static void unalignedRefusals(Stubs s) throws Throwable {
    ByteArray mutable = new ByteArray(32, true);
    ByteArray frozen = frozenPinned(32);
    // Every unaligned offset refuses on both Word8As read emitters, over
    // zero words included (shape checks precede the zero rule).
    for (long off : new long[] {1, 2, 3, 4, 5, 6, 7, 9, 15, 17, Long.MAX_VALUE}) {
      for (Object[] arm : new Object[][] {{s.readWord8(), mutable}, {s.indexWord8(), frozen}}) {
        try {
          readAddr((MethodHandle) arm[0], arm[1], off);
          throw new AssertionError("unaligned did not refuse " + off);
        } catch (IllegalStateException ex) {
          if (ex.getMessage() == null || !ex.getMessage().contains("unaligned byte offset")) {
            throw new AssertionError("unaligned wrong message " + ex);
          }
        }
      }
    }
    check("unaligned-x22", true);
  }

  private static void writeHonesty(Stubs s) throws Throwable {
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      // Emitted element write stores absolute bits; the emitted read then
      // refuses (guest words are untrusted).
      writeAddr(s.writeAddr(), carrier, 1, target.addr(4));
      check("honest-elem-bits", carrier.readInt64(8) == target.baseAddress() + 4);
      try {
        readAddr(s.readAddr(), carrier, 1);
        throw new AssertionError("elem written word loaded without registration");
      } catch (IllegalStateException ex) {
        check("honest-elem-stale", ex.getMessage() != null
            && ex.getMessage().contains("unregistered pointer cell"));
      }
      writeAddr(s.writeWord8(), carrier, 16, target.addr(0));
      check("honest-at-bits", carrier.readInt64(16) == target.baseAddress());
      try {
        readAddr(s.readWord8(), carrier, 16);
        throw new AssertionError("at written word loaded without registration");
      } catch (IllegalStateException ex) {
        check("honest-at-stale", ex.getMessage() != null
            && ex.getMessage().contains("unregistered pointer cell"));
      }
      // Null writes store zero and read back null on both views.
      writeAddr(s.writeAddr(), carrier, 0, Addr.nullAddr());
      check("honest-elem-null", carrier.readInt64(0) == 0
          && readAddr(s.readAddr(), carrier, 0).eq(Addr.nullAddr()));
      writeAddr(s.writeWord8(), carrier, 24, Addr.nullAddr());
      check("honest-at-null", carrier.readInt64(24) == 0
          && readAddr(s.readWord8(), carrier, 24).eq(Addr.nullAddr()));
      // Pure values store token bits verbatim.
      writeAddr(s.writeAddr(), carrier, 3, Addr.pure(0x77L));
      check("honest-pure-bits", carrier.readInt64(24) == 0x77L);
    }
  }

  private static void scaleProbes(Stubs s) throws Throwable {
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray carrier = new ByteArray(32, true);
      // Element index 1 touches bytes 8..15 (x8 scaling).
      carrier.setRange(0, 32, (byte) 0);
      writeAddr(s.writeAddr(), carrier, 1, target.addr(0));
      check("scale-elem-index1",
          carrier.readInt8(1) == 0 && carrier.readInt64(8) == target.baseAddress());
      // Word8As offset 8 touches the same cell (alias); offset 1 does not.
      carrier.setRange(0, 32, (byte) 0);
      writeAddr(s.writeWord8(), carrier, 8, target.addr(0));
      check("scale-at8-alias", carrier.readInt64(8) == target.baseAddress()
          && carrier.readInt8(1) == 0);
      carrier.setRange(0, 32, (byte) 0);
      writeAddr(s.writeWord8(), carrier, 1, Addr.pure(0x0102030405060708L));
      check("scale-at1-distinct", carrier.readInt8(1) == (byte) 0x08
          && carrier.readInt8(8) == (byte) 0x01
          && carrier.readInt8(0) == 0 && carrier.readInt8(9) == 0);
      // Reads agree on the alias cell: offset 8 == index 1 (both null here).
      carrier.setRange(0, 32, (byte) 0);
      check("scale-read-alias", readAddr(s.readWord8(), carrier, 8).eq(Addr.nullAddr())
          && readAddr(s.readAddr(), carrier, 1).eq(Addr.nullAddr()));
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

  /** Every read/index/write emitter gets span/overflow/negative arms (F-B1). */
  private static void negatives(Stubs s) throws Throwable {
    ByteArray carrier = new ByteArray(16, true);
    ByteArray frozen = frozenPinned(16);
    ByteArray narrow = new ByteArray(12, true);
    carrier.setRange(0, 16, (byte) 0x5a);
    // Past-end: element index 2 -> byte 16; byte offset 16.
    expect("neg-readAddr-past-end", IndexOutOfBoundsException.class,
        () -> readAddr(s.readAddr(), carrier, 2));
    expect("neg-indexAddr-past-end", IndexOutOfBoundsException.class,
        () -> readAddr(s.indexAddr(), frozen, 2));
    expect("neg-readWord8-past-end", IndexOutOfBoundsException.class,
        () -> readAddr(s.readWord8(), carrier, 16));
    expect("neg-indexWord8-past-end", IndexOutOfBoundsException.class,
        () -> readAddr(s.indexWord8(), frozen, 16));
    expect("neg-writeAddr-past-end", IndexOutOfBoundsException.class,
        () -> writeAddr(s.writeAddr(), carrier, 2, Addr.nullAddr()));
    expect("neg-writeWord8-past-end", IndexOutOfBoundsException.class,
        () -> writeAddr(s.writeWord8(), carrier, 16, Addr.nullAddr()));
    // Partial cell: 12-byte carrier, cell at 8 needs bytes 8..15.
    expect("neg-readAddr-partial", IndexOutOfBoundsException.class,
        () -> readAddr(s.readAddr(), narrow, 1));
    expect("neg-readWord8-partial", IndexOutOfBoundsException.class,
        () -> readAddr(s.readWord8(), narrow, 8));
    expect("neg-writeWord8-partial", IndexOutOfBoundsException.class,
        () -> writeAddr(s.writeWord8(), narrow, 8, Addr.nullAddr()));
    // Negative out-of-span.
    expect("neg-readAddr-negative", IndexOutOfBoundsException.class,
        () -> readAddr(s.readAddr(), carrier, -1));
    expect("neg-indexAddr-negative", IndexOutOfBoundsException.class,
        () -> readAddr(s.indexAddr(), frozen, -1));
    expect("neg-readWord8-negative", IndexOutOfBoundsException.class,
        () -> readAddr(s.readWord8(), carrier, -8));
    expect("neg-writeAddr-negative", IndexOutOfBoundsException.class,
        () -> writeAddr(s.writeAddr(), carrier, -1, Addr.nullAddr()));
    // Element scale overflow/underflow.
    expect("neg-readAddr-mulmax", IndexOutOfBoundsException.class,
        () -> readAddr(s.readAddr(), carrier, Long.MAX_VALUE));
    expect("neg-indexAddr-mulmin", IndexOutOfBoundsException.class,
        () -> readAddr(s.indexAddr(), frozen, Long.MIN_VALUE));
    expect("neg-writeAddr-mulmin", IndexOutOfBoundsException.class,
        () -> writeAddr(s.writeAddr(), carrier, Long.MIN_VALUE, Addr.nullAddr()));
    // Word8As extremes: MAX is unaligned (refusal), MAX-7 and MIN are
    // aligned span faults.
    expect("neg-readWord8-max-unaligned", IllegalStateException.class,
        () -> readAddr(s.readWord8(), carrier, Long.MAX_VALUE));
    expect("neg-indexWord8-max7-span", IndexOutOfBoundsException.class,
        () -> readAddr(s.indexWord8(), frozen, Long.MAX_VALUE - 7));
    expect("neg-readWord8-min-span", IndexOutOfBoundsException.class,
        () -> readAddr(s.readWord8(), carrier, Long.MIN_VALUE));
    // Refused writes left memory unchanged (bytewise).
    boolean clean = true;
    for (int i = 0; i < 16; i++) {
      clean &= carrier.readInt8(i) == (byte) 0x5a;
    }
    check("neg-refused-writes-unchanged", clean);
  }

  private static void carrierProfiles(Stubs s) throws Throwable {
    ByteArray mutablePinned = new ByteArray(16, true);
    ByteArray frozenPinned = frozenPinned(16);
    ByteArray heapMutable = new ByteArray(16);
    ByteArray heapFrozen = new ByteArray(16).freeze();
    // Mutable carriers refuse on the index pair; frozen carriers refuse on
    // the read/write triple; heap carriers refuse everywhere.
    expect("prof-mutable-indexAddr", IllegalStateException.class,
        () -> readAddr(s.indexAddr(), mutablePinned, 0));
    expect("prof-mutable-indexWord8", IllegalStateException.class,
        () -> readAddr(s.indexWord8(), mutablePinned, 0));
    expect("prof-frozen-readAddr", IllegalStateException.class,
        () -> readAddr(s.readAddr(), frozenPinned, 0));
    expect("prof-frozen-readWord8", IllegalStateException.class,
        () -> readAddr(s.readWord8(), frozenPinned, 0));
    expect("prof-frozen-writeAddr", IllegalStateException.class,
        () -> writeAddr(s.writeAddr(), frozenPinned, 0, Addr.nullAddr()));
    expect("prof-frozen-writeWord8", IllegalStateException.class,
        () -> writeAddr(s.writeWord8(), frozenPinned, 0, Addr.nullAddr()));
    expect("prof-heap-indexAddr", IllegalStateException.class,
        () -> readAddr(s.indexAddr(), heapFrozen, 0));
    expect("prof-heap-readAddr", IllegalStateException.class,
        () -> readAddr(s.readAddr(), heapMutable, 0));
    expect("prof-heap-writeAddr", IllegalStateException.class,
        () -> writeAddr(s.writeAddr(), heapMutable, 0, Addr.nullAddr()));
    expect("prof-heap-readWord8", IllegalStateException.class,
        () -> readAddr(s.readWord8(), heapMutable, 0));
    // Foreign carriers refuse as not-a-carrier on all six emitters.
    expect("prof-foreign-indexAddr", IllegalArgumentException.class,
        () -> readAddr(s.indexAddr(), "nope", 0));
    expect("prof-foreign-readAddr", IllegalArgumentException.class,
        () -> readAddr(s.readAddr(), "nope", 0));
    expect("prof-foreign-writeAddr", IllegalArgumentException.class,
        () -> writeAddr(s.writeAddr(), "nope", 0, Addr.nullAddr()));
    expect("prof-foreign-indexWord8", IllegalArgumentException.class,
        () -> readAddr(s.indexWord8(), "nope", 0));
    expect("prof-foreign-readWord8", IllegalArgumentException.class,
        () -> readAddr(s.readWord8(), "nope", 0));
    expect("prof-foreign-writeWord8", IllegalArgumentException.class,
        () -> writeAddr(s.writeWord8(), "nope", 0, Addr.nullAddr()));
    // Static and closed VALUES refuse on both write emitters.
    Addr staticValue = Addr.staticBytes(new byte[] {1});
    expect("prof-static-value-writeAddr", IllegalStateException.class,
        () -> writeAddr(s.writeAddr(), mutablePinned, 0, staticValue));
    expect("prof-static-value-writeWord8", IllegalStateException.class,
        () -> writeAddr(s.writeWord8(), mutablePinned, 0, staticValue));
    NativeSegment vt = new NativeSegment(8);
    Addr closedValue = vt.addr(0);
    vt.close();
    expect("prof-closed-value-writeAddr", IllegalStateException.class,
        () -> writeAddr(s.writeAddr(), mutablePinned, 0, closedValue));
    expect("prof-closed-value-writeWord8", IllegalStateException.class,
        () -> writeAddr(s.writeWord8(), mutablePinned, 0, closedValue));
    // Non-Addr values fail the emitter's checkcast before the RTS call.
    expect("prof-int-value-writeAddr", ClassCastException.class,
        () -> {
          s.writeAddr().invokeExact((Object) mutablePinned, 0L, (Object) "nope");
        });
    expect("prof-int-value-writeWord8", ClassCastException.class,
        () -> {
          s.writeWord8().invokeExact((Object) mutablePinned, 0L, (Object) "nope");
        });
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
    negatives(s);
    carrierProfiles(s);
    System.out.println("bytearraypointer-emit-checks " + checks);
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
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/bytearraypointer/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/bytearraypointer/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /** Pin the committed positive fixture shapes without needing Spec wiring. */
  private static void pinPositiveFixture() throws Exception {
    Doc doc = readFixture("BapPositive.jstg.json");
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
    check("positive-covers-all-6-ops", seen.keySet().equals(SHAPES.keySet()));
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
              new Admission(Map.of("MBap", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture-" + name + "-" + op, op, refusal);
          files++;
        }
      }
    }
    check("four-refusal-fixtures-consumed", files == 4);
    pinPositiveFixture();
    System.out.println("bytearraypointer refusals passed: inline shape refusals, "
        + "4 fixture refusals, positive shapes pinned");
  }

  private static void registeredMode() throws Exception {
    // Post-coordinator wiring: all 6 Specs registered with frozen shapes,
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
    Doc doc = readFixture("BapPositive.jstg.json");
    int accepted = 0;
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MBap", doc)).admitBind(doc, bind).refusal();
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-admits-" + ((OpE) body).op().name(), refusal == null);
        accepted++;
      }
    }
    check("positive-admits-all-6-binds", accepted == 6);
    System.out.println("bytearraypointer-registered 6");
  }

  public static void main(String[] args) throws Throwable {
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("refusals")));
    if (!simple) {
      System.err.println("usage: ByteArrayPointerEmitCheck [family|refusals|registered]");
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
