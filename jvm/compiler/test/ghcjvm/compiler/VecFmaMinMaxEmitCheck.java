// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.VecCarrier;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.FieldInstruction;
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
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * Focused checks for the six FMA/minmax templates and all 84 concrete emitters.
 *
 * <p>Scope (honest): handwritten-RTS direct calls through relocated-slot
 * stubs plus synthetic negative admission probes. Local Specs permit
 * pre-registration emitter evidence. Registered mode is deliberately red
 * until shared Specs and admission are wired. Real compiled-Haskell
 * transport (febuild JSTG survival, production JVM execution, native
 * scalar-model capture) stays coordinator-owned outstanding; the frozen
 * literal rows below are exact per-name expectations, not a native-vector
 * differential, and no SIMD performance is claimed.
 *
 * <p>Template attribution follows the FMA memo correction: fused names
 * claim only {@code VecFMAdd}/{@code VecFMSub}/{@code VecFNMAdd}/{@code
 * VecFNMSub} and min/max names only {@code VecMinOp}/{@code VecMaxOp}.
 */
public final class VecFmaMinMaxEmitCheck {
  private VecFmaMinMaxEmitCheck() {}
  private static int checks;
  private static final long DECOY_A = 0x123456789abcdef0L;
  private static final long DECOY_B = 0x0fedcba987654321L;
  private static final String[] FUSED_VERBS = {"fmadd", "fmsub", "fnmadd", "fnmsub"};
  private static final String[] FUSED_OPS = {"FMADD", "FMSUB", "FNMADD", "FNMSUB"};
  private static final String[] NEGATIVE_FIXTURES = {
      "VfmmRefuseArity.jstg.json", "VfmmRefuseSurplus.jstg.json", "VfmmRefuseRep.jstg.json",
      "VfmmRefuseElement.jstg.json", "VfmmRefuseWidth.jstg.json",
      "VfmmRefuseResult.jstg.json", "VfmmRefuseResultCount.jstg.json"};

  // Independent catalog input: pinned ALL_VECTOR_TYPES, not family emitter keys.
  private static final String[] CATALOG = {
      "Int8X16", "Int16X8", "Int32X4", "Int64X2",
      "Int8X32", "Int16X16", "Int32X8", "Int64X4",
      "Int8X64", "Int16X32", "Int32X16", "Int64X8",
      "Word8X16", "Word16X8", "Word32X4", "Word64X2",
      "Word8X32", "Word16X16", "Word32X8", "Word64X4",
      "Word8X64", "Word16X32", "Word32X16", "Word64X8",
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };
  private static final String[] FLOAT_CATALOG = {
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };

  private record Shape(String element, int lanes, VecCarrier.Kind kind) {
    Rep rep() { return Rep.vec(lanes, element.toLowerCase(Locale.ROOT)); }
    String vector() { return element + "X" + lanes; }
    boolean isFloat() { return kind.isFloat; }
  }

  /** One concrete name: fused op index 0-3, or min/max with maximum flag. */
  private record Entry(String name, Shape shape, boolean fused, int fusedOp, boolean maximum) {}

  private static Shape shapeOf(String vector) {
    int x = vector.lastIndexOf('X');
    String element = vector.substring(0, x);
    int lanes = Integer.parseInt(vector.substring(x + 1));
    String prefix = element.startsWith("Int") ? "I" + element.substring(3)
        : element.startsWith("Word") ? "W" + element.substring(4)
        : element.equals("Float") ? "F32" : "F64";
    return new Shape(element, lanes, VecCarrier.Kind.valueOf(prefix + "x" + lanes));
  }

  private static List<Shape> shapes() {
    List<Shape> out = new ArrayList<>();
    for (String vector : CATALOG) {
      out.add(shapeOf(vector));
    }
    return List.copyOf(out);
  }

  private static List<Shape> floatShapes() {
    List<Shape> out = new ArrayList<>();
    for (String vector : FLOAT_CATALOG) {
      out.add(shapeOf(vector));
    }
    return List.copyOf(out);
  }

  private static List<Entry> entries() {
    List<Entry> out = new ArrayList<>();
    for (Shape shape : floatShapes()) {
      for (int o = 0; o < FUSED_VERBS.length; o++) {
        out.add(new Entry(FUSED_VERBS[o] + shape.vector() + "#", shape, true, o, false));
      }
    }
    for (Shape shape : shapes()) {
      out.add(new Entry("min" + shape.vector() + "#", shape, false, -1, false));
      out.add(new Entry("max" + shape.vector() + "#", shape, false, -1, true));
    }
    return List.copyOf(out);
  }

  private static void check(String name, boolean ok) {
    if (!ok) { throw new AssertionError(name); }
    checks++;
  }

  @FunctionalInterface private interface Action { void run() throws Throwable; }
  private static void expect(String name, Class<? extends Throwable> type, Action action) {
    try { action.run(); }
    catch (Throwable ex) {
      if (!type.isInstance(ex)) { throw new AssertionError(name + ": " + ex, ex); }
      checks++;
      return;
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static Primops.Spec spec(Entry entry) {
    Primops.Emitter emitter = new VecFmaMinMaxFamily().emitters().get(entry.name());
    Rep vec = entry.shape().rep();
    if (entry.fused()) {
      return new Primops.Spec(3, 1, List.of(vec, vec, vec), List.of(vec), emitter);
    }
    return new Primops.Spec(2, 1, List.of(vec, vec), List.of(vec), emitter);
  }

  private static void inspect(byte[] bytes, Entry entry) {
    check("verified " + entry.name(), ClassFile.of().verify(bytes).isEmpty());
    var elements = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream()).toList();
    var calls = elements.stream().filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
    check("single helper " + entry.name(), calls.size() == 1);
    var call = calls.get(0);
    String fma = "(Lghcjvm/rts/VecCarrier$Kind;Lghcjvm/rts/VecFmaOps$FmaOp;"
        + "Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/rts/VecCarrier;";
    String minmax = "(Lghcjvm/rts/VecCarrier$Kind;ZLjava/lang/Object;"
        + "Ljava/lang/Object;)Lghcjvm/rts/VecCarrier;";
    check("exact helper descriptor " + entry.name(), call.opcode() == Opcode.INVOKESTATIC
        && call.method().owner().asInternalName().equals(entry.fused()
            ? "ghcjvm/rts/VecFmaOps" : "ghcjvm/rts/VecMinMaxOps")
        && call.method().name().stringValue().equals(entry.fused() ? "fma" : "minMax")
        && call.method().type().stringValue().equals(entry.fused() ? fma : minmax));
    var fields = elements.stream().filter(FieldInstruction.class::isInstance)
        .map(FieldInstruction.class::cast).toList();
    if (entry.fused()) {
      check("constant kind+op " + entry.name(), fields.size() == 2
          && fields.get(0).opcode() == Opcode.GETSTATIC
          && fields.get(0).field().owner().asInternalName()
              .equals("ghcjvm/rts/VecCarrier$Kind")
          && fields.get(0).field().name().stringValue().equals(entry.shape().kind().name())
          && fields.get(1).opcode() == Opcode.GETSTATIC
          && fields.get(1).field().owner().asInternalName()
              .equals("ghcjvm/rts/VecFmaOps$FmaOp")
          && fields.get(1).field().name().stringValue()
              .equals(FUSED_OPS[entry.fusedOp()]));
    } else {
      check("constant kind " + entry.name(), fields.size() == 1
          && fields.get(0).opcode() == Opcode.GETSTATIC
          && fields.get(0).field().owner().asInternalName()
              .equals("ghcjvm/rts/VecCarrier$Kind")
          && fields.get(0).field().name().stringValue().equals(entry.shape().kind().name())
          && fields.get(0).field().type().stringValue()
              .equals("Lghcjvm/rts/VecCarrier$Kind;"));
    }
    var casts = elements.stream().filter(TypeCheckInstruction.class::isInstance)
        .map(TypeCheckInstruction.class::cast).toList();
    check("exact carrier casts " + entry.name(),
        casts.size() == (entry.fused() ? 3 : 2)
            && casts.stream().allMatch(c -> c.opcode() == Opcode.CHECKCAST
                && c.type().asInternalName().equals("ghcjvm/rts/VecCarrier")));
  }

  /**
   * Emitter-only shape for the min/max boolean flag: the executed stub's
   * scaffolding owns other integer constants, so the flag is pinned on a
   * minimal method holding just the emitter (fused emitters hold none).
   */
  private static void inspectFlag(Entry entry) {
    boolean fused = entry.fused();
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VfmmFlag" + entry.shape().kind().name()
        + (fused ? FUSED_OPS[entry.fusedOp()] : entry.maximum() ? "Max" : "Min"));
    MethodTypeDesc type = fused
        ? MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object)
        : MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object);
    Primops.Spec spec = spec(entry);
    byte[] bytes = ClassFile.of().build(cls, clb -> clb.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          spec.emitter().emit(cb, fused ? new int[] {0, 1, 2} : new int[] {0, 1},
              new int[] {3});
          cb.aload(3);
          cb.areturn();
        }));
    var elements = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(c -> c.elementStream()).toList();
    var flags = elements.stream().filter(ConstantInstruction.class::isInstance)
        .map(ConstantInstruction.class::cast)
        .filter(c -> c.constantValue() instanceof Integer).toList();
    if (fused) {
      check("no int flag " + entry.name(), flags.isEmpty());
    } else {
      check("exact min/max flag " + entry.name(), flags.size() == 1
          && flags.get(0).constantValue().equals(entry.maximum() ? 1 : 0));
    }
  }

  /** Relocate inputs, erase old inputs, surround output with long decoys. */
  private static MethodHandle stub(Entry entry) throws Exception {
    boolean fused = entry.fused();
    String tag = entry.shape().kind().name() + (fused ? FUSED_OPS[entry.fusedOp()]
        : entry.maximum() ? "Max" : "Min");
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VfmmStub" + tag);
    MethodTypeDesc type = fused
        ? MethodTypeDesc.of(ConstantDescs.CD_Object.arrayType(), ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object)
        : MethodTypeDesc.of(ConstantDescs.CD_Object.arrayType(), ConstantDescs.CD_Object,
            ConstantDescs.CD_Object);
    Primops.Spec spec = spec(entry);
    check("pure vector slots " + entry.name(),
        spec.argSlots() == (fused ? 3 : 2) && spec.resultSlots() == 1);
    byte[] bytes = ClassFile.of().build(cls, clb -> clb.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0); cb.astore(7);
          cb.aload(1); cb.astore(8);
          if (fused) { cb.aload(2); cb.astore(9); cb.aconst_null(); cb.astore(2); }
          cb.aconst_null(); cb.astore(0);
          cb.aconst_null(); cb.astore(1);
          cb.ldc(DECOY_A); cb.lstore(14);
          cb.ldc(DECOY_B); cb.lstore(16);
          spec.emitter().emit(cb, fused ? new int[] {7, 8, 9} : new int[] {7, 8},
              new int[] {20});
          cb.iconst_3(); cb.anewarray(ConstantDescs.CD_Object);
          cb.dup(); cb.iconst_0(); cb.aload(20); cb.aastore();
          cb.dup(); cb.iconst_1(); cb.iconst_2();
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup(); cb.iconst_0(); cb.lload(14); cb.lastore();
          cb.dup(); cb.iconst_1(); cb.lload(16); cb.lastore(); cb.aastore();
          cb.dup(); cb.iconst_2(); cb.aload(7); cb.aastore();
          cb.areturn();
        }));
    inspect(bytes, entry);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "run", fused
        ? MethodType.methodType(Object[].class, Object.class, Object.class, Object.class)
        : MethodType.methodType(Object[].class, Object.class, Object.class));
  }

  private static VecCarrier call(MethodHandle stub, Object... inputs) throws Throwable {
    Object[] result = (Object[]) stub.invokeWithArguments(Arrays.asList(inputs));
    check("result decoys", Arrays.equals((long[]) result[1], new long[] {DECOY_A, DECOY_B})
        && result[2] == inputs[0]);
    return (VecCarrier) result[0];
  }

  // Frozen fused rows (FMA-EDGE-001): broadcast (2,3,4) per formula, the
  // single-rounding proof triple (BIG^2 +/- Z = +/-1), and signed-zero
  // triples. Literals frozen from VecFmaCheck; an unfused (x*y)+z would
  // return +0.0 on the proof lanes instead of +/-1.0.
  private static final long[] F32_WANT = {0x41200000L, 0x40000000L, 0xC0000000L, 0xC1200000L};
  private static final long[] F64_WANT = {
      0x4024000000000000L, 0x4000000000000000L, 0xC000000000000000L, 0xC024000000000000L};
  private static final int F_BIG = 0x4B7FFFFF;
  private static final int F_ZPOS = 0x577FFFFE;
  private static final int F_ZNEG = 0xD77FFFFE;
  private static final long D_BIG = 0x433FFFFFFFFFFFFFL;
  private static final long D_ZPOS = 0x468FFFFFFFFFFFFEL;
  private static final long D_ZNEG = 0xC68FFFFFFFFFFFFEL;
  private static final long[] F32_ZERO_X = {0x80000000L, 0x80000000L, 0x00000000L, 0x00000000L};
  private static final long[] F32_ZERO_Z = {0x80000000L, 0x00000000L, 0x80000000L, 0x00000000L};

  private static void expectBroadcast(String tag, VecCarrier got,
      VecCarrier.Kind kind, long wantRaw) {
    check(tag + " exact kind", got.kind() == kind);
    long want = VecCarrier.canonical(kind, wantRaw);
    for (int i = 0; i < kind.lanes; i++) {
      check(tag + " lane " + i, got.lane(i) == want);
    }
  }

  private static void fusedLegs(Entry entry, MethodHandle stub) throws Throwable {
    VecCarrier.Kind kind = entry.shape().kind();
    boolean f32 = kind.elemBits == 32;
    int op = entry.fusedOp();
    long b2 = f32 ? 0x40000000L : 0x4000000000000000L;
    long b3 = f32 ? 0x40400000L : 0x4008000000000000L;
    long b4 = f32 ? 0x40800000L : 0x4010000000000000L;
    long want = f32 ? F32_WANT[op] : F64_WANT[op];
    // Broadcast triple through the emitted stub: proves the embedded
    // Kind and FmaOp constants select this name's formula, not a sibling.
    expectBroadcast(entry.name() + " broadcast",
        call(stub, VecCarrier.broadcast(kind, b2), VecCarrier.broadcast(kind, b3),
            VecCarrier.broadcast(kind, b4)),
        kind, want);
    // Fused-proof triple: exact +/-1.0 only under single rounding.
    long big = f32 ? (F_BIG & 0xFFFF_FFFFL) : D_BIG;
    long zf = f32 ? ((op == 0 || op == 3) ? (F_ZNEG & 0xFFFF_FFFFL) : (F_ZPOS & 0xFFFF_FFFFL))
        : ((op == 0 || op == 3) ? D_ZNEG : D_ZPOS);
    long one = f32 ? (op < 2 ? 0x3F800000L : 0xBF800000L)
        : (op < 2 ? 0x3FF0000000000000L : 0xBFF0000000000000L);
    expectBroadcast(entry.name() + " fused-proof",
        call(stub, VecCarrier.broadcast(kind, big), VecCarrier.broadcast(kind, big),
            VecCarrier.broadcast(kind, zf)),
        kind, one);
    // Signed-zero triple: every formula yields -0.0 on its frozen inputs.
    long zx = f32 ? F32_ZERO_X[op] : (op < 2 ? 0x8000000000000000L : 0x0000000000000000L);
    long zy = f32 ? 0x40A00000L : 0x4014000000000000L;
    long zz = f32 ? F32_ZERO_Z[op] : (op % 2 == 0 ? 0x8000000000000000L : 0x0000000000000000L);
    long negZero = f32 ? 0x80000000L : 0x8000000000000000L;
    expectBroadcast(entry.name() + " signed-zero",
        call(stub, VecCarrier.broadcast(kind, zx), VecCarrier.broadcast(kind, zy),
            VecCarrier.broadcast(kind, zz)),
        kind, negZero);
    // NaN classification: inf*0 in lane 0 reads back NaN; other lanes exact.
    long inf = f32 ? 0x7F800000L : 0x7FF0000000000000L;
    long p0 = 0L;
    long oneBit = f32 ? 0x3F800000L : 0x3FF0000000000000L;
    long[] x = new long[kind.lanes];
    long[] y = new long[kind.lanes];
    long[] z = new long[kind.lanes];
    Arrays.fill(x, b2);
    Arrays.fill(y, b3);
    Arrays.fill(z, b4);
    x[0] = inf;
    y[0] = p0;
    z[0] = oneBit;
    VecCarrier nan = call(stub, VecCarrier.of(kind, x), VecCarrier.of(kind, y),
        VecCarrier.of(kind, z));
    check(entry.name() + " nan lane kind", nan.kind() == kind);
    if (f32) {
      check(entry.name() + " nan lane 0",
          Float.isNaN(Float.intBitsToFloat((int) nan.lane(0))));
    } else {
      check(entry.name() + " nan lane 0", Double.isNaN(Double.longBitsToDouble(nan.lane(0))));
    }
    for (int i = 1; i < kind.lanes; i++) {
      check(entry.name() + " nan-row lane " + i,
          nan.lane(i) == VecCarrier.canonical(kind, want));
    }
  }

  /** Frozen per-kind bounds: {lo, hi} selected by min/max over broadcasts. */
  private static long[] bounds(VecCarrier.Kind kind) {
    return switch (kind) {
      case I8x16, I8x32, I8x64 -> new long[] {-128L, 127L};
      case I16x8, I16x16, I16x32 -> new long[] {-32768L, 32767L};
      case I32x4, I32x8, I32x16 -> new long[] {-2147483648L, 2147483647L};
      case I64x2, I64x4, I64x8 -> new long[] {Long.MIN_VALUE, Long.MAX_VALUE};
      case W8x16, W8x32, W8x64 -> new long[] {0L, 0xFFL};
      case W16x8, W16x16, W16x32 -> new long[] {0L, 0xFFFFL};
      case W32x4, W32x8, W32x16 -> new long[] {0L, 0xFFFFFFFFL};
      case W64x2, W64x4, W64x8 -> new long[] {0L, 0xFFFFFFFFFFFFFFFFL};
      case F32x4, F32x8, F32x16 -> new long[] {0xBF800000L, 0x3F800000L};
      case F64x2, F64x4, F64x8 -> new long[] {0xBFF0000000000000L, 0x3FF0000000000000L};
    };
  }

  private static void minMaxLegs(Entry entry, MethodHandle stub) throws Throwable {
    VecCarrier.Kind kind = entry.shape().kind();
    boolean maximum = entry.maximum();
    long[] bound = bounds(kind);
    VecCarrier vlo = VecCarrier.broadcast(kind, bound[0]);
    VecCarrier vhi = VecCarrier.broadcast(kind, bound[1]);
    VecCarrier want = maximum ? vhi : vlo;
    // Bounds in both operand orders select the same lanes.
    check(entry.name() + " bounds kind",
        call(stub, vlo, vhi).kind() == kind);
    expectBroadcast(entry.name() + " bounds", call(stub, vlo, vhi), kind,
        maximum ? bound[1] : bound[0]);
    expectBroadcast(entry.name() + " bounds-swapped", call(stub, vhi, vlo), kind,
        maximum ? bound[1] : bound[0]);
    check(entry.name() + " bounds value",
        call(stub, vlo, vhi).equals(want) && call(stub, vhi, vlo).equals(want));
    // Ties select the shared value.
    long mid = kind.isFloat
        ? (kind.elemBits == 32 ? 0x40000000L : 0x4000000000000000L) : 1L;
    expectBroadcast(entry.name() + " tie",
        call(stub, VecCarrier.broadcast(kind, mid), VecCarrier.broadcast(kind, mid)),
        kind, mid);
    if (kind.isFloat) {
      fpMinMaxLegs(entry, stub, kind, maximum);
    } else if (kind.signed) {
      // Signed negatives stay below zero at every width.
      expectBroadcast(entry.name() + " signed",
          call(stub, VecCarrier.broadcast(kind, -1L), VecCarrier.broadcast(kind, 0L)),
          kind, maximum ? 0L : -1L);
    } else {
      // Unsigned high-bit lanes exceed every low-bit lane at every width.
      long[] pair = switch (kind.elemBits) {
        case 8 -> new long[] {0x80L, 0x7FL};
        case 16 -> new long[] {0x8000L, 0x7FFFL};
        case 32 -> new long[] {0x80000000L, 0x7FFFFFFFL};
        default -> new long[] {0xFFFFFFFFFFFFFFFEL, 3L};
      };
      expectBroadcast(entry.name() + " unsigned",
          call(stub, VecCarrier.broadcast(kind, pair[0]),
              VecCarrier.broadcast(kind, pair[1])),
          kind, maximum ? pair[0] : pair[1]);
    }
  }

  /** Frozen MINMAX-FP-001 rows: mixed zeros, NaN dominance, infinities. */
  private static void fpMinMaxLegs(Entry entry, MethodHandle stub,
      VecCarrier.Kind kind, boolean maximum) throws Throwable {
    long p0 = 0L;
    long n0 = kind.elemBits == 32 ? 0x80000000L : 0x8000000000000000L;
    long two = kind.elemBits == 32 ? 0x40000000L : 0x4000000000000000L;
    long three = kind.elemBits == 32 ? 0x40400000L : 0x4008000000000000L;
    // Mixed zeros: min selects -0, max selects +0, in both orders.
    expectBroadcast(entry.name() + " zeros",
        call(stub, VecCarrier.broadcast(kind, n0), VecCarrier.broadcast(kind, p0)),
        kind, maximum ? p0 : n0);
    expectBroadcast(entry.name() + " zeros-swapped",
        call(stub, VecCarrier.broadcast(kind, p0), VecCarrier.broadcast(kind, n0)),
        kind, maximum ? p0 : n0);
    // Ordinary order plus infinities.
    expectBroadcast(entry.name() + " order",
        call(stub, VecCarrier.broadcast(kind, two), VecCarrier.broadcast(kind, three)),
        kind, maximum ? three : two);
    long pinf = kind.elemBits == 32 ? 0x7F800000L : 0x7FF0000000000000L;
    long ninf = kind.elemBits == 32 ? 0xFF800000L : 0xFFF0000000000000L;
    expectBroadcast(entry.name() + " pinf",
        call(stub, VecCarrier.broadcast(kind, pinf), VecCarrier.broadcast(kind, three)),
        kind, maximum ? pinf : three);
    expectBroadcast(entry.name() + " ninf",
        call(stub, VecCarrier.broadcast(kind, ninf), VecCarrier.broadcast(kind, two)),
        kind, maximum ? two : ninf);
    // Either-operand NaN reads back NaN (payload classification-only).
    long nanA = kind.elemBits == 32 ? 0x7FC12345L : 0x7FF8123456789ABCL;
    long one = kind.elemBits == 32 ? 0x3F800000L : 0x3FF0000000000000L;
    VecCarrier r0 = call(stub, VecCarrier.broadcast(kind, nanA),
        VecCarrier.broadcast(kind, one));
    VecCarrier r1 = call(stub, VecCarrier.broadcast(kind, one),
        VecCarrier.broadcast(kind, nanA));
    for (int i = 0; i < kind.lanes; i++) {
      boolean ok0 = kind.elemBits == 32
          ? Float.isNaN(Float.intBitsToFloat((int) r0.lane(i)))
          : Double.isNaN(Double.longBitsToDouble(r0.lane(i)));
      boolean ok1 = kind.elemBits == 32
          ? Float.isNaN(Float.intBitsToFloat((int) r1.lane(i)))
          : Double.isNaN(Double.longBitsToDouble(r1.lane(i)));
      check(entry.name() + " nan lane " + i, ok0 && ok1);
    }
  }

  private static void malformed(Entry entry, MethodHandle stub) throws Throwable {
    VecCarrier.Kind kind = entry.shape().kind();
    VecCarrier good = VecCarrier.broadcast(kind, 1L);
    VecCarrier.Kind other = kind == VecCarrier.Kind.I8x16
        ? VecCarrier.Kind.W8x16 : VecCarrier.Kind.I8x16;
    VecCarrier bad = VecCarrier.broadcast(other, 9L);
    Object[] base = entry.fused()
        ? new Object[] {good, good, good} : new Object[] {good, good};
    Object[] nonCarrier = base.clone();
    nonCarrier[0] = "not vector";
    expect(entry.name() + " wrong Java carrier", ClassCastException.class,
        () -> call(stub, nonCarrier));
    Object[] wrongKind = base.clone();
    wrongKind[0] = bad;
    expect(entry.name() + " wrong kind", IllegalArgumentException.class,
        () -> call(stub, wrongKind));
    Object[] nullOperand = base.clone();
    nullOperand[0] = null;
    expect(entry.name() + " null operand", IllegalArgumentException.class,
        () -> call(stub, nullOperand));
  }

  private static void slotArity(Entry entry) {
    boolean fused = entry.fused();
    Primops.Spec local = spec(entry);
    expect(entry.name() + " surplus args", IllegalArgumentException.class,
        () -> ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.BadVfmmStub"),
            clb -> clb.withMethodBody("bad", MethodTypeDesc.of(ConstantDescs.CD_void),
                ClassFile.ACC_STATIC, cb -> {
                  local.emitter().emit(cb, new int[fused ? 4 : 3], new int[] {0});
                  cb.return_();
                })));
    expect(entry.name() + " missing results", IllegalArgumentException.class,
        () -> ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.BadVfmmStub"),
            clb -> clb.withMethodBody("bad", MethodTypeDesc.of(ConstantDescs.CD_void),
                ClassFile.ACC_STATIC, cb -> {
                  local.emitter().emit(cb, new int[fused ? 3 : 2], new int[0]);
                  cb.return_();
                })));
  }

  private static void family() throws Throwable {
    VecFmaMinMaxFamily family = new VecFmaMinMaxFamily();
    List<Entry> all = entries();
    Set<String> expected = new HashSet<>();
    for (Entry entry : all) {
      expected.add(entry.name());
    }
    check("identity", family.id().equals("vecfmaminmax"));
    check("84 exact names",
        expected.size() == 84 && family.emitters().keySet().equals(expected));
    check("no handlers/control/parks", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    check("no fused-over-int names", !expected.contains("fmaddInt8X16#")
        && !expected.contains("fnmsubWord64X2#"));
    check("no scalar confusion", !expected.contains("minFloat#")
        && !expected.contains("fmaddFloat#") && !expected.contains("maxDouble#"));
    check("fused/minmax attribution distinct", expected.contains("fmaddFloatX4#")
        && expected.contains("minFloatX4#") && expected.contains("maxInt8X16#"));
    for (Entry entry : all) {
      inspectFlag(entry);
      MethodHandle stub = stub(entry);
      if (entry.fused()) {
        fusedLegs(entry, stub);
      } else {
        minMaxLegs(entry, stub);
      }
      malformed(entry, stub);
      slotArity(entry);
    }
    System.out.println("vec-fmaminmax-emit-checks " + checks);
  }

  /**
   * Synthetic admission probe. The top function binder is ALWAYS LIFTED;
   * docResults feed only the closure type_reps (never the binder).
   */
  private static String admit(String name, List<Rep> reps, List<Rep> results) {
    Ident top = new Ident("top", "binding", "u", "MVfmm", "v", "f", null, -1);
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < reps.size(); i++) {
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, i);
      params.add(new Binder(id, reps.get(i).isVoid() ? List.of() : List.of(reps.get(i)), false));
      args.add(new VarArg(id));
    }
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, results, null);
    Bind bind = new Bind(new Binder(top, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "MVfmm", List.of("vec"), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("MVfmm", doc)).admitBind(doc, bind).refusal();
  }

  private static final Map<String, Entry> BY_NAME = buildByName();

  private static Map<String, Entry> buildByName() {
    Map<String, Entry> out = new java.util.LinkedHashMap<>();
    for (Entry entry : entries()) {
      out.put(entry.name(), entry);
    }
    return Map.copyOf(out);
  }

  /**
   * Exact local-Spec diagnostic mirror of Admission's primop checks
   * (arity, non-void result count, per-result and per-argument reps).
   * Returns null when the probe matches the intended Spec.
   */
  private static String predict(String name, List<Rep> args, List<Rep> results) {
    Entry entry = BY_NAME.get(name);
    Rep vec = entry.shape().rep();
    int arity = entry.fused() ? 3 : 2;
    if (args.size() != arity) {
      return "primop " + name + " with " + args.size() + " arguments, arity " + arity;
    }
    if (results.size() != 1) {
      return "primop " + name + " with " + results.size() + " results, expected 1 non-void";
    }
    if (!results.get(0).equals(vec)) {
      return "primop " + name + " result 0 expects " + vec.name()
          + ", got " + results.get(0).name();
    }
    for (int i = 0; i < args.size(); i++) {
      if (!args.get(i).equals(vec)) {
        return "primop " + name + " argument " + i + " expects " + vec.name()
            + ", got " + List.of(args.get(i).name());
      }
    }
    return null;
  }

  /**
   * The exact real-Admission verdict required on this base: the VEC
   * feature gate while {@code vec} is unsupported (every probe below
   * carries at least one vector parameter, checked before the primop),
   * the primop gate once vectors are wired but Specs are pending, and
   * the shape diagnostic itself after shared Spec/registration lands
   * (null for well-formed probes). Each stage asserts exact equality.
   */
  private static String currentGate(String name, String shapeDiagnostic) {
    if (!Features.isSupported("vec")) {
      return "argument representation vec is not supported";
    }
    if (!Primops.supported(name)) {
      return "primop " + name + " is not supported";
    }
    return shapeDiagnostic;
  }

  /**
   * Hardened malformed probe: the shape proof is the EXACT intended
   * diagnostic (never broad acceptance), and real Admission must refuse
   * at exactly the current wiring gate (never admitted, never some
   * other gate, never a contains-match).
   */
  private static void strictProbe(String tag, String name,
      List<Rep> args, List<Rep> results, String expected) {
    check("exact diagnostic " + tag + " " + name, expected.equals(predict(name, args, results)));
    check("exact wiring gate " + tag + " " + name,
        currentGate(name, expected).equals(admit(name, args, results)));
  }

  /** Legal pinned shape, same lanes, different element (never vec:3:*). */
  private static Rep partnerElement(Shape shape) {
    String element = switch (shape.element()) {
      case "Int8" -> "Word8";
      case "Int16" -> "Word16";
      case "Int32" -> "Word32";
      case "Int64" -> "Word64";
      case "Word8" -> "Int8";
      case "Word16" -> "Int16";
      case "Word32" -> "Int32";
      case "Word64" -> "Int64";
      case "Float" -> "Int32";
      case "Double" -> "Int64";
      default -> throw new AssertionError(shape.element());
    };
    return Rep.vec(shape.lanes(), element.toLowerCase(Locale.ROOT));
  }

  /** Legal pinned shape, same element, different lane count. */
  private static Rep partnerCount(Shape shape) {
    int lanes = switch (shape.lanes()) {
      case 2 -> 4;
      case 4 -> shape.element().equals("Double") || shape.element().equals("Int64")
          || shape.element().equals("Word64") ? 2 : 8;
      case 8 -> shape.element().equals("Float") || shape.element().equals("Int32")
          || shape.element().equals("Word32") || shape.element().equals("Double")
          || shape.element().equals("Int64") || shape.element().equals("Word64") ? 4 : 16;
      case 16 -> shape.element().equals("Int8") || shape.element().equals("Word8") ? 32 : 8;
      case 32 -> 16;
      case 64 -> 32;
      default -> throw new AssertionError(shape.lanes());
    };
    return Rep.vec(lanes, shape.element().toLowerCase(Locale.ROOT));
  }

  private static void refusals(Path root) throws Exception {
    for (Entry entry : entries()) {
      String name = entry.name();
      Rep vec = entry.shape().rep();
      int arity = entry.fused() ? 3 : 2;
      List<Rep> full = new ArrayList<>();
      for (int i = 0; i < arity; i++) {
        full.add(vec);
      }
      // Valid inline sibling: a well-formed document reaches exactly the
      // deepest currently available gate (proves binder/closure gates pass).
      check("valid sibling reaches gate " + name, java.util.Objects.equals(
          currentGate(name, null), admit(name, full, List.of(vec))));
      strictProbe("missing-arg", name, full.subList(0, arity - 1), List.of(vec),
          "primop " + name + " with " + (arity - 1) + " arguments, arity " + arity);
      List<Rep> surplus = new ArrayList<>(full);
      surplus.add(Rep.INT);
      strictProbe("surplus-arg", name, surplus, List.of(vec),
          "primop " + name + " with " + (arity + 1) + " arguments, arity " + arity);
      strictProbe("empty-results", name, full, List.of(),
          "primop " + name + " with 0 results, expected 1 non-void");
      strictProbe("double-results", name, full, List.of(vec, vec),
          "primop " + name + " with 2 results, expected 1 non-void");
      Rep wrongResult = partnerElement(entry.shape());
      strictProbe("wrong-result", name, full, List.of(wrongResult),
          "primop " + name + " result 0 expects " + vec.name() + ", got " + wrongResult.name());
      for (int i = 0; i < arity; i++) {
        List<Rep> scalar = new ArrayList<>(full);
        scalar.set(i, Rep.INT);
        strictProbe("scalar-arg" + i, name, scalar, List.of(vec),
            "primop " + name + " argument " + i + " expects " + vec.name()
                + ", got [" + Rep.INT.name() + "]");
        Rep wrongElement = partnerElement(entry.shape());
        List<Rep> element = new ArrayList<>(full);
        element.set(i, wrongElement);
        strictProbe("element-arg" + i, name, element, List.of(vec),
            "primop " + name + " argument " + i + " expects " + vec.name()
                + ", got [" + wrongElement.name() + "]");
        Rep wrongCount = partnerCount(entry.shape());
        List<Rep> count = new ArrayList<>(full);
        count.set(i, wrongCount);
        strictProbe("count-arg" + i, name, count, List.of(vec),
            "primop " + name + " argument " + i + " expects " + vec.name()
                + ", got [" + wrongCount.name() + "]");
      }
    }
    fixtureChecks(root, false);
    System.out.println("vec-fmaminmax-refusals " + checks);
  }

  private static Path fixture(Path root, String name) {
    Path relative = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/vecfmaminmax", name);
    return root.resolve(relative);
  }

  private static String negativeDiagnostic(String file) {
    return switch (file) {
      case "VfmmRefuseArity.jstg.json" ->
          "primop fmaddFloatX4# with 2 arguments, arity 3";
      case "VfmmRefuseSurplus.jstg.json" ->
          "primop minInt32X4# with 3 arguments, arity 2";
      case "VfmmRefuseRep.jstg.json" ->
          "primop maxWord8X16# argument 1 expects vec:16:word8, got [" + Rep.INT.name() + "]";
      case "VfmmRefuseElement.jstg.json" ->
          "primop fmsubDoubleX2# argument 2 expects vec:2:double, got [vec:2:int64]";
      case "VfmmRefuseWidth.jstg.json" ->
          "primop minFloatX8# argument 0 expects vec:8:float, got [vec:4:float]";
      case "VfmmRefuseResult.jstg.json" ->
          "primop fnmaddFloatX4# result 0 expects vec:4:float, got vec:4:int32";
      case "VfmmRefuseResultCount.jstg.json" ->
          "primop maxInt8X16# with 2 results, expected 1 non-void";
      default -> throw new AssertionError(file);
    };
  }

  private static void fixtureChecks(Path root, boolean registered) throws Exception {
    Doc positive = Reader.read(Files.readAllBytes(fixture(root, "VfmmPositive.jstg.json")));
    Set<String> seen = new HashSet<>();
    for (Item item : positive.bindings()) {
      for (Bind bind : ((BindGroup) item).binds()) {
        Closure closure = (Closure) bind.rhs();
        OpE operation = (OpE) closure.body();
        Entry entry = BY_NAME.get(operation.op().name());
        check("fixture known name " + operation.op().name(), entry != null);
        Primops.Spec local = spec(entry);
        check("fixture arity " + entry.name(), operation.args().size() == local.arity());
        check("fixture exact reps " + entry.name(),
            closure.args().stream().flatMap(a -> a.reps().stream()).toList()
                .equals(local.argReps())
                && operation.resultReps().equals(local.resultReps())
                && closure.typeReps().equals(local.resultReps()));
        check("fixture lifted binder " + entry.name(),
            bind.binder().reps().equals(List.of(Rep.LIFTED)));
        if (registered) {
          check("fixture admitted " + entry.name(),
              new Admission(Map.of("MVfmm", positive)).admitBind(positive, bind).refusal() == null);
        }
        seen.add(entry.name());
      }
    }
    check("fixture covers all 84", seen.equals(new VecFmaMinMaxFamily().emitters().keySet()));
    for (String file : NEGATIVE_FIXTURES) {
      Doc doc = Reader.read(Files.readAllBytes(fixture(root, file)));
      for (Item item : doc.bindings()) {
        for (Bind bind : ((BindGroup) item).binds()) {
          Closure closure = (Closure) bind.rhs();
          OpE operation = (OpE) closure.body();
          List<Rep> args = closure.args().stream().flatMap(a -> a.reps().stream()).toList();
          check("fixture exact diagnostic " + file, negativeDiagnostic(file)
              .equals(predict(operation.op().name(), args, operation.resultReps())));
          String refusal =
              new Admission(Map.of("MVfmm", doc)).admitBind(doc, bind).refusal();
          check("fixture exact gate " + file, currentGate(
              operation.op().name(), negativeDiagnostic(file)).equals(refusal));
        }
      }
    }
  }

  private static void registered(Path root) throws Exception {
    for (Entry entry : entries()) {
      Primops.Spec actual = Primops.spec(entry.name());
      Primops.Spec local = spec(entry);
      check("registered exact Spec " + entry.name(), actual.arity() == local.arity()
          && actual.results() == local.results() && actual.argReps().equals(local.argReps())
          && actual.resultReps().equals(local.resultReps()));
      boolean refs = actual.resultIsRef(0);
      for (int i = 0; i < actual.arity(); i++) {
        refs &= actual.argIsRef(i);
      }
      check("VEC physical references " + entry.name(), refs);
      List<Rep> docResults =
          actual.resultReps().stream().filter(r -> !r.isVoid()).toList();
      check("registered admission " + entry.name(),
          admit(entry.name(), actual.argReps(), docResults) == null);
    }
    fixtureChecks(root, true);
    System.out.println("vec-fmaminmax-registered 84");
  }

  public static void main(String[] args) throws Throwable {
    String mode = args.length == 0 ? "all" : args[0];
    Path fixtureRoot = Path.of(args.length > 1 ? args[1]
        : System.getProperty("ghcjvm.fixture.root", "."));
    switch (mode) {
      case "family" -> family();
      case "refusals" -> refusals(fixtureRoot);
      case "registered" -> registered(fixtureRoot);
      case "all" -> { family(); refusals(fixtureRoot); }
      default -> throw new IllegalArgumentException(
          "family|refusals|registered [repository-root]");
    }
  }
}
