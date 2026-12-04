// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.VecCarrier;
import ghcjvm.rts.VecIntegralOps;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.TypeKind;
import java.lang.classfile.instruction.BranchInstruction;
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
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * B3 SIMD-vector lowering &amp; compactness check for the six owned
 * {@code Vec*Family} emitters ({@code vecarith}, {@code vecintegral},
 * {@code vecbytearray}, {@code vecoffaddr}, {@code vecfmaminmax},
 * {@code vecstruct}; 756 concrete names).
 *
 * <p>What is proven here, and how:
 *
 * <ul>
 *   <li>Regression: every emitted probe is verified ({@link ClassFile#verify}),
 *   holds exactly one RTS helper call (struct {@code unpack} holds exactly
 *   {@code lanes} pure lane reads), loads its fixed {@code VecCarrier.Kind}
 *   constant inline (no {@code VectorSpecies} lookup, no array spill of the
 *   kind), performs zero redundant narrowing (the B3-SIMD repair: {@code
 *   vecintegral} emitters carry zero {@code checkcast} where the pre-slice
 *   shape carried two into {@code Object}-typed helper params), stays
 *   branch-free, and every single-call probe stays under C2 {@code
 *   FreqInlineSize} (325 B). The wide struct pack/shuffle/unpack probes are
 *   inherently N-scaled straight-line builders; they are pinned branch-free
 *   with exact call counts instead of a byte ceiling (the C2-hot callee is
 *   the RTS helper, which this slice does not touch).</li>
 *   <li>Positive (+): every template executes through an emitted stub with
 *   relocated slots and long decoys and agrees with an independent oracle:
 *   Java long arithmetic for integral lanes, {@link Math#fma} for fused
 *   lanes, mixed-zero/NaN/infinity rows for min/max, bit-exact memory
 *   round-trips for ByteArray/OffAddr (NaN payloads and -0.0 preserved),
 *   and pack/unpack/insert/shuffle round-trips including cross-vector
 *   shuffle selects. IEEE-754 NaN lanes compare via {@code isNaN} only.</li>
 *   <li>Negative (-): zero divisors raise {@link ArithmeticException};
 *   wrong-kind, non-carrier, and null operands refuse deterministically;
 *   out-of-range memory spans, insert/shuffle indices, and narrowing
 *   overflows fail closed; emitter arity mistakes raise at build time; CLI
 *   misuse exits {@code 2} (asserted by the bench triad).</li>
 * </ul>
 *
 * <p>No timing assertions: this check pins the emitted mechanism (bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or suite-name recognition participates: every oracle is a pure
 * function of the lanes and their inputs. Run: {@code timeout 300 java
 * -Xmx1g -Xverify:all -cp <classes> ghcjvm.compiler.PerfVecSimdB3Check}
 * from the repository root, default and {@code -Xint}.
 */
public final class PerfVecSimdB3Check {
  private PerfVecSimdB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  // ---------------------------------------------------------- shared catalog

  /** Independent catalog input: pinned ALL_VECTOR_TYPES, not family keys. */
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

  private static final String[] SIGNED_CATALOG = {
      "Int8X16", "Int16X8", "Int32X4", "Int64X2",
      "Int8X32", "Int16X16", "Int32X8", "Int64X4",
      "Int8X64", "Int16X32", "Int32X16", "Int64X8",
      "FloatX4", "DoubleX2", "FloatX8", "DoubleX4", "FloatX16", "DoubleX8"
  };

  private record Shape(String element, int lanes, VecCarrier.Kind kind) {
    Rep rep() {
      return Rep.vec(lanes, element.toLowerCase(Locale.ROOT));
    }

    String vector() {
      return element + "X" + lanes;
    }

    boolean isFloat() {
      return kind.isFloat;
    }

    int laneBytes() {
      return kind.elemBits / 8;
    }

    int bytes() {
      return lanes * laneBytes();
    }
  }

  private static Shape shapeOf(String vector) {
    int x = vector.lastIndexOf('X');
    String element = vector.substring(0, x);
    int lanes = Integer.parseInt(vector.substring(x + 1));
    String prefix = element.startsWith("Int") ? "I" + element.substring(3)
        : element.startsWith("Word") ? "W" + element.substring(4)
        : element.equals("Float") ? "F32" : "F64";
    return new Shape(element, lanes, VecCarrier.Kind.valueOf(prefix + "x" + lanes));
  }

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_OBJ = ConstantDescs.CD_Object;

  private static final long DECOY_A = 0x123456789abcdef0L;
  private static final long DECOY_B = 0x0fedcba987654321L;

  // ---------------------------------------------------------- family identity

  private static void familyIdentity() {
    Map<String, Primops.Emitter> arith = new VecArithFamily().emitters();
    Map<String, Primops.Emitter> integral = new VecIntegralFamily().emitters();
    Map<String, Primops.Emitter> byteArray = new VecByteArrayFamily().emitters();
    Map<String, Primops.Emitter> offAddr = new VecOffAddrFamily().emitters();
    Map<String, Primops.Emitter> fmaMinMax = new VecFmaMinMaxFamily().emitters();
    Map<String, Primops.Emitter> struct = new VecStructFamily().emitters();
    check("identity-vecarith-id", new VecArithFamily().id().equals("vecarith"), "id");
    check("identity-vecintegral-id", new VecIntegralFamily().id().equals("vecintegral"), "id");
    check("identity-vecbytearray-id", new VecByteArrayFamily().id().equals("vecbytearray"), "id");
    check("identity-vecoffaddr-id", new VecOffAddrFamily().id().equals("vecoffaddr"), "id");
    check("identity-vecfmaminmax-id",
        new VecFmaMinMaxFamily().id().equals("vecfmaminmax"), "id");
    check("identity-vecstruct-id", new VecStructFamily().id().equals("vecstruct"), "id");
    check("identity-114-arith", arith.size() == 114, "saw " + arith.size());
    check("identity-48-integral", integral.size() == 48, "saw " + integral.size());
    check("identity-180-bytearray", byteArray.size() == 180, "saw " + byteArray.size());
    check("identity-180-offaddr", offAddr.size() == 180, "saw " + offAddr.size());
    check("identity-84-fmaminmax", fmaMinMax.size() == 84, "saw " + fmaMinMax.size());
    check("identity-150-struct", struct.size() == 150, "saw " + struct.size());
    int total = arith.size() + integral.size() + byteArray.size()
        + offAddr.size() + fmaMinMax.size() + struct.size();
    check("identity-756-total", total == 756, "saw " + total);
    for (PrimopFamilySpi family : List.of(new VecArithFamily(), new VecIntegralFamily(),
        new VecByteArrayFamily(), new VecOffAddrFamily(), new VecFmaMinMaxFamily(),
        new VecStructFamily())) {
      check("identity-no-dispatch-" + family.id(),
          family.handlers().isEmpty() && family.codegenOwned().isEmpty()
              && family.controlEffects().isEmpty(),
          "family must stay side-effect free");
    }
    for (String vector : CATALOG) {
      Shape shape = shapeOf(vector);
      check("identity-kind-" + vector, shape.kind().lanes == shape.lanes(), "lane count");
    }
  }

  // ---------------------------------------------------------- probe inspection

  private static byte[] buildProbe(String tag, MethodTypeDesc type, EmitterBody body) {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VecSimdB3" + tag);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("run", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, body::emit));
    List<String> errors = ClassFile.of().verify(bytes).stream().map(Object::toString).toList();
    require(errors.isEmpty(), "verify failed " + tag + ": " + errors);
    return bytes;
  }

  @FunctionalInterface
  private interface EmitterBody {
    void emit(java.lang.classfile.CodeBuilder cb);
  }

  private static List<CodeElement> elements(byte[] bytes) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString("run") && m.code().isPresent()) {
        CodeModel code = m.code().get();
        return code.elementList();
      }
    }
    throw new AssertionError("no run method");
  }

  private static long countInvokes(byte[] bytes, String owner, String method) {
    return elements(bytes).stream()
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  private static long countAllInvokes(byte[] bytes) {
    return elements(bytes).stream().filter(e -> e instanceof InvokeInstruction).count();
  }

  private static long countKindGetstatics(byte[] bytes) {
    return elements(bytes).stream()
        .filter(e -> e instanceof FieldInstruction field
            && field.opcode() == Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind"))
        .count();
  }

  private static long countCheckcasts(byte[] bytes) {
    return elements(bytes).stream()
        .filter(e -> e instanceof TypeCheckInstruction cast
            && cast.opcode() == Opcode.CHECKCAST)
        .count();
  }

  private static long countBranches(byte[] bytes) {
    return elements(bytes).stream().filter(e -> e instanceof BranchInstruction).count();
  }

  /** Any Vector-API species/shape reference smuggled into emitted code. */
  private static long countSpeciesRefs(byte[] bytes) {
    return elements(bytes).stream().filter(e -> {
      String s;
      if (e instanceof InvokeInstruction invoke) {
        s = invoke.method().owner().asInternalName() + invoke.method().type().stringValue();
      } else if (e instanceof FieldInstruction field) {
        s = field.field().owner().asInternalName() + field.field().type().stringValue();
      } else if (e instanceof TypeCheckInstruction cast) {
        s = cast.type().asInternalName();
      } else if (e instanceof ConstantInstruction c && c.constantValue() instanceof ClassDesc cd) {
        s = cd.descriptorString();
      } else {
        return false;
      }
      return s.contains("jdk/incubator/vector") || s.contains("VectorSpecies")
          || s.contains("VectorShape") || s.contains("VectorMask");
    }).count();
  }

  private static int probeCodeBytes(byte[] bytes) {
    return HotMethodOutliner.codeBytes(bytes, "run");
  }

  // ---------------------------------------------------------- shape scan: all 756

  private static MethodTypeDesc longs(int n) {
    ClassDesc[] params = new ClassDesc[n];
    Arrays.fill(params, ConstantDescs.CD_long);
    return MethodTypeDesc.of(CD_OBJ, params);
  }

  private static int[] evenSlots(int base, int n) {
    int[] out = new int[n];
    for (int i = 0; i < n; i++) {
      out[i] = base + 2 * i;
    }
    return out;
  }

  /** Minimal probe holding just the emitter, then the natural return. */
  private static byte[] vecBinaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0, 1}, new int[] {2});
      cb.aload(2);
      cb.areturn();
    });
  }

  private static byte[] vecUnaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0}, new int[] {1});
      cb.aload(1);
      cb.areturn();
    });
  }

  private static byte[] vecTernaryProbe(String tag, Primops.Emitter emitter) {
    return buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
      emitter.emit(cb, new int[] {0, 1, 2}, new int[] {3});
      cb.aload(3);
      cb.areturn();
    });
  }

  private static void arithShapes() {
    Map<String, Primops.Emitter> emitters = new VecArithFamily().emitters();
    Map<String, String> helper = new LinkedHashMap<>();
    for (String vector : CATALOG) {
      helper.put("plus" + vector + "#", "add");
      helper.put("minus" + vector + "#", "sub");
      helper.put("times" + vector + "#", "mul");
    }
    for (String vector : FLOAT_CATALOG) {
      helper.put("divide" + vector + "#", "div");
    }
    for (String vector : SIGNED_CATALOG) {
      helper.put("negate" + vector + "#", "neg");
    }
    check("arith-names-114", emitters.keySet().equals(helper.keySet()),
        "key set drift: " + emitters.keySet().size());
    for (Map.Entry<String, Primops.Emitter> entry : emitters.entrySet()) {
      String name = entry.getKey();
      String method = helper.get(name);
      require(method != null, "unknown arith name " + name);
      byte[] bytes = name.startsWith("negate")
          ? vecUnaryProbe("Arith" + name.replace("#", "").replace("X", "x"),
              entry.getValue())
          : vecBinaryProbe("Arith" + name.replace("#", "").replace("X", "x"),
              entry.getValue());
      // B3-SIMD: one fixed Kind load, one helper call, zero narrowing: the
      // helper takes (Kind, Object, Object) so no checkcast is needed here.
      pinProbe("arith-" + name, bytes, "ghcjvm/rts/VecArithOps", method, 1, 1, 0, true);
    }
  }

  private static void integralShapes() {
    Map<String, Primops.Emitter> emitters = new VecIntegralFamily().emitters();
    Map<String, String> helper = new LinkedHashMap<>();
    for (String vector : CATALOG) {
      if (vector.startsWith("Float") || vector.startsWith("Double")) {
        continue;
      }
      helper.put("quot" + vector + "#", "quot");
      helper.put("rem" + vector + "#", "rem");
    }
    check("integral-names-48", emitters.keySet().equals(helper.keySet()),
        "key set drift: " + emitters.keySet().size());
    for (Map.Entry<String, Primops.Emitter> entry : emitters.entrySet()) {
      String name = entry.getKey();
      String method = helper.get(name);
      require(method != null, "unknown integral name " + name);
      byte[] bytes = vecBinaryProbe(
          "Integral" + name.replace("#", "").replace("X", "x"), entry.getValue());
      // REGRESSION (B3-SIMD repair): the pre-slice shape carried two
      // CHECKCASTs into Object-typed params; post-slice carries zero. The
      // helper's instanceof validation is the single check (left, then
      // right, then the zero-divisor scan).
      pinProbe("integral-" + name, bytes, "ghcjvm/rts/VecIntegralOps", method, 1, 1, 0, true);
    }
  }

  private static void byteArrayShapes() {
    Map<String, Primops.Emitter> emitters = new VecByteArrayFamily().emitters();
    record Row(String name, String helper, boolean write) {}
    List<Row> rows = new ArrayList<>();
    for (String vector : CATALOG) {
      Shape shape = shapeOf(vector);
      for (String verb : new String[] {"index", "read", "write"}) {
        boolean write = verb.equals("write");
        rows.add(new Row(verb + vector + "Array#", verb + "Array", write));
        rows.add(new Row(verb + shape.element() + "ArrayAs" + vector + "#",
            verb + "ArrayAs", write));
      }
    }
    check("bytearray-names-180", emitters.size() == 180
        && emitters.keySet().containsAll(rows.stream().map(Row::name).toList()),
        "saw " + emitters.size());
    for (Row row : rows) {
      Primops.Emitter emitter = emitters.get(row.name());
      require(emitter != null, "missing bytearray emitter " + row.name());
      String tag = "ByteArray" + row.name().replace("#", "").replace("X", "x");
      byte[] bytes;
      if (!row.write()) {
        bytes = buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long),
            cb -> {
              emitter.emit(cb, new int[] {0, 1}, new int[] {3});
              cb.aload(3);
              cb.areturn();
            });
        // Reads take (Object, long, Kind): no narrowing possible or needed.
        pinProbe("bytearray-" + row.name(), bytes,
            "ghcjvm/rts/VecByteArrayOps", row.helper(), 1, 1, 0, true);
      } else {
        bytes = buildProbe(tag,
            MethodTypeDesc.of(ConstantDescs.CD_void, CD_OBJ, ConstantDescs.CD_long, CD_OBJ),
            cb -> {
              emitter.emit(cb, new int[] {0, 1, 3}, new int[] {});
              cb.return_();
            });
        // Writes take (Object, long, VecCarrier, Kind): exactly the one
        // required VecCarrier narrowing, pinned (see VecByteArrayEmitCheck).
        pinProbe("bytearray-" + row.name(), bytes,
            "ghcjvm/rts/VecByteArrayOps", row.helper(), 1, 1, 1, true);
      }
    }
  }

  private static void offAddrShapes() {
    Map<String, Primops.Emitter> emitters = new VecOffAddrFamily().emitters();
    record Row(String name, String helper, boolean write) {}
    List<Row> rows = new ArrayList<>();
    for (String vector : CATALOG) {
      Shape shape = shapeOf(vector);
      for (String verb : new String[] {"index", "read", "write"}) {
        boolean write = verb.equals("write");
        rows.add(new Row(verb + vector + "OffAddr#", verb + "OffAddr", write));
        rows.add(new Row(verb + shape.element() + "OffAddrAs" + vector + "#",
            verb + "OffAddrAs", write));
      }
    }
    check("offaddr-names-180", emitters.size() == 180
        && emitters.keySet().containsAll(rows.stream().map(Row::name).toList()),
        "saw " + emitters.size());
    for (Row row : rows) {
      Primops.Emitter emitter = emitters.get(row.name());
      require(emitter != null, "missing offaddr emitter " + row.name());
      String tag = "OffAddr" + row.name().replace("#", "").replace("X", "x");
      byte[] bytes;
      if (!row.write()) {
        bytes = buildProbe(tag, MethodTypeDesc.of(CD_OBJ, CD_ADDR, ConstantDescs.CD_long),
            cb -> {
              emitter.emit(cb, new int[] {0, 1}, new int[] {3});
              cb.aload(3);
              cb.areturn();
            });
        // Reads take (Addr, long, Kind): exactly the one required Addr check.
        pinProbe("offaddr-" + row.name(), bytes,
            "ghcjvm/rts/VecOffAddrOps", row.helper(), 1, 1, 1, true);
      } else {
        bytes = buildProbe(tag, MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR,
            ConstantDescs.CD_long, CD_OBJ), cb -> {
              emitter.emit(cb, new int[] {0, 1, 3}, new int[] {});
              cb.return_();
            });
        // Writes take (Addr, long, VecCarrier, Kind): both narrowings.
        pinProbe("offaddr-" + row.name(), bytes,
            "ghcjvm/rts/VecOffAddrOps", row.helper(), 1, 1, 2, true);
      }
    }
  }

  private static final String[] FUSED_VERBS = {"fmadd", "fmsub", "fnmadd", "fnmsub"};

  private static void fmaMinMaxShapes() {
    Map<String, Primops.Emitter> emitters = new VecFmaMinMaxFamily().emitters();
    record Row(String name, String helper, boolean fused) {}
    List<Row> rows = new ArrayList<>();
    for (String vector : FLOAT_CATALOG) {
      for (String verb : FUSED_VERBS) {
        rows.add(new Row(verb + vector + "#", "fma", true));
      }
    }
    for (String vector : CATALOG) {
      rows.add(new Row("min" + vector + "#", "minMax", false));
      rows.add(new Row("max" + vector + "#", "minMax", false));
    }
    check("fmaminmax-names-84", emitters.size() == 84
        && emitters.keySet().containsAll(rows.stream().map(Row::name).toList()),
        "saw " + emitters.size());
    for (Row row : rows) {
      Primops.Emitter emitter = emitters.get(row.name());
      require(emitter != null, "missing fmaminmax emitter " + row.name());
      String tag = "FmaMinMax" + row.name().replace("#", "").replace("X", "x");
      byte[] bytes = row.fused()
          ? vecTernaryProbe(tag, emitter)
          : vecBinaryProbe(tag, emitter);
      // Fused: (Kind, FmaOp, Object, Object, Object) with three operand
      // narrowings; min/max: (Kind, boolean, Object, Object) with two. Both
      // shapes are pinned by VecFmaMinMaxEmitCheck and stay byte-identical.
      if (row.fused()) {
        pinProbe("fmaminmax-" + row.name(), bytes,
            "ghcjvm/rts/VecFmaOps", "fma", 1, 1, 3, true);
      } else {
        pinProbe("fmaminmax-" + row.name(), bytes,
            "ghcjvm/rts/VecMinMaxOps", "minMax", 1, 1, 2, true);
      }
    }
  }

  private static void structShapes() {
    Map<String, Primops.Emitter> emitters = new VecStructFamily().emitters();
    check("struct-names-150", emitters.size() == 150, "saw " + emitters.size());
    for (String vector : CATALOG) {
      Shape shape = shapeOf(vector);
      int lanes = shape.lanes();
      String base = vector.replace("X", "x");
      // broadcast (long)->Object: one Kind load, no narrowing.
      pinProbe("struct-broadcast" + vector + "#",
          buildProbe("StructB" + base, MethodTypeDesc.of(CD_OBJ, ConstantDescs.CD_long),
              cb -> {
                emitters.get("broadcast" + vector + "#").emit(cb, new int[] {0}, new int[] {2});
                cb.aload(2);
                cb.areturn();
              }),
          "ghcjvm/rts/VecStructOps", "broadcast", 1, 1, 0, true);
      // pack (long*N)->Object: one Kind load plus the N-scaled straight-line
      // array build (branch-free, pinned by call count, not by byte ceiling).
      pinProbe("struct-pack" + vector + "#",
          buildProbe("StructP" + base, longs(lanes), cb -> {
            emitters.get("pack" + vector + "#")
                .emit(cb, evenSlots(0, lanes), new int[] {2 * lanes});
            cb.aload(2 * lanes);
            cb.areturn();
          }),
          "ghcjvm/rts/VecStructOps", "pack", 1, 1, 0, false);
      // unpack (Object)->void: exactly one pure lane read per result lane,
      // each with its own Kind load; no temp array, no boxing.
      pinProbe("struct-unpack" + vector + "#",
          buildProbe("StructU" + base, MethodTypeDesc.of(ConstantDescs.CD_void, CD_OBJ),
              cb -> {
                emitters.get("unpack" + vector + "#")
                    .emit(cb, new int[] {0}, evenSlots(1, lanes));
                cb.return_();
              }),
          "ghcjvm/rts/VecStructOps", "lane", lanes, lanes, lanes, false);
      // insert (Object,long,long)->Object: one narrowing plus exact-int index.
      pinProbe("struct-insert" + vector + "#",
          buildProbe("StructI" + base,
              MethodTypeDesc.of(CD_OBJ, CD_OBJ, ConstantDescs.CD_long,
                  ConstantDescs.CD_long),
              cb -> {
                emitters.get("insert" + vector + "#")
                    .emit(cb, new int[] {0, 1, 3}, new int[] {5});
                cb.aload(5);
                cb.areturn();
              }),
          "ghcjvm/rts/VecStructOps", "insert", 1, 1, 1, true, 1);
      // shuffle (Object,Object,long*N)->Object: two narrowings plus the
      // N-scaled int[] build (branch-free, pinned by call count).
      ClassDesc[] shuffleParams = new ClassDesc[2 + lanes];
      shuffleParams[0] = CD_OBJ;
      shuffleParams[1] = CD_OBJ;
      Arrays.fill(shuffleParams, 2, shuffleParams.length, ConstantDescs.CD_long);
      pinProbe("struct-shuffle" + vector + "#",
          buildProbe("StructS" + base, MethodTypeDesc.of(CD_OBJ, shuffleParams), cb -> {
            int[] args = new int[2 + lanes];
            args[0] = 0;
            args[1] = 1;
            for (int i = 0; i < lanes; i++) {
              args[2 + i] = 2 + 2 * i;
            }
            emitters.get("shuffle" + vector + "#")
                .emit(cb, args, new int[] {2 + 2 * lanes});
            cb.aload(2 + 2 * lanes);
            cb.areturn();
          }),
          "ghcjvm/rts/VecStructOps", "shuffle", 1, 1, 2, false, lanes);
    }
  }

  // ---------------------------------------------------------- executed stubs

  private static final MethodTypeDesc MT_LONG_BOX =
      MethodTypeDesc.of(ConstantDescs.CD_Long, ConstantDescs.CD_long);

  private static void boxLong(java.lang.classfile.CodeBuilder cb) {
    cb.invokestatic(ConstantDescs.CD_Long, "valueOf", MT_LONG_BOX);
  }

  private static MethodHandle link(byte[] bytes, MethodType type) throws Throwable {
    List<String> errors = ClassFile.of().verify(bytes).stream().map(Object::toString).toList();
    require(errors.isEmpty(), "exec verify failed: " + errors);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "run", type);
  }

  /** Cells are {result, decoyA, decoyB, firstInput}; slots are relocated. */
  private static void finishCells(java.lang.classfile.CodeBuilder cb, int resultSlot,
      int inputSlot) {
    cb.iconst_4();
    cb.anewarray(CD_OBJ);
    cb.dup();
    cb.iconst_0();
    cb.aload(resultSlot);
    cb.aastore();
    cb.dup();
    cb.iconst_1();
    cb.lload(14);
    boxLong(cb);
    cb.aastore();
    cb.dup();
    cb.iconst_2();
    cb.lload(16);
    boxLong(cb);
    cb.aastore();
    cb.dup();
    cb.iconst_3();
    cb.aload(inputSlot);
    cb.aastore();
    cb.areturn();
  }

  private static void relocate2(java.lang.classfile.CodeBuilder cb) {
    cb.aload(0);
    cb.astore(7);
    cb.aload(1);
    cb.astore(8);
    cb.aconst_null();
    cb.astore(0);
    cb.aconst_null();
    cb.astore(1);
    cb.ldc(DECOY_A);
    cb.lstore(14);
    cb.ldc(DECOY_B);
    cb.lstore(16);
  }

  private static MethodHandle execBinaryVec(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run", MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                relocate2(cb);
                emitter.emit(cb, new int[] {7, 8}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes,
        MethodType.methodType(Object[].class, Object.class, Object.class));
  }

  private static MethodHandle execUnaryVec(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run", MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class, Object.class));
  }

  private static MethodHandle execTernaryVec(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, CD_OBJ, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.aload(1);
                cb.astore(8);
                cb.aload(2);
                cb.astore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(1);
                cb.aconst_null();
                cb.astore(2);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 8, 9}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class,
        Object.class, Object.class, Object.class));
  }

  private static VecCarrier execResult(Object[] cells, Object firstInput, String name) {
    require(cells[1].equals(DECOY_A) && cells[2].equals(DECOY_B),
        "result slot neighbors clobbered in " + name);
    require(cells[3] == firstInput, "first input not preserved in " + name);
    return (VecCarrier) cells[0];
  }

  private static MethodHandle execBroadcast(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.lload(0);
                cb.lstore(7);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7}, new int[] {20});
                cb.iconst_3();
                cb.anewarray(CD_OBJ);
                cb.dup();
                cb.iconst_0();
                cb.aload(20);
                cb.aastore();
                cb.dup();
                cb.iconst_1();
                cb.lload(14);
                boxLong(cb);
                cb.aastore();
                cb.dup();
                cb.iconst_2();
                cb.lload(16);
                boxLong(cb);
                cb.aastore();
                cb.areturn();
              }));
    return link(bytes, MethodType.methodType(Object[].class, long.class));
  }

  private static MethodHandle execPack(String tag, Primops.Emitter emitter, int lanes)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), ClassDesc.ofDescriptor("[J")),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                for (int i = 0; i < lanes; i++) {
                  cb.aload(0);
                  cb.ldc(i);
                  cb.laload();
                  cb.lstore(2 + 2 * i);
                }
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(40 + 2 * lanes);
                cb.ldc(DECOY_B);
                cb.lstore(42 + 2 * lanes);
                emitter.emit(cb, evenSlots(2, lanes), new int[] {30 + 2 * lanes});
                // cells {result, decoyA, decoyB}: input array consumed by design.
                cb.iconst_3();
                cb.anewarray(CD_OBJ);
                cb.dup();
                cb.iconst_0();
                cb.aload(30 + 2 * lanes);
                cb.aastore();
                cb.dup();
                cb.iconst_1();
                cb.lload(40 + 2 * lanes);
                boxLong(cb);
                cb.aastore();
                cb.dup();
                cb.iconst_2();
                cb.lload(42 + 2 * lanes);
                boxLong(cb);
                cb.aastore();
                cb.areturn();
              }));
    return link(bytes, MethodType.methodType(Object[].class, long[].class));
  }

  private static MethodHandle execUnpack(String tag, Primops.Emitter emitter, int lanes)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.aconst_null();
                cb.astore(0);
                emitter.emit(cb, new int[] {7}, evenSlots(9, lanes));
                cb.ldc(lanes);
                cb.newarray(TypeKind.LONG);
                for (int i = 0; i < lanes; i++) {
                  cb.dup();
                  cb.ldc(i);
                  cb.lload(9 + 2 * i);
                  cb.lastore();
                }
                cb.areturn();
              }));
    return link(bytes, MethodType.methodType(long[].class, Object.class));
  }

  private static MethodHandle execInsert(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, ConstantDescs.CD_long,
                  ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.lload(3);
                cb.lstore(11);
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 9, 11}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class,
        Object.class, long.class, long.class));
  }

  private static MethodHandle execShuffle(String tag, Primops.Emitter emitter, int lanes)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, CD_OBJ,
                  ClassDesc.ofDescriptor("[J")),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.aload(1);
                cb.astore(8);
                cb.aload(2);
                cb.astore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(1);
                cb.aconst_null();
                cb.astore(2);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                int[] args = new int[2 + lanes];
                args[0] = 7;
                args[1] = 8;
                for (int i = 0; i < lanes; i++) {
                  cb.aload(9);
                  cb.ldc(i);
                  cb.laload();
                  cb.lstore(20 + 2 * i);
                  args[2 + i] = 20 + 2 * i;
                }
                emitter.emit(cb, args, new int[] {20 + 2 * lanes});
                finishCells(cb, 20 + 2 * lanes, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class,
        Object.class, Object.class, long[].class));
  }

  private static MethodHandle execBaRead(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 9}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes,
        MethodType.methodType(Object[].class, Object.class, long.class));
  }

  private static MethodHandle execBaWrite(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_OBJ, ConstantDescs.CD_long, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aload(3);
                cb.astore(11);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(3);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 9, 11}, new int[] {});
                finishCells(cb, 7, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class,
        Object.class, long.class, Object.class));
  }

  private static MethodHandle execOaRead(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_ADDR, ConstantDescs.CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aconst_null();
                cb.astore(0);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 9}, new int[] {20});
                finishCells(cb, 20, 7);
              }));
    return link(bytes,
        MethodType.methodType(Object[].class, Addr.class, long.class));
  }

  private static MethodHandle execOaWrite(String tag, Primops.Emitter emitter)
      throws Throwable {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.VecSimdB3X" + tag), clb ->
          clb.withMethodBody("run",
              MethodTypeDesc.of(CD_OBJ.arrayType(), CD_ADDR, ConstantDescs.CD_long, CD_OBJ),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                cb.aload(0);
                cb.astore(7);
                cb.lload(1);
                cb.lstore(9);
                cb.aload(3);
                cb.astore(11);
                cb.aconst_null();
                cb.astore(0);
                cb.aconst_null();
                cb.astore(3);
                cb.ldc(DECOY_A);
                cb.lstore(14);
                cb.ldc(DECOY_B);
                cb.lstore(16);
                emitter.emit(cb, new int[] {7, 9, 11}, new int[] {});
                finishCells(cb, 7, 7);
              }));
    return link(bytes, MethodType.methodType(Object[].class,
        Addr.class, long.class, Object.class));
  }

  // ---------------------------------------------------------- behavior: arith

  private static void arithLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecArithFamily().emitters();
    // plusInt32X4# with two 32-bit wraps; oracle is the constructor path.
    VecCarrier.Kind k32 = VecCarrier.Kind.I32x4;
    VecCarrier x = VecCarrier.of(k32, new long[] {1L, -2L, 2147483647L, -2147483648L});
    VecCarrier y = VecCarrier.of(k32, new long[] {5L, 7L, 1L, -1L});
    VecCarrier wantPlus = VecCarrier.of(k32, new long[] {6L, 5L, -2147483648L, 2147483647L});
    VecCarrier wantMinus = VecCarrier.of(k32, new long[] {-4L, -9L, 2147483646L, -2147483647L});
    Object[] plusCells = (Object[]) execBinaryVec("PlusI32x4", emitters.get("plusInt32X4#"))
        .invoke(x, y);
    check("arith-plus", execResult(plusCells, x, "plus").equals(wantPlus), "plus lanes");
    Object[] minusCells = (Object[]) execBinaryVec("MinusI32x4",
        emitters.get("minusInt32X4#")).invoke(x, y);
    check("arith-minus", execResult(minusCells, x, "minus").equals(wantMinus), "minus lanes");
    // timesWord8X16# wraps at 8 bits: 200*200 = 40000 -> 64.
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    VecCarrier w = VecCarrier.broadcast(w8, 200L);
    Object[] timesCells = (Object[]) execBinaryVec("TimesW8x16",
        emitters.get("timesWord8X16#")).invoke(w, w);
    check("arith-times-wrap",
        execResult(timesCells, w, "times").equals(VecCarrier.broadcast(w8, 64L)),
        "unsigned wrap");
    // negateInt16X8# including the -(-32768) wrap lane.
    VecCarrier.Kind i16 = VecCarrier.Kind.I16x8;
    VecCarrier n = VecCarrier.of(i16, new long[] {1L, -1L, 32767L, -32768L, 0L, 123L, -456L, 789L});
    VecCarrier wantNeg = VecCarrier.of(i16,
        new long[] {-1L, 1L, -32767L, -32768L, 0L, -123L, 456L, -789L});
    Object[] negCells = (Object[]) execUnaryVec("NegI16x8",
        emitters.get("negateInt16X8#")).invoke(n);
    check("arith-neg", execResult(negCells, n, "negate").equals(wantNeg), "neg lanes");
    // divideFloatX4#: 0.5, -0.0, +inf, NaN (NaN compares via isNaN only).
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    VecCarrier dx = VecCarrier.of(f32,
        new long[] {0x3F800000L, 0x80000000L, 0x3F800000L, 0x00000000L});
    VecCarrier dy = VecCarrier.of(f32,
        new long[] {0x40000000L, 0x40000000L, 0x00000000L, 0x00000000L});
    Object[] divCells = (Object[]) execBinaryVec("DivideF32x4",
        emitters.get("divideFloatX4#")).invoke(dx, dy);
    VecCarrier div = execResult(divCells, dx, "divide");
    check("arith-div-kind", div.kind() == f32, "kind");
    check("arith-div-half", div.lane(0) == 0x3F000000L, "1/2 bits");
    check("arith-div-negzero", div.lane(1) == 0x80000000L, "-0/2 bits");
    check("arith-div-pinf", div.lane(2) == 0x7F800000L, "1/0 bits");
    check("arith-div-nan", Float.isNaN(Float.intBitsToFloat((int) div.lane(3))), "0/0 NaN");
    // divideDoubleX2#: 1/3 against the JVM fdiv oracle, -0.0 preserved.
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    VecCarrier qx = VecCarrier.of(f64,
        new long[] {0x3FF0000000000000L, 0x8000000000000000L});
    VecCarrier qy = VecCarrier.of(f64,
        new long[] {0x4008000000000000L, 0x3FF0000000000000L});
    Object[] qdivCells = (Object[]) execBinaryVec("DivideF64x2",
        emitters.get("divideDoubleX2#")).invoke(qx, qy);
    VecCarrier qdiv = execResult(qdivCells, qx, "divide64");
    check("arith-div64-third",
        qdiv.lane(0) == Double.doubleToRawLongBits(1.0 / 3.0), "1/3 bits");
    check("arith-div64-negzero",
        qdiv.lane(1) == 0x8000000000000000L, "-0/1 bits");
    // Kind mismatch through the emitted (checkcast-free) stub refuses in the
    // helper with its documented IAE, never a value.
    try {
      execBinaryVec("PlusMismatch", emitters.get("plusInt32X4#"))
          .invoke(x, VecCarrier.broadcast(VecCarrier.Kind.I32x8, 1L));
      check("arith-mismatch-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("arith-mismatch-refuses",
          c instanceof IllegalArgumentException
              && c.getMessage() != null && c.getMessage().contains("vecarith"),
          "saw " + t);
    }
  }

  // ---------------------------------------------------------- behavior: integral

  private static void integralLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecIntegralFamily().emitters();
    VecCarrier.Kind k32 = VecCarrier.Kind.I32x4;
    VecCarrier x = VecCarrier.of(k32,
        new long[] {7L, -7L, -2147483648L, 8L});
    VecCarrier y = VecCarrier.of(k32, new long[] {3L, -3L, -1L, -3L});
    // Independent oracle: Java truncating / and % on canonical lanes; MIN/-1
    // wraps (quotient MIN, remainder 0); q*y+r == x holds exactly here.
    long[] qx = new long[4];
    long[] rx = new long[4];
    for (int i = 0; i < 4; i++) {
      long a = x.lane(i);
      long b = y.lane(i);
      qx[i] = a / b;
      rx[i] = a % b;
    }
    Object[] quotCells = (Object[]) execBinaryVec("QuotI32x4",
        emitters.get("quotInt32X4#")).invoke(x, y);
    Object[] remCells = (Object[]) execBinaryVec("RemI32x4",
        emitters.get("remInt32X4#")).invoke(x, y);
    VecCarrier quot = execResult(quotCells, x, "quot");
    VecCarrier rem = execResult(remCells, x, "rem");
    check("integral-quot", quot.equals(VecCarrier.of(k32, qx)), "quot lanes");
    check("integral-quot-min", quot.lane(2) == -2147483648L, "MIN32/-1 wraps");
    check("integral-rem", rem.equals(VecCarrier.of(k32, rx)), "rem lanes");
    check("integral-rem-min", rem.lane(2) == 0L, "MIN32%-1 is 0");
    // q*y+r == x holds exactly on every row here, including MIN32/-1
    // (modulo 2^32: -2147483648 * -1 + 0 wraps back to -2147483648).
    for (int i = 0; i < 4; i++) {
      long recomposed = (int) (quot.lane(i) * y.lane(i) + rem.lane(i));
      check("integral-identity-" + i, recomposed == (int) x.lane(i), "q*y+r==x");
    }
    // Word64 against the unsigned oracle; Word8 zero-extended small case.
    VecCarrier.Kind w64 = VecCarrier.Kind.W64x2;
    VecCarrier wx = VecCarrier.of(w64, new long[] {Long.MAX_VALUE, 10L});
    VecCarrier wy = VecCarrier.of(w64, new long[] {3L, 7L});
    Object[] wqCells = (Object[]) execBinaryVec("QuotW64x2",
        emitters.get("quotWord64X2#")).invoke(wx, wy);
    Object[] wrCells = (Object[]) execBinaryVec("RemW64x2",
        emitters.get("remWord64X2#")).invoke(wx, wy);
    VecCarrier wq = execResult(wqCells, wx, "wquot");
    VecCarrier wr = execResult(wrCells, wx, "wrem");
    check("integral-w64-quot",
        wq.lane(0) == Long.divideUnsigned(Long.MAX_VALUE, 3L)
            && wq.lane(1) == Long.divideUnsigned(10L, 7L),
        "unsigned quot");
    check("integral-w64-rem",
        wr.lane(0) == Long.remainderUnsigned(Long.MAX_VALUE, 3L)
            && wr.lane(1) == Long.remainderUnsigned(10L, 7L),
        "unsigned rem");
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    VecCarrier w8x = VecCarrier.broadcast(w8, 200L);
    VecCarrier w8y = VecCarrier.broadcast(w8, 3L);
    Object[] w8qCells = (Object[]) execBinaryVec("QuotW8x16",
        emitters.get("quotWord8X16#")).invoke(w8x, w8y);
    check("integral-w8-quot",
        execResult(w8qCells, w8x, "w8quot").equals(VecCarrier.broadcast(w8, 66L)),
        "200/3");
    // Negative: zero divisor lane raises ArithmeticException synchronously
    // before any result exists (emitted stub, B3-SIMD checkcast-free shape).
    VecCarrier zeroLane = VecCarrier.of(k32, new long[] {1L, 0L, 1L, 1L});
    try {
      execBinaryVec("QuotZero", emitters.get("quotInt32X4#")).invoke(x, zeroLane);
      check("integral-zero-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("integral-zero-refuses",
          c instanceof ArithmeticException
              && c.getMessage() != null && c.getMessage().contains("divisor lane 1"),
          "saw " + t);
    }
    // Non-carrier, wrong-kind, and null operands refuse with the helper's
    // documented IAE (the emitted shape carries no checkcast, so no CCE).
    record Refuse(Object left, Object right, String fragment) {}
    for (Refuse r : new Refuse[] {
        new Refuse("not vector", y, "VecIntegralOps"),
        new Refuse(VecCarrier.broadcast(VecCarrier.Kind.I32x8, 1L), y, "does not match"),
        new Refuse(null, y, "null"),
        new Refuse(x, null, "null")}) {
      try {
        execBinaryVec("QuotRefuse", emitters.get("quotInt32X4#"))
            .invoke(r.left(), r.right());
        check("integral-refuse-" + r.fragment(), false, "no refusal");
      } catch (Throwable t) {
        Throwable c = t.getCause() != null ? t.getCause() : t;
        check("integral-refuse-" + r.fragment(),
            c instanceof IllegalArgumentException
                && c.getMessage() != null && c.getMessage().contains(r.fragment()),
            "saw " + t);
      }
    }
    // Float expected kinds refuse at the helper gate.
    try {
      VecIntegralOps.quot(VecCarrier.Kind.F32x4, x, y);
      check("integral-float-kind-refuses", false, "no refusal");
    } catch (IllegalArgumentException expected) {
      check("integral-float-kind-refuses",
          expected.getMessage() != null && expected.getMessage().contains("integral"),
          "message");
    }
  }

  // ---------------------------------------------------------- behavior: FMA

  /** Frozen fused rows (single rounding proves fusion; see FMA-EDGE-001). */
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

  private static void fmaLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecFmaMinMaxFamily().emitters();
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    VecCarrier b2 = VecCarrier.broadcast(f32, 0x40000000L);
    VecCarrier b3 = VecCarrier.broadcast(f32, 0x40400000L);
    VecCarrier b4 = VecCarrier.broadcast(f32, 0x40800000L);
    for (int op = 0; op < 4; op++) {
      String name = FUSED_VERBS[op] + "FloatX4#";
      // Independent oracle: Math.fma on the broadcast triple.
      float f = op == 0 ? Math.fma(2f, 3f, 4f)
          : op == 1 ? Math.fma(2f, 3f, -4f)
          : op == 2 ? Math.fma(-2f, 3f, 4f) : Math.fma(-2f, 3f, -4f);
      Object[] cells = (Object[]) execTernaryVec("Fma" + op,
          emitters.get(name)).invoke(b2, b3, b4);
      VecCarrier got = execResult(cells, b2, name);
      check("fma-oracle-" + name,
          got.equals(VecCarrier.broadcast(f32, Float.floatToRawIntBits(f) & 0xFFFF_FFFFL)),
          "Math.fma agrees");
      check("fma-frozen-" + name,
          got.equals(VecCarrier.broadcast(f32, F32_WANT[op])), "frozen row");
      // Fused-proof triple: exact +/-1.0 only under single rounding.
      long zf = (op == 0 || op == 3) ? (F_ZNEG & 0xFFFF_FFFFL) : (F_ZPOS & 0xFFFF_FFFFL);
      long one = op < 2 ? 0x3F800000L : 0xBF800000L;
      VecCarrier pbig = VecCarrier.broadcast(f32, F_BIG & 0xFFFF_FFFFL);
      VecCarrier pzf = VecCarrier.broadcast(f32, zf);
      Object[] proofCells = (Object[]) execTernaryVec("FmaProof" + op,
          emitters.get(name)).invoke(pbig, pbig, pzf);
      check("fma-proof-" + name,
          execResult(proofCells, pbig, name + "-proof")
              .equals(VecCarrier.broadcast(f32, one)),
          "single rounding");
      // Signed-zero triple yields -0.0 on its frozen inputs.
      VecCarrier zxb = VecCarrier.broadcast(f32, F32_ZERO_X[op]);
      VecCarrier zyb = VecCarrier.broadcast(f32, 0x40A00000L);
      VecCarrier zzb = VecCarrier.broadcast(f32, F32_ZERO_Z[op]);
      Object[] zeroCells = (Object[]) execTernaryVec("FmaZero" + op,
          emitters.get(name)).invoke(zxb, zyb, zzb);
      check("fma-zero-" + name,
          execResult(zeroCells, zxb, name + "-zero")
              .equals(VecCarrier.broadcast(f32, 0x80000000L)),
          "-0.0");
      // inf*0 in lane 0 reads back NaN; other lanes stay exact.
      long[] lx = {0x7F800000L, 0x40000000L, 0x40000000L, 0x40000000L};
      long[] ly = {0L, 0x40400000L, 0x40400000L, 0x40400000L};
      long[] lz = {0x3F800000L, 0x40800000L, 0x40800000L, 0x40800000L};
      VecCarrier nx = VecCarrier.of(f32, lx);
      Object[] nanCells = (Object[]) execTernaryVec("FmaNan" + op,
          emitters.get(name)).invoke(nx, VecCarrier.of(f32, ly),
              VecCarrier.of(f32, lz));
      VecCarrier nan = execResult(nanCells, nx, name + "-nan");
      check("fma-nan-" + name,
          Float.isNaN(Float.intBitsToFloat((int) nan.lane(0))), "lane 0 NaN");
      for (int i = 1; i < 4; i++) {
        check("fma-nan-row-" + name + "-" + i,
            nan.lane(i) == VecCarrier.canonical(f32, F32_WANT[op]), "lane " + i);
      }
    }
    // Double lanes through emitted stubs: broadcast rows plus the
    // single-rounding proof triple for every fused op.
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    VecCarrier db2 = VecCarrier.broadcast(f64, 0x4000000000000000L);
    VecCarrier db3 = VecCarrier.broadcast(f64, 0x4008000000000000L);
    VecCarrier db4 = VecCarrier.broadcast(f64, 0x4010000000000000L);
    for (int op = 0; op < 4; op++) {
      String name = FUSED_VERBS[op] + "DoubleX2#";
      double d = op == 0 ? Math.fma(2.0, 3.0, 4.0)
          : op == 1 ? Math.fma(2.0, 3.0, -4.0)
          : op == 2 ? Math.fma(-2.0, 3.0, 4.0) : Math.fma(-2.0, 3.0, -4.0);
      Object[] cells = (Object[]) execTernaryVec("FmaD" + op,
          emitters.get(name)).invoke(db2, db3, db4);
      VecCarrier got = execResult(cells, db2, name);
      check("fma-oracle-d-" + name,
          got.equals(VecCarrier.broadcast(f64, Double.doubleToRawLongBits(d))),
          "Math.fma agrees");
      check("fma-frozen-d-" + name,
          got.equals(VecCarrier.broadcast(f64, F64_WANT[op])), "frozen row");
      long zf = (op == 0 || op == 3) ? D_ZNEG : D_ZPOS;
      long one = op < 2 ? 0x3FF0000000000000L : 0xBFF0000000000000L;
      VecCarrier pbig = VecCarrier.broadcast(f64, D_BIG);
      VecCarrier pzf = VecCarrier.broadcast(f64, zf);
      Object[] proofCells = (Object[]) execTernaryVec("FmaDProof" + op,
          emitters.get(name)).invoke(pbig, pbig, pzf);
      check("fma-proof-d-" + name,
          execResult(proofCells, pbig, name + "-proof")
              .equals(VecCarrier.broadcast(f64, one)),
          "single rounding");
    }
  }

  // ---------------------------------------------------------- behavior: min/max

  private static void minMaxLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecFmaMinMaxFamily().emitters();
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    for (boolean maximum : new boolean[] {false, true}) {
      String name = (maximum ? "max" : "min") + "FloatX4#";
      MethodHandle stub = execBinaryVec((maximum ? "Max" : "Min") + "F32x4",
          emitters.get(name));
      VecCarrier n0 = VecCarrier.broadcast(f32, 0x80000000L);
      VecCarrier p0 = VecCarrier.broadcast(f32, 0L);
      long wantZero = maximum ? 0L : 0x80000000L;
      // Mixed zeros select -0 for min and +0 for max, in both orders.
      Object[] z0 = (Object[]) stub.invoke(n0, p0);
      Object[] z1 = (Object[]) stub.invoke(p0, n0);
      check("minmax-zeros-" + name,
          execResult(z0, n0, name).equals(VecCarrier.broadcast(f32, wantZero))
              && execResult(z1, p0, name + "-swap")
                  .equals(VecCarrier.broadcast(f32, wantZero)),
          "signed zero rule");
      // Either-operand NaN reads back NaN (classification only).
      VecCarrier nanA = VecCarrier.broadcast(f32, 0x7FC12345L);
      VecCarrier one = VecCarrier.broadcast(f32, 0x3F800000L);
      Object[] r0 = (Object[]) stub.invoke(nanA, one);
      Object[] r1 = (Object[]) stub.invoke(one, nanA);
      VecCarrier g0 = execResult(r0, nanA, name);
      VecCarrier g1 = execResult(r1, one, name);
      for (int i = 0; i < 4; i++) {
        check("minmax-nan-" + name + "-" + i,
            Float.isNaN(Float.intBitsToFloat((int) g0.lane(i)))
                && Float.isNaN(Float.intBitsToFloat((int) g1.lane(i))),
            "NaN dominance");
      }
      // Ordinary order plus infinities.
      VecCarrier two = VecCarrier.broadcast(f32, 0x40000000L);
      VecCarrier three = VecCarrier.broadcast(f32, 0x40400000L);
      VecCarrier pinf = VecCarrier.broadcast(f32, 0x7F800000L);
      VecCarrier ninf = VecCarrier.broadcast(f32, 0xFF800000L);
      long wantOrd = maximum ? 0x40400000L : 0x40000000L;
      Object[] ord = (Object[]) stub.invoke(two, three);
      check("minmax-order-" + name,
          execResult(ord, two, name).equals(VecCarrier.broadcast(f32, wantOrd)), "order");
      Object[] pinfCells = (Object[]) stub.invoke(pinf, three);
      Object[] ninfCells = (Object[]) stub.invoke(ninf, two);
      check("minmax-pinf-" + name,
          execResult(pinfCells, pinf, name)
              .equals(VecCarrier.broadcast(f32, maximum ? 0x7F800000L : 0x40400000L)),
          "+inf");
      check("minmax-ninf-" + name,
          execResult(ninfCells, ninf, name)
              .equals(VecCarrier.broadcast(f32, maximum ? 0x40000000L : 0xFF800000L)),
          "-inf");
    }
    // Integer bounds and unsigned high-bit rule through emitted stubs.
    VecCarrier.Kind i32 = VecCarrier.Kind.I32x4;
    for (boolean maximum : new boolean[] {false, true}) {
      String name = (maximum ? "max" : "min") + "Int32X4#";
      MethodHandle stub = execBinaryVec((maximum ? "Max" : "Min") + "I32x4",
          emitters.get(name));
      VecCarrier vlo = VecCarrier.broadcast(i32, -2147483648L);
      VecCarrier vhi = VecCarrier.broadcast(i32, 2147483647L);
      Object[] cells = (Object[]) stub.invoke(vlo, vhi);
      Object[] swapped = (Object[]) stub.invoke(vhi, vlo);
      VecCarrier want = maximum ? vhi : vlo;
      check("minmax-bounds-" + name,
          execResult(cells, vlo, name).equals(want)
              && execResult(swapped, vhi, name + "-swap").equals(want),
          "bounds");
    }
    VecCarrier.Kind w32 = VecCarrier.Kind.W32x4;
    for (boolean maximum : new boolean[] {false, true}) {
      String name = (maximum ? "max" : "min") + "Word32X4#";
      MethodHandle stub = execBinaryVec((maximum ? "Max" : "Min") + "W32x4",
          emitters.get(name));
      VecCarrier hi = VecCarrier.broadcast(w32, 0x80000000L);
      VecCarrier lo = VecCarrier.broadcast(w32, 0x7FFFFFFFL);
      Object[] cells = (Object[]) stub.invoke(hi, lo);
      check("minmax-unsigned-" + name,
          execResult(cells, hi, name).equals(maximum ? hi : lo), "high bit wins");
    }
    // Negative: non-carrier operands hit the emitted narrowing
    // (ClassCastException, exactly as pinned); wrong-kind and null operands
    // pass it and refuse in the helper with its documented IAE.
    MethodHandle fma = execTernaryVec("FmaNeg",
        emitters.get("fmaddFloatX4#"));
    VecCarrier good = VecCarrier.broadcast(VecCarrier.Kind.F32x4, 0x3F800000L);
    try {
      fma.invoke("not vector", good, good);
      check("fma-noncarrier-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("fma-noncarrier-refuses",
          c instanceof ClassCastException, "saw " + t);
    }
    VecCarrier badKind = VecCarrier.broadcast(VecCarrier.Kind.F32x8, 0x3F800000L);
    for (Object[] bad : new Object[][] {{badKind, good, good}, {null, good, good}}) {
      try {
        fma.invoke(bad[0], bad[1], bad[2]);
        check("fma-kind-refuses", false, "no refusal");
      } catch (Throwable t) {
        Throwable c = t.getCause() != null ? t.getCause() : t;
        check("fma-kind-refuses",
            c instanceof IllegalArgumentException, "saw " + t);
      }
    }
    MethodHandle min = execBinaryVec("MinNeg", emitters.get("minInt32X4#"));
    VecCarrier i4 = VecCarrier.broadcast(VecCarrier.Kind.I32x4, 1L);
    try {
      min.invoke(i4, "not vector");
      check("minmax-noncarrier-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("minmax-noncarrier-refuses",
          c instanceof ClassCastException, "saw " + t);
    }
  }

  // ---------------------------------------------------------- behavior: ByteArray

  private static long[] patternRaws(Shape shape, long salt) {
    boolean dbl = shape.element().equals("Double");
    boolean flt = shape.element().equals("Float");
    long[] out = new long[shape.lanes()];
    for (int i = 0; i < out.length; i++) {
      long w = 0x123456789ABCDEF0L + (long) i * 0x9E3779B97F4A7C15L;
      long f = flt ? switch (i % 4) {
        case 0 -> 0x7FC00001L;
        case 1 -> 0x80000000L;
        case 2 -> 0x7F800000L;
        default -> w;
      } : 0L;
      long d = dbl ? switch (i % 4) {
        case 0 -> 0x7FF8000000000001L;
        case 1 -> 0x8000000000000000L;
        case 2 -> 0x7FF0000000000000L;
        default -> w;
      } : 0L;
      out[i] = (flt || dbl) ? (flt ? f : d) ^ salt : w ^ salt;
    }
    return out;
  }

  private static void byteArrayLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecByteArrayFamily().emitters();
    for (String vector : new String[] {"Int32X4", "DoubleX2", "Word8X16", "Int64X8"}) {
      Shape shape = shapeOf(vector);
      VecCarrier.Kind kind = shape.kind();
      VecCarrier v0 = VecCarrier.of(kind, patternRaws(shape, 0L));
      VecCarrier v1 = VecCarrier.of(kind, patternRaws(shape, 0x5A5A5A5A5A5A5A5AL));
      ByteArray array = new ByteArray(3 * shape.bytes() + 8);
      // Ordinary vector-scale round-trip through emitted stubs.
      MethodHandle write = execBaWrite("BaW" + vector, emitters.get("write" + vector + "Array#"));
      MethodHandle read = execBaRead("BaR" + vector, emitters.get("index" + vector + "Array#"));
      MethodHandle readState = execBaRead("BaRs" + vector,
          emitters.get("read" + vector + "Array#"));
      write.invoke((Object) array, 0L, (Object) v0);
      write.invoke((Object) array, 1L, (Object) v1);
      Object[] c0 = (Object[]) read.invoke((Object) array, 0L);
      Object[] c1 = (Object[]) readState.invoke((Object) array, 1L);
      check("bytearray-roundtrip-" + vector,
          execResult(c0, array, vector).equals(v0)
              && execResult(c1, array, vector + "-read").equals(v1),
          "bit-exact");
      // Element-scale As round-trip: As index counts scalar lanes.
      MethodHandle writeAs = execBaWrite("BaWa" + vector,
          emitters.get("write" + shape.element() + "ArrayAs" + vector + "#"));
      MethodHandle readAs = execBaRead("BaRa" + vector,
          emitters.get("index" + shape.element() + "ArrayAs" + vector + "#"));
      writeAs.invoke((Object) array, 0L, (Object) v0);
      writeAs.invoke((Object) array, (long) shape.lanes(), (Object) v1);
      Object[] a0 = (Object[]) readAs.invoke((Object) array, 0L);
      Object[] a1 = (Object[]) readAs.invoke((Object) array, (long) shape.lanes());
      check("bytearray-as-roundtrip-" + vector,
          execResult(a0, array, vector + "-as").equals(v0)
              && execResult(a1, array, vector + "-as1").equals(v1),
          "element scale");
    }
    // Negative: far index overflows the span, non-arrays refuse, kind
    // mismatches refuse before any byte changes.
    Shape s4 = shapeOf("Int32X4");
    ByteArray array = new ByteArray(3 * s4.bytes() + 8);
    MethodHandle read = execBaRead("BaNeg", emitters.get("indexInt32X4Array#"));
    try {
      read.invoke((Object) array, Long.MAX_VALUE);
      check("bytearray-oob-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("bytearray-oob-refuses",
          c instanceof IndexOutOfBoundsException, "saw " + t);
    }
    try {
      read.invoke("not bytes", 0L);
      check("bytearray-nonarray-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("bytearray-nonarray-refuses",
          c instanceof IllegalArgumentException
              && c.getMessage() != null && c.getMessage().contains("not a ByteArray"),
          "saw " + t);
    }
    MethodHandle write = execBaWrite("BaNegW", emitters.get("writeInt32X4Array#"));
    VecCarrier wrong = VecCarrier.broadcast(VecCarrier.Kind.I32x8, 1L);
    try {
      write.invoke((Object) array, 0L, (Object) wrong);
      check("bytearray-kind-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("bytearray-kind-refuses",
          c instanceof IllegalArgumentException
              && c.getMessage() != null && c.getMessage().contains("kind does not match"),
          "saw " + t);
    }
  }

  // ---------------------------------------------------------- behavior: OffAddr

  private static void offAddrLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecOffAddrFamily().emitters();
    for (String vector : new String[] {"Int16X8", "FloatX4", "Word64X2"}) {
      Shape shape = shapeOf(vector);
      VecCarrier.Kind kind = shape.kind();
      VecCarrier v0 = VecCarrier.of(kind, patternRaws(shape, 0L));
      VecCarrier v1 = VecCarrier.of(kind, patternRaws(shape, 0xA5A5A5A5A5A5A5A5L));
      try (NativeSegment seg = new NativeSegment(3L * shape.bytes() + 16)) {
        Addr base = seg.addr(0);
        MethodHandle write = execOaWrite("OaW" + vector,
            emitters.get("write" + vector + "OffAddr#"));
        MethodHandle read = execOaRead("OaR" + vector,
            emitters.get("index" + vector + "OffAddr#"));
        MethodHandle readState = execOaRead("OaRs" + vector,
            emitters.get("read" + vector + "OffAddr#"));
        write.invoke(base, 0L, (Object) v0);
        write.invoke(base, 1L, (Object) v1);
        Object[] c0 = (Object[]) read.invoke(base, 0L);
        Object[] c1 = (Object[]) readState.invoke(base, 1L);
        check("offaddr-roundtrip-" + vector,
            execResult(c0, base, vector).equals(v0)
                && execResult(c1, base, vector + "-read").equals(v1),
            "bit-exact");
        // As views at element scale alias the same bytes.
        MethodHandle writeAs = execOaWrite("OaWa" + vector,
            emitters.get("write" + shape.element() + "OffAddrAs" + vector + "#"));
        MethodHandle readAs = execOaRead("OaRa" + vector,
            emitters.get("index" + shape.element() + "OffAddrAs" + vector + "#"));
        writeAs.invoke(base, 0L, (Object) v0);
        writeAs.invoke(base, (long) shape.lanes(), (Object) v1);
        Object[] a0 = (Object[]) readAs.invoke(base, 0L);
        Object[] a1 = (Object[]) readAs.invoke(base, (long) shape.lanes());
        check("offaddr-as-roundtrip-" + vector,
            execResult(a0, base, vector + "-as").equals(v0)
                && execResult(a1, base, vector + "-as1").equals(v1),
            "element scale");
      }
    }
    // Negative: null base, overflowing index, and kind mismatch refuse
    // before any byte changes.
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(0);
      MethodHandle read = execOaRead("OaNeg", emitters.get("indexInt16X8OffAddr#"));
      try {
        read.invoke((Addr) null, 0L);
        check("offaddr-null-refuses", false, "no refusal");
      } catch (Throwable t) {
        Throwable c = t.getCause() != null ? t.getCause() : t;
        check("offaddr-null-refuses",
            c instanceof IllegalStateException
                && c.getMessage() != null && c.getMessage().contains("null base"),
            "saw " + t);
      }
      try {
        read.invoke(base, Long.MAX_VALUE);
        check("offaddr-overflow-refuses", false, "no refusal");
      } catch (Throwable t) {
        Throwable c = t.getCause() != null ? t.getCause() : t;
        check("offaddr-overflow-refuses",
            c instanceof IndexOutOfBoundsException, "saw " + t);
      }
      MethodHandle write = execOaWrite("OaNegW", emitters.get("writeInt16X8OffAddr#"));
      VecCarrier wrong = VecCarrier.broadcast(VecCarrier.Kind.I16x16, 1L);
      try {
        write.invoke(base, 0L, (Object) wrong);
        check("offaddr-kind-refuses", false, "no refusal");
      } catch (Throwable t) {
        Throwable c = t.getCause() != null ? t.getCause() : t;
        check("offaddr-kind-refuses",
            c instanceof IllegalArgumentException
                && c.getMessage() != null && c.getMessage().contains("kind does not match"),
            "saw " + t);
      }
    }
  }

  // ---------------------------------------------------------- behavior: struct

  private static void structLegs() throws Throwable {
    Map<String, Primops.Emitter> emitters = new VecStructFamily().emitters();
    VecCarrier.Kind k32 = VecCarrier.Kind.I32x4;
    // broadcast canonicalizes the raw scalar to the kind.
    Object[] bCells = (Object[]) execBroadcast("BcI32x4",
        emitters.get("broadcastInt32X4#")).invoke(0x123456789AL);
    VecCarrier b = (VecCarrier) bCells[0];
    check("struct-broadcast",
        b.equals(VecCarrier.broadcast(k32, 0x123456789AL))
            && b.lane(0) == 0x3456789AL,
        "canonical lanes");
    // pack/unpack round-trip through emitted stubs.
    long[] raw = {10L, 20L, 30L, 40L};
    Object[] pCells = (Object[]) execPack("PkI32x4",
        emitters.get("packInt32X4#"), 4).invoke(raw);
    VecCarrier packed = (VecCarrier) pCells[0];
    check("struct-pack", packed.equals(VecCarrier.of(k32, raw)), "lanes");
    long[] unpacked = (long[]) execUnpack("UkI32x4",
        emitters.get("unpackInt32X4#"), 4).invoke(packed);
    check("struct-unpack", Arrays.equals(unpacked, raw), "round-trip");
    // insert replaces exactly one lane; the input carrier is untouched.
    Object[] iCells = (Object[]) execInsert("IsI32x4",
        emitters.get("insertInt32X4#")).invoke(packed, 99L, 1L);
    VecCarrier inserted = execResult(iCells, packed, "insert");
    check("struct-insert",
        inserted.equals(VecCarrier.of(k32, new long[] {10L, 99L, 30L, 40L}))
            && packed.equals(VecCarrier.of(k32, raw)),
        "one lane replaced");
    // shuffle: reversed self-select plus cross-vector select.
    VecCarrier other = VecCarrier.of(k32, new long[] {50L, 60L, 70L, 80L});
    Object[] sCells = (Object[]) execShuffle("ShI32x4",
        emitters.get("shuffleInt32X4#"), 4).invoke(packed, other,
            new long[] {3L, 2L, 1L, 0L});
    check("struct-shuffle-rev",
        execResult(sCells, packed, "shuffle")
            .equals(VecCarrier.of(k32, new long[] {40L, 30L, 20L, 10L})),
        "reversed");
    Object[] xCells = (Object[]) execShuffle("ShXI32x4",
        emitters.get("shuffleInt32X4#"), 4).invoke(packed, other,
            new long[] {4L, 5L, 6L, 7L});
    check("struct-shuffle-cross",
        ((VecCarrier) xCells[0]).equals(other), "upper half selects y");
    // Float broadcast preserves raw -0.0 bits lane-exact.
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    Object[] fCells = (Object[]) execBroadcast("BcF64x2",
        emitters.get("broadcastDoubleX2#")).invoke(0x8000000000000000L);
    VecCarrier fb = (VecCarrier) fCells[0];
    check("struct-broadcast-negzero",
        fb.lane(0) == 0x8000000000000000L && fb.lane(1) == 0x8000000000000000L,
        "-0.0 bits");
    // Negative: out-of-range select, out-of-range insert index, and
    // narrowing overflow (long index beyond int) fail closed.
    try {
      execShuffle("ShBad", emitters.get("shuffleInt32X4#"), 4)
          .invoke(packed, other, new long[] {0L, 1L, 2L, 8L});
      check("struct-shuffle-oob-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("struct-shuffle-oob-refuses",
          c instanceof IndexOutOfBoundsException, "saw " + t);
    }
    try {
      execInsert("IsBad", emitters.get("insertInt32X4#"))
          .invoke(packed, 1L, 4L);
      check("struct-insert-oob-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("struct-insert-oob-refuses",
          c instanceof IndexOutOfBoundsException, "saw " + t);
    }
    try {
      execInsert("IsWide", emitters.get("insertInt32X4#"))
          .invoke(packed, 1L, 1L << 33);
      check("struct-narrow-overflow-refuses", false, "no refusal");
    } catch (Throwable t) {
      Throwable c = t.getCause() != null ? t.getCause() : t;
      check("struct-narrow-overflow-refuses",
          c instanceof ArithmeticException, "saw " + t);
    }
  }

  // ---------------------------------------------------------- negative: arity

  private static void arityLegs() {
    // Guarded families validate their physical slot counts at build time
    // (IllegalArgumentException). The arith family indexes bare slots, so
    // a short slot array surfaces as the JVM's own bounds refusal instead.
    // Both shapes refuse synchronously at build time, never a bad class.
    record Arity(String name, Primops.Emitter emitter, int[] args, int[] results,
        Class<? extends Throwable> want) {}
    List<Arity> rows = List.of(
        new Arity("integral", new VecIntegralFamily().emitters().get("quotInt32X4#"),
            new int[] {0}, new int[] {1}, IllegalArgumentException.class),
        new Arity("bytearray", new VecByteArrayFamily().emitters().get("readInt32X4Array#"),
            new int[] {0}, new int[] {1}, IllegalArgumentException.class),
        new Arity("offaddr", new VecOffAddrFamily().emitters().get("readInt32X4OffAddr#"),
            new int[] {0}, new int[] {1}, IllegalArgumentException.class),
        new Arity("fma", new VecFmaMinMaxFamily().emitters().get("fmaddFloatX4#"),
            new int[] {0, 1}, new int[] {3}, IllegalArgumentException.class),
        new Arity("minmax", new VecFmaMinMaxFamily().emitters().get("minInt32X4#"),
            new int[] {0}, new int[] {1}, IllegalArgumentException.class),
        new Arity("struct", new VecStructFamily().emitters().get("packInt32X4#"),
            new int[] {0, 2}, new int[] {6}, IllegalArgumentException.class),
        new Arity("arith", new VecArithFamily().emitters().get("plusInt32X4#"),
            new int[] {0}, new int[] {2}, ArrayIndexOutOfBoundsException.class));
    for (Arity row : rows) {
      try {
        buildProbe("Arity" + row.name(), MethodTypeDesc.of(CD_OBJ, CD_OBJ, CD_OBJ), cb -> {
          row.emitter().emit(cb, row.args(), row.results());
          cb.aconst_null();
          cb.areturn();
        });
        check("arity-" + row.name(), false, "no refusal");
      } catch (Throwable t) {
        check("arity-" + row.name(), row.want().isInstance(t), "saw " + t);
      }
    }
  }

  // ---------------------------------------------------------- main

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      System.err.println("usage: PerfVecSimdB3Check (no arguments; CLI misuse exits 2)");
      System.exit(2);
      return;
    }
    familyIdentity();
    arithShapes();
    integralShapes();
    byteArrayShapes();
    offAddrShapes();
    fmaMinMaxShapes();
    structShapes();
    arithLegs();
    integralLegs();
    fmaLegs();
    minMaxLegs();
    byteArrayLegs();
    offAddrLegs();
    structLegs();
    arityLegs();
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES " + FAILURES.size() + ": " + FAILURES);
      System.exit(1);
      return;
    }
    System.out.println("perf-vec-simd-b3-cases ok (" + cases + " checks)");
  }

  /**
   * The shared compactness battery for one minimal probe: verified before
   * parsing, exactly the expected helper shape, branch-free, no species
   * refs, and (single-call probes) under the 325 B C2 FreqInlineSize
   * ceiling. {@code extraCalls} counts the only other permitted invoke,
   * {@code EmitterSupport.emitExactInt}'s {@code Math.toIntExact} narrowing
   * (insert holds one, shuffle holds one per index lane); every other
   * probe must be a lone helper call.
   */
  private static void pinProbe(String name, byte[] bytes, String helperOwner,
      String helperMethod, long helperCalls, long kindLoads, long checkcasts,
      boolean sizeBudget) {
    pinProbe(name, bytes, helperOwner, helperMethod, helperCalls, kindLoads,
        checkcasts, sizeBudget, 0);
  }

  private static void pinProbe(String name, byte[] bytes, String helperOwner,
      String helperMethod, long helperCalls, long kindLoads, long checkcasts,
      boolean sizeBudget, long extraCalls) {
    check(name + "-single-helper-shape",
        countInvokes(bytes, helperOwner, helperMethod) == helperCalls
            && countInvokes(bytes, "java/lang/Math", "toIntExact") == extraCalls
            && countAllInvokes(bytes) == helperCalls + extraCalls,
        "helper call shape");
    check(name + "-kind-loads", countKindGetstatics(bytes) == kindLoads,
        "saw " + countKindGetstatics(bytes) + " kind loads, want " + kindLoads);
    check(name + "-checkcasts", countCheckcasts(bytes) == checkcasts,
        "saw " + countCheckcasts(bytes) + " checkcasts, want " + checkcasts);
    check(name + "-branch-free", countBranches(bytes) == 0, "branches emit");
    check(name + "-no-species", countSpeciesRefs(bytes) == 0, "species refs emit");
    if (sizeBudget) {
      int codeBytes = probeCodeBytes(bytes);
      check(name + "-under-325B", codeBytes < 325, "saw " + codeBytes + " B");
    }
  }
}
