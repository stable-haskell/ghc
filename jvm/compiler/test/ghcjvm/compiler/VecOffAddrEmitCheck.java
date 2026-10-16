// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.VecCarrier;
import ghcjvm.rts.VecOffAddrOps;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * The {@code vecoffaddr} family emit/verify/acceptance check: frozen
 * index/read/write contracts over the 30 pinned vector shapes in both the
 * ordinary (full-vector scale) and {@code As} (scalar-element scale) views
 * (180 concrete names), direct-family injection of every emitter into a
 * synthetic {@code Code} probe class, production-gate {@link Loader#check}
 * pins, per-method helper-call scans, and executed behavioral acceptance
 * of every probe against native segments.
 *
 * <p>No bytecode is built by hand here: every probe method body is produced
 * by the family emitter under test, fetched from {@link
 * VecOffAddrFamily#emitters()} without touching the {@link Primops}
 * registry (direct-family injection). The probe class extends {@code
 * ghcjvm.rts.Code} so the real {@link Loader#check} runs its full gate.
 * Vector operands travel as one {@code VecCarrier} reference
 * (F-VEC-REF-001) with no wide-bank dependency; at most three arg slots
 * and one result slot. Oracle for wiring is the direct helper call
 * ({@link VecOffAddrOps} span/profile/ordering semantics stay pinned by
 * the RTS helper checks); ordinary/As cross-view agreement and F-P1
 * index/read agreement are pinned independently here.
 *
 * <p>REFUSE, not skip: the registration probe asserts over all 180 names.
 * Pre-integration every name must refuse through {@link Primops#spec}
 * with the exact unsupported diagnostic; post-integration every Spec is
 * pinned (arity, results, exact ADDR/INT/VOID/vec reps, slot counts,
 * emitter identity). Partial registration fails loudly. The {@link
 * Loader#check} leg likewise pins the exact allowlist refusal
 * pre-integration ({@code ghcjvm/rts/VecOffAddrOps} is integrator-owned)
 * and passes post-integration; a bytecode verification failure fails
 * here either way. Nothing is skipped in any wiring state.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all
 * --enable-native-access=ALL-UNNAMED -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.VecOffAddrEmitCheck} from the repository root.
 */
public final class VecOffAddrEmitCheck {
  private VecOffAddrEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static final ClassDesc CD_CODE = ClassDesc.of("ghcjvm.rts.Code");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_INFO = ClassDesc.of("ghcjvm.rts.Info");

  private record Shape(String element, int lanes, String kind) {
    String vector() {
      return element + "X" + lanes;
    }

    Rep vec() {
      return Rep.vec(lanes, element.toLowerCase(Locale.ROOT));
    }

    VecCarrier.Kind carrierKind() {
      return VecCarrier.Kind.valueOf(kind);
    }

    int vectorBytes() {
      return lanes * (carrierKind().elemBits / 8);
    }
  }

  // Independent catalog input: pinned ALL_VECTOR_TYPES, not family keys.
  private static final Shape[] CATALOG = {
      new Shape("Int8", 16, "I8x16"), new Shape("Int16", 8, "I16x8"),
      new Shape("Int32", 4, "I32x4"), new Shape("Int64", 2, "I64x2"),
      new Shape("Int8", 32, "I8x32"), new Shape("Int16", 16, "I16x16"),
      new Shape("Int32", 8, "I32x8"), new Shape("Int64", 4, "I64x4"),
      new Shape("Int8", 64, "I8x64"), new Shape("Int16", 32, "I16x32"),
      new Shape("Int32", 16, "I32x16"), new Shape("Int64", 8, "I64x8"),
      new Shape("Word8", 16, "W8x16"), new Shape("Word16", 8, "W16x8"),
      new Shape("Word32", 4, "W32x4"), new Shape("Word64", 2, "W64x2"),
      new Shape("Word8", 32, "W8x32"), new Shape("Word16", 16, "W16x16"),
      new Shape("Word32", 8, "W32x8"), new Shape("Word64", 4, "W64x4"),
      new Shape("Word8", 64, "W8x64"), new Shape("Word16", 32, "W16x32"),
      new Shape("Word32", 16, "W32x16"), new Shape("Word64", 8, "W64x8"),
      new Shape("Float", 4, "F32x4"), new Shape("Double", 2, "F64x2"),
      new Shape("Float", 8, "F32x8"), new Shape("Double", 4, "F64x4"),
      new Shape("Float", 16, "F32x16"), new Shape("Double", 8, "F64x8")
  };

  private static final String[] VERBS = {"index", "read", "write"};

  private record Row(String name, String verb, boolean asView, Shape shape) {
    String helper() {
      return verb + (asView ? "OffAddrAs" : "OffAddr");
    }

    String probe() {
      return verb + (asView ? "As_" : "_") + shape.vector();
    }
  }

  private static List<Row> catalogRows() {
    List<Row> out = new ArrayList<>();
    for (Shape shape : CATALOG) {
      for (String verb : VERBS) {
        out.add(new Row(verb + shape.vector() + "OffAddr#", verb, false, shape));
        out.add(new Row(
            verb + shape.element() + "OffAddrAs" + shape.vector() + "#", verb, true, shape));
      }
    }
    return out;
  }

  private static void catalogPins() {
    check("catalog-30-shapes", CATALOG.length == 30);
    List<Row> rows = catalogRows();
    check("catalog-180-rows", rows.size() == 180);
    Set<String> names = new HashSet<>();
    for (Row row : rows) {
      names.add(row.name());
    }
    check("catalog-180-exact-names", names.size() == 180);
    for (Shape shape : CATALOG) {
      int[] tiers = switch (shape.element()) {
        case "Int8", "Word8" -> new int[] {16, 32, 64};
        case "Int16", "Word16" -> new int[] {8, 16, 32};
        case "Int32", "Word32" -> new int[] {4, 8, 16};
        case "Int64", "Word64" -> new int[] {2, 4, 8};
        case "Float" -> new int[] {4, 8, 16};
        case "Double" -> new int[] {2, 4, 8};
        default -> throw new AssertionError("catalog element " + shape.element());
      };
      boolean tiered = false;
      for (int lanes : tiers) {
        tiered |= lanes == shape.lanes();
      }
      check("catalog-tier-" + shape.vector(), tiered);
    }
    long asRows = rows.stream().filter(Row::asView).count();
    check("catalog-90-as-view", asRows == 90);
    check("catalog-helper-cover-6",
        rows.stream().map(Row::helper).collect(java.util.stream.Collectors.toSet()).equals(
            Set.of("indexOffAddr", "readOffAddr", "writeOffAddr",
                "indexOffAddrAs", "readOffAddrAs", "writeOffAddrAs")));
  }

  private static void familyPins() {
    VecOffAddrFamily family = new VecOffAddrFamily();
    check("family-id-vecoffaddr", family.id().equals("vecoffaddr"));
    Map<String, Primops.Emitter> emitters = family.emitters();
    Set<String> names = new HashSet<>();
    for (Row row : catalogRows()) {
      names.add(row.name());
    }
    check("family-180-emitters", emitters.keySet().equals(names));
    check("family-no-null-emitter", emitters.values().stream().allMatch(e -> e != null));
    check("family-no-handlers", family.handlers().isEmpty());
    check("family-no-codegen-owned", family.codegenOwned().isEmpty());
    check("family-no-control-effects", family.controlEffects().isEmpty());
  }

  private static void pinRegisteredSpec(Row row, Primops.Spec spec, Primops.Emitter emitter) {
    Rep vec = row.shape().vec();
    boolean shapeOk = switch (row.verb()) {
      case "index" -> spec.arity() == 2 && spec.results() == 1
          && spec.argReps().equals(List.of(Rep.ADDR, Rep.INT))
          && spec.resultReps().equals(List.of(vec));
      case "read" -> spec.arity() == 3 && spec.results() == 2
          && spec.argReps().equals(List.of(Rep.ADDR, Rep.INT, Rep.VOID))
          && spec.resultReps().equals(List.of(Rep.VOID, vec));
      case "write" -> spec.arity() == 4 && spec.results() == 1
          && spec.argReps().equals(List.of(Rep.ADDR, Rep.INT, vec, Rep.VOID))
          && spec.resultReps().equals(List.of(Rep.VOID));
      default -> false;
    };
    check("registered-shape-" + row.name(), shapeOk);
    boolean write = row.verb().equals("write");
    check("registered-slots-" + row.name(),
        spec.argSlots() == (write ? 3 : 2) && spec.resultSlots() == (write ? 0 : 1));
    boolean refsOk = spec.argIsRef(0) && !spec.argIsRef(1)
        && (write ? spec.argIsRef(2) : spec.resultIsRef(row.verb().equals("read") ? 1 : 0));
    check("registered-physical-lanes-" + row.name(), refsOk);
    check("registered-emitter-identity-" + row.name(), spec.emitter() == emitter);
  }

  private static void registrationProbe() {
    Map<String, Primops.Emitter> emitters = new VecOffAddrFamily().emitters();
    List<Row> refused = new ArrayList<>();
    List<Row> registered = new ArrayList<>();
    for (Row row : catalogRows()) {
      if (Primops.supported(row.name())) {
        registered.add(row);
      } else {
        refused.add(row);
      }
    }
    if (!refused.isEmpty() && !registered.isEmpty()) {
      throw new AssertionError("partial vecoffaddr registration: " + registered.size()
          + " registered, " + refused.size() + " refused");
    }
    if (!refused.isEmpty()) {
      check("registration-refused-180", refused.size() == 180);
      for (Row row : refused) {
        try {
          Primops.spec(row.name());
        } catch (IllegalArgumentException expected) {
          check("registration-refusal-" + row.name(),
              ("unsupported primop " + row.name()).equals(expected.getMessage()));
          continue;
        }
        throw new AssertionError("registration-refusal-" + row.name() + ": expected refusal");
      }
      System.out.println("registration REFUSED 180/180"
          + " (vecoffaddr Spec/family registration pending, integrator-owned)");
      return;
    }
    check("registration-registered-180", registered.size() == 180);
    for (Row row : registered) {
      pinRegisteredSpec(row, Primops.spec(row.name()), emitters.get(row.name()));
    }
    System.out.println("registration REGISTERED 180/180");
  }

  /** Runs an action against a real (discarded) CodeBuilder. */
  private static void withCodeBuilder(java.util.function.Consumer<java.lang.classfile.CodeBuilder> use) {
    ClassFile.of().build(ClassDesc.of("VoaArityScratch"), clb -> {
      clb.withSuperclass(ClassDesc.of("java.lang.Object"));
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      clb.withMethodBody("scratch", MethodTypeDesc.of(CD_void),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
            use.accept(cb);
            cb.return_();
          });
    });
  }

  private static void arityRefusals() {
    Map<String, Primops.Emitter> emitters = new VecOffAddrFamily().emitters();
    record Case(String name, int args, int results) {}
    Case[] cases = {
        new Case("indexInt8X16OffAddr#", 3, 1),
        new Case("indexInt8X16OffAddr#", 2, 0),
        new Case("readInt8OffAddrAsInt8X16#", 1, 1),
        new Case("readFloatX4OffAddr#", 2, 2),
        new Case("writeInt8X16OffAddr#", 2, 0),
        new Case("writeInt8X16OffAddr#", 3, 1),
        new Case("writeWord8OffAddrAsWord8X64#", 4, 0),
        new Case("indexDoubleOffAddrAsDoubleX8#", 2, 3)
    };
    for (Case kase : cases) {
      Primops.Emitter emitter = emitters.get(kase.name());
      check("arity-known-" + kase.name(), emitter != null);
      int[] args = new int[kase.args()];
      int[] results = new int[kase.results()];
      for (int i = 0; i < args.length; i++) {
        args[i] = i;
      }
      for (int i = 0; i < results.length; i++) {
        results[i] = 100 + i;
      }
      try {
        withCodeBuilder(cb -> emitter.emit(cb, args, results));
      } catch (IllegalArgumentException expected) {
        check("arity-refused-" + kase.name() + "-" + kase.args() + "-" + kase.results(), true);
        continue;
      }
      throw new AssertionError(
          "arity-refused-" + kase.name() + "-" + kase.args() + "-" + kase.results());
    }
  }

  private static final String PROBE_CLASS = "VoaEmitProbe";

  private static byte[] buildProbe(Map<String, Primops.Emitter> emitters) {
    List<Row> rows = catalogRows();
    return ClassFile.of().build(ClassDesc.of(PROBE_CLASS), clb -> {
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_SUPER);
      clb.withSuperclass(CD_CODE);
      clb.withMethodBody("<init>", MethodTypeDesc.of(CD_void),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aload(0);
            cb.invokespecial(CD_CODE, "<init>", MethodTypeDesc.of(CD_void));
            cb.return_();
          });
      clb.withMethodBody("run",
          MethodTypeDesc.of(CD_int, CD_int, CD_FIBER),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.iconst_0();
            cb.ireturn();
          });
      clb.withMethodBody("info",
          MethodTypeDesc.of(CD_INFO, CD_int),
          ClassFile.ACC_PUBLIC, cb -> {
            cb.aconst_null();
            cb.areturn();
          });
      for (Row row : rows) {
        boolean write = row.verb().equals("write");
        if (write) {
          clb.withMethodBody(row.probe(),
              MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get(row.name()).emit(cb, new int[] {0, 1, 3}, new int[0]);
                cb.return_();
              });
        } else {
          clb.withMethodBody(row.probe(),
              MethodTypeDesc.of(CD_Object, CD_Object, CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get(row.name()).emit(cb, new int[] {0, 1}, new int[] {3});
                cb.aload(3);
                cb.areturn();
              });
        }
      }
    });
  }

  private static void loaderLeg(byte[] bytes) {
    try {
      Loader.check(PROBE_CLASS, PROBE_CLASS, bytes);
    } catch (Loader.Rejected bad) {
      String message = bad.getMessage();
      System.out.println("loader VoaEmitProbe: REJECTED: " + message);
      check("loader-refusal-is-offaddr-allowlist-only",
          message != null && message.contains("ghcjvm/rts/VecOffAddrOps")
              && message.contains("runtime allowlist"));
      System.out.println("loader VoaEmitProbe: REFUSED (integrator-owned Loader allowlist)");
      return;
    }
    check("loader-check-passes-post-integration", true);
    System.out.println("loader VoaEmitProbe: PASS (VecOffAddrOps allowlisted)");
  }

  private record MethodCalls(List<String> helperCalls, Set<String> kinds) {}

  private static Map<String, MethodCalls> scanProbe(byte[] bytes) {
    Map<String, MethodCalls> out = new HashMap<>();
    ClassModel model = ClassFile.of().parse(bytes);
    for (MethodModel method : model.methods()) {
      if (method.code().isEmpty()) {
        continue;
      }
      List<String> helpers = new ArrayList<>();
      Set<String> kinds = new HashSet<>();
      method.code().get().elementStream().forEach(element -> {
        if (element instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("ghcjvm/rts/VecOffAddrOps")) {
          helpers.add(invoke.method().name().stringValue());
        } else if (element instanceof FieldInstruction field
            && field.opcode() == java.lang.classfile.Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind")) {
          kinds.add(field.field().name().stringValue());
        }
      });
      out.put(method.methodName().stringValue(), new MethodCalls(helpers, kinds));
    }
    return out;
  }

  private static void scanPins(Map<String, MethodCalls> calls) {
    for (Row row : catalogRows()) {
      MethodCalls got = calls.get(row.probe());
      check("scan-" + row.probe(),
          got != null && got.helperCalls().equals(List.of(row.helper()))
              && got.kinds().equals(Set.of(row.shape().kind())));
    }
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(VecOffAddrEmitCheck.class.getClassLoader());
    }

    Class<?> define(String name, byte[] bytes) {
      return defineClass(name, bytes, 0, bytes.length);
    }
  }

  private static Object invoke(java.lang.reflect.Method method, Object... args) {
    try {
      return method.invoke(null, args);
    } catch (ReflectiveOperationException failure) {
      throw new AssertionError("probe " + method.getName() + " failed: " + failure.getCause(),
          failure);
    }
  }

  /** Full-64-bit odd-step walk: every lane exercises truncation/extension edges. */
  private static long walk(int lane) {
    return 0x123456789ABCDEF0L + (long) lane * 0x9E3779B97F4A7C15L;
  }

  /** Raw-bits float/double edge pattern, cycled across lanes. */
  private static long floatRaw(int lane, boolean dbl) {
    if (dbl) {
      return switch (lane % 4) {
        case 0 -> 0x7FF8000000000001L; // quiet NaN payload
        case 1 -> 0x8000000000000000L; // -0.0
        case 2 -> 0x7FF0000000000000L; // +inf
        default -> walk(lane);
      };
    }
    return switch (lane % 4) {
      case 0 -> 0x7FC00001L; // quiet NaN payload
      case 1 -> 0x80000000L; // -0.0
      case 2 -> 0x7F800000L; // +inf
      default -> walk(lane);
    };
  }

  private static long[] offaddrRaws(Shape shape, long salt) {
    boolean dbl = shape.element().equals("Double");
    boolean flt = shape.element().equals("Float");
    long[] out = new long[shape.lanes()];
    for (int i = 0; i < out.length; i++) {
      out[i] = (flt || dbl) ? floatRaw(i, dbl) ^ salt : walk(i) ^ salt;
    }
    return out;
  }

  private static void executeShape(Class<?> probe, Shape shape) throws Exception {
    VecCarrier.Kind kind = shape.carrierKind();
    int lanes = shape.lanes();
    String vector = shape.vector();
    // Three ordinary vectors plus slack; As indices N/2N address the same bytes.
    long segmentBytes = 3L * shape.vectorBytes() + 16;
    VecCarrier v0 = VecCarrier.of(kind, offaddrRaws(shape, 0L));
    VecCarrier v1 = VecCarrier.of(kind, offaddrRaws(shape, 0x5A5A5A5A5A5A5A5AL));
    VecCarrier v2 = VecCarrier.of(kind, offaddrRaws(shape, 0xA5A5A5A5A5A5A5A5L));
    try (NativeSegment seg = new NativeSegment(segmentBytes)) {
      Addr base = seg.addr(0);
      VecOffAddrOps.writeOffAddr(base, 0, v0, kind);
      VecOffAddrOps.writeOffAddr(base, 1, v1, kind);
      VecOffAddrOps.writeOffAddr(base, 2, v2, kind);
      // Ordinary index/read at vector scale.
      java.lang.reflect.Method index = probe.getMethod("index_" + vector, Object.class, long.class);
      java.lang.reflect.Method read = probe.getMethod("read_" + vector, Object.class, long.class);
      check("exec-index-" + vector, v1.equals(invoke(index, base, 1L)));
      check("exec-read-" + vector, v2.equals(invoke(read, base, 2L)));
      // F-P1: pure index issues the same load as stateful read.
      check("exec-fp1-" + vector,
          invoke(index, base, 0L).equals(invoke(read, base, 0L))
              && v0.equals(invoke(index, base, 0L)));
      // As view at scalar-element scale: As index N/2N hits bytes vec/2vec.
      java.lang.reflect.Method indexAs =
          probe.getMethod("indexAs_" + vector, Object.class, long.class);
      java.lang.reflect.Method readAs =
          probe.getMethod("readAs_" + vector, Object.class, long.class);
      check("exec-indexAs-" + vector, v1.equals(invoke(indexAs, base, (long) lanes)));
      check("exec-readAs-" + vector, v2.equals(invoke(readAs, base, (long) 2 * lanes)));
      check("exec-crossview-" + vector,
          invoke(index, base, 1L).equals(invoke(indexAs, base, (long) lanes)));
    }
    // Writes through the emitted probes, read back across views.
    try (NativeSegment seg = new NativeSegment(segmentBytes)) {
      Addr base = seg.addr(0);
      java.lang.reflect.Method write =
          probe.getMethod("write_" + vector, Object.class, long.class, Object.class);
      java.lang.reflect.Method writeAs =
          probe.getMethod("writeAs_" + vector, Object.class, long.class, Object.class);
      invoke(write, base, 1L, v1);
      check("exec-write-" + vector, v1.equals(VecOffAddrOps.readOffAddr(base, 1, kind)));
      check("exec-write-crossview-" + vector,
          v1.equals(VecOffAddrOps.readOffAddrAs(base, lanes, kind)));
      invoke(writeAs, base, (long) 2 * lanes, v2);
      check("exec-writeAs-" + vector, v2.equals(VecOffAddrOps.readOffAddr(base, 2, kind)));
      check("exec-writeAs-crossview-" + vector,
          v2.equals(VecOffAddrOps.readOffAddrAs(base, (long) 2 * lanes, kind)));
    }
  }

  private static void emission() throws Exception {
    Map<String, Primops.Emitter> emitters = new VecOffAddrFamily().emitters();
    byte[] bytes = buildProbe(emitters);
    check("probe-bytes-nonempty", bytes.length > 1000);
    ClassModel model = ClassFile.of().parse(bytes);
    check("probe-superclass-code",
        model.superclass().map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
    long methods = model.methods().stream()
        .filter(m -> !m.methodName().stringValue().startsWith("<")).count();
    check("probe-180-plus-2-methods", methods == 180 + 2);
    loaderLeg(bytes);
    scanPins(scanProbe(bytes));
    Class<?> probe = new ProbeLoader().define(PROBE_CLASS, bytes);
    for (Shape shape : CATALOG) {
      executeShape(probe, shape);
    }
  }

  private static void run() throws Exception {
    catalogPins();
    familyPins();
    registrationProbe();
    arityRefusals();
    emission();
    System.out.println("vec-offaddr-emit-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: VecOffAddrEmitCheck");
    }
    run();
  }
}
