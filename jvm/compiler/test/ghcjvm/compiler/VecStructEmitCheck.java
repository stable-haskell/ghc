// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Loader;
import ghcjvm.rts.VecCarrier;
import ghcjvm.rts.VecStructOps;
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
 * The {@code vecstruct} family emit/verify/acceptance check: frozen
 * broadcast/pack/unpack/insert/shuffle contracts over the 30 pinned vector
 * shapes (150 concrete names), direct-family injection of every emitter
 * into a synthetic {@code Code} probe class, production-gate {@link
 * Loader#check} pins, per-method helper-call scans, and executed
 * behavioral acceptance of every probe.
 *
 * <p>No bytecode is built by hand here: every probe method body is produced
 * by the family emitter under test, fetched from {@link
 * VecStructFamily#emitters()} without touching the {@link Primops}
 * registry (direct-family injection). The probe class extends {@code
 * ghcjvm.rts.Code} so the real {@link Loader#check} runs its full gate
 * (parse, superclass, resolver-aware verify, clinit, allowlist). Oracle
 * for wiring is the direct helper call ({@link VecStructOps} semantics
 * stay pinned by the RTS helper checks); ten hand-computed canonical
 * spot values additionally pin scalar-edge behavior independently.
 *
 * <p>REFUSE, not skip: the registration probe asserts over all 150 names.
 * Pre-integration every name must refuse through {@link Primops#spec}
 * with the exact unsupported diagnostic; post-integration every Spec is
 * pinned (arity, results, exact vec reps, exact scalar reps per
 * element with Int# indices, slot counts, emitter identity). Partial
 * registration fails loudly.
 * The {@link Loader#check} leg likewise pins the exact allowlist refusal
 * pre-integration ({@code ghcjvm/rts/VecStructOps} is integrator-owned)
 * and passes post-integration; a bytecode verification failure fails
 * here either way. Nothing is skipped in any wiring state.
 *
 * <p>64-wide scope (explicit): emitter-level unpack/pack/shuffle execute
 * here for all widths including N=64 (plain JVM locals, no Haskell
 * banks); Haskell-level 64-result transport and 64-bank entry wiring
 * remain the integrator-owned 64 seam.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <rts>:<compiler>:<compiler-test> ghcjvm.compiler.VecStructEmitCheck}
 * from the repository root.
 */
public final class VecStructEmitCheck {
  private VecStructEmitCheck() {}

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

  private static final String[] VERBS = {"broadcast", "pack", "unpack", "insert", "shuffle"};

  private static Set<String> catalogNames() {
    Set<String> out = new HashSet<>();
    for (Shape shape : CATALOG) {
      for (String verb : VERBS) {
        out.add(verb + shape.vector() + "#");
      }
    }
    return out;
  }

  private static void catalogPins() {
    check("catalog-30-shapes", CATALOG.length == 30);
    Set<String> names = catalogNames();
    check("catalog-150-exact-names", names.size() == 150);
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
      check("catalog-kind-" + shape.vector(),
          shape.carrierKind().lanes == shape.lanes());
    }
    long floats = names.stream()
        .filter(name -> name.contains("Float") || name.contains("Double")).count();
    check("catalog-30-float-names", floats == 30);
    check("catalog-kind-cover-30",
        Arrays.stream(CATALOG).map(Shape::kind).collect(java.util.stream.Collectors.toSet())
            .size() == 30);
  }

  private static void familyPins() {
    VecStructFamily family = new VecStructFamily();
    check("family-id-vecstruct", family.id().equals("vecstruct"));
    Map<String, Primops.Emitter> emitters = family.emitters();
    check("family-150-emitters", emitters.keySet().equals(catalogNames()));
    check("family-no-null-emitter", emitters.values().stream().allMatch(e -> e != null));
    check("family-no-handlers", family.handlers().isEmpty());
    check("family-no-codegen-owned", family.codegenOwned().isEmpty());
    check("family-no-control-effects", family.controlEffects().isEmpty());
  }

  /**
   * Exact scalar Rep per element, from the GHC primop signatures as used by
   * {@code VecStructSlice}: element lanes carry the matching narrow scalar
   * (Int8#/Word8#/Float#/Double# etc.), index lanes carry {@code Int#}.
   */
  private static Rep scalarRep(Shape shape) {
    return switch (shape.element()) {
      case "Int8" -> Rep.INT8;
      case "Int16" -> Rep.INT16;
      case "Int32" -> Rep.INT32;
      case "Int64" -> Rep.INT64;
      case "Word8" -> Rep.WORD8;
      case "Word16" -> Rep.WORD16;
      case "Word32" -> Rep.WORD32;
      case "Word64" -> Rep.WORD64;
      case "Float" -> Rep.FLOAT;
      case "Double" -> Rep.DOUBLE;
      default -> throw new AssertionError("scalar element " + shape.element());
    };
  }

  private static void pinRegisteredSpec(
      String name, String verb, Shape shape, Primops.Spec spec, Primops.Emitter emitter) {
    Rep vec = shape.vec();
    Rep scalar = scalarRep(shape);
    int lanes = shape.lanes();
    List<Rep> scalars = java.util.Collections.nCopies(lanes, scalar);
    List<Rep> indices = java.util.Collections.nCopies(lanes, Rep.INT);
    boolean shapeOk = switch (verb) {
      case "broadcast" -> spec.arity() == 1 && spec.results() == 1
          && spec.argReps().equals(List.of(scalar))
          && spec.resultReps().equals(List.of(vec));
      case "pack" -> spec.arity() == lanes && spec.results() == 1
          && spec.argReps().equals(scalars)
          && spec.resultReps().equals(List.of(vec));
      case "unpack" -> spec.arity() == 1 && spec.results() == lanes
          && spec.argReps().equals(List.of(vec))
          && spec.resultReps().equals(scalars);
      case "insert" -> spec.arity() == 3 && spec.results() == 1
          && spec.argReps().equals(List.of(vec, scalar, Rep.INT))
          && spec.resultReps().equals(List.of(vec));
      case "shuffle" -> spec.arity() == 2 + lanes && spec.results() == 1
          && spec.argReps().size() == 2 + lanes
          && spec.argReps().get(0).equals(vec) && spec.argReps().get(1).equals(vec)
          && spec.argReps().subList(2, 2 + lanes).equals(indices)
          && spec.resultReps().equals(List.of(vec));
      default -> false;
    };
    check("registered-shape-" + name, shapeOk);
    int argSlots = switch (verb) {
      case "broadcast" -> 1;
      case "pack" -> lanes;
      case "unpack" -> 1;
      case "insert" -> 3;
      case "shuffle" -> 2 + lanes;
      default -> -1;
    };
    int resultSlots = verb.equals("unpack") ? lanes : 1;
    check("registered-slots-" + name,
        spec.argSlots() == argSlots && spec.resultSlots() == resultSlots);
    boolean refsOk = switch (verb) {
      case "broadcast" -> !spec.argIsRef(0) && spec.resultIsRef(0);
      case "pack" -> {
        boolean all = spec.resultIsRef(0);
        for (int i = 0; i < lanes; i++) {
          all &= !spec.argIsRef(i);
        }
        yield all;
      }
      case "unpack" -> {
        boolean all = spec.argIsRef(0);
        for (int i = 0; i < lanes; i++) {
          all &= !spec.resultIsRef(i);
        }
        yield all;
      }
      case "insert" -> spec.argIsRef(0) && !spec.argIsRef(1) && !spec.argIsRef(2)
          && spec.resultIsRef(0);
      case "shuffle" -> {
        boolean all = spec.argIsRef(0) && spec.argIsRef(1) && spec.resultIsRef(0);
        for (int i = 0; i < lanes; i++) {
          all &= !spec.argIsRef(2 + i);
        }
        yield all;
      }
      default -> false;
    };
    check("registered-vec-physical-reference-" + name, refsOk);
    check("registered-emitter-identity-" + name, spec.emitter() == emitter);
  }

  private static void registrationProbe() {
    Map<String, Primops.Emitter> emitters = new VecStructFamily().emitters();
    List<String> refused = new ArrayList<>();
    List<String> registered = new ArrayList<>();
    for (String name : catalogNames()) {
      if (Primops.supported(name)) {
        registered.add(name);
      } else {
        refused.add(name);
      }
    }
    if (!refused.isEmpty() && !registered.isEmpty()) {
      throw new AssertionError("partial vecstruct registration: " + registered.size()
          + " registered, " + refused.size() + " refused");
    }
    if (!refused.isEmpty()) {
      check("registration-refused-150", refused.size() == 150);
      for (String name : refused) {
        try {
          Primops.spec(name);
        } catch (IllegalArgumentException expected) {
          check("registration-refusal-" + name,
              ("unsupported primop " + name).equals(expected.getMessage()));
          continue;
        }
        throw new AssertionError("registration-refusal-" + name + ": expected refusal");
      }
      System.out.println("registration REFUSED 150/150"
          + " (vecstruct Spec/family registration pending, integrator-owned)");
      return;
    }
    check("registration-registered-150", registered.size() == 150);
    for (Shape shape : CATALOG) {
      for (String verb : VERBS) {
        String name = verb + shape.vector() + "#";
        pinRegisteredSpec(name, verb, shape, Primops.spec(name), emitters.get(name));
      }
    }
    System.out.println("registration REGISTERED 150/150");
  }

  /** Runs an action against a real (discarded) CodeBuilder. */
  private static void withCodeBuilder(java.util.function.Consumer<java.lang.classfile.CodeBuilder> use) {
    ClassFile.of().build(ClassDesc.of("VsArityScratch"), clb -> {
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
    Map<String, Primops.Emitter> emitters = new VecStructFamily().emitters();
    record Case(String name, int args, int results) {}
    List<Case> cases = new ArrayList<>();
    cases.add(new Case("broadcastInt8X16#", 2, 1));
    cases.add(new Case("broadcastInt8X16#", 1, 2));
    cases.add(new Case("packInt8X16#", 15, 1));
    cases.add(new Case("packInt8X16#", 17, 1));
    cases.add(new Case("packInt8X64#", 63, 1));
    cases.add(new Case("unpackInt8X16#", 1, 15));
    cases.add(new Case("unpackWord8X64#", 1, 63));
    cases.add(new Case("unpackDoubleX2#", 2, 2));
    cases.add(new Case("insertFloatX4#", 2, 1));
    cases.add(new Case("insertFloatX4#", 4, 1));
    cases.add(new Case("shuffleInt32X4#", 2, 1));
    cases.add(new Case("shuffleInt32X4#", 7, 1));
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

  // Probe methods: b_<V> broadcast, p_<V> pack, u_<V> unpack, i_<V> insert,
  // s_<V> shuffle. Bodies are injected family emitters; epilogues are test
  // transport only.
  private static final String PROBE_CLASS = "VsEmitProbe";

  private static byte[] buildProbe(Map<String, Primops.Emitter> emitters) {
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
      for (Shape shape : CATALOG) {
        int lanes = shape.lanes();
        String vector = shape.vector();
        // broadcast: (long) -> Object
        {
          ClassDesc[] params = {CD_long};
          clb.withMethodBody("b_" + vector,
              MethodTypeDesc.of(CD_Object, params),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get("broadcast" + vector + "#").emit(cb, new int[] {0}, new int[] {2});
                cb.aload(2);
                cb.areturn();
              });
        }
        // pack: (long x N) -> Object
        {
          ClassDesc[] params = new ClassDesc[lanes];
          Arrays.fill(params, CD_long);
          int[] args = new int[lanes];
          for (int i = 0; i < lanes; i++) {
            args[i] = 2 * i;
          }
          clb.withMethodBody("p_" + vector,
              MethodTypeDesc.of(CD_Object, params),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get("pack" + vector + "#").emit(cb, args, new int[] {2 * lanes});
                cb.aload(2 * lanes);
                cb.areturn();
              });
        }
        // unpack: (Object) -> long[] (long results take two slots each)
        {
          int[] results = new int[lanes];
          for (int i = 0; i < lanes; i++) {
            results[i] = 1 + 2 * i;
          }
          clb.withMethodBody("u_" + vector,
              MethodTypeDesc.of(CD_long.arrayType(), CD_Object),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get("unpack" + vector + "#").emit(cb, new int[] {0}, results);
                cb.ldc(lanes);
                cb.newarray(java.lang.classfile.TypeKind.LONG);
                for (int i = 0; i < lanes; i++) {
                  cb.dup();
                  cb.ldc(i);
                  cb.lload(results[i]);
                  cb.lastore();
                }
                cb.areturn();
              });
        }
        // insert: (Object, long, long) -> Object
        clb.withMethodBody("i_" + vector,
            MethodTypeDesc.of(CD_Object, CD_Object, CD_long, CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitters.get("insert" + vector + "#").emit(cb, new int[] {0, 1, 3}, new int[] {5});
              cb.aload(5);
              cb.areturn();
            });
        // shuffle: (Object, Object, long x N) -> Object
        {
          ClassDesc[] params = new ClassDesc[2 + lanes];
          params[0] = CD_Object;
          params[1] = CD_Object;
          Arrays.fill(params, 2, params.length, CD_long);
          int[] args = new int[2 + lanes];
          args[0] = 0;
          args[1] = 1;
          for (int i = 0; i < lanes; i++) {
            args[2 + i] = 2 + 2 * i;
          }
          clb.withMethodBody("s_" + vector,
              MethodTypeDesc.of(CD_Object, params),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitters.get("shuffle" + vector + "#")
                    .emit(cb, args, new int[] {2 + 2 * lanes});
                cb.aload(2 + 2 * lanes);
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
      System.out.println("loader VsEmitProbe: REJECTED: " + message);
      check("loader-refusal-is-struct-allowlist-only",
          message != null && message.contains("ghcjvm/rts/VecStructOps")
              && message.contains("runtime allowlist"));
      System.out.println("loader VsEmitProbe: REFUSED (integrator-owned Loader allowlist)");
      return;
    }
    check("loader-check-passes-post-integration", true);
    System.out.println("loader VsEmitProbe: PASS (VecStructOps allowlisted)");
  }

  private record MethodCalls(List<String> helperCalls, Set<String> kinds, long exactInts) {}

  private static Map<String, MethodCalls> scanProbe(byte[] bytes) {
    Map<String, MethodCalls> out = new HashMap<>();
    ClassModel model = ClassFile.of().parse(bytes);
    for (MethodModel method : model.methods()) {
      if (method.code().isEmpty()) {
        continue;
      }
      List<String> helpers = new ArrayList<>();
      Set<String> kinds = new HashSet<>();
      long[] exactInts = {0};
      method.code().get().elementStream().forEach(element -> {
        if (element instanceof InvokeInstruction invoke) {
          String owner = invoke.method().owner().asInternalName();
          if (owner.equals("ghcjvm/rts/VecStructOps")) {
            helpers.add(invoke.method().name().stringValue());
          }
          if (owner.equals("java/lang/Math")
              && invoke.method().name().stringValue().equals("toIntExact")) {
            exactInts[0]++;
          }
        } else if (element instanceof FieldInstruction field
            && field.opcode() == java.lang.classfile.Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind")) {
          kinds.add(field.field().name().stringValue());
        }
      });
      out.put(method.methodName().stringValue(), new MethodCalls(helpers, kinds, exactInts[0]));
    }
    return out;
  }

  private static void scanPins(Map<String, MethodCalls> calls) {
    for (Shape shape : CATALOG) {
      String vector = shape.vector();
      int lanes = shape.lanes();
      MethodCalls b = calls.get("b_" + vector);
      check("scan-broadcast-" + vector,
          b.helperCalls().equals(List.of("broadcast")) && b.kinds().equals(Set.of(shape.kind())));
      MethodCalls p = calls.get("p_" + vector);
      check("scan-pack-" + vector,
          p.helperCalls().equals(List.of("pack")) && p.kinds().equals(Set.of(shape.kind())));
      MethodCalls u = calls.get("u_" + vector);
      check("scan-unpack-" + vector,
          u.helperCalls().size() == lanes
              && u.helperCalls().stream().allMatch("lane"::equals)
              && u.kinds().equals(Set.of(shape.kind())));
      MethodCalls i = calls.get("i_" + vector);
      check("scan-insert-" + vector,
          i.helperCalls().equals(List.of("insert"))
              && i.kinds().equals(Set.of(shape.kind())) && i.exactInts() == 1);
      MethodCalls s = calls.get("s_" + vector);
      check("scan-shuffle-" + vector,
          s.helperCalls().equals(List.of("shuffle"))
              && s.kinds().equals(Set.of(shape.kind())) && s.exactInts() == lanes);
    }
  }

  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(VecStructEmitCheck.class.getClassLoader());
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

  private static long[] walkLanes(int lanes) {
    long[] out = new long[lanes];
    for (int i = 0; i < lanes; i++) {
      out[i] = walk(i);
    }
    return out;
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

  private static long[] structRaws(Shape shape) {
    boolean dbl = shape.element().equals("Double");
    boolean flt = shape.element().equals("Float");
    long[] out = new long[shape.lanes()];
    for (int i = 0; i < out.length; i++) {
      out[i] = (flt || dbl) ? floatRaw(i, dbl) : walk(i);
    }
    return out;
  }

  private static void executeProbes(Class<?> probe) throws Exception {
    for (Shape shape : CATALOG) {
      VecCarrier.Kind kind = shape.carrierKind();
      String vector = shape.vector();
      int lanes = shape.lanes();
      long[] raws = structRaws(shape);
      // broadcast
      {
        java.lang.reflect.Method m = probe.getMethod("b_" + vector, long.class);
        Object got = invoke(m, raws[0]);
        check("exec-broadcast-" + vector,
            VecStructOps.broadcast(kind, raws[0]).equals(got));
      }
      // pack
      {
        Class<?>[] params = new Class<?>[lanes];
        Arrays.fill(params, long.class);
        java.lang.reflect.Method m = probe.getMethod("p_" + vector, params);
        Object[] args = new Object[lanes];
        for (int i = 0; i < lanes; i++) {
          args[i] = raws[i];
        }
        Object got = invoke(m, args);
        check("exec-pack-" + vector, VecStructOps.pack(kind, raws).equals(got));
      }
      // unpack (emitter-level execution for every width including N=64)
      {
        java.lang.reflect.Method m = probe.getMethod("u_" + vector, Object.class);
        VecCarrier carrier = VecCarrier.of(kind, raws);
        long[] got = (long[]) invoke(m, (Object) carrier);
        long[] want = new long[lanes];
        for (int i = 0; i < lanes; i++) {
          want[i] = VecStructOps.lane(kind, carrier, i);
        }
        check("exec-unpack-" + vector, Arrays.equals(want, got));
      }
      // insert
      {
        java.lang.reflect.Method m =
            probe.getMethod("i_" + vector, Object.class, long.class, long.class);
        VecCarrier carrier = VecCarrier.of(kind, raws);
        int index = Math.min(3, lanes - 1);
        Object got = invoke(m, carrier, raws[1], (long) index);
        check("exec-insert-" + vector,
            VecStructOps.insert(kind, carrier, raws[1], index).equals(got));
      }
      // shuffle with the fixture mask (2i+1) mod 2N
      {
        Class<?>[] params = new Class<?>[2 + lanes];
        params[0] = Object.class;
        params[1] = Object.class;
        Arrays.fill(params, 2, params.length, long.class);
        java.lang.reflect.Method m = probe.getMethod("s_" + vector, params);
        VecCarrier x = VecCarrier.of(kind, raws);
        long[] rawsB = structRaws(shape);
        for (int i = 0; i < rawsB.length; i++) {
          rawsB[i] = ~rawsB[i];
        }
        VecCarrier y = VecCarrier.of(kind, rawsB);
        int[] mask = new int[lanes];
        Object[] args = new Object[2 + lanes];
        args[0] = x;
        args[1] = y;
        for (int i = 0; i < lanes; i++) {
          mask[i] = (2 * i + 1) % (2 * lanes);
          args[2 + i] = (long) mask[i];
        }
        Object got = invoke(m, args);
        check("exec-shuffle-" + vector, VecStructOps.shuffle(kind, x, y, mask).equals(got));
      }
    }
  }

  /** Hand-computed canonical scalar edges through the emitted broadcast probes. */
  private static void canonicalSpots(Class<?> probe) throws Exception {
    record Spot(String vector, long raw, long lane) {}
    Spot[] spots = {
        new Spot("Int8X16", 0xFFFFFFFFFFFFFF80L, -128L),
        new Spot("Int16X8", 0xFFFFFFFFFFFF8000L, -32768L),
        new Spot("Int32X4", 0xFFFFFFFF80000000L, -2147483648L),
        new Spot("Int64X2", 0x8000000000000000L, 0x8000000000000000L),
        new Spot("Word8X16", 0xFFFFFFFFFFFFFF80L, 128L),
        new Spot("Word16X8", 0xFFFFFFFFFFFF8000L, 32768L),
        new Spot("Word32X4", 0xFFFFFFFF80000000L, 2147483648L),
        new Spot("Word64X2", 0x8000000000000000L, 0x8000000000000000L),
        new Spot("FloatX4", 0x1FFC00001L, 0xFFC00001L & 0xFFFF_FFFFL),
        new Spot("DoubleX8", 0x8000000000000000L, 0x8000000000000000L)
    };
    for (Spot spot : spots) {
      java.lang.reflect.Method m = probe.getMethod("b_" + spot.vector(), long.class);
      VecCarrier got = (VecCarrier) invoke(m, spot.raw());
      boolean every = true;
      for (int i = 0; i < got.laneCount(); i++) {
        every &= got.lane(i) == spot.lane();
      }
      check("spot-broadcast-" + spot.vector(), every);
    }
  }

  private static void emission() throws Exception {
    Map<String, Primops.Emitter> emitters = new VecStructFamily().emitters();
    byte[] bytes = buildProbe(emitters);
    check("probe-bytes-nonempty", bytes.length > 1000);
    ClassModel model = ClassFile.of().parse(bytes);
    check("probe-superclass-code",
        model.superclass().map(s -> s.asInternalName().equals("ghcjvm/rts/Code")).orElse(false));
    long methods = model.methods().stream()
        .filter(m -> !m.methodName().stringValue().startsWith("<")).count();
    check("probe-150-plus-2-methods", methods == 150 + 2);
    loaderLeg(bytes);
    scanPins(scanProbe(bytes));
    Class<?> probe = new ProbeLoader().define(PROBE_CLASS, bytes);
    executeProbes(probe);
    canonicalSpots(probe);
  }

  private static void run() throws Exception {
    catalogPins();
    familyPins();
    registrationProbe();
    arityRefusals();
    emission();
    System.out.println("vec-struct-emit-checks " + checks);
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: VecStructEmitCheck");
    }
    run();
  }
}
