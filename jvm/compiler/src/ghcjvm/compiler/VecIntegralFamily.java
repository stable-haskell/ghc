// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * Two pinned integral-vector templates expanded to 48 exact external names.
 *
 * <p>The logical vector rep remains {@code vec:N:E}; its physical lane is one
 * object reference per vector operand and result (F-VEC-REF-001). Each
 * emitter supplies its expected immutable carrier Kind to the runtime, so a
 * mismatched vector cannot reach lane division. The helper validates both
 * operands against that Kind, scans every divisor lane for zero before
 * constructing any result, and returns a fresh carrier; see {@code
 * ghcjvm.rts.VecIntegralOps} for the frozen edge order.
 *
 * <p>Specs per the integral-division seam memo: {@code (2,1,[V,V],[V])} with
 * exact count and element on every rep and no State#/VOID position. Emitter
 * slot lanes are {@code (Object,Object)->Object}. This family introduces no
 * Handler, control effect, park, RTS safe point, or ENTER: one bounded
 * synchronous helper call per emission. Vendor {@code CanFail}/{@code
 * div_like} metadata is retained in the pinned catalog. Template claims are
 * in {@code primops/families/vecintegral.json}; shared Spec generation and
 * registration are owned by integration.
 */
public final class VecIntegralFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared empty views. {@code handlers()},
   * {@code codegenOwned()}, and {@code controlEffects()} return one
   * shared static each instead of a fresh {@code Map.of()}/{@code
   * Set.of()} factory call per query; the hot quot/rem emitters keep
   * their exact zero-narrowing shape.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.VecIntegralOps");
  private static final MethodTypeDesc DIVREM =
      MethodTypeDesc.of(CD_VEC, CD_KIND, CD_Object, CD_Object);

  private record Shape(String element, int lanes, String kind) {}

  // Pinned INT_VECTOR_TYPES, preserving its element spelling and width tiers.
  private static final Shape[] SHAPES = {
      new Shape("Int8", 16, "I8x16"), new Shape("Int8", 32, "I8x32"),
      new Shape("Int8", 64, "I8x64"), new Shape("Int16", 8, "I16x8"),
      new Shape("Int16", 16, "I16x16"), new Shape("Int16", 32, "I16x32"),
      new Shape("Int32", 4, "I32x4"), new Shape("Int32", 8, "I32x8"),
      new Shape("Int32", 16, "I32x16"), new Shape("Int64", 2, "I64x2"),
      new Shape("Int64", 4, "I64x4"), new Shape("Int64", 8, "I64x8"),
      new Shape("Word8", 16, "W8x16"), new Shape("Word8", 32, "W8x32"),
      new Shape("Word8", 64, "W8x64"), new Shape("Word16", 8, "W16x8"),
      new Shape("Word16", 16, "W16x16"), new Shape("Word16", 32, "W16x32"),
      new Shape("Word32", 4, "W32x4"), new Shape("Word32", 8, "W32x8"),
      new Shape("Word32", 16, "W32x16"), new Shape("Word64", 2, "W64x2"),
      new Shape("Word64", 4, "W64x4"), new Shape("Word64", 8, "W64x8")
  };

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W194-12 VecIntegral Emitter Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly
   * (a[0..1]/r[0]), so a short array used to surface as the JVM's own
   * bounds refusal with no op attribution, a null array as a raw
   * NullPointerException, and a negative slot value was silently emitted
   * into the classfile far from the offending primop site. The off-arity
   * refusal is retained byte-identical (pinned by
   * PerfCodegenSimdVecB3Check arity legs, which match the {@code vector
   * integral emitter physical slot arity} fragment). Every row is
   * additionally wrapped in checked(op, 2, 1) (the ArrayFamily precedent)
   * with the null gate ahead of the arity gate and the slot gate behind
   * it (precedence: null, arity, slots, emit): a null carrier/slots
   * refuses with the attributed null diagnostic (keeping the pinned
   * fragment), and a negative or past-limit (> 0xFFFF, JVMS max_locals
   * is u2) slot value with the op-attributed slot diagnostic. An
   * exact-arity, in-bounds call delegates unchanged; valid arities emit
   * byte-identical bodies. Each Shape fixes one pinned INT_VECTOR_TYPES
   * lane width; checkLanes refuses a non-positive or past-64 width at
   * map build, so no unlisted width can reach emission. The B3-SIMD
   * zero-narrowing shape is unchanged (DIVREM takes {@code
   * (Kind, Object, Object)}; kind/null validation stays the helper's
   * frozen edge order). Runtime lane VALUE checks stay in the RTS
   * (VecIntegralOps exact-kind IAE then zero-divisor scan); each emitter
   * pins its exact entry target so the audit stays bound.
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      checkLanes(vector, shape.lanes());
      out.put("quot" + vector + "#",
          checked("quot" + vector + "#", 2, 1, emitter("quot", shape.kind())));
      out.put("rem" + vector + "#",
          checked("rem" + vector + "#", 2, 1, emitter("rem", shape.kind())));
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builder. The hot emitter keeps only the
   * length tests plus the throw; the {@code IllegalArgumentException}
   * construction lives here so every hot entry stays well under the
   * 325 B C2 inline budget. The message is byte-identical to the
   * pre-slice inline throw (pinned by the retained SIMD checks, which
   * match the fragment).
   */
  private static IllegalArgumentException refuseArity() {
    return new IllegalArgumentException("vector integral emitter physical slot arity");
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the pinned {@code vector integral
   * emitter physical slot arity} fragment so the arity-refusal pins keep
   * matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "vector integral emitter physical slot arity (".concat(op).concat(
            "): saw null carrier or slots, want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site. The upper method-frame bound stays the
   * verifier's domain (plain emitters carry no frame).
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "vector integral emitter slot index out of bounds (".concat(op).concat("): ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] a, int[] r) {
    for (int i = 0; i < a.length; i++) {
      if (a[i] < 0 || a[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, a[i]);
      }
    }
    for (int i = 0; i < r.length; i++) {
      if (r[i] < 0 || r[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, r[i]);
      }
    }
  }

  /** Largest pinned vector width (ALL_VECTOR_TYPES tops out at 64 lanes). */
  private static final int MAX_LANES = 64;

  /**
   * B3 cold lane-width refusal builder: a non-positive or past-maximum
   * lane count names no pinned vector shape, so it refuses with the shape
   * and the saw value instead of emitting for an unlisted width.
   */
  private static IllegalArgumentException refuseLanes(String op, int lanes) {
    return new IllegalArgumentException(
        "vector integral emitter lane width out of bounds (".concat(op).concat(
            "): saw ").concat(Integer.toString(lanes)).concat(", want [1, 64]"));
  }

  /**
   * Lane-width gate: every shape must name a pinned positive vector
   * width. Runs at map build, so a corrupt shape table fails closed at
   * class-load instead of reaching emission. Package-visible for the
   * edge-case triad probe.
   */
  static void checkLanes(String op, int lanes) {
    if (lanes < 1 || lanes > MAX_LANES) {
      throw refuseLanes(op, lanes);
    }
  }

  /** Arity guard: fail closed on malformed slots, delegate unchanged otherwise. */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    if (body == null) {
      throw new IllegalArgumentException(
          "vector integral emitter body must not be null (".concat(op).concat(")"));
    }
    return (cb, a, r) -> {
      if (cb == null || a == null || r == null) {
        throw refuseNullSlots(op, wantArgs, wantResults);
      }
      if (a.length != wantArgs || r.length != wantResults) {
        throw refuseArity();
      }
      checkSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  private static Primops.Emitter emitter(String helper, String kind) {
    return (cb, args, results) -> {
      // B3-SIMD: no emitted checkcast. DIVREM takes (Kind, Object, Object),
      // so the verifier needs no narrowing here; kind/null validation is the
      // helper's frozen edge order (VecIntegralOps.requireCarrier, left
      // before right, exact-kind IAE then zero-divisor scan). The two
      // checkcasts this replaces were pure double checks: the accept set is
      // unchanged and every refusal still refuses in the same order, now
      // surfacing as the helper's documented IAE instead of an emitted CCE.
      // Two fewer bytecodes and runtime checks per quot/rem emission.
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.aload(args[0]);
      cb.aload(args[1]);
      cb.invokestatic(CD_OPS, helper, DIVREM);
      cb.astore(results[0]);
    };
  }

  @Override public String id() { return "vecintegral"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
