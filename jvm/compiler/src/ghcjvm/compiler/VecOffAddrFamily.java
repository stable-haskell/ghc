// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * Six pinned OffAddr vector templates expanded to 180 exact external names.
 *
 * <p>The logical vector rep remains {@code vec:N:E}; its physical lane is one
 * reference (F-VEC-REF-001): helper calls take the vector operand as a
 * {@code VecCarrier} reference and return the vector result the same way,
 * with no ABI64 (wide-bank) dependency — at most three arg slots and one
 * result slot. The {@code Addr#} base is a reference lane checked to {@code
 * ghcjvm.rts.Addr}; the index is a word-lane {@code long}. State positions
 * remain in Specs, but are erased from emitter slot arrays. Each emitter
 * supplies its expected immutable carrier Kind to the runtime, including
 * stores, so a mismatched vector cannot mutate bytes. Floating lanes stay
 * raw bits; these emitters perform no numeric conversion.
 *
 * <p>Ordinary indices scale by the full vector width; {@code OffAddrAs}
 * indices scale by the matching scalar element width. The helper validates
 * the complete vector span. Pure {@code index*} emitters issue the same
 * load as the stateful {@code read*} (F-P1; effect difference is
 * sequencing-only). Emitter slot contracts (non-void positions): index
 * {@code (2,[R,W],[V])}, read {@code (2,[R,W],[V])}, write {@code
 * (3,[R,W,V],[])}. Intended Specs mirror the ByteArray row with an ADDR
 * base: index {@code (2,1)}, read {@code (3,2)}, write {@code (4,1)}; Spec
 * generation and registration are owned by integration.
 *
 * <p>This family introduces no ByteArray operation, control effect or park.
 * Vendor {@code CanFail}/{@code ReadWriteEffect} metadata is retained in
 * the pinned catalog. Template claims are integrator-owned; shared Spec
 * generation and registration are owned by integration. No native-vector
 * claim.
 */
public final class VecOffAddrFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared verb table and empty views. The builder
   * previously allocated a fresh {@code {"index", "read", "write"}} array
   * per shape (30 allocations at map build); the single {@code VERBS}
   * static removes all of them with identical iteration order. Empty
   * {@code handlers()}/{@code codegenOwned()}/{@code controlEffects()}
   * views are shared statics as well.
   */
  private static final String[] VERBS = {"index", "read", "write"};
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_OPS = ClassDesc.of("ghcjvm.rts.VecOffAddrOps");
  private static final MethodTypeDesc READ =
      MethodTypeDesc.of(CD_VEC, CD_ADDR, CD_long, CD_KIND);
  private static final MethodTypeDesc WRITE =
      MethodTypeDesc.of(CD_void, CD_ADDR, CD_long, CD_VEC, CD_KIND);

  private record Shape(String element, int lanes, String kind) {}

  // Pinned ALL_VECTOR_TYPES, preserving its element spelling and width tiers.
  private static final Shape[] SHAPES = {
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

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W194-12 VecOffAddr Emitter Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The emitters below index the physical slot arrays directly
   * (index/read: a[0..1]/r[0]; write: a[0..2]/no results), so a short
   * array used to surface as the JVM's own bounds refusal with no op
   * attribution, a null array as a raw NullPointerException, and a
   * negative slot value was silently emitted into the classfile far from
   * the offending primop site. The off-arity refusal is retained
   * byte-identical (pinned by PerfCodegenSimdVecB3Check arity legs, which
   * match the {@code vector OffAddr emitter physical slot arity}
   * fragment, and VecOffAddrEmitCheck arity legs, which require the
   * IllegalArgumentException type). Every row is additionally wrapped in
   * checked(op, wantArgs, wantResults) (the ArrayFamily precedent) with
   * the null gate ahead of the arity gate and the slot gate behind it
   * (precedence: null, arity, slots, emit): a null carrier/slots refuses
   * with the attributed null diagnostic (keeping the pinned fragment),
   * and a negative or past-limit (> 0xFFFF, JVMS max_locals is u2) slot
   * value with the op-attributed slot diagnostic. An exact-arity,
   * in-bounds call delegates unchanged; valid arities emit byte-identical
   * bodies. Each Shape fixes one pinned ALL_VECTOR_TYPES lane width;
   * checkLanes refuses a non-positive or past-64 width at map build, so
   * no unlisted width can reach emission. Runtime lane VALUE checks stay
   * in the RTS (VecOffAddrOps span/kind edges); each emitter pins its
   * exact entry target so the audit stays bound.
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      checkLanes(vector, shape.lanes());
      for (String verb : VERBS) {
        boolean write = verb.equals("write");
        String op = verb + vector + "OffAddr#";
        out.put(op, checked(op, write ? 3 : 2, write ? 0 : 1,
            emitter(verb + "OffAddr", shape.kind(), write)));
        String opAs = verb + shape.element() + "OffAddrAs" + vector + "#";
        out.put(opAs, checked(opAs, write ? 3 : 2, write ? 0 : 1,
            emitter(verb + "OffAddrAs", shape.kind(), write)));
      }
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builder. The hot emitter keeps only the two
   * length tests plus the throw; the {@code IllegalArgumentException}
   * construction lives here so every hot entry stays well under the 325 B
   * C2 inline budget. The message is byte-identical to the pre-slice
   * inline throw (pinned by the retained SIMD checks, which match the
   * fragment).
   */
  private static IllegalArgumentException refuseArity() {
    return new IllegalArgumentException("vector OffAddr emitter physical slot arity");
  }

  /**
   * B3 cold null-slot refusal: a null carrier or slot array is a malformed
   * emitter invocation, so it refuses with the attributed family text
   * instead of surfacing the JVM's own NullPointerException with no op
   * attribution. The message keeps the pinned {@code vector OffAddr
   * emitter physical slot arity} fragment so the arity-refusal pins keep
   * matching.
   */
  private static IllegalArgumentException refuseNullSlots(
      String op, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "vector OffAddr emitter physical slot arity (".concat(op).concat(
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
        "vector OffAddr emitter slot index out of bounds (".concat(op).concat("): ")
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
        "vector OffAddr emitter lane width out of bounds (".concat(op).concat(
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
          "vector OffAddr emitter body must not be null (".concat(op).concat(")"));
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

  private static Primops.Emitter emitter(String helper, String kind, boolean write) {
    return (cb, args, results) -> {
      cb.aload(args[0]);
      cb.checkcast(CD_ADDR);
      cb.lload(args[1]);
      if (write) {
        cb.aload(args[2]);
        cb.checkcast(CD_VEC);
      }
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.invokestatic(CD_OPS, helper, write ? WRITE : READ);
      if (!write) {
        cb.astore(results[0]);
      }
    };
  }

  @Override public String id() { return "vecoffaddr"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
