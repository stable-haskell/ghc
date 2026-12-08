// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Six pinned vector templates expanded to 84 exact external names.
 *
 * <p>Fused half (24 names): {@code VecFMAdd}/{@code VecFMSub}/{@code
 * VecFNMAdd}/{@code VecFNMSub} over pinned {@code FLOAT_VECTOR_TYPES}
 * ({@code FloatX4/X8/X16}, {@code DoubleX2/X4/X8}). Min/max half (60
 * names): {@code VecMinOp}/{@code VecMaxOp} over pinned {@code
 * ALL_VECTOR_TYPES} (all 30 shapes). Template attribution is distinct
 * per the FMA memo correction (Goal 0024 FMAMINMAX pointer): fused
 * names claim only the four {@code VecFM*} templates and min/max names
 * only the two {@code VecMinOp}/{@code VecMaxOp} templates; see {@code
 * primops/families/vecfmaminmax.json}.
 *
 * <p>The logical vector rep remains {@code vec:N:E}; its physical lane
 * is one reference (F-VEC-REF-001). Each emitter supplies its expected
 * immutable carrier Kind plus the fixed fused-op enum or min/max flag
 * to the runtime, so a mismatched vector is rejected before any lane
 * is read. Every operation is pure with no State#/VOID slots: fused
 * Specs are {@code (3,1,[V,V,V],[V])} and min/max Specs are {@code
 * (2,1,[V,V],[V])}. This family introduces no Addr operation, control
 * effect or park. Shared Spec generation and registration are owned by
 * integration.
 */
public final class VecFmaMinMaxFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared empty views. {@code handlers()},
   * {@code codegenOwned()}, and {@code controlEffects()} return one
   * shared static each instead of a fresh {@code Map.of()}/{@code
   * Set.of()} factory call per query; the returned empty views are
   * equal and the hot fused/min-max emitters are untouched.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();

  private static final ClassDesc CD_VEC = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final ClassDesc CD_FMAOPS = ClassDesc.of("ghcjvm.rts.VecFmaOps");
  private static final ClassDesc CD_FMAOP = ClassDesc.of("ghcjvm.rts.VecFmaOps$FmaOp");
  private static final ClassDesc CD_MMOPS = ClassDesc.of("ghcjvm.rts.VecMinMaxOps");
  private static final MethodTypeDesc FMA = MethodTypeDesc.of(CD_VEC,
      CD_KIND, CD_FMAOP, CD_Object, CD_Object, CD_Object);
  private static final MethodTypeDesc MINMAX = MethodTypeDesc.of(CD_VEC,
      CD_KIND, CD_boolean, CD_Object, CD_Object);

  private record Shape(String element, int lanes, String kind) {}

  // Pinned ALL_VECTOR_TYPES, preserving its element spelling and width tiers.
  // The fused half uses only the trailing six float shapes (FLOAT_VECTOR_TYPES).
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

  private static final String[] FUSED_VERBS = {"fmadd", "fmsub", "fnmadd", "fnmsub"};
  private static final String[] FUSED_OPS = {"FMADD", "FMSUB", "FNMADD", "FNMSUB"};

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (int s = SHAPES.length - 6; s < SHAPES.length; s++) {
      Shape shape = SHAPES[s];
      String vector = shape.element() + "X" + shape.lanes();
      for (int v = 0; v < FUSED_VERBS.length; v++) {
        String name = FUSED_VERBS[v] + vector + "#";
        out.put(name, fused(name, shape.kind(), FUSED_OPS[v]));
      }
    }
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      out.put("min" + vector + "#", minMax("min" + vector + "#", shape.kind(), false));
      out.put("max" + vector + "#", minMax("max" + vector + "#", shape.kind(), true));
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builders. Each hot emitter keeps only the
   * slot-count tests plus the throw; the {@code IllegalArgumentException}
   * construction lives here so every hot entry stays well under the
   * 325 B C2 inline budget. The template marker leads the message (pinned
   * by the PerfCodegenSimdVecB3Check arity legs); the op follows so the
   * refusal names the exact external primop.
   */
  private static IllegalArgumentException refuseFmaArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "vector FMA emitter physical slot arity: ".concat(op).concat(" saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  private static IllegalArgumentException refuseMinMaxArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "vector min/max emitter physical slot arity: ".concat(op).concat(" saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal: a null {@code CodeBuilder} refuses with
   * an attributed {@code IllegalArgumentException} naming the op instead
   * of escaping as a raw {@code NullPointerException} inside the classfile
   * API. Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "vecfmaminmax ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  private static final int MAX_LOCAL = 0xFFFF;

  /**
   * B3 cold slot-refusal builder: a negative or past-limit slot value
   * names no allocated method local, so it refuses with the op, the lane,
   * and the saw value instead of emitting a corrupt classfile far from
   * the offending primop site.
   */
  private static IllegalArgumentException refuseSlot(
      String op, String lane, int position, int slot) {
    return new IllegalArgumentException(
        "vecfmaminmax ".concat(op).concat(" emitter slot index out of bounds: ")
            .concat(lane).concat(" ").concat(Integer.toString(position))
            .concat(" saw ").concat(Integer.toString(slot))
            .concat(", want [0, 65535]"));
  }

  /**
   * Slot-index bounds gate: every physical slot must name a plausible
   * method local. Runs after the arity gate, so refused shapes keep their
   * arity diagnostic and only exact-arity calls reach the value scan.
   */
  private static void checkSlots(String op, int[] args, int[] results) {
    for (int i = 0; i < args.length; i++) {
      if (args[i] < 0 || args[i] > MAX_LOCAL) {
        throw refuseSlot(op, "arg", i, args[i]);
      }
    }
    for (int i = 0; i < results.length; i++) {
      if (results[i] < 0 || results[i] > MAX_LOCAL) {
        throw refuseSlot(op, "result", i, results[i]);
      }
    }
  }

  /**
   * Null/arity/slot-index guard: fail closed on malformed slots, delegate
   * unchanged otherwise. The arity gate runs ahead of the null-builder
   * gate on the null-hostile counts (a null side saws -1, never 0, so it
   * cannot alias a valid shape), keeping the template-attributed arity
   * diagnostic on every off-arity shape; a null builder with valid shapes
   * refuses with the op-naming null-builder diagnostic. An exact-arity,
   * in-bounds shape delegates unchanged, so valid arities emit
   * byte-identical bodies.
   */
  private static Primops.Emitter checked(String op, boolean fused, int wantArgs, int wantResults,
      Primops.Emitter body) {
    Objects.requireNonNull(op, "vecfmaminmax emitter op must not be null");
    Objects.requireNonNull(body,
        "vecfmaminmax ".concat(op).concat(" emitter body must not be null"));
    return (cb, args, results) -> {
      int sawArgs = slotCount(args);
      int sawResults = slotCount(results);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        if (fused) {
          throw refuseFmaArity(op, sawArgs, sawResults, wantArgs, wantResults);
        }
        throw refuseMinMaxArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      if (cb == null) {
        throw refuseBuilder(op);
      }
      checkSlots(op, args, results);
      body.emit(cb, args, results);
    };
  }

  private static Primops.Emitter fused(String op, String kind, String fmaOp) {
    return checked(op, true, 3, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.getstatic(CD_FMAOP, fmaOp, CD_FMAOP);
      cb.aload(args[0]);
      cb.checkcast(CD_VEC);
      cb.aload(args[1]);
      cb.checkcast(CD_VEC);
      cb.aload(args[2]);
      cb.checkcast(CD_VEC);
      cb.invokestatic(CD_FMAOPS, "fma", FMA);
      cb.astore(results[0]);
    });
  }

  private static Primops.Emitter minMax(String op, String kind, boolean maximum) {
    return checked(op, false, 2, 1, (cb, args, results) -> {
      cb.getstatic(CD_KIND, kind, CD_KIND);
      if (maximum) {
        cb.iconst_1();
      } else {
        cb.iconst_0();
      }
      cb.aload(args[0]);
      cb.checkcast(CD_VEC);
      cb.aload(args[1]);
      cb.checkcast(CD_VEC);
      cb.invokestatic(CD_MMOPS, "minMax", MINMAX);
      cb.astore(results[0]);
    });
  }

  @Override public String id() { return "vecfmaminmax"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
