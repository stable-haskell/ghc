// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_boolean;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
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
        out.put(FUSED_VERBS[v] + vector + "#", fused(shape.kind(), FUSED_OPS[v]));
      }
    }
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      out.put("min" + vector + "#", minMax(shape.kind(), false));
      out.put("max" + vector + "#", minMax(shape.kind(), true));
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builders. Each hot emitter keeps only the
   * length tests plus the throw; the {@code IllegalArgumentException}
   * construction lives here so every hot entry stays well under the
   * 325 B C2 inline budget. Messages are byte-identical to the pre-slice
   * inline throws.
   */
  private static IllegalArgumentException refuseFmaArity() {
    return new IllegalArgumentException("vector FMA emitter physical slot arity");
  }

  private static IllegalArgumentException refuseMinMaxArity() {
    return new IllegalArgumentException("vector min/max emitter physical slot arity");
  }

  private static Primops.Emitter fused(String kind, String op) {
    return (cb, args, results) -> {
      if (args.length != 3 || results.length != 1) {
        throw refuseFmaArity();
      }
      cb.getstatic(CD_KIND, kind, CD_KIND);
      cb.getstatic(CD_FMAOP, op, CD_FMAOP);
      cb.aload(args[0]);
      cb.checkcast(CD_VEC);
      cb.aload(args[1]);
      cb.checkcast(CD_VEC);
      cb.aload(args[2]);
      cb.checkcast(CD_VEC);
      cb.invokestatic(CD_FMAOPS, "fma", FMA);
      cb.astore(results[0]);
    };
  }

  private static Primops.Emitter minMax(String kind, boolean maximum) {
    return (cb, args, results) -> {
      if (args.length != 2 || results.length != 1) {
        throw refuseMinMaxArity();
      }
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
    };
  }

  @Override public String id() { return "vecfmaminmax"; }
  @Override public Map<String, Handler> handlers() { return EMPTY_HANDLERS; }
  @Override public Map<String, Primops.Emitter> emitters() { return EMITTERS; }
  @Override public Set<String> codegenOwned() { return EMPTY_SET; }
  @Override public Set<String> controlEffects() { return EMPTY_SET; }
}
