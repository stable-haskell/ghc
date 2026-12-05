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

  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (Shape shape : SHAPES) {
      String vector = shape.element() + "X" + shape.lanes();
      out.put("quot" + vector + "#", emitter("quot", shape.kind()));
      out.put("rem" + vector + "#", emitter("rem", shape.kind()));
    }
    return Map.copyOf(out);
  }

  /**
   * B3: cold arity-refusal builder. The hot emitter keeps only the
   * length tests plus the throw; the {@code IllegalArgumentException}
   * construction lives here so every hot entry stays well under the
   * 325 B C2 inline budget. The message is byte-identical to the
   * pre-slice inline throw.
   */
  private static IllegalArgumentException refuseArity() {
    return new IllegalArgumentException("vector integral emitter physical slot arity");
  }

  private static Primops.Emitter emitter(String helper, String kind) {
    return (cb, args, results) -> {
      if (args.length != 2 || results.length != 1) {
        throw refuseArity();
      }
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
