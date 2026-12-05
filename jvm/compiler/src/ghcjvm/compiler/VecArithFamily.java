// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;

import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code vecarith} family (Goal 0024 SIMD-ARITH slice): 114 concrete
 * vector-arithmetic primops over the frozen F-VEC {@code VecCarrier} seam.
 *
 * <p>Concrete names follow the pinned {@code genprimopcode} rule {@code
 * init(base)++ELEM++X++LEN++#}: {@code plusInt8X16#}, {@code minusFloatX4#},
 * {@code timesWord64X2#}, {@code divideDoubleX8#}, {@code negateInt32X8#},
 * and so on, for 5 templates:
 *
 * <ul>
 *   <li>{@code VecAddOp} ({@code plus#}): all 30 vector kinds (30).</li>
 *   <li>{@code VecSubOp} ({@code minus#}): all 30 vector kinds (30).</li>
 *   <li>{@code VecMulOp} ({@code times#}): all 30 vector kinds (30).</li>
 *   <li>{@code VecDivOp} ({@code divide#}): the 6 float/double kinds (6).
 *   IEEE 754 total: division by zero yields infinities or NaN, never a
 *   failure shape.</li>
 *   <li>{@code VecNegOp} ({@code negate#}): the 18 signed (int +
 *   float/double) kinds (18).</li>
 * </ul>
 *
 * <p>Vectors ride one reference lane as opaque carriers; every binary
 * emitter is one {@code getstatic} of the concrete name's fixed {@code
 * VecCarrier.Kind} enum constant, {@code aload}/{@code aload}, one {@code
 * invokestatic} typed helper call, {@code astore} (the {@code
 * StablePtrFamily} Object-lane shape), and every unary emitter is one {@code
 * getstatic}, {@code aload}, one call, {@code astore}. Each of the 114
 * concrete names binds its own expected kind (named enum constants, never
 * ordinals; enum order differs from pinned order). All are pure
 * single-block emitters with no control effect and no park; {@code Primops}
 * keeps the {@code Spec} shapes (coordinator wires at READY). Claims: {@code
 * primops/families/vecarith.json}.
 *
 * <p>Integer {@code quot#}/{@code rem#}, FMA, MINMAX, and vector memory
 * operations are OUT of this slice (held on edge freezes).
 */
public final class VecArithFamily implements PrimopFamilySpi {
  /**
   * B3-CODEGEN-SIMD-VEC: shared empty views. {@code handlers()},
   * {@code codegenOwned()}, and {@code controlEffects()} previously built
   * a fresh {@code Map.of()}/{@code Set.of()} view per call; the single
   * shared statics below remove even that factory call from every
   * query while returning equal empty views.
   */
  private static final Map<String, Handler> EMPTY_HANDLERS = Map.of();
  private static final Set<String> EMPTY_SET = Set.of();

  @Override
  public String id() {
    return "vecarith";
  }

  @Override
  public Map<String, Handler> handlers() {
    return EMPTY_HANDLERS;
  }

  private static final ClassDesc CD_VEC_ARITH_OPS = ClassDesc.of("ghcjvm.rts.VecArithOps");
  private static final ClassDesc CD_VEC_CARRIER = ClassDesc.of("ghcjvm.rts.VecCarrier");
  private static final ClassDesc CD_VEC_KIND = ClassDesc.of("ghcjvm.rts.VecCarrier$Kind");
  private static final MethodTypeDesc MT_BINARY =
      MethodTypeDesc.of(CD_VEC_CARRIER, CD_VEC_KIND, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_UNARY =
      MethodTypeDesc.of(CD_VEC_CARRIER, CD_VEC_KIND, CD_Object);

  /**
   * Pinned {@code ALL_VECTOR_TYPES} order: {@code ELEM + "X" + LEN} suffixes.
   * Indices 0-11 are signed int, 12-23 unsigned, 24-29 float/double.
   */
  static final String[] KIND_SUFFIXES = {
      "Int8X16", "Int16X8", "Int32X4", "Int64X2",
      "Int8X32", "Int16X16", "Int32X8", "Int64X4",
      "Int8X64", "Int16X32", "Int32X16", "Int64X8",
      "Word8X16", "Word16X8", "Word32X4", "Word64X2",
      "Word8X32", "Word16X16", "Word32X8", "Word64X4",
      "Word8X64", "Word16X32", "Word32X16", "Word64X8",
      "FloatX4", "DoubleX2",
      "FloatX8", "DoubleX4",
      "FloatX16", "DoubleX8",
  };

  /** Indices into {@link #KIND_SUFFIXES} for the float/double template. */
  static final int[] FLOAT_KINDS = {24, 25, 26, 27, 28, 29};

  /** Indices into {@link #KIND_SUFFIXES} for the signed template. */
  static final int[] SIGNED_KINDS = {
      0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 24, 25, 26, 27, 28, 29,
  };

  /**
   * {@code VecCarrier.Kind} enum constant NAMES parallel to {@link
   * #KIND_SUFFIXES} (bit-explicit elements: {@code I8} = pinned {@code Int8},
   * {@code F32} = pinned {@code Float}, {@code F64} = pinned {@code Double}).
   * Each concrete name's emitter loads exactly this constant; names, never
   * ordinals (enum order differs from pinned order).
   */
  static final String[] KIND_ENUMS = {
      "I8x16", "I16x8", "I32x4", "I64x2",
      "I8x32", "I16x16", "I32x8", "I64x4",
      "I8x64", "I16x32", "I32x16", "I64x8",
      "W8x16", "W16x8", "W32x4", "W64x2",
      "W8x32", "W16x16", "W32x8", "W64x4",
      "W8x64", "W16x32", "W32x16", "W64x8",
      "F32x4", "F64x2",
      "F32x8", "F64x4",
      "F32x16", "F64x8",
  };

  /**
   * B3: dense kind table built once (the pre-slice shape reallocated this
   * {@code int[30]} on every map build). One emitter instance is still
   * created per concrete name, each capturing its own fixed kind/method
   * strings, so per-emit compilation performs no table lookup and no
   * allocation: the hot path stays {@code getstatic}/{@code aload}/
   * {@code invokestatic}/{@code astore} with no guard and no narrowing
   * (the helper takes {@code (Kind, Object, Object)}). Short slot arrays
   * keep the JVM's own bounds refusal (pinned by
   * {@code PerfVecSimdB3Check#arityLegs}); valid arities are unchanged.
   */
  private static final int[] ALL_KINDS = buildAllKinds();

  private static int[] buildAllKinds() {
    int[] kinds = new int[KIND_SUFFIXES.length];
    for (int i = 0; i < kinds.length; i++) {
      kinds[i] = i;
    }
    return kinds;
  }

  private static Primops.Emitter binary(String method, String kindEnum) {
    return (cb, a, r) -> {
      cb.getstatic(CD_VEC_KIND, kindEnum, CD_VEC_KIND);
      cb.aload(a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_VEC_ARITH_OPS, method, MT_BINARY);
      cb.astore(r[0]);
    };
  }

  private static Primops.Emitter unary(String method, String kindEnum) {
    return (cb, a, r) -> {
      cb.getstatic(CD_VEC_KIND, kindEnum, CD_VEC_KIND);
      cb.aload(a[0]);
      cb.invokestatic(CD_VEC_ARITH_OPS, method, MT_UNARY);
      cb.astore(r[0]);
    };
  }

  private static void putAll(Map<String, Primops.Emitter> out, String base,
      String method, int[] kinds, boolean isBinary) {
    for (int kind : kinds) {
      Primops.Emitter emitter = isBinary
          ? binary(method, KIND_ENUMS[kind])
          : unary(method, KIND_ENUMS[kind]);
      out.put(base + KIND_SUFFIXES[kind] + "#", emitter);
    }
  }

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  private static Map<String, Primops.Emitter> buildEmitters() {
    if (KIND_SUFFIXES.length != KIND_ENUMS.length) {
      throw new ExceptionInInitializerError(
          "vecarith kind tables disagree: " + KIND_SUFFIXES.length
              + " suffixes vs " + KIND_ENUMS.length + " enum names");
    }
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // One emitter instance per concrete name (114 across 30 + 30 + 30 + 6
    // + 18), each loading its own fixed Kind constant.
    putAll(out, "plus", "add", ALL_KINDS, true);
    putAll(out, "minus", "sub", ALL_KINDS, true);
    putAll(out, "times", "mul", ALL_KINDS, true);
    putAll(out, "divide", "div", FLOAT_KINDS, true);
    putAll(out, "negate", "neg", SIGNED_KINDS, false);
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return EMPTY_SET;
  }

  @Override
  public Set<String> controlEffects() {
    return EMPTY_SET;
  }
}
