// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Lane-wise SIMD vector arithmetic over the frozen F-VEC {@link VecCarrier}
 * seam (Goal 0024 SIMD-ARITH slice): the 5 templates {@code VecAddOp}
 * ({@code plus#}), {@code VecSubOp} ({@code minus#}), {@code VecMulOp}
 * ({@code times#}), {@code VecDivOp} ({@code divide#}), {@code VecNegOp}
 * ({@code negate#}), 114 concrete primops total.
 *
 * <p>Operands ride the single reference lane as opaque {@link VecCarrier}
 * objects; results are FRESH carriers built via {@link VecCarrier#of} (inputs
 * are never mutated). Lane semantics are exactly the frozen contract:
 *
 * <ul>
 *   <li>Signed/unsigned int lanes: Java {@code long} arithmetic, then {@link
 *   VecCarrier#canonical} truncate-and-re-extend (wrap modulo
 *   2<sup>elemBits</sup>); negation likewise.</li>
 *   <li>Float lanes: {@link Float#intBitsToFloat}, the IEEE 754 binary32
 *   operation, {@link Float#floatToRawIntBits} back to raw bits.</li>
 *   <li>Double lanes: {@link Double#longBitsToDouble}, the IEEE 754 binary64
 *   operation, {@link Double#doubleToRawLongBits} back.</li>
 * </ul>
 *
 * <p>Lanes are converted through Java {@code float}/{@code double} only as
 * the computation itself requires; STORAGE is always raw bits in the fresh
 * carrier, never a widened Java floating value. {@code divide#} is
 * float/double only and IEEE 754 total: division by zero yields infinities
 * or NaN, never a failure shape.
 *
 * <p>Differential rule (scalar-model, coordinator-run heavy): lane-wise
 * against the pinned-GHC scalar reference; NON-NaN lanes (including +0, -0,
 * +Inf, -Inf) are BIT-EXACT; NaN lanes compare {@code isNaN} ONLY
 * (payload/sign are hardware-defined, documented target-defined). No Vector
 * API is used anywhere and no speedup is claimed (scalarized baseline).
 *
 * <p>Fail-closed: every entry takes the concrete primop's expected {@link
 * VecCarrier.Kind} (a fixed NAMED enum constant per concrete name, bound by
 * the emitter; never an ordinal). Foreign (non-carrier) operands, {@code
 * null}, a {@code null} expected kind, operands whose kind differs from the
 * expected kind, kind mismatches, {@code divide#} on int/word kinds, and
 * {@code negate#} on unsigned kinds all refuse with {@link
 * IllegalArgumentException} before any lane is read. Integer {@code
 * quot#}/{@code rem#}, FMA, MINMAX, and vector memory operations are OUT of
 * this slice (held on edge freezes).
 */
public final class VecArithOps {
  private VecArithOps() {}

  private static VecCarrier carrier(Object operand, String op) {
    if (operand instanceof VecCarrier c) {
      return c;
    }
    throw carrierFail(op, operand);
  }

  /** Cold non-carrier refusal (never on a hot lane loop). */
  private static IllegalArgumentException carrierFail(String op, Object operand) {
    String what = operand == null ? "null" : operand.getClass().getName();
    return new IllegalArgumentException("vecarith " + op + ": not a VecCarrier: " + what);
  }

  private static void sameKind(String op, VecCarrier x, VecCarrier y) {
    if (x.kind() != y.kind()) {
      throw sameKindFail(op, x, y);
    }
  }

  /** Cold kind-mismatch refusal (never on a hot lane loop). */
  private static IllegalArgumentException sameKindFail(String op, VecCarrier x, VecCarrier y) {
    return new IllegalArgumentException(
        "vecarith " + op + ": kind mismatch " + x.kind() + " vs " + y.kind());
  }

  private static void expectKind(String op, VecCarrier.Kind expected, VecCarrier actual) {
    if (expected == null) {
      throw expectNullFail(op);
    }
    if (actual.kind() != expected) {
      throw expectKindFail(op, expected, actual);
    }
  }

  /** Cold null-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException expectNullFail(String op) {
    return new IllegalArgumentException("vecarith " + op + ": expected kind is null");
  }

  /** Cold expected-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException expectKindFail(
      String op, VecCarrier.Kind expected, VecCarrier actual) {
    return new IllegalArgumentException(
        "vecarith " + op + ": expected " + expected + " but got " + actual.kind());
  }

  /** Cold integer divide refusal (never on a hot lane loop). */
  private static IllegalArgumentException divIntFail(VecCarrier.Kind kind) {
    return new IllegalArgumentException(
        "vecarith divide#: " + kind + " is not a float/double vector");
  }

  /** Cold unsigned negate refusal (never on a hot lane loop). */
  private static IllegalArgumentException negUnsignedFail(VecCarrier.Kind kind) {
    return new IllegalArgumentException("vecarith negate#: " + kind + " is unsigned");
  }

  private static long intAdd(VecCarrier.Kind kind, long a, long b) {
    return VecCarrier.canonical(kind, a + b);
  }

  private static long intSub(VecCarrier.Kind kind, long a, long b) {
    return VecCarrier.canonical(kind, a - b);
  }

  private static long intMul(VecCarrier.Kind kind, long a, long b) {
    return VecCarrier.canonical(kind, a * b);
  }

  private static long intNeg(VecCarrier.Kind kind, long a) {
    return VecCarrier.canonical(kind, -a);
  }

  private static long floatAdd(VecCarrier.Kind kind, long a, long b) {
    float r = Float.intBitsToFloat((int) a) + Float.intBitsToFloat((int) b);
    return Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
  }

  private static long floatSub(VecCarrier.Kind kind, long a, long b) {
    float r = Float.intBitsToFloat((int) a) - Float.intBitsToFloat((int) b);
    return Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
  }

  private static long floatMul(VecCarrier.Kind kind, long a, long b) {
    float r = Float.intBitsToFloat((int) a) * Float.intBitsToFloat((int) b);
    return Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
  }

  private static long floatDiv(VecCarrier.Kind kind, long a, long b) {
    float r = Float.intBitsToFloat((int) a) / Float.intBitsToFloat((int) b);
    return Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
  }

  private static long floatNeg(VecCarrier.Kind kind, long a) {
    float r = -Float.intBitsToFloat((int) a);
    return Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
  }

  private static long doubleAdd(VecCarrier.Kind kind, long a, long b) {
    double r = Double.longBitsToDouble(a) + Double.longBitsToDouble(b);
    return Double.doubleToRawLongBits(r);
  }

  private static long doubleSub(VecCarrier.Kind kind, long a, long b) {
    double r = Double.longBitsToDouble(a) - Double.longBitsToDouble(b);
    return Double.doubleToRawLongBits(r);
  }

  private static long doubleMul(VecCarrier.Kind kind, long a, long b) {
    double r = Double.longBitsToDouble(a) * Double.longBitsToDouble(b);
    return Double.doubleToRawLongBits(r);
  }

  private static long doubleDiv(VecCarrier.Kind kind, long a, long b) {
    double r = Double.longBitsToDouble(a) / Double.longBitsToDouble(b);
    return Double.doubleToRawLongBits(r);
  }

  private static long doubleNeg(VecCarrier.Kind kind, long a) {
    double r = -Double.longBitsToDouble(a);
    return Double.doubleToRawLongBits(r);
  }

  private interface BinaryLane {
    long apply(VecCarrier.Kind kind, long a, long b);
  }

  private interface UnaryLane {
    long apply(VecCarrier.Kind kind, long a);
  }

  /**
   * B3 zero-alloc slice: lane closures are stateless singletons bound once at
   * class init (cold). Hot entries load them with {@code getstatic} instead
   * of materializing a lambda per call, so no {@code invokedynamic} and no
   * per-call closure garbage sits on the arithmetic fast path.
   */
  private static final BinaryLane INT_ADD = VecArithOps::intAdd;
  private static final BinaryLane INT_SUB = VecArithOps::intSub;
  private static final BinaryLane INT_MUL = VecArithOps::intMul;
  private static final BinaryLane F32_ADD = VecArithOps::floatAdd;
  private static final BinaryLane F32_SUB = VecArithOps::floatSub;
  private static final BinaryLane F32_MUL = VecArithOps::floatMul;
  private static final BinaryLane F32_DIV = VecArithOps::floatDiv;
  private static final BinaryLane F64_ADD = VecArithOps::doubleAdd;
  private static final BinaryLane F64_SUB = VecArithOps::doubleSub;
  private static final BinaryLane F64_MUL = VecArithOps::doubleMul;
  private static final BinaryLane F64_DIV = VecArithOps::doubleDiv;
  private static final UnaryLane INT_NEG = VecArithOps::intNeg;
  private static final UnaryLane F32_NEG = VecArithOps::floatNeg;
  private static final UnaryLane F64_NEG = VecArithOps::doubleNeg;
  private static final BinaryLane INT_REFUSE_DIV = VecArithOps::refuseDivInt;

  /** Cold integer-divide lane refusal (only reached via the hoisted constant). */
  private static long refuseDivInt(VecCarrier.Kind kind, long a, long b) {
    throw divIntFail(kind);
  }

  private static VecCarrier binaryLanes(
      String op, VecCarrier xc, VecCarrier yc,
      BinaryLane integer, BinaryLane binary32, BinaryLane binary64) {
    VecCarrier.Kind kind = xc.kind();
    BinaryLane lane = kind.isFloat
        ? (kind.elemBits == 32 ? binary32 : binary64)
        : integer;
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = lane.apply(kind, xc.lane(i), yc.lane(i));
    }
    return VecCarrier.wrap(kind, out);
  }

  private static VecCarrier binary(
      String op, VecCarrier.Kind expected, Object x, Object y,
      BinaryLane integer, BinaryLane binary32, BinaryLane binary64) {
    VecCarrier xc = carrier(x, op);
    VecCarrier yc = carrier(y, op);
    expectKind(op, expected, xc);
    expectKind(op, expected, yc);
    // Implied by the two expected-kind gates above; retained as an explicit
    // x-vs-y invariant before any lane is read.
    sameKind(op, xc, yc);
    return binaryLanes(op, xc, yc, integer, binary32, binary64);
  }

  private static VecCarrier unaryLanes(
      String op, VecCarrier xc, UnaryLane integer, UnaryLane binary32, UnaryLane binary64) {
    VecCarrier.Kind kind = xc.kind();
    UnaryLane lane = kind.isFloat
        ? (kind.elemBits == 32 ? binary32 : binary64)
        : integer;
    long[] out = new long[kind.lanes];
    for (int i = 0; i < out.length; i++) {
      out[i] = lane.apply(kind, xc.lane(i));
    }
    return VecCarrier.wrap(kind, out);
  }

  /**
   * Lane-wise {@code plus#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier add(VecCarrier.Kind expected, Object x, Object y) {
    return binary("plus#", expected, x, y, INT_ADD, F32_ADD, F64_ADD);
  }

  /**
   * Lane-wise {@code minus#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier sub(VecCarrier.Kind expected, Object x, Object y) {
    return binary("minus#", expected, x, y, INT_SUB, F32_SUB, F64_SUB);
  }

  /**
   * Lane-wise {@code times#} over all 30 vector kinds (30 concrete primops).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier mul(VecCarrier.Kind expected, Object x, Object y) {
    return binary("times#", expected, x, y, INT_MUL, F32_MUL, F64_MUL);
  }

  /**
   * Lane-wise {@code divide#} over the 6 float/double vector kinds (6
   * concrete primops). IEEE 754 total: division by zero yields infinities or
   * NaN; int/word carriers refuse (no integer division in this slice).
   * Every operand must already be the expected kind.
   */
  public static VecCarrier div(VecCarrier.Kind expected, Object x, Object y) {
    VecCarrier xc = carrier(x, "divide#");
    VecCarrier yc = carrier(y, "divide#");
    expectKind("divide#", expected, xc);
    expectKind("divide#", expected, yc);
    sameKind("divide#", xc, yc);
    if (!xc.kind().isFloat) {
      throw divIntFail(xc.kind());
    }
    // The integer lane is unreachable (guarded above) and refuses rather
    // than silently computing something divide-like on int/word lanes.
    return binaryLanes("divide#", xc, yc, INT_REFUSE_DIV, F32_DIV, F64_DIV);
  }

  /**
   * Lane-wise {@code negate#} over the 18 signed (int + float/double)
   * vector kinds (18 concrete primops). Unsigned carriers refuse.
   * The operand must already be the expected kind.
   */
  public static VecCarrier neg(VecCarrier.Kind expected, Object x) {
    VecCarrier xc = carrier(x, "negate#");
    expectKind("negate#", expected, xc);
    if (!xc.kind().signed && !xc.kind().isFloat) {
      throw negUnsignedFail(xc.kind());
    }
    return unaryLanes("negate#", xc, INT_NEG, F32_NEG, F64_NEG);
  }
}
