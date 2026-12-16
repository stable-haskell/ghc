// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Vector fused multiply-add runtime helpers (Goal 0024 SIMD FMA slice).
 *
 * <p>One entry point serves all 24 concrete vector FMA primops
 * ({@code fmadd/fmsub/fnmadd/fnmsub} over {@code FloatX4/X8/X16} and
 * {@code DoubleX2/X4/X8}). The frozen contract FMA-EDGE-001:
 *
 * <ul>
 *   <li>Every lane uses a genuine single-rounding fused operation:
 *       {@link Math#fma(float, float, float)} for {@code F32} lanes and
 *       {@link Math#fma(double, double, double)} for {@code F64} lanes.
 *       Plain {@code (x*y)+z} or a {@code double} intermediate is forbidden:
 *       the fused proof rows in {@code VecFmaCheck} return {@code 1.0} only
 *       under single rounding (an unfused evaluation returns {@code +0.0}).
 *   <li>Formulas: {@code fmadd x*y+z}, {@code fmsub x*y-z},
 *       {@code fnmadd -x*y+z}, {@code fnmsub -x*y-z}. Subtraction forms
 *       negate the operand first ({@code fma(x,y,-z)}), which is exact for
 *       every non-NaN lane and matches the pinned LLVM lowering note that
 *       no precision is lost by the negation.
 *   <li>Non-NaN result bits are exact, including signed zeros and
 *       infinities. NaN results are classification-only: any NaN lane
 *       (input NaN or invalid {@code inf*0}/{@code inf-inf}) must read back
 *       as NaN, but payload and sign bits are not pinned.
 * </ul>
 *
 * <p>Carriers follow F-VEC-REF-001: one {@code Object} reference per vector
 * operand and result. The expected {@link VecCarrier.Kind} is mandatory and
 * every operand is validated against it (not merely against each other);
 * only the six float kinds are accepted.
 */
public final class VecFmaOps {
  private VecFmaOps() {}

  /** The four exact fused variants. */
  public enum FmaOp {
    /** {@code x*y+z}. */
    FMADD,
    /** {@code x*y-z}. */
    FMSUB,
    /** {@code -x*y+z}. */
    FNMADD,
    /** {@code -x*y-z}. */
    FNMSUB
  }

  /**
   * Applies one fused operation lane-wise. All operands must be
   * {@link VecCarrier} values of exactly {@code expected}.
   *
   * @throws IllegalArgumentException if the kind is not a float vector kind,
   *     any operand is not a carrier of that kind, or the op is null
   */
  public static VecCarrier fma(VecCarrier.Kind expected, FmaOp op,
      Object x, Object y, Object z) {
    if (expected == null || !expected.isFloat) {
      throw needFloatFail();
    }
    if (op == null) {
      throw needOpFail();
    }
    VecCarrier xc = require(expected, x, "x");
    VecCarrier yc = require(expected, y, "y");
    VecCarrier zc = require(expected, z, "z");
    int n = expected.lanes;
    // B3 inline-budget slice: the two lane loops live in their own small
    // methods so this entry stays a validation-plus-dispatch shell inside
    // C2 FreqInlineSize with zero string-concat formatting on the path.
    long[] out = new long[n];
    if (expected.elemBits == 32) {
      fmaF32(op, xc, yc, zc, out, n);
    } else {
      fmaF64(op, xc, yc, zc, out, n);
    }
    return VecCarrier.wrap(expected, out);
  }

  // Negated operands enter Math.fma via a raw sign-bit flip, never Java
  // unary minus: identical for every non-NaN lane, and signaling NaN
  // payloads reach the fused op unquieted, matching GHC's LLVM fneg
  // (the JLS otherwise permits arithmetic NaN canonicalization) (W305).
  /** Single-rounding fused lanes over binary32 carriers. */
  private static void fmaF32(
      FmaOp op, VecCarrier xc, VecCarrier yc, VecCarrier zc, long[] out, int n) {
    for (int i = 0; i < n; i++) {
      int xb = (int) xc.lane(i);
      float fy = Float.intBitsToFloat((int) yc.lane(i));
      int zb = (int) zc.lane(i);
      float r = switch (op) {
        case FMADD -> Math.fma(Float.intBitsToFloat(xb), fy, Float.intBitsToFloat(zb));
        case FMSUB -> Math.fma(Float.intBitsToFloat(xb), fy,
            Float.intBitsToFloat(zb ^ 0x8000_0000));
        case FNMADD -> Math.fma(Float.intBitsToFloat(xb ^ 0x8000_0000), fy,
            Float.intBitsToFloat(zb));
        case FNMSUB -> Math.fma(Float.intBitsToFloat(xb ^ 0x8000_0000), fy,
            Float.intBitsToFloat(zb ^ 0x8000_0000));
      };
      out[i] = Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
    }
  }

  /** Single-rounding fused lanes over binary64 carriers. */
  private static void fmaF64(
      FmaOp op, VecCarrier xc, VecCarrier yc, VecCarrier zc, long[] out, int n) {
    for (int i = 0; i < n; i++) {
      long xb = xc.lane(i);
      double dy = Double.longBitsToDouble(yc.lane(i));
      long zb = zc.lane(i);
      double r = switch (op) {
        case FMADD -> Math.fma(Double.longBitsToDouble(xb), dy, Double.longBitsToDouble(zb));
        case FMSUB -> Math.fma(Double.longBitsToDouble(xb), dy,
            Double.longBitsToDouble(zb ^ 0x8000_0000_0000_0000L));
        case FNMADD -> Math.fma(Double.longBitsToDouble(xb ^ 0x8000_0000_0000_0000L), dy,
            Double.longBitsToDouble(zb));
        case FNMSUB -> Math.fma(Double.longBitsToDouble(xb ^ 0x8000_0000_0000_0000L), dy,
            Double.longBitsToDouble(zb ^ 0x8000_0000_0000_0000L));
      };
      out[i] = Double.doubleToRawLongBits(r);
    }
  }

  /** Cold float-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException needFloatFail() {
    return new IllegalArgumentException("VecFmaOps needs a float vector kind");
  }

  /** Cold null-op refusal (never on a hot lane loop). */
  private static IllegalArgumentException needOpFail() {
    return new IllegalArgumentException("VecFmaOps needs an op");
  }

  private static VecCarrier require(VecCarrier.Kind expected, Object o, String name) {
    if (!(o instanceof VecCarrier c) || c.kind() != expected) {
      throw requireFail(expected, name);
    }
    return c;
  }

  /** Cold operand-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException requireFail(VecCarrier.Kind expected, String name) {
    return new IllegalArgumentException(
        "VecFmaOps operand " + name + " must be a " + expected + " carrier");
  }
}
