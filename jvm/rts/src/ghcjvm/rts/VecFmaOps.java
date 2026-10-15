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
      throw new IllegalArgumentException(
          "VecFmaOps needs a float vector kind");
    }
    if (op == null) {
      throw new IllegalArgumentException("VecFmaOps needs an op");
    }
    VecCarrier xc = require(expected, x, "x");
    VecCarrier yc = require(expected, y, "y");
    VecCarrier zc = require(expected, z, "z");
    int n = expected.lanes;
    long[] out = new long[n];
    if (expected.elemBits == 32) {
      for (int i = 0; i < n; i++) {
        float fx = Float.intBitsToFloat((int) xc.lane(i));
        float fy = Float.intBitsToFloat((int) yc.lane(i));
        float fz = Float.intBitsToFloat((int) zc.lane(i));
        float r = switch (op) {
          case FMADD -> Math.fma(fx, fy, fz);
          case FMSUB -> Math.fma(fx, fy, -fz);
          case FNMADD -> Math.fma(-fx, fy, fz);
          case FNMSUB -> Math.fma(-fx, fy, -fz);
        };
        out[i] = Float.floatToRawIntBits(r) & 0xFFFF_FFFFL;
      }
    } else {
      for (int i = 0; i < n; i++) {
        double dx = Double.longBitsToDouble(xc.lane(i));
        double dy = Double.longBitsToDouble(yc.lane(i));
        double dz = Double.longBitsToDouble(zc.lane(i));
        double r = switch (op) {
          case FMADD -> Math.fma(dx, dy, dz);
          case FMSUB -> Math.fma(dx, dy, -dz);
          case FNMADD -> Math.fma(-dx, dy, dz);
          case FNMSUB -> Math.fma(-dx, dy, -dz);
        };
        out[i] = Double.doubleToRawLongBits(r);
      }
    }
    return VecCarrier.of(expected, out);
  }

  private static VecCarrier require(VecCarrier.Kind expected, Object o, String name) {
    if (!(o instanceof VecCarrier c) || c.kind() != expected) {
      throw new IllegalArgumentException(
          "VecFmaOps operand " + name + " must be a " + expected + " carrier");
    }
    return c;
  }
}
