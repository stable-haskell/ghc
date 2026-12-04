// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Vector min/max runtime helpers (Goal 0024 SIMD min/max slice).
 *
 * <p>One entry point serves all 60 concrete vector min/max primops
 * ({@code min/max} over every one of GHC's 30 vector shapes). Frozen
 * contracts:
 *
 * <ul>
 *   <li>MINMAX-INT-001: integer lanes compare per lane with signed order
 *       for {@code Int} kinds and unsigned order for {@code Word} kinds
 *       (matching pinned {@code StgToCmm} {@code MO_VS_Min/Max} versus
 *       {@code MO_VU_Min/Max}); the selected lane is exact and the result
 *       is canonicalized through {@link VecCarrier#of}.
 *   <li>MINMAX-FP-001: if either lane is NaN the result lane is NaN
 *       (payload classification-only); mixed signed zeros select {@code -0}
 *       for minimum and {@code +0} for maximum; otherwise the exact
 *       smaller/larger lane bits win, and numerically tied lanes select the
 *       shared value. Infinities order normally. NaN lanes propagate the
 *       first NaN operand deterministically.
 * </ul>
 *
 * <p>Carriers follow F-VEC-REF-001: one {@code Object} reference per vector
 * operand and result. The expected {@link VecCarrier.Kind} is mandatory and
 * every operand is validated against it (not merely against each other).
 */
public final class VecMinMaxOps {
  private VecMinMaxOps() {}

  /**
   * Applies component-wise minimum ({@code maximum == false}) or maximum
   * lane-wise. Both operands must be {@link VecCarrier} values of exactly
   * {@code expected}.
   *
   * @throws IllegalArgumentException if the kind is null or any operand is
   *     not a carrier of that kind
   */
  public static VecCarrier minMax(VecCarrier.Kind expected, boolean maximum,
      Object x, Object y) {
    if (expected == null) {
      throw needKindFail();
    }
    VecCarrier xc = require(expected, x, "x");
    VecCarrier yc = require(expected, y, "y");
    int n = expected.lanes;
    long[] out = new long[n];
    if (expected.isFloat) {
      if (expected.elemBits == 32) {
        for (int i = 0; i < n; i++) {
          out[i] = minMaxF32(maximum, (int) xc.lane(i), (int) yc.lane(i))
              & 0xFFFF_FFFFL;
        }
      } else {
        for (int i = 0; i < n; i++) {
          out[i] = minMaxF64(maximum, xc.lane(i), yc.lane(i));
        }
      }
    } else if (expected.signed) {
      // Signed lanes arrive sign-extended, so plain long order is exact,
      // including the full 64-bit I64 range.
      for (int i = 0; i < n; i++) {
        long a = xc.lane(i);
        long b = yc.lane(i);
        out[i] = maximum ? Math.max(a, b) : Math.min(a, b);
      }
    } else {
      // Unsigned lanes arrive zero-extended (W64 keeps all 64 bits),
      // so unsigned long order is exact.
      for (int i = 0; i < n; i++) {
        long a = xc.lane(i);
        long b = yc.lane(i);
        int c = Long.compareUnsigned(a, b);
        out[i] = maximum ? (c >= 0 ? a : b) : (c <= 0 ? a : b);
      }
    }
    return VecCarrier.wrap(expected, out);
  }

  private static int minMaxF32(boolean maximum, int ab, int bb) {
    float a = Float.intBitsToFloat(ab);
    float b = Float.intBitsToFloat(bb);
    if (Float.isNaN(a)) {
      return ab;
    }
    if (Float.isNaN(b)) {
      return bb;
    }
    if (a == 0.0f && b == 0.0f) {
      // Mixed or same-sign zeros: min prefers -0, max prefers +0.
      boolean aNeg = (ab & 0x80000000) != 0;
      boolean bNeg = (bb & 0x80000000) != 0;
      if (maximum) {
        return (!aNeg || !bNeg) ? 0x00000000 : 0x80000000;
      }
      return (aNeg || bNeg) ? 0x80000000 : 0x00000000;
    }
    if (maximum) {
      return a >= b ? ab : bb;
    }
    return a <= b ? ab : bb;
  }

  private static long minMaxF64(boolean maximum, long ab, long bb) {
    double a = Double.longBitsToDouble(ab);
    double b = Double.longBitsToDouble(bb);
    if (Double.isNaN(a)) {
      return ab;
    }
    if (Double.isNaN(b)) {
      return bb;
    }
    if (a == 0.0 && b == 0.0) {
      boolean aNeg = ab < 0;
      boolean bNeg = bb < 0;
      if (maximum) {
        return (!aNeg || !bNeg) ? 0x0000000000000000L : 0x8000000000000000L;
      }
      return (aNeg || bNeg) ? 0x8000000000000000L : 0x0000000000000000L;
    }
    if (maximum) {
      return a >= b ? ab : bb;
    }
    return a <= b ? ab : bb;
  }

  private static VecCarrier require(VecCarrier.Kind expected, Object o, String name) {
    if (!(o instanceof VecCarrier c) || c.kind() != expected) {
      throw requireFail(expected, name);
    }
    return c;
  }

  /** Cold null-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException needKindFail() {
    return new IllegalArgumentException("VecMinMaxOps needs a kind");
  }

  /** Cold operand-kind refusal (never on a hot lane loop). */
  private static IllegalArgumentException requireFail(VecCarrier.Kind expected, String name) {
    return new IllegalArgumentException(
        "VecMinMaxOps operand " + name + " must be a " + expected + " carrier");
  }
}
