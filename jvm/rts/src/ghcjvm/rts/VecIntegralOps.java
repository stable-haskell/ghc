// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * SIMD integral quotient/remainder helpers (Goal 0024 INTDIV, INTDIV-EDGE-001).
 *
 * <p>One entry point per template; the family emitter passes the fixed
 * {@link VecCarrier.Kind} for the concrete external name
 * ({@code quotInt8X16#}, {@code remWord64X2#}, ...; 2 templates x 24 integral
 * kinds = 48 names):
 *
 * <ul>
 *   <li>{@code (Lghcjvm/rts/VecCarrier$Kind;Ljava/lang/Object;Ljava/lang/Object;)Lghcjvm/rts/VecCarrier;}</li>
 * </ul>
 *
 * <p>Frozen edge order:
 *
 * <ol>
 *   <li>Exact-kind/null rejection ({@link IllegalArgumentException}): null
 *       expected kind, non-integral (float) expected kind, null operand,
 *       non-{@link VecCarrier} operand, or operand kind != expected kind.
 *       Left is validated before right.</li>
 *   <li>Divisor scan ({@link ArithmeticException}): every divisor lane is
 *       scanned first; if ANY lane is zero the helper throws synchronously
 *       before constructing any result.</li>
 *   <li>Lane division: signed lanes use Java {@code /} and {@code %} (round
 *       toward zero, remainder takes the dividend sign); Word8/16/32 use Java
 *       {@code /} and {@code %} on zero-extended lanes; Word64 uses
 *       {@link Long#divideUnsigned} / {@link Long#remainderUnsigned}. Signed
 *       MIN / -1 wraps per width (quotient MIN, remainder 0). Results are
 *       canonicalized through a fresh immutable carrier
 *       ({@link VecCarrier#of}).</li>
 * </ol>
 *
 * <p>On defined rows {@code q*y+r == x} holds exactly, except signed MIN / -1
 * rows where it holds modulo 2^w. Helpers are synchronous and bounded by
 * N &le; 64 with no RTS safe points.
 */
public final class VecIntegralOps {
  private VecIntegralOps() {}

  /**
   * Lane-wise truncated quotient. See class docs for the frozen edge order.
   */
  public static VecCarrier quot(VecCarrier.Kind expected, Object left, Object right) {
    return divRem(true, expected, left, right);
  }

  /**
   * Lane-wise remainder (dividend-signed). See class docs for the frozen edge order.
   */
  public static VecCarrier rem(VecCarrier.Kind expected, Object left, Object right) {
    return divRem(false, expected, left, right);
  }

  private static VecCarrier requireCarrier(String side, VecCarrier.Kind expected, Object operand) {
    if (!(operand instanceof VecCarrier carrier)) {
      throw new IllegalArgumentException(
          "VecIntegralOps " + side + " operand must be a VecCarrier of kind "
              + expected + ", got " + describe(operand));
    }
    if (carrier.kind() != expected) {
      throw new IllegalArgumentException(
          "VecIntegralOps " + side + " operand kind " + carrier.kind()
              + " does not match expected kind " + expected);
    }
    return carrier;
  }

  private static String describe(Object operand) {
    if (operand == null) {
      return "null";
    }
    return operand.getClass().getName();
  }

  private static VecCarrier divRem(
      boolean isQuot, VecCarrier.Kind expected, Object left, Object right) {
    if (expected == null) {
      throw new IllegalArgumentException("VecIntegralOps needs a non-null expected kind");
    }
    if (expected.isFloat) {
      throw new IllegalArgumentException(
          "VecIntegralOps needs an integral kind, got " + expected);
    }
    VecCarrier x = requireCarrier("left", expected, left);
    VecCarrier y = requireCarrier("right", expected, right);
    int n = expected.lanes;
    for (int i = 0; i < n; i++) {
      if (y.lane(i) == 0L) {
        throw new ArithmeticException(
            "VecIntegralOps " + (isQuot ? "quot" : "rem") + " " + expected
                + ": divisor lane " + i + " is zero");
      }
    }
    long[] out = new long[n];
    if (expected.signed) {
      for (int i = 0; i < n; i++) {
        long a = x.lane(i);
        long b = y.lane(i);
        out[i] = isQuot ? a / b : a % b;
      }
    } else if (expected.elemBits == 64) {
      for (int i = 0; i < n; i++) {
        long a = x.lane(i);
        long b = y.lane(i);
        out[i] = isQuot ? Long.divideUnsigned(a, b) : Long.remainderUnsigned(a, b);
      }
    } else {
      // Zero-extended lanes are non-negative; Java / and % are exact here.
      for (int i = 0; i < n; i++) {
        long a = x.lane(i);
        long b = y.lane(i);
        out[i] = isQuot ? a / b : a % b;
      }
    }
    return VecCarrier.of(expected, out);
  }
}
