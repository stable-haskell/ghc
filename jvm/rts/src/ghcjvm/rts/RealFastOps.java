// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Exact-arithmetic {@code Ratio} worker fast paths: the {@code
 * $w$sreduce} / {@code $w$s%} / {@code $w$s$c+} cores shared by every
 * {@code Ratio} normalization (and every direct {@code integerGcd} /
 * {@code %} / {@code +} call) on machine-sized operands.
 *
 * <p>Each entry takes evaluated-or-not {@code Integer} operands plus the
 * {@code IS}/{@code IP}/{@code IN} constructor infos, runs the worker body
 * with the existing {@link BigNatOps} medium legs (pure-limb Stein GCD,
 * zero-box short/long Knuth division, {@link BigInteger} fallback), and
 * reports the unboxed pair through the fiber scratch registers {@code
 * f.r[0]}, {@code f.r[1]} (the {@code evalPairToScratch} discipline).
 * {@code false} declines to the normal imported call, which preserves
 * exact lazy forcing order, {@code divZeroError}, and canonical packing:
 * any unevaluated argument, any invalid shape, or the {@code d == 0}
 * normalization failure declines, so the fast path never raises and never
 * diverges. Forcing order matches each worker unfolding exactly ({@code
 * reduce}: {@code x} then {@code y}; {@code %}: {@code y} then {@code x};
 * {@code +}: {@code ww1}, {@code ww}, {@code ww3}, {@code ww2}).
 */
public final class RealFastOps {
  private RealFastOps() {}

  /**
   * {@code $w$sreduce x y}: declines on a zero denominator (the slow path
   * raises {@code ratioZeroDenominatorError}, exactly like {@code reduce _
   * 0}); otherwise {@code d = gcd(x, y)}, declining on {@code d == 0} (the
   * slow path raises {@code divZeroError}), otherwise {@code (x `quot` d,
   * y `quot` d)}. The denominator peek mirrors the worker (which cases on
   * the denominator first) and preserves forcing order: it evaluates
   * nothing, and thunks decline to the slow path. Non-canonical shapes
   * decline at {@code integerGcd} below.
   */
  public static boolean reducePairToScratch(
      Fiber f, Object x, Object y, Info isInfo, Info ipInfo, Info inInfo) {
    // See Note [Fused Exact-Ratio Reduce and Add] in BigNatOps: the fused
    // limb-direct reduce answers with exactly the two final packs; the
    // sequence below is the exact fallback for every declined shape.
    if (BigNatOps.integerReduceFused(f, x, y, isInfo, ipInfo, inInfo)) {
      return true;
    }
    Con cy = BigNatOps.unwrapEvaluatedCon(y);
    if (cy == null || BigNatOps.intSignOfValid(cy) == 0) {
      return false;
    }
    if (!BigNatOps.integerGcd(f, x, y, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object d = f.r[0];
    if (d instanceof Con.W1 w && w.w0 == 0L) {
      return false;
    }
    if (!BigNatOps.integerQuot(f, x, d, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object qx = f.r[0];
    if (!BigNatOps.integerQuot(f, y, d, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object qy = f.r[0];
    f.r[0] = qx;
    f.r[1] = qy;
    return true;
  }

  /**
   * {@code $w$s% x y}: {@code reduce (x * signum y) (abs y)} (the sign
   * product and absolute value use the same medium legs; {@code y == 0}
   * flows into {@code reduce(0, 0)}, which declines).
   */
  public static boolean percentPairToScratch(
      Fiber f, Object x, Object y, Info isInfo, Info ipInfo, Info inInfo) {
    // Peek-first: the unwrap below forces nothing, so the pinned forcing
    // order (y, then x) is unchanged, but an unevaluated y declines before
    // paying for the integerAbs leg (which would decline the same way).
    int sign = peekDenominatorSign(y, ipInfo, inInfo);
    if (sign == DECLINE) {
      return false;
    }
    if (!BigNatOps.integerAbs(f, y, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object ay = f.r[0];
    if (!BigNatOps.integerMul(f, x, BigNatOps.boxIS(f, sign, isInfo),
        isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object sx = f.r[0];
    return reducePairToScratch(f, sx, ay, isInfo, ipInfo, inInfo);
  }

  /** Sentinel for "unevaluated or misshapen denominator: decline". */
  private static final int DECLINE = Integer.MIN_VALUE;

  /**
   * Non-forcing denominator sign peek shared by the {@code %} leg (a single
   * {@code unwrapEvaluatedCon} instead of one inline per entry). Returns
   * {@link #DECLINE} for unevaluated or misshapen inputs, {@code 0} for a
   * zero denominator (which flows into {@code reduce} and declines there),
   * and {@code ±1} otherwise — exactly the sign the inlined branch computed.
   */
  private static int peekDenominatorSign(Object y, Info ipInfo, Info inInfo) {
    Con cy = BigNatOps.unwrapEvaluatedCon(y);
    if (cy == null) {
      return DECLINE;
    }
    if (cy instanceof Con.W1 w) {
      if (w.w0 == 0L) {
        return 0;
      }
      return w.w0 > 0L ? 1 : -1;
    }
    if (cy.info == ipInfo) {
      return 1;
    }
    if (cy.info == inInfo) {
      return -1;
    }
    return DECLINE;
  }

  /**
   * {@code $w$s$c+ ww ww1 ww2 ww3}: {@code reduce (ww*ww3 + ww2*ww1)
   * (ww1*ww3)} with the unfolding's forcing order ({@code ww1}, {@code ww},
   * {@code ww3}, {@code ww2}, where {@code ww=num1}, {@code ww1=den1},
   * {@code ww2=num2}, {@code ww3=den2} in {@code GHC.Internal.Real.$w$s$c+}).
   */
  public static boolean plusPairToScratch(Fiber f, Object ww, Object ww1,
      Object ww2, Object ww3, Info isInfo, Info ipInfo, Info inInfo) {
    // See Note [Fused Exact-Ratio Reduce and Add] in BigNatOps: the fused
    // denominator-cancelled add answers with exactly the two final packs;
    // the sequence below is the exact fallback for every declined shape.
    if (BigNatOps.ratioPlusFused(f, ww, ww1, ww2, ww3, isInfo, ipInfo, inInfo)) {
      return true;
    }
    if (!allEvaluated(ww, ww1, ww2, ww3)) {
      return false;
    }
    if (!BigNatOps.integerMul(f, ww, ww3, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object t1 = f.r[0];
    if (!BigNatOps.integerMul(f, ww2, ww1, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object t2 = f.r[0];
    if (!BigNatOps.integerAdd(f, t1, t2, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object n = f.r[0];
    if (!BigNatOps.integerMul(f, ww1, ww3, isInfo, ipInfo, inInfo)) {
      return false;
    }
    Object d = f.r[0];
    return reducePairToScratch(f, n, d, isInfo, ipInfo, inInfo);
  }

  // Phase-2 perf (w278): fused Double#/Float# fast entry points delegating
  // to DoubleFamily (single classify extraction, scalar decode, pinned
  // encode, direct Math transcendentals; no boxed arrays/objects).
  public static int doubleClass(long bits) { return DoubleFamily.doubleClass(bits); }
  public static int floatClass(int bits) { return DoubleFamily.floatClass(bits); }
  public static long decodeDoubleMantissa(long bits) { return DoubleFamily.decodeDoubleMantissa(bits); }
  public static long decodeDoubleExponent(long bits) { return DoubleFamily.decodeDoubleExponent(bits); }
  public static int decodeFloatMantissa(int bits) { return DoubleFamily.decodeFloatMantissa(bits); }
  public static int decodeFloatExponent(int bits) { return DoubleFamily.decodeFloatExponent(bits); }
  public static double encodeDouble(long m, long e) { return DoubleFamily.intEncodeDouble(m, e); }
  public static float encodeFloat(long m, long e) { return DoubleFamily.intEncodeFloat(m, e); }
  public static double exp(double x) { return DoubleFamily.exp(x); }
  public static double log(double x) { return DoubleFamily.log(x); }
  public static double sin(double x) { return DoubleFamily.sin(x); }
  public static double cos(double x) { return DoubleFamily.cos(x); }
  public static double sqrt(double x) { return DoubleFamily.sqrt(x); }
  public static double pow(double x, double y) { return DoubleFamily.pow(x, y); }

  /**
   * Shared non-forcing evaluated-shape probe for the {@code +} leg (one
   * outline instead of four inline unwraps per entry). The peek order
   * ({@code ww}, {@code ww1}, {@code ww2}, {@code ww3}) forces nothing, so
   * the pinned unfolding order is unchanged; any thunk declines.
   */
  // Phase-2 perf (w278): fused Double#/Float# fast entry points delegating
  // to DoubleFamily (single classify extraction, scalar decode, pinned
  // encode, direct Math transcendentals; no boxed arrays/objects).
  public static int doubleClass(long bits) { return DoubleFamily.doubleClass(bits); }
  public static int floatClass(int bits) { return DoubleFamily.floatClass(bits); }
  public static long decodeDoubleMantissa(long bits) { return DoubleFamily.decodeDoubleMantissa(bits); }
  public static long decodeDoubleExponent(long bits) { return DoubleFamily.decodeDoubleExponent(bits); }
  public static int decodeFloatMantissa(int bits) { return DoubleFamily.decodeFloatMantissa(bits); }
  public static int decodeFloatExponent(int bits) { return DoubleFamily.decodeFloatExponent(bits); }
  public static double encodeDouble(long m, long e) { return DoubleFamily.intEncodeDouble(m, e); }
  public static float encodeFloat(long m, long e) { return DoubleFamily.intEncodeFloat(m, e); }
  public static double exp(double x) { return DoubleFamily.exp(x); }
  public static double log(double x) { return DoubleFamily.log(x); }
  public static double sin(double x) { return DoubleFamily.sin(x); }
  public static double cos(double x) { return DoubleFamily.cos(x); }
  public static double sqrt(double x) { return DoubleFamily.sqrt(x); }
  public static double pow(double x, double y) { return DoubleFamily.pow(x, y); }

  private static boolean allEvaluated(Object ww, Object ww1, Object ww2, Object ww3) {
    // Peek order mirrors the unfolding's forcing order (ww1, ww, ww3, ww2);
    // peeks force nothing, so this is documentation, not semantics.
    return BigNatOps.unwrapEvaluatedCon(ww1) != null
        && BigNatOps.unwrapEvaluatedCon(ww) != null
        && BigNatOps.unwrapEvaluatedCon(ww3) != null
        && BigNatOps.unwrapEvaluatedCon(ww2) != null;
  }
}
