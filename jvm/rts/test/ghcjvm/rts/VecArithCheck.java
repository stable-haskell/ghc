// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteBuffer;

/**
 * Lane-semantics checks for the Goal 0024 SIMD-ARITH slice ({@link
 * VecArithOps} over the frozen F-VEC {@link VecCarrier} seam): per-kind and
 * per-width add/sub/mul/div/neg, integer wrap edges against an independent
 * {@link BigInteger} model, float/double IEEE 754 edge pins (exact small
 * values, classic constants, +-0, +-Inf, subnormals, division by zero),
 * negate extrema, full-width 64-lane cases, cross-lane independence,
 * result freshness, and fail-closed refusals.
 *
 * <p>Differential rule (scalar-model, coordinator-run heavy): NON-NaN lanes
 * (including +0, -0, +Inf, -Inf) are BIT-EXACT; NaN lanes compare {@code
 * isNaN} ONLY (payload/sign are hardware-defined, documented
 * target-defined). Every NaN check name below states the {@code
 * nan-isnan-only} rule explicitly.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -cp <rts-test-classes>
 * ghcjvm.rts.VecArithCheck} from the repository root.
 */
public final class VecArithCheck {
  private VecArithCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static VecCarrier carrier(VecCarrier.Kind kind, long... lanes) {
    return VecCarrier.of(kind, lanes);
  }

  private static VecCarrier broadcast(VecCarrier.Kind kind, long scalar) {
    return VecCarrier.broadcast(kind, scalar);
  }

  // ---- Independent integer model (BigInteger, never VecCarrier.canonical). ----

  private static BigInteger unsigned(long bits) {
    return new BigInteger(1, ByteBuffer.allocate(8).putLong(bits).array());
  }

  private static BigInteger laneValue(VecCarrier.Kind kind, long canonical) {
    if (!kind.signed && !kind.isFloat) {
      return unsigned(canonical);
    }
    return BigInteger.valueOf(canonical);
  }

  /** Wrap {@code v} modulo 2^elemBits into this kind's canonical form. */
  private static long wrapExpect(VecCarrier.Kind kind, BigInteger v) {
    BigInteger mod = BigInteger.ONE.shiftLeft(kind.elemBits);
    BigInteger t = v.mod(mod);
    if (kind.signed && kind.elemBits < 64 && t.testBit(kind.elemBits - 1)) {
      t = t.subtract(mod);
    }
    return t.longValue();
  }

  // ---- Float/double lane predicates. ----

  private static boolean isF32NaN(long lane) {
    return Float.isNaN(Float.intBitsToFloat((int) lane));
  }

  private static boolean isF64NaN(long lane) {
    return Double.isNaN(Double.longBitsToDouble(lane));
  }

  // ---- Integer wrap edges (known answers, smallest-lane kind per width). ----

  private static void intEdges() {
    // Int8 (I8x16): 127+1 wraps to -128; -128-1 wraps to 127; 16*16=256->0.
    VecCarrier.Kind k = VecCarrier.Kind.I8x16;
    check("i8-add-wrap",
        VecArithOps.add(k, broadcast(k, 127), broadcast(k, 1)).lane(0) == -128L);
    check("i8-sub-wrap",
        VecArithOps.sub(k, broadcast(k, -128), broadcast(k, 1)).lane(0) == 127L);
    check("i8-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 16), broadcast(k, 16)).lane(0) == 0L);
    check("i8-neg-min", VecArithOps.neg(k, broadcast(k, -128)).lane(0) == -128L);
    check("i8-neg-max", VecArithOps.neg(k, broadcast(k, 127)).lane(0) == -127L);
    // Int16 (I16x8).
    k = VecCarrier.Kind.I16x8;
    check("i16-add-wrap",
        VecArithOps.add(k, broadcast(k, 32767), broadcast(k, 1)).lane(0) == -32768L);
    check("i16-sub-wrap",
        VecArithOps.sub(k, broadcast(k, -32768), broadcast(k, 1)).lane(0) == 32767L);
    check("i16-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 256), broadcast(k, 256)).lane(0) == 0L);
    check("i16-neg-min", VecArithOps.neg(k, broadcast(k, -32768)).lane(0) == -32768L);
    // Int32 (I32x4).
    k = VecCarrier.Kind.I32x4;
    check("i32-add-wrap",
        VecArithOps.add(k, broadcast(k, 2147483647L), broadcast(k, 1)).lane(0)
            == (long) Integer.MIN_VALUE);
    check("i32-sub-wrap",
        VecArithOps.sub(k, broadcast(k, (long) Integer.MIN_VALUE), broadcast(k, 1)).lane(0)
            == 2147483647L);
    check("i32-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 65536), broadcast(k, 65536)).lane(0) == 0L);
    check("i32-neg-min",
        VecArithOps.neg(k, broadcast(k, (long) Integer.MIN_VALUE)).lane(0)
            == (long) Integer.MIN_VALUE);
    // Int64 (I64x2).
    k = VecCarrier.Kind.I64x2;
    check("i64-add-wrap",
        VecArithOps.add(k, broadcast(k, Long.MAX_VALUE), broadcast(k, 1)).lane(0)
            == Long.MIN_VALUE);
    check("i64-sub-wrap",
        VecArithOps.sub(k, broadcast(k, Long.MIN_VALUE), broadcast(k, 1)).lane(0)
            == Long.MAX_VALUE);
    check("i64-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 1L << 32), broadcast(k, 1L << 32)).lane(0) == 0L);
    check("i64-neg-min", VecArithOps.neg(k, broadcast(k, Long.MIN_VALUE)).lane(0) == Long.MIN_VALUE);
    check("i64-neg-max", VecArithOps.neg(k, broadcast(k, Long.MAX_VALUE)).lane(0) == Long.MIN_VALUE + 1);
    // Word8 (W8x16): 255+1->0; 0-1->255; negate(1)=255.
    k = VecCarrier.Kind.W8x16;
    check("w8-add-wrap",
        VecArithOps.add(k, broadcast(k, 255), broadcast(k, 1)).lane(0) == 0L);
    check("w8-sub-wrap",
        VecArithOps.sub(k, broadcast(k, 0), broadcast(k, 1)).lane(0) == 255L);
    check("w8-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 16), broadcast(k, 16)).lane(0) == 0L);
    // Word16 (W16x8).
    k = VecCarrier.Kind.W16x8;
    check("w16-add-wrap",
        VecArithOps.add(k, broadcast(k, 65535), broadcast(k, 1)).lane(0) == 0L);
    check("w16-sub-wrap",
        VecArithOps.sub(k, broadcast(k, 0), broadcast(k, 1)).lane(0) == 65535L);
    // Word32 (W32x4).
    k = VecCarrier.Kind.W32x4;
    check("w32-add-wrap",
        VecArithOps.add(k, broadcast(k, 0xFFFFFFFFL), broadcast(k, 1)).lane(0) == 0L);
    check("w32-sub-wrap",
        VecArithOps.sub(k, broadcast(k, 0), broadcast(k, 1)).lane(0) == 0xFFFFFFFFL);
    check("w32-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 65536), broadcast(k, 65536)).lane(0) == 0L);
    // Word64 (W64x2).
    k = VecCarrier.Kind.W64x2;
    check("w64-add-wrap",
        VecArithOps.add(k, broadcast(k, 0xFFFFFFFFFFFFFFFFL), broadcast(k, 1)).lane(0) == 0L);
    check("w64-sub-wrap",
        VecArithOps.sub(k, broadcast(k, 0), broadcast(k, 1)).lane(0) == 0xFFFFFFFFFFFFFFFFL);
    check("w64-mul-wrap",
        VecArithOps.mul(k, broadcast(k, 1L << 32), broadcast(k, 3L << 32)).lane(0) == 0L);
  }

  // ---- Integer sweep against the BigInteger model (all 24 int kinds). ----

  private static long lcg(long s) {
    return s * 6364136223846793005L + 1442695040888963407L;
  }

  private static void intSweep() {
    long seed = 0x123456789ABCDEFL;
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (kind.isFloat) {
        continue;
      }
      int n = kind.lanes;
      long[] a = new long[n];
      long[] b = new long[n];
      for (int i = 0; i < n; i++) {
        seed = lcg(seed);
        a[i] = seed;
        seed = lcg(seed);
        b[i] = seed;
      }
      // Fold raw inputs through the carrier once so the model starts from
      // the same canonical lanes the operator sees.
      VecCarrier x = carrier(kind, a);
      VecCarrier y = carrier(kind, b);
      VecCarrier sum = VecArithOps.add(kind, x, y);
      VecCarrier diff = VecArithOps.sub(kind, x, y);
      VecCarrier prod = VecArithOps.mul(kind, x, y);
      boolean okAdd = sum.kind() == kind;
      boolean okSub = diff.kind() == kind;
      boolean okMul = prod.kind() == kind;
      for (int i = 0; i < n; i++) {
        BigInteger va = laneValue(kind, x.lane(i));
        BigInteger vb = laneValue(kind, y.lane(i));
        okAdd &= sum.lane(i) == wrapExpect(kind, va.add(vb));
        okSub &= diff.lane(i) == wrapExpect(kind, va.subtract(vb));
        okMul &= prod.lane(i) == wrapExpect(kind, va.multiply(vb));
      }
      check("sweep-add-" + kind.name(), okAdd);
      check("sweep-sub-" + kind.name(), okSub);
      check("sweep-mul-" + kind.name(), okMul);
      if (kind.signed) {
        VecCarrier neg = VecArithOps.neg(kind, x);
        boolean okNeg = neg.kind() == kind;
        for (int i = 0; i < n; i++) {
          okNeg &= neg.lane(i) == wrapExpect(kind, laneValue(kind, x.lane(i)).negate());
        }
        check("sweep-neg-" + kind.name(), okNeg);
      }
    }
  }

  // ---- Float pins (binary32): exact values, classic constants, IEEE edges. ----

  private static void floatPins() {
    VecCarrier.Kind k = VecCarrier.Kind.F32x4;
    // Exact small values: 1.5+2.25=3.75; 5.5-2.0=3.5; 3.0*7.0=21.0.
    check("f32-add-exact", VecArithOps.add(k, 
        broadcast(k, 0x3FC00000L), broadcast(k, 0x40100000L)).lane(0) == 0x40700000L);
    check("f32-sub-exact", VecArithOps.sub(k, 
        broadcast(k, 0x40B00000L), broadcast(k, 0x40000000L)).lane(0) == 0x40600000L);
    check("f32-mul-exact", VecArithOps.mul(k, 
        broadcast(k, 0x40400000L), broadcast(k, 0x40E00000L)).lane(0) == 0x41A80000L);
    // Classic inexact constant: 0.1f + 0.2f = 0x3E99999A.
    check("f32-add-inexact-classic", VecArithOps.add(k, 
        broadcast(k, 0x3DCCCCCDL), broadcast(k, 0x3E4CCCCDL)).lane(0) == 0x3E99999AL);
    // Exact divisions: 1/2=0.5; 5/2=2.5; classic 1/3f=0x3EAAAAAB.
    check("f32-div-half", VecArithOps.div(k, 
        broadcast(k, 0x3F800000L), broadcast(k, 0x40000000L)).lane(0) == 0x3F000000L);
    check("f32-div-exact", VecArithOps.div(k, 
        broadcast(k, 0x40A00000L), broadcast(k, 0x40000000L)).lane(0) == 0x40200000L);
    check("f32-div-third-classic", VecArithOps.div(k, 
        broadcast(k, 0x3F800000L), broadcast(k, 0x40400000L)).lane(0) == 0x3EAAAAABL);
    // Division by zero: 1/+0=+Inf; -1/+0=-Inf; +0/+0=NaN(isNaN-only); +0/-0=NaN.
    check("f32-div-pos-zero-posinf", VecArithOps.div(k, 
        broadcast(k, 0x3F800000L), broadcast(k, 0x00000000L)).lane(0) == 0x7F800000L);
    check("f32-div-neg-zero-posinf", VecArithOps.div(k, 
        broadcast(k, 0xBF800000L), broadcast(k, 0x00000000L)).lane(0) == 0xFF800000L);
    check("f32-div-pos-zero-neginf", VecArithOps.div(k, 
        broadcast(k, 0x3F800000L), broadcast(k, 0x80000000L)).lane(0) == 0xFF800000L);
    check("f32-div-zero-zero-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.div(k, broadcast(k, 0x00000000L), broadcast(k, 0x00000000L)).lane(0)));
    check("f32-div-mixed-zero-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.div(k, broadcast(k, 0x00000000L), broadcast(k, 0x80000000L)).lane(0)));
    // Inf edges: +Inf+1=+Inf; +Inf + -Inf=NaN(isNaN-only); +Inf/+Inf=NaN(isNaN-only).
    check("f32-add-inf", VecArithOps.add(k, 
        broadcast(k, 0x7F800000L), broadcast(k, 0x3F800000L)).lane(0) == 0x7F800000L);
    check("f32-add-opposite-inf-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.add(k, broadcast(k, 0x7F800000L), broadcast(k, 0xFF800000L)).lane(0)));
    check("f32-div-inf-inf-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.div(k, broadcast(k, 0x7F800000L), broadcast(k, 0x7F800000L)).lane(0)));
    check("f32-div-zero-inf-poszero", VecArithOps.div(k, 
        broadcast(k, 0x00000000L), broadcast(k, 0x7F800000L)).lane(0) == 0x00000000L);
    // Signed zeros: +0 + -0 = +0 (round-to-nearest); -0 + -0 = -0; -0 * 1 = -0.
    check("f32-add-mixed-zero-poszero", VecArithOps.add(k, 
        broadcast(k, 0x00000000L), broadcast(k, 0x80000000L)).lane(0) == 0x00000000L);
    check("f32-add-negzero-negzero", VecArithOps.add(k, 
        broadcast(k, 0x80000000L), broadcast(k, 0x80000000L)).lane(0) == 0x80000000L);
    check("f32-mul-negzero", VecArithOps.mul(k, 
        broadcast(k, 0x80000000L), broadcast(k, 0x3F800000L)).lane(0) == 0x80000000L);
    // Overflow to infinity; subnormal edges: FLT_MIN/2 is exact; minSub^2 is +0.
    check("f32-mul-overflow-inf", VecArithOps.mul(k, 
        broadcast(k, 0x7F7FFFFFL), broadcast(k, 0x40000000L)).lane(0) == 0x7F800000L);
    check("f32-div-minnormal-half-subnormal", VecArithOps.div(k, 
        broadcast(k, 0x00800000L), broadcast(k, 0x40000000L)).lane(0) == 0x00400000L);
    check("f32-mul-minsub-squared-zero", VecArithOps.mul(k, 
        broadcast(k, 0x00000001L), broadcast(k, 0x00000001L)).lane(0) == 0x00000000L);
    // NaN propagation is isNaN-only on every template (qNaN operand here).
    check("f32-add-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.add(k, broadcast(k, 0x7FC00000L), broadcast(k, 0x3F800000L)).lane(0)));
    check("f32-sub-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.sub(k, broadcast(k, 0x3F800000L), broadcast(k, 0xFFC00000L)).lane(0)));
    check("f32-mul-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.mul(k, broadcast(k, 0x7FC00001L), broadcast(k, 0x40000000L)).lane(0)));
    check("f32-div-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.div(k, broadcast(k, 0x40000000L), broadcast(k, 0x7F800001L)).lane(0)));
    // Negate: -(+0)=-0; -(-0)=+0; -(+Inf)=-Inf; NaN->NaN(isNaN-only); -(1.0)=-1.0.
    check("f32-neg-poszero", VecArithOps.neg(k, broadcast(k, 0x00000000L)).lane(0) == 0x80000000L);
    check("f32-neg-negzero", VecArithOps.neg(k, broadcast(k, 0x80000000L)).lane(0) == 0x00000000L);
    check("f32-neg-inf", VecArithOps.neg(k, broadcast(k, 0x7F800000L)).lane(0) == 0xFF800000L);
    check("f32-neg-one", VecArithOps.neg(k, broadcast(k, 0x3F800000L)).lane(0) == 0xBF800000L);
    check("f32-neg-nan-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF32NaN(VecArithOps.neg(k, broadcast(k, 0x7FC00001L)).lane(0)));
    // Wider float kinds agree on broadcast lanes (F32x8, F32x16).
    for (VecCarrier.Kind w : new VecCarrier.Kind[] {VecCarrier.Kind.F32x8, VecCarrier.Kind.F32x16}) {
      VecCarrier r = VecArithOps.add(w, broadcast(w, 0x3FC00000L), broadcast(w, 0x40100000L));
      boolean all = r.kind() == w;
      for (int i = 0; i < w.lanes; i++) {
        all &= r.lane(i) == 0x40700000L;
      }
      check("f32-add-exact-" + w.name(), all);
      check("f32-div-zero-zero-" + w.name()
          + "-nan-isnan-only-payload-sign-hw-defined-target-defined",
          isF32NaN(VecArithOps.div(w, broadcast(w, 0L), broadcast(w, 0L)).lane(w.lanes - 1)));
    }
  }

  // ---- Double pins (binary64): mirror the binary32 battery. ----

  private static void doublePins() {
    VecCarrier.Kind k = VecCarrier.Kind.F64x2;
    check("f64-add-exact", VecArithOps.add(k, 
        broadcast(k, 0x3FF8000000000000L), broadcast(k, 0x4002000000000000L)).lane(0)
        == 0x400E000000000000L);
    check("f64-sub-exact", VecArithOps.sub(k, 
        broadcast(k, 0x4016000000000000L), broadcast(k, 0x4000000000000000L)).lane(0)
        == 0x400C000000000000L);
    check("f64-mul-exact", VecArithOps.mul(k, 
        broadcast(k, 0x4008000000000000L), broadcast(k, 0x401C000000000000L)).lane(0)
        == 0x4035000000000000L);
    // Classic inexact constant: 0.1 + 0.2 = 0x3FD3333333333334.
    check("f64-add-inexact-classic", VecArithOps.add(k, 
        broadcast(k, 0x3FB999999999999AL), broadcast(k, 0x3FC999999999999AL)).lane(0)
        == 0x3FD3333333333334L);
    check("f64-div-half", VecArithOps.div(k, 
        broadcast(k, 0x3FF0000000000000L), broadcast(k, 0x4000000000000000L)).lane(0)
        == 0x3FE0000000000000L);
    check("f64-div-third-classic", VecArithOps.div(k, 
        broadcast(k, 0x3FF0000000000000L), broadcast(k, 0x4008000000000000L)).lane(0)
        == 0x3FD5555555555555L);
    // Division by zero and Inf edges.
    check("f64-div-pos-zero-posinf", VecArithOps.div(k, 
        broadcast(k, 0x3FF0000000000000L), broadcast(k, 0x0000000000000000L)).lane(0)
        == 0x7FF0000000000000L);
    check("f64-div-neg-zero-posinf", VecArithOps.div(k, 
        broadcast(k, 0xBFF0000000000000L), broadcast(k, 0x0000000000000000L)).lane(0)
        == 0xFFF0000000000000L);
    check("f64-div-zero-zero-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.div(k, broadcast(k, 0L), broadcast(k, 0L)).lane(0)));
    check("f64-div-inf-inf-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.div(k, 
            broadcast(k, 0x7FF0000000000000L), broadcast(k, 0x7FF0000000000000L)).lane(0)));
    check("f64-add-opposite-inf-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.add(k, 
            broadcast(k, 0x7FF0000000000000L), broadcast(k, 0xFFF0000000000000L)).lane(0)));
    // Signed zeros, overflow, subnormal edges.
    check("f64-add-mixed-zero-poszero", VecArithOps.add(k, 
        broadcast(k, 0x0000000000000000L), broadcast(k, 0x8000000000000000L)).lane(0)
        == 0x0000000000000000L);
    check("f64-add-negzero-negzero", VecArithOps.add(k, 
        broadcast(k, 0x8000000000000000L), broadcast(k, 0x8000000000000000L)).lane(0)
        == 0x8000000000000000L);
    check("f64-mul-overflow-inf", VecArithOps.mul(k, 
        broadcast(k, 0x7FEFFFFFFFFFFFFFL), broadcast(k, 0x4000000000000000L)).lane(0)
        == 0x7FF0000000000000L);
    check("f64-div-minnormal-half-subnormal", VecArithOps.div(k, 
        broadcast(k, 0x0010000000000000L), broadcast(k, 0x4000000000000000L)).lane(0)
        == 0x0008000000000000L);
    check("f64-mul-minsub-squared-zero", VecArithOps.mul(k, 
        broadcast(k, 0x0000000000000001L), broadcast(k, 0x0000000000000001L)).lane(0)
        == 0x0000000000000000L);
    // NaN propagation is isNaN-only on every template.
    check("f64-add-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.add(k, 
            broadcast(k, 0x7FF8000000000000L), broadcast(k, 0x3FF0000000000000L)).lane(0)));
    check("f64-mul-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.mul(k, 
            broadcast(k, 0x7FF8000000000001L), broadcast(k, 0x4000000000000000L)).lane(0)));
    check("f64-div-nan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.div(k, 
            broadcast(k, 0x4000000000000000L), broadcast(k, 0xFFF0000000000001L)).lane(0)));
    // Negate edges.
    check("f64-neg-poszero", VecArithOps.neg(k, broadcast(k, 0L)).lane(0) == 0x8000000000000000L);
    check("f64-neg-negzero", VecArithOps.neg(k, broadcast(k, 0x8000000000000000L)).lane(0) == 0L);
    check("f64-neg-inf", VecArithOps.neg(k, broadcast(k, 0x7FF0000000000000L)).lane(0)
        == 0xFFF0000000000000L);
    check("f64-neg-nan-nan-isnan-only-payload-sign-hw-defined-target-defined",
        isF64NaN(VecArithOps.neg(k, broadcast(k, 0x7FF8000000000001L)).lane(0)));
    // Wider double kinds agree on broadcast lanes (F64x4, F64x8).
    for (VecCarrier.Kind w : new VecCarrier.Kind[] {VecCarrier.Kind.F64x4, VecCarrier.Kind.F64x8}) {
      VecCarrier r = VecArithOps.add(w,
          broadcast(w, 0x3FF8000000000000L), broadcast(w, 0x4002000000000000L));
      boolean all = r.kind() == w;
      for (int i = 0; i < w.lanes; i++) {
        all &= r.lane(i) == 0x400E000000000000L;
      }
      check("f64-add-exact-" + w.name(), all);
      check("f64-div-zero-zero-" + w.name()
          + "-nan-isnan-only-payload-sign-hw-defined-target-defined",
          isF64NaN(VecArithOps.div(w, broadcast(w, 0L), broadcast(w, 0L)).lane(w.lanes - 1)));
    }
  }

  // ---- Algebraic properties (non-circular: alignment/identity, not values). ----

  private static void properties() {
    // add/mul commute lane-wise on every kind (operands swapped, same lanes).
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      int n = kind.lanes;
      long[] a = new long[n];
      long[] b = new long[n];
      for (int i = 0; i < n; i++) {
        // Finite int lanes and finite float lanes (small integers are exact
        // in binary32/binary64); nothing here depends on NaN payloads.
        a[i] = kind.isFloat
            ? (kind.elemBits == 32 ? Float.floatToRawIntBits(1.5f + i) : Double.doubleToRawLongBits(1.5 + i))
            : (i * 3L + 1);
        b[i] = kind.isFloat
            ? (kind.elemBits == 32 ? Float.floatToRawIntBits(10.25f - 2 * i) : Double.doubleToRawLongBits(10.25 - 2 * i))
            : (i * 7L + 2);
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier y = carrier(kind, b);
      check("commute-add-" + kind.name(), VecArithOps.add(kind, x, y).equals(VecArithOps.add(kind, y, x)));
      check("commute-mul-" + kind.name(), VecArithOps.mul(kind, x, y).equals(VecArithOps.mul(kind, y, x)));
    }
    // x - x is the all-+0 vector on finite lanes (int: all-zero).
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      int n = kind.lanes;
      long[] a = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = kind.isFloat ? (kind.elemBits == 32 ? 0x40400000L + i : 0x4008000000000000L + i) : (i + 1);
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier zero = VecArithOps.sub(kind, x, x);
      boolean all = zero.kind() == kind;
      for (int i = 0; i < n; i++) {
        // Finite lanes only: x - x is +0 exactly (Sterbenz-free identity:
        // identical operands subtract to +0 in round-to-nearest).
        all &= zero.lane(i) == 0L;
      }
      check("sub-self-zero-" + kind.name(), all);
    }
    // x / x is the all-1.0 vector on finite nonzero lanes (all 6 float kinds).
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (!kind.isFloat) {
        continue;
      }
      int n = kind.lanes;
      long[] a = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = kind.elemBits == 32 ? 0x40400000L + 97L * i : 0x4008000000000000L + 97L * i;
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier one = VecArithOps.div(kind, x, x);
      long expect = kind.elemBits == 32 ? 0x3F800000L : 0x3FF0000000000000L;
      boolean all = one.kind() == kind;
      for (int i = 0; i < n; i++) {
        all &= one.lane(i) == expect;
      }
      check("div-self-one-" + kind.name(), all);
    }
    // neg(neg(x)) is x bit-exact on non-NaN lanes (all 18 signed kinds).
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (!kind.signed && !kind.isFloat) {
        continue;
      }
      int n = kind.lanes;
      long[] a = new long[n];
      for (int i = 0; i < n; i++) {
        if (kind.isFloat) {
          long[] pats = kind.elemBits == 32
              ? new long[] {0x00000000L, 0x80000000L, 0x3F800000L, 0x7F800000L, 0xFF800000L,
                  0x00000001L, 0x7F7FFFFFL, 0x4B3D8365L}
              : new long[] {0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L,
                  0x7FF0000000000000L, 0xFFF0000000000000L, 0x0000000000000001L,
                  0x7FEFFFFFFFFFFFFFL, 0x4123D8365A1B2C3DL};
          a[i] = pats[i % pats.length];
        } else {
          a[i] = i * 0x9E3779B97F4A7C15L + 0x12345L;
        }
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier back = VecArithOps.neg(kind, VecArithOps.neg(kind, x));
      check("neg-neg-identity-" + kind.name(), back.equals(x));
    }
  }

  // ---- Full-width 64-lane (and other wide) cases: every lane verified. ----

  private static void fullWidth() {
    // I8x64 / W8x64 add with distinct per-lane values vs the BigInteger model.
    for (VecCarrier.Kind kind : new VecCarrier.Kind[] {VecCarrier.Kind.I8x64, VecCarrier.Kind.W8x64}) {
      int n = kind.lanes;
      check("fullwidth-lanes-" + kind.name(), n == 64);
      long[] a = new long[n];
      long[] b = new long[n];
      long seed = 0xFEDCBA9876543210L;
      for (int i = 0; i < n; i++) {
        seed = lcg(seed);
        a[i] = seed ^ (i * 0x0101010101010101L);
        seed = lcg(seed);
        b[i] = seed + i;
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier y = carrier(kind, b);
      VecCarrier sum = VecArithOps.add(kind, x, y);
      boolean all = sum.kind() == kind;
      for (int i = 0; i < n; i++) {
        all &= sum.lane(i)
            == wrapExpect(kind, laneValue(kind, x.lane(i)).add(laneValue(kind, y.lane(i))));
      }
      check("fullwidth-add-" + kind.name(), all);
    }
    // W16x32 / I16x32 mul full width vs the model.
    for (VecCarrier.Kind kind : new VecCarrier.Kind[] {VecCarrier.Kind.W16x32, VecCarrier.Kind.I16x32}) {
      int n = kind.lanes;
      long[] a = new long[n];
      long[] b = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = i * 1000L + 3;
        b[i] = 65537L - i;
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier y = carrier(kind, b);
      VecCarrier prod = VecArithOps.mul(kind, x, y);
      boolean all = prod.kind() == kind;
      for (int i = 0; i < n; i++) {
        all &= prod.lane(i)
            == wrapExpect(kind, laneValue(kind, x.lane(i)).multiply(laneValue(kind, y.lane(i))));
      }
      check("fullwidth-mul-" + kind.name(), all);
    }
    // W64x8 / I64x8 sub full width vs the model.
    for (VecCarrier.Kind kind : new VecCarrier.Kind[] {VecCarrier.Kind.W64x8, VecCarrier.Kind.I64x8}) {
      int n = kind.lanes;
      long[] a = new long[n];
      long[] b = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = 0x0102030405060708L * (i + 1);
        b[i] = 0x0F0E0D0C0B0A0908L ^ (i * 0x1111111111111111L);
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier y = carrier(kind, b);
      VecCarrier diff = VecArithOps.sub(kind, x, y);
      boolean all = diff.kind() == kind;
      for (int i = 0; i < n; i++) {
        all &= diff.lane(i)
            == wrapExpect(kind, laneValue(kind, x.lane(i)).subtract(laneValue(kind, y.lane(i))));
      }
      check("fullwidth-sub-" + kind.name(), all);
    }
    // F32x16 / F64x8 div full width: x/x is all-1.0 on finite nonzero lanes.
    for (VecCarrier.Kind kind : new VecCarrier.Kind[] {VecCarrier.Kind.F32x16, VecCarrier.Kind.F64x8}) {
      int n = kind.lanes;
      long[] a = new long[n];
      for (int i = 0; i < n; i++) {
        a[i] = kind.elemBits == 32 ? 0x40400000L + 1009L * i : 0x4008000000000000L + 1009L * i;
      }
      VecCarrier x = carrier(kind, a);
      VecCarrier one = VecArithOps.div(kind, x, x);
      long expect = kind.elemBits == 32 ? 0x3F800000L : 0x3FF0000000000000L;
      boolean all = one.kind() == kind;
      for (int i = 0; i < n; i++) {
        all &= one.lane(i) == expect;
      }
      check("fullwidth-div-self-one-" + kind.name(), all);
    }
  }

  // ---- Cross-lane independence: a one-lane perturbation moves one lane. ----

  private static void crossLane() {
    VecCarrier.Kind[] kinds = {
        VecCarrier.Kind.I32x4, VecCarrier.Kind.W8x64,
        VecCarrier.Kind.F32x8, VecCarrier.Kind.F64x4,
    };
    for (VecCarrier.Kind kind : kinds) {
      int n = kind.lanes;
      long base = kind.isFloat ? (kind.elemBits == 32 ? 0x40400000L : 0x4008000000000000L) : 5L;
      long bump = kind.isFloat ? (kind.elemBits == 32 ? 0x40800000L : 0x4010000000000000L) : 7L;
      VecCarrier x = broadcast(kind, base);
      VecCarrier y = broadcast(kind, base);
      int at = n - 1;
      VecCarrier xp = x.withLane(at, bump);
      VecCarrier before = VecArithOps.add(kind, x, y);
      VecCarrier after = VecArithOps.add(kind, xp, y);
      boolean only = after.kind() == kind;
      for (int i = 0; i < n; i++) {
        only &= (i == at) ? after.lane(i) != before.lane(i) : after.lane(i) == before.lane(i);
      }
      check("crosslane-add-" + kind.name(), only);
      // Same for negate (unary): perturbing one input lane moves one output
      // lane. Unsigned kinds have no negate#; run this arm only where it exists.
      if (kind.signed || kind.isFloat) {
        VecCarrier nbefore = VecArithOps.neg(kind, x);
        VecCarrier nafter = VecArithOps.neg(kind, xp);
        boolean nonly = nafter.kind() == kind;
        for (int i = 0; i < n; i++) {
          nonly &= (i == at) ? nafter.lane(i) != nbefore.lane(i) : nafter.lane(i) == nbefore.lane(i);
        }
        check("crosslane-neg-" + kind.name(), nonly);
      }
    }
  }

  // ---- Freshness: inputs untouched, results fresh. ----

  private static void freshness() {
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      VecCarrier x = broadcast(kind, kind.isFloat ? 0x40400000L : 11L);
      VecCarrier y = broadcast(kind, kind.isFloat ? 0x40000000L : 13L);
      VecCarrier xCopy = broadcast(kind, kind.isFloat ? 0x40400000L : 11L);
      VecCarrier yCopy = broadcast(kind, kind.isFloat ? 0x40000000L : 13L);
      VecCarrier r = VecArithOps.mul(kind, x, y);
      check("fresh-mul-" + kind.name(),
          r != x && r != y && x.equals(xCopy) && y.equals(yCopy) && r.kind() == kind);
    }
    VecCarrier f = broadcast(VecCarrier.Kind.F32x4, 0x40400000L);
    VecCarrier fCopy = broadcast(VecCarrier.Kind.F32x4, 0x40400000L);
    VecCarrier d = VecArithOps.div(VecCarrier.Kind.F32x4, f, f);
    check("fresh-div", d != f && f.equals(fCopy));
    VecCarrier s = broadcast(VecCarrier.Kind.I32x4, 9L);
    VecCarrier sCopy = broadcast(VecCarrier.Kind.I32x4, 9L);
    VecCarrier g = VecArithOps.neg(VecCarrier.Kind.I32x4, s);
    check("fresh-neg", g != s && s.equals(sCopy));
  }

  // ---- Fail-closed refusals with exact messages. ----

  private static void expectIllegal(String name, Runnable action, String fragment) {
    try {
      action.run();
    } catch (IllegalArgumentException ex) {
      if (ex.getMessage() != null && ex.getMessage().contains(fragment)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": wrong message: " + ex.getMessage());
    }
    throw new AssertionError(name + ": no refusal");
  }

  private static void refusals() {
    VecCarrier i8 = broadcast(VecCarrier.Kind.I8x16, 1L);
    VecCarrier i8w = broadcast(VecCarrier.Kind.I8x32, 1L);
    VecCarrier f32 = broadcast(VecCarrier.Kind.F32x4, 0x3F800000L);
    VecCarrier f64 = broadcast(VecCarrier.Kind.F64x2, 0x3FF0000000000000L);
    // Foreign/null through the typed entries (expected kind first).
    expectIllegal("refuse-add-null",
        () -> VecArithOps.add(VecCarrier.Kind.I8x16, null, i8), "not a VecCarrier");
    expectIllegal("refuse-add-foreign",
        () -> VecArithOps.add(VecCarrier.Kind.I8x16, "nope", i8), "not a VecCarrier");
    expectIllegal("refuse-add-foreign-right",
        () -> VecArithOps.add(VecCarrier.Kind.I8x16, i8, 42L), "not a VecCarrier");
    expectIllegal("refuse-add-null-expected",
        () -> VecArithOps.add(null, i8, i8), "expected kind is null");
    // Mismatching x/y under a typed entry refuses at the expected-kind gate.
    expectIllegal("refuse-sub-kind-mismatch",
        () -> VecArithOps.sub(VecCarrier.Kind.I8x16, i8, i8w), "expected I8x16 but got");
    expectIllegal("refuse-mul-kind-mismatch",
        () -> VecArithOps.mul(VecCarrier.Kind.F32x4, f32, f64), "expected F32x4 but got");
    // Same wrong kind on BOTH operands (mismatching x/y alone cannot catch
    // this): Int-vs-Word at the same count/width ...
    expectIllegal("refuse-add-same-wrong-kind-word", () -> VecArithOps.add(VecCarrier.Kind.I8x16,
        broadcast(VecCarrier.Kind.W8x16, 1L), broadcast(VecCarrier.Kind.W8x16, 2L)),
        "expected I8x16 but got W8x16");
    // ... Int-vs-F32 at the same count/width ...
    expectIllegal("refuse-sub-same-wrong-kind-f32", () -> VecArithOps.sub(VecCarrier.Kind.I32x4,
        broadcast(VecCarrier.Kind.F32x4, 0x3F800000L), broadcast(VecCarrier.Kind.F32x4, 0x40000000L)),
        "expected I32x4 but got F32x4");
    // ... and wrong count/width (concrete wrong-Kind product refusal probe).
    expectIllegal("refuse-mul-same-wrong-kind-width", () -> VecArithOps.mul(VecCarrier.Kind.I8x16,
        broadcast(VecCarrier.Kind.I8x32, 1L), broadcast(VecCarrier.Kind.I8x32, 2L)),
        "expected I8x16 but got I8x32");
    // Divide domain gates through the typed entries (operands match the
    // expected int/word kind, so the float/double domain names the refusal).
    expectIllegal("refuse-div-int",
        () -> VecArithOps.div(VecCarrier.Kind.I8x16, i8, i8), "not a float/double vector");
    expectIllegal("refuse-div-word", () -> VecArithOps.div(VecCarrier.Kind.W64x2,
        broadcast(VecCarrier.Kind.W64x2, 1L), broadcast(VecCarrier.Kind.W64x2, 2L)),
        "not a float/double vector");
    expectIllegal("refuse-div-kind-mismatch",
        () -> VecArithOps.div(VecCarrier.Kind.F32x4, f32, f64), "expected F32x4 but got");
    // Negate: wrong-kind unary probe plus unsigned domain probes.
    expectIllegal("refuse-neg-expected-kind", () -> VecArithOps.neg(VecCarrier.Kind.I8x16,
        broadcast(VecCarrier.Kind.I32x4, 1L)), "expected I8x16 but got I32x4");
    expectIllegal("refuse-neg-unsigned-w8", () -> VecArithOps.neg(VecCarrier.Kind.W8x16,
        broadcast(VecCarrier.Kind.W8x16, 1L)), "is unsigned");
    expectIllegal("refuse-neg-unsigned-w16", () -> VecArithOps.neg(VecCarrier.Kind.W16x8,
        broadcast(VecCarrier.Kind.W16x8, 1L)), "is unsigned");
    expectIllegal("refuse-neg-unsigned-w32", () -> VecArithOps.neg(VecCarrier.Kind.W32x4,
        broadcast(VecCarrier.Kind.W32x4, 1L)), "is unsigned");
    expectIllegal("refuse-neg-unsigned-w64", () -> VecArithOps.neg(VecCarrier.Kind.W64x2,
        broadcast(VecCarrier.Kind.W64x2, 1L)), "is unsigned");
    expectIllegal("refuse-neg-null",
        () -> VecArithOps.neg(VecCarrier.Kind.I8x16, null), "not a VecCarrier");
    expectIllegal("refuse-neg-foreign",
        () -> VecArithOps.neg(VecCarrier.Kind.I8x16, new Object()), "not a VecCarrier");
  }

  // ---- Focused mixed-lane edge design (selector traverses full corpus). ----
  //
  // The compiled edge program (VecArithEdges.hs / VecArithEdgeVector.hs,
  // coordinator heavy) divides exactly these selector-rotated operand
  // lanes; these pins verify the DESIGN against the real divide kernels
  // narrowly. Selector s lane i runs corpus case (i + s) mod 10: cases
  // 0/8/9 are NaN outputs (isNaN-only; +0/+0, qNaN/2, sNaN/2), case 1 +0,
  // case 2 +subnormal, case 3 +Inf, case 4 exact 1.5, case 5 -Inf
  // (1/-0), case 6 -subnormal, case 7 -0 (1/-Inf). Every tier traverses
  // the full 10-case corpus across its 10 selector observations, so the
  // narrow F64x2 shape sees zero/subnormal/infinity/NaN patterns across
  // selectors, not just the two cases one fixed observation could hold.

  private static void edgeDesign() {
    VecCarrier.Kind[] tiers = {
        VecCarrier.Kind.F32x4, VecCarrier.Kind.F64x2, VecCarrier.Kind.F32x8,
        VecCarrier.Kind.F64x4, VecCarrier.Kind.F32x16, VecCarrier.Kind.F64x8,
    };
    // Corpus operand pairs per case: [+0/+0, 1/+Inf, +minN/2, 1/+0, 3/2,
    // 1/-0, -minN/2, 1/-Inf, qNaN/2, sNaN/2].
    long[] ca32 = {0x00000000L, 0x3F800000L, 0x00800000L, 0x3F800000L, 0x40400000L,
        0x3F800000L, 0x80800000L, 0x3F800000L, 0x7FC00000L, 0x7F800001L};
    long[] cb32 = {0x00000000L, 0x7F800000L, 0x40000000L, 0x00000000L, 0x40000000L,
        0x80000000L, 0x40000000L, 0xFF800000L, 0x40000000L, 0x40000000L};
    long[] ca64 = {0x0000000000000000L, 0x3FF0000000000000L, 0x0010000000000000L,
        0x3FF0000000000000L, 0x4008000000000000L, 0x3FF0000000000000L,
        0x8010000000000000L, 0x3FF0000000000000L, 0x7FF8000000000000L,
        0x7FF0000000000001L};
    long[] cb64 = {0x0000000000000000L, 0x7FF0000000000000L, 0x4000000000000000L,
        0x0000000000000000L, 0x4000000000000000L, 0x8000000000000000L,
        0x4000000000000000L, 0xFFF0000000000000L, 0x4000000000000000L,
        0x4000000000000000L};
    for (int t = 0; t < tiers.length; t++) {
      VecCarrier.Kind k = tiers[t];
      boolean f32 = k.elemBits == 32;
      long[] ca = f32 ? ca32 : ca64;
      long[] cb = f32 ? cb32 : cb64;
      int n = k.lanes;
      for (int s = 0; s < 10; s++) {
        long[] a = new long[n];
        long[] b = new long[n];
        int[] cs = new int[n];
        for (int i = 0; i < n; i++) {
          cs[i] = (i + s) % 10;
          a[i] = ca[cs[i]];
          b[i] = cb[cs[i]];
        }
        VecCarrier r = VecArithOps.div(k, carrier(k, a), carrier(k, b));
        check("edge-t" + t + "-s" + s + "-kind-" + k.name(), r.kind() == k);
        for (int i = 0; i < n; i++) {
          long lane = r.lane(i);
          String tag = "edge-t" + t + "-s" + s + "-lane" + i;
          switch (cs[i]) {
            case 0:
              check(tag + "-nan-isnan-only-payload-sign-hw-defined-target-defined",
                  f32 ? isF32NaN(lane) : isF64NaN(lane));
              break;
            case 1:
              check(tag + "-poszero", lane == 0L);
              break;
            case 2:
              check(tag + "-possubnormal",
                  lane == (f32 ? 0x00400000L : 0x0008000000000000L));
              break;
            case 3:
              check(tag + "-posinf",
                  lane == (f32 ? 0x7F800000L : 0x7FF0000000000000L));
              break;
            case 4:
              check(tag + "-one-half",
                  lane == (f32 ? 0x3FC00000L : 0x3FF8000000000000L));
              break;
            case 5:
              check(tag + "-neginf",
                  lane == (f32 ? 0xFF800000L : 0xFFF0000000000000L));
              break;
            case 6:
              check(tag + "-negsubnormal",
                  lane == (f32 ? 0x80400000L : 0x8008000000000000L));
              break;
            case 7:
              check(tag + "-negzero",
                  lane == (f32 ? 0x80000000L : 0x8000000000000000L));
              break;
            case 8:
              check(tag + "-qnan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
                  f32 ? isF32NaN(lane) : isF64NaN(lane));
              break;
            default:
              check(tag + "-snan-operand-nan-isnan-only-payload-sign-hw-defined-target-defined",
                  f32 ? isF32NaN(lane) : isF64NaN(lane));
              break;
          }
        }
      }
    }
  }

  public static void main(String[] args) {
    intEdges();
    intSweep();
    floatPins();
    doublePins();
    edgeDesign();
    properties();
    fullWidth();
    crossLane();
    freshness();
    refusals();
    System.out.println("vecarith-checks " + checks);
  }
}
