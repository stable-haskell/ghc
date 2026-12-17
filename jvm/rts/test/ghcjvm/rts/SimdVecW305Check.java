// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.Random;

/**
 * W305 audit checks for the SIMD vector RTS legs (GHC 9.14 primop parity):
 * unsigned Word8/16/32/64 division-remainder edges, width-masking
 * canonicalization (the long-shift truncations behind narrow lanes),
 * IEEE signed-zero/NaN min-max and FMA rows, raw-bit float negation,
 * unaligned little-endian ByteArray transfers with atomic bounds refusal,
 * and VecStructOps insert/shuffle/lane boundaries.
 *
 * <p>Oracles are independent of the implementation paths: BigInteger for
 * integral division, BigDecimal exact products for FMA single rounding,
 * and hand-derived IEEE sign rules for signed zeros.
 */
public final class SimdVecW305Check {
  private SimdVecW305Check() {}

  private static int checks;
  private static int failures;

  private static void check(String name, boolean ok) {
    checks++;
    if (!ok) {
      failures++;
      System.out.println("FAIL " + name);
    } else {
      System.out.println("ok " + name);
    }
  }

  private static void eq(String name, long got, long want) {
    check(name + " got=" + got + " want=" + want, got == want);
  }

  private static long[] filled(VecCarrier.Kind kind, long v) {
    long[] out = new long[kind.lanes];
    Arrays.fill(out, VecCarrier.canonical(kind, v));
    return out;
  }

  private static BigInteger laneVal(VecCarrier.Kind kind, long lane) {
    if (kind.signed || kind.elemBits < 64 || lane >= 0) {
      return BigInteger.valueOf(lane);
    }
    return BigInteger.valueOf(lane).add(BigInteger.ONE.shiftLeft(64));
  }

  private static long wrap(VecCarrier.Kind kind, BigInteger v) {
    if (kind.elemBits == 64) {
      return v.longValue();
    }
    BigInteger mod = BigInteger.ONE.shiftLeft(kind.elemBits);
    BigInteger r = v.mod(mod);
    if (kind.signed && r.compareTo(BigInteger.ONE.shiftLeft(kind.elemBits - 1)) >= 0) {
      r = r.subtract(mod);
    }
    return r.longValue();
  }

  /** Unsigned div/rem across widths, sign-bit divisors, signed MIN/-1. */
  private static void integralEdges() {
    VecCarrier.Kind[] unsigned = {
      VecCarrier.Kind.W8x16, VecCarrier.Kind.W16x8, VecCarrier.Kind.W32x4, VecCarrier.Kind.W64x2
    };
    for (int u = 0; u < unsigned.length; u++) {
      VecCarrier.Kind kind = unsigned[u];
      long max = kind.elemBits == 64 ? -1L : (1L << kind.elemBits) - 1L;
      long[] xs = filled(kind, max);
      long[] ys = filled(kind, max);
      VecCarrier x = VecCarrier.of(kind, xs);
      VecCarrier y = VecCarrier.of(kind, ys);
      eq("w305-" + kind + "-max-div-max-q", VecIntegralOps.quot(kind, x, y).lane(0), 1L);
      eq("w305-" + kind + "-max-div-max-r", VecIntegralOps.rem(kind, x, y).lane(0), 0L);
      long half = kind.elemBits == 64 ? 0x8000_0000_0000_0000L : 1L << (kind.elemBits - 1);
      VecCarrier hi = VecCarrier.of(kind, filled(kind, half));
      VecCarrier one = VecCarrier.of(kind, filled(kind, 1L));
      eq("w305-" + kind + "-signbit-div1-q", VecIntegralOps.quot(kind, hi, one).lane(0),
          VecCarrier.canonical(kind, half));
    }
    // Sign-bit divisor: 2^31 / (2^31 - 1) == 1 rem 1 in unsigned W32.
    VecCarrier.Kind w32 = VecCarrier.Kind.W32x4;
    VecCarrier a = VecCarrier.of(w32, filled(w32, 0x8000_0000L));
    VecCarrier b = VecCarrier.of(w32, filled(w32, 0x7fff_ffffL));
    eq("w305-w32-signbit-quot", VecIntegralOps.quot(w32, a, b).lane(0), 1L);
    eq("w305-w32-signbit-rem", VecIntegralOps.rem(w32, a, b).lane(0), 1L);
    // Signed MIN / -1 wraps per width; remainder 0.
    VecCarrier.Kind[] signed = {
      VecCarrier.Kind.I8x16, VecCarrier.Kind.I16x8, VecCarrier.Kind.I32x4, VecCarrier.Kind.I64x2
    };
    long[] mins = {-128L, -32768L, -2147483648L, Long.MIN_VALUE};
    for (int s = 0; s < signed.length; s++) {
      VecCarrier.Kind kind = signed[s];
      VecCarrier mn = VecCarrier.of(kind, filled(kind, mins[s]));
      VecCarrier neg1 = VecCarrier.of(kind, filled(kind, -1L));
      eq("w305-" + kind + "-min-div-neg1-q", VecIntegralOps.quot(kind, mn, neg1).lane(0), mins[s]);
      eq("w305-" + kind + "-min-div-neg1-r", VecIntegralOps.rem(kind, mn, neg1).lane(0), 0L);
    }
    // Random BigInteger oracle sweep over every integral kind.
    Random rnd = new Random(305L);
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (kind.isFloat) {
        continue;
      }
      for (int trial = 0; trial < 20; trial++) {
        long[] xs = new long[kind.lanes];
        long[] ys = new long[kind.lanes];
        for (int i = 0; i < kind.lanes; i++) {
          xs[i] = VecCarrier.canonical(kind, rnd.nextLong());
          long yv = VecCarrier.canonical(kind, rnd.nextLong());
          ys[i] = yv == 0L ? VecCarrier.canonical(kind, 1L) : yv;
        }
        VecCarrier x = VecCarrier.of(kind, xs);
        VecCarrier y = VecCarrier.of(kind, ys);
        VecCarrier q = VecIntegralOps.quot(kind, x, y);
        VecCarrier r = VecIntegralOps.rem(kind, x, y);
        for (int i = 0; i < kind.lanes; i++) {
          eq("w305-fuzz-" + kind + "-" + trial + "-" + i + "-q", q.lane(i),
              wrap(kind, laneVal(kind, xs[i]).divide(laneVal(kind, ys[i]))));
          eq("w305-fuzz-" + kind + "-" + trial + "-" + i + "-r", r.lane(i),
              wrap(kind, laneVal(kind, xs[i]).remainder(laneVal(kind, ys[i]))));
        }
      }
    }
    // Zero divisor refuses synchronously, before any result.
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    long[] ys = filled(w8, 3L);
    ys[w8.lanes - 1] = 0L;
    boolean refused = false;
    try {
      VecIntegralOps.quot(w8, VecCarrier.of(w8, filled(w8, 9L)), VecCarrier.of(w8, ys));
    } catch (ArithmeticException expected) {
      refused = true;
    }
    check("w305-integral-zero-divisor-refused", refused);
  }

  /** Width-masking canonicalization behind narrow-lane arithmetic. */
  private static void widthWrap() {
    VecCarrier.Kind i8 = VecCarrier.Kind.I8x16;
    eq("w305-i8-mul-wrap", VecArithOps.mul(i8,
        VecCarrier.of(i8, filled(i8, 100L)), VecCarrier.of(i8, filled(i8, 3L))).lane(0), 44L);
    eq("w305-i8-neg-min", VecArithOps.neg(i8,
        VecCarrier.of(i8, filled(i8, -128L))).lane(0), -128L);
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    eq("w305-w8-mul-wrap", VecArithOps.mul(w8,
        VecCarrier.of(w8, filled(w8, 200L)), VecCarrier.of(w8, filled(w8, 2L))).lane(0), 144L);
    VecCarrier.Kind i32 = VecCarrier.Kind.I32x4;
    eq("w305-i32-add-wrap", VecArithOps.add(i32,
        VecCarrier.of(i32, filled(i32, 2147483647L)),
        VecCarrier.of(i32, filled(i32, 1L))).lane(0), -2147483648L);
    VecCarrier.Kind w64 = VecCarrier.Kind.W64x2;
    eq("w305-w64-add-wrap", VecArithOps.add(w64,
        VecCarrier.of(w64, filled(w64, -1L)), VecCarrier.of(w64, filled(w64, 1L))).lane(0), 0L);
    boolean negRefused = false;
    try {
      VecArithOps.neg(w8, VecCarrier.of(w8, filled(w8, 1L)));
    } catch (IllegalArgumentException expected) {
      negRefused = true;
    }
    check("w305-neg-unsigned-refused", negRefused);
    boolean divRefused = false;
    try {
      VecArithOps.div(i32, VecCarrier.of(i32, filled(i32, 4L)),
          VecCarrier.of(i32, filled(i32, 2L)));
    } catch (IllegalArgumentException expected) {
      divRefused = true;
    }
    check("w305-div-int-refused", divRefused);
  }

  /** Regression: float negate is a raw sign flip (sNaN payloads exact). */
  private static void floatNegateBits() {
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    long[] sn32 = {0x7f80_0001L, 0x7fc1_2345L, 0x8000_0000L, 0L};
    VecCarrier n32 = VecArithOps.neg(f32, VecCarrier.of(f32, sn32));
    long[] want32 = {0xff80_0001L, 0xffc1_2345L, 0L, 0x8000_0000L};
    for (int i = 0; i < 4; i++) {
      eq("w305-f32-neg-bits-" + i, n32.lane(i), want32[i]);
    }
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    long[] sn64 = {0x7ff0_0000_0000_0001L, 0x7ff8_1234_5678_9abcL};
    VecCarrier n64 = VecArithOps.neg(f64, VecCarrier.of(f64, sn64));
    eq("w305-f64-neg-snan", n64.lane(0), 0xfff0_0000_0000_0001L);
    eq("w305-f64-neg-qnan", n64.lane(1), 0xfff8_1234_5678_9abcL);
  }

  /** IEEE signed-zero rows and NaN classification for float min/max. */
  private static void minMaxEdges() {
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    long pz = 0L;
    long nz = 0x8000_0000_0000_0000L;
    VecCarrier pos = VecCarrier.broadcast(f64, pz);
    VecCarrier neg = VecCarrier.broadcast(f64, nz);
    eq("w305-f64-min-negpos", VecMinMaxOps.minMax(f64, false, neg, pos).lane(0), nz);
    eq("w305-f64-max-negpos", VecMinMaxOps.minMax(f64, true, neg, pos).lane(0), pz);
    eq("w305-f64-min-posneg", VecMinMaxOps.minMax(f64, false, pos, neg).lane(0), nz);
    eq("w305-f64-max-posneg", VecMinMaxOps.minMax(f64, true, pos, neg).lane(0), pz);
    eq("w305-f64-min-bothneg", VecMinMaxOps.minMax(f64, false, neg, neg).lane(0), nz);
    eq("w305-f64-max-bothpos", VecMinMaxOps.minMax(f64, true, pos, pos).lane(0), pz);
    VecCarrier.Kind f32 = VecCarrier.Kind.F32x4;
    VecCarrier p32 = VecCarrier.broadcast(f32, 0L);
    VecCarrier n32 = VecCarrier.broadcast(f32, 0x8000_0000L);
    eq("w305-f32-min-mixed", VecMinMaxOps.minMax(f32, false, p32, n32).lane(0), 0x8000_0000L);
    eq("w305-f32-max-mixed", VecMinMaxOps.minMax(f32, true, p32, n32).lane(0), 0L);
    // NaN lanes stay NaN (first-NaN raw bits) in both operand orders.
    long nan = 0x7ff8_1234_5678_9abcL;
    VecCarrier nanV = VecCarrier.broadcast(f64, nan);
    VecCarrier one = VecCarrier.broadcast(f64, 0x3ff0_0000_0000_0000L);
    long mn1 = VecMinMaxOps.minMax(f64, false, nanV, one).lane(0);
    long mx2 = VecMinMaxOps.minMax(f64, true, one, nanV).lane(0);
    check("w305-f64-min-nan-class", Double.isNaN(Double.longBitsToDouble(mn1)));
    check("w305-f64-max-nan-class", Double.isNaN(Double.longBitsToDouble(mx2)));
    eq("w305-f64-min-nan-bits", mn1, nan);
    eq("w305-f64-max-nan-bits", mx2, nan);
    // Unsigned ordering ignores the sign bit at every width.
    VecCarrier.Kind w32 = VecCarrier.Kind.W32x4;
    VecCarrier hi = VecCarrier.of(w32, filled(w32, 0x8000_0000L));
    VecCarrier lo = VecCarrier.of(w32, filled(w32, 0x7fff_ffffL));
    eq("w305-w32-umax-signbit", VecMinMaxOps.minMax(w32, true, hi, lo).lane(0), 0x8000_0000L);
    eq("w305-w32-umin-signbit", VecMinMaxOps.minMax(w32, false, hi, lo).lane(0), 0x7fff_ffffL);
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    eq("w305-w8-umax", VecMinMaxOps.minMax(w8, true,
        VecCarrier.of(w8, filled(w8, 255L)), VecCarrier.of(w8, filled(w8, 0L))).lane(0), 255L);
  }

  private static long fmaLane(VecCarrier.Kind kind, VecFmaOps.FmaOp op, long xb, long yb, long zb) {
    return VecFmaOps.fma(kind, op, VecCarrier.broadcast(kind, xb),
        VecCarrier.broadcast(kind, yb), VecCarrier.broadcast(kind, zb)).lane(0);
  }

  /** FMA signed-zero matrix plus BigDecimal single-rounding oracle. */
  private static void fmaEdges() {
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    long pz = 0L;
    long nz = 0x8000_0000_0000_0000L;
    long one = 0x3ff0_0000_0000_0000L;
    long mone = 0xbff0_0000_0000_0000L;
    // Exact zero results: sign is negative only when both exact addends
    // (product term and addend term) are negative zeros.
    eq("w305-fma-fmadd-nz-nz", fmaLane(f64, VecFmaOps.FmaOp.FMADD, nz, one, nz), nz);
    eq("w305-fma-fmadd-nz-pz", fmaLane(f64, VecFmaOps.FmaOp.FMADD, nz, one, pz), pz);
    eq("w305-fma-fmsub-pz-pz", fmaLane(f64, VecFmaOps.FmaOp.FMSUB, pz, one, pz), pz);
    eq("w305-fma-fmsub-nz-pz", fmaLane(f64, VecFmaOps.FmaOp.FMSUB, nz, one, pz), nz);
    eq("w305-fma-fmsub-nz-nz", fmaLane(f64, VecFmaOps.FmaOp.FMSUB, nz, one, nz), pz);
    eq("w305-fma-fnmadd-pz-nz", fmaLane(f64, VecFmaOps.FmaOp.FNMADD, pz, one, nz), nz);
    eq("w305-fma-fnmadd-pz-pz", fmaLane(f64, VecFmaOps.FmaOp.FNMADD, pz, one, pz), pz);
    eq("w305-fma-fnmsub-pz-pz", fmaLane(f64, VecFmaOps.FmaOp.FNMSUB, pz, one, pz), nz);
    eq("w305-fma-fnmsub-pz-nz", fmaLane(f64, VecFmaOps.FmaOp.FNMSUB, pz, one, nz), pz);
    eq("w305-fma-fmadd-nz-mone", fmaLane(f64, VecFmaOps.FmaOp.FMADD, pz, mone, pz), pz);
    // Invalid rows classify as NaN: inf*0 and inf-inf through subtraction.
    long inf = 0x7ff0_0000_0000_0000L;
    check("w305-fma-inf-zero-nan",
        Double.isNaN(Double.longBitsToDouble(fmaLane(f64, VecFmaOps.FmaOp.FMADD, inf, pz, pz))));
    check("w305-fma-inf-minus-inf-nan",
        Double.isNaN(Double.longBitsToDouble(fmaLane(f64, VecFmaOps.FmaOp.FMSUB, inf, one, inf))));
    // Single-rounding oracle: exact BigDecimal product+sum, one rounding.
    Random rnd = new Random(305L);
    int tested = 0;
    while (tested < 300) {
      double x = Double.longBitsToDouble(rnd.nextLong());
      double y = Double.longBitsToDouble(rnd.nextLong());
      double z = Double.longBitsToDouble(rnd.nextLong());
      if (!Double.isFinite(x) || !Double.isFinite(y) || !Double.isFinite(z)) {
        continue;
      }
      for (VecFmaOps.FmaOp op : VecFmaOps.FmaOp.values()) {
        BigDecimal prod = new BigDecimal(x).multiply(new BigDecimal(y));
        if (op == VecFmaOps.FmaOp.FNMADD || op == VecFmaOps.FmaOp.FNMSUB) {
          prod = prod.negate();
        }
        BigDecimal sum = op == VecFmaOps.FmaOp.FMSUB || op == VecFmaOps.FmaOp.FNMSUB
            ? prod.subtract(new BigDecimal(z)) : prod.add(new BigDecimal(z));
        if (sum.signum() == 0) {
          continue;
        }
        long got = fmaLane(f64, op, Double.doubleToRawLongBits(x),
            Double.doubleToRawLongBits(y), Double.doubleToRawLongBits(z));
        eq("w305-fma-oracle-" + op + "-" + tested, got, Double.doubleToRawLongBits(sum.doubleValue()));
      }
      tested++;
    }
    // Negated-operand sNaN rows still classify as NaN after the raw flip.
    long snan = 0x7ff0_0000_0000_0001L;
    check("w305-fma-snan-neg-class", Double.isNaN(
        Double.longBitsToDouble(fmaLane(f64, VecFmaOps.FmaOp.FNMADD, snan, one, pz))));
    check("w305-fma-snan-sub-class", Double.isNaN(
        Double.longBitsToDouble(fmaLane(f64, VecFmaOps.FmaOp.FMSUB, one, one, snan))));
  }

  /** Unaligned LE ByteArray transfers and atomic bounds refusal. */
  private static void byteArrayEdges() {
    ByteArray arr = new ByteArray(64);
    VecCarrier.Kind w16 = VecCarrier.Kind.W16x8;
    long[] lanes = {0x1234L, 0x5678L, 0x9abcL, 0xdef0L, 1L, 2L, 3L, 4L};
    VecByteArrayOps.writeArrayAs(arr, 3, VecCarrier.of(w16, lanes), w16);
    byte[] snap = arr.snapshotBytes(6, 16);
    boolean le = true;
    for (int i = 0; i < 8; i++) {
      le &= (snap[2 * i] & 0xff) == (lanes[i] & 0xff);
      le &= (snap[2 * i + 1] & 0xff) == ((lanes[i] >>> 8) & 0xff);
    }
    check("w305-ba-le-lane-order", le);
    VecCarrier back = VecByteArrayOps.readArrayAs(arr, 3, w16);
    boolean same = true;
    for (int i = 0; i < 8; i++) {
      same &= back.lane(i) == lanes[i];
    }
    check("w305-ba-as-roundtrip", same);
    // Partial-span write at the end refuses without touching any byte.
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    VecByteArrayOps.writeArray(arr, 3, VecCarrier.broadcast(f64, 0x3ff0_0000_0000_0000L), f64);
    byte[] before = arr.snapshotBytes(0, 64);
    boolean refused = false;
    try {
      VecByteArrayOps.writeArray(arr, 4, VecCarrier.broadcast(f64, 0x4000_0000_0000_0000L), f64);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("w305-ba-oob-write-refused", refused);
    check("w305-ba-oob-write-unchanged", Arrays.equals(before, arr.snapshotBytes(0, 64)));
    boolean negRefused = false;
    try {
      VecByteArrayOps.readArray(arr, -1L, f64);
    } catch (IndexOutOfBoundsException expected) {
      negRefused = true;
    }
    check("w305-ba-negative-index-refused", negRefused);
    boolean overflowRefused = false;
    try {
      VecByteArrayOps.readArray(arr, Long.MAX_VALUE, f64);
    } catch (RuntimeException expected) {
      overflowRefused = true;
    }
    check("w305-ba-overflow-index-refused", overflowRefused);
    check("w305-ba-refusals-unchanged", Arrays.equals(before, arr.snapshotBytes(0, 64)));
    // Signed LE: I16 lane -2 stores fe ff and reads back sign-extended.
    ByteArray arr2 = new ByteArray(32);
    VecCarrier.Kind i16 = VecCarrier.Kind.I16x8;
    VecByteArrayOps.writeArrayAs(arr2, 0, VecCarrier.broadcast(i16, -2L), i16);
    byte[] s2 = arr2.snapshotBytes(0, 2);
    check("w305-ba-i16-le-neg2", (s2[0] & 0xff) == 0xfe && (s2[1] & 0xff) == 0xff);
    eq("w305-ba-i16-read-neg2", VecByteArrayOps.readArrayAs(arr2, 0, i16).lane(0), -2L);
  }

  /** VecStructOps insert/shuffle/lane boundaries and refusals. */
  private static void structEdges() {
    VecCarrier.Kind w8 = VecCarrier.Kind.W8x16;
    long[] xs = new long[16];
    long[] ys = new long[16];
    for (int i = 0; i < 16; i++) {
      xs[i] = i;
      ys[i] = 100L + i;
    }
    VecCarrier x = VecCarrier.of(w8, xs);
    VecCarrier y = VecCarrier.of(w8, ys);
    int[] idx = new int[16];
    for (int i = 0; i < 16; i++) {
      idx[i] = 31 - i;
    }
    VecCarrier shuffled = VecStructOps.shuffle(w8, x, y, idx);
    boolean ok = true;
    for (int i = 0; i < 16; i++) {
      int select = 31 - i;
      ok &= shuffled.lane(i) == (select >= 16 ? 100L + select - 16 : select);
    }
    check("w305-shuffle-reverse-boundary", ok);
    eq("w305-insert-canonical", VecStructOps.insert(w8, x, 0x1ffL, 3).lane(3), 0xffL);
    eq("w305-insert-original-intact", x.lane(3), 3L);
    boolean insertRefused = false;
    try {
      VecStructOps.insert(w8, x, 0L, 16);
    } catch (IndexOutOfBoundsException expected) {
      insertRefused = true;
    }
    check("w305-insert-oob-refused", insertRefused);
    int[] bad = new int[16];
    Arrays.fill(bad, 32);
    boolean shuffleRefused = false;
    try {
      VecStructOps.shuffle(w8, x, y, bad);
    } catch (IndexOutOfBoundsException expected) {
      shuffleRefused = true;
    }
    check("w305-shuffle-oob-refused", shuffleRefused);
    VecCarrier.Kind i8 = VecCarrier.Kind.I8x16;
    eq("w305-lane-i8-neg1", VecStructOps.lane(i8, VecCarrier.of(i8, filled(i8, -1L)), 0), -1L);
    eq("w305-lane-w8-255", VecStructOps.lane(w8, VecCarrier.of(w8, filled(w8, -1L)), 0), 255L);
    boolean kindRefused = false;
    try {
      VecStructOps.lane(w8, VecCarrier.of(i8, filled(i8, -1L)), 0);
    } catch (IllegalArgumentException expected) {
      kindRefused = true;
    }
    check("w305-lane-kind-refused", kindRefused);
  }

  public static void main(String[] args) {
    integralEdges();
    widthWrap();
    floatNegateBits();
    minMaxEdges();
    fmaEdges();
    byteArrayEdges();
    structEdges();
    System.out.println("w305-simd-vec checks=" + checks + " failures=" + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }
}
