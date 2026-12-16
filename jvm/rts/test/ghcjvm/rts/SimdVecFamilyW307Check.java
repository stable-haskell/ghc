// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Random;

/**
 * W307 INV-QUAL-007 triad check for the SIMD/Word64 family audit.
 *
 * <p>Regression legs pin the w307 fixes: {@code formatUnsigned64}
 * preflights its destination (a short/negative span used to fault
 * mid-write with a partial prefix, now IndexOutOfBoundsException with
 * the buffer untouched), {@code quotRemUnsigned64} preflights the
 * scratch pair (a length-1 scratch used to store {@code w[0]} before
 * faulting on {@code w[1]}), and {@code VecCarrier.canonical} refuses a
 * null kind with IllegalArgumentException (was NullPointerException).
 * Positive legs cover unsigned div/rem/quotRem/gcd/mulMod/powMod/format
 * edges, all-width signed MIN/-1 integral division, float min/max
 * signed-zero and NaN-payload propagation, ByteArray/OffAddr transfer
 * bounds, shuffle bounds, and SimdVectorOps range/aliasing. Negative
 * legs pin fail-closed refusals (zero divisors, past-end spans,
 * overflow indices, kind mismatches) with no partial mutation.
 */
public final class SimdVecFamilyW307Check {
  private SimdVecFamilyW307Check() {}

  private static int failures;

  private static void ck(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) {
      failures++;
    }
  }

  private static BigInteger u(long v) {
    return new BigInteger(Long.toUnsignedString(v));
  }

  private interface Run {
    void run() throws Throwable;
  }

  private static boolean refused(Class<? extends Throwable> type, Run r) {
    try {
      r.run();
      return false;
    } catch (Throwable t) {
      return type.isInstance(t);
    }
  }

  public static void main(String[] args) {
    word64();
    minMax();
    integral();
    transfers();
    structAndSimd();
    System.out.println(failures == 0 ? "w307-check PASS" : "w307-check FAIL " + failures);
    if (failures != 0) {
      System.exit(1);
    }
  }

  private static void word64() {
    long[] edges = {0, 1, 2, 9, 10, 99, 100, 9999, 10000, 100000000L, 10000000000L,
        -1L, Long.MIN_VALUE, Long.MAX_VALUE, 0x8000000000000001L, 0xFFFFFFFFL, 1L << 62};
    boolean ok = true;
    for (long x : edges) {
      ok &= Word64Ops.decimalDigitsUnsigned64(x) == Long.toUnsignedString(x).length();
      byte[] out = new byte[25];
      int end = Word64Ops.formatUnsigned64(x, out, 3);
      ok &= new String(out, 3, end - 3).equals(Long.toUnsignedString(x));
      ok &= Word64Ops.countLeadingZeros64(x) == Long.numberOfLeadingZeros(x);
      for (long y : edges) {
        if (y == 0) {
          continue;
        }
        BigInteger[] qr = u(x).divideAndRemainder(u(y));
        ok &= Word64Ops.divUnsigned64(x, y) == qr[0].longValue();
        ok &= Word64Ops.remUnsigned64(x, y) == qr[1].longValue();
        ok &= Word64Ops.compareWord64(x, y) == Long.compareUnsigned(x, y);
      }
    }
    Random rnd = new Random(307);
    for (int i = 0; i < 500; i++) {
      long x = rnd.nextLong();
      long y = rnd.nextLong();
      long m = rnd.nextLong();
      long e = rnd.nextInt(70);
      ok &= Word64Ops.gcdWord64(x, y) == u(x).gcd(u(y)).longValue();
      if (m != 0) {
        ok &= u(Word64Ops.mulModWord64(x, y, m))
            .equals(u(x).multiply(u(y)).mod(u(m)));
        ok &= u(Word64Ops.powModWord64(x, e, m))
            .equals(u(x).modPow(BigInteger.valueOf(e), u(m)));
      }
    }
    ok &= u(Word64Ops.powModWord64(-1L, -1L, 1000000007L))
        .equals(u(-1L).modPow(u(-1L), u(1000000007L)));
    ok &= Word64Ops.powModWord64(5, 0, 1) == 0 && Word64Ops.gcdWord64(0, 0) == 0;
    ck("pos-word64-unsigned-edges", ok);

    // Regression: short destination must fail before any digit lands.
    byte[] sent = {(byte) 0x5A, (byte) 0x5A, (byte) 0x5A};
    boolean regFmt = refused(IndexOutOfBoundsException.class,
        () -> Word64Ops.formatUnsigned64(123456, sent.clone(), 0));
    byte[] buf = sent.clone();
    try {
      Word64Ops.formatUnsigned64(-1L, buf, 0);
      regFmt = false;
    } catch (IndexOutOfBoundsException expected) {
      // fall through: buffer must be untouched below
    }
    regFmt &= buf[0] == sent[0] && buf[1] == sent[1] && buf[2] == sent[2];
    regFmt &= refused(IndexOutOfBoundsException.class,
        () -> Word64Ops.formatUnsigned64(7, buf, -1));
    regFmt &= refused(NullPointerException.class,
        () -> Word64Ops.formatUnsigned64(7, null, 0));
    ck("reg-fmt-span-preflight-untouched", regFmt);

    // Regression: length-1 scratch must fail before w[0] is stored.
    Fiber f = new Fiber(1000, 1000, false);
    f.w = new long[] {77L};
    boolean regQr = refused(IndexOutOfBoundsException.class,
        () -> Word64Ops.quotRemUnsigned64(f, 100, 7));
    regQr &= f.w[0] == 77L;
    boolean zeroDiv = !Word64Ops.quotRemUnsigned64(f, 5, 0) && f.w[0] == 77L;
    f.w = new long[2];
    boolean fused = Word64Ops.quotRemUnsigned64(f, -1L, 3)
        && f.w[0] == Word64Ops.divUnsigned64(-1L, 3)
        && f.w[1] == Word64Ops.remUnsigned64(-1L, 3);
    ck("reg-quotrem-scratch-preflight", regQr && zeroDiv && fused);

    ck("neg-word64-zero-divisor",
        refused(ArithmeticException.class, () -> Word64Ops.divUnsigned64(5, 0))
            && refused(ArithmeticException.class, () -> Word64Ops.remUnsigned64(-5, 0))
            && refused(ArithmeticException.class, () -> Word64Ops.mulModWord64(5, 5, 0))
            && refused(ArithmeticException.class, () -> Word64Ops.powModWord64(5, 3, 0)));
  }

  private static void minMax() {
    boolean ok = true;
    long[] a64 = {0L, Long.MIN_VALUE, 0x7FF8000000000042L, 0x7FF0000000000001L,
        0x7FF0000000000000L, 0xFFF0000000000000L,
        Double.doubleToRawLongBits(1.0), Double.doubleToRawLongBits(-1.0)};
    long[] b64 = {0L, Long.MIN_VALUE, 0x7FF8000000000042L, 0x7FF0000000000001L,
        Double.doubleToRawLongBits(1.0), Double.doubleToRawLongBits(-1.0)};
    for (boolean mx : new boolean[] {false, true}) {
      for (long ab : a64) {
        for (long bb : b64) {
          VecCarrier x = VecCarrier.of(VecCarrier.Kind.F64x2, new long[] {ab, ab});
          VecCarrier y = VecCarrier.of(VecCarrier.Kind.F64x2, new long[] {bb, bb});
          long got = VecMinMaxOps.minMax(VecCarrier.Kind.F64x2, mx, x, y).lane(0);
          double da = Double.longBitsToDouble(ab);
          double db = Double.longBitsToDouble(bb);
          long exp;
          if (Double.isNaN(da)) {
            exp = ab;
          } else if (Double.isNaN(db)) {
            exp = bb;
          } else if (da == 0 && db == 0) {
            exp = mx ? (ab < 0 && bb < 0 ? Long.MIN_VALUE : 0L)
                : (ab < 0 || bb < 0 ? Long.MIN_VALUE : 0L);
          } else {
            exp = mx ? (da >= db ? ab : bb) : (da <= db ? ab : bb);
          }
          ok &= got == exp;
        }
      }
    }
    int[] f32 = {0, 0x80000000, 0x7FC00042, 0x7F800001, 0x3F800000, 0xBF800000,
        0x7F800000, 0xFF800000};
    for (boolean mx : new boolean[] {false, true}) {
      for (int ab : f32) {
        for (int bb : f32) {
          VecCarrier x = VecCarrier.of(VecCarrier.Kind.F32x4,
              new long[] {ab & 0xFFFF_FFFFL, 0, 0, 0});
          VecCarrier y = VecCarrier.of(VecCarrier.Kind.F32x4,
              new long[] {bb & 0xFFFF_FFFFL, 0, 0, 0});
          long got = VecMinMaxOps.minMax(VecCarrier.Kind.F32x4, mx, x, y).lane(0);
          float da = Float.intBitsToFloat(ab);
          float db = Float.intBitsToFloat(bb);
          long exp;
          if (Float.isNaN(da)) {
            exp = ab & 0xFFFF_FFFFL;
          } else if (Float.isNaN(db)) {
            exp = bb & 0xFFFF_FFFFL;
          } else if (da == 0 && db == 0) {
            exp = mx ? (ab < 0 && bb < 0 ? 0x80000000L : 0L)
                : (ab < 0 || bb < 0 ? 0x80000000L : 0L);
          } else {
            exp = mx ? (da >= db ? ab & 0xFFFF_FFFFL : bb & 0xFFFF_FFFFL)
                : (da <= db ? ab & 0xFFFF_FFFFL : bb & 0xFFFF_FFFFL);
          }
          ok &= got == exp;
        }
      }
    }
    ck("pos-minmax-signed-zero-nan", ok);
    ck("neg-minmax-kind",
        refused(IllegalArgumentException.class, () -> VecMinMaxOps.minMax(null, true,
            VecCarrier.broadcast(VecCarrier.Kind.F64x2, 0),
            VecCarrier.broadcast(VecCarrier.Kind.F64x2, 0)))
            && refused(IllegalArgumentException.class, () -> VecMinMaxOps.minMax(
                VecCarrier.Kind.F64x2, true, "x",
                VecCarrier.broadcast(VecCarrier.Kind.F64x2, 0))));
  }

  private static void integral() {
    boolean ok = true;
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (k.isFloat) {
        continue;
      }
      long[] xs = new long[k.lanes];
      long[] ys = new long[k.lanes];
      for (int i = 0; i < k.lanes; i++) {
        xs[i] = VecCarrier.canonical(k, 1L << (k.elemBits - 1));
        ys[i] = VecCarrier.canonical(k, -1L);
      }
      VecCarrier x = VecCarrier.of(k, xs);
      VecCarrier y = VecCarrier.of(k, ys);
      VecCarrier q = VecIntegralOps.quot(k, x, y);
      VecCarrier r = VecIntegralOps.rem(k, x, y);
      for (int i = 0; i < k.lanes; i++) {
        BigInteger a = k.signed || k.elemBits < 64
            ? BigInteger.valueOf(xs[i]) : u(xs[i]);
        BigInteger b = k.signed || k.elemBits < 64
            ? BigInteger.valueOf(ys[i]) : u(ys[i]);
        BigInteger[] qr = a.divideAndRemainder(b);
        ok &= q.lane(i) == VecCarrier.canonical(k, qr[0].longValue());
        ok &= r.lane(i) == VecCarrier.canonical(k, qr[1].longValue());
      }
      long[] yz = ys.clone();
      yz[k.lanes - 1] = 0;
      VecCarrier yzCarrier = VecCarrier.of(k, yz);
      ok &= refused(ArithmeticException.class, () -> VecIntegralOps.quot(k, x, yzCarrier));
      ok &= refused(ArithmeticException.class, () -> VecIntegralOps.rem(k, x, yzCarrier));
    }
    ck("pos-integral-min-minus-one-all-widths", ok);
    ck("neg-integral-float-and-null-kind",
        refused(IllegalArgumentException.class, () -> VecIntegralOps.quot(
            VecCarrier.Kind.F64x2, VecCarrier.broadcast(VecCarrier.Kind.F64x2, 0),
            VecCarrier.broadcast(VecCarrier.Kind.F64x2, 1)))
            && refused(IllegalArgumentException.class,
                () -> VecIntegralOps.rem(null, null, null)));
    // Regression: canonical(null kind) is IAE, matching of/broadcast.
    ck("reg-canonical-null-kind-iae",
        refused(IllegalArgumentException.class, () -> VecCarrier.canonical(null, 5)));
  }

  private static void transfers() {
    boolean ok = true;
    ByteArray ba = new ByteArray(64);
    VecCarrier v = VecCarrier.broadcast(VecCarrier.Kind.I32x4, 0x01020304L);
    VecByteArrayOps.writeArray(ba, 1, v, VecCarrier.Kind.I32x4);
    ok &= VecByteArrayOps.readArray(ba, 1, VecCarrier.Kind.I32x4).equals(v);
    ok &= VecByteArrayOps.indexArrayAs(ba, 4, VecCarrier.Kind.I32x4).equals(v);
    Addr addr = ByteArrayOps.mutableByteArrayContents(ba);
    VecOffAddrOps.writeOffAddr(addr, 2, v, VecCarrier.Kind.I32x4);
    ok &= VecOffAddrOps.readOffAddrAs(addr, 8, VecCarrier.Kind.I32x4).equals(v);
    ck("pos-bytearray-offaddr-roundtrip", ok);

    ByteArray guard = new ByteArray(64);
    VecByteArrayOps.writeArray(guard, 0,
        VecCarrier.broadcast(VecCarrier.Kind.I32x4, 7), VecCarrier.Kind.I32x4);
    boolean neg = refused(IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.readArray(ba, -1, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.readArray(ba, Long.MAX_VALUE, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.readArray(ba, 4, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecByteArrayOps.readArrayAs(ba, 13, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.readOffAddr(addr, -1, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.readOffAddr(addr, Long.MAX_VALUE, VecCarrier.Kind.I32x4))
        && refused(IndexOutOfBoundsException.class,
            () -> VecOffAddrOps.readOffAddr(addr, 4, VecCarrier.Kind.I32x4))
        && refused(IllegalStateException.class,
            () -> VecOffAddrOps.readOffAddr(null, 0, VecCarrier.Kind.I32x4))
        && refused(IllegalArgumentException.class,
            () -> VecByteArrayOps.writeArray(guard, 0,
                VecCarrier.broadcast(VecCarrier.Kind.W32x4, 9), VecCarrier.Kind.I32x4))
        && refused(IllegalArgumentException.class,
            () -> VecByteArrayOps.readArray(ba, 0, null))
        && refused(IllegalArgumentException.class,
            () -> VecByteArrayOps.readArray("x", 0, VecCarrier.Kind.I32x4))
        && VecByteArrayOps.readArray(guard, 0, VecCarrier.Kind.I32x4).lane(0) == 7;
    ck("neg-transfer-bounds-no-mutation", neg);
  }

  private static void structAndSimd() {
    long[] xl = new long[16];
    long[] yl = new long[16];
    int[] idx = new int[16];
    for (int i = 0; i < 16; i++) {
      xl[i] = i;
      yl[i] = 100 + i;
      idx[i] = 31 - i;
    }
    VecCarrier x = VecCarrier.of(VecCarrier.Kind.I8x16, xl);
    VecCarrier y = VecCarrier.of(VecCarrier.Kind.I8x16, yl);
    VecCarrier s = VecStructOps.shuffle(VecCarrier.Kind.I8x16, x, y, idx);
    boolean ok = true;
    for (int i = 0; i < 16; i++) {
      ok &= s.lane(i) == 100 + (31 - i - 16);
    }
    VecCarrier ins = VecStructOps.insert(VecCarrier.Kind.I8x16, x, -1, 0);
    ok &= x.lane(0) == 0 && ins.lane(0) == -1;
    int[] bad = idx.clone();
    bad[0] = 32;
    ok &= refused(IndexOutOfBoundsException.class,
        () -> VecStructOps.shuffle(VecCarrier.Kind.I8x16, x, y, bad));
    bad[0] = -1;
    ok &= refused(IndexOutOfBoundsException.class,
        () -> VecStructOps.shuffle(VecCarrier.Kind.I8x16, x, y, bad));
    ok &= refused(IllegalArgumentException.class,
        () -> VecStructOps.shuffle(VecCarrier.Kind.I8x16, x, y, new int[15]));
    ok &= refused(IllegalArgumentException.class,
        () -> VecStructOps.lane(VecCarrier.Kind.W8x16, x, 0));
    ok &= refused(IndexOutOfBoundsException.class,
        () -> VecStructOps.lane(VecCarrier.Kind.I8x16, x, 16));
    ck("pos-struct-shuffle-bounds", ok);

    long[] w = {0x0102030405060708L, -1L, 0x7F7F7F7F7F7F7F7FL};
    boolean simd = SimdVectorOps.sumUnsignedBytes(w, 0, 24) == 36 + 8L * 255 + 8L * 127
        && SimdVectorOps.sumUnsignedBytes(w, 3, 5) == 15
        && SimdVectorOps.sumUnsignedBytes(w, 24, 0) == 0
        && SimdVectorOps.popCountLongs(w, 0, 3)
            == Long.bitCount(w[0]) + Long.bitCount(w[1]) + Long.bitCount(w[2])
        && SimdVectorOps.indexOfByte(w, 0, 24, (byte) 0x7F) == 16
        && SimdVectorOps.indexOfByte(w, 0, 24, (byte) 0x55) == -1
        && SimdVectorOps.indexOfByte(w, 5, 3, (byte) 3) == 5;
    long[] alias = {10, 20, 30, 40};
    SimdVectorOps.xorLongs(alias, 1, alias, 0, new long[4], 0, 3);
    simd &= alias[1] == 10 && alias[2] == 10 && alias[3] == 10;
    simd &= refused(IndexOutOfBoundsException.class,
            () -> SimdVectorOps.sumUnsignedBytes(w, Integer.MAX_VALUE, 1))
        && refused(IndexOutOfBoundsException.class,
            () -> SimdVectorOps.sumUnsignedBytes(w, -1, 1))
        && refused(IndexOutOfBoundsException.class,
            () -> SimdVectorOps.popCountLongs(w, 2, 2));
    ck("pos-simd-bounds-and-overlap", simd);

    boolean dbl = DoubleFamily.decodeDoubleMantissa(Double.doubleToRawLongBits(Double.MIN_VALUE))
            == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(Double.doubleToRawLongBits(Double.MIN_VALUE)) == -1126L
        && DoubleFamily.decodeFloatMantissa(Float.floatToRawIntBits(Float.MIN_VALUE)) == (1 << 23)
        && DoubleFamily.decodeFloatExponent(Float.floatToRawIntBits(Float.MIN_VALUE)) == -172
        && (DoubleFamily.doubleClass(0x7FF0000000000001L) & 7) == DoubleFamily.NAN
        && (DoubleFamily.floatClass(0x807FFFFF) & 7) == DoubleFamily.SUBNORMAL
        && DoubleFamily.negateBits(0) == Long.MIN_VALUE
        && DoubleFamily.absBits(Long.MIN_VALUE) == 0;
    ck("pos-double-decode-subnormal", dbl);
  }
}
