// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.math.BigInteger;
import java.nio.ByteOrder;

/** W306 triad: BigNat log2/edge arithmetic, float classify/encode, CAS/NAND witnesses. */
public final class BignumCasFloatW306Check {
  private BignumCasFloatW306Check() {}
  private static int checks;
  private static final long SENT = 0x1122334455667788L;

  private static void ck(String n, boolean ok) {
    if (!ok) throw new AssertionError(n);
    checks++;
  }
  private static Fiber fib() {
    Fiber f = new Fiber(1000, 1000, false);
    f.w[0] = SENT;
    return f;
  }
  private static ByteArray raw(long... limbs) {
    ByteArray o = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) o.writeInt64(i << 3, limbs[i]);
    return o;
  }
  private static ByteArray ba(BigInteger v) {
    return v.signum() == 0 ? new ByteArray(0) : BigNatOps.fromBigInteger(v);
  }
  private static void refuses(String n, Runnable r) {
    try { r.run(); } catch (Throwable t) { checks++; return; }
    throw new AssertionError(n + " admitted");
  }

  public static void main(String[] args) {
    // Regression: log2 on non-canonical zero-top carriers answered -1/63/127.
    for (ByteArray b : new ByteArray[] {raw(0L), raw(0L, 0L), raw(5L, 0L), raw(5L, 0L, 0L)}) {
      Fiber f = fib();
      ck("log2-noncanonical-refuses", !BigNatOps.bigNatLog2(f, b) && f.w[0] == SENT);
    }
    // Positive: canonical log2, word-boundary shifts, div/mod, powMod edges.
    Object[][] log2 = {{new ByteArray(0), 0L}, {raw(1L), 0L}, {raw(2L), 1L},
        {raw(-1L), 63L}, {raw(0L, 1L), 64L}, {raw(0L, 0L, 1L << 63), 191L}};
    for (Object[] c : log2) {
      Fiber f = fib();
      ck("log2", BigNatOps.bigNatLog2(f, (ByteArray) c[0]) && f.w[0] == (Long) c[1]);
    }
    BigInteger big = BigInteger.ONE.shiftLeft(200).add(BigInteger.valueOf(12345));
    for (int s : new int[] {0, 63, 64, 65, 128, 200}) {
      Fiber f = fib();
      ck("shl", BigNatOps.bigNatShiftL(f, ba(big), s)
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(big.shiftLeft(s)));
      f = fib();
      ck("shr", BigNatOps.bigNatShiftR(f, ba(big), s)
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(big.shiftRight(s)));
    }
    for (ByteArray a : new ByteArray[] {new ByteArray(0), raw(0L)}) {
      Fiber f = fib();
      ck("quotrem-zero-dividend", BigNatOps.bigNatQuotRemWord(f, a, 7L)
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).signum() == 0 && f.w[0] == 0L);
    }
    { Fiber f = fib();
      ck("powmod-0^0", BigNatOps.bigNatPowMod(f, ba(BigInteger.ZERO), ba(BigInteger.ZERO),
          ba(BigInteger.valueOf(97)))
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(BigInteger.ONE));
      f = fib();
      ck("powmod-mod1", BigNatOps.bigNatPowMod(f, ba(BigInteger.TEN), ba(BigInteger.ZERO),
          ba(BigInteger.ONE)) && BigNatOps.toBigInteger((ByteArray) f.r[0]).signum() == 0);
      f = fib();
      ck("powmod-even", BigNatOps.bigNatPowMod(f, ba(big), ba(BigInteger.valueOf(13)),
          ba(BigInteger.TWO.pow(65)))
          && BigNatOps.toBigInteger((ByteArray) f.r[0]).equals(big.modPow(BigInteger.valueOf(13), BigInteger.TWO.pow(65))));
    }
    // Negative: zero divisors/modulus refuse untouched.
    { Fiber f = fib();
      ck("quotword-zero-refuses", !BigNatOps.bigNatQuotWord(f, ba(big), 0L) && f.w[0] == SENT);
      f = fib();
      ck("powmod-zero-mod-refuses", !BigNatOps.bigNatPowMod(f, ba(big), ba(BigInteger.ONE), raw(0L)));
    }
    // Float classify: -0.0, subnormals, NaN payloads (both precisions).
    ck("f-negzero", FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1
        && FloatClassifyOps.isFloatNegativeZero(0L) == 0
        && FloatClassifyOps.isFloatDenormalized(0x80000001L) == 1
        && FloatClassifyOps.isFloatNaN(0x7FC00001L) == 1
        && FloatClassifyOps.isFloatFinite(0x7FC00001L) == 0
        && FloatClassifyOps.isFloatNaN(0xDEADBEEF7FC00000L) == 1);
    ck("d-classify", DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1
        && DoubleClassifyOps.isDoubleDenormalized(0x8000000000000001L) == 1
        && DoubleClassifyOps.isDoubleNaN(0x7FF8000000000001L) == 1
        && DoubleClassifyOps.isDoubleInfinite(0xFFF0000000000000L) == 1
        && DoubleClassifyOps.isDoubleFinite(0x7FEFFFFFFFFFFFFFL) == 1);
    // Float encode: -0.0 underflow, INT64_MIN wraps positive, exact-boundary rounding.
    ck("enc-negzero", Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1, -4000))
        == 0x8000000000000000L
        && Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(-1, -4000)) == 0x80000000);
    ck("enc-intmin", Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0))
        == Double.doubleToRawLongBits(9223372036854775808.0));
    ck("enc-wordfloat-boundary", Float.floatToRawIntBits(
        PrimFloatEncodeOps.wordEncodeFloat((1L << 63) | (1L << 39) | 1L, 0))
        == Float.floatToRawIntBits(9223372036854775808.0f + 1099511627776.0f));
    // rint pinned rule: |x|<0.5 and ==0.5 -> +0.0; NaN payload preserved.
    ck("rint", Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(-0.5)) == 0L
        && Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(-0.4)) == 0L
        && Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(
            Double.longBitsToDouble(0x7FF8000000000001L))) == 0x7FF8000000000001L
        && Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(-0.5f)) == 0);
    // decodeFloat/decodeDouble round-trip through encode for finite values.
    for (long bits : new long[] {0x3FF0000000000000L, 0xBFF0000000000000L, 1L, 0x000FFFFFFFFFFFFFL}) {
      double v = Double.longBitsToDouble(bits);
      long re = Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(
          DoubleFamily.decodeDoubleMantissa(bits), DoubleFamily.decodeDoubleExponent(bits)));
      ck("decode-roundtrip", re == bits || Double.isNaN(v));
    }
    // CAS witnesses: ByteArray Int8/Int16 sign-extend; Addr Word8/16/32 zero-extend.
    ByteArray arr = ByteArrayOps.newByteArray(8);
    arr.writeInt8(0, (byte) 0x80);
    ck("casInt8-sign", NarrowByteArrayCasOps.casInt8(arr, 0, 0x80L, 0x7FL) == -128L);
    arr.writeInt8(1, (byte) 0xFF);
    ck("casInt8-sign-ones", NarrowByteArrayCasOps.casInt8(arr, 1, 0x1FFL, 0L) == -1L
        && arr.readInt8(1) == 0);
    arr.writeInt16(2, (short) 0x8000);
    ck("casInt16-sign", NarrowByteArrayCasOps.casInt16(arr, 1, 0x8000L, 0x7FFFL) == -32768L);
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.segment().set(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0, 0x80000000);
      ck("casWord32-unsigned", NarrowAddrCasOps.casWord32(seg.addr(0), 0x80000000L, 0xFFFFFFFFL)
          == 0x80000000L);
      seg.segment().set(ValueLayout.JAVA_BYTE, 4, (byte) 0x80);
      ck("casWord8-unsigned", SubwordAddrCasOps.casWord8(seg.addr(4), 0x80L, 0xFFL) == 0x80L);
      refuses("casWord16-odd", () -> NarrowAddrCasOps.casWord16(seg.addr(1), 0, 1));
      refuses("casWord32-unaligned", () -> NarrowAddrCasOps.casWord32(seg.addr(1), 0, 1));
      refuses("cas-oob", () -> NarrowAddrCasOps.casWord8(seg.addr(16), 0, 1));
    }
    refuses("cas-null", () -> NarrowAddrCasOps.casWord32(null, 0, 1));
    refuses("casInt8-oob", () -> NarrowByteArrayCasOps.casInt8(arr, 8, 0, 1));
    // NAND: returns OLD, stores ~(old & operand) on win only.
    ByteArray narr = ByteArrayOps.newByteArray(16);
    narr.writeInt64(0, 0xFFL);
    ck("nand-array-win", AtomicNandOps.array(narr, 0, 0x0FL, 0xFFL) == 0xFFL
        && narr.readInt64(0) == ~(0xFFL & 0x0FL));
    ck("nand-array-loss", AtomicNandOps.array(narr, 0, 0x0FL, 0x1234L) == ~(0xFFL & 0x0FL)
        && narr.readInt64(0) == ~(0xFFL & 0x0FL));
    refuses("nand-null", () -> AtomicNandOps.addr(null, 1, 0));
    refuses("nand-array-oob", () -> AtomicNandOps.array(narr, 100, 1, 0));
    System.out.println("bignum-cas-float-w306-checks " + checks);
  }
}
