// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.nio.ByteOrder;
import java.lang.foreign.ValueLayout;

/**
 * W310 triad check: AtomicNand/Subword/Narrow CAS witness widths, IEEE
 * classify/encode/rint bit edges, and the IntegerFastOps small-IP-divisor
 * regression (quot IS(10)/IP(5) answered 0 pre-fix; the wide shortcut
 * assumed every IP divisor exceeds 2^63).
 */
public final class AtomicNandFloatW310Check {
  private AtomicNandFloatW310Check() {}

  private static final Info IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});
  private static int failures;

  private static void check(String name, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + name);
    if (!ok) failures++;
  }

  private static boolean refused(Runnable r) {
    try { r.run(); return false; } catch (Throwable t) { return true; }
  }

  private static BigInteger decode(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w) return BigInteger.valueOf(w.w0);
    BigInteger mag = BigNatOps.toBigInteger((ByteArray) ((Con.R1) c).r0);
    return c.info.tag == 3 ? mag.negate() : mag;
  }

  private static Object ip(long mag) {
    return new Con.R1(IP, BigNatOps.pack(new long[] {mag}, 1));
  }

  private static void intFast() {
    Fiber f = new Fiber(100000, 100000, false);
    Object ten = new Con.W1(IS, 10L);
    // Regression: single-limb IP divisor below 2^63 must divide normally.
    check("reg-intfast-quot-ip5",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, ten, ip(5L), IS, IP, IN))
            .equals(BigInteger.TWO));
    check("reg-intfast-rem-ip5",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.REM, ten, ip(5L), IS, IP, IN))
            .equals(BigInteger.ZERO));
    check("reg-intfast-div-ip5",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.DIV, ten, ip(5L), IS, IP, IN))
            .equals(BigInteger.TWO));
    check("reg-intfast-mod-ip5",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.MOD, ten, ip(5L), IS, IP, IN))
            .equals(BigInteger.ZERO));
    // Positive: IP(2^63) divisor still takes the shortcut (quot 0, rem a).
    check("pos-intfast-quot-ip2pow63",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, ten, ip(Long.MIN_VALUE), IS, IP, IN))
            .equals(BigInteger.ZERO));
    check("pos-intfast-rem-ip2pow63",
        decode(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.REM, ten, ip(Long.MIN_VALUE), IS, IP, IN))
            .equals(BigInteger.TEN));
    // Negative: zero divisor declines (null), never a fabricated answer.
    check("neg-intfast-divzero-declines",
        IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, ten, new Con.W1(IS, 0L), IS, IP, IN) == null);
  }

  private static void narrow() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    ByteArrayOps.writeWord32(ba, 0, 0xFFL);
    check("pos-casint8-loss-signext", NarrowByteArrayCasOps.casInt8(ba, 0, 0, 0x123L) == -1L
        && (ByteArrayOps.indexWord32(ba, 0) & 0xFF) == 0xFF);
    check("pos-casint8-win-truncate", NarrowByteArrayCasOps.casInt8(ba, 0, 0x1FFL, 0x180L) == -1L
        && (ByteArrayOps.indexWord32(ba, 0) & 0xFF) == 0x80);
    ByteArray ba2 = ByteArrayOps.newByteArray(16);
    ByteArrayOps.writeWord32(ba2, 0, 0xFFFFL);
    check("pos-casint16-loss-signext", NarrowByteArrayCasOps.casInt16(ba2, 0, 0, 0x1234L) == -1L);
    check("pos-casint16-win-truncate", NarrowByteArrayCasOps.casInt16(ba2, 0, 0x1FFFFL, 0x18000L) == -1L
        && (ByteArrayOps.indexWord32(ba2, 0) & 0xFFFF) == 0x8000);
    check("pos-casint16-unit-index", NarrowByteArrayCasOps.casInt16(ba2, 1, 0, 0xABCDL) == 0L
        && (ByteArrayOps.indexWord32(ba2, 0) & 0xFFFF0000L) == 0xABCD0000L);
    check("neg-casint8-neg-index", refused(() -> NarrowByteArrayCasOps.casInt8(ba, -1, 0, 1)));
    check("neg-casint16-overflow-index",
        refused(() -> NarrowByteArrayCasOps.casInt16(ba, Long.MAX_VALUE / 2 + 1, 0, 1)));
    check("neg-casint8-null", refused(() -> NarrowByteArrayCasOps.casInt8(null, 0, 0, 1)));

    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setByte(0, (byte) 0xFF);
      check("pos-subword8-loss-unsigned", SubwordAddrCasOps.casWord8(seg.addr(0), 0, 0x1FFL) == 255L);
      check("pos-subword8-win-truncate",
          SubwordAddrCasOps.casWord8(seg.addr(0), 0x1FFL, 0x180L) == 255L && seg.getByte(0) == (byte) 0x80);
      seg.setShort(2, (short) 0xFFFF);
      check("pos-subword16-loss-unsigned", SubwordAddrCasOps.casWord16(seg.addr(2), 0, 1) == 65535L);
      check("pos-subword16-win-truncate",
          SubwordAddrCasOps.casWord16(seg.addr(2), 0x1FFFFL, 0x18000L) == 65535L
              && seg.getShort(2) == (short) 0x8000);
      var layout = ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder());
      seg.segment().set(layout, 4, 0xFFFFFFFF);
      check("reg-subword32-loss-unsigned",
          SubwordAddrCasOps.casWord32(seg.addr(4), 0, 0x1_0000_0001L) == 0xFFFFFFFFL);
      check("reg-subword32-win-truncate",
          SubwordAddrCasOps.casWord32(seg.addr(4), 0x1_FFFFFFFFL, 0x1_8000_0000L) == 0xFFFFFFFFL
              && seg.segment().get(layout, 4) == 0x80000000);
      check("neg-subword16-odd-token",
          refused(() -> SubwordAddrCasOps.casWord16(seg.addr(1), 0, 1)));
      check("neg-subword8-pure", refused(() -> SubwordAddrCasOps.casWord8(Addr.pure(0), 0, 1)));
      check("neg-subword32-pure", refused(() -> SubwordAddrCasOps.casWord32(Addr.pure(0), 0, 1)));
    }
  }

  private static void nand() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    ByteArrayOps.atomicWriteWord(ba, 0, 0xF0F0F0F0L);
    check("pos-nand-array-win", AtomicNandOps.array(ba, 0, 0xFF00FF00L, 0xF0F0F0F0L) == 0xF0F0F0F0L
        && ByteArrayOps.atomicReadWord(ba, 0) == ~(0xF0F0F0F0L & 0xFF00FF00L));
    long live = ByteArrayOps.atomicReadWord(ba, 0);
    check("neg-nand-array-loss-nostore", AtomicNandOps.array(ba, 0, -1L, 0L) == live
        && ByteArrayOps.atomicReadWord(ba, 0) == live);
    check("neg-nand-null-addr", refused(() -> AtomicNandOps.addr(null, 0, 0)));
  }

  private static void floats() {
    check("pos-dclass-negzero", DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1
        && DoubleClassifyOps.isDoubleFinite(0x8000000000000000L) == 1
        && DoubleClassifyOps.isDoubleDenormalized(0x8000000000000000L) == 0);
    check("pos-dclass-inf-nan", DoubleClassifyOps.isDoubleInfinite(0xFFF0000000000000L) == 1
        && DoubleClassifyOps.isDoubleNaN(0x7FF8000000000042L) == 1
        && DoubleClassifyOps.isDoubleNaN(0x7FF0000000000001L) == 1
        && DoubleClassifyOps.isDoubleFinite(0x7FF8000000000000L) == 0);
    check("pos-dclass-denormal", DoubleClassifyOps.isDoubleDenormalized(0x800FFFFFFFFFFFFFL) == 1
        && DoubleClassifyOps.isDoubleDenormalized(0x0010000000000000L) == 0
        && DoubleClassifyOps.isDoubleDenormalized(0L) == 0);
    check("pos-fclass-negzero", FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1
        && FloatClassifyOps.isFloatNegativeZero(0xDEAD000000000000L | 0x80000000L) == 1);
    check("pos-fclass-inf-nan-denorm", FloatClassifyOps.isFloatInfinite(0xFF800000L) == 1
        && FloatClassifyOps.isFloatNaN(0x7FC00042L) == 1
        && FloatClassifyOps.isFloatDenormalized(0x807FFFFFL) == 1
        && FloatClassifyOps.isFloatDenormalized(0x00800000L) == 0
        && FloatClassifyOps.isFloatFinite(0xFF800000L) == 0);
    check("pos-family-class", (DoubleFamily.doubleClass(0xFFF8000000000000L) & 7) == DoubleFamily.NAN
        && (DoubleFamily.floatClass(0x80000001) & 7) == DoubleFamily.SUBNORMAL
        && DoubleFamily.isNaNBits(0x7FF0000000000001L) && DoubleFamily.isFiniteBitsF(0x3F800000));
    check("pos-encode-negzero-underflow",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1, -4000)) == Long.MIN_VALUE
        && Float.floatToRawIntBits(PrimFloatEncodeOps.intEncodeFloat(-1, -4000)) == Integer.MIN_VALUE);
    check("pos-encode-intmin-positive", PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0) == 9223372036854775808.0
        && PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE, 0) == 9223372036854775808f);
    long bits = (1L << 63) | (1L << 39) | 1L;
    check("pos-encode-uint64f-no-doubleround",
        Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(bits, 0))
            == Float.floatToRawIntBits(9223372036854775808f + 1099511627776f));
    check("pos-rint-half-even-poszero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(-0.5)) == 0L
        && PrimFloatEncodeOps.rintDouble(-1.5) == -2.0 && PrimFloatEncodeOps.rintDouble(2.5) == 2.0);
    check("neg-rint-nan-payload-kept",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(Double.longBitsToDouble(0x7FF8000000000042L)))
            == 0x7FF8000000000042L
        && Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(Float.intBitsToFloat(0x7FC00042)))
            == 0x7FC00042);
  }

  public static void main(String[] a) {
    intFast();
    narrow();
    nand();
    floats();
    if (failures != 0) {
      System.out.println("w310-check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("w310-check PASS");
  }
}
