// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * W313 triad check: atomic subword masking/NAND, float classify/encode bit
 * patterns, fill/memory byte-count refusal, and CString/ForeignPtr/KeepAlive
 * null-bounds refusal. Regression leg: KeepAlive.apply(null Fiber) threw a
 * raw NullPointerException instead of failing closed like the CStringOps
 * panic/absentError null-Fiber arms.
 */
public final class AtomicFloatMemW313Check {
  private AtomicFloatMemW313Check() {}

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

  private static boolean refusedTyped(Runnable r) {
    try {
      r.run();
      return false;
    } catch (IllegalStateException | IllegalArgumentException | IndexOutOfBoundsException e) {
      return true;
    } catch (Throwable e) {
      System.out.println("  wrong-type refusal: " + e);
      return false;
    }
  }

  private static boolean refusedKeepAliveNullFiber() {
    try {
      KeepAlive.apply(null, new Object(), new Object());
      return false;
    } catch (IllegalStateException e) {
      return e.getMessage() != null && e.getMessage().contains("null Fiber");
    } catch (Throwable e) {
      System.out.println("  wrong-type refusal: " + e);
      return false;
    }
  }

  public static void main(String[] args) {
    floatClassifyLegs();
    doubleClassifyLegs();
    encodeLegs();
    narrowCasLegs();
    nandLegs();
    fillLegs();
    cstringLegs();
    nullRefusalLegs();
    memoryLegs();
    if (failures != 0) {
      System.out.println("AtomicFloatMemW313Check FAIL " + failures + "/" + checks);
      System.exit(1);
    }
    System.out.println("AtomicFloatMemW313Check PASS " + checks + " checks");
  }

  private static void floatClassifyLegs() {
    check("pos-float-negzero", FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1L
        && FloatClassifyOps.isFloatNegativeZero(0L) == 0L
        && FloatClassifyOps.isFloatNegativeZero(0x80000001L) == 0L);
    check("pos-float-nan", FloatClassifyOps.isFloatNaN(0x7FC00000L) == 1L
        && FloatClassifyOps.isFloatNaN(0xFFC00000L) == 1L
        && FloatClassifyOps.isFloatNaN(0x7F800001L) == 1L
        && FloatClassifyOps.isFloatNaN(0x7F800000L) == 0L);
    check("pos-float-inf-finite", FloatClassifyOps.isFloatInfinite(0xFF800000L) == 1L
        && FloatClassifyOps.isFloatFinite(0x7F7FFFFFL) == 1L
        && FloatClassifyOps.isFloatFinite(0x7F800000L) == 0L);
    check("pos-float-denormal", FloatClassifyOps.isFloatDenormalized(1L) == 1L
        && FloatClassifyOps.isFloatDenormalized(0x007FFFFFL) == 1L
        && FloatClassifyOps.isFloatDenormalized(0x00800000L) == 0L
        && FloatClassifyOps.isFloatDenormalized(0L) == 0L);
    check("pos-float-family-decode", DoubleFamily.isSubnormalBitsF(0x00000001)
        && DoubleFamily.decodeFloatMantissa(0x3F800000) == (1 << 23)
        && DoubleFamily.decodeFloatExponent(0x3F800000) == -23);
  }

  private static void doubleClassifyLegs() {
    check("pos-double-negzero", DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1L
        && DoubleClassifyOps.isDoubleNegativeZero(0L) == 0L
        && DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000001L) == 0L);
    check("pos-double-nan-inf", DoubleClassifyOps.isDoubleNaN(0x7FF8000000000000L) == 1L
        && DoubleClassifyOps.isDoubleNaN(0xFFF0000000000001L) == 1L
        && DoubleClassifyOps.isDoubleInfinite(0xFFF0000000000000L) == 1L
        && DoubleClassifyOps.isDoubleFinite(0x7FEFFFFFFFFFFFFFL) == 1L
        && DoubleClassifyOps.isDoubleFinite(0x7FF0000000000000L) == 0L);
    check("pos-double-denormal", DoubleClassifyOps.isDoubleDenormalized(0x000FFFFFFFFFFFFFL) == 1L
        && DoubleClassifyOps.isDoubleDenormalized(0x0010000000000000L) == 0L
        && DoubleFamily.isNaNBits(0x7FF0000000000001L)
        && !DoubleFamily.isFiniteBits(Double.POSITIVE_INFINITY));
    check("pos-double-decode", DoubleFamily.decodeDoubleMantissa(0x3FF0000000000000L) == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(0x3FF0000000000000L) == -52L);
  }

  private static BigInteger unsigned(long bits) {
    byte[] b = new byte[8];
    for (int i = 0; i < 8; i++) {
      b[i] = (byte) (bits >>> (56 - 8 * i));
    }
    return new BigInteger(1, b);
  }

  private static void encodeLegs() {
    long[] words = {0L, 1L, -1L, Long.MIN_VALUE, 0xFFF0F0F0F0F0F0F0L, 0x8000000000000001L};
    boolean okF = true;
    boolean okD = true;
    for (long w : words) {
      okF &= Float.floatToRawIntBits(PrimFloatEncodeOps.wordEncodeFloat(w, 0))
          == Float.floatToRawIntBits(unsigned(w).floatValue());
      okD &= Double.doubleToRawLongBits(PrimFloatEncodeOps.wordEncodeDouble(w, 0))
          == Double.doubleToRawLongBits(unsigned(w).doubleValue());
    }
    check("pos-word-encode-unsigned", okF && okD);
    check("pos-int-encode-min-wrap", PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0) > 0
        && Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1L, -2000L))
            == 0x8000000000000000L);
    check("pos-rint-specials", Double.isNaN(PrimFloatEncodeOps.rintDouble(Double.NaN))
        && PrimFloatEncodeOps.rintDouble(1.5) == 2.0
        && PrimFloatEncodeOps.rintFloat(Float.POSITIVE_INFINITY) == Float.POSITIVE_INFINITY);
  }

  private static void narrowCasLegs() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(64);
    ByteArrayOps.writeWord8(ba, 0, 0x80L);
    check("pos-cas8-sign-extended-witness",
        NarrowByteArrayCasOps.casInt8(ba, 0, 0x7F, 0xFF) == -128L
            && NarrowByteArrayCasOps.casInt8(ba, 0, -128L, 0xFF) == -128L
            && ByteArrayOps.indexWord8(ba, 0) == 0xFFL);
    check("pos-cas8-truncates-inputs",
        NarrowByteArrayCasOps.casInt8(ba, 0, 0x1FFL, 0x180L) == -1L
            && ByteArrayOps.indexWord8(ba, 0) == 0x80L);
    ByteArrayOps.writeWord16(ba, 2, 0x8000L);
    check("pos-cas16-sign-extended-witness",
        NarrowByteArrayCasOps.casInt16(ba, 2, 0x7FFF, 0xFFFF) == -32768L
            && NarrowByteArrayCasOps.casInt16(ba, 2, -32768L, 0xFFFF) == -32768L
            && ByteArrayOps.indexWord16(ba, 2) == 0xFFFFL);
    check("neg-cas8-index", refusedTyped(() -> NarrowByteArrayCasOps.casInt8(ba, -1, 0, 1))
        && refusedTyped(() -> NarrowByteArrayCasOps.casInt8(ba, 64, 0, 1))
        && refusedTyped(() -> NarrowByteArrayCasOps.casInt8(null, 0, 0, 1)));
    check("neg-cas16-index-overflow",
        refusedTyped(() -> NarrowByteArrayCasOps.casInt16(ba, Long.MAX_VALUE / 2 + 1, 0, 1))
            && refusedTyped(() -> NarrowByteArrayCasOps.casInt16(ba, 32, 0, 1)));
  }

  private static void nandLegs() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(64);
    ByteArrayOps.writeWord64(ba, 0, 0xFF00FF00FF00FF00L);
    long old = AtomicNandOps.array(ba, 0, 0x0F0F0F0F0F0F0F0FL, 0xFF00FF00FF00FF00L);
    check("pos-nand-array", old == 0xFF00FF00FF00FF00L
        && ByteArrayOps.indexWord64(ba, 0) == ~(0xFF00FF00FF00FF00L & 0x0F0F0F0F0F0F0F0FL));
    check("pos-nand-array-loss-stores-nothing",
        AtomicNandOps.array(ba, 0, 1L, 0L) == ByteArrayOps.indexWord64(ba, 0));
    check("neg-nand-nulls", refusedTyped(() -> AtomicNandOps.addr(null, 1, 0))
        && refusedTyped(() -> AtomicNandOps.array(null, 0, 1, 0))
        && refusedTyped(() -> AtomicNandOps.array(ba, -1, 1, 0)));
  }

  private static void fillLegs() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(64);
    PrimitiveFillOps.fillFloat(ba, 0, 1, 0x80000000L);
    PrimitiveFillOps.fillDouble(ba, 1, 1, Long.MIN_VALUE);
    check("pos-fill-negzero-collapses",
        ByteArrayOps.indexWord32(ba, 0) == 0L && ByteArrayOps.indexWord64(ba, 1) == 0L);
    PrimitiveFillOps.fillWord8(ba, 5, 1, 0x1FFL);
    check("pos-fill-truncates-value", ByteArrayOps.indexWord8(ba, 5) == 0xFFL);
    check("neg-fill-counts", refusedTyped(() -> PrimitiveFillOps.fillWord8(ba, 0, -1, 1))
        && refusedTyped(() -> PrimitiveFillOps.fillWord64(ba, 0, Long.MAX_VALUE / 8 + 1, 1))
        && refusedTyped(() -> PrimitiveFillOps.fillWord8(ba, 63, 2, 1))
        && refusedTyped(() -> PrimitiveFillOps.fillWord8(null, 0, 1, 1)));
    check("neg-fillptr", refusedTyped(() -> PrimitiveFillOps.fillPtr(ba, 0, -1, Addr.nullAddr()))
        && refusedTyped(() -> PrimitiveFillOps.fillPtr(ba, 0, 1, null)));
  }

  private static void cstringLegs() {
    Addr s = Addr.staticBytes(new byte[] {'h', 'i', 0, 'x'});
    check("pos-cstring-static", CStringOps.strlen(s) == 2L
        && "hi".equals(CStringOps.decodeCString(s))
        && CStringOps.strlen(Addr.staticBytes(new byte[] {'a', 'b'})) == 2L);
    check("pos-cstring-empty-at-end",
        CStringOps.strlen(s.plus(4)) == 0L && CStringOps.decodeCString(s.plus(4)).isEmpty());
    byte[] big = new byte[70000];
    Arrays.fill(big, (byte) 'a');
    check("neg-cstring-overlong-panic-decode",
        refusedTyped(() -> CStringOps.decodeCString(Addr.staticBytes(big))));
    check("neg-cstring-bounds", refusedTyped(() -> CStringOps.strlen(s.plus(5)))
        && refusedTyped(() -> CStringOps.strlen(s.plus(-1)))
        && refusedTyped(() -> CStringOps.decodeCString(null))
        && refusedTyped(() -> CStringOps.strlen(Addr.pure(0))));
  }

  private static void nullRefusalLegs() {
    check("reg-keepalive-null-fiber", refusedKeepAliveNullFiber());
    check("neg-ptr-atomic-nulls",
        refusedTyped(() -> AddrPointerAtomicOps.casAddr(null, Addr.nullAddr(), Addr.nullAddr()))
            && refusedTyped(() -> AddrPointerAtomicOps.exchangeAddr(Addr.pure(0), null)));
    check("neg-foreignptr-null-fallback",
        ForeignPtrOps.addConcFinalizer(null, null, null, null, null, null, null, null, null,
            null, null, null, null) == ForeignPtrOps.FALLBACK
            && ForeignPtrOps.addConcFinalizersChained(null, null, null, 0, null, null, null,
                null, null, null, null, null, null, null) == ForeignPtrOps.FALLBACK);
  }

  private static void memoryLegs() {
    boolean capOk = true;
    try {
      MemoryOps.requireMallocable(MemoryOps.MAX_MALLOC_BYTES, "malloc#");
    } catch (Throwable e) {
      capOk = false;
    }
    check("pos-malloc-cap-boundary", capOk);
    boolean overCap = false;
    try {
      MemoryOps.requireMallocable(Long.MAX_VALUE, "malloc#");
    } catch (OutOfMemoryError e) {
      overCap = true;
    }
    check("neg-malloc-negative-overcap",
        refusedTyped(() -> MemoryOps.requireMallocable(-1, "malloc#")) && overCap);
    check("pos-block-accounting", MemoryOps.mblocksForBlocks(1) == 1L
        && MemoryOps.allocatedGroupBlocks(3) == 3L
        && refusedTyped(() -> MemoryOps.mblocksForBlocks(0)));
  }
}
