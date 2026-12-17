// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;

/**
 * W309 triad check: subword CAS masking/sign, absolute-alignment 64-bit CAS
 * on sliced owners, float/double classify + decode + encode edges, and
 * fill/memory negative/overflow refusals.
 *
 * <p>Regression leg: {@code casWord64} delegated to {@code Addr.casWord},
 * whose relative-token alignment check refused absolutely-aligned lanes on
 * sliced/borrowed owners (token 7 on a base==1 (mod 8) slice) under the
 * wrong primop name, while casWord8/16/32 on the same owner succeeded.
 * The 64-bit lane now runs its own gated CX under the absolute contract.
 */
public final class AtomicFloatMemW309Check {
  private static int checks;

  private AtomicFloatMemW309Check() {}

  private static void check(String name, boolean ok) {
    if (!ok) throw new AssertionError(name);
    checks++;
    System.out.println("ok w309: " + name);
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
    } catch (Throwable t) {
      if (!type.isInstance(t)) throw new AssertionError(name + " wrong refusal: " + t, t);
      checks++;
      System.out.println("ok w309: " + name);
      return;
    }
    throw new AssertionError(name + " admitted");
  }

  /** Sliced borrowed owner with base == 1 (mod 8), or null if none found. */
  private static NativeSegment sliceBase1Mod8(ByteBuffer[] keep) {
    for (int pos = 1; pos < 8; pos++) {
      ByteBuffer direct = ByteBuffer.allocateDirect(64);
      direct.position(pos);
      NativeSegment seg = NativeSegment.borrowPinnedBuffer(direct.slice());
      if ((seg.baseAddress() & 7L) == 1L) {
        keep[0] = direct;
        return seg;
      }
    }
    return null;
  }

  private static void slicedAlignmentRegression() {
    ByteBuffer[] keep = new ByteBuffer[1];
    NativeSegment seg = sliceBase1Mod8(keep);
    check("reg-slice-fixture", seg != null && (seg.baseAddress() & 7L) == 1L);
    // Regression: token 7 is absolutely 8-aligned (base 1 + 7); pre-fix the
    // delegated relative check refused it. Win + witness + store now.
    seg.setLong(7, 0x1122334455667788L);
    check("reg-cas64-abs-aligned-win",
        NarrowAddrCasOps.casWord64(seg.addr(7), 0x1122334455667788L, 0x99L)
            == 0x1122334455667788L);
    check("reg-cas64-abs-aligned-store", seg.getLong(7) == 0x99L);
    check("reg-cas64-abs-aligned-loss-witness",
        NarrowAddrCasOps.casWord64(seg.addr(7), 0L, 0x55L) == 0x99L && seg.getLong(7) == 0x99L);
    // Positive siblings on the same owner: cas32 token 3 (abs == 4 mod 8).
    seg.setInt(3, 0x55667788);
    check("pos-cas32-abs-aligned",
        NarrowAddrCasOps.casWord32(seg.addr(3), 0x55667788L, 0x01020304L) == 0x55667788L);
    // Negative: absolutely misaligned lanes still refuse, no store.
    refuses("neg-cas64-abs-misaligned", () -> NarrowAddrCasOps.casWord64(seg.addr(0), 0, 1),
        IndexOutOfBoundsException.class);
    refuses("neg-cas32-abs-misaligned", () -> NarrowAddrCasOps.casWord32(seg.addr(4), 0, 1),
        IndexOutOfBoundsException.class);
    refuses("neg-cas64-null", () -> NarrowAddrCasOps.casWord64(null, 0, 1),
        IllegalStateException.class);
    check("neg-cas64-no-store", seg.getLong(7) == 0x99L);
  }

  private static void maskingAndSign() {
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setByte(0, (byte) 0xFF);
      check("pos-word8-witness-unsigned",
          SubwordAddrCasOps.casWord8(seg.addr(0), 0xFFL, 0x80L) == 0xFFL);
      check("pos-word8-store", seg.getByte(0) == (byte) 0x80);
      seg.setShort(2, (short) 0xFFFF);
      check("pos-word16-witness-unsigned",
          SubwordAddrCasOps.casWord16(seg.addr(2), 0xFFFFL, 0x8000L) == 0xFFFFL);
      seg.setInt(4, 0x80000000);
      check("pos-word32-witness-unsigned",
          NarrowAddrCasOps.casWord32(seg.addr(4), 0x80000000L, 0xFFFFFFFFL) == 0x80000000L);
      check("pos-word32-witness-ones",
          NarrowAddrCasOps.casWord32(seg.addr(4), 0xFFFFFFFFL, 0L) == 0xFFFFFFFFL);
      // NAND single-step: witness is OLD, store is ~(old & operand).
      seg.setLong(8, 0xF0F0L);
      check("pos-nand-addr-witness", AtomicNandOps.addr(seg.addr(8), 0x0FF0L, 0xF0F0L) == 0xF0F0L);
      check("pos-nand-addr-store", seg.getLong(8) == ~(0xF0F0L & 0x0FF0L));
      refuses("neg-nand-null", () -> AtomicNandOps.addr(null, 1, 0), IllegalStateException.class);
    }
    ByteArray ba = ByteArrayOps.newByteArray(8);
    ByteArrayOps.writeWord8(ba, 0, 0x80);
    check("pos-int8-witness-sign-extended",
        NarrowByteArrayCasOps.casInt8(ba, 0, -128, -1) == -128L);
    ByteArrayOps.writeWord16(ba, 1, 0x8000);
    check("pos-int16-witness-sign-extended",
        NarrowByteArrayCasOps.casInt16(ba, 1, -32768, -1) == -32768L);
    ByteArrayOps.writeWord64(ba, 0, 0xF0F0L);
    check("pos-nand-array-witness",
        AtomicNandOps.array(ba, 0, 0x0FF0L, 0xF0F0L) == 0xF0F0L
            && ByteArrayOps.indexWord64(ba, 0) == ~(0xF0F0L & 0x0FF0L));
    refuses("neg-ba8-negative-index", () -> NarrowByteArrayCasOps.casInt8(ba, -1, 0, 1),
        IndexOutOfBoundsException.class);
    refuses("neg-ba16-overflow-index",
        () -> NarrowByteArrayCasOps.casInt16(ba, Long.MAX_VALUE / 2 + 1, 0, 1),
        IndexOutOfBoundsException.class);
  }

  private static void floatEdges() {
    // Classify: -0.0, subnormal, NaN payload, Inf, both signs.
    check("pos-f-negzero", FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1
        && FloatClassifyOps.isFloatNaN(0x80000000L) == 0
        && FloatClassifyOps.isFloatFinite(0x80000000L) == 1);
    check("pos-f-subnormal", FloatClassifyOps.isFloatDenormalized(0x00000001L) == 1
        && FloatClassifyOps.isFloatDenormalized(0x807FFFFFL) == 1
        && FloatClassifyOps.isFloatDenormalized(0x00800000L) == 0);
    check("pos-f-nan-inf", FloatClassifyOps.isFloatNaN(0xFFC01234L) == 1
        && FloatClassifyOps.isFloatInfinite(0xFF800000L) == 1
        && FloatClassifyOps.isFloatFinite(0x7F800000L) == 0);
    check("pos-d-negzero", DoubleClassifyOps.isDoubleNegativeZero(Long.MIN_VALUE) == 1
        && DoubleClassifyOps.isDoubleFinite(Long.MIN_VALUE) == 1);
    check("pos-d-subnormal-nan", DoubleClassifyOps.isDoubleDenormalized(1L) == 1
        && DoubleClassifyOps.isDoubleDenormalized(0x000FFFFFFFFFFFFFL) == 1
        && DoubleClassifyOps.isDoubleNaN(0xFFF8000000001234L) == 1
        && DoubleClassifyOps.isDoubleInfinite(0x7FF0000000000000L) == 1);
    // Decode (DoubleFamily): -0.0 -> (0,0); smallest subnormals normalize.
    check("pos-decode-negzero", DoubleFamily.decodeDoubleMantissa(Long.MIN_VALUE) == 0
        && DoubleFamily.decodeDoubleExponent(Long.MIN_VALUE) == 0
        && DoubleFamily.decodeFloatMantissa(0x80000000) == 0
        && DoubleFamily.decodeFloatExponent(0x80000000) == 0);
    check("pos-decode-min-subnormal-d", DoubleFamily.decodeDoubleMantissa(1L) == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(1L) == -1126L);
    check("pos-decode-min-subnormal-f", DoubleFamily.decodeFloatMantissa(1) == (1 << 23)
        && DoubleFamily.decodeFloatExponent(1) == -172);
    check("pos-decode-one", DoubleFamily.decodeDoubleMantissa(0x3FF0000000000000L) == (1L << 52)
        && DoubleFamily.decodeDoubleExponent(0x3FF0000000000000L) == -52L);
    // Encode: INT64_MIN wraps to POSITIVE 2^63 (pinned C __abs wrap).
    check("pos-encode-intmin-d", PrimFloatEncodeOps.intEncodeDouble(Long.MIN_VALUE, 0)
        == 9223372036854775808.0d);
    check("pos-encode-intmin-f", PrimFloatEncodeOps.intEncodeFloat(Long.MIN_VALUE, 0)
        == 9223372036854775808.0f);
    check("pos-encode-neg-underflow-negzero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.intEncodeDouble(-1, -40000)) == Long.MIN_VALUE);
    check("pos-encode-zero-huge-exp",
        PrimFloatEncodeOps.wordEncodeDouble(0, Long.MAX_VALUE) == 0.0d);
    // rint: pinned +0.0 results and exact NaN payload preservation.
    check("pos-rint-half-to-poszero",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(-0.5)) == 0L
            && Float.floatToRawIntBits(PrimFloatEncodeOps.rintFloat(-0.5f)) == 0);
    check("pos-rint-nan-payload",
        Double.doubleToRawLongBits(PrimFloatEncodeOps.rintDouble(
            Double.longBitsToDouble(0x7FF8000000001234L))) == 0x7FF8000000001234L);
    check("pos-rint-ties-even", PrimFloatEncodeOps.rintDouble(2.5) == 2.0
        && PrimFloatEncodeOps.rintDouble(1.5) == 2.0);
  }

  private static void fillAndMemoryBounds() {
    ByteArray ba = ByteArrayOps.newByteArray(16);
    for (int i = 0; i < 16; i++) ba.writeInt8(i, (byte) 0x5A);
    refuses("neg-fill-negative-count", () -> PrimitiveFillOps.fillWord64(ba, 0, -1, 7),
        IndexOutOfBoundsException.class);
    refuses("neg-fill-negative-off-ba", () -> PrimitiveFillOps.fillWord64(ba, -1, 1, 7),
        IndexOutOfBoundsException.class);
    refuses("neg-fill-overflow-off",
        () -> PrimitiveFillOps.fillWord64(ba, Long.MAX_VALUE / 8 + 1, 1, 7),
        IndexOutOfBoundsException.class);
    refuses("neg-fill-past-end", () -> PrimitiveFillOps.fillWord64(ba, 1, 2, 7),
        IndexOutOfBoundsException.class);
    refuses("neg-fill-null-dst", () -> PrimitiveFillOps.fillWord64(null, 0, 1, 7),
        IllegalStateException.class);
    check("neg-fill-state-intact", ByteArrayOps.indexWord8(ba, 0) == 0x5AL
        && ByteArrayOps.indexWord8(ba, 15) == 0x5AL);
    // -0.0 fill collapses to +0.0 (pinned C x==0); NaN payload preserved.
    PrimitiveFillOps.fillDouble(ba, 0, 1, Long.MIN_VALUE);
    check("pos-fill-negzero-collapses", ByteArrayOps.indexWord64(ba, 0) == 0L);
    PrimitiveFillOps.fillDouble(ba, 0, 1, 0x7FF8000000001234L);
    check("pos-fill-nan-payload", ByteArrayOps.indexWord64(ba, 0) == 0x7FF8000000001234L);
    PrimitiveFillOps.fillFloat(ba, 0, 1, 0x80000000L);
    check("pos-fill-float-negzero", ByteArrayOps.indexWord32(ba, 0) == 0L);
    refuses("neg-mem-negative", () -> MemoryOps.requireMallocable(-1, "alloc"),
        IllegalStateException.class);
    refuses("neg-mem-over-cap", () -> MemoryOps.requireMallocable(Long.MAX_VALUE, "alloc"),
        OutOfMemoryError.class);
    check("pos-mem-at-cap-ok", runsClean(() -> MemoryOps.requireMallocable(
        MemoryOps.MAX_MALLOC_BYTES, "alloc")));
    refuses("neg-mem-mblocks-zero", () -> MemoryOps.mblocksForBlocks(0),
        IllegalArgumentException.class);
    check("pos-mem-block-sizes", MemoryOps.blockSize() == 4096
        && MemoryOps.mblockSize() == 1048576 && MemoryOps.blocksPerMblock() == 252);
  }

  private static boolean runsClean(Runnable r) {
    try {
      r.run();
      return true;
    } catch (Throwable t) {
      return false;
    }
  }

  public static void main(String[] args) {
    slicedAlignmentRegression();
    maskingAndSign();
    floatEdges();
    fillAndMemoryBounds();
    System.out.println("atomic-float-mem-w309-checks " + checks + " passed");
  }
}
