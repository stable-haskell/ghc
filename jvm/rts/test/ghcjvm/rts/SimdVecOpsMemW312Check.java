// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Wave-312 triad for the SIMD/vector + memory-clusters audit
 * ({@link SimdVectorOps}, {@link VecByteArrayOps}, {@link VecIntegralOps},
 * {@link VecMinMaxOps}, {@link VecOffAddrOps}, {@link VecStructOps},
 * {@link MemoryOps}, {@link PrimitiveFillOps},
 * {@link ByteArrayPointerOps}, {@link NativePointerStoreOps}).
 *
 * <p>Regression: the {@code allowUserFfi} raw-word lane of
 * {@link ByteArrayPointerOps#readAddrArray} consulted the F-A2 pointer-cell
 * table by exact key only ({@code table.get(at)}), so a registered cell
 * partially overlapping the loaded word (e.g. a cell at byte offset 4
 * against the aligned word at 0) was missed and the raw bits were minted
 * as a pure token instead of delegating to the refusing F-A2 load. The fix
 * delegates whenever {@code firstOverlappingOffset(at)} finds any
 * overlapping cell, exactly like the pure logical lane.
 *
 * <p>Positive legs pin the audited contracts that must keep holding:
 * raw-lane exact-cell and unregistered-word loads, pure-lane unaligned
 * disjoint inert loads, {@code -0.0}/NaN min-max, unsigned W64 and
 * signed MIN/-1 division, negative-offset Addr fills in span, and the
 * SIMD byte-sum/scan oracle. Negative legs prove overflow/partial spans
 * refuse before any mutation on fills, vector transfers, pointer stores,
 * and the malloc cap guard.
 */
public final class SimdVecOpsMemW312Check {
  private SimdVecOpsMemW312Check() {}

  private static int failures;

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  private interface Throwing {
    void run() throws Throwable;
  }

  private static boolean refuses(Throwing action) {
    try {
      action.run();
      return false;
    } catch (Throwable t) {
      return true;
    }
  }

  private static String ex(Throwing action) {
    try {
      action.run();
      return "NO-THROW";
    } catch (Throwable t) {
      return t.getClass().getSimpleName() + ":" + t.getMessage();
    }
  }

  private static void rawPartialOverlapRegression() {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      ByteArray carrier = new ByteArray(64, true);
      Addr contents = carrier.mutableContents();
      NativeSegment src = (NativeSegment) contents.owner;
      try (NativeSegment target = new NativeSegment(16)) {
        // Registered cell at byte 4 partially overlaps the aligned word at 0.
        NativePointerStoreOps.writeAddrOffAt(contents, 4, target.addr(0));
        src.setLong(0, 0x1122334455667788L);
        check("reg-raw-partial-overlap-refuses",
            refuses(() -> ByteArrayPointerOps.readAddrArray(carrier, 0)),
            ex(() -> ByteArrayPointerOps.readAddrArray(carrier, 0)));
      }
    } finally {
      System.clearProperty("ghcjvm.allowUserFfi");
    }
  }

  private static void rawLanePositives() {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray exact = new ByteArray(64, true);
      Addr contents = exact.mutableContents();
      NativePointerStoreOps.writeAddrOffAt(contents, 0, target.addr(4));
      Addr got = ByteArrayPointerOps.readAddrArray(exact, 0);
      check("pos-raw-exact-cell-returns-target",
          got.owner == target && got.token == 4, got.profile() + "/" + got.token);
      ByteArray plain = new ByteArray(64, true);
      ByteArrayOps.writeInt64(plain, 0, 0x123456789ABCDEF0L);
      Addr raw = ByteArrayPointerOps.readAddrArray(plain, 0);
      check("pos-raw-unregistered-pure-bits",
          raw.profile() == Addr.Profile.PURE && raw.token == 0x123456789ABCDEF0L,
          Long.toHexString(raw.token));
    } finally {
      System.clearProperty("ghcjvm.allowUserFfi");
    }
  }

  private static void pureLaneUnaligned() {
    ByteArray carrier = new ByteArray(32);
    long word = 0x0102030405060708L;
    for (int b = 0; b < 8; b++) {
      carrier.writeInt8(1 + b, (byte) (word >>> (b * 8)));
    }
    Addr inert = ByteArrayPointerOps.readWord8ArrayAsAddr(carrier, 1);
    check("pos-pure-unaligned-disjoint-inert",
        inert.isInertWord() && ByteArrayOps.asInt64(carrier, 1) == word,
        "inert=" + inert.isInertWord());
    ByteArray pinned = new ByteArray(72, true);
    Addr contents = pinned.mutableContents();
    NativeSegment src = (NativeSegment) contents.owner;
    try (NativeSegment target = new NativeSegment(8)) {
      NativePointerStoreOps.writeAddrOffAt(contents, 8, target.addr(0));
      src.setLong(8, target.baseAddress());
      check("neg-pure-unaligned-overlap-refuses",
          refuses(() -> ByteArrayPointerOps.readWord8ArrayAsAddr(pinned, 9)),
          ex(() -> ByteArrayPointerOps.readWord8ArrayAsAddr(pinned, 9)));
    }
  }

  private static void minMaxAndIntegralPositives() {
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2;
    VecCarrier a = VecCarrier.of(f64, new long[] {0x8000000000000000L, 0x7FF0000000000001L});
    VecCarrier b = VecCarrier.of(f64, new long[] {0L, 0x3FF0000000000000L});
    VecCarrier mn = VecMinMaxOps.minMax(f64, false, a, b);
    VecCarrier mx = VecMinMaxOps.minMax(f64, true, a, b);
    check("pos-minmax-negzero-and-snan",
        mn.lane(0) == Long.MIN_VALUE && mx.lane(0) == 0L
            && mn.lane(1) == 0x7FF0000000000001L && mx.lane(1) == 0x7FF0000000000001L,
        Long.toHexString(mn.lane(0)) + "/" + Long.toHexString(mn.lane(1)));
    VecCarrier.Kind w64 = VecCarrier.Kind.W64x2;
    VecCarrier x = VecCarrier.of(w64, new long[] {-1L, Long.MIN_VALUE});
    VecCarrier y = VecCarrier.of(w64, new long[] {2L, 3L});
    VecCarrier q = VecIntegralOps.quot(w64, x, y);
    VecCarrier r = VecIntegralOps.rem(w64, x, y);
    check("pos-integral-w64-unsigned",
        q.lane(0) == 0x7FFFFFFFFFFFFFFFL && r.lane(0) == 1L
            && q.lane(1) == Long.divideUnsigned(Long.MIN_VALUE, 3L),
        Long.toHexString(q.lane(0)));
    VecCarrier.Kind i8 = VecCarrier.Kind.I8x16;
    long[] xs = new long[16];
    long[] ys = new long[16];
    Arrays.fill(xs, -128L);
    Arrays.fill(ys, -1L);
    VecCarrier qi = VecIntegralOps.quot(i8, VecCarrier.of(i8, xs), VecCarrier.of(i8, ys));
    VecCarrier ri = VecIntegralOps.rem(i8, VecCarrier.of(i8, xs), VecCarrier.of(i8, ys));
    check("pos-integral-i8-min-neg1-wrap", qi.lane(0) == -128L && ri.lane(0) == 0L,
        qi.lane(0) + "," + ri.lane(0));
  }

  private static void fillAndVectorNegatives() {
    ByteArray ba = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      ba.writeInt8(i, (byte) 0x5A);
    }
    check("neg-fill-overflow-count-refuses-nomutate",
        refuses(() -> PrimitiveFillOps.fillWord64(ba, 0, Long.MAX_VALUE / 8 + 1, 0))
            && ByteArrayOps.indexWord8(ba, 0) == 0x5A,
        ex(() -> PrimitiveFillOps.fillWord64(ba, 0, Long.MAX_VALUE / 8 + 1, 0)));
    check("neg-fill-neg-off-bytearray-refuses",
        refuses(() -> PrimitiveFillOps.fillWord8(ba, -1, 1, 0)),
        ex(() -> PrimitiveFillOps.fillWord8(ba, -1, 1, 0)));
    try (NativeSegment seg = new NativeSegment(64)) {
      PrimitiveFillOps.fillWord16(seg.addr(16), -4, 2, 0xBEEF);
      check("pos-fill-neg-off-addr-in-span",
          seg.addr(0).readInt16OffAt(8) == (short) 0xBEEF
              && seg.addr(0).readInt16OffAt(10) == (short) 0xBEEF,
          seg.addr(0).readInt16OffAt(8));
    }
    VecCarrier.Kind k = VecCarrier.Kind.W64x2;
    ByteArray vecBa = new ByteArray(64);
    check("neg-vecba-overflow-index-refuses",
        refuses(() -> VecByteArrayOps.readArray(vecBa, Long.MAX_VALUE / 2, k)),
        ex(() -> VecByteArrayOps.readArray(vecBa, Long.MAX_VALUE / 2, k)));
    try (NativeSegment seg = new NativeSegment(32)) {
      seg.setLong(24, 0x5A5A5A5A5A5A5A5AL);
      VecCarrier v = VecCarrier.of(k, new long[] {1L, 2L});
      check("neg-vecoff-partial-write-refuses-nomutate",
          refuses(() -> VecOffAddrOps.writeOffAddr(seg.addr(24), 0, v, k))
              && seg.getLong(24) == 0x5A5A5A5A5A5A5A5AL,
          ex(() -> VecOffAddrOps.writeOffAddr(seg.addr(24), 0, v, k)));
      check("neg-nps-partial-cell-refuses",
          refuses(() -> NativePointerStoreOps.writeAddrOffAt(seg.addr(0), 28, seg.addr(0))),
          ex(() -> NativePointerStoreOps.writeAddrOffAt(seg.addr(0), 28, seg.addr(0))));
    }
    check("neg-memory-cap-and-negative-refuse",
        !refuses(() -> MemoryOps.requireMallocable(MemoryOps.MAX_MALLOC_BYTES, "x"))
            && refuses(() -> MemoryOps.requireMallocable(MemoryOps.MAX_MALLOC_BYTES + 1, "x"))
            && refuses(() -> MemoryOps.requireMallocable(-1, "x")),
        ex(() -> MemoryOps.requireMallocable(-1, "x")));
  }

  private static void simdOraclePositive() {
    long[] words = {0x0102030405060708L, 0xFF00FF00FF00FF00L, 0L, 0x7F7F7F7F7F7F7F7FL};
    byte[] bytes = new byte[32];
    for (int i = 0; i < words.length; i++) {
      for (int b = 0; b < 8; b++) {
        bytes[i * 8 + b] = (byte) (words[i] >>> (b * 8));
      }
    }
    long wantSum = 0;
    for (int i = 3; i < 3 + 21; i++) {
      wantSum += bytes[i] & 0xFFL;
    }
    int wantIdx = -1;
    for (int i = 3; i < 3 + 21; i++) {
      if (bytes[i] == (byte) 0x7F) {
        wantIdx = i;
        break;
      }
    }
    check("pos-simd-sum-index-oracle",
        SimdVectorOps.sumUnsignedBytes(words, 3, 21) == wantSum
            && SimdVectorOps.indexOfByte(words, 3, 21, (byte) 0x7F) == wantIdx
            && SimdVectorOps.indexOfByte(words, 3, 21, (byte) 0x55) == -1,
        wantSum + "/" + wantIdx);
    check("neg-simd-zero-len-past-end-refuses",
        refuses(() -> SimdVectorOps.sumUnsignedBytes(words, 33, 0)),
        ex(() -> SimdVectorOps.sumUnsignedBytes(words, 33, 0)));
  }

  public static void main(String[] args) {
    rawPartialOverlapRegression();
    rawLanePositives();
    pureLaneUnaligned();
    minMaxAndIntegralPositives();
    fillAndVectorNegatives();
    simdOraclePositive();
    if (failures != 0) {
      System.out.println("SimdVecOpsMemW312Check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("SimdVecOpsMemW312Check PASS");
  }
}
