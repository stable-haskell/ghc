// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * W310 triad check: compact resize/auto-growth accounting, MemoryOps caps,
 * PrimitiveFillOps spans, and pointer-store bounds.
 *
 * <p>Regression: autosize/group overflow paths in
 * {@link CompactBlockAccounting} threw bare {@code ArithmeticException
 * ("long overflow")} naming neither operation nor input, unlike every
 * sibling refusal. Positive: exact pinned byte/word accounting at
 * boundaries. Negative: overflow/negative/out-of-span inputs refuse with
 * state unchanged.
 */
public final class CompactResizeMemW310Check {
  private CompactResizeMemW310Check() {}

  private static int failures;

  private static void check(String name, boolean ok, Object detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) {
      failures++;
    }
  }

  private interface Run {
    void run() throws Throwable;
  }

  private static Throwable caught(Run r) {
    try {
      r.run();
      return null;
    } catch (Throwable t) {
      return t;
    }
  }

  private static boolean named(Throwable t, String needle) {
    return t instanceof ArithmeticException
        && t.getMessage() != null
        && t.getMessage().contains(needle);
  }

  public static void main(String[] args) throws Exception {
    regression();
    positive();
    negative();
    if (failures != 0) {
      System.out.println("CompactResizeMemW310Check FAIL " + failures);
      System.exit(1);
    }
    System.out.println("CompactResizeMemW310Check PASS");
  }

  private static void regression() {
    long autoOverflow = (Long.MAX_VALUE / 8 / 512) * 512 + 512;
    Throwable t1 = caught(() -> CompactBlockAccounting.autoNextAlignedBytes(autoOverflow, 0));
    check("reg-autosize-auto-overflow-named", named(t1, "autosize auto-block overflow: auto=" + autoOverflow), t1);
    Throwable t2 = caught(() -> CompactBlockAccounting.autoNextAlignedBytes(0, Long.MAX_VALUE));
    check("reg-autosize-payload-overflow-named", named(t2, "autosize payload overflow: sizeW=" + Long.MAX_VALUE), t2);
    Throwable t3 = caught(() -> CompactBlockAccounting.groupBlocksForMblocks(Long.MAX_VALUE));
    check("reg-group-overflow-named", named(t3, "megablock group overflow: mblocks=" + Long.MAX_VALUE), t3);
    CompactBlockAccounting.Region saturated =
        new CompactBlockAccounting.Region(Long.MAX_VALUE, 0, 512);
    Throwable t4 = caught(() -> CompactBlockAccounting.resize(saturated, 0));
    check("reg-resize-total-overflow-named", named(t4, "region total overflow"), t4);
    Throwable t5 = caught(() -> CompactBlockAccounting.autoAppend(saturated, 0));
    check("reg-autoappend-total-overflow-named", named(t5, "region total overflow"), t5);
    check("reg-saturated-unchanged",
        saturated.totalGroupBlocks() == Long.MAX_VALUE && saturated.autoBlockWords() == 512, saturated);
  }

  private static void positive() throws Exception {
    check("pos-new0", CompactBlockAccounting.newRegion(0).totalGroupBlocks() == 1
        && CompactBlockAccounting.newRegion(0).autoBlockWords() == 512, "1 block/512w");
    CompactBlockAccounting.Region grown =
        CompactBlockAccounting.resize(CompactBlockAccounting.newRegion(0), 0);
    check("pos-resize0-appends", grown.totalGroupBlocks() == 2 && grown.totalGroupAllocatorBytes() == 8192, grown);
    check("pos-clamp", CompactBlockAccounting.newAlignedBytes(10_000_000) == 1032192, "252 blocks");
    check("pos-mblocks-252-253-508-509",
        CompactBlockAccounting.mblocksForBlocks(252) == 1
            && CompactBlockAccounting.mblocksForBlocks(253) == 2
            && CompactBlockAccounting.mblocksForBlocks(508) == 2
            && CompactBlockAccounting.mblocksForBlocks(509) == 3, "1/2/2/3");
    check("pos-group-inventory-253",
        CompactBlockAccounting.allocatedGroupBlocks(253) == 508
            && CompactBlockAccounting.inventoryBlocks(253) == 504, "508/504");
    CompactBlockAccounting.Region autoLarge =
        CompactBlockAccounting.autoAppend(CompactBlockAccounting.newRegion(0), 200000);
    check("pos-autoappend-large", autoLarge.totalGroupBlocks() == 509
        && autoLarge.totalInventoryBlocks() == 505 && autoLarge.autoBlockWords() == 512, autoLarge);
    check("pos-live-new-resize-size",
        CompactRegionOps.size(CompactRegionOps.newRegion(0)) == 4096, "4096");
    Object live = CompactRegionOps.newRegion(0);
    CompactRegionOps.resize(live, 0);
    CompactRegionOps.resize(live, 4073);
    check("pos-live-resize-accumulates", CompactRegionOps.size(live) == 4096 + 4096 + 8192, CompactRegionOps.size(live));
    MemoryOps.requireMallocable(MemoryOps.MAX_MALLOC_BYTES, "w310");
    check("pos-mallocable-at-cap", true, MemoryOps.MAX_MALLOC_BYTES);
    ByteArray ba = new ByteArray(32);
    PrimitiveFillOps.fillWord16(ba, 2, 2, 0x123456);
    check("pos-fill-word16-ba", ByteArrayOps.indexWord16(ba, 2) == 0x3456
        && ByteArrayOps.indexWord16(ba, 3) == 0x3456, "0x3456 x2");
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr base = Addr.nativeAddr(seg, 16);
      PrimitiveFillOps.fillWord64(base, -1, 1, 0x0102030405060708L);
      check("pos-fill-addr-negative-off-in-span", seg.getLong(8) == 0x0102030405060708L, seg.getLong(8));
      NativePointerStoreOps.writeAddrOff(base, 0, Addr.pure(0x1122334455667788L));
      check("pos-ptrstore-addr", seg.getLong(16) == 0x1122334455667788L, seg.getLong(16));
      ByteArrayPointerOps.writeAddrArray(ba, 1, Addr.pure(0x0102030405060708L));
      check("pos-ptrstore-ba", ByteArrayOps.indexInt64(ba, 1) == 0x0102030405060708L, ByteArrayOps.indexInt64(ba, 1));
    } finally {
      seg.close();
    }
  }

  private static void negative() throws Exception {
    check("neg-new-negative", caught(() -> CompactBlockAccounting.newAlignedBytes(-1))
        instanceof IllegalArgumentException, "IAE");
    check("neg-resize-negative", caught(() -> CompactBlockAccounting.resizeAlignedBytes(-1))
        instanceof IllegalArgumentException, "IAE");
    check("neg-mblocks-zero", caught(() -> CompactBlockAccounting.mblocksForBlocks(0))
        instanceof IllegalArgumentException, "IAE");
    check("neg-mblocks-heap-bound", caught(() -> CompactBlockAccounting.mblocksForBlocks(2147483647L))
        instanceof ArithmeticException, "AE");
    check("neg-mallocable-negative", caught(() -> MemoryOps.requireMallocable(-1, "w310"))
        instanceof IllegalStateException, "ISE named");
    check("neg-mallocable-over-cap", caught(() -> MemoryOps.requireMallocable(MemoryOps.MAX_MALLOC_BYTES + 1, "w310"))
        instanceof OutOfMemoryError, "OOM named");
    Object live = CompactRegionOps.newRegion(0);
    check("neg-live-new-zero-block", caught(() -> CompactRegionOps.newRegion(-104))
        instanceof IllegalStateException, "ISE");
    check("neg-live-resize-zero-block",
        caught(() -> CompactRegionOps.resize(live, -24)) instanceof IllegalStateException, "ISE");
    check("neg-live-resize-unchanged", CompactRegionOps.size(live) == 4096, CompactRegionOps.size(live));
    ByteArray ba = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      ba.writeInt8(i, (byte) 0x11);
    }
    check("neg-fill-negative-count", caught(() -> PrimitiveFillOps.fillWord8(ba, 0, -1, 0xFF))
        instanceof IndexOutOfBoundsException, "IOOBE");
    check("neg-fill-negative-off-ba", caught(() -> PrimitiveFillOps.fillWord8(ba, -1, 1, 0xFF))
        instanceof IndexOutOfBoundsException, "IOOBE");
    check("neg-fill-span-overflow", caught(() -> PrimitiveFillOps.fillWord64(ba, Long.MAX_VALUE, 1, 0xFF))
        instanceof IndexOutOfBoundsException, "IOOBE");
    check("neg-fill-past-end-zero-count", caught(() -> PrimitiveFillOps.fillWord8(ba, 33, 0, 0xFF))
        instanceof IndexOutOfBoundsException, "IOOBE");
    boolean untouched = true;
    for (int i = 0; i < 32; i++) {
      untouched &= ByteArrayOps.indexWord8(ba, i) == 0x11;
    }
    check("neg-fill-bytes-unchanged", untouched, "0x11 preserved");
    NativeSegment seg = new NativeSegment(64);
    try {
      for (int i = 0; i < 64; i++) {
        seg.setByte(i, (byte) 0x22);
      }
      Addr base = Addr.nativeAddr(seg, 16);
      check("neg-ptrstore-out-of-span", caught(() -> NativePointerStoreOps.writeAddrOff(base, 100, Addr.pure(1)))
          instanceof IndexOutOfBoundsException, "IOOBE");
      check("neg-attrstore-index-overflow",
          caught(() -> NativePointerStoreOps.writeAddrOff(base, Long.MAX_VALUE, Addr.pure(1)))
              instanceof IndexOutOfBoundsException, "IOOBE");
      check("neg-ba-ptrstore-negative", caught(() -> ByteArrayPointerOps.writeAddrArray(ba, -1, Addr.pure(1)))
          instanceof IndexOutOfBoundsException, "IOOBE");
      boolean segUntouched = true;
      for (int i = 0; i < 64; i++) {
        segUntouched &= Byte.toUnsignedLong(seg.getByte(i)) == 0x22;
      }
      check("neg-ptrstore-bytes-unchanged", segUntouched, "0x22 preserved");
    } finally {
      seg.close();
    }
    check("neg-copyresume-null", caught(() -> new CompactCopyResume(null))
        instanceof NullPointerException, "NPE");
  }
}
