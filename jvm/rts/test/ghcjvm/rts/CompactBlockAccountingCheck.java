// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Standalone checks for {@link CompactBlockAccounting}: positive, boundary, and overflow cases
 * for the pinned compact allocation-size/resize algorithm. No compact primop is implemented or
 * claimed here; full compact graph/static-provenance/publication/import lifetimes remain
 * explicit out-of-scope dependencies.
 */
public final class CompactBlockAccountingCheck {
  private CompactBlockAccountingCheck() {}

  public static void main(String[] args) {
    run();
  }

  private static void run() {
    // Frozen contract constants.
    eq("block size", CompactBlockAccounting.BLOCK_SIZE, 4096L);
    eq("blocks per mblock", CompactBlockAccounting.BLOCKS_PER_MBLOCK, 252L);
    eq("max aligned bytes", CompactBlockAccounting.MAX_ALIGNED_BYTES, 1032192L);
    eq("new overhead", CompactBlockAccounting.NEW_OVERHEAD_BYTES, 104L);
    eq("resize overhead", CompactBlockAccounting.RESIZE_OVERHEAD_BYTES, 24L);
    eq("max auto words", CompactBlockAccounting.MAX_AUTO_BLOCK_WORDS, 129024L);
    eq("first block off", CompactBlockAccounting.FIRST_BLOCK_OFF, 16384L);

    // Alignment positives and boundaries.
    eq("round 0", CompactBlockAccounting.blockRoundUp(0), 0L);
    eq("round 1", CompactBlockAccounting.blockRoundUp(1), 4096L);
    eq("round exact", CompactBlockAccounting.blockRoundUp(4096), 4096L);
    eq("round exact+1", CompactBlockAccounting.blockRoundUp(4097), 8192L);

    // compactNew positives.
    eq("new(0) aligned", CompactBlockAccounting.newAlignedBytes(0), 4096L);
    eq("new(0) blocks", CompactBlockAccounting.newBlocks(0), 1L);
    eq("new(0) auto", CompactBlockAccounting.newAutoBlockWords(0), 512L);
    eq("new(0) allocator", CompactBlockAccounting.newAllocatorBytes(0), 4096L);
    eq("new(0) words", CompactBlockAccounting.newTotalWords(0), 512L);
    eq("new exact-fill 3992", CompactBlockAccounting.newAlignedBytes(3992), 4096L);
    eq("new exact-fill+1 3993", CompactBlockAccounting.newAlignedBytes(3993), 8192L);
    eq("new 3993 blocks", CompactBlockAccounting.newBlocks(3993), 2L);

    // compactNew clamp boundaries.
    eq("new exact-max 1032088", CompactBlockAccounting.newAlignedBytes(1032088), 1032192L);
    eq("new exact-max blocks", CompactBlockAccounting.newBlocks(1032088), 252L);
    eq("new exact-max auto", CompactBlockAccounting.newAutoBlockWords(1032088), 129024L);
    eq("new max+1 1032089 clamps", CompactBlockAccounting.newAlignedBytes(1032089), 1032192L);
    eq("new huge clamps", CompactBlockAccounting.newAlignedBytes(10_000_000), 1032192L);
    eq("new huge blocks", CompactBlockAccounting.newBlocks(10_000_000), 252L);

    // compactResize positives.
    eq("resize(0) aligned", CompactBlockAccounting.resizeAlignedBytes(0), 4096L);
    eq("resize(0) blocks", CompactBlockAccounting.resizeBlocks(0), 1L);
    eq("resize(0) auto", CompactBlockAccounting.resizeAutoBlockWords(0), 512L);
    eq("resize exact-fill 4072", CompactBlockAccounting.resizeAlignedBytes(4072), 4096L);
    eq("resize exact-fill+1 4073", CompactBlockAccounting.resizeAlignedBytes(4073), 8192L);
    eq("resize 4073 blocks", CompactBlockAccounting.resizeBlocks(4073), 2L);

    // compactResize clamp boundaries.
    eq("resize exact-max 1032168", CompactBlockAccounting.resizeAlignedBytes(1032168), 1032192L);
    eq("resize exact-max blocks", CompactBlockAccounting.resizeBlocks(1032168), 252L);
    eq("resize max+1 clamps", CompactBlockAccounting.resizeAlignedBytes(1032169), 1032192L);
    eq("resize huge clamps", CompactBlockAccounting.resizeAlignedBytes(50_000_000), 1032192L);

    // Allocator size, not used bytes.
    eq("allocator not used: new(100)", CompactBlockAccounting.newAllocatorBytes(100), 4096L);
    CompactBlockAccounting.Region usedProbe = CompactBlockAccounting.newRegion(100);
    eq("region allocator bytes for 100 requested", usedProbe.totalGroupAllocatorBytes(), 4096L);
    if (usedProbe.totalGroupAllocatorBytes() == 100 + 104) {
      throw new AssertionError("reported used bytes instead of allocator size");
    }

    // Resize always appends, even for zero growth; autosize replaced unconditionally.
    CompactBlockAccounting.Region zero = CompactBlockAccounting.newRegion(0);
    eq("newRegion(0) group", zero.totalGroupBlocks(), 1L);
    eq("newRegion(0) inventory", zero.totalInventoryBlocks(), 1L);
    eq("newRegion(0) auto", zero.autoBlockWords(), 512L);
    CompactBlockAccounting.Region grown = CompactBlockAccounting.resize(zero, 0);
    eq("zero resize appends one block", grown.totalGroupBlocks(), 2L);
    eq("zero resize inventory", grown.totalInventoryBlocks(), 2L);
    eq("zero resize auto", grown.autoBlockWords(), 512L);

    // Repeated zero-resize grows by exactly one block per call.
    CompactBlockAccounting.Region rep = CompactBlockAccounting.newRegion(0);
    for (int i = 1; i <= 5; i++) {
      rep = CompactBlockAccounting.resize(rep, 0);
      eq("repeated zero-resize step " + i + " group", rep.totalGroupBlocks(), 1L + i);
      eq("repeated zero-resize step " + i + " inventory", rep.totalInventoryBlocks(), 1L + i);
      eq("repeated zero-resize step " + i + " auto", rep.autoBlockWords(), 512L);
    }

    // Shrink still appends and lowers the autosize.
    CompactBlockAccounting.Region big = CompactBlockAccounting.newRegion(10_000_000);
    eq("big new group", big.totalGroupBlocks(), 252L);
    eq("big new auto", big.autoBlockWords(), 129024L);
    CompactBlockAccounting.Region shrunk = CompactBlockAccounting.resize(big, 0);
    eq("shrink appends", shrunk.totalGroupBlocks(), 253L);
    eq("shrink inventory", shrunk.totalInventoryBlocks(), 253L);
    eq("shrink lowers auto", shrunk.autoBlockWords(), 512L);

    // Grow accumulates allocator blocks.
    CompactBlockAccounting.Region grow = CompactBlockAccounting.resize(zero, 4073);
    eq("grow total", grow.totalGroupBlocks(), 3L);
    eq("grow auto", grow.autoBlockWords(), 1024L);
    eq("grow bytes", grow.totalGroupAllocatorBytes(), 12288L);

    // Autosize next_size positives.
    eq("auto small", CompactBlockAccounting.autoNextAlignedBytes(512, 1), 4096L);
    eq("auto payload wins", CompactBlockAccounting.autoNextAlignedBytes(512, 1000), 8192L);
    eq("auto auto wins", CompactBlockAccounting.autoNextAlignedBytes(1024, 1), 8192L);
    eq("auto zero", CompactBlockAccounting.autoNextAlignedBytes(0, 0), 4096L);
    eq("auto large unclamped", CompactBlockAccounting.autoNextAlignedBytes(512, 200000), 1601536L);

    // Megablock-group rules.
    eq("mblocks(1)", CompactBlockAccounting.mblocksForBlocks(1), 1L);
    eq("mblocks(252)", CompactBlockAccounting.mblocksForBlocks(252), 1L);
    eq("mblocks(253)", CompactBlockAccounting.mblocksForBlocks(253), 2L);
    eq("mblocks(508)", CompactBlockAccounting.mblocksForBlocks(508), 2L);
    eq("mblocks(509)", CompactBlockAccounting.mblocksForBlocks(509), 3L);
    eq("group(1)", CompactBlockAccounting.groupBlocksForMblocks(1), 252L);
    eq("group(2)", CompactBlockAccounting.groupBlocksForMblocks(2), 508L);
    eq("group(3)", CompactBlockAccounting.groupBlocksForMblocks(3), 764L);
    eq("allocated(252)", CompactBlockAccounting.allocatedGroupBlocks(252), 252L);
    eq("allocated(253) inflates", CompactBlockAccounting.allocatedGroupBlocks(253), 508L);
    eq("allocated(508)", CompactBlockAccounting.allocatedGroupBlocks(508), 508L);
    eq("allocated(509)", CompactBlockAccounting.allocatedGroupBlocks(509), 764L);
    eq("inventory(252)", CompactBlockAccounting.inventoryBlocks(252), 252L);
    eq("inventory(253)", CompactBlockAccounting.inventoryBlocks(253), 504L);
    eq("inventory(508)", CompactBlockAccounting.inventoryBlocks(508), 504L);
    eq("inventory(509)", CompactBlockAccounting.inventoryBlocks(509), 756L);
    eq("group bytes(253)", CompactBlockAccounting.groupAllocatorBytes(253), 2080768L);
    eq("inventory bytes(253)", CompactBlockAccounting.inventoryAllocatorBytes(253), 2064384L);

    // Autosize append leaves auto unchanged and applies group inflation.
    CompactBlockAccounting.Region autoSmall = CompactBlockAccounting.autoAppend(zero, 1000);
    eq("autoAppend small group", autoSmall.totalGroupBlocks(), 3L);
    eq("autoAppend small inventory", autoSmall.totalInventoryBlocks(), 3L);
    eq("autoAppend keeps auto", autoSmall.autoBlockWords(), 512L);
    CompactBlockAccounting.Region autoLarge = CompactBlockAccounting.autoAppend(zero, 200000);
    eq("autoAppend large group", autoLarge.totalGroupBlocks(), 509L);
    eq("autoAppend large inventory", autoLarge.totalInventoryBlocks(), 505L);
    eq("autoAppend large keeps auto", autoLarge.autoBlockWords(), 512L);

    // Overflow and refusal cases.
    expect("round negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blockRoundUp(-1));
    expect("round huge", ArithmeticException.class,
        () -> CompactBlockAccounting.blockRoundUp(Long.MAX_VALUE));
    expect("round max-4094", ArithmeticException.class,
        () -> CompactBlockAccounting.blockRoundUp(Long.MAX_VALUE - 4094));
    eq("round max-4095 ok", CompactBlockAccounting.blockRoundUp(Long.MAX_VALUE - 4095),
        Long.MAX_VALUE & ~4095L);
    expect("new negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.newAlignedBytes(-1));
    expect("new huge", ArithmeticException.class,
        () -> CompactBlockAccounting.newAlignedBytes(Long.MAX_VALUE));
    expect("resize negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.resizeAlignedBytes(-1));
    expect("resize huge", ArithmeticException.class,
        () -> CompactBlockAccounting.resizeAlignedBytes(Long.MAX_VALUE));
    expect("auto negative auto", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(-1, 0));
    expect("auto negative size", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(0, -1));
    expect("auto unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(1, 0));
    expect("auto auto-mul overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(Long.MAX_VALUE / 8 + 1, 0));
    expect("auto payload-mul overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(0, Long.MAX_VALUE));
    expect("auto payload-add overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(0, Long.MAX_VALUE / 8));
    expect("blocks negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blocksForAlignedBytes(-1));
    expect("blocks unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blocksForAlignedBytes(1));
    expect("blocks unaligned 4097", IllegalArgumentException.class,
        () -> CompactBlockAccounting.blocksForAlignedBytes(4097));
    expect("mblocks zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(0));
    expect("mblocks heap bound", ArithmeticException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(2147483647L));
    eq("mblocks below heap bound", CompactBlockAccounting.mblocksForBlocks(2147483646L), 8388609L);
    expect("allocated zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.allocatedGroupBlocks(0));
    expect("inventory zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.inventoryBlocks(0));
    expect("group zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.groupBlocksForMblocks(0));
    expect("region negative", IllegalArgumentException.class,
        () -> new CompactBlockAccounting.Region(-1, 0, 0));
    expect("region auto unaligned", IllegalArgumentException.class,
        () -> new CompactBlockAccounting.Region(0, 0, 1));
    expect("resize null", IllegalArgumentException.class,
        () -> CompactBlockAccounting.resize(null, 0));
    expect("autoAppend null", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoAppend(null, 0));
    expect("autoAppend negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoAppend(zero, -1));
    CompactBlockAccounting.Region saturated =
        new CompactBlockAccounting.Region(Long.MAX_VALUE, Long.MAX_VALUE, 512);
    expect("resize total overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.resize(saturated, 0));
    expect("autoAppend total overflow", ArithmeticException.class,
        () -> CompactBlockAccounting.autoAppend(saturated, 0));
    CompactBlockAccounting.Region wide =
        new CompactBlockAccounting.Region(Long.MAX_VALUE / 4096 + 1, 0, 0);
    expect("region bytes overflow", ArithmeticException.class, wide::totalGroupAllocatorBytes);

    System.out.println("ok CompactBlockAccountingCheck");
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }
}
