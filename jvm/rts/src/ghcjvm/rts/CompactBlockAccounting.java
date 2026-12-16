// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure allocator-size accounting for GHC compact regions (Goal 0028 bounded slice).
 *
 * <p>Ports the exact pinned allocation-size/resize algorithm from immutable declared inputs:
 * <ul>
 *   <li>{@code rts/sm/CNF.c:367-527} ({@code compactNew}, {@code compactAppendBlock},
 *       {@code compactResize}, {@code allocateForCompact}): {@code BLOCK_ROUND_UP(size + overhead)}
 *       with a clamp to {@code BLOCK_SIZE * BLOCKS_PER_MBLOCK}, {@code autoBlockW} update, and an
 *       unconditional append on resize; autosize {@code next_size = max(autoBlockW * 8,
 *       BLOCK_ROUND_UP(sizeW * 8 + 24))} without a clamp.</li>
 *   <li>{@code rts/sm/BlockAlloc.c:528-541} ({@code allocGroupOnNode}): {@code n == 0} is refused;
 *       {@code n >= BLOCKS_PER_MBLOCK} takes the megablock-group path with
 *       {@code BLOCKS_TO_MBLOCKS(n)} and records {@code mblocks * BLOCKS_PER_MBLOCK}.</li>
 *   <li>{@code rts/include/rts/storage/Block.h:234-245}: {@code BLOCKS_PER_MBLOCK},
 *       {@code MBLOCK_GROUP_BLOCKS(n)}, {@code BLOCKS_TO_MBLOCKS(n)}.</li>
 * </ul>
 *
 * <p>Frozen contract (64-bit, non-profiling, non-wasm): 4096-byte blocks; new-region overhead
 * 104 bytes ({@code sizeof(StgCompactNFData)=80} + {@code sizeof(StgCompactNFDataBlock)=24});
 * resize/autosize overhead 24 bytes; autosize ({@code autoBlockW}) capped at 252 blocks
 * (1032192 bytes, 129024 words) via the clamp; every size query reports allocator size
 * ({@code blocks * 4096}, {@code totalW = blocks * 512}), never hp-used bytes; resize always
 * appends, even for zero growth, so repeated zero-resize grows by one block per call.
 *
 * <p>Megablock-group rules: requests of at most 252 blocks allocate exactly that many blocks.
 * Larger requests (reachable only via the unclamped autosize path) allocate the raw group size
 * {@code MBLOCK_GROUP_BLOCKS(mblocks)} as {@code bd-&gt;blocks} (what {@code totalW} sums), while
 * inventory accounting ({@code recordAllocatedBlocks}, {@code countAllocdBlocks},
 * {@code countAllocdCompactBlocks}) counts {@code mblocks * 252}. This class exposes both via
 * {@link #allocatedGroupBlocks} (raw {@code bd-&gt;blocks}) and {@link #inventoryBlocks}
 * (adjusted inventory count).
 *
 * <p>Overflow behavior is fail-closed, unlike C unsigned wrap: negative inputs throw
 * {@link IllegalArgumentException}; 64-bit arithmetic overflow and {@code n_blocks &gt;=
 * HS_INT32_MAX} (2147483647, the pinned heap-overflow bound) throw {@link ArithmeticException}.
 * The pinned {@code maxHeapSize} configuration check is runtime state, not pure accounting, and
 * is out of scope here.
 *
 * <p>Explicit out-of-scope dependencies (this helper implements no compact primop): the full
 * compact graph copy/scavenge, static-provenance checks, hash-table publication and import
 * lifetimes, nursery placement ({@code has_room_for}, {@code block_is_full}), GC interaction,
 * and freshness beyond the frozen constants. Never claim compact primops implemented from
 * helper checks.
 */
public final class CompactBlockAccounting {
  private CompactBlockAccounting() {}

  /** Machine word size in bytes (64-bit model). */
  public static final long WORD_SIZE = 8L;
  /** Block shift: {@code BLOCK_SIZE = 1 << 12}. */
  public static final long BLOCK_SHIFT = 12L;
  /** Allocator block size in bytes. */
  public static final long BLOCK_SIZE = 4096L;
  /** Block mask for {@code BLOCK_ROUND_UP}. */
  public static final long BLOCK_MASK = 4095L;
  /** Words per block ({@code BLOCK_SIZE_W}). */
  public static final long BLOCK_SIZE_WORDS = 512L;
  /** Megablock shift (non-wasm pinned value). */
  public static final long MBLOCK_SHIFT = 20L;
  /** Megablock size in bytes. */
  public static final long MBLOCK_SIZE = 1048576L;
  /** Raw blocks per megablock ({@code MBLOCK_SIZE / BLOCK_SIZE}). */
  public static final long MBLOCK_RAW_BLOCKS = 256L;
  /** Block-descriptor size on 64-bit. */
  public static final long BDESCR_SIZE = 64L;
  /** Offset of the first data block in a megablock ({@code FIRST_BLOCK_OFF}). */
  public static final long FIRST_BLOCK_OFF = 16384L;
  /** Usable blocks per megablock ({@code BLOCKS_PER_MBLOCK = 252}). */
  public static final long BLOCKS_PER_MBLOCK = 252L;
  /** Maximum blocks for one clamped new/resize request. */
  public static final long MAX_BLOCKS = 252L;
  /** Maximum clamped request size in bytes ({@code 252 * 4096}). */
  public static final long MAX_ALIGNED_BYTES = 1032192L;
  /** Maximum autosize in words ({@code MAX_ALIGNED_BYTES / 8}). */
  public static final long MAX_AUTO_BLOCK_WORDS = 129024L;
  /** New-region header overhead: 80 + 24 bytes. */
  public static final long NEW_OVERHEAD_BYTES = 104L;
  /** Resize/autosize header overhead: {@code sizeof(StgCompactNFDataBlock)}. */
  public static final long RESIZE_OVERHEAD_BYTES = 24L;
  /** Pinned heap-overflow bound ({@code HS_INT32_MAX = INT32_MAX}). */
  public static final long HEAP_OVERFLOW_BLOCKS = 2147483647L;

  /**
   * Pinned {@code BLOCK_ROUND_UP}: round up to a 4096 multiple. No clamp.
   *
   * <p>See Note [B3 Compact-Region Hot-Path Budget] in {@link CompactRegionOps}: the refusal arms
   * live out of line in {@link #requireRoundable} so this hot entry stays a single branch-free
   * arithmetic tail.
   *
   * @throws IllegalArgumentException if {@code bytes} is negative
   * @throws ArithmeticException on 64-bit overflow
   */
  public static long blockRoundUp(long bytes) {
    requireRoundable(bytes);
    return (bytes + BLOCK_MASK) & ~BLOCK_MASK;
  }

  /**
   * Outlined {@link #blockRoundUp} refusal path (See Note [B3 Compact-Region Hot-Path Budget] in
   * {@link CompactRegionOps}): negative and overflow inputs fail closed with the exact historical
   * diagnostics; every non-negative roundable input returns silently on the hot path.
   */
  private static void requireRoundable(long bytes) {
    if (bytes < 0) {
      throw refuseNegativeSize(bytes);
    }
    if (bytes > Long.MAX_VALUE - BLOCK_MASK) {
      throw refuseRoundUpOverflow(bytes);
    }
  }

  private static long mblockRoundUp(long bytes) {
    long mask = MBLOCK_SIZE - 1;
    if (bytes > Long.MAX_VALUE - mask) {
      throw refuseMblockOverflow(bytes);
    }
    return (bytes + mask) & ~mask;
  }

  private static long addOverhead(long sizeBytes, long overhead) {
    if (sizeBytes < 0) {
      throw refuseNegativeSize(sizeBytes);
    }
    try {
      return Math.addExact(sizeBytes, overhead);
    } catch (ArithmeticException overflow) {
      throw refuseSizeOverflow(sizeBytes, overhead);
    }
  }

  private static long clampToMax(long alignedBytes) {
    if (alignedBytes >= MAX_ALIGNED_BYTES) {
      return MAX_ALIGNED_BYTES;
    }
    return alignedBytes;
  }

  /**
   * Pinned {@code compactNew} request size: {@code BLOCK_ROUND_UP(size + 104)}, clamped to the
   * 252-block maximum.
   */
  public static long newAlignedBytes(long sizeBytes) {
    return clampToMax(blockRoundUp(addOverhead(sizeBytes, NEW_OVERHEAD_BYTES)));
  }

  /** Allocator blocks for a {@code compactNew} request (at most 252). */
  public static long newBlocks(long sizeBytes) {
    return newAlignedBytes(sizeBytes) / BLOCK_SIZE;
  }

  /** Autosize words recorded by {@code compactNew} ({@code aligned / 8}, at most 129024). */
  public static long newAutoBlockWords(long sizeBytes) {
    return newAlignedBytes(sizeBytes) / WORD_SIZE;
  }

  /** Allocator bytes for a {@code compactNew} request ({@code blocks * 4096}). */
  public static long newAllocatorBytes(long sizeBytes) {
    return Math.multiplyExact(newBlocks(sizeBytes), BLOCK_SIZE);
  }

  /** Allocator words for a {@code compactNew} request ({@code blocks * 512}). */
  public static long newTotalWords(long sizeBytes) {
    return Math.multiplyExact(newBlocks(sizeBytes), BLOCK_SIZE_WORDS);
  }

  /**
   * Pinned {@code compactResize} request size: {@code BLOCK_ROUND_UP(newSize + 24)}, clamped to
   * the 252-block maximum. The caller always appends this as a new block group, even when the
   * value is unchanged or the growth is zero.
   */
  public static long resizeAlignedBytes(long newSizeBytes) {
    return clampToMax(blockRoundUp(addOverhead(newSizeBytes, RESIZE_OVERHEAD_BYTES)));
  }

  /** Allocator blocks appended by one {@code compactResize} (at most 252, at least 1). */
  public static long resizeBlocks(long newSizeBytes) {
    return resizeAlignedBytes(newSizeBytes) / BLOCK_SIZE;
  }

  /** Autosize words recorded by {@code compactResize} ({@code aligned / 8}, at most 129024). */
  public static long resizeAutoBlockWords(long newSizeBytes) {
    return resizeAlignedBytes(newSizeBytes) / WORD_SIZE;
  }

  /**
   * Pinned {@code allocateForCompact} autosize:
   * {@code max(autoBlockW * 8, BLOCK_ROUND_UP(sizeW * 8 + 24))}. Deliberately unclamped: large
   * payloads may exceed 252 blocks and take the megablock-group path.
   *
   * @throws IllegalArgumentException if either input is negative or {@code autoBlockWords} is
   *     not a whole-block multiple (pinned callers always pass {@code aligned / 8})
   * @throws ArithmeticException on 64-bit overflow
   */
  public static long autoNextAlignedBytes(long autoBlockWords, long sizeWords) {
    requireAutoInputs(autoBlockWords, sizeWords);
    long autoBytes = autoBytesExact(autoBlockWords);
    long payloadBytes = payloadBytesExact(sizeWords);
    long needBytes;
    try {
      needBytes = Math.addExact(payloadBytes, RESIZE_OVERHEAD_BYTES);
    } catch (ArithmeticException overflow) {
      throw refuseAutosizePayload(sizeWords);
    }
    long rounded = blockRoundUp(needBytes);
    return Math.max(autoBytes, rounded);
  }

  /**
   * Outlined {@link #autoNextAlignedBytes} refusal path (See Note [B3 Compact-Region Hot-Path
   * Budget] in {@link CompactRegionOps}): negative or unaligned autosize inputs fail closed with
   * the exact historical diagnostics; valid inputs return silently on the hot path.
   */
  private static void requireAutoInputs(long autoBlockWords, long sizeWords) {
    if (autoBlockWords < 0 || sizeWords < 0) {
      throw refuseNegativeAutoInputs(autoBlockWords, sizeWords);
    }
    if (autoBlockWords % BLOCK_SIZE_WORDS != 0) {
      throw refuseUnalignedAuto(autoBlockWords);
    }
  }

  /**
   * Pinned {@code n_blocks = aligned_size / BLOCK_SIZE}. The input must already be block-aligned.
   */
  public static long blocksForAlignedBytes(long alignedBytes) {
    if (alignedBytes < 0) {
      throw refuseNegativeAligned(alignedBytes);
    }
    if (alignedBytes % BLOCK_SIZE != 0) {
      throw refuseUnaligned(alignedBytes);
    }
    return alignedBytes / BLOCK_SIZE;
  }

  /**
   * Shared positivity guard for the block-count validators below (See Note [B3 Compact-Region
   * Hot-Path Budget] in {@link CompactRegionOps}): zero and negative counts refuse with the exact
   * historical {@code allocGroup} diagnostic. Every caller passes a value it already holds, so the
   * hot path pays one predictable call and no message construction.
   */
  private static void requirePositiveBlocks(long nBlocks) {
    if (nBlocks <= 0) {
      throw new IllegalArgumentException("allocGroup refused zero blocks");
    }
  }

  /**
   * Pinned {@code BLOCKS_TO_MBLOCKS(n)}: megablocks backing a request of {@code n} blocks.
   * Returns 1 for {@code n <= 252} (the pinned macro is only invoked for {@code n >= 252}).
   *
   * @throws IllegalArgumentException if {@code nBlocks} is zero or negative
   * @throws ArithmeticException if {@code nBlocks >= HS_INT32_MAX} (pinned heap overflow)
   */
  public static long mblocksForBlocks(long nBlocks) {
    requirePositiveBlocks(nBlocks);
    if (nBlocks >= HEAP_OVERFLOW_BLOCKS) {
      throw refuseHeapOverflow(nBlocks);
    }
    if (nBlocks <= BLOCKS_PER_MBLOCK) {
      return 1L;
    }
    long excessBytes = Math.multiplyExact(nBlocks - BLOCKS_PER_MBLOCK, BLOCK_SIZE);
    return 1L + mblockRoundUp(excessBytes) / MBLOCK_SIZE;
  }

  /** Pinned {@code MBLOCK_GROUP_BLOCKS(m)}: raw {@code bd-&gt;blocks} for a group of mblocks. */
  public static long groupBlocksForMblocks(long mblocks) {
    if (mblocks <= 0) {
      throw refuseNonPositiveMblocks(mblocks);
    }
    return groupBlocksExact(mblocks);
  }

  /**
   * Cold overflow arms for {@link #groupBlocksForMblocks} and the autosize
   * multiplications in {@link #autoNextAlignedBytes} (W310): the exact
   * arithmetic stays on the hot entries, but overflow refuses with a named
   * diagnostic instead of a bare {@code long overflow}. Exception type is
   * unchanged ({@link ArithmeticException}); only the message is named.
   */
  private static long groupBlocksExact(long mblocks) {
    try {
      return Math.addExact(BLOCKS_PER_MBLOCK, Math.multiplyExact(mblocks - 1, MBLOCK_RAW_BLOCKS));
    } catch (ArithmeticException overflow) {
      throw refuseGroupOverflow(mblocks);
    }
  }

  private static long autoBytesExact(long autoBlockWords) {
    try {
      return Math.multiplyExact(autoBlockWords, WORD_SIZE);
    } catch (ArithmeticException overflow) {
      throw refuseAutosizeAuto(autoBlockWords);
    }
  }

  private static long payloadBytesExact(long sizeWords) {
    try {
      return Math.multiplyExact(sizeWords, WORD_SIZE);
    } catch (ArithmeticException overflow) {
      throw refuseAutosizePayload(sizeWords);
    }
  }

  /**
   * Raw {@code bd-&gt;blocks} after {@code allocGroup(n)}: exactly {@code n} for {@code n <= 252},
   * otherwise the inflated megablock-group size. This is what compact {@code totalW} sums.
   */
  public static long allocatedGroupBlocks(long nBlocks) {
    requirePositiveBlocks(nBlocks);
    if (nBlocks >= HEAP_OVERFLOW_BLOCKS) {
      throw refuseHeapOverflow(nBlocks);
    }
    if (nBlocks <= BLOCKS_PER_MBLOCK) {
      return nBlocks;
    }
    return groupBlocksForMblocks(mblocksForBlocks(nBlocks));
  }

  /**
   * Adjusted inventory count ({@code recordAllocatedBlocks} / {@code countAllocdBlocks}): exactly
   * {@code n} for {@code n <= 252}, otherwise {@code mblocks * 252}.
   */
  public static long inventoryBlocks(long nBlocks) {
    requirePositiveBlocks(nBlocks);
    if (nBlocks >= HEAP_OVERFLOW_BLOCKS) {
      throw refuseHeapOverflow(nBlocks);
    }
    if (nBlocks <= BLOCKS_PER_MBLOCK) {
      return nBlocks;
    }
    return Math.multiplyExact(mblocksForBlocks(nBlocks), BLOCKS_PER_MBLOCK);
  }

  /** Raw group allocator bytes for a request of {@code n} blocks. */
  public static long groupAllocatorBytes(long nBlocks) {
    return Math.multiplyExact(allocatedGroupBlocks(nBlocks), BLOCK_SIZE);
  }

  /** Adjusted inventory bytes for a request of {@code n} blocks. */
  public static long inventoryAllocatorBytes(long nBlocks) {
    return Math.multiplyExact(inventoryBlocks(nBlocks), BLOCK_SIZE);
  }

  /**
   * Immutable pure region accumulator: allocator totals plus the current autosize. Totals count
   * allocator blocks, never hp-used bytes.
   *
   * @param totalGroupBlocks raw {@code bd-&gt;blocks} sum backing {@code totalW}
   * @param totalInventoryBlocks adjusted inventory sum backing mem-inventory counts
   * @param autoBlockWords current autosize in words (always a 512-word multiple)
   */
  public record Region(long totalGroupBlocks, long totalInventoryBlocks, long autoBlockWords) {
    /** Validates non-negative totals and a block-aligned autosize. */
    public Region {
      if (totalGroupBlocks < 0 || totalInventoryBlocks < 0 || autoBlockWords < 0) {
        throw refuseNegativeRegion(totalGroupBlocks, totalInventoryBlocks, autoBlockWords);
      }
      if (autoBlockWords % BLOCK_SIZE_WORDS != 0) {
        throw refuseUnalignedAuto(autoBlockWords);
      }
    }

    /** Raw group allocator bytes ({@code totalGroupBlocks * 4096}). */
    public long totalGroupAllocatorBytes() {
      return Math.multiplyExact(totalGroupBlocks, BLOCK_SIZE);
    }

    /** Adjusted inventory bytes ({@code totalInventoryBlocks * 4096}). */
    public long totalInventoryAllocatorBytes() {
      return Math.multiplyExact(totalInventoryBlocks, BLOCK_SIZE);
    }

    /** Raw group allocator words ({@code totalGroupBlocks * 512}). */
    public long totalGroupWords() {
      return Math.multiplyExact(totalGroupBlocks, BLOCK_SIZE_WORDS);
    }

    /** Adjusted inventory words ({@code totalInventoryBlocks * 512}). */
    public long totalInventoryWords() {
      return Math.multiplyExact(totalInventoryBlocks, BLOCK_SIZE_WORDS);
    }
  }

  /** Pinned {@code compactNew} region: one clamped block group plus its autosize. */
  public static Region newRegion(long sizeBytes) {
    long aligned = newAlignedBytes(sizeBytes);
    long blocks = aligned / BLOCK_SIZE;
    long auto = aligned / WORD_SIZE;
    return new Region(blocks, blocks, auto);
  }

  /**
   * Pinned {@code compactResize}: unconditionally appends the clamped request and replaces the
   * autosize, even when the new size is smaller or the growth is zero.
   */
  public static Region resize(Region region, long newSizeBytes) {
    if (region == null) {
      throw refuseNullRegion();
    }
    long aligned = resizeAlignedBytes(newSizeBytes);
    long blocks = aligned / BLOCK_SIZE;
    return appended(region, blocks, aligned / WORD_SIZE);
  }

  /**
   * Pinned {@code allocateForCompact} slow path: appends {@code autoNextAlignedBytes} as a new
   * group (megablock inflation applies) and leaves the autosize unchanged.
   */
  public static Region autoAppend(Region region, long sizeWords) {
    if (region == null) {
      throw refuseNullRegion();
    }
    if (sizeWords < 0) {
      throw refuseNegativeSizeW(sizeWords);
    }
    long next = autoNextAlignedBytes(region.autoBlockWords, sizeWords);
    long requested = next / BLOCK_SIZE;
    return appended(region, requested, region.autoBlockWords);
  }

  /**
   * Single-pass append shared by {@link #resize} and {@link #autoAppend} (See Note [B3
   * Compact-Region Hot-Path Budget] in {@link CompactRegionOps}): validates {@code requested} once
   * and derives both the raw group total and the adjusted inventory total from one {@link
   * #mblocksForBlocks} query, instead of re-validating and re-inflating in {@link
   * #allocatedGroupBlocks} plus {@link #inventoryBlocks} separately. Requests of at most 252
   * blocks add {@code requested} to both totals directly with no megablock query; larger requests
   * inflate once. Diagnostics match the two helpers exactly (zero refuses, {@code >=
   * HS_INT32_MAX} faults) because the single validator is {@link #mblocksForBlocks} itself.
   */
  private static Region appended(Region base, long requested, long auto) {
    final long groupAdd;
    final long inventoryAdd;
    if (requested <= BLOCKS_PER_MBLOCK) {
      requirePositiveBlocks(requested);
      groupAdd = requested;
      inventoryAdd = requested;
    } else {
      long mblocks = mblocksForBlocks(requested);
      groupAdd = groupBlocksForMblocks(mblocks);
      inventoryAdd = Math.multiplyExact(mblocks, BLOCKS_PER_MBLOCK);
    }
    return appendedRegion(base, groupAdd, inventoryAdd, auto);
  }

  /** Cold total-overflow arm for {@link #appended} (W310): named refusal, region unchanged. */
  private static Region appendedRegion(Region base, long groupAdd, long inventoryAdd, long auto) {
    try {
      long totalGroup = Math.addExact(base.totalGroupBlocks, groupAdd);
      long totalInventory = Math.addExact(base.totalInventoryBlocks, inventoryAdd);
      return new Region(totalGroup, totalInventory, auto);
    } catch (ArithmeticException overflow) {
      throw refuseRegionTotalOverflow(base, groupAdd, inventoryAdd);
    }
  }

  /**
   * B3 cold refusal builders (See Note [B3 BigNat-Compact Hot-Path Budget]
   * in {@link BigNatOps}): every remaining refusal-message construction in
   * this file lives here, so the hot size/validation entries above pay
   * zero invokedynamic string concatenation on any path. Each message is
   * verbatim (the hot entries keep the exact historical checks); only the
   * formatting moved. All 100% general-purpose: no benchmark, module,
   * symbol, or constant special-casing, no new flags.
   *
   * <p>See Note [B3 Compact Cont Inline Budget] in {@link HsHandle}: {@code
   * refuseRoundUpOverflow} and {@code refuseNegativeAutoInputs} are the
   * cont-slice twins that let {@code requireRoundable} and {@code
   * requireAutoInputs} stay branch-only on the hot path.
   */
  private static ArithmeticException refuseRoundUpOverflow(long bytes) {
    return new ArithmeticException("block round-up overflow: " + bytes);
  }

  private static IllegalArgumentException refuseNegativeAutoInputs(long autoBlockWords,
      long sizeWords) {
    return new IllegalArgumentException(
        "negative autosize input: auto=" + autoBlockWords + " sizeW=" + sizeWords);
  }

  private static ArithmeticException refuseMblockOverflow(long bytes) {
    return new ArithmeticException("megablock round-up overflow: " + bytes);
  }

  private static IllegalArgumentException refuseNegativeSize(long sizeBytes) {
    return new IllegalArgumentException("negative size: " + sizeBytes);
  }

  private static ArithmeticException refuseSizeOverflow(long sizeBytes, long overhead) {
    return new ArithmeticException("compact size overflow: " + sizeBytes + " + " + overhead);
  }

  private static ArithmeticException refuseAutosizePayload(long sizeWords) {
    return new ArithmeticException("autosize payload overflow: sizeW=" + sizeWords);
  }

  private static ArithmeticException refuseAutosizeAuto(long autoBlockWords) {
    return new ArithmeticException("autosize auto-block overflow: auto=" + autoBlockWords);
  }

  private static ArithmeticException refuseGroupOverflow(long mblocks) {
    return new ArithmeticException("megablock group overflow: mblocks=" + mblocks);
  }

  private static ArithmeticException refuseRegionTotalOverflow(
      Region base, long groupAdd, long inventoryAdd) {
    return new ArithmeticException(
        "region total overflow: group=" + base.totalGroupBlocks + "+" + groupAdd
            + " inv=" + base.totalInventoryBlocks + "+" + inventoryAdd);
  }

  private static IllegalArgumentException refuseNegativeAligned(long alignedBytes) {
    return new IllegalArgumentException("negative aligned size: " + alignedBytes);
  }

  private static IllegalArgumentException refuseUnaligned(long alignedBytes) {
    return new IllegalArgumentException("not block-aligned: " + alignedBytes);
  }

  private static ArithmeticException refuseHeapOverflow(long nBlocks) {
    return new ArithmeticException("heap overflow blocks: " + nBlocks);
  }

  private static IllegalArgumentException refuseNonPositiveMblocks(long mblocks) {
    return new IllegalArgumentException("non-positive mblocks: " + mblocks);
  }

  private static IllegalArgumentException refuseNegativeRegion(
      long totalGroupBlocks, long totalInventoryBlocks, long autoBlockWords) {
    return new IllegalArgumentException(
        "negative region: group=" + totalGroupBlocks + " inv=" + totalInventoryBlocks
            + " auto=" + autoBlockWords);
  }

  private static IllegalArgumentException refuseUnalignedAuto(long autoBlockWords) {
    return new IllegalArgumentException("autoBlockW not block-aligned: " + autoBlockWords);
  }

  private static IllegalArgumentException refuseNullRegion() {
    return new IllegalArgumentException("null region");
  }

  private static IllegalArgumentException refuseNegativeSizeW(long sizeWords) {
    return new IllegalArgumentException("negative sizeW: " + sizeWords);
  }
}
