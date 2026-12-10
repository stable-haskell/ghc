// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Generated-code entry points for the empty-region compact slice (Goal 0028): {@code
 * compactNew#}, {@code compactResize#}, and {@code compactSize#} over regions that own managed
 * block reservations but never copy a compact graph.
 *
 * <p>Frozen API (coordinator-owned signature surface; the compiler family calls exactly these):
 * <ul>
 *   <li>{@link #newRegion(long)} answers {@code compactNew#}: one clamped block group plus its
 *       autosize, mirroring {@code compactNew} ({@code rts/sm/CNF.c:360-395}).</li>
 *   <li>{@link #resize(Object, long)} answers {@code compactResize#}: it unconditionally appends
 *       the clamped request as a new group and replaces the autosize, even for zero growth,
 *       mirroring {@code compactResize} ({@code rts/sm/CNF.c:436-451}).</li>
 *   <li>{@link #size(Object)} answers {@code compactSize#}: total allocator capacity in bytes
 *       ({@code totalW * SIZEOF_W}, {@code rts/Compact.cmm:341-344}), never hp-used bytes.</li>
 *   <li>{@link #stats(Object)} (w277-s3d reporting, no new primop): the same counters plus
 *       owned-storage bytes and group count read from the carrier, with {@link
 *       #maxGroupBytes()}/{@link #maxGroupBlocks()}/{@link #maxAutoBlockWords()} naming the
 *       per-call caps; cross-checks live in {@link MemoryOps}.</li>
 * </ul>
 *
 * <p>Sizing reuses the committed pure helper: {@link CompactBlockAccounting#newRegion} computes
 * the fresh state, {@link CompactBlockAccounting#resizeAlignedBytes} derives the clamped resize
 * group in one pass (the deltas need no snapshot roundtrip on the clamped {@code [1, 252]}
 * domain), and {@link CompactBlockAccounting.Region#totalGroupAllocatorBytes} reports the size.
 * Frozen contract:
 * 4096-byte blocks, 104-byte new-region overhead, 24-byte resize overhead, 252-block clamp
 * (1032192 bytes, 129024 autosize words), resize always appends (so {@code new0 -> 4096},
 * {@code resize0 -> 8192}, {@code resize0 -> 12288}).
 *
 * <p>Unsigned {@code Word#} vs signed {@code long} (pinned normalization, no silent
 * signed acceptance): the size operand arrives as the raw 64-bit pattern in a {@code long} and
 * is normalized exactly as pinned {@code compactNew}/{@code compactResize} normalize {@code
 * StgWord} sizes ({@code rts/sm/CNF.c:367-373,432-437}): unsigned header add, {@code
 * BLOCK_ROUND_UP} ({@code rts/include/rts/storage/Block.h:41}), then clamp to the 252-block
 * maximum. Java {@code long} addition and masking wrap mod 2^64 exactly like {@code StgWord},
 * so high-bit {@code Word#} values follow the native wrap/clamp path bit-for-bit: huge sizes
 * that wrap small allocate small groups (e.g. {@code new(-1) -> 4096}), and huge sizes that
 * stay huge clamp to 1032192 bytes. Ordinary non-negative inputs are unaffected (the
 * normalization is the identity on the helper's domain). Only the native-invalid zero-block
 * sub-case (normalized size 0, i.e. {@code n_blocks == 0} at {@code CNF.c:171}, which native
 * {@code allocGroup} rejects with a fatal barf at {@code rts/sm/BlockAlloc.c:526}) is refused
 * loudly with {@link IllegalStateException} ({@code REFUSED}, message names the unsigned value
 * via {@link Long#toUnsignedString} per the {@link DeviceWrite}/{@link FdWrite} precedent):
 * {@code new} refuses signed {@code [-4199, -104]}, {@code resize} refuses signed {@code
 * [-4119, -24]}. Pinned {@code CNF.c:175-188} additionally gates on {@code maxHeapSize} (RTS
 * {@code -M}, in blocks, off by default) and {@code HS_INT32_MAX}: the latter is unreachable
 * for clamped new/resize sizes (at most 252 blocks), and {@code -M} limits are target-defined
 * on the JVM (host {@link OutOfMemoryError} is the resource-failure signal).
 *
 * <p>Resource failure: group reservations ({@code new byte[...]}, at most 1032192 bytes per call)
 * are allocated <em>before</em> the region monitor is entered; a host {@link OutOfMemoryError}
 * propagates uncaught (the {@code ByteArray}/{@code NativeSegment} precedent: OOM is the
 * resource-failure signal) and leaves the region untouched, since publication only appends
 * already-allocated storage. Total overflow likewise faults with {@link ArithmeticException} via
 * exact arithmetic, validated against a snapshot before allocation and re-applied at the
 * linearization point.
 *
 * <p>Carrier validation follows the {@code StablePtrOps} choke point: null or non-carrier inputs
 * refuse loudly with {@link IllegalStateException} ({@code REFUSED}), never null and never a
 * misread.
 *
 * <p>Out of scope (stays refused; no entry points here and no family rows in {@code
 * CompactRegionFamily}): {@code compactContains#}, {@code compactContainsAny#}, {@code
 * compactGetFirstBlock#}, {@code compactGetNextBlock#}, {@code compactAllocateBlock#}, {@code
 * compactFixupPointers#}, {@code compactAdd#}, {@code compactAddWithSharing#}, plus the full
 * compact graph copy/scavenge, static-provenance checks, hash-table publication, nursery
 * placement, and GC interaction.
 */
public final class CompactRegionOps {
  private CompactRegionOps() {}

  // Note [B3 Compact-Region Hot-Path Budget]
  //
  // Every per-operation method in the compact-region slice (the carrier append/size paths in
  // CompactRegion, the new/resize/size entries here, the copy driver and membership query in
  // CompactGraphOps, and the pure accounting in CompactBlockAccounting) stays at most 325 bytes
  // of bytecode (-XX:FreqInlineSize=325), verified from real compiled .class bytes by
  // PerfCompactRegionB3Check. Cold refusal, message-construction, and listener-snapshot paths
  // live out of line in private helpers (refuse*, require*), so hot entries never pay for
  // string concatenation or snapshot allocation: growth in a hot method is fixed by outlining
  // its slow/exception arms, never by growing the hot method. Normalization shares one
  // single-pass twin (normalizeSize), the append totals share one single-pass twin (appended in
  // CompactBlockAccounting), and the size query rides the allocation-free allocatorBytes path
  // instead of materializing an accounting record. All 100% general-purpose: no benchmark,
  // module, symbol, or constant special-casing, no new flags; exact GHC compact-region
  // invariants preserved (allocator-not-used reporting, pinned unsigned wrap/clamp, zero-block
  // refusal, failure atomicity, sharing preservation).

  /**
   * {@code compactNew#}: a fresh region owning one clamped group reservation. No lock is taken:
   * the carrier is thread-confined until returned.
   */
  public static Object newRegion(long requestedBytes) {
    long sizeBytes = normalizeNewSize(requestedBytes, "compactNew#");
    CompactBlockAccounting.Region next = CompactBlockAccounting.newRegion(sizeBytes);
    byte[] reservation = reserve(next.totalGroupBlocks(), "compactNew#");
    // W13-0: publishing the first Compact# ends no-compact-regions
    // speculation at a global safepoint (idempotent; normalization and
    // reservation above cannot have failed past this point).
    RtsSwitchPoints.invalidateNoCompactRegions();
    return new CompactRegion(reservation, next);
  }

  /**
   * {@code compactResize#}: unconditionally appends the clamped request as a new group and
   * replaces the autosize. Order of operations: validate the carrier and normalize the
   * unsigned size, derive the clamped group count and autosize in one pass, allocate the
   * reservation, then publish the delta under the region monitor. The derived deltas need no
   * snapshot roundtrip: the clamped block count is always in {@code [1, 252]}, so the group and
   * inventory deltas both equal it exactly (see {@link CompactBlockAccounting#resize} for the
   * shared single-pass twin), and {@link CompactRegion#append} re-applies them to the current
   * totals with exact arithmetic. Concurrent resizes linearize as sequential appends; a failure
   * at any step before publication leaves the region unchanged. No accounting record is
   * materialized on this path.
   */
  public static void resize(Object region, long requestedBytes) {
    CompactRegion target = requireRegion(region, "compactResize#");
    long sizeBytes = normalizeResizeSize(requestedBytes, "compactResize#");
    long aligned = CompactBlockAccounting.resizeAlignedBytes(sizeBytes);
    long blocks = aligned / CompactBlockAccounting.BLOCK_SIZE;
    byte[] reservation = reserve(blocks, "compactResize#");
    target.append(reservation, blocks, blocks, aligned / CompactBlockAccounting.WORD_SIZE);
    // Compact seam: capacity published; graph storage observes outside the monitor.
    target.notifyResized();
  }

  /** {@code compactSize#}: total allocator capacity in bytes (never used bytes). */
  public static long size(Object region) {
    CompactRegion target = requireRegion(region, "compactSize#");
    return target.allocatorBytes();
  }

  /**
   * Immutable reporting snapshot for one region (w277-s3d).
   *
   * @param allocatorBytes total group allocator bytes (always equals {@link #size})
   * @param ownedBytes sum of owned reservation lengths (real storage; must equal allocatorBytes)
   * @param groupBlocks raw {@code bd->blocks} total backing {@code totalW}
   * @param inventoryBlocks adjusted inventory block total (megablock-inflated accounting)
   * @param autoBlockWords current autosize in words (block-aligned, at most 129024 here)
   * @param groupCount number of owned group reservations ({@code 1 + resizeCount})
   */
  public record RegionStats(
      long allocatorBytes,
      long ownedBytes,
      long groupBlocks,
      long inventoryBlocks,
      long autoBlockWords,
      long groupCount) {}

  /**
   * Accurate region reporting: one synchronized accounting snapshot plus the owned-storage
   * sum and group count, each read from the carrier itself (never recomputed from the
   * request history). Under a concurrent resize the group count may straddle the snapshot;
   * every counter field is internally consistent. Non-carriers refuse through the same
   * {@link #requireRegion} choke point as {@code compactSize#}.
   */
  public static RegionStats stats(Object region) {
    CompactRegion target = requireRegion(region, "compactStats#");
    CompactBlockAccounting.Region a = target.accounting();
    return new RegionStats(
        a.totalGroupAllocatorBytes(),
        target.ownedBytes(),
        a.totalGroupBlocks(),
        a.totalInventoryBlocks(),
        a.autoBlockWords(),
        target.groupCount());
  }

  /** Per-call compact group cap in bytes (1032192), delegated live to the accounting. */
  public static long maxGroupBytes() {
    return CompactBlockAccounting.MAX_ALIGNED_BYTES;
  }

  /** Per-call compact group cap in blocks (252), delegated live to the accounting. */
  public static long maxGroupBlocks() {
    return CompactBlockAccounting.MAX_BLOCKS;
  }

  /** Per-call compact autosize cap in words (129024), delegated live to the accounting. */
  public static long maxAutoBlockWords() {
    return CompactBlockAccounting.MAX_AUTO_BLOCK_WORDS;
  }

  /**
   * Allocates one managed group reservation outside any RTS lock. Host exhaustion propagates as
   * {@link OutOfMemoryError}; the region is untouched because publication has not happened yet.
   */
  private static byte[] reserve(long blocks, String op) {
    if (blocks <= 0) {
      throw refuseReservation(op, blocks);
    }
    long bytes = Math.multiplyExact(blocks, CompactBlockAccounting.BLOCK_SIZE);
    return new byte[Math.toIntExact(bytes)];
  }

  /**
   * Outlined {@link #reserve} refusal (See Note [B3 Compact-Region Hot-Path Budget]): the message
   * construction lives here so the hot entry pays one branch and no concatenation.
   */
  private static IllegalStateException refuseReservation(String op, long blocks) {
    return new IllegalStateException(
        "REFUSED: " + op + " reservation of " + blocks + " blocks");
  }

  /**
   * Pinned {@code compactNew} size path ({@code rts/sm/CNF.c:367-373}): unsigned {@code StgWord}
   * add of the 104-byte header ({@code sizeof(StgCompactNFData) + sizeof(StgCompactNFDataBlock)}
   * per {@code CNF.c:367-368}; 80 + 24 per {@code rts/include/rts/storage/Closures.h:638-682}),
   * {@code BLOCK_ROUND_UP} ({@code Block.h:41}), then clamp to the 252-block maximum. Java {@code
   * long} addition and masking wrap mod 2^64 exactly like {@code StgWord}, so this reproduces
   * the native clamped size bit-for-bit, including high-bit {@code Word#} wrap-to-small cases.
   * A normalized zero is native-invalid ({@code n_blocks == 0} at {@code CNF.c:171}, fatal barf
   * at {@code BlockAlloc.c:526}) and is refused loudly; that is exactly signed {@code
   * [-4199, -104]}.
   *
   * @return a signed pre-overhead size in the helper's domain that reproduces the pinned
   *     clamped value exactly (in {@code [3992, 1032088]})
   */
  private static long normalizeNewSize(long requestedBytes, String op) {
    return normalizeSize(requestedBytes, CompactBlockAccounting.NEW_OVERHEAD_BYTES, op);
  }

  /**
   * Single-pass normalization twin (See Note [B3 Compact-Region Hot-Path Budget]): the unsigned
   * add, round-up, clamp, and zero-block refusal shared by {@code compactNew#} and {@code
   * compactResize#}. The refusal message construction lives out of line in {@link
   * #refuseZeroBlock} so both entries stay branch-lean.
   */
  private static long normalizeSize(long requestedBytes, long overhead, String op) {
    long sum = requestedBytes + overhead;
    long aligned =
        (sum + CompactBlockAccounting.BLOCK_MASK) & ~CompactBlockAccounting.BLOCK_MASK;
    if (Long.compareUnsigned(aligned, CompactBlockAccounting.MAX_ALIGNED_BYTES) >= 0) {
      aligned = CompactBlockAccounting.MAX_ALIGNED_BYTES;
    }
    if (aligned == 0) {
      throw refuseZeroBlock(op, requestedBytes);
    }
    return aligned - overhead;
  }

  /**
   * Outlined zero-block refusal (See Note [B3 Compact-Region Hot-Path Budget]): the unsigned
   * rendering and concatenation live here so the normalization entries pay no message cost.
   */
  private static IllegalStateException refuseZeroBlock(String op, long requestedBytes) {
    return new IllegalStateException("REFUSED: " + op + " of Word# "
        + Long.toUnsignedString(requestedBytes) + " (signed long " + requestedBytes + ") "
        + "normalizes to a zero-block group (native allocGroup barf; no reservation)");
  }

  /**
   * Pinned {@code compactResize} size path ({@code rts/sm/CNF.c:432-437}): unsigned {@code
   * StgWord} add of the 24-byte header, {@code BLOCK_ROUND_UP}, then clamp to the 252-block
   * maximum. Bit-exact like {@link #normalizeNewSize}; the refused zero-block sub-case is
   * exactly signed {@code [-4119, -24]}.
   *
   * @return a signed pre-overhead size in the helper's domain that reproduces the pinned
   *     clamped value exactly (in {@code [4072, 1032168]})
   */
  private static long normalizeResizeSize(long requestedBytes, String op) {
    return normalizeSize(requestedBytes, CompactBlockAccounting.RESIZE_OVERHEAD_BYTES, op);
  }

  /** Carrier choke point ({@code StablePtrOps} precedent): null/non-carrier refuses loudly. */
  private static CompactRegion requireRegion(Object region, String op) {
    if (region instanceof CompactRegion target) {
      return target;
    }
    throw refuseCarrier(op, region);
  }

  /**
   * Outlined carrier refusal (See Note [B3 Compact-Region Hot-Path Budget]): the class-name
   * rendering and concatenation live here so the choke point pays one branch and no message cost.
   */
  private static IllegalStateException refuseCarrier(String op, Object region) {
    return new IllegalStateException("REFUSED: " + op + " of non-CompactRegion carrier "
        + (region == null ? "null" : region.getClass().getName()));
  }
}
