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
 * </ul>
 *
 * <p>Sizing reuses the committed pure helper: {@link CompactBlockAccounting#newRegion} and {@link
 * CompactBlockAccounting#resize} compute and validate the next state, and {@link
 * CompactBlockAccounting.Region#totalGroupAllocatorBytes} reports the size. Frozen contract:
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
   * unsigned size, compute and overflow-validate the next state against a snapshot, allocate
   * the reservation,
   * then publish the delta under the region monitor. Concurrent resizes linearize as sequential
   * appends; a failure at any step before publication leaves the region unchanged.
   */
  public static void resize(Object region, long requestedBytes) {
    CompactRegion target = requireRegion(region, "compactResize#");
    long sizeBytes = normalizeResizeSize(requestedBytes, "compactResize#");
    CompactBlockAccounting.Region before = target.accounting();
    CompactBlockAccounting.Region validated = CompactBlockAccounting.resize(before, sizeBytes);
    long groupDelta = Math.subtractExact(
        validated.totalGroupBlocks(), before.totalGroupBlocks());
    long inventoryDelta = Math.subtractExact(
        validated.totalInventoryBlocks(), before.totalInventoryBlocks());
    byte[] reservation = reserve(groupDelta, "compactResize#");
    target.append(reservation, groupDelta, inventoryDelta, validated.autoBlockWords());
    // Compact seam: capacity published; graph storage observes outside the monitor.
    target.notifyResized();
  }

  /** {@code compactSize#}: total allocator capacity in bytes (never used bytes). */
  public static long size(Object region) {
    CompactRegion target = requireRegion(region, "compactSize#");
    return target.accounting().totalGroupAllocatorBytes();
  }

  /**
   * Allocates one managed group reservation outside any RTS lock. Host exhaustion propagates as
   * {@link OutOfMemoryError}; the region is untouched because publication has not happened yet.
   */
  private static byte[] reserve(long blocks, String op) {
    if (blocks <= 0) {
      throw new IllegalStateException("REFUSED: " + op + " reservation of " + blocks + " blocks");
    }
    long bytes = Math.multiplyExact(blocks, CompactBlockAccounting.BLOCK_SIZE);
    return new byte[Math.toIntExact(bytes)];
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
    long sum = requestedBytes + CompactBlockAccounting.NEW_OVERHEAD_BYTES;
    long aligned =
        (sum + CompactBlockAccounting.BLOCK_MASK) & ~CompactBlockAccounting.BLOCK_MASK;
    if (Long.compareUnsigned(aligned, CompactBlockAccounting.MAX_ALIGNED_BYTES) >= 0) {
      aligned = CompactBlockAccounting.MAX_ALIGNED_BYTES;
    }
    if (aligned == 0) {
      throw new IllegalStateException("REFUSED: " + op + " of Word# "
          + Long.toUnsignedString(requestedBytes) + " (signed long " + requestedBytes + ") "
          + "normalizes to a zero-block group (native allocGroup barf; no reservation)");
    }
    return aligned - CompactBlockAccounting.NEW_OVERHEAD_BYTES;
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
    long sum = requestedBytes + CompactBlockAccounting.RESIZE_OVERHEAD_BYTES;
    long aligned =
        (sum + CompactBlockAccounting.BLOCK_MASK) & ~CompactBlockAccounting.BLOCK_MASK;
    if (Long.compareUnsigned(aligned, CompactBlockAccounting.MAX_ALIGNED_BYTES) >= 0) {
      aligned = CompactBlockAccounting.MAX_ALIGNED_BYTES;
    }
    if (aligned == 0) {
      throw new IllegalStateException("REFUSED: " + op + " of Word# "
          + Long.toUnsignedString(requestedBytes) + " (signed long " + requestedBytes + ") "
          + "normalizes to a zero-block group (native allocGroup barf; no reservation)");
    }
    return aligned - CompactBlockAccounting.RESIZE_OVERHEAD_BYTES;
  }

  /** Carrier choke point ({@code StablePtrOps} precedent): null/non-carrier refuses loudly. */
  private static CompactRegion requireRegion(Object region, String op) {
    if (!(region instanceof CompactRegion target)) {
      throw new IllegalStateException("REFUSED: " + op + " of non-CompactRegion carrier "
          + (region == null ? "null" : region.getClass().getName()));
    }
    return target;
  }
}
