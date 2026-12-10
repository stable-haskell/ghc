// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Accurate memory limits and host statistics for the RTS allocation legs
 * (w277-s3d, the {@code test-zeroongc} / {@code testmblockalloc} analogues).
 *
 * <p>Reporting only: this class allocates nothing and invents no numbers.
 * Every value is either a pinned allocator constant delegated to {@link
 * CompactBlockAccounting}, the deterministic refusal bound of the native
 * segment envelope ({@link NativeSegment} padded-byte rule: a request above
 * {@link #MAX_MALLOC_BYTES} cannot even name its {@code roundUp4} envelope),
 * or a live host-JVM reading from {@link java.lang.management.MemoryMXBean}
 * taken on each call. Host heap figures describe the JVM process, never a
 * Haskell heap (INV-HEAP-001/002); they are reported as-is, including the
 * {@code -1} "undefined" max the MXBean contract allows.
 *
 * <p>Zeroing honesty (the {@code test-zeroongc} question): fresh storage is
 * zero-initialized by construction ({@code Arena.allocate} zero-fills, and
 * Java {@code byte[]} reservations are zero-filled), so {@link
 * #freshAllocationsZeroed()} is true for {@link MallocOps#malloc}/
 * {@link MallocOps#calloc} and compact group reservations. Freed storage is
 * NOT scrubbed on close or GC: {@link #freedMemoryZeroedOnGc()} is false and
 * use-after-free is refused through the closed-segment check instead of
 * relying on zeroed bytes. No unsound zero-on-GC claim is made anywhere.
 *
 * <p>Megablock honesty (the {@code testmblockalloc} question): block-to-
 * megablock conversion delegates to the pinned pure accounting ({@link
 * CompactBlockAccounting#mblocksForBlocks} and siblings), which refuses
 * non-positive counts and the {@code HS_INT32_MAX} heap-overflow bound
 * loudly. This class never fabricates a megablock allocation result;
 * allocations stay with {@link MallocOps} and {@link CompactRegionOps},
 * whose per-call compact cap is {@link #maxCompactGroupBytes()}.
 */
public final class MemoryOps {
  private MemoryOps() {}

  /**
   * Largest request for which a native segment envelope can be named:
   * {@code Long.MAX_VALUE - 3} (the {@code roundUp4} padding headroom in
   * {@link NativeSegment}). Requests above this cap are refused deterministically
   * by {@link #requireMallocable} before any allocation attempt; requests at or
   * below it may still fail with host {@link OutOfMemoryError}, which remains
   * the resource-failure signal.
   */
  public static final long MAX_MALLOC_BYTES = Long.MAX_VALUE - 3L;

  /** Pinned allocator block size in bytes (4096), delegated live. */
  public static long blockSize() {
    return CompactBlockAccounting.BLOCK_SIZE;
  }

  /** Pinned megablock size in bytes (1048576), delegated live. */
  public static long mblockSize() {
    return CompactBlockAccounting.MBLOCK_SIZE;
  }

  /** Usable blocks per megablock (252), delegated live. */
  public static long blocksPerMblock() {
    return CompactBlockAccounting.BLOCKS_PER_MBLOCK;
  }

  /** Per-call compact group cap in blocks (252), delegated live. */
  public static long maxCompactGroupBlocks() {
    return CompactBlockAccounting.MAX_BLOCKS;
  }

  /** Per-call compact group cap in bytes (1032192), delegated live. */
  public static long maxCompactGroupBytes() {
    return CompactBlockAccounting.MAX_ALIGNED_BYTES;
  }

  /** Per-call compact autosize cap in words (129024), delegated live. */
  public static long maxCompactAutoBlockWords() {
    return CompactBlockAccounting.MAX_AUTO_BLOCK_WORDS;
  }

  /**
   * Pinned {@code BLOCKS_TO_MBLOCKS(n)} delegation (see {@link
   * CompactBlockAccounting#mblocksForBlocks}): refuses {@code n <= 0} and
   * {@code n >= HS_INT32_MAX} loudly, never wraps or fabricates.
   */
  public static long mblocksForBlocks(long nBlocks) {
    return CompactBlockAccounting.mblocksForBlocks(nBlocks);
  }

  /** Pinned raw group blocks for {@code mblocks} megablocks, delegated live. */
  public static long allocatedGroupBlocks(long nBlocks) {
    return CompactBlockAccounting.allocatedGroupBlocks(nBlocks);
  }

  /** Pinned adjusted inventory blocks for {@code nBlocks}, delegated live. */
  public static long inventoryBlocks(long nBlocks) {
    return CompactBlockAccounting.inventoryBlocks(nBlocks);
  }

  /**
   * Deterministic allocation-cap guard for the {@link MallocOps} legs:
   * requests above {@link #MAX_MALLOC_BYTES} throw {@link OutOfMemoryError}
   * naming the cap before any allocation attempt, leaving any existing
   * segment untouched. Negative sizes are the callers' existing refusals and
   * are not re-decided here.
   */
  public static void requireMallocable(long bytes, String op) {
    if (bytes > MAX_MALLOC_BYTES) {
      throw refuseOverCap(op, bytes);
    }
  }

  private static OutOfMemoryError refuseOverCap(String op, long bytes) {
    return new OutOfMemoryError(
        "REFUSED: " + op + " of " + bytes + " bytes exceeds max malloc cap " + MAX_MALLOC_BYTES);
  }

  /**
   * True: every fresh host allocation on the malloc/calloc/compact-reserve
   * legs is zero-initialized by construction (FFM arena allocation and
   * {@code byte[]} creation both zero-fill). See the class note.
   */
  public static boolean freshAllocationsZeroed() {
    return true;
  }

  /**
   * False: freeing closes the segment without scrubbing, and the host GC
   * does not zero freed storage. Use-after-free is refused by the closed
   * check; no zero-on-GC behavior is claimed (the honest
   * {@code test-zeroongc} answer for this target).
   */
  public static boolean freedMemoryZeroedOnGc() {
    return false;
  }

  /** Live host-JVM heap bytes in use (MXBean reading, taken now). */
  public static long heapUsedBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean().getHeapMemoryUsage().getUsed();
  }

  /** Live host-JVM heap bytes committed by the JVM (MXBean reading, taken now). */
  public static long heapCommittedBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean()
        .getHeapMemoryUsage()
        .getCommitted();
  }

  /** Host-JVM heap max bytes, or {@code -1} when the JVM leaves it undefined. */
  public static long heapMaxBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean().getHeapMemoryUsage().getMax();
  }

  /** Live host-JVM non-heap bytes in use (MXBean reading, taken now). */
  public static long nonHeapUsedBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean()
        .getNonHeapMemoryUsage()
        .getUsed();
  }

  /** Live host-JVM non-heap bytes committed by the JVM (MXBean reading, taken now). */
  public static long nonHeapCommittedBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean()
        .getNonHeapMemoryUsage()
        .getCommitted();
  }

  /** Host-JVM non-heap max bytes, or {@code -1} when the JVM leaves it undefined. */
  public static long nonHeapMaxBytes() {
    return java.lang.management.ManagementFactory.getMemoryMXBean()
        .getNonHeapMemoryUsage()
        .getMax();
  }
}
