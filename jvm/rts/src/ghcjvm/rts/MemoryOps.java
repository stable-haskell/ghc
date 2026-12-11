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
   * segment untouched. Total on sentinel inputs: a negative size is refused
   * loudly ({@link IllegalStateException}, the {@link MallocOps} negative
   * refusal shape) instead of passing silently to a downstream envelope
   * check with a different diagnostic, and a null {@code op} answers under
   * the deterministic label {@code allocation} rather than printing
   * {@code null} into the refusal. The {@link MallocOps} legs pre-check
   * negatives with their own messages, so their diagnostics are unchanged.
   */
  public static void requireMallocable(long bytes, String op) {
    if (bytes < 0) {
      throw refuseNegative(op, bytes);
    }
    if (bytes > MAX_MALLOC_BYTES) {
      throw refuseOverCap(op, bytes);
    }
  }

  private static String opLabel(String op) {
    return op == null ? "allocation" : op;
  }

  private static IllegalStateException refuseNegative(String op, long bytes) {
    return new IllegalStateException("REFUSED: " + opLabel(op) + " of negative size " + bytes);
  }

  private static OutOfMemoryError refuseOverCap(String op, long bytes) {
    return new OutOfMemoryError(
        "REFUSED: "
            + opLabel(op)
            + " of "
            + bytes
            + " bytes exceeds max malloc cap "
            + MAX_MALLOC_BYTES);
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

  /**
   * One MXBean usage field, or the {@code -1} undefined sentinel when the
   * usage reading itself is absent: the MXBean contract lets a usage query
   * answer null (notably for unmonitored non-heap pools), and dereferencing
   * it would surface a bare {@code NullPointerException} instead of the
   * pinned undefined figure. A present reading passes through untouched,
   * including its own {@code -1} undefined fields.
   */
  private static long usageField(boolean heap, int field) {
    java.lang.management.MemoryUsage usage =
        heap
            ? java.lang.management.ManagementFactory.getMemoryMXBean().getHeapMemoryUsage()
            : java.lang.management.ManagementFactory.getMemoryMXBean().getNonHeapMemoryUsage();
    if (usage == null) {
      return -1L;
    }
    return switch (field) {
      case 0 -> usage.getUsed();
      case 1 -> usage.getCommitted();
      default -> usage.getMax();
    };
  }

  /** Live host-JVM heap bytes in use (MXBean reading, taken now), or {@code -1} when absent. */
  public static long heapUsedBytes() {
    return usageField(true, 0);
  }

  /** Live host-JVM heap bytes committed by the JVM (MXBean reading, taken now), or {@code -1} when absent. */
  public static long heapCommittedBytes() {
    return usageField(true, 1);
  }

  /** Host-JVM heap max bytes, or {@code -1} when the JVM leaves it undefined. */
  public static long heapMaxBytes() {
    return usageField(true, 2);
  }

  /** Live host-JVM non-heap bytes in use (MXBean reading, taken now), or {@code -1} when absent. */
  public static long nonHeapUsedBytes() {
    return usageField(false, 0);
  }

  /** Live host-JVM non-heap bytes committed by the JVM (MXBean reading, taken now), or {@code -1} when absent. */
  public static long nonHeapCommittedBytes() {
    return usageField(false, 1);
  }

  /** Host-JVM non-heap max bytes, or {@code -1} when the JVM leaves it undefined. */
  public static long nonHeapMaxBytes() {
    return usageField(false, 2);
  }
}
