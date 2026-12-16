// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * Private carrier for one JVM compact region (Goal 0028 empty-region slice).
 *
 * <p>Package-private: generated code never names this class. It observes regions only as opaque
 * {@code Object} carriers through the frozen entry points on {@link CompactRegionOps}; the
 * ownership validation there ({@code instanceof} plus loud refusal) is the single choke point.
 *
 * <p>Each region owns one managed block reservation ({@code byte[]}) per appended block group,
 * sized exactly {@code groupBlocks * 4096} bytes, so the region's footprint is real managed
 * storage rather than bare counters. Reservations are fully allocated by the caller
 * <em>before</em> the monitor is entered ({@link CompactRegionOps#resize}); the synchronized
 * {@link #append} critical section performs only exact integer adds, field stores, and the list
 * append of the preallocated array. No block storage is allocated under the lock; the only
 * allocation that can occur inside the critical section is amortized {@link ArrayList} backing
 * growth. A failed reservation (host {@link OutOfMemoryError}) therefore never leaves a region
 * half-published.
 *
 * <p>Accounting totals count allocator blocks, never hp-used bytes, mirroring pinned {@code
 * totalW = blocks * BLOCK_SIZE_W} ({@code rts/sm/CNF.c:393,422}; {@code compactSize#} reports
 * {@code totalW * SIZEOF_W} per {@code rts/Compact.cmm:341-344}). The autosize is always a
 * whole-block multiple, enforced by the {@link CompactBlockAccounting.Region} record built in
 * {@link #accounting}.
 *
 * <p>Threading: every mutating or multi-field read method is synchronized on the carrier. Resize
 * deltas are applied with {@link Math#addExact}, so concurrent resizes linearize as sequential
 * appends (no lost groups) and total overflow fails with the region unchanged.
 *
 * <p>See Note [B3 Compact-Region Hot-Path Budget] in {@link CompactRegionOps}: the refusal arms
 * of the append paths live out of line in cold helpers, the listener snapshot in {@link
 * #notifyResized} is skipped when no listener is registered, and allocator-byte reads ride the
 * direct {@link #allocatorBytes} path instead of materializing an accounting record.
 */
final class CompactRegion {
  private final ArrayList<byte[]> groups = new ArrayList<>();
  private long totalGroupBlocks;
  private long totalInventoryBlocks;
  private long autoBlockWords;

  /**
   * Publishes a freshly computed region. The reservation must already cover the accounting
   * exactly; construction performs no allocation and takes no lock (the object is still
   * thread-confined).
   */
  CompactRegion(byte[] firstReservation, CompactBlockAccounting.Region accounting) {
    requirePublication(firstReservation, accounting);
    groups.add(firstReservation);
    totalGroupBlocks = accounting.totalGroupBlocks();
    totalInventoryBlocks = accounting.totalInventoryBlocks();
    autoBlockWords = accounting.autoBlockWords();
  }

  /**
   * Appends one preallocated group reservation. Deltas and the replacement autosize must be
   * computed (and overflow-validated against a snapshot) before entering the monitor; this method
   * re-applies the delta to the <em>current</em> totals so concurrent appends never lose groups.
   * On total overflow the region is left unchanged and the preallocated reservation is dropped
   * for collection.
   *
   * <p>Publication order is load-bearing: the throwing exact arithmetic runs first, then the
   * list append (whose amortized {@link ArrayList} backing growth can throw {@link
   * OutOfMemoryError}), and only then the non-throwing counter stores. Counters therefore
   * never publish capacity whose reservation failed to attach: an OOM during list growth
   * leaves every counter unchanged.
   */
  synchronized void append(byte[] reservation, long groupDelta, long inventoryDelta, long auto) {
    requireAppendable(reservation, groupDelta, inventoryDelta, auto);
    long nextGroup = Math.addExact(totalGroupBlocks, groupDelta);
    long nextInventory = Math.addExact(totalInventoryBlocks, inventoryDelta);
    groups.add(reservation);
    totalGroupBlocks = nextGroup;
    totalInventoryBlocks = nextInventory;
    autoBlockWords = auto;
  }

  /**
   * Appends one preallocated auto-growth group reservation (the {@code allocateForCompact}
   * slow path, whose totals come from {@link CompactBlockAccounting#autoAppend} with the
   * autosize unchanged). Deltas re-apply to the <em>current</em> totals exactly like {@link
   * #append}, with the same throw-before-publish order, so concurrent appends never lose
   * groups and a failed commit publishes nothing. The autosize is never written here, so a
   * growth commit racing an explicit {@code compactResize#} cannot clobber the resize's
   * replacement autosize with a stale snapshot value.
   */
  synchronized void appendGrowth(byte[] reservation, long groupDelta, long inventoryDelta) {
    requireGrowthAppendable(reservation, groupDelta, inventoryDelta);
    long nextGroup = Math.addExact(totalGroupBlocks, groupDelta);
    long nextInventory = Math.addExact(totalInventoryBlocks, inventoryDelta);
    groups.add(reservation);
    totalGroupBlocks = nextGroup;
    totalInventoryBlocks = nextInventory;
  }

  /**
   * Outlined publication check for the constructor (See Note [B3 Compact-Region Hot-Path Budget]
   * in {@link CompactRegionOps}): fails closed with the exact historical diagnostics; a covering
   * reservation returns silently.
   */
  private static void requirePublication(
      byte[] firstReservation, CompactBlockAccounting.Region accounting) {
    if (firstReservation == null || accounting == null) {
      throw new IllegalArgumentException("null region publication");
    }
    if (firstReservation.length != accounting.totalGroupAllocatorBytes()) {
      throw new IllegalArgumentException("reservation " + firstReservation.length
          + " does not cover accounting " + accounting.totalGroupAllocatorBytes());
    }
  }

  /**
   * Outlined {@link #append} validation (See Note [B3 Compact-Region Hot-Path Budget] in {@link
   * CompactRegionOps}): the null, delta, autosize, and coverage checks fail closed with the exact
   * historical diagnostics, in the exact historical order; a covering reservation returns
   * silently. The exact-arithmetic coverage check runs here, before the monitor-held publish, so
   * a total overflow still leaves the region unchanged.
   */
  private static void requireAppendable(
      byte[] reservation, long groupDelta, long inventoryDelta, long auto) {
    if (reservation == null) {
      throw new IllegalArgumentException("null group reservation");
    }
    if (groupDelta <= 0 || inventoryDelta <= 0) {
      throw new IllegalArgumentException(
          "non-positive append delta: group=" + groupDelta + " inventory=" + inventoryDelta);
    }
    if (auto < 0 || auto % CompactBlockAccounting.BLOCK_SIZE_WORDS != 0) {
      throw new IllegalArgumentException("autosize not block-aligned: " + auto);
    }
    long wantBytes = coverageBytes(groupDelta);
    if (reservation.length != wantBytes) {
      throw new IllegalArgumentException(
          "reservation " + reservation.length + " does not cover delta " + wantBytes);
    }
  }

  /**
   * Outlined {@link #appendGrowth} validation (See Note [B3 Compact-Region Hot-Path Budget] in
   * {@link CompactRegionOps}): same failure order and diagnostics as {@link #requireAppendable}
   * minus the autosize check, which growth commits never write.
   */
  private static void requireGrowthAppendable(
      byte[] reservation, long groupDelta, long inventoryDelta) {
    if (reservation == null) {
      throw new IllegalArgumentException("null group reservation");
    }
    if (groupDelta <= 0 || inventoryDelta <= 0) {
      throw new IllegalArgumentException(
          "non-positive append delta: group=" + groupDelta + " inventory=" + inventoryDelta);
    }
    long wantBytes = coverageBytes(groupDelta);
    if (reservation.length != wantBytes) {
      throw new IllegalArgumentException(
          "reservation " + reservation.length + " does not cover delta " + wantBytes);
    }
  }

  /**
   * Cold coverage arm (W310): a group delta whose byte size overflows
   * {@code long} refuses with a named diagnostic instead of a bare
   * {@code long overflow}; the reservation check still runs before any
   * publication, so the region is unchanged.
   */
  private static long coverageBytes(long groupDelta) {
    try {
      return Math.multiplyExact(groupDelta, CompactBlockAccounting.BLOCK_SIZE);
    } catch (ArithmeticException overflow) {
      throw new ArithmeticException("group delta overflow: group=" + groupDelta);
    }
  }

  /** Consistent accounting snapshot; the record constructor re-validates alignment. */
  synchronized CompactBlockAccounting.Region accounting() {
    return new CompactBlockAccounting.Region(
        totalGroupBlocks, totalInventoryBlocks, autoBlockWords);
  }

  /**
   * Direct allocator-byte total ({@code totalGroupBlocks * 4096}) without materializing an
   * accounting record (See Note [B3 Compact-Region Hot-Path Budget] in {@link CompactRegionOps}):
   * the size query path allocates nothing.
   */
  synchronized long allocatorBytes() {
    return Math.multiplyExact(totalGroupBlocks, CompactBlockAccounting.BLOCK_SIZE);
  }

  /** Number of owned group reservations ({@code 1 + resizeCount}). */
  synchronized int groupCount() {
    return groups.size();
  }

  /** Sum of owned reservation lengths in bytes; must always equal the reported size. */
  synchronized long ownedBytes() {
    long total = 0L;
    for (byte[] group : groups) {
      total = Math.addExact(total, group.length);
    }
    return total;
  }

  /**
   * Test seam: the reservation array of one group (identity-observable so checks can prove groups
   * own distinct storage). Callers must not mutate the array.
   */
  synchronized byte[] reservation(int index) {
    return groups.get(index);
  }

  /**
   * Graph-storage resize observer (Goal 0028 compact seam). The per-region
   * graph storage registers here so {@code compactResize#} capacity growth
   * reaches it; the callback runs OUTSIDE the region monitor and must not
   * call back into the region (no re-entry, no lock-order inversion).
   */
  interface ResizeListener {
    void regionResized(CompactRegion region);
  }

  private final java.util.ArrayList<ResizeListener> resizeListeners = new java.util.ArrayList<>();

  /** Register one graph-storage listener; duplicates are kept (caller bug, loud at notify). */
  synchronized void addResizeListener(ResizeListener listener) {
    if (listener == null) {
      throw new NullPointerException("null resize listener");
    }
    resizeListeners.add(listener);
  }

  /**
   * Notify registered graph storage of a completed resize. Called by
   * {@link CompactRegionOps#resize} AFTER the monitor is released; the
   * listener snapshot is taken under the monitor and invoked outside it.
   * A listener failure propagates to the {@code compactResize#} caller
   * (the capacity growth already published; storage must stay exact).
   */
  void notifyResized() {
    java.util.List<ResizeListener> snapshot;
    synchronized (this) {
      if (resizeListeners.isEmpty()) {
        return;
      }
      snapshot = new java.util.ArrayList<>(resizeListeners);
    }
    for (ResizeListener listener : snapshot) {
      listener.regionResized(this);
    }
  }
}
