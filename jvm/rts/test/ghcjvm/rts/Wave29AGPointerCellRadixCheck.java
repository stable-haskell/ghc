// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Random;
import java.util.TreeMap;

/**
 * W29AG: O(1) persistent radix {@link NativeSegment.PointerCellTable}.
 *
 * <p>Covers the k-nucleotide shape that used to be O(K^2): K = 30,000
 * {@code writeAddrOffAddr#} stores into one spine segment plus 1,000,000
 * {@code readAddrOff} probes must complete in milliseconds, and every
 * aligned/unaligned overlap rule must agree exactly with the previous
 * flat-map model.
 */
public final class Wave29AGPointerCellRadixCheck {
  private Wave29AGPointerCellRadixCheck() {}

  private static int checks;

  private static long storesMs = -1;
  private static long loadsMs = -1;

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void expect(String name, Class<? extends Throwable> type, String message,
      Throwing action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure) && failure.getMessage() != null
          && (message.isEmpty() || failure.getMessage().contains(message))) {
        checks++;
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " / " + message
          + ", got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  @FunctionalInterface private interface Throwing {
    void run() throws Throwable;
  }

  /**
   * K = 30,000 stores into one segment plus 1,000,000 loads, each phase
   * under 200ms (the old flat-map lane took seconds on the stores alone).
   */
  private static void scalingStoresAndLoads() {
    final int kCells = 30_000;
    final int kLoads = 1_000_000;
    final long span = (long) kCells * 8L;
    try (NativeSegment spine = new NativeSegment(span);
         NativeSegment nodeA = new NativeSegment(8);
         NativeSegment nodeB = new NativeSegment(8);
         NativeSegment nodeC = new NativeSegment(8)) {
      nodeA.setLong(0, 0x1111111111111111L);
      nodeB.setLong(0, 0x2222222222222222L);
      nodeC.setLong(0, 0x3333333333333333L);
      NativeSegment[] nodes = {nodeA, nodeB, nodeC};
      Addr base = spine.addr(0);
      // Full-K warmup on a scratch segment so JIT/TLAB state is settled
      // before the timed window (a cold JVM would bill compilation here).
      try (NativeSegment warm = new NativeSegment(span)) {
        Addr warmBase = warm.addr(0);
        for (int i = 0; i < kCells; i++) {
          OffAddrPointerOps.writeAddrOffAt(warmBase, (long) i * 8L, nodes[i % 3].addr(0));
        }
        for (int i = 0; i < 500_000; i++) {
          OffAddrPointerOps.readAddrOffAt(warmBase, (long) (i % kCells) * 8L);
        }
      }

      // Best-of-3 attempts per phase: scheduling contention on a shared
      // box can only slow a pass, so one pass under budget proves the
      // capability (the old lane missed it by orders of magnitude).
      storesMs = Long.MAX_VALUE;
      for (int attempt = 0; attempt < 3; attempt++) {
        long storesStart = System.nanoTime();
        for (int i = 0; i < kCells; i++) {
          OffAddrPointerOps.writeAddrOffAt(base, (long) i * 8L, nodes[i % 3].addr(0));
        }
        long attemptMs = (System.nanoTime() - storesStart) / 1_000_000L;
        if (attemptMs < storesMs) {
          storesMs = attemptMs;
        }
        if (storesMs < 200) {
          break;
        }
      }
      check("radix-30k-stores-present", spine.pointerCells() != null
          && spine.pointerCells().size() == kCells);

      Addr probe = null;
      loadsMs = Long.MAX_VALUE;
      for (int attempt = 0; attempt < 3; attempt++) {
        long loadsStart = System.nanoTime();
        for (int i = 0; i < kLoads; i++) {
          probe = OffAddrPointerOps.readAddrOffAt(base, (long) (i % kCells) * 8L);
        }
        long attemptMs = (System.nanoTime() - loadsStart) / 1_000_000L;
        if (attemptMs < loadsMs) {
          loadsMs = attemptMs;
        }
        if (loadsMs < 200) {
          break;
        }
      }
      System.out.println("radix-scaling interim: stores " + storesMs + "ms, loads " + loadsMs + "ms");
      check("radix-1m-loads-decode", probe != null && probe.owner == nodes[(kLoads - 1) % 3]);

      check("radix-30k-stores-under-200ms", storesMs < 200);
      check("radix-1m-loads-under-200ms", loadsMs < 200);

      // Spot-check a few decoded cells across the whole radix depth range.
      check("radix-cell-0", base.readAddrOff(0).owner == nodeA);
      check("radix-cell-mid", base.readAddrOff(kCells / 2).owner == nodes[(kCells / 2) % 3]);
      check("radix-cell-last",
          OffAddrPointerOps.readAddrOffAt(base, (long) (kCells - 1) * 8L).owner
              == nodes[(kCells - 1) % 3]);
    }
  }

  /** Snapshots stay immutable: retargets, failed writes, and removals. */
  private static void snapshotPersistence() {
    try (NativeSegment source = new NativeSegment(32);
         NativeSegment first = new NativeSegment(8);
         NativeSegment second = new NativeSegment(8);
         NativeSegment invalid = new NativeSegment(8)) {
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, first.addr(0));
      OffAddrPointerOps.writeAddrOff(base, 1, second.addr(0));
      NativeSegment.PointerCellTable before = source.pointerCells();
      check("radix-two-cells", before != null && before.size() == 2);

      // A retarget publishes a new table; the old snapshot still names first.
      OffAddrPointerOps.writeAddrOff(base, 0, second.addr(0));
      NativeSegment.PointerCellTable after = source.pointerCells();
      check("radix-retarget-new-table", after != null && after != before);
      check("radix-old-snapshot-pinned",
          before.get(0L) != null && before.get(0L).target() == first);
      check("radix-new-table-retargeted",
          after.get(0L) != null && after.get(0L).target() == second);

      // A failed write keeps the exact same reference (INV-RTS-004).
      NativeSegment.PointerCellTable originalTable = source.pointerCells();
      expect("radix-invalid-target-refuses", IndexOutOfBoundsException.class,
          "target offset out of span",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, invalid.addr(9)));
      check("radix-failed-write-same-table", source.pointerCells() == originalTable);

      // Removing cells prunes; removing the last one publishes null.
      OffAddrPointerOps.writeAddrOff(base, 0, Addr.nullAddr());
      check("radix-remove-keeps-neighbor", source.pointerCells() != null
          && source.pointerCells().get(0L) == null
          && source.pointerCells().get(8L) != null);
      OffAddrPointerOps.writeAddrOff(base, 1, Addr.nullAddr());
      check("radix-empty-publishes-null", source.pointerCells() == null
          && !source.hasPointerCells());

      // An empty validated install publishes an empty (non-null) table, as before.
      Addr.installPointerCells(source, Map.of());
      check("radix-empty-install-non-null",
          source.pointerCells() != null && source.hasPointerCells()
              && source.pointerCells().size() == 0
              && !source.pointerCells().cells().containsKey(0L));
    }
  }

  /** Unaligned cells: exact lookup, aligned-overwrite removal, overlap minima. */
  private static void unalignedOverlapSemantics() {
    try (NativeSegment source = new NativeSegment(48);
         NativeSegment target = new NativeSegment(8);
         NativeSegment other = new NativeSegment(8)) {
      Addr base = source.addr(0);
      // Unaligned store at byte offset 4, then a disjoint aligned neighbor at 24.
      OffAddrPointerOps.writeAddrOffAt(base, 4, target.addr(0));
      OffAddrPointerOps.writeAddrOffAt(base, 24, other.addr(0));
      check("radix-unaligned-roundtrip",
          base.plus(4).readAddrOff(0).owner == target
              && OffAddrPointerOps.readAddrOffAt(base, 24).owner == other);
      check("radix-unaligned-overlap-min",
          source.pointerCells().firstOverlappingOffset(4L) == 4L);
      // [0,8) overlaps [4,12): an aligned store at 0 drops the unaligned cell.
      check("radix-unaligned-hit-from-zero",
          source.pointerCells().firstOverlappingOffset(0L) == 4L);
      OffAddrPointerOps.writeAddrOffAt(base, 0, target.addr(0));
      check("radix-aligned-store-drops-overlapping-unaligned",
          source.pointerCells().get(4L) == null
              && source.pointerCells().get(0L) != null
              && source.pointerCells().get(24L) != null);
      // [8,16) is disjoint from everything now: no overlap remains at 8.
      check("radix-no-overlap-at-8", source.pointerCells().firstOverlappingOffset(8L) == null);
      // Unaligned store at 12 ([12,20)) is disjoint from 0 and 24: kept.
      OffAddrPointerOps.writeAddrOffAt(base, 12, other.addr(0));
      check("radix-unaligned-12-kept",
          source.pointerCells().get(12L) != null && source.pointerCells().get(24L) != null);
      // [16,24) overlaps unaligned 12 ([12,20)) but is disjoint from aligned
      // 24 ([24,32), adjacent): min is 12.
      check("radix-multi-overlap-min-is-12",
          source.pointerCells().firstOverlappingOffset(16L) == 12L);
      // Aligned store at 16 drops 12 but keeps the adjacent cell at 24.
      OffAddrPointerOps.writeAddrOffAt(base, 16, target.addr(0));
      check("radix-aligned-16-drops-12-keeps-24",
          source.pointerCells().get(12L) == null
              && source.pointerCells().get(24L) != null
              && source.pointerCells().get(16L) != null);
      // Unaligned store at 10 ([10,18)) drops aligned 16 ([16,24)) and
      // keeps the disjoint cells at 0 and 24.
      OffAddrPointerOps.writeAddrOffAt(base, 10, other.addr(0));
      check("radix-unaligned-10-drops-16",
          source.pointerCells().get(16L) == null
              && source.pointerCells().get(10L) != null
              && source.pointerCells().get(0L) != null
              && source.pointerCells().get(24L) != null);
    }
  }

  /**
   * Randomized differential: the radix table must agree with a reference
   * {@link LinkedHashMap} model (old O(K^2) predicate) on every get,
   * overlap minimum, size, and materialized view.
   */
  private static void differentialAgainstModel() {
    try (NativeSegment target = new NativeSegment(8)) {
      Random random = new Random(0x29A6L);
      NativeSegment.PointerCellTable table = null;
      Map<Long, NativeSegment.PointerCell> model = new LinkedHashMap<>();
      long[] universe = new long[72];
      for (int i = 0; i < universe.length; i++) {
        universe[i] = i;
      }
      for (int step = 0; step < 5_000; step++) {
        long at = universe[random.nextInt(universe.length)];
        boolean store = random.nextBoolean();
        NativeSegment.PointerCell cell =
            new NativeSegment.PointerCell(target, 0, target.baseAddress());
        if (store) {
          table = NativeSegment.PointerCellTable.putReplacingOverlaps(table, at, cell);
          modelRemoveOverlapping(model, at);
          model.put(at, cell);
        } else {
          table = NativeSegment.PointerCellTable.putReplacingOverlaps(table, at, null);
          modelRemoveOverlapping(model, at);
        }
        int expectedSize = model.size();
        int actualSize = table == null ? 0 : table.size();
        if (expectedSize != actualSize) {
          throw new AssertionError("differential size at step " + step + ": table "
              + actualSize + " vs model " + expectedSize);
        }
        if ((table == null) != model.isEmpty()) {
          throw new AssertionError("differential nullness at step " + step);
        }
        for (long probe : universe) {
          NativeSegment.PointerCell want = model.get(probe);
          NativeSegment.PointerCell got = table == null ? null : table.get(probe);
          if (want != got) {
            throw new AssertionError("differential get(" + probe + ") at step " + step);
          }
          Long wantHit = modelOverlapMin(model, probe);
          Long gotHit = table == null ? null : table.firstOverlappingOffset(probe);
          if (wantHit == null ? gotHit != null : !wantHit.equals(gotHit)) {
            throw new AssertionError("differential overlap(" + probe + ") at step " + step
                + ": table " + gotHit + " vs model " + wantHit);
          }
        }
        if (table != null && !new TreeMap<>(table.cells()).equals(new TreeMap<>(model))) {
          throw new AssertionError("differential cells() at step " + step);
        }
      }
      checks++;
    }
  }

  /** Old flat-map removal predicate, as the differential oracle. */
  private static void modelRemoveOverlapping(Map<Long, NativeSegment.PointerCell> model, long at) {
    model.entrySet().removeIf(entry -> {
      long other = entry.getKey();
      return !(at >= other + 8 || other >= at + 8);
    });
  }

  /** Minimum overlapping offset in the model (null when disjoint). */
  private static Long modelOverlapMin(Map<Long, NativeSegment.PointerCell> model, long at) {
    Long best = null;
    for (long other : model.keySet()) {
      if (at < other + 8 && other < at + 8 && (best == null || other < best)) {
        best = other;
      }
    }
    return best;
  }

  /** Overlap refusal messages still name the conflicting offset on both sides. */
  private static void overlapRefusalMessages() {
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try {
      try (NativeSegment fa2Source = new NativeSegment(32);
           NativeSegment liftedSource = new NativeSegment(32);
           NativeSegment target = new NativeSegment(8)) {
        // F-A2 cell at 8, then a lifted cell overlapping it must refuse naming 8.
        Addr.installPointerCells(
            fa2Source, Map.of(8L, new Addr.PointerTarget(target, 0)));
        Map<Long, Object> lifted = new LinkedHashMap<>();
        lifted.put(12L, carrier);
        expect("radix-lifted-overlaps-fa2", IllegalStateException.class,
            "overlaps an F-A2 pointer cell at 8",
            () -> StablePtrCells.installStablePtrCells(fa2Source, lifted));

        // Lifted cell at 8, then an F-A2 cell overlapping it must refuse naming 8.
        Map<Long, Object> liftedBase = new LinkedHashMap<>();
        liftedBase.put(8L, carrier);
        StablePtrCells.installStablePtrCells(liftedSource, liftedBase);
        Map<Long, Addr.PointerTarget> fa2 = new LinkedHashMap<>();
        fa2.put(12L, new Addr.PointerTarget(target, 0));
        expect("radix-fa2-overlaps-lifted", IllegalStateException.class,
            "overlaps a lifted StablePtr cell at 8",
            () -> Addr.installPointerCells(liftedSource, fa2));

        // A lifted load over the F-A2 cell refuses naming the F-A2 offset.
        expect("radix-lifted-load-over-fa2", IllegalStateException.class,
            "overlaps an F-A2 pointer cell at 8",
            () -> StablePtrCells.readStablePtrOffAddr(fa2Source.addr(0), 1));
      }
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  public static void main(String[] args) {
    snapshotPersistence();
    unalignedOverlapSemantics();
    differentialAgainstModel();
    overlapRefusalMessages();
    scalingStoresAndLoads();
    System.out.println("Wave29AGPointerCellRadixCheck: " + checks + " checks"
        + " (stores " + storesMs + "ms, loads " + loadsMs + "ms)");
  }
}
