// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Focused F-STAB seam checks (Goal 0024): the coordinator-owned lifted-cell
 * seam the L-StablePtr writer builds on — owner-scoped volatile lifted table
 * default/roundtrip, StableTable ownership+identity+liveness probe, the
 * readAddrOff cross-kind guard before the zero rule, F-A2/lifted install
 * disjointness, and the ByteArray restructure + raw-write guards. Install
 * and load semantics themselves belong to the writer slice.
 */
public final class StablePtrSeamCheck {
  private StablePtrSeamCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void tableSeam() {
    try (NativeSegment seg = new NativeSegment(16)) {
      check("seam-table-default-null", seg.liftedCells() == null);
      Object referent = new Object();
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(referent);
      try {
        check("seam-contains-live", StableTable.RUNTIME.contains(carrier));
        check("seam-contains-null-absent", !StableTable.RUNTIME.contains(null));
        seg.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
        NativeSegment.StablePtrCellTable got = seg.liftedCells();
        check("seam-table-roundtrip",
            got != null && got.cells().size() == 1 && got.cells().get(0L).carrier() == carrier);
        // Cross-kind guard: zero bytes under a lifted cell refuse (never null).
        seg.setLong(0, 0L);
        Addr base = seg.addr(0);
        final Addr frozen = base;
        expect("seam-crosskind-zero-refuses", IllegalStateException.class,
            () -> frozen.readAddrOff(0));
        // Install-time disjointness: overlapping F-A2 install refuses.
        NativeSegment target = NativeSegment.readOnlyCString(new byte[] {1, 0});
        final NativeSegment fsrc = seg;
        final NativeSegment fdst = target;
        expect("seam-install-overlap-refuses", IllegalStateException.class,
            () -> Addr.installPointerCells(
                fsrc, Map.of(0L, new Addr.PointerTarget(fdst, 0))));
        expect("seam-install-partial-overlap-refuses", IllegalStateException.class,
            () -> Addr.installPointerCells(
                fsrc, Map.of(4L, new Addr.PointerTarget(fdst, 0))));
        // Disjoint F-A2 install on the same owner still works.
        Addr.installPointerCells(fsrc, Map.of(8L, new Addr.PointerTarget(fdst, 0)));
        check("seam-install-disjoint-ok", true);
        // Range cross-kind guard: partial overlap refuses (never null).
        final Addr partial = fsrc.addr(4);
        expect("seam-crosskind-partial-refuses", IllegalStateException.class,
            () -> partial.readAddrOff(0));
        // Review triple: unaligned cell at 1 refuses reads at 0 and 8;
        // end-adjacent read at 9 still observes zero as null.
        try (NativeSegment wide = new NativeSegment(24)) {
          wide.setLong(0, 0L);
          wide.setLong(8, 0L);
          wide.setLong(16, 0L);
          wide.setLiftedCells(new NativeSegment.StablePtrCellTable(
              Map.of(1L, new NativeSegment.StablePtrCell(carrier))));
          final NativeSegment wsrc = wide;
          expect("seam-crosskind-unaligned-low-refuses", IllegalStateException.class,
              () -> wsrc.addr(0).readAddrOff(0));
          expect("seam-crosskind-unaligned-high-refuses", IllegalStateException.class,
              () -> wsrc.addr(8).readAddrOff(0));
          check("seam-crosskind-end-adjacent-null",
              wsrc.addr(9).readAddrOff(0).eq(Addr.nullAddr()));
        }
        // Addr-side raw writes intersecting the lifted cell refuse.
        expect("seam-addr-write8-intersect-refuses", IllegalStateException.class,
            () -> fsrc.addr(0).writeInt8Off(6, (byte) 1));
        fsrc.addr(0).writeInt8Off(10, (byte) 2);
        check("seam-addr-write8-disjoint-ok", true);
        expect("seam-addr-cas-intersect-refuses", IllegalStateException.class,
            () -> fsrc.addr(0).casWord(0L, 1L));
        expect("seam-addr-setrange-intersect-refuses", IllegalStateException.class,
            () -> fsrc.addr(0).setRange(16, 0));
        // AddrCopyOps: both sides refuse on intersection.
        try (NativeSegment other = new NativeSegment(16)) {
          final NativeSegment dst = other;
          expect("seam-copyimpl-src-refuses", IllegalStateException.class,
              () -> AddrCopyOps.copyNonOverlapping(fsrc.addr(0), dst.addr(0), 16));
          // Fresh disjoint source into the guarded owner still refuses (dst side).
          other.setLong(0, 0x0102030405060708L);
          expect("seam-copyimpl-dst-refuses", IllegalStateException.class,
              () -> AddrCopyOps.copyNonOverlapping(dst.addr(8), fsrc.addr(4), 8));
        }
        // Stale: freed carrier reads absent while the table entry lingers.
        StableTable.RUNTIME.free(carrier.id);
        check("seam-contains-freed-absent", !StableTable.RUNTIME.contains(carrier));
      } finally {
        try {
          StableTable.RUNTIME.free(carrier.id);
        } catch (IllegalStateException alreadyFreed) {
          // Expected when the stale leg above already freed the carrier.
        }
      }
    }
  }

  private static void arrayGuards() {
    ByteArray pinned = new ByteArray(32, true);
    pinned.pin();
    NativeSegment owner = (NativeSegment) pinned.mutableContents().owner;
    check("seam-array-owner-pinned", owner != null);
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try {
      owner.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
      // Restructure refuses with any cells present.
      expect("seam-resize-refuses", IllegalStateException.class, () -> pinned.resize(16));
      expect("seam-shrink-refuses", IllegalStateException.class, () -> pinned.shrink(16));
      ByteArray other = new ByteArray(32, true);
      expect("seam-copy-src-refuses", IllegalStateException.class,
          () -> ByteArray.copy(pinned, 0, other, 0, 4));
      expect("seam-copy-dst-refuses", IllegalStateException.class,
          () -> ByteArray.copy(other, 0, pinned, 0, 4));
      expect("seam-freeze-copy-refuses", IllegalStateException.class, () -> pinned.freezeCopy());
      // Raw writes: intersecting refuse, disjoint pass.
      expect("seam-write8-intersect-refuses", IllegalStateException.class,
          () -> pinned.writeInt8(10, (byte) 1));
      expect("seam-write64-intersect-refuses", IllegalStateException.class,
          () -> pinned.writeInt64(8, 1L));
      pinned.writeInt8(0, (byte) 7);
      check("seam-write8-disjoint-ok", pinned.readInt8(0) == (byte) 7);
      expect("seam-setrange-intersect-refuses", IllegalStateException.class,
          () -> pinned.setRange(12, 8, (byte) 0));
      pinned.setRange(0, 8, (byte) 3);
      check("seam-setrange-disjoint-ok", pinned.readInt8(0) == (byte) 3);
      pinned.setRange(0, 0, (byte) 0);
      check("seam-setrange-empty-ok", true);
      expect("seam-cas-intersect-refuses", IllegalStateException.class,
          () -> pinned.casWord(8, 0L, 1L));
      // Heap-only arrays carry no table: writes pass trivially.
      ByteArray heap = new ByteArray(32, false);
      heap.writeInt64(8, 0x1122334455667788L);
      check("seam-heap-write-ok", heap.readInt64(8) == 0x1122334455667788L);
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  public static void main(String[] args) {
    tableSeam();
    arrayGuards();
    System.out.println("stableptr-seam-checks " + checks);
  }
}
