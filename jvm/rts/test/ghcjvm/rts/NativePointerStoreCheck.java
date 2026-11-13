// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/** Focused tests for typed native Addr stores through the existing F-A2 helpers. */
public final class NativePointerStoreCheck {
  private NativePointerStoreCheck() {}
  private static int checks;

  private static void check(String name, boolean condition) {
    if (!condition) throw new AssertionError(name);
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

  @FunctionalInterface private interface Throwing { void run() throws Throwable; }

  /** This is deliberately first: the parent raw-store implementation fails here. */
  private static void typedNativeRoundtrip() {
    try (NativeSegment source = new NativeSegment(16);
         NativeSegment target = new NativeSegment(16)) {
      target.setLong(4, 0x1020304050607080L);
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, target.addr(4));
      Addr loaded = base.readAddrOff(0);
      check("native-store-registers-owner-and-offset",
          loaded.profile() == Addr.Profile.NATIVE && loaded.owner == target && loaded.token == 4);
      check("native-store-target-remains-readable", loaded.readInt64OffAt(0) == 0x1020304050607080L);
    }
  }

  private static void retargetAndPreserveCells() {
    try (NativeSegment source = new NativeSegment(32);
         NativeSegment first = new NativeSegment(16);
         NativeSegment second = new NativeSegment(16);
         NativeSegment third = new NativeSegment(16)) {
      first.setByte(2, (byte) 0x31);
      second.setByte(3, (byte) 0x42);
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, first.addr(2));
      Addr old = base.readAddrOff(0);
      OffAddrPointerOps.writeAddrOff(base, 1, second.addr(3));
      OffAddrPointerOps.writeAddrOffAt(base, 16, third.addr(16));
      check("two-native-cells-coexist", base.readAddrOff(1).owner == second
          && base.readAddrOff(1).token == 3);
      check("retarget-updates-cell", base.readAddrOff(0).owner == first);
      OffAddrPointerOps.writeAddrOff(base, 0, second.addr(0));
      check("retargeted-cell-loads-new-target", base.readAddrOff(0).owner == second
          && base.readAddrOff(0).token == 0);
      check("previously-returned-addr-retains-old-target", old.owner == first
          && old.token == 2 && old.readInt8Off(0) == (byte) 0x31);
      Addr end = OffAddrPointerOps.readAddrOffAt(base, 16);
      check("end-exact-target-transport", end.owner == third && end.token == 16);
      expect("end-exact-target-not-dereferenceable", IndexOutOfBoundsException.class,
          "", () -> end.readInt8Off(0));
    }
  }

  private static void nullPureAndRawWrites() {
    try (NativeSegment source = new NativeSegment(24);
         NativeSegment target = new NativeSegment(16)) {
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, target.addr(0));
      check("precondition-native-cell", base.readAddrOff(0).owner == target);
      OffAddrPointerOps.writeAddrOff(base, 0, Addr.nullAddr());
      check("null-clears-cell-record", source.pointerCells() == null
          || !source.pointerCells().cells().containsKey(0L));
      check("null-zero-rule", base.readAddrOff(0).eq(Addr.nullAddr()));
      OffAddrPointerOps.writeAddrOffAt(base, 8, Addr.pure(0x123456789abcdef0L));
      check("pure-token-bits-preserved", source.getLong(8) == 0x123456789abcdef0L);
      check("pure-does-not-register", source.pointerCells() == null
          || !source.pointerCells().cells().containsKey(8L));
      expect("pure-nonzero-stays-unregistered", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(1));
      OffAddrPointerOps.writeAddrOff(base, 2, target.addr(4));
      source.setLong(16, target.baseAddress() + 8);
      expect("raw-write-does-not-retarget", IllegalStateException.class,
          "stale or unregistered pointer word", () -> base.readAddrOff(2));
    }
    try (NativeSegment source = new NativeSegment(16);
         NativeSegment target = new NativeSegment(8)) {
      Addr base = source.addr(0);
      base.writeInt64Off(0, target.baseAddress());
      expect("raw-word-store-does-not-register", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(0));
      base.writeNativeBytes(8, new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
      expect("raw-copy-does-not-register", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(1));
      check("raw-store-and-copy-leave-table-absent", source.pointerCells() == null);
    }
  }

  private static void partialOverlapInvalidatesOnlyIntersectingCells() {
    try (NativeSegment source = new NativeSegment(32);
         NativeSegment oldTarget = new NativeSegment(8);
         NativeSegment newTarget = new NativeSegment(16);
         NativeSegment neighbor = new NativeSegment(8)) {
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, oldTarget.addr(1));
      OffAddrPointerOps.writeAddrOff(base, 2, neighbor.addr(2));
      OffAddrPointerOps.writeAddrOffAt(base, 4, newTarget.addr(5));
      Map<Long, NativeSegment.PointerCell> cells = source.pointerCells().cells();
      check("partial-overlap-removes-old-cell", !cells.containsKey(0L));
      check("partial-overlap-registers-new-cell", cells.containsKey(4L));
      check("partial-overlap-preserves-disjoint-record", cells.containsKey(16L));
      expect("old-overlapped-cell-stale-refuses", IllegalStateException.class,
          "unregistered pointer cell", () -> base.readAddrOff(0));
      check("unaligned-new-cell-loads", base.plus(4).readAddrOff(0).owner == newTarget
          && base.plus(4).readAddrOff(0).token == 5);
      check("disjoint-neighbor-still-loads", base.readAddrOff(2).owner == neighbor);
    }
  }

  private static void staleAndClosedNeighborsArePreserved() {
    try (NativeSegment source = new NativeSegment(32);
         NativeSegment replacement = new NativeSegment(8);
         NativeSegment staleTarget = new NativeSegment(8)) {
      NativeSegment closedTarget = new NativeSegment(8);
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, replacement.addr(0));
      OffAddrPointerOps.writeAddrOff(base, 1, staleTarget.addr(0));
      OffAddrPointerOps.writeAddrOff(base, 2, closedTarget.addr(0));
      NativeSegment.PointerCell staleCell = source.pointerCells().cells().get(8L);
      NativeSegment.PointerCell closedCell = source.pointerCells().cells().get(16L);
      source.setLong(8, staleTarget.baseAddress() + 1);
      closedTarget.close();
      OffAddrPointerOps.writeAddrOff(base, 0, staleTarget.addr(2));
      check("stale-neighbor-record-preserved-verbatim",
          source.pointerCells().cells().get(8L) == staleCell);
      check("closed-neighbor-record-preserved-verbatim",
          source.pointerCells().cells().get(16L) == closedCell);
      expect("stale-neighbor-remains-stale", IllegalStateException.class,
          "stale or unregistered pointer word", () -> base.readAddrOff(1));
      expect("closed-neighbor-remains-closed", IllegalStateException.class,
          "target closed", () -> base.readAddrOff(2));
    }
  }

  private static void failedOverwritePreservesExistingRegistration() {
    try (NativeSegment source = new NativeSegment(16);
         NativeSegment originalTarget = new NativeSegment(8);
         NativeSegment invalidTarget = new NativeSegment(8)) {
      Addr base = source.addr(0);
      OffAddrPointerOps.writeAddrOff(base, 0, originalTarget.addr(3));
      NativeSegment.PointerCellTable originalTable = source.pointerCells();
      long originalBytes = source.getLong(0);
      expect("invalid-target-overwrite-refuses", IndexOutOfBoundsException.class,
          "target offset out of span",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, invalidTarget.addr(9)));
      check("failed-overwrite-preserves-all-eight-bytes", source.getLong(0) == originalBytes);
      check("failed-overwrite-preserves-exact-table", source.pointerCells() == originalTable);
    }
  }

  private static void simultaneousDistinctStoresRetainBothCells() {
    for (int round = 0; round < 32; round++) {
      try (NativeSegment source = new NativeSegment(16);
           NativeSegment leftTarget = new NativeSegment(8);
           NativeSegment rightTarget = new NativeSegment(8)) {
        Addr base = source.addr(0);
        CountDownLatch ready = new CountDownLatch(2);
        CountDownLatch start = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(2);
        AtomicReference<Throwable> failure = new AtomicReference<>();
        Runnable left = storeWorker(base, 0, leftTarget.addr(2), ready, start, done, failure);
        Runnable right = storeWorker(base, 1, rightTarget.addr(4), ready, start, done, failure);
        Thread leftThread = new Thread(left, "native-pointer-store-left-" + round);
        Thread rightThread = new Thread(right, "native-pointer-store-right-" + round);
        leftThread.start();
        rightThread.start();
        boolean workersFinished = false;
        try {
          check("distinct-store-workers-ready-" + round, ready.await(5, TimeUnit.SECONDS));
          start.countDown();
          workersFinished = done.await(5, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
          Thread.currentThread().interrupt();
          throw new AssertionError("distinct-store-workers interrupted", e);
        } finally {
          start.countDown();
          if (!workersFinished) {
            leftThread.interrupt();
            rightThread.interrupt();
          }
          joinBounded(leftThread);
          joinBounded(rightThread);
        }
        check("distinct-store-workers-finished-" + round, workersFinished);
        if (failure.get() != null) {
          throw new AssertionError("distinct-store worker failed", failure.get());
        }
        Addr leftLoaded = base.readAddrOff(0);
        Addr rightLoaded = base.readAddrOff(1);
        check("simultaneous-distinct-store-left-cell-retained-" + round,
            leftLoaded.owner == leftTarget && leftLoaded.token == 2);
        check("simultaneous-distinct-store-right-cell-retained-" + round,
            rightLoaded.owner == rightTarget && rightLoaded.token == 4);
      }
    }
  }

  private static Runnable storeWorker(Addr base, long index, Addr value,
      CountDownLatch ready, CountDownLatch start, CountDownLatch done,
      AtomicReference<Throwable> failure) {
    return () -> {
      ready.countDown();
      try {
        if (!start.await(5, TimeUnit.SECONDS)) {
          throw new AssertionError("distinct-store start timed out");
        }
        OffAddrPointerOps.writeAddrOff(base, index, value);
      } catch (Throwable e) {
        failure.compareAndSet(null, e);
      } finally {
        done.countDown();
      }
    };
  }

  private static void joinBounded(Thread worker) {
    try {
      worker.join(1_000);
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      throw new AssertionError("distinct-store worker join interrupted", e);
    }
    if (worker.isAlive()) {
      throw new AssertionError("distinct-store worker leaked: " + worker.getName());
    }
  }

  private static void refusesBeforeMutation() {
    try (NativeSegment source = new NativeSegment(24);
         NativeSegment target = new NativeSegment(8)) {
      Addr base = source.addr(0);
      source.setLong(0, 0x1122334455667788L);
      long before = source.getLong(0);
      expect("negative-byte-offset", IndexOutOfBoundsException.class, "out of span",
          () -> OffAddrPointerOps.writeAddrOffAt(base, -1, target.addr(0)));
      expect("short-destination-span", IndexOutOfBoundsException.class, "out of span",
          () -> OffAddrPointerOps.writeAddrOffAt(source.addr(17), 0, target.addr(0)));
      expect("element-scale-overflow", IndexOutOfBoundsException.class, "index*width overflow",
          () -> OffAddrPointerOps.writeAddrOff(base, Long.MAX_VALUE, target.addr(0)));
      expect("destination-add-overflow", IndexOutOfBoundsException.class, "addr+offset overflow",
          () -> OffAddrPointerOps.writeAddrOffAt(Addr.nativeAddr(source, Long.MAX_VALUE), 1,
              target.addr(0)));
      expect("target-out-of-span", IndexOutOfBoundsException.class, "target offset out of span",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, target.addr(9)));
      NativeSegment closed = new NativeSegment(8);
      Addr closedValue = closed.addr(0);
      closed.close();
      expect("closed-target", IllegalStateException.class, "closed or missing",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, closedValue));
      expect("static-target", IllegalStateException.class, "STATIC target",
          () -> OffAddrPointerOps.writeAddrOff(base, 0, Addr.staticBytes(new byte[] {1})));
      check("failed-target-and-span-checks-preserve-bytes", source.getLong(0) == before);
      check("failed-target-and-span-checks-do-not-publish", source.pointerCells() == null);
      expect("pure-destination", IllegalStateException.class, "requires a NATIVE destination",
          () -> OffAddrPointerOps.writeAddrOff(Addr.pure(5), 0, target.addr(0)));
      expect("static-destination", IllegalStateException.class, "static Addr",
          () -> OffAddrPointerOps.writeAddrOff(Addr.staticBytes(new byte[] {0}), 0,
              target.addr(0)));
    }

    // This view owns an automatic arena; NativeSegment.close deliberately refuses it.
    NativeSegment readonly =
        NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    byte first = readonly.getByte(0);
    expect("readonly-destination", IllegalStateException.class, "read-only",
        () -> OffAddrPointerOps.writeAddrOff(readonly.addr(0), 0, Addr.pure(9)));
    check("readonly-destination-unchanged", readonly.getByte(0) == first);

    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try {
      try (NativeSegment lifted = new NativeSegment(16);
           NativeSegment target = new NativeSegment(8)) {
        lifted.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
        lifted.setLong(0, 0x1122334455667788L);
        long before = lifted.getLong(0);
        expect("partial-lifted-overlap", IllegalStateException.class, "lifted cell",
            () -> OffAddrPointerOps.writeAddrOffAt(lifted.addr(0), 4, target.addr(0)));
        check("lifted-overlap-preserves-bytes", lifted.getLong(0) == before);
        check("lifted-overlap-does-not-publish", lifted.pointerCells() == null);
      }
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }

    NativeSegment closedSource = new NativeSegment(8);
    Addr closedBase = closedSource.addr(0);
    closedSource.close();
    expect("closed-source", IllegalStateException.class, "closed source owner",
        () -> OffAddrPointerOps.writeAddrOff(closedBase, 0, Addr.nullAddr()));
  }

  public static void main(String[] args) {
    typedNativeRoundtrip();
    retargetAndPreserveCells();
    nullPureAndRawWrites();
    partialOverlapInvalidatesOnlyIntersectingCells();
    staleAndClosedNeighborsArePreserved();
    failedOverwritePreservesExistingRegistration();
    simultaneousDistinctStoresRetainBothCells();
    refusesBeforeMutation();
    System.out.println("NativePointerStoreCheck: " + checks + " checks");
  }
}
