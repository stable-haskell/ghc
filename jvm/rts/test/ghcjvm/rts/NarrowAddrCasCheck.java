// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/** Focused witness, width, lane, and refusal checks for new Addr CAS helpers. */
public final class NarrowAddrCasCheck {
  private static int checks;

  private NarrowAddrCasCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) throw new AssertionError(name);
    checks++;
  }

  private static void refuses(String name, Runnable action, Class<? extends Throwable> type) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) throw new AssertionError(name, failure);
      checks++;
    }
  }

  private static void cas32() {
    try (NativeSegment segment = new NativeSegment(8)) {
      var memory = segment.segment();
      memory.set(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0, 0x92345678);
      memory.set(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 4, 0x11223344);
      Addr addr = segment.addr(0);
      long old = NarrowAddrCasOps.casWord32(addr, 0x1_92345678L, 0x1_FEDCBA98L);
      check("word32-inputs-truncate-and-witness-zero-extends",
          old == 0x92345678L);
      check("word32-success-store-low32", Integer.toUnsignedLong(
          memory.get(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0))
          == 0xFEDCBA98L);
      check("word32-adjacent-lane-untouched",
          memory.get(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 4)
              == 0x11223344);
      long lost = NarrowAddrCasOps.casWord32(addr, 0xAABBCCDDL, 0x01020304L);
      check("word32-loss-returns-witness", lost == 0xFEDCBA98L);
      check("word32-loss-does-not-store",
          Integer.toUnsignedLong(memory.get(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0))
              == 0xFEDCBA98L);
      NarrowAddrCasOps.casWord32(addr, 0xFEDCBA98L, 0x80000000L);
      check("word32-msb-pattern", NarrowAddrCasOps.casWord32(addr, 0x80000000L, 0xFFFFFFFFL)
          == 0x80000000L);
      check("word32-all-ones-zero-extended",
          NarrowAddrCasOps.casWord32(addr, 0, 1) == 0xFFFFFFFFL);
    }
  }

  private static void cas64() {
    try (NativeSegment segment = new NativeSegment(16)) {
      Addr addr = segment.addr(0);
      segment.segment().set(ValueLayout.JAVA_LONG, 0, 0x1122334455667788L);
      segment.segment().set(ValueLayout.JAVA_LONG, 8, 0x8877665544332211L);
      check("word64-win-witness", NarrowAddrCasOps.casWord64(addr,
          0x1122334455667788L, 0x8000000000000000L) == 0x1122334455667788L);
      check("word64-win-store", segment.segment().get(ValueLayout.JAVA_LONG, 0)
          == 0x8000000000000000L);
      check("word64-adjacent-lane-untouched", segment.segment().get(ValueLayout.JAVA_LONG, 8)
          == 0x8877665544332211L);
      check("word64-loss-witness", NarrowAddrCasOps.casWord64(addr, 1, 2)
          == 0x8000000000000000L);
    }
  }

  private static void cas32Contention() throws InterruptedException {
    final int incrementsPerThread = 500;
    final int expectedFinal = incrementsPerThread * 2;
    try (NativeSegment segment = new NativeSegment(4)) {
      Addr addr = segment.addr(0);
      check("word32-smallest-owner-success", NarrowAddrCasOps.casWord32(addr, 0, 1) == 0);
      // Restore with one CAS so the concurrent sequence starts from a known value.
      check("word32-smallest-owner-reset", NarrowAddrCasOps.casWord32(addr, 1, 0) == 1);
      CountDownLatch ready = new CountDownLatch(2);
      CountDownLatch start = new CountDownLatch(1);
      AtomicInteger successes = new AtomicInteger();
      AtomicReference<Throwable> failure = new AtomicReference<>();
      Runnable worker = () -> {
        ready.countDown();
        try {
          if (!start.await(2, java.util.concurrent.TimeUnit.SECONDS)) {
            throw new AssertionError("contention start timed out");
          }
          int completed = 0;
          int attempts = 0;
          int expected = 0;
          while (completed < incrementsPerThread && attempts < 100_000) {
            if (Thread.currentThread().isInterrupted()) {
              throw new InterruptedException("CAS worker interrupted");
            }
            attempts++;
            long witness = NarrowAddrCasOps.casWord32(addr, expected, expected + 1L);
            if ((int) witness == expected) {
              // Success is established by the returned old witness, never a post-read.
              completed++;
              successes.incrementAndGet();
              expected++;
            } else {
              // The failed single CX returns the live witness, which seeds the next attempt.
              expected = (int) witness;
            }
          }
          if (completed != incrementsPerThread) {
            throw new AssertionError("bounded attempts exhausted at " + completed);
          }
        } catch (Throwable thrown) {
          failure.compareAndSet(null, thrown);
        }
      };
      Thread first = new Thread(worker, "narrow-cas32-1");
      Thread second = new Thread(worker, "narrow-cas32-2");
      first.setDaemon(true);
      second.setDaemon(true);
      first.start();
      second.start();
      try {
        if (!ready.await(2, java.util.concurrent.TimeUnit.SECONDS)) {
          if (!stopWorkers(first, second, start)) {
            throw new AssertionError("CAS workers did not stop after readiness timeout");
          }
          throw new AssertionError("workers did not become ready");
        }
        start.countDown();
        first.join(5_000);
        second.join(5_000);
        if (first.isAlive() || second.isAlive()) {
          if (!stopWorkers(first, second, start)) {
            throw new AssertionError("CAS workers exceeded bounded join and failed cleanup");
          }
          throw new AssertionError("CAS workers exceeded bounded join");
        }
      } catch (InterruptedException interrupted) {
        if (!stopWorkers(first, second, start)) {
          interrupted.addSuppressed(new AssertionError("interrupted CAS workers failed cleanup"));
        }
        Thread.currentThread().interrupt();
        throw interrupted;
      }
      if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
      check("word32-contention-exact-successes", successes.get() == expectedFinal);
      check("word32-contention-final-value", Integer.toUnsignedLong(
          segment.segment().get(ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()), 0))
          == expectedFinal);
    }
  }

  private static boolean stopWorkers(Thread first, Thread second, CountDownLatch start)
      throws InterruptedException {
    start.countDown();
    first.interrupt();
    second.interrupt();
    first.join(1_000);
    second.join(1_000);
    return !first.isAlive() && !second.isAlive();
  }

  private static void refusals() {
    refuses("pure", () -> NarrowAddrCasOps.casWord32(Addr.pure(0), 0, 1),
        IllegalStateException.class);
    refuses("pure-word64", () -> NarrowAddrCasOps.casWord64(Addr.pure(0), 0, 1),
        IllegalStateException.class);
    refuses("static", () -> NarrowAddrCasOps.casWord32(Addr.staticBytes(new byte[8]), 0, 1),
        IllegalStateException.class);
    refuses("static-word64", () -> NarrowAddrCasOps.casWord64(Addr.staticBytes(new byte[8]), 0, 1),
        IllegalStateException.class);
    refuses("null", () -> NarrowAddrCasOps.casWord32(null, 0, 1), IllegalStateException.class);
    refuses("null-word64", () -> NarrowAddrCasOps.casWord64(null, 0, 1), IllegalStateException.class);
    try (NativeSegment segment = new NativeSegment(8)) {
      refuses("short-span", () -> NarrowAddrCasOps.casWord32(segment.addr(5), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("short-span-word64", () -> NarrowAddrCasOps.casWord64(segment.addr(4), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("negative-token", () -> NarrowAddrCasOps.casWord32(segment.addr(-1), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("negative-token-word64", () -> NarrowAddrCasOps.casWord64(segment.addr(-1), 0, 1),
          IndexOutOfBoundsException.class);
    }
    NativeSegment closed = new NativeSegment(8);
    Addr oldAddress = closed.addr(0);
    closed.close();
    refuses("closed", () -> NarrowAddrCasOps.casWord32(oldAddress, 0, 1),
        IllegalStateException.class);
    refuses("closed-word64", () -> NarrowAddrCasOps.casWord64(oldAddress, 0, 1),
        IllegalStateException.class);
    NativeSegment readOnly = NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("readonly", () -> NarrowAddrCasOps.casWord32(readOnly.addr(0), 0, 1),
        IllegalStateException.class);
    refuses("readonly-word64", () -> NarrowAddrCasOps.casWord64(readOnly.addr(0), 0, 1),
        IllegalStateException.class);
    // A one-byte view offset forces absolute misalignment while its token is 4-aligned.
    ByteBuffer direct = ByteBuffer.allocateDirect(16);
    direct.position(1);
    NativeSegment misaligned = NativeSegment.borrowPinnedBuffer(direct.slice());
    try {
      if ((misaligned.baseAddress() & 3) == 0) {
        throw new AssertionError("test fixture did not produce an unaligned absolute base");
      }
      refuses("absolute-alignment", () -> NarrowAddrCasOps.casWord32(misaligned.addr(0), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("absolute-alignment-word64",
          () -> NarrowAddrCasOps.casWord64(misaligned.addr(0), 0, 1),
          IndexOutOfBoundsException.class);
    } finally {
      check("borrowed-owner-close-refused", closeRefused(misaligned));
    }
  }

  private static void liftedCellIntersections() {
    liftedCellCas32("word32-lifted-exact", 8);
    liftedCellCas32("word32-lifted-partial", 11);
    liftedCellCas32EndAdjacent();
    liftedCellCas64("word64-lifted-exact", 8);
    liftedCellCas64("word64-lifted-partial", 15);
    liftedCellCas64EndAdjacent();
  }

  private static void liftedCellCas32(String name, long cellAt) {
    try (NativeSegment segment = new NativeSegment(32)) {
      var memory = segment.segment();
      var layout = ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder());
      memory.set(layout, 8, 0x12345678);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(cellAt, new NativeSegment.StablePtrCell(carrier))));
        refuses(name, () -> NarrowAddrCasOps.casWord32(segment.addr(8),
            0x12345678L, 0x76543210L), IllegalStateException.class);
        check(name + "-raw-bytes-unchanged", memory.get(layout, 8) == 0x12345678);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedCellCas32EndAdjacent() {
    try (NativeSegment segment = new NativeSegment(16)) {
      var memory = segment.segment();
      var layout = ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder());
      memory.set(layout, 8, 0x12345678);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
        check("word32-lifted-end-adjacent-witness",
            NarrowAddrCasOps.casWord32(segment.addr(8), 0x12345678L, 0x76543210L)
                == 0x12345678L);
        check("word32-lifted-end-adjacent-store", memory.get(layout, 8) == 0x76543210);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedCellCas64(String name, long cellAt) {
    try (NativeSegment segment = new NativeSegment(32)) {
      var memory = segment.segment();
      memory.set(ValueLayout.JAVA_LONG, 8, 0x123456789abcdef0L);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(cellAt, new NativeSegment.StablePtrCell(carrier))));
        refuses(name, () -> NarrowAddrCasOps.casWord64(segment.addr(8),
            0x123456789abcdef0L, 0x0fedcba987654321L), IllegalStateException.class);
        check(name + "-raw-bytes-unchanged",
            memory.get(ValueLayout.JAVA_LONG, 8) == 0x123456789abcdef0L);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedCellCas64EndAdjacent() {
    try (NativeSegment segment = new NativeSegment(24)) {
      var memory = segment.segment();
      memory.set(ValueLayout.JAVA_LONG, 8, 0x123456789abcdef0L);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
        check("word64-lifted-end-adjacent-witness",
            NarrowAddrCasOps.casWord64(segment.addr(8),
                0x123456789abcdef0L, 0x0fedcba987654321L) == 0x123456789abcdef0L);
        check("word64-lifted-end-adjacent-store",
            memory.get(ValueLayout.JAVA_LONG, 8) == 0x0fedcba987654321L);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static boolean closeRefused(NativeSegment segment) {
    try {
      segment.close();
      return false;
    } catch (IllegalStateException expected) {
      return true;
    }
  }

  public static void main(String[] args) throws InterruptedException {
    cas32();
    cas64();
    cas32Contention();
    refusals();
    liftedCellIntersections();
    System.out.println("narrowaddrcas-checks " + checks);
  }
}
