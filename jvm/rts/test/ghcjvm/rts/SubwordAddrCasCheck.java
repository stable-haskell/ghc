// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused witness, masking, lane-isolation, contention, and refusal checks
 * for the 8/16-bit Addr CAS helpers.
 */
public final class SubwordAddrCasCheck {
  private static int checks;

  private SubwordAddrCasCheck() {}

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

  private static void refusesMsg(
      String name, Runnable action, Class<? extends Throwable> type, String fragment) {
    try {
      action.run();
      throw new AssertionError(name + " admitted");
    } catch (Throwable failure) {
      if (!type.isInstance(failure)
          || failure.getMessage() == null
          || !failure.getMessage().contains(fragment)) {
        throw new AssertionError(name, failure);
      }
      checks++;
    }
  }

  private static void cas8() {
    try (NativeSegment segment = new NativeSegment(8)) {
      var memory = segment.segment();
      var layout = ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder());
      memory.set(layout, 0, 0xAAAAAAAA);
      memory.set(layout, 4, 0xAAAAAAAA);
      // Every cover position in both covers: win, isolation, loss.
      for (int token = 0; token < 8; token++) {
        Addr addr = segment.addr(token);
        byte update = (byte) (0x10 + token);
        long witness = SubwordAddrCasOps.casWord8(addr, 0xAAL, update);
        check("word8-win-witness-" + token, witness == 0xAAL);
        check("word8-win-store-" + token, segment.getByte(token) == update);
        for (int j = 0; j < 8; j++) {
          byte want = j < token ? (byte) (0x10 + j) : j == token ? update : (byte) 0xAA;
          if (segment.getByte(j) != want) {
            throw new AssertionError("word8-isolation-" + token + "-at-" + j);
          }
        }
        checks++;
        long lost = SubwordAddrCasOps.casWord8(addr, 0x00L, 0xFFL);
        check("word8-loss-witness-" + token, lost == (update & 0xFF));
        check("word8-loss-no-store-" + token, segment.getByte(token) == update);
      }
      // Truncation: only the low 8 bits of the inputs select the lane value.
      segment.setByte(0, (byte) 0x12);
      Addr zero = segment.addr(0);
      check("word8-inputs-truncate",
          SubwordAddrCasOps.casWord8(zero, 0x1_12L, 0x1_34L) == 0x12L);
      check("word8-truncated-store", segment.getByte(0) == (byte) 0x34);
      // Zero extension: the Word8# witness widens unsigned to long.
      segment.setByte(3, (byte) 0x80);
      Addr three = segment.addr(3);
      check("word8-msb-witness",
          SubwordAddrCasOps.casWord8(three, 0x80L, 0xFFL) == 0x80L);
      check("word8-ones-zero-extended",
          SubwordAddrCasOps.casWord8(three, 0xFFL, 0x00L) == 0xFFL);
      check("word8-ones-store", segment.getByte(3) == (byte) 0x00);
    }
  }

  private static void cas16() {
    try (NativeSegment segment = new NativeSegment(8)) {
      for (int token = 0; token < 8; token += 2) {
        segment.setShort(token, (short) 0xAAAA);
      }
      // Every 16-bit lane (both parities, both covers): win, isolation, loss.
      for (int token = 0; token < 8; token += 2) {
        Addr addr = segment.addr(token);
        short update = (short) (0x1000 + token);
        long witness = SubwordAddrCasOps.casWord16(addr, 0xAAAAL, update);
        check("word16-win-witness-" + token, witness == 0xAAAAL);
        check("word16-win-store-" + token, segment.getShort(token) == update);
        for (int j = 0; j < 8; j += 2) {
          short want = j < token ? (short) (0x1000 + j) : j == token ? update : (short) 0xAAAA;
          if (segment.getShort(j) != want) {
            throw new AssertionError("word16-isolation-" + token + "-at-" + j);
          }
        }
        checks++;
        long lost = SubwordAddrCasOps.casWord16(addr, 0x0000L, 0x1234L);
        check("word16-loss-witness-" + token, lost == (update & 0xFFFF));
        check("word16-loss-no-store-" + token, segment.getShort(token) == update);
      }
      segment.setShort(0, (short) 0x1234);
      Addr zero = segment.addr(0);
      check("word16-inputs-truncate",
          SubwordAddrCasOps.casWord16(zero, 0x1_1234L, 0x1_5678L) == 0x1234L);
      check("word16-truncated-store", segment.getShort(0) == (short) 0x5678);
      segment.setShort(6, (short) 0x8000);
      Addr six = segment.addr(6);
      check("word16-msb-witness",
          SubwordAddrCasOps.casWord16(six, 0x8000L, 0xFFFFL) == 0x8000L);
      check("word16-ones-zero-extended",
          SubwordAddrCasOps.casWord16(six, 0xFFFFL, 0x0000L) == 0xFFFFL);
      check("word16-ones-store", segment.getShort(6) == (short) 0x0000);
    }
  }

  private static void cas8Contention() throws InterruptedException {
    final int incrementsPerThread = 250;
    final int expectedFinal = incrementsPerThread * 2;
    try (NativeSegment segment = new NativeSegment(4)) {
      Addr addr = segment.addr(0);
      check("word8-smallest-owner-success", SubwordAddrCasOps.casWord8(addr, 0, 1) == 0);
      check("word8-smallest-owner-reset", SubwordAddrCasOps.casWord8(addr, 1, 0) == 1);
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
            long witness = SubwordAddrCasOps.casWord8(addr, expected, (expected + 1) & 0xFF);
            if ((int) witness == expected) {
              completed++;
              successes.incrementAndGet();
              expected = (expected + 1) & 0xFF;
            } else {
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
      runPair(worker, ready, start);
      if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
      check("word8-contention-exact-successes", successes.get() == expectedFinal);
      check("word8-contention-final-value",
          segment.getByte(0) == (byte) (expectedFinal & 0xFF));
    }
  }

  private static void cas16Contention() throws InterruptedException {
    final int incrementsPerThread = 250;
    final int expectedFinal = incrementsPerThread * 2;
    try (NativeSegment segment = new NativeSegment(4)) {
      Addr addr = segment.addr(0);
      segment.setShort(0, (short) 0);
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
            long witness = SubwordAddrCasOps.casWord16(addr, expected, (expected + 1) & 0xFFFF);
            if ((int) witness == expected) {
              completed++;
              successes.incrementAndGet();
              expected = (expected + 1) & 0xFFFF;
            } else {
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
      runPair(worker, ready, start);
      if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
      check("word16-contention-exact-successes", successes.get() == expectedFinal);
      check("word16-contention-final-value", segment.getShort(0) == (short) expectedFinal);
    }
  }

  private static void runPair(Runnable worker, CountDownLatch ready, CountDownLatch start)
      throws InterruptedException {
    Thread first = new Thread(worker, "subword-cas-1");
    Thread second = new Thread(worker, "subword-cas-2");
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
    refuses("pure", () -> SubwordAddrCasOps.casWord8(Addr.pure(0), 0, 1),
        IllegalStateException.class);
    refuses("pure-word16", () -> SubwordAddrCasOps.casWord16(Addr.pure(0), 0, 1),
        IllegalStateException.class);
    refuses("static", () -> SubwordAddrCasOps.casWord8(Addr.staticBytes(new byte[8]), 0, 1),
        IllegalStateException.class);
    refuses("static-word16", () -> SubwordAddrCasOps.casWord16(Addr.staticBytes(new byte[8]), 0, 1),
        IllegalStateException.class);
    refuses("null", () -> SubwordAddrCasOps.casWord8(null, 0, 1), IllegalStateException.class);
    refuses("null-word16", () -> SubwordAddrCasOps.casWord16(null, 0, 1), IllegalStateException.class);
    try (NativeSegment segment = new NativeSegment(8)) {
      refuses("short-span", () -> SubwordAddrCasOps.casWord8(segment.addr(8), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("short-span-word16", () -> SubwordAddrCasOps.casWord16(segment.addr(7), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("negative-token", () -> SubwordAddrCasOps.casWord8(segment.addr(-1), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("negative-token-word16", () -> SubwordAddrCasOps.casWord16(segment.addr(-1), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("odd-token-word16", () -> SubwordAddrCasOps.casWord16(segment.addr(1), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("odd-token-word16-high", () -> SubwordAddrCasOps.casWord16(segment.addr(5), 0, 1),
          IndexOutOfBoundsException.class);
    }
    NativeSegment closed = new NativeSegment(8);
    Addr oldAddress = closed.addr(0);
    closed.close();
    refuses("closed", () -> SubwordAddrCasOps.casWord8(oldAddress, 0, 1),
        IllegalStateException.class);
    refuses("closed-word16", () -> SubwordAddrCasOps.casWord16(oldAddress, 0, 1),
        IllegalStateException.class);
    NativeSegment readOnly = NativeSegment.readOnlyCString(new byte[] {1, 2, 3, 4, 5, 6, 7, 8});
    refuses("readonly", () -> SubwordAddrCasOps.casWord8(readOnly.addr(0), 0, 1),
        IllegalStateException.class);
    refuses("readonly-word16", () -> SubwordAddrCasOps.casWord16(readOnly.addr(0), 0, 1),
        IllegalStateException.class);
    // Envelope tails (Goal 0024 narrow-Addr gate): valid in-span lanes whose
    // cover reaches into the padded envelope are positive acceptance, never
    // malformed-input refusals. Each row pins witness, store, and neighbor
    // preservation; padding preservation is pinned by NativeAtomicStorageGateCheck.
    try (NativeSegment tail5 = new NativeSegment(5)) {
      tail5.setByte(4, (byte) 0xA5);
      tail5.setByte(3, (byte) 0x5A);
      check("tail-8-witness", SubwordAddrCasOps.casWord8(tail5.addr(4), 0xA5L, 0x3CL) == 0xA5L);
      check("tail-8-store", tail5.getByte(4) == (byte) 0x3C);
      check("tail-8-neighbor", tail5.getByte(3) == (byte) 0x5A);
      check("tail-8-loss", SubwordAddrCasOps.casWord8(tail5.addr(4), 0x00L, 0xFFL) == 0x3CL);
      check("tail-8-loss-no-store", tail5.getByte(4) == (byte) 0x3C);
      check("tail5-cover-lane-works", SubwordAddrCasOps.casWord8(tail5.addr(0), 0, 1) == 0);
    }
    try (NativeSegment tail6 = new NativeSegment(6)) {
      tail6.setShort(4, (short) 0xA5A5);
      tail6.setShort(2, (short) 0x5A5A);
      check("tail-16-witness",
          SubwordAddrCasOps.casWord16(tail6.addr(4), 0xA5A5L, 0x3C3CL) == 0xA5A5L);
      check("tail-16-store", tail6.getShort(4) == (short) 0x3C3C);
      check("tail-16-neighbor", tail6.getShort(2) == (short) 0x5A5A);
      check("tail-16-loss",
          SubwordAddrCasOps.casWord16(tail6.addr(4), 0x0000L, 0x1234L) == 0x3C3CL);
      check("tail-16-loss-no-store", tail6.getShort(4) == (short) 0x3C3C);
    }
    try (NativeSegment tiny1 = new NativeSegment(1)) {
      tiny1.setByte(0, (byte) 0xA5);
      check("tiny-8-witness", SubwordAddrCasOps.casWord8(tiny1.addr(0), 0xA5L, 0x3CL) == 0xA5L);
      check("tiny-8-store", tiny1.getByte(0) == (byte) 0x3C);
      check("tiny-8-loss", SubwordAddrCasOps.casWord8(tiny1.addr(0), 0x00L, 0xFFL) == 0x3CL);
      check("tiny-8-loss-no-store", tiny1.getByte(0) == (byte) 0x3C);
    }
    try (NativeSegment tiny2 = new NativeSegment(2)) {
      tiny2.setByte(1, (byte) 0xA5);
      tiny2.setByte(0, (byte) 0x5A);
      check("tiny-8-high-witness",
          SubwordAddrCasOps.casWord8(tiny2.addr(1), 0xA5L, 0x3CL) == 0xA5L);
      check("tiny-8-high-store", tiny2.getByte(1) == (byte) 0x3C);
      check("tiny-8-high-neighbor", tiny2.getByte(0) == (byte) 0x5A);
    }
    // A one-byte view offset forces absolute misalignment while its token is 4-aligned.
    ByteBuffer direct = ByteBuffer.allocateDirect(16);
    direct.position(1);
    NativeSegment misaligned = NativeSegment.borrowPinnedBuffer(direct.slice());
    try {
      if ((misaligned.baseAddress() & 3) == 0) {
        throw new AssertionError("test fixture did not produce an unaligned absolute base");
      }
      refuses("absolute-alignment", () -> SubwordAddrCasOps.casWord8(misaligned.addr(0), 0, 1),
          IndexOutOfBoundsException.class);
      refuses("absolute-alignment-word16",
          () -> SubwordAddrCasOps.casWord16(misaligned.addr(0), 0, 1),
          IndexOutOfBoundsException.class);
    } finally {
      check("borrowed-owner-close-refused", closeRefused(misaligned));
    }
  }

  private static void liftedCellIntersections() {
    liftedCellCas8("word8-lifted-exact", 8);
    liftedCellCas8("word8-lifted-cover-conservative", 9);
    liftedCellCas8EndAdjacent();
    liftedCellCas16("word16-lifted-exact", 8);
    liftedCellCas16("word16-lifted-in-lane", 9);
    liftedCellCas16("word16-lifted-cover-conservative", 10);
    liftedCellCas16EndAdjacent();
  }

  private static void liftedCellCas8(String name, long cellAt) {
    try (NativeSegment segment = new NativeSegment(32)) {
      segment.setByte(8, (byte) 0x12);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(cellAt, new NativeSegment.StablePtrCell(carrier))));
        refuses(name, () -> SubwordAddrCasOps.casWord8(segment.addr(8), 0x12L, 0x34L),
            IllegalStateException.class);
        check(name + "-raw-bytes-unchanged", segment.getByte(8) == (byte) 0x12);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedCellCas8EndAdjacent() {
    try (NativeSegment segment = new NativeSegment(32)) {
      segment.setByte(8, (byte) 0x12);
      StableTable.StablePtr before = StableTable.RUNTIME.mkPtr(new Object());
      StableTable.StablePtr after = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(before),
                12L, new NativeSegment.StablePtrCell(after))));
        check("word8-lifted-end-adjacent-witness",
            SubwordAddrCasOps.casWord8(segment.addr(8), 0x12L, 0x34L) == 0x12L);
        check("word8-lifted-end-adjacent-store", segment.getByte(8) == (byte) 0x34);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(before.id);
        StableTable.RUNTIME.free(after.id);
      }
    }
  }

  private static void liftedCellCas16(String name, long cellAt) {
    try (NativeSegment segment = new NativeSegment(32)) {
      segment.setShort(8, (short) 0x1234);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(cellAt, new NativeSegment.StablePtrCell(carrier))));
        refuses(name, () -> SubwordAddrCasOps.casWord16(segment.addr(8), 0x1234L, 0x5678L),
            IllegalStateException.class);
        check(name + "-raw-bytes-unchanged", segment.getShort(8) == (short) 0x1234);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
  }

  private static void liftedCellCas16EndAdjacent() {
    try (NativeSegment segment = new NativeSegment(32)) {
      segment.setShort(8, (short) 0x1234);
      StableTable.StablePtr before = StableTable.RUNTIME.mkPtr(new Object());
      StableTable.StablePtr after = StableTable.RUNTIME.mkPtr(new Object());
      try {
        segment.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(0L, new NativeSegment.StablePtrCell(before),
                12L, new NativeSegment.StablePtrCell(after))));
        check("word16-lifted-end-adjacent-witness",
            SubwordAddrCasOps.casWord16(segment.addr(8), 0x1234L, 0x5678L) == 0x1234L);
        check("word16-lifted-end-adjacent-store", segment.getShort(8) == (short) 0x5678);
      } finally {
        segment.setLiftedCells(null);
        StableTable.RUNTIME.free(before.id);
        StableTable.RUNTIME.free(after.id);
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
    cas8();
    cas16();
    cas8Contention();
    cas16Contention();
    refusals();
    liftedCellIntersections();
    System.out.println("subwordaddrcas-checks " + checks);
  }
}
