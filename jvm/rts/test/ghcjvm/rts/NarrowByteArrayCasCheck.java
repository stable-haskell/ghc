// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused witness, masking, lane-isolation, contention, and refusal checks
 * for the 8/16-bit ByteArray CAS helpers, over heap and pinned arrays.
 */
public final class NarrowByteArrayCasCheck {
  private static int checks;

  private NarrowByteArrayCasCheck() {}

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

  private static ByteArray fresh(boolean pinned, int cap) {
    return pinned ? ByteArrayOps.newPinnedByteArray(cap) : ByteArrayOps.newByteArray(cap);
  }

  private static void cas8(boolean pinned) {
    String tag = pinned ? "pinned" : "heap";
    ByteArray array = fresh(pinned, 8);
    for (int i = 0; i < 8; i++) {
      array.writeInt8(i, (byte) 0xAA);
    }
    // Every cover position: win, neighbor isolation, loss leaves the lane.
    for (int idx = 0; idx < 8; idx++) {
      byte update = (byte) (0x50 + idx);
      long witness = NarrowByteArrayCasOps.casInt8(array, idx, 0xAA, update);
      check("int8-" + tag + "-win-witness-" + idx, witness == (byte) 0xAA);
      check("int8-" + tag + "-win-store-" + idx, array.readInt8(idx) == update);
      for (int j = 0; j < 8; j++) {
        byte want = j < idx ? (byte) (0x50 + j) : j == idx ? update : (byte) 0xAA;
        if (array.readInt8(j) != want) {
          throw new AssertionError("int8-" + tag + "-isolation-" + idx + "-at-" + j);
        }
      }
      checks++;
      long lost = NarrowByteArrayCasOps.casInt8(array, idx, 0x00, 0xFF);
      check("int8-" + tag + "-loss-witness-" + idx, lost == update);
      check("int8-" + tag + "-loss-no-store-" + idx, array.readInt8(idx) == update);
    }
    // Truncation: only the low 8 bits of the inputs select the lane value.
    array.writeInt8(0, (byte) 0x12);
    check("int8-" + tag + "-inputs-truncate",
        NarrowByteArrayCasOps.casInt8(array, 0, 0x1_12L, 0x1_34L) == 0x12);
    check("int8-" + tag + "-truncated-store", array.readInt8(0) == (byte) 0x34);
    // Sign extension: the Int8# witness widens to long.
    array.writeInt8(3, (byte) 0x80);
    check("int8-" + tag + "-msb-witness",
        NarrowByteArrayCasOps.casInt8(array, 3, 0x80L, 0xFFL) == (byte) 0x80);
    check("int8-" + tag + "-ones-witness",
        NarrowByteArrayCasOps.casInt8(array, 3, 0xFFL, 0x00L) == -1L);
    check("int8-" + tag + "-ones-store", array.readInt8(3) == (byte) 0x00);
  }

  private static void cas16(boolean pinned) {
    String tag = pinned ? "pinned" : "heap";
    ByteArray array = fresh(pinned, 8);
    for (int idx = 0; idx < 4; idx++) {
      array.writeInt16(idx * 2, (short) 0xAAAA);
    }
    // Every 16-bit lane (both parities, both covers): win, isolation, loss.
    for (int idx = 0; idx < 4; idx++) {
      short update = (short) (0x5000 + idx);
      long witness = NarrowByteArrayCasOps.casInt16(array, idx, 0xAAAAL, update);
      check("int16-" + tag + "-win-witness-" + idx, witness == (short) 0xAAAA);
      check("int16-" + tag + "-win-store-" + idx, array.readInt16(idx * 2) == update);
      for (int j = 0; j < 4; j++) {
        short want = j < idx ? (short) (0x5000 + j) : j == idx ? update : (short) 0xAAAA;
        if (array.readInt16(j * 2) != want) {
          throw new AssertionError("int16-" + tag + "-isolation-" + idx + "-at-" + j);
        }
      }
      checks++;
      long lost = NarrowByteArrayCasOps.casInt16(array, idx, 0x0000L, 0x1234L);
      check("int16-" + tag + "-loss-witness-" + idx, lost == update);
      check("int16-" + tag + "-loss-no-store-" + idx, array.readInt16(idx * 2) == update);
    }
    array.writeInt16(0, (short) 0x1234);
    check("int16-" + tag + "-inputs-truncate",
        NarrowByteArrayCasOps.casInt16(array, 0, 0x1_1234L, 0x1_5678L) == 0x1234);
    check("int16-" + tag + "-truncated-store", array.readInt16(0) == (short) 0x5678);
    array.writeInt16(6, (short) 0x8000);
    check("int16-" + tag + "-msb-witness",
        NarrowByteArrayCasOps.casInt16(array, 3, 0x8000L, 0xFFFFL) == (short) 0x8000);
    check("int16-" + tag + "-ones-witness",
        NarrowByteArrayCasOps.casInt16(array, 3, 0xFFFFL, 0x0000L) == -1L);
    check("int16-" + tag + "-ones-store", array.readInt16(6) == (short) 0x0000);
  }

  private static void cas8Contention(boolean pinned) throws InterruptedException {
    String tag = pinned ? "pinned" : "heap";
    final int incrementsPerThread = 250;
    final int expectedFinal = incrementsPerThread * 2;
    ByteArray array = fresh(pinned, 8);
    array.writeInt8(0, (byte) 0);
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
          long witness = NarrowByteArrayCasOps.casInt8(array, 0, expected, (expected + 1) & 0xFF);
          if ((byte) witness == (byte) expected) {
            completed++;
            successes.incrementAndGet();
            expected = (expected + 1) & 0xFF;
          } else {
            expected = ((byte) witness) & 0xFF;
          }
        }
        if (completed != incrementsPerThread) {
          throw new AssertionError("bounded attempts exhausted at " + completed);
        }
      } catch (Throwable thrown) {
        failure.compareAndSet(null, thrown);
      }
    };
    runPair("int8-" + tag, worker, ready, start);
    if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
    check("int8-" + tag + "-contention-exact-successes", successes.get() == expectedFinal);
    check("int8-" + tag + "-contention-final-value",
        array.readInt8(0) == (byte) (expectedFinal & 0xFF));
  }

  private static void cas16Contention(boolean pinned) throws InterruptedException {
    String tag = pinned ? "pinned" : "heap";
    final int incrementsPerThread = 250;
    final int expectedFinal = incrementsPerThread * 2;
    ByteArray array = fresh(pinned, 8);
    array.writeInt16(0, (short) 0);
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
          long witness = NarrowByteArrayCasOps.casInt16(array, 0, expected, (expected + 1) & 0xFFFF);
          if ((short) witness == (short) expected) {
            completed++;
            successes.incrementAndGet();
            expected = (expected + 1) & 0xFFFF;
          } else {
            expected = ((short) witness) & 0xFFFF;
          }
        }
        if (completed != incrementsPerThread) {
          throw new AssertionError("bounded attempts exhausted at " + completed);
        }
      } catch (Throwable thrown) {
        failure.compareAndSet(null, thrown);
      }
    };
    runPair("int16-" + tag, worker, ready, start);
    if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
    check("int16-" + tag + "-contention-exact-successes", successes.get() == expectedFinal);
    check("int16-" + tag + "-contention-final-value", array.readInt16(0) == (short) expectedFinal);
  }

  private static void cas8CrossLane() throws InterruptedException {
    // Two lanes sharing one cover word advance concurrently; neither loses updates.
    final int incrementsPerThread = 200;
    ByteArray array = fresh(false, 8);
    array.writeInt32(0, 0);
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    runPair("int8-cross", laneWorker(array, 1, incrementsPerThread, ready, start, failure),
        ready, start,
        laneWorker(array, 2, incrementsPerThread, ready, start, failure));
    if (failure.get() != null) throw new AssertionError("CAS worker failed", failure.get());
    check("int8-cross-lane-1", array.readInt8(1) == (byte) incrementsPerThread);
    check("int8-cross-lane-2", array.readInt8(2) == (byte) incrementsPerThread);
    check("int8-cross-neighbors-zero", array.readInt8(0) == 0 && array.readInt8(3) == 0);
  }

  private static Runnable laneWorker(ByteArray array, int idx, int total,
      CountDownLatch ready, CountDownLatch start, AtomicReference<Throwable> failure) {
    return () -> {
      ready.countDown();
      try {
        if (!start.await(2, java.util.concurrent.TimeUnit.SECONDS)) {
          throw new AssertionError("contention start timed out");
        }
        int completed = 0;
        int attempts = 0;
        int expected = 0;
        while (completed < total && attempts < 100_000) {
          if (Thread.currentThread().isInterrupted()) {
            throw new InterruptedException("CAS worker interrupted");
          }
          attempts++;
          long witness = NarrowByteArrayCasOps.casInt8(array, idx, expected, (expected + 1) & 0xFF);
          if ((byte) witness == (byte) expected) {
            completed++;
            expected = (expected + 1) & 0xFF;
          } else {
            expected = ((byte) witness) & 0xFF;
          }
        }
        if (completed != total) {
          throw new AssertionError("bounded attempts exhausted at " + completed);
        }
      } catch (Throwable thrown) {
        failure.compareAndSet(null, thrown);
      }
    };
  }

  private static void runPair(String name, Runnable worker, CountDownLatch ready, CountDownLatch start)
      throws InterruptedException {
    runPair(name, worker, ready, start, worker);
  }

  private static void runPair(
      String name, Runnable first, CountDownLatch ready, CountDownLatch start, Runnable second)
      throws InterruptedException {
    Thread one = new Thread(first, "narrow-bacas-" + name + "-1");
    Thread two = new Thread(second, "narrow-bacas-" + name + "-2");
    one.setDaemon(true);
    two.setDaemon(true);
    one.start();
    two.start();
    try {
      if (!ready.await(2, java.util.concurrent.TimeUnit.SECONDS)) {
        if (!stopWorkers(one, two, start)) {
          throw new AssertionError("CAS workers did not stop after readiness timeout");
        }
        throw new AssertionError("workers did not become ready");
      }
      start.countDown();
      one.join(5_000);
      two.join(5_000);
      if (one.isAlive() || two.isAlive()) {
        if (!stopWorkers(one, two, start)) {
          throw new AssertionError("CAS workers exceeded bounded join and failed cleanup");
        }
        throw new AssertionError("CAS workers exceeded bounded join");
      }
    } catch (InterruptedException interrupted) {
      if (!stopWorkers(one, two, start)) {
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
    refuses("not-bytearray", () -> NarrowByteArrayCasOps.casInt8(new Object(), 0, 0, 0),
        IllegalArgumentException.class);
    refuses("not-bytearray-16", () -> NarrowByteArrayCasOps.casInt16(new Object(), 0, 0, 0),
        IllegalArgumentException.class);
    refuses("null", () -> NarrowByteArrayCasOps.casInt8(null, 0, 0, 0),
        IllegalArgumentException.class);
    refuses("null-16", () -> NarrowByteArrayCasOps.casInt16(null, 0, 0, 0),
        IllegalArgumentException.class);
    ByteArray heap = fresh(false, 8);
    refuses("negative", () -> NarrowByteArrayCasOps.casInt8(heap, -1, 0, 1),
        IndexOutOfBoundsException.class);
    refuses("negative-16", () -> NarrowByteArrayCasOps.casInt16(heap, -1, 0, 1),
        IndexOutOfBoundsException.class);
    refuses("overrun", () -> NarrowByteArrayCasOps.casInt8(heap, 8, 0, 1),
        IndexOutOfBoundsException.class);
    refuses("overrun-16", () -> NarrowByteArrayCasOps.casInt16(heap, 4, 0, 1),
        IndexOutOfBoundsException.class);
    refuses("huge-index", () -> NarrowByteArrayCasOps.casInt8(heap, Long.MAX_VALUE, 0, 1),
        ArithmeticException.class);
    refuses("huge-index-16", () -> NarrowByteArrayCasOps.casInt16(heap, Long.MAX_VALUE, 0, 1),
        IndexOutOfBoundsException.class);
    ByteArray frozen = heap.freeze();
    refuses("frozen", () -> NarrowByteArrayCasOps.casInt8(frozen, 0, 0, 1),
        IllegalStateException.class);
    refuses("frozen-16", () -> NarrowByteArrayCasOps.casInt16(frozen, 0, 0, 1),
        IllegalStateException.class);
  }

  private static void tailSuccess() {
    // W5 envelope: every in-bounds tail lane (len%4, len<4) succeeds both reps.
    int[] caps = {1, 2, 3, 5, 6, 7};
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "pinned" : "heap";
      for (int cap : caps) {
        ByteArray array = fresh(pinned, cap);
        for (int i = 0; i < cap; i++) {
          array.writeInt8(i, (byte) (0xA0 + i));
        }
        for (int idx = 0; idx < cap; idx++) {
          byte update = (byte) (0x40 + idx);
          long witness = NarrowByteArrayCasOps.casInt8(array, idx, 0xA0 + idx, update);
          check("tail8-" + tag + "-cap" + cap + "-win-" + idx, witness == (byte) (0xA0 + idx));
          check("tail8-" + tag + "-cap" + cap + "-store-" + idx,
              array.readInt8(idx) == update);
        }
        for (int idx = 0; idx < cap; idx++) {
          byte cur = array.readInt8(idx);
          long lost = NarrowByteArrayCasOps.casInt8(array, idx, cur ^ 0xFF, 0x00);
          check("tail8-" + tag + "-cap" + cap + "-loss-" + idx, lost == cur);
          check("tail8-" + tag + "-cap" + cap + "-loss-store-" + idx,
              array.readInt8(idx) == cur);
        }
        check("tail8-" + tag + "-cap" + cap + "-len", array.length() == cap);
        check("tail8-" + tag + "-cap" + cap + "-capacity", array.capacity() == cap);
      }
      for (int cap : new int[] {2, 3, 5, 6, 7}) {
        ByteArray array = fresh(pinned, cap);
        int lanes = cap / 2;
        for (int idx = 0; idx < lanes; idx++) {
          array.writeInt16(idx * 2, (short) (0x2000 + idx));
        }
        for (int idx = 0; idx < lanes; idx++) {
          short update = (short) (0x3000 + idx);
          long witness =
              NarrowByteArrayCasOps.casInt16(array, idx, 0x2000 + idx, update);
          check("tail16-" + tag + "-cap" + cap + "-win-" + idx,
              witness == (short) (0x2000 + idx));
          check("tail16-" + tag + "-cap" + cap + "-store-" + idx,
              array.readInt16(idx * 2) == update);
        }
      }
    }
    // Tiny single-byte array: exact cover-0 envelope, neighbor-free.
    ByteArray one = fresh(false, 1);
    check("tiny1-win", NarrowByteArrayCasOps.casInt8(one, 0, 0, 0x7F) == 0);
    check("tiny1-store", one.readInt8(0) == (byte) 0x7F);
    check("tiny1-loss", NarrowByteArrayCasOps.casInt8(one, 0, 0, 0) == (byte) 0x7F);
  }

  private static void overrunRefusal() {
    // o > len-lane refuses IOBE without mutating; boundary lane passes.
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "pinned" : "heap";
      ByteArray five = fresh(pinned, 5);
      five.writeInt8(4, (byte) 0x11);
      check("overrun-" + tag + "-boundary5",
          NarrowByteArrayCasOps.casInt8(five, 4, 0x11, 0x22) == 0x11);
      check("overrun-" + tag + "-boundary5-store", five.readInt8(4) == 0x22);
      refuses("overrun-" + tag + "-8-at-len",
          () -> NarrowByteArrayCasOps.casInt8(five, 5, 0, 1),
          IndexOutOfBoundsException.class);
      refuses("overrun-" + tag + "-16-o4-len5",
          () -> NarrowByteArrayCasOps.casInt16(five, 2, 0, 1),
          IndexOutOfBoundsException.class);
      check("overrun-" + tag + "-len5-untouched",
          five.readInt8(4) == 0x22 && five.length() == 5);
      ByteArray six = fresh(pinned, 6);
      check("overrun-" + tag + "-boundary16-cap6",
          NarrowByteArrayCasOps.casInt16(six, 2, 0, 1) == 0);
      refuses("overrun-" + tag + "-16-idx3-cap6",
          () -> NarrowByteArrayCasOps.casInt16(six, 3, 0, 1),
          IndexOutOfBoundsException.class);
      ByteArray one = fresh(pinned, 1);
      refuses("overrun-" + tag + "-8-cap1",
          () -> NarrowByteArrayCasOps.casInt8(one, 1, 0, 1),
          IndexOutOfBoundsException.class);
      refuses("overrun-" + tag + "-16-cap1",
          () -> NarrowByteArrayCasOps.casInt16(one, 0, 0, 1),
          IndexOutOfBoundsException.class);
      ByteArray zero = fresh(pinned, 0);
      refuses("overrun-" + tag + "-8-cap0",
          () -> NarrowByteArrayCasOps.casInt8(zero, 0, 0, 1),
          IndexOutOfBoundsException.class);
      refuses("overrun-" + tag + "-16-cap0",
          () -> NarrowByteArrayCasOps.casInt16(zero, 0, 0, 1),
          IndexOutOfBoundsException.class);
    }
  }

  private static void neighborTail() {
    // Tail cover RMW preserves logical neighbors; padding stays stored.
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "pinned" : "heap";
      ByteArray five = fresh(pinned, 5);
      byte[] pattern = {0x11, 0x22, 0x33, 0x44, 0x55};
      for (int i = 0; i < 5; i++) {
        five.writeInt8(i, pattern[i]);
      }
      check("neighbor-" + tag + "-tail-win",
          NarrowByteArrayCasOps.casInt8(five, 4, 0x55, 0x66) == 0x55);
      for (int i = 0; i < 4; i++) {
        check("neighbor-" + tag + "-head-preserved-" + i, five.readInt8(i) == pattern[i]);
      }
      check("neighbor-" + tag + "-tail-store", five.readInt8(4) == 0x66);
      check("neighbor-" + tag + "-head-win",
          NarrowByteArrayCasOps.casInt8(five, 0, 0x11, 0x77) == 0x11);
      check("neighbor-" + tag + "-tail-preserved", five.readInt8(4) == 0x66);
      ByteArray six = fresh(pinned, 6);
      six.writeInt8(4, (byte) 0x55);
      six.writeInt8(5, (byte) 0x66);
      check("neighbor-" + tag + "-shared-cover-win",
          NarrowByteArrayCasOps.casInt8(six, 4, 0x55, 0x77) == 0x55);
      check("neighbor-" + tag + "-shared-cover-sibling", six.readInt8(5) == 0x66);
      check("neighbor-" + tag + "-shared-cover-win2",
          NarrowByteArrayCasOps.casInt8(six, 5, 0x66, 0x88) == 0x66);
      check("neighbor-" + tag + "-shared-cover-first", six.readInt8(4) == 0x77);
      ByteArray six16 = fresh(pinned, 6);
      six16.writeInt16(0, (short) 0x1111);
      six16.writeInt16(2, (short) 0x2222);
      six16.writeInt16(4, (short) 0x3333);
      check("neighbor-" + tag + "-16-tail-win",
          NarrowByteArrayCasOps.casInt16(six16, 2, 0x3333, 0x4444) == 0x3333);
      check("neighbor-" + tag + "-16-head-preserved",
          six16.readInt16(0) == (short) 0x1111 && six16.readInt16(2) == (short) 0x2222);
    }
  }

  private static void pinMigration() {
    // Narrow CAS across pin/migrate/unpin retains bytes, length, capacity.
    for (boolean declared : new boolean[] {false, true}) {
      String tag = declared ? "pinned" : "heap";
      ByteArray array = fresh(declared, 5);
      check("migrate-" + tag + "-pre",
          NarrowByteArrayCasOps.casInt8(array, 4, 0, 0x11) == 0);
      array.pin();
      check("migrate-" + tag + "-pinned-read", array.readInt8(4) == 0x11);
      check("migrate-" + tag + "-while-pinned",
          NarrowByteArrayCasOps.casInt8(array, 4, 0x11, 0x22) == 0x11);
      array.migrateFromPin();
      check("migrate-" + tag + "-after-migrate", array.readInt8(4) == 0x22);
      check("migrate-" + tag + "-post-migrate",
          NarrowByteArrayCasOps.casInt8(array, 4, 0x22, 0x33) == 0x22);
      array.unpin();
      check("migrate-" + tag + "-after-unpin",
          !array.isPinned() && array.readInt8(4) == 0x33);
      check("migrate-" + tag + "-post-unpin",
          NarrowByteArrayCasOps.casInt8(array, 4, 0x33, 0x44) == 0x33);
      check("migrate-" + tag + "-shape",
          array.length() == 5 && array.capacity() == 5 && array.readInt8(4) == 0x44);
    }
    // Shrink-pin-grow reallocates a new envelope+view and copies; tail lanes keep working.
    ByteArray grown = fresh(true, 8);
    grown.shrink(5);
    grown.pin();
    check("migrate-reuse-win",
        NarrowByteArrayCasOps.casInt8(grown, 4, 0, 0x55) == 0);
    check("migrate-reuse-same", grown.resize(6) == grown);
    check("migrate-reuse-new-lane",
        NarrowByteArrayCasOps.casInt8(grown, 5, 0, 0x66) == 0);
    check("migrate-reuse-old-lane", grown.readInt8(4) == 0x55);
    check("migrate-reuse-16-tail",
        NarrowByteArrayCasOps.casInt16(grown, 2, 0x6655, 0x1234) == (short) 0x6655);
    check("migrate-reuse-shape", grown.length() == 6 && grown.capacity() == 8);
  }

  private static void contentsSpanNarrow() {
    // Contents borrows the exact logical view, never the padded CAS envelope.
    for (int cap : new int[] {1, 2, 5}) {
      ByteArray array = fresh(true, cap);
      array.writeInt8(0, (byte) 0x5A);
      array.writeInt8(cap - 1, (byte) 0xA5);
      Addr addr = ByteArrayOps.mutableByteArrayContents(array);
      NativeSegment owner = (NativeSegment) addr.owner;
      check("contents-span-" + cap, owner.byteSize() == cap);
      check("contents-span-" + cap + "-last",
          addr.readInt8Off(cap - 1) == (byte) 0xA5 && array.readInt8(cap - 1) == (byte) 0xA5);
      final int atCap = cap;
      refuses("contents-span-" + cap + "-at-cap",
          () -> addr.readInt8Off(atCap), IndexOutOfBoundsException.class);
      int padProbe = cap == 5 ? 7 : 3;
      final int probe = padProbe;
      refuses("contents-span-" + cap + "-pad",
          () -> addr.readInt8Off(probe), IndexOutOfBoundsException.class);
      refuses("contents-span-" + cap + "-write-pad",
          () -> addr.writeInt8Off(probe, (byte) 1), IndexOutOfBoundsException.class);
      if (cap == 5) {
        array.shrink(2);
        Addr shrunk = ByteArrayOps.mutableByteArrayContents(array);
        check("contents-span-5-shrunk-owner",
            shrunk.owner == addr.owner && ((NativeSegment) shrunk.owner).byteSize() == 5);
        refuses("contents-span-5-shrunk-pad",
            () -> shrunk.readInt8Off(5), IndexOutOfBoundsException.class);
      }
    }
    // Pin transition keeps the exact span: shrink-pin-contents is view-sized.
    ByteArray pinned = fresh(true, 8);
    pinned.shrink(2);
    pinned.pin();
    Addr pinAddr = ByteArrayOps.mutableByteArrayContents(pinned);
    check("contents-span-pin2", ((NativeSegment) pinAddr.owner).byteSize() == 2);
    refuses("contents-span-pin2-pad",
        () -> pinAddr.readInt8Off(2), IndexOutOfBoundsException.class);
    ByteArray pinned5 = fresh(true, 8);
    pinned5.shrink(5);
    pinned5.pin();
    Addr pin5 = ByteArrayOps.mutableByteArrayContents(pinned5);
    check("contents-span-pin5", ((NativeSegment) pin5.owner).byteSize() == 5);
    refuses("contents-span-pin5-pad",
        () -> pin5.readInt8Off(5), IndexOutOfBoundsException.class);
  }

  private static void detachedOwner() {
    // Realloc binds a new envelope; the old Addr stays on the old allocation.
    ByteArray array = fresh(true, 8);
    array.writeInt8(0, (byte) 0x11);
    array.shrink(4);
    Addr old = ByteArrayOps.mutableByteArrayContents(array);
    old.writeInt8Off(0, (byte) 0x22);
    check("detached-realloc-same", array.resize(8) == array);
    Addr current = ByteArrayOps.mutableByteArrayContents(array);
    check("detached-realloc-new-owner", current.owner != old.owner);
    check("detached-realloc-prefix", array.readInt8(0) == 0x22);
    check("detached-realloc-cas",
        NarrowByteArrayCasOps.casInt8(array, 0, 0x22, 0x33) == 0x22);
    check("detached-old-stable",
        old.readInt8Off(0) == 0x22 && array.readInt8(0) == 0x33);
    // Unpin detaches: heap narrow CAS no longer aliases the old Addr.
    ByteArray pun = fresh(true, 5);
    pun.writeInt8(4, (byte) 0x41);
    Addr before = ByteArrayOps.mutableByteArrayContents(pun);
    check("detached-unpin-cas",
        NarrowByteArrayCasOps.casInt8(pun, 4, 0x41, 0x42) == 0x41);
    check("detached-unpin-alias", before.readInt8Off(4) == 0x42);
    pun.unpin();
    check("detached-unpin-cas2",
        NarrowByteArrayCasOps.casInt8(pun, 4, 0x42, 0x43) == 0x42);
    before.writeInt8Off(4, (byte) 0x44);
    check("detached-unpin-diverged",
        before.readInt8Off(4) == 0x44 && pun.readInt8(4) == 0x43);
    // Hidden-padding growth still detaches (prior 4->8 missed 1->2, 5->6).
    ByteArray one = fresh(true, 8);
    one.shrink(1);
    Addr oldOne = ByteArrayOps.mutableByteArrayContents(one);
    check("detached-1-old-span", ((NativeSegment) oldOne.owner).byteSize() == 1);
    refuses("detached-1-old-pad",
        () -> oldOne.readInt8Off(1), IndexOutOfBoundsException.class);
    oldOne.writeInt8Off(0, (byte) 0x51);
    check("detached-1-same", one.resize(2) == one);
    Addr curOne = ByteArrayOps.mutableByteArrayContents(one);
    check("detached-1-new-owner", curOne.owner != oldOne.owner);
    check("detached-1-new-span", ((NativeSegment) curOne.owner).byteSize() == 2);
    check("detached-1-prefix", one.readInt8(0) == 0x51);
    refuses("detached-1-old-still-1",
        () -> oldOne.readInt8Off(1), IndexOutOfBoundsException.class);
    refuses("detached-1-new-pad",
        () -> curOne.readInt8Off(2), IndexOutOfBoundsException.class);
    curOne.writeInt8Off(0, (byte) 0x52);
    oldOne.writeInt8Off(0, (byte) 0x53);
    check("detached-1-diverged",
        oldOne.readInt8Off(0) == 0x53 && one.readInt8(0) == 0x52);
    check("detached-1-cas",
        NarrowByteArrayCasOps.casInt8(one, 0, 0x52, 0x54) == 0x52
            && oldOne.readInt8Off(0) == 0x53);
    ByteArray five = fresh(true, 8);
    five.shrink(5);
    five.pin();
    Addr oldFive = ByteArrayOps.mutableByteArrayContents(five);
    check("detached-5-old-span", ((NativeSegment) oldFive.owner).byteSize() == 5);
    refuses("detached-5-old-pad",
        () -> oldFive.readInt8Off(5), IndexOutOfBoundsException.class);
    oldFive.writeInt8Off(4, (byte) 0x61);
    check("detached-5-same", five.resize(6) == five);
    Addr curFive = ByteArrayOps.mutableByteArrayContents(five);
    check("detached-5-new-owner", curFive.owner != oldFive.owner);
    check("detached-5-new-span", ((NativeSegment) curFive.owner).byteSize() == 6);
    check("detached-5-prefix", five.readInt8(4) == 0x61);
    refuses("detached-5-old-still-5",
        () -> oldFive.readInt8Off(5), IndexOutOfBoundsException.class);
    refuses("detached-5-new-pad",
        () -> curFive.readInt8Off(6), IndexOutOfBoundsException.class);
    curFive.writeInt8Off(4, (byte) 0x62);
    oldFive.writeInt8Off(4, (byte) 0x63);
    check("detached-5-diverged",
        oldFive.readInt8Off(4) == 0x63 && five.readInt8(4) == 0x62);
  }

  private static void tailLitmus() throws InterruptedException {
    // Tail-lane contention converges exactly; shared-cover siblings both win.
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "pinned" : "heap";
      final int perThread = 100;
      ByteArray array = fresh(pinned, 5);
      array.writeInt8(4, (byte) 0);
      CountDownLatch ready = new CountDownLatch(2);
      CountDownLatch start = new CountDownLatch(1);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      AtomicInteger successes = new AtomicInteger();
      Runnable worker = () -> {
        ready.countDown();
        try {
          if (!start.await(2, java.util.concurrent.TimeUnit.SECONDS)) {
            throw new AssertionError("tail litmus start timed out");
          }
          int completed = 0;
          int attempts = 0;
          int expected = 0;
          while (completed < perThread && attempts < 100_000) {
            if (Thread.currentThread().isInterrupted()) {
              throw new InterruptedException("tail worker interrupted");
            }
            attempts++;
            long witness =
                NarrowByteArrayCasOps.casInt8(array, 4, expected, (expected + 1) & 0xFF);
            if ((byte) witness == (byte) expected) {
              completed++;
              successes.incrementAndGet();
              expected = (expected + 1) & 0xFF;
            } else {
              expected = ((byte) witness) & 0xFF;
            }
          }
          if (completed != perThread) {
            throw new AssertionError("tail attempts exhausted at " + completed);
          }
        } catch (Throwable thrown) {
          failure.compareAndSet(null, thrown);
        }
      };
      runPair("tail-" + tag, worker, ready, start);
      if (failure.get() != null) {
        throw new AssertionError("tail worker failed", failure.get());
      }
      check("tail-" + tag + "-exact", successes.get() == perThread * 2);
      check("tail-" + tag + "-final", array.readInt8(4) == (byte) (perThread * 2));
    }
    ByteArray shared = fresh(false, 6);
    shared.writeInt8(4, (byte) 0);
    shared.writeInt8(5, (byte) 0);
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    runPair("tail-shared", laneWorker(shared, 4, 100, ready, start, failure),
        ready, start,
        laneWorker(shared, 5, 100, ready, start, failure));
    if (failure.get() != null) {
      throw new AssertionError("tail shared worker failed", failure.get());
    }
    check("tail-shared-lane4", shared.readInt8(4) == (byte) 100);
    check("tail-shared-lane5", shared.readInt8(5) == (byte) 100);
  }

  public static void main(String[] args) throws InterruptedException {
    cas8(false);
    cas8(true);
    cas16(false);
    cas16(true);
    cas8Contention(false);
    cas8Contention(true);
    cas16Contention(false);
    cas16Contention(true);
    cas8CrossLane();
    refusals();
    tailSuccess();
    overrunRefusal();
    neighborTail();
    pinMigration();
    contentsSpanNarrow();
    detachedOwner();
    tailLitmus();
    System.out.println("narrowbacas-checks " + checks);
  }
}
