// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Cross-entrypoint coherence for the narrow CAS helpers on shared pinned
 * storage (Goal 0011/0024 boundary).
 *
 * <p>A pinned {@code MutableByteArray#} and the {@code Addr#} borrowed from
 * {@link ByteArrayOps#mutableByteArrayContents} share one proven envelope
 * and one allocation gate ({@link NativeSegment#borrowPinnedBuffer} trusted
 * bridge; {@code ByteArray} pins the identical {@link AtomicStorage}).
 * {@link NarrowByteArrayCasOps#casInt8}/{@link
 * NarrowByteArrayCasOps#casInt16} (index-based lanes, sign-extended
 * witnesses) and {@link NarrowAddrCasOps#casWord8}/{@link
 * NarrowAddrCasOps#casWord16} (token-based lanes, zero-extended witnesses)
 * must therefore agree lane-for-lane on the same bytes: a win through one
 * entry point is observable through the other, a loss stores nothing through
 * either, neighbors are preserved, and concurrent increments through both
 * entry points converge with exact witnesses and no cover refusal. The
 * contention leg is the discriminating one: the Addr narrow CAS fails
 * closed ({@link IllegalStateException}) when its cover word changes under
 * the gate, so any gate split between the two entry points surfaces as a
 * loud refusal instead of silent witness drift.
 *
 * <p>Heap arrays have no borrowed {@code Addr#} and stay out of scope;
 * frozen, closed-owner, lifted-cell, and envelope-refusal behavior stays
 * pinned by the per-entrypoint checks.
 */
public final class MuseMemoryNarrowMixCheck {
  private static int checks;

  private MuseMemoryNarrowMixCheck() {}

  private static void check(String name, boolean condition) {
    if (!condition) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void mix8Sequential() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    Addr base = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment owner = (NativeSegment) base.owner;
    for (int lane : new int[] {1, 6}) {
      Addr at = owner.addr(lane);
      array.writeInt8(lane, (byte) 0x12);
      check("mix8-lane" + lane + "-ba-win",
          NarrowByteArrayCasOps.casInt8(array, lane, 0x12, 0x34) == 0x12L);
      check("mix8-lane" + lane + "-addr-observes-ba", base.readInt8Off(lane) == (byte) 0x34);
      check("mix8-lane" + lane + "-addr-win",
          NarrowAddrCasOps.casWord8(at, 0x34, 0x56) == 0x34L);
      check("mix8-lane" + lane + "-ba-observes-addr", array.readInt8(lane) == (byte) 0x56);
      check("mix8-lane" + lane + "-addr-loss",
          NarrowAddrCasOps.casWord8(at, 0x00, 0x77) == 0x56L);
      check("mix8-lane" + lane + "-addr-loss-no-store", array.readInt8(lane) == (byte) 0x56);
      check("mix8-lane" + lane + "-ba-loss",
          NarrowByteArrayCasOps.casInt8(array, lane, 0x00, 0x77) == (byte) 0x56);
      check("mix8-lane" + lane + "-ba-loss-no-store", base.readInt8Off(lane) == (byte) 0x56);
      // High-bit lane: the two witnesses differ exactly by sign/zero extension.
      array.writeInt8(lane, (byte) 0xFF);
      check("mix8-lane" + lane + "-ba-sign-extends",
          NarrowByteArrayCasOps.casInt8(array, lane, 0xFF, 0x01) == -1L);
      check("mix8-lane" + lane + "-addr-zero-extends",
          NarrowAddrCasOps.casWord8(at, 0x01, 0xFF) == 1L);
      check("mix8-lane" + lane + "-cross-high-bit", array.readInt8(lane) == (byte) 0xFF);
    }
    check("mix8-neighbors-quiet",
        array.readInt8(0) == 0 && base.readInt8Off(7) == 0);
  }

  private static void mix16Sequential() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    Addr base = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment owner = (NativeSegment) base.owner;
    for (int index : new int[] {1, 3}) {
      int off = index * 2;
      Addr at = owner.addr(off);
      array.writeInt16(off, (short) 0x1234);
      check("mix16-idx" + index + "-ba-win",
          NarrowByteArrayCasOps.casInt16(array, index, 0x1234, 0x5678) == 0x1234L);
      check("mix16-idx" + index + "-addr-observes-ba",
          base.readInt16OffAt(off) == 0x5678L);
      check("mix16-idx" + index + "-addr-win",
          NarrowAddrCasOps.casWord16(at, 0x5678, 0x9ABC) == 0x5678L);
      check("mix16-idx" + index + "-ba-observes-addr",
          array.readInt16(off) == (short) 0x9ABC);
      // Same lane value, opposite extensions, one entry point each.
      check("mix16-idx" + index + "-ba-sign-extends",
          NarrowByteArrayCasOps.casInt16(array, index, 0x0000, 0x1111) == (long) (short) 0x9ABC);
      check("mix16-idx" + index + "-addr-zero-extends",
          NarrowAddrCasOps.casWord16(at, 0x0000, 0x1111) == 0x9ABCL);
      check("mix16-idx" + index + "-untouched",
          array.readInt16(off) == (short) 0x9ABC);
    }
  }

  private static void subwordDelegation() {
    // SubwordAddrCasOps is the single-path delegate of NarrowAddrCasOps:
    // identical patterns through each entry point agree exactly.
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    Addr base = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment owner = (NativeSegment) base.owner;
    array.writeInt8(0, (byte) 0x12);
    array.writeInt8(5, (byte) 0x12);
    check("mix-delegate-8-subword",
        SubwordAddrCasOps.casWord8(owner.addr(0), 0x12, 0x34) == 0x12L);
    check("mix-delegate-8-narrow",
        NarrowAddrCasOps.casWord8(owner.addr(5), 0x12, 0x34) == 0x12L);
    check("mix-delegate-8-stores",
        array.readInt8(0) == (byte) 0x34 && base.readInt8Off(5) == (byte) 0x34);
    array.writeInt16(0, (short) 0x1234);
    array.writeInt16(4, (short) 0x1234);
    check("mix-delegate-16-subword",
        SubwordAddrCasOps.casWord16(owner.addr(0), 0x1234, 0x5678) == 0x1234L);
    check("mix-delegate-16-narrow",
        NarrowAddrCasOps.casWord16(owner.addr(4), 0x1234, 0x5678) == 0x1234L);
    check("mix-delegate-16-stores",
        array.readInt16(0) == (short) 0x5678 && base.readInt16OffAt(4) == 0x5678L);
  }

  private static void mixContention() throws InterruptedException {
    // Both entry points increment lane 2 concurrently. Exact total
    // successes and final value prove shared-gate coherence: a split
    // gate would fail the Addr leg closed with IllegalStateException
    // instead of converging.
    final int perThread = 200;
    final int expectedFinal = perThread * 2;
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    Addr base = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment owner = (NativeSegment) base.owner;
    Addr at = owner.addr(2);
    array.writeInt8(2, (byte) 0);
    CountDownLatch ready = new CountDownLatch(2);
    CountDownLatch start = new CountDownLatch(1);
    AtomicInteger successes = new AtomicInteger();
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Runnable viaArray = incrementWorker(
        ready, start, failure, successes, perThread, true, array, at);
    Runnable viaAddr = incrementWorker(
        ready, start, failure, successes, perThread, false, array, at);
    Thread first = new Thread(viaArray, "muse-mix-array");
    Thread second = new Thread(viaAddr, "muse-mix-addr");
    first.setDaemon(true);
    second.setDaemon(true);
    first.start();
    second.start();
    try {
      if (!ready.await(2, TimeUnit.SECONDS)) {
        throw new AssertionError("mix workers did not become ready");
      }
      start.countDown();
      first.join(5_000);
      second.join(5_000);
      if (first.isAlive() || second.isAlive()) {
        first.interrupt();
        second.interrupt();
        throw new AssertionError("mix workers exceeded bounded join");
      }
    } catch (InterruptedException interrupted) {
      first.interrupt();
      second.interrupt();
      Thread.currentThread().interrupt();
      throw interrupted;
    }
    if (failure.get() != null) {
      throw new AssertionError("mix worker failed", failure.get());
    }
    check("mix-contention-exact-successes", successes.get() == expectedFinal);
    check("mix-contention-final-value",
        array.readInt8(2) == (byte) (expectedFinal & 0xFF));
  }

  private static Runnable incrementWorker(CountDownLatch ready, CountDownLatch start,
      AtomicReference<Throwable> failure, AtomicInteger successes, int total,
      boolean viaArray, ByteArray array, Addr at) {
    return () -> {
      ready.countDown();
      try {
        if (!start.await(2, TimeUnit.SECONDS)) {
          throw new AssertionError("mix start timed out");
        }
        int completed = 0;
        int attempts = 0;
        int expected = 0;
        while (completed < total && attempts < 100_000) {
          if (Thread.currentThread().isInterrupted()) {
            throw new InterruptedException("mix worker interrupted");
          }
          attempts++;
          long witness;
          boolean won;
          if (viaArray) {
            witness = NarrowByteArrayCasOps.casInt8(
                array, 2, expected & 0xFF, (expected + 1) & 0xFF);
            won = (byte) witness == (byte) expected;
          } else {
            witness = NarrowAddrCasOps.casWord8(
                at, expected & 0xFF, (expected + 1) & 0xFF);
            won = (witness & 0xFF) == (expected & 0xFF);
          }
          if (won) {
            completed++;
            successes.incrementAndGet();
            expected++;
          } else {
            expected = (int) (witness & 0xFF);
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

  public static void main(String[] args) throws Exception {
    mix8Sequential();
    mix16Sequential();
    subwordDelegation();
    mixContention();
    System.out.println("muse-memory-narrow-mix-checks " + checks);
  }
}
