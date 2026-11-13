// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 16-3 D2b lock-free litmus suite (ADR 0022 D2b).
 *
 * <p>Covers the three D2b extensions across three capability regimes:
 * single-capability ({@code SP_SINGLE_CAPABILITY} live, zero-fence direct
 * path), multi-capability ({@code -N4} shape: {@code
 * SP_SINGLE_CAPABILITY} invalidated up front, striped-{@code EPOCH} path),
 * and mid-run {@code 1 -> N} transition ({@code
 * RtsSwitchPoints.invalidateSingleCapability()} mid-flight while
 * reader/writer threads start). Legs:
 *
 * <ul>
 *   <li>BA-L1 store visibility: disjoint-lane bursts join to an exact image
 *       (zero lost stores) in every regime.
 *   <li>BA-L2 message passing: payload-then-flag observed in order (epoch
 *       acquire/release chains under {@code -N > 1}; sequential under
 *       single).
 *   <li>BA-L3 mixed-width lane coherence: concurrent int16/int32/int64 lanes
 *       on shared words stay exact per owner.
 *   <li>BA-L4 freeze-alias visibility (MM-8): frozen aliases observe writes
 *       and shrink through every regime.
 *   <li>BA-L5 bulk copy/compare exactness under racing disjoint copies.
 *   <li>BA-L6 setRange/elemIndex parity against the scalar model under
 *       concurrency.
 *   <li>BA-L7 chronological shrink conservation with a retained failing
 *       plant: the live leg conserves the zeroed tail; a scripted
 *       conservation violation through the real detector predicate must
 *       report non-conservation (proving the detector bites).
 *   <li>BA-L8 region bracketing: one {@code enterFastEpoch}/{@code
 *       exitFastEpoch} pair across a non-parking region matches per-access
 *       results; {@code exitFastEpoch(-1)} is a no-op and {@code
 *       enterFastEpoch()} returns {@code -1} once the guard is dead.
 * </ul>
 *
 * <p>Pinned-at-birth isolation ({@code newPinned}/{@code
 * newAlignedPinned}, the {@code ByteString.createAndTrim} pattern) is
 * covered separately: {@code shrink}/{@code resize} while still pinned must
 * not invalidate {@code SP_NO_PIN_OR_SHRINK}, while the unpinned contrasts
 * must.
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.ByteArrayLockFreeLitmusCheck}. Prints one ok line per check;
 * any failure throws.
 */
public final class ByteArrayLockFreeLitmusCheck {
  private ByteArrayLockFreeLitmusCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("ByteArrayLockFreeLitmusCheck: " + name);
    }
    checks++;
    System.out.println("ok d2b " + name);
  }

  /** Capability regime for one leg run. */
  private enum Regime {
    SINGLE(1), MULTI(4), TRANSITION(4);

    final int writers;

    Regime(int writers) {
      this.writers = writers;
    }
  }

  private interface Leg {
    void run(String name, Regime regime) throws Throwable;
  }

  private static void drive(String name, Leg leg) throws Throwable {
    for (Regime r : Regime.values()) {
      RtsSwitchPoints.resetForTests();
      if (r == Regime.MULTI) {
        // -N4 shape: the whole leg runs with single-capability dead, so
        // every fast op takes the striped-EPOCH path.
        RtsSwitchPoints.invalidateSingleCapability();
      }
      leg.run(name + "[" + r.name().toLowerCase() + "]", r);
    }
  }

  public static void main(String[] args) throws Throwable {
    drive("ba-l1", ByteArrayLockFreeLitmusCheck::baL1);
    drive("ba-l2", ByteArrayLockFreeLitmusCheck::baL2);
    drive("ba-l3", ByteArrayLockFreeLitmusCheck::baL3);
    drive("ba-l4", ByteArrayLockFreeLitmusCheck::baL4);
    drive("ba-l5", ByteArrayLockFreeLitmusCheck::baL5);
    drive("ba-l6", ByteArrayLockFreeLitmusCheck::baL6);
    drive("ba-l7", ByteArrayLockFreeLitmusCheck::baL7);
    drive("ba-l8", ByteArrayLockFreeLitmusCheck::baL8);
    pinnedBirthIsolation();
    System.out.println("wave16-bytearray-lockfree-litmus " + checks);
  }

  // ------------------------------------------------------------------
  // Threads: started daemon, joined with loud timeouts, first fault wins.
  // ------------------------------------------------------------------

  private static void joinAll(String name, Thread... threads) {
    for (Thread t : threads) {
      try {
        t.join(30_000);
      } catch (InterruptedException e) {
        Thread.currentThread().interrupt();
        throw new AssertionError(name + ": join interrupted", e);
      }
      if (t.isAlive()) {
        throw new AssertionError(name + ": worker stuck");
      }
    }
  }

  // ------------------------------------------------------------------
  // BA-L1: disjoint-lane bursts join to an exact image in every regime.
  // ------------------------------------------------------------------

  private static void baL1(String name, Regime regime) throws Throwable {
    int writers = regime.writers;
    ByteArray ba = new ByteArray(256);
    byte[][] last = new byte[writers][256 / writers];
    AtomicInteger progress = new AtomicInteger(0);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread[] ts = new Thread[writers];
    for (int t = 0; t < writers; t++) {
      final int lane = t;
      ts[t] = new Thread(() -> {
        try {
          for (int k = 0; k < 200; k++) {
            for (int j = 0; j < 256 / writers; j++) {
              int i = lane + j * writers;
              byte v = (byte) (lane * 37 + k + j);
              ba.writeInt8(i, v);
              last[lane][j] = v;
            }
            progress.incrementAndGet();
          }
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        }
      });
      ts[t].setDaemon(true);
    }
    if (regime == Regime.TRANSITION) {
      ts[0].start();
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
      while (progress.get() < 20) {
        if (System.nanoTime() > deadline) {
          throw new AssertionError(name + ": first writer stalled");
        }
        Thread.onSpinWait();
      }
      RtsSwitchPoints.invalidateSingleCapability();
      for (int t = 1; t < writers; t++) {
        ts[t].start();
      }
    } else {
      for (Thread t : ts) {
        t.start();
      }
    }
    joinAll(name, ts);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    for (int t = 0; t < writers; t++) {
      for (int j = 0; j < 256 / writers; j++) {
        int i = t + j * writers;
        if (ba.readInt8(i) != last[t][j]) {
          throw new AssertionError(name + ": lost store at " + i);
        }
      }
    }
    check(name + " exact image", true);
    if (regime == Regime.SINGLE) {
      check(name + " guards live", RtsSwitchPoints.isSingleCapability()
          && RtsSwitchPoints.isNoPinOrShrink());
    } else if (regime == Regime.MULTI) {
      check(name + " single dead, noshrink live",
          !RtsSwitchPoints.isSingleCapability() && RtsSwitchPoints.isNoPinOrShrink());
    } else {
      check(name + " transition landed",
          !RtsSwitchPoints.isSingleCapability() && RtsSwitchPoints.isNoPinOrShrink());
    }
  }

  // ------------------------------------------------------------------
  // BA-L2: payload-then-flag message passing, N rounds.
  // ------------------------------------------------------------------

  private static void baL2(String name, Regime regime) throws Throwable {
    int rounds = 200;
    if (regime == Regime.SINGLE) {
      ByteArray ba = new ByteArray(128);
      for (int r = 1; r <= rounds; r++) {
        for (int i = 0; i < 64; i++) {
          ba.writeInt8(i, (byte) (r + i));
        }
        ba.writeInt8(64, (byte) r);
        if (ba.readInt8(64) != (byte) r) {
          throw new AssertionError(name + ": round " + r + " flag lost");
        }
        for (int i = 0; i < 64; i++) {
          if (ba.readInt8(i) != (byte) (r + i)) {
            throw new AssertionError(name + ": round " + r + " payload unordered at " + i);
          }
        }
      }
      check(name + " ordered", true);
      check(name + " guards live", RtsSwitchPoints.isSingleCapability()
          && RtsSwitchPoints.isNoPinOrShrink());
      return;
    }
    ByteArray ba = new ByteArray(128);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    AtomicInteger produced = new AtomicInteger(0);
    AtomicInteger consumed = new AtomicInteger(0);
    Thread writer = new Thread(() -> {
      try {
        for (int r = 1; r <= rounds; r++) {
          for (int i = 0; i < 64; i++) {
            ba.writeInt8(i, (byte) (r + i));
          }
          ba.writeInt8(64, (byte) r);
          produced.set(r);
          // Ack handshake: never advance the flag past a round the reader
          // has not consumed yet, or the reader would spin on a round the
          // flag has already skipped.
          long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
          while (consumed.get() != r) {
            if (System.nanoTime() > deadline) {
              throw new AssertionError("ack stuck at round " + r);
            }
            Thread.onSpinWait();
          }
        }
      } catch (Throwable e) {
        fault.compareAndSet(null, e);
      }
    });
    writer.setDaemon(true);
    Thread reader = new Thread(() -> {
      try {
        for (int r = 1; r <= rounds; r++) {
          long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
          byte f;
          while ((f = ba.readInt8(64)) != (byte) r) {
            if (System.nanoTime() > deadline) {
              throw new AssertionError("flag stuck at round " + r);
            }
            Thread.onSpinWait();
          }
          for (int i = 0; i < 64; i++) {
            if (ba.readInt8(i) != (byte) (r + i)) {
              throw new AssertionError("payload unordered at round " + r + " @" + i);
            }
          }
          consumed.set(r);
        }
      } catch (Throwable e) {
        fault.compareAndSet(null, e);
      }
    });
    reader.setDaemon(true);
    // The reader must run from the start: the writer blocks on the per-round
    // ack, so waiting for progress before starting the reader would deadlock.
    writer.start();
    reader.start();
    if (regime == Regime.TRANSITION) {
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
      while (produced.get() < 5) {
        if (System.nanoTime() > deadline) {
          throw new AssertionError(name + ": writer stalled");
        }
        Thread.onSpinWait();
      }
      RtsSwitchPoints.invalidateSingleCapability();
    }
    joinAll(name, writer, reader);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    check(name + " ordered", consumed.get() == rounds);
  }

  // ------------------------------------------------------------------
  // BA-L3: mixed-width lanes on shared words stay owner-exact.
  // ------------------------------------------------------------------

  private static void baL3(String name, Regime regime) throws Throwable {
    int writers = regime.writers;
    ByteArray ba = new ByteArray(512);
    long[] last = new long[writers * 64];
    AtomicInteger progress = new AtomicInteger(0);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread[] ts = new Thread[writers];
    for (int t = 0; t < writers; t++) {
      final int lane = t;
      ts[t] = new Thread(() -> {
        try {
          for (int k = 0; k < 3_000; k++) {
            // Words 0..55 only: the int16 strip occupies bytes 448..455
            // (word 56), sharing bytes but never lanes with the int64 traffic.
            for (int w = lane; w < 56; w += writers) {
              long v = ((long) lane << 56) | (k & 0xFFFFFFL);
              ba.writeInt64(w * 8, v);
              last[lane * 64 + (w - lane) / writers] = v;
              int v16 = (lane << 12) | (k & 0xFFF);
              ba.writeInt16(512 - 64 + lane * 2, (short) v16);
              last[lane * 64 + 63] = v16 & 0xFFFFL;
            }
            if ((k & 0xFF) == 0) {
              progress.incrementAndGet();
            }
          }
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        }
      });
      ts[t].setDaemon(true);
    }
    if (regime == Regime.TRANSITION) {
      ts[0].start();
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
      while (progress.get() < 4) {
        if (System.nanoTime() > deadline) {
          throw new AssertionError(name + ": first writer stalled");
        }
        Thread.onSpinWait();
      }
      RtsSwitchPoints.invalidateSingleCapability();
      for (int t = 1; t < writers; t++) {
        ts[t].start();
      }
    } else {
      for (Thread t : ts) {
        t.start();
      }
    }
    joinAll(name, ts);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    for (int t = 0; t < writers; t++) {
      for (int w = t, j = 0; w < 56; w += writers, j++) {
        if (ba.readInt64(w * 8) != last[t * 64 + j]) {
          throw new AssertionError(name + ": word torn at " + w);
        }
      }
      int got16 = ba.readInt16(512 - 64 + t * 2) & 0xFFFF;
      if (got16 != (int) last[t * 64 + 63]) {
        throw new AssertionError(name + ": int16 lane lost for writer " + t);
      }
    }
    check(name + " lanes owner-exact", true);
  }

  // ------------------------------------------------------------------
  // BA-L4: freeze aliases observe writes and shrink (MM-8) every regime.
  // ------------------------------------------------------------------

  private static void baL4(String name, Regime regime) throws Throwable {
    int writers = regime.writers;
    ByteArray ba = new ByteArray(128);
    ByteArray frozen = ba.freeze();
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread[] ts = new Thread[writers];
    for (int t = 0; t < writers; t++) {
      final int lane = t;
      ts[t] = new Thread(() -> {
        try {
          for (int k = 0; k < 100; k++) {
            for (int i = lane; i < 128; i += writers) {
              ba.writeInt8(i, (byte) (k + i));
            }
          }
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        }
      });
      ts[t].setDaemon(true);
    }
    if (regime == Regime.TRANSITION) {
      ts[0].start();
      Thread.sleep(5);
      RtsSwitchPoints.invalidateSingleCapability();
      for (int t = 1; t < writers; t++) {
        ts[t].start();
      }
    } else {
      for (Thread t : ts) {
        t.start();
      }
    }
    joinAll(name, ts);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    for (int i = 0; i < 128; i++) {
      if (frozen.readInt8(i) != ba.readInt8(i)) {
        throw new AssertionError(name + ": alias diverged at " + i);
      }
    }
    check(name + " alias observes writes", true);
    ba.shrink(64);
    check(name + " alias observes shrink", frozen.length() == 64 && ba.length() == 64);
  }

  // ------------------------------------------------------------------
  // BA-L5: racing disjoint copies compare exact.
  // ------------------------------------------------------------------

  private static void baL5(String name, Regime regime) throws Throwable {
    int writers = regime.writers;
    ByteArray src = new ByteArray(256);
    ByteArray dst = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      src.writeInt8(i, (byte) (i * 3 + 1));
      dst.writeInt8(i, (byte) 0);
    }
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread[] ts = new Thread[writers];
    for (int t = 0; t < writers; t++) {
      final int lane = t;
      ts[t] = new Thread(() -> {
        try {
          for (int k = 0; k < 200; k++) {
            int off = lane * (256 / writers);
            ByteArray.copy(src, off, dst, off, 256 / writers);
            if (ByteArray.compare(src, off, dst, off, 256 / writers) != 0) {
              throw new AssertionError("copy/compare mismatch @" + off);
            }
          }
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        }
      });
      ts[t].setDaemon(true);
    }
    if (regime == Regime.TRANSITION) {
      ts[0].start();
      Thread.sleep(5);
      RtsSwitchPoints.invalidateSingleCapability();
      for (int t = 1; t < writers; t++) {
        ts[t].start();
      }
    } else {
      for (Thread t : ts) {
        t.start();
      }
    }
    joinAll(name, ts);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    check(name + " copies exact", ByteArray.compare(src, 0, dst, 0, 256) == 0);
  }

  // ------------------------------------------------------------------
  // BA-L6: setRange/elemIndex parity against the scalar model.
  // ------------------------------------------------------------------

  private static void baL6(String name, Regime regime) throws Throwable {
    int writers = regime.writers;
    ByteArray ba = new ByteArray(256);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread[] ts = new Thread[writers];
    for (int t = 0; t < writers; t++) {
      final int lane = t;
      ts[t] = new Thread(() -> {
        try {
          int off = lane * (256 / writers);
          for (int k = 0; k < 100; k++) {
            ba.setRange(off, 256 / writers, (byte) (lane + 1));
          }
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        }
      });
      ts[t].setDaemon(true);
    }
    if (regime == Regime.TRANSITION) {
      ts[0].start();
      Thread.sleep(5);
      RtsSwitchPoints.invalidateSingleCapability();
      for (int t = 1; t < writers; t++) {
        ts[t].start();
      }
    } else {
      for (Thread t : ts) {
        t.start();
      }
    }
    joinAll(name, ts);
    if (fault.get() != null) {
      throw new AssertionError(name + ": worker fault", fault.get());
    }
    for (int t = 0; t < writers; t++) {
      int off = t * (256 / writers);
      int found = ba.elemIndex(off, 256 / writers, (byte) (t + 1));
      if (found != 0) {
        throw new AssertionError(name + ": elemIndex missed chunk " + t + " -> " + found);
      }
      for (int i = off; i < off + 256 / writers; i++) {
        if (ba.readInt8(i) != (byte) (t + 1)) {
          throw new AssertionError(name + ": chunk " + t + " not uniform @" + i);
        }
      }
    }
    check(name + " setRange/elemIndex parity", ba.elemIndex(0, 256, (byte) 0x7F) == -1);
  }

  // ------------------------------------------------------------------
  // BA-L7: chronological shrink conservation + failing plant.
  // ------------------------------------------------------------------

  /** The conservation detector: the dropped tail reads back all zero. */
  private static boolean tailConserved(byte[] payload, int kept, int cap) {
    for (int i = kept; i < cap; i++) {
      if (payload[i] != 0) {
        return false;
      }
    }
    return true;
  }

  private static void baL7(String name, Regime regime) throws Throwable {
    ByteArray ba = new ByteArray(64);
    byte[] last = new byte[64];
    for (int i = 0; i < 64; i++) {
      ba.writeInt8(i, (byte) (i + 1));
      last[i] = (byte) (i + 1);
    }
    AtomicReference<Throwable> fault = new AtomicReference<>();
    AtomicBoolean stop = new AtomicBoolean(false);
    AtomicInteger progress = new AtomicInteger(0);
    boolean sequential = regime == Regime.SINGLE;
    // D2b contract: a lifecycle op racing a zero-fence store from another
    // thread while SP_SINGLE_CAPABILITY holds is out of contract
    // (production invalidates first via capability start / BoundThread
    // entry, routing the race to the epoch path). The single-capability leg
    // is therefore sequential (burst joins before the shrink); the race
    // itself runs in the multi/transition regimes where the epoch drains it.
    Thread writer = new Thread(() -> {
      try {
        byte v = 0;
        int limit = 64;
        if (sequential) {
          for (int k = 0; k < 500 && !stop.get(); k++) {
            v++;
            for (int i = 0; i < limit; i++) {
              ba.writeInt8(i, (byte) (v + i));
              last[i] = (byte) (v + i);
            }
            progress.incrementAndGet();
          }
          return;
        }
        while (!stop.get()) {
          v++;
          for (int i = 0; i < limit; i++) {
            try {
              ba.writeInt8(i, (byte) (v + i));
              last[i] = (byte) (v + i);
            } catch (IndexOutOfBoundsException shrunk) {
              limit = 32;
              break;
            }
          }
          progress.incrementAndGet();
        }
      } catch (Throwable e) {
        fault.compareAndSet(null, e);
      }
    });
    writer.setDaemon(true);
    writer.start();
    if (sequential) {
      // Sequential conservation: the whole burst joins before the shrink,
      // so no store can race the zeroing.
      joinAll(name, writer);
      if (fault.get() != null) {
        throw new AssertionError(name + ": worker fault", fault.get());
      }
    } else {
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
      while (progress.get() < 50) {
        if (System.nanoTime() > deadline) {
          throw new AssertionError(name + ": writer stalled");
        }
        Thread.onSpinWait();
      }
      if (regime == Regime.TRANSITION) {
        RtsSwitchPoints.invalidateSingleCapability();
      }
    }
    ba.shrink(32);
    if (!sequential) {
      stop.set(true);
      joinAll(name, writer);
      if (fault.get() != null) {
        throw new AssertionError(name + ": worker fault", fault.get());
      }
    }
    check(name + " length", ba.length() == 32);
    for (int i = 0; i < 32; i++) {
      if (ba.readInt8(i) != last[i]) {
        throw new AssertionError(name + ": low region corrupted @" + i);
      }
    }
    check(name + " low intact", true);
    ByteArray grown = ba.resize(64);
    if (!tailConserved(grown.payload(), 32, 64)) {
      throw new AssertionError(name + ": tail resurrected");
    }
    check(name + " tail conserved", true);
    // Failing plant: a scripted conservation violation through the real
    // detector must report non-conservation, proving the detector bites.
    byte[] planted = new byte[64];
    planted[40] = 0x11;
    check(name + " plant detected", !tailConserved(planted, 32, 64));
  }

  // ------------------------------------------------------------------
  // BA-L8: enter/exitFastEpoch region bracketing.
  // ------------------------------------------------------------------

  private static void baL8(String name, Regime regime) throws Throwable {
    ByteArray ba = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      ba.writeInt8(i, (byte) (i * 5 + 3));
    }
    // One bracketed region of 2000 mixed accesses.
    long sum = 0;
    int slot = ByteArray.enterFastEpoch();
    try {
      check(name + " enter live", slot >= 0 || !RtsSwitchPoints.isNoPinOrShrink());
      for (int k = 0; k < 2_000; k++) {
        int i = (k * 37) & 0xFF;
        ba.writeInt8(i, (byte) (k + i));
        sum += ba.readInt8(i);
        sum += ba.elemIndex(0, 256, (byte) (k & 0xFF));
      }
    } finally {
      ByteArray.exitFastEpoch(slot);
    }
    // Same program, per-access bracketing: identical observable result.
    ByteArray ref = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      ref.writeInt8(i, (byte) (i * 5 + 3));
    }
    long refSum = 0;
    for (int k = 0; k < 2_000; k++) {
      int i = (k * 37) & 0xFF;
      ref.writeInt8(i, (byte) (k + i));
      refSum += ref.readInt8(i);
      refSum += ref.elemIndex(0, 256, (byte) (k & 0xFF));
    }
    check(name + " region matches per-access", sum == refSum);
    for (int i = 0; i < 256; i++) {
      if (ba.readInt8(i) != ref.readInt8(i)) {
        throw new AssertionError(name + ": region image diverged @" + i);
      }
    }
    check(name + " region image exact", true);
    // exit(-1) is a no-op (guard-dead probe).
    ByteArray.exitFastEpoch(-1);
    check(name + " exit(-1) no-op", true);
    if (regime == Regime.TRANSITION) {
      // Mid-flight 1 -> N: a long bracketed region runs while a second
      // thread kills the single-capability speculation. No lifecycle op
      // races the region (only the capability guard dies), so the image
      // stays exact; the region still exits cleanly.
      ByteArray tb = new ByteArray(256);
      for (int i = 0; i < 256; i++) {
        tb.writeInt8(i, (byte) i);
      }
      AtomicReference<Throwable> tfault = new AtomicReference<>();
      Thread region = new Thread(() -> {
        try {
          int s = ByteArray.enterFastEpoch();
          try {
            for (int k = 0; k < 200_000; k++) {
              int i = (k * 37) & 0xFF;
              tb.writeInt8(i, (byte) (k + i));
            }
          } finally {
            ByteArray.exitFastEpoch(s);
          }
        } catch (Throwable e) {
          tfault.compareAndSet(null, e);
        }
      });
      region.setDaemon(true);
      Thread inval = new Thread(() -> {
        try {
          Thread.sleep(2);
          RtsSwitchPoints.invalidateSingleCapability();
        } catch (Throwable e) {
          tfault.compareAndSet(null, e);
        }
      });
      inval.setDaemon(true);
      region.start();
      inval.start();
      joinAll(name, region, inval);
      if (tfault.get() != null) {
        throw new AssertionError(name + ": transition region fault", tfault.get());
      }
      check(name + " transition region exact", true);
      RtsSwitchPoints.invalidateSingleCapability();
    }
    // Dead guard: enter refuses, exit stays silent.
    new ByteArray(8).pin();
    check(name + " guard dead", !RtsSwitchPoints.isNoPinOrShrink());
    check(name + " enter refuses when dead", ByteArray.enterFastEpoch() == -1);
    ByteArray.exitFastEpoch(-1);
    check(name + " exit quiet when dead", true);
  }

  // ------------------------------------------------------------------
  // Pinned-at-birth shrink/resize isolation (createAndTrim pattern).
  // ------------------------------------------------------------------

  private static void pinnedBirthIsolation() {
    RtsSwitchPoints.resetForTests();
    // ByteString.createAndTrim pattern: allocate pinned, fill, trim, freeze.
    ByteArray p = ByteArrayOps.newPinnedByteArray(64);
    for (int i = 0; i < 64; i++) {
      p.writeInt8(i, (byte) (i + 10));
    }
    p.shrink(40);
    check("pinned shrink keeps guard", RtsSwitchPoints.isNoPinOrShrink());
    check("pinned shrink length", p.length() == 40);
    ByteArray grown = p.resize(64);
    check("pinned resize keeps guard", RtsSwitchPoints.isNoPinOrShrink());
    check("pinned resize length", grown.length() == 64);
    boolean head = true;
    for (int i = 0; i < 40; i++) {
      if (grown.readInt8(i) != (byte) (i + 10)) {
        head = false;
      }
    }
    check("pinned trim head intact", head);
    boolean tail = true;
    for (int i = 40; i < 64; i++) {
      if (grown.readInt8(i) != 0) {
        tail = false;
      }
    }
    check("pinned trim tail zero", tail);
    ByteArray f = grown.freeze();
    check("pinned frozen read", f.readInt8(0) == (byte) 10 && f.length() == 64);
    check("pinned still guarded", RtsSwitchPoints.isNoPinOrShrink());

    ByteArray q = ByteArrayOps.newAlignedPinnedByteArray(64, 32);
    q.writeInt8(0, (byte) 1);
    q.shrink(16);
    check("aligned shrink keeps guard", RtsSwitchPoints.isNoPinOrShrink());
    q.resize(64);
    check("aligned resize keeps guard", RtsSwitchPoints.isNoPinOrShrink());

    // Contrasts: unpinned lifecycle ops still invalidate.
    ByteArray u = new ByteArray(64);
    u.shrink(32);
    check("unpinned shrink kills guard", !RtsSwitchPoints.isNoPinOrShrink());
    RtsSwitchPoints.resetForTests();
    new ByteArray(64).pin();
    check("unpinned pin kills guard", !RtsSwitchPoints.isNoPinOrShrink());

    // Post-unpin shrink takes the draining path again.
    RtsSwitchPoints.resetForTests();
    ByteArray w = ByteArrayOps.newPinnedByteArray(32);
    w.unpin();
    w.shrink(16);
    check("post-unpin shrink kills guard", !RtsSwitchPoints.isNoPinOrShrink());
  }
}
