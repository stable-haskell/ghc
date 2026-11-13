// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.SplittableRandom;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 13-1: lock-free unpinned {@code ByteArray} fast path (ADR 0022 D2a).
 *
 * <p>Covers the {@code SP_NO_PIN_OR_SHRINK} amendment: the fast path is
 * active before the first {@code pin()} / {@code shrink()} (a helper thread
 * holding {@code synchronized (ba.pinMonitor())} cannot block scalar and
 * bulk unpinned ops), the first {@code pin()} on an unpinned mutable array
 * or the first {@code shrink()} invalidates the guard globally so later ops
 * synchronize on the pin monitor as D2 requires, multi-threaded B2
 * ({@code pin()} vs writers) and B3 (shrink zero-tail conservation vs
 * writers) stress across the {@code true -> false} transition (1000+ runs,
 * fixed seed), a B4 narrow-cover-CAS vs plain-write transition leg, and a
 * warm fast-vs-slow throughput report for
 * {@code readInt8}/{@code writeInt8}/{@code copy}/{@code compare}.
 *
 * <p>Wave 13-fix replaces the Tier-0 bypass with two regression legs, both
 * running with the {@code SP_NO_PIN_OR_SHRINK} guard live: a disjoint
 * sub-word stress (one thread hammers {@code writeInt8(0)} on the lock-free
 * fast path while another runs {@code writeBytes(1, .., 15)} over the same
 * 8-byte word, proving exact-width heap stores never clobber neighboring
 * bytes) and a registered-carrier lifecycle race (a registered carrier
 * hammers {@code writeInt8} while a second thread invalidates the
 * single-capability speculation plus pins/shrinks the array, proving every
 * fast op enrolls in the striped epoch so no store lands after the
 * pin-copy/shrink-zero: zero lost updates, zero shrink-tail resurrections).
 * Every leg keeps the null registration except the lifecycle race, which
 * registers and releases its carrier explicitly.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave13ByteArrayLockFreeCheck}. Prints one ok line per check
 * plus perf lines and a summary line; any failure throws.
 */
public final class Wave13ByteArrayLockFreeCheck {
  private Wave13ByteArrayLockFreeCheck() {}

  private static int checks;

  /** Perf sink so the throughput loops cannot be dead-code eliminated. */
  private static volatile long sink;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave13ByteArrayLockFreeCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    fastActiveAfterReset();
    nonBlockingUnderPinMonitor();
    pinInvalidatesAndSlowBlocks();
    shrinkInvalidatesAndConserves();
    b2PinVsWritersStress();
    b3ShrinkVsWritersStress();
    b4NarrowCoverTransition();
    disjointFastLanes();
    disjointSubWordClobberStress();
    registeredCarrierLifecycleRace();
    throughputReport();
    System.out.println("wave13-bytearray-lockfree " + checks);
  }

  // ------------------------------------------------------------------
  // Guard basics.
  // ------------------------------------------------------------------

  private static void fastActiveAfterReset() throws Throwable {
    RtsSwitchPoints.resetForTests();
    check("guard true after reset", RtsSwitchPoints.isNoPinOrShrink());
    check("guard mh true after reset",
        (boolean) RtsSwitchPoints.mhNoPinOrShrink().invokeExact());
  }

  // ------------------------------------------------------------------
  // The fast path does not take the pin monitor.
  //
  // A helper holds synchronized (ba.pinMonitor()) for 3s while the main
  // thread runs scalar and bulk unpinned ops to completion with exact
  // value checks. Slow-path ops would block for the full hold.
  // ------------------------------------------------------------------

  private static void nonBlockingUnderPinMonitor() throws Throwable {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      ba.writeInt8(i, (byte) i);
    }
    check("guard still true after plain writes", RtsSwitchPoints.isNoPinOrShrink());
    ByteArray src = new ByteArray(256);
    ByteArray dst = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      src.writeInt8(i, (byte) (i * 3 + 1));
      dst.writeInt8(i, (byte) 0);
    }

    CountDownLatch entered = new CountDownLatch(1);
    AtomicBoolean released = new AtomicBoolean(false);
    Thread holder = new Thread(() -> {
      synchronized (ba.pinMonitor()) {
        entered.countDown();
        try {
          Thread.sleep(3_000);
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
        } finally {
          released.set(true);
        }
      }
    });
    holder.setDaemon(true);
    holder.start();
    check("holder entered", entered.await(10, TimeUnit.SECONDS));

    long t0 = System.nanoTime();
    long sum = 0;
    for (int k = 0; k < 2_000; k++) {
      for (int i = 0; i < 256; i += 16) {
        ba.writeInt8(i, (byte) (k + i));
        sum += ba.readInt8(i);
      }
      ba.setRange(0, 256, (byte) (k & 0xFF));
      sum += ba.length();
    }
    // Bulk legs with exact verdicts while the monitor is still held.
    ByteArray.copy(src, 0, dst, 0, 256);
    int eq = ByteArray.compare(src, 0, dst, 0, 256);
    dst.writeInt8(7, (byte) (src.readInt8(7) + 1));
    int ne = ByteArray.compare(src, 0, dst, 0, 256);
    long elapsedMs = (System.nanoTime() - t0) / 1_000_000L;
    System.out.println("w13-nonblocking elapsedMs=" + elapsedMs + " sum=" + sum);

    check("scalar+bulk finished while monitor held", !released.get());
    check("scalar+bulk fast (elapsedMs=" + elapsedMs + ")", elapsedMs < 2_500);
    check("bulk copy exact", eq == 0);
    check("bulk compare distinguishes", ne != 0);
    // Last iteration wrote lanes then filled everything with 0xCF.
    boolean filled = true;
    for (int i = 0; i < 256; i++) {
      if (ba.readInt8(i) != (byte) 0xCF) {
        filled = false;
        break;
      }
    }
    check("bulk fill exact", filled);
    check("guard still true (no pin/shrink)", RtsSwitchPoints.isNoPinOrShrink());
    holder.join(10_000);
    check("holder exits", !holder.isAlive());
    sink = sum + eq + ne;
  }

  // ------------------------------------------------------------------
  // First pin() on an unpinned mutable array invalidates globally; later
  // ops synchronize on the pin monitor as D2 requires.
  // ------------------------------------------------------------------

  private static void pinInvalidatesAndSlowBlocks() throws Throwable {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      ba.writeInt8(i, (byte) i);
    }
    check("pre-pin guard true", RtsSwitchPoints.isNoPinOrShrink());
    ba.pin();
    check("post-pin guard false", !RtsSwitchPoints.isNoPinOrShrink());
    check("post-pin mh false",
        !(boolean) RtsSwitchPoints.mhNoPinOrShrink().invokeExact());
    check("post-pin isPinned", ba.isPinned());

    // Slow-path writes block on the pin monitor: a helper holds it 1200ms
    // while a writer thread attempts one scalar store.
    CountDownLatch entered = new CountDownLatch(1);
    Thread holder = new Thread(() -> {
      synchronized (ba.pinMonitor()) {
        entered.countDown();
        try {
          Thread.sleep(1_200);
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
        }
      }
    });
    holder.setDaemon(true);
    holder.start();
    check("pin holder entered", entered.await(10, TimeUnit.SECONDS));
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Thread writer = new Thread(() -> {
      try {
        ba.writeInt8(0, (byte) 7);
      } catch (Throwable thrown) {
        fault.compareAndSet(null, thrown);
      }
    });
    writer.setDaemon(true);
    writer.start();
    Thread.sleep(400);
    check("post-pin write blocks on pin monitor", writer.isAlive());
    holder.join(10_000);
    writer.join(10_000);
    check("post-pin holder exits", !holder.isAlive());
    check("post-pin writer completes", !writer.isAlive());
    check("post-pin writer no fault", fault.get() == null);
    check("post-pin stored value lands", ba.readInt8(0) == (byte) 7);
  }

  // ------------------------------------------------------------------
  // First shrink() invalidates globally and conserves the zeroed tail.
  // ------------------------------------------------------------------

  private static void shrinkInvalidatesAndConserves() {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      ba.writeInt8(i, (byte) (i + 1));
    }
    ba.shrink(32);
    check("post-shrink guard false", !RtsSwitchPoints.isNoPinOrShrink());
    check("post-shrink length", ba.length() == 32);
    ByteArray grown = ba.resize(64);
    check("regrow length", grown.length() == 64);
    boolean tailZero = true;
    for (int i = 32; i < 64; i++) {
      if (grown.readInt8(i) != 0) {
        tailZero = false;
        break;
      }
    }
    check("regrow tail zero", tailZero);
    boolean headIntact = true;
    for (int i = 0; i < 32; i++) {
      if (grown.readInt8(i) != (byte) (i + 1)) {
        headIntact = false;
        break;
      }
    }
    check("regrow head intact", headIntact);
  }

  // ------------------------------------------------------------------
  // B2 stress: pin() racing writers across the true -> false transition.
  //
  // 1000 runs, fixed seed. Each run resets the guard, races two disjoint
  // writers (first pass provably pre-pin via latch, rest post-pin) against
  // one pin(), then requires every acknowledged write to be preserved.
  // ------------------------------------------------------------------

  private static void b2PinVsWritersStress() throws Throwable {
    SplittableRandom rng = new SplittableRandom(0xB2A7L);
    for (int run = 0; run < 1_000; run++) {
      RtsSwitchPoints.resetForTests();
      ByteArray b = new ByteArray(64);
      byte[] ack = new byte[64];
      byte base = (byte) rng.nextInt(256);
      for (int i = 0; i < 64; i++) {
        b.writeInt8(i, (byte) (base + i));
        ack[i] = (byte) (base + i);
      }
      CountDownLatch firstPass = new CountDownLatch(2);
      CountDownLatch go = new CountDownLatch(1);
      AtomicReference<Throwable> fault = new AtomicReference<>();
      Thread[] writers = new Thread[2];
      for (int t = 0; t < 2; t++) {
        final int lane = t;
        writers[t] = new Thread(() -> {
          try {
            go.await();
            for (int k = 0; k < 100; k++) {
              for (int i = lane; i < 64; i += 2) {
                byte v = (byte) (base + k + i);
                b.writeInt8(i, v);
                ack[i] = v;
              }
              if (k == 0) {
                firstPass.countDown();
              }
            }
          } catch (Throwable thrown) {
            fault.compareAndSet(null, thrown);
          }
        });
        writers[t].setDaemon(true);
        writers[t].start();
      }
      Thread pinner = new Thread(() -> {
        try {
          // Land the first (and only) pin strictly mid-race: after both
          // writers completed a full fast-path pass, before they finish.
          if (!firstPass.await(30, TimeUnit.SECONDS)) {
            throw new AssertionError("b2 writers stalled at run");
          }
          b.pin();
        } catch (Throwable thrown) {
          fault.compareAndSet(null, thrown);
        }
      });
      pinner.setDaemon(true);
      pinner.start();
      go.countDown();
      for (Thread writer : writers) {
        writer.join(30_000);
      }
      pinner.join(30_000);
      if (fault.get() != null) {
        throw new AssertionError("b2 run " + run + " fault", fault.get());
      }
      if (writers[0].isAlive() || writers[1].isAlive() || pinner.isAlive()) {
        throw new AssertionError("b2 run " + run + " stuck");
      }
      if (!RtsSwitchPoints.isNoPinOrShrink()) {
        // Expected: the pin ended speculation; retained as an explicit
        // transition assert rather than an assumption.
      } else {
        throw new AssertionError("b2 run " + run + " guard survived pin()");
      }
      for (int i = 0; i < 64; i++) {
        if (b.readInt8(i) != ack[i]) {
          throw new AssertionError(
              "b2 run " + run + " acked write lost at " + i);
        }
      }
    }
    check("b2 1000 transition runs acked-preserved", true);
  }

  // ------------------------------------------------------------------
  // B3 stress: shrink() zero-tail conservation racing writers across the
  // transition. 1000 runs, fixed seed. Writers touch only the high region;
  // the low region stays intact and the dropped tail reads back strict
  // zeros after an in-capacity regrow.
  // ------------------------------------------------------------------

  private static void b3ShrinkVsWritersStress() throws Throwable {
    SplittableRandom rng = new SplittableRandom(0xB3EEL);
    for (int run = 0; run < 1_000; run++) {
      RtsSwitchPoints.resetForTests();
      ByteArray b = new ByteArray(64);
      byte base = (byte) rng.nextInt(256);
      for (int i = 0; i < 64; i++) {
        b.writeInt8(i, (byte) (base + i));
      }
      AtomicInteger progress = new AtomicInteger(0);
      AtomicInteger unexpected = new AtomicInteger(0);
      AtomicReference<Throwable> fault = new AtomicReference<>();
      Thread writer = new Thread(() -> {
        try {
          for (int k = 0; k < 5_000_000; k++) {
            for (int i = 32; i < 64; i++) {
              try {
                b.writeInt8(i, (byte) k);
              } catch (IndexOutOfBoundsException expectedAfterShrink) {
                // Legal only once the shrink has landed.
                if (b.length() == 64) {
                  unexpected.incrementAndGet();
                }
                return;
              }
            }
            progress.lazySet(k + 1);
          }
        } catch (Throwable thrown) {
          fault.compareAndSet(null, thrown);
        }
      });
      writer.setDaemon(true);
      writer.start();
      long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(30);
      while (progress.get() < 200) {
        if (fault.get() != null) {
          break;
        }
        if (System.nanoTime() > deadline) {
          throw new AssertionError("b3 run " + run + " writer stalled");
        }
        Thread.onSpinWait();
      }
      b.shrink(32);
      writer.join(30_000);
      if (fault.get() != null) {
        throw new AssertionError("b3 run " + run + " fault", fault.get());
      }
      if (writer.isAlive()) {
        throw new AssertionError("b3 run " + run + " writer stuck");
      }
      if (unexpected.get() != 0) {
        throw new AssertionError("b3 run " + run + " early OOB");
      }
      if (b.length() != 32) {
        throw new AssertionError("b3 run " + run + " length=" + b.length());
      }
      for (int i = 0; i < 32; i++) {
        if (b.readInt8(i) != (byte) (base + i)) {
          throw new AssertionError("b3 run " + run + " low corrupted at " + i);
        }
      }
      ByteArray grown = b.resize(64);
      if (grown.length() != 64) {
        throw new AssertionError("b3 run " + run + " regrow length");
      }
      for (int i = 32; i < 64; i++) {
        if (grown.readInt8(i) != 0) {
          throw new AssertionError(
              "b3 run " + run + " tail dirtied at " + i);
        }
      }
      if (RtsSwitchPoints.isNoPinOrShrink()) {
        throw new AssertionError("b3 run " + run + " guard survived shrink()");
      }
    }
    check("b3 1000 transition runs tail-conserved", true);
  }

  // ------------------------------------------------------------------
  // B4 transition: narrow cover CAS vs plain writes on one cover word.
  //
  // 300 runs, fixed seed. Each run resets the guard, then races a plain
  // writer on lane 1 against 500 successful narrow CAS increments on lane
  // 0 (same 32-bit cover). The first heap cover step invalidates; neither
  // lane may lose an update and neighbors stay zero.
  // ------------------------------------------------------------------

  private static void b4NarrowCoverTransition() throws Throwable {
    for (int run = 0; run < 300; run++) {
      RtsSwitchPoints.resetForTests();
      ByteArray a = new ByteArray(8);
      a.writeInt32(0, 0);
      AtomicReference<Throwable> fault = new AtomicReference<>();
      Thread plain = new Thread(() -> {
        try {
          for (int k = 0; k < 500; k++) {
            a.writeInt8(1, (byte) k);
          }
        } catch (Throwable thrown) {
          fault.compareAndSet(null, thrown);
        }
      });
      plain.setDaemon(true);
      Thread cas = new Thread(() -> {
        try {
          int expected = 0;
          int completed = 0;
          for (int attempts = 0; completed < 500 && attempts < 100_000; attempts++) {
            long witness = NarrowByteArrayCasOps.casInt8(a, 0, expected, (expected + 1) & 0xFF);
            if ((byte) witness == (byte) expected) {
              completed++;
              expected = (expected + 1) & 0xFF;
            } else {
              expected = ((byte) witness) & 0xFF;
            }
          }
          if (completed != 500) {
            throw new AssertionError("cas bounded attempts exhausted at " + completed);
          }
        } catch (Throwable thrown) {
          fault.compareAndSet(null, thrown);
        }
      });
      cas.setDaemon(true);
      plain.start();
      cas.start();
      plain.join(30_000);
      cas.join(30_000);
      if (fault.get() != null) {
        throw new AssertionError("b4 run " + run + " fault", fault.get());
      }
      if (plain.isAlive() || cas.isAlive()) {
        throw new AssertionError("b4 run " + run + " stuck");
      }
      if (RtsSwitchPoints.isNoPinOrShrink()) {
        throw new AssertionError("b4 run " + run + " guard survived heap cas");
      }
      if (a.readInt8(1) != (byte) 499) {
        throw new AssertionError("b4 run " + run + " plain lane lost");
      }
      if (a.readInt8(0) != (byte) 500) {
        throw new AssertionError("b4 run " + run + " cas lane lost");
      }
      if (a.readInt8(2) != 0 || a.readInt8(3) != 0) {
        throw new AssertionError("b4 run " + run + " neighbor clobbered");
      }
    }
    check("b4 300 transition runs cover-coherent", true);
  }

  // ------------------------------------------------------------------
  // Disjoint fast lanes: 8 threads own one byte lane of every 8-byte word
  // (512 bytes, 20k iters) plus mixed-width int16 lanes sharing words.
  // Fast stores are single-width segment stores (never words[] RMW), so no
  // cross-lane pollution is possible; the Wave 4 litmus re-runs here with
  // the guard live to prove it.
  // ------------------------------------------------------------------

  private static void disjointFastLanes() throws Throwable {
    RtsSwitchPoints.resetForTests();
    ByteArray a = new ByteArray(512);
    int writers = 8;
    int iters = 20_000;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(writers);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    for (int t = 0; t < writers; t++) {
      int lane = t;
      Thread th = new Thread(() -> {
        try {
          start.await();
          for (int k = 0; k < iters; k++) {
            byte v = (byte) ((lane << 4) | (k & 0x0F));
            for (int base = lane; base < 512; base += 8) {
              a.writeInt8(base, v);
            }
            for (int base = 0; base + 2 <= 512; base += 16) {
              int v16 = (lane << 12) | (((k >>> 4) & 0x0F) << 8)
                  | (lane << 4) | (k & 0x0F);
              a.writeInt16(base + 8 + (lane % 4) * 2, (short) v16);
            }
          }
        } catch (Throwable thrown) {
          fault.compareAndSet(null, thrown);
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    if (!done.await(120, TimeUnit.SECONDS)) {
      throw new AssertionError("disjoint writers stuck");
    }
    if (fault.get() != null) {
      throw new AssertionError("disjoint fault", fault.get());
    }
    if (RtsSwitchPoints.isNoPinOrShrink()) {
      // Expected: no pin/shrink anywhere in this leg; retained as an
      // explicit transition assert (fast path served every op).
    } else {
      throw new AssertionError("disjoint leg lost the guard");
    }
    byte[] got = new byte[512];
    for (int i = 0; i < 512; i++) {
      got[i] = a.readInt8(i);
    }
    boolean lanesClean = true;
    for (int i = 0; i < 512; i++) {
      int owner = i % 8;
      int hi = (got[i] >>> 4) & 0x0F;
      int pos = i % 16;
      if (pos < 8) {
        if (hi != owner) {
          lanesClean = false;
          break;
        }
      } else {
        int g = (pos - 8) / 2;
        if (hi != owner && hi != g && hi != g + 4) {
          lanesClean = false;
          break;
        }
      }
    }
    check("disjoint fast lanes clean", lanesClean);
  }

  // ------------------------------------------------------------------
  // W13-fix P1: disjoint sub-word clobber stress.
  //
  // Thread A hammers ba.writeInt8(0, v) on the lock-free fast path while
  // thread B concurrently runs ba.writeBytes(1, pattern[0..15]) over bytes
  // 1..15 of the same 16-byte array: byte 0 shares words[0] with B's bytes
  // 1..7 (and words[1] holds bytes 8..15) at disjoint indices. Every heap
  // store is an exact-width segment lane (never a whole-word RMW), so no
  // store can overwrite a neighboring byte: A's immediate read-back must
  // always observe its own value, B's read-back must always observe the
  // pattern, and the final image is exact. 60k iterations per thread.
  // ------------------------------------------------------------------

  private static void disjointSubWordClobberStress() throws Throwable {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(16);
    byte[] pattern = new byte[15];
    for (int j = 0; j < 15; j++) {
      pattern[j] = (byte) (0xA0 + j);
    }
    int iters = 60_000;
    AtomicReference<Throwable> fault = new AtomicReference<>();
    CountDownLatch start = new CountDownLatch(1);
    Thread writer = new Thread(() -> {
      try {
        start.await();
        for (int k = 0; k < iters; k++) {
          byte v = (byte) k;
          ba.writeInt8(0, v);
          byte got = ba.readInt8(0);
          if (got != v) {
            throw new AssertionError(
                "byte 0 clobbered at iter " + k + ": wrote " + v + " read " + got);
          }
        }
      } catch (Throwable t) {
        fault.compareAndSet(null, t);
      }
    });
    writer.setDaemon(true);
    Thread bulk = new Thread(() -> {
      try {
        start.await();
        for (int k = 0; k < iters; k++) {
          ba.writeBytes(1, pattern);
          for (int j = 0; j < 15; j++) {
            byte got = ba.readInt8(1 + j);
            if (got != pattern[j]) {
              throw new AssertionError(
                  "byte " + (1 + j) + " clobbered at iter " + k + ": read " + got);
            }
          }
        }
      } catch (Throwable t) {
        fault.compareAndSet(null, t);
      }
    });
    bulk.setDaemon(true);
    writer.start();
    bulk.start();
    start.countDown();
    writer.join(120_000);
    bulk.join(120_000);
    if (fault.get() != null) {
      throw new AssertionError("disjoint sub-word fault", fault.get());
    }
    if (writer.isAlive() || bulk.isAlive()) {
      throw new AssertionError("disjoint sub-word stuck");
    }
    // No pin/shrink ran anywhere in this leg: the guard must still hold,
    // proving every op above took the lock-free fast path.
    check("disjoint sub-word guard live", RtsSwitchPoints.isNoPinOrShrink());
    check("disjoint sub-word byte 0 exact", ba.readInt8(0) == (byte) (iters - 1));
    boolean bulkExact = true;
    for (int j = 0; j < 15; j++) {
      if (ba.readInt8(1 + j) != pattern[j]) {
        bulkExact = false;
      }
    }
    check("disjoint sub-word bytes 1..15 exact", bulkExact);
  }

  // ------------------------------------------------------------------
  // W13-fix P1: registered-carrier lifecycle race.
  //
  // A carrier thread registered via RtsSwitchPoints.registerSingleCarrier
  // (the same registration Scheduler.bindCarrier(0) installs) hammers
  // ba.writeInt8 while a second thread simulates an off-carrier
  // callback/embedder: it invalidates the single-capability speculation and
  // then pins (phase P) or shrinks (phase S) the array mid-burst. Every
  // fast op enrolls in the striped epoch, so pin()/shrink() drain the
  // in-flight stores before the pin-copy/shrink-zero: phase P ends with
  // zero lost updates (every byte equals the writer's last value) and phase
  // S ends with zero shrink-tail resurrections (the dropped tail reads all
  // zero although pre-shrink stores to it were in flight during the zero).
  // An unenrolled (Tier-0-bypass) store would land in abandoned heap
  // storage after the pin-copy or after the shrink-zero and fail loudly.
  // ------------------------------------------------------------------

  private static void registeredCarrierLifecycleRace() throws Throwable {
    registeredCarrierPinRace();
    registeredCarrierShrinkRace();
  }

  private static void registeredCarrierPinRace() throws Throwable {
    int rounds = 300;
    for (int round = 0; round < rounds; round++) {
      RtsSwitchPoints.resetForTests();
      final int tag = round;
      ByteArray ba = new ByteArray(512);
      AtomicReference<Throwable> fault = new AtomicReference<>();
      AtomicBoolean started = new AtomicBoolean(false);
      Thread writer = new Thread(() -> {
        try {
          RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
          try {
            started.set(true);
            // Single pass with a round-unique pattern: each byte is written
            // exactly once, so a store lost to the racing pin-copy cannot
            // be healed by a later pass and is always detected below. The
            // periodic yields widen the race window (a descheduled carrier
            // resumes its in-flight store later); the epoch drain in pin()
            // retires enrolled stores first, so an exact image always
            // remains. The pass is long enough (512 stores plus yields) to
            // overlap the invalidator's safepoints with high probability.
            for (int i = 0; i < 512; i++) {
              ba.writeInt8(i, (byte) (tag + i));
              if ((i & 63) == 63) {
                Thread.yield();
              }
            }
          } finally {
            RtsSwitchPoints.clearSingleCarrier(Thread.currentThread());
          }
        } catch (Throwable t) {
          fault.compareAndSet(null, t);
        }
      });
      writer.setDaemon(true);
      Thread inval = new Thread(() -> {
        try {
          while (!started.get()) {
            Thread.onSpinWait();
          }
          // Off-carrier callback: end single-capability speculation, then
          // pin mid-burst (pin() itself also ends no-pin-or-shrink and
          // drains the epoch before copying heap words to native).
          RtsSwitchPoints.invalidateSingleCapability();
          ba.pin();
        } catch (Throwable t) {
          fault.compareAndSet(null, t);
        }
      });
      inval.setDaemon(true);
      writer.start();
      inval.start();
      writer.join(30_000);
      inval.join(30_000);
      if (fault.get() != null) {
        throw new AssertionError("pin race round " + round + " fault", fault.get());
      }
      if (writer.isAlive() || inval.isAlive()) {
        throw new AssertionError("pin race round " + round + " stuck");
      }
      for (int i = 0; i < 512; i++) {
        if (ba.readInt8(i) != (byte) (round + i)) {
          throw new AssertionError(
              "pin race round " + round + " lost update at " + i);
        }
      }
      if (RtsSwitchPoints.isNoPinOrShrink()) {
        throw new AssertionError("pin race round " + round + " guard survived pin()");
      }
    }
    check("registered-carrier pin race: 300 rounds zero lost updates", true);
  }

  private static void registeredCarrierShrinkRace() throws Throwable {
    int rounds = 100;
    for (int round = 0; round < rounds; round++) {
      RtsSwitchPoints.resetForTests();
      ByteArray ba = new ByteArray(64);
      byte[] last = new byte[64];
      AtomicReference<Throwable> fault = new AtomicReference<>();
      AtomicBoolean stop = new AtomicBoolean(false);
      Thread writer = new Thread(() -> {
        try {
          RtsSwitchPoints.registerSingleCarrier(Thread.currentThread());
          try {
            // Continuous full-range burst; the shrink below cuts the range
            // to [0, 32), after which out-of-range writes throw and the
            // writer restricts itself to the live prefix. Nothing ever
            // writes the dropped tail again, so any post-zero store to it
            // (a shrink-tail resurrection) persists and is detected below.
            int limit = 64;
            byte v = 0;
            while (!stop.get()) {
              v++;
              for (int i = 0; i < limit; i++) {
                try {
                  ba.writeInt8(i, (byte) (v + i));
                  last[i] = (byte) (v + i);
                  // Widen the race window: a descheduled carrier resumes
                  // its in-flight store later (the resurrection the epoch
                  // drain in shrink() must prevent).
                  if ((i & 63) == 63) {
                    Thread.yield();
                  }
                } catch (IndexOutOfBoundsException shrunk) {
                  limit = 32;
                  break;
                }
              }
            }
          } finally {
            RtsSwitchPoints.clearSingleCarrier(Thread.currentThread());
          }
        } catch (Throwable t) {
          fault.compareAndSet(null, t);
        }
      });
      writer.setDaemon(true);
      Thread inval = new Thread(() -> {
        try {
          // Strike mid-burst: the writer has been hammering long enough to
          // hold in-flight fast stores when the shrink lands.
          Thread.sleep(2);
          // Off-carrier callback: end single-capability speculation, then
          // shrink mid-burst (shrink() itself also ends no-pin-or-shrink
          // and drains the epoch before zeroing the dropped tail).
          RtsSwitchPoints.invalidateSingleCapability();
          ba.shrink(32);
          stop.set(true);
        } catch (Throwable t) {
          fault.compareAndSet(null, t);
        }
      });
      inval.setDaemon(true);
      writer.start();
      inval.start();
      writer.join(30_000);
      inval.join(30_000);
      if (fault.get() != null) {
        throw new AssertionError("shrink race round " + round + " fault", fault.get());
      }
      if (writer.isAlive() || inval.isAlive()) {
        throw new AssertionError("shrink race round " + round + " stuck");
      }
      if (ba.length() != 32) {
        throw new AssertionError("shrink race round " + round + " length=" + ba.length());
      }
      for (int i = 0; i < 32; i++) {
        if (ba.readInt8(i) != last[i]) {
          throw new AssertionError(
              "shrink race round " + round + " lost update at " + i);
        }
      }
      // The tail is out of logical bounds now; payload() snapshots the full
      // storage capacity (shrink keeps capacity, zeroing the dropped tail),
      // so any nonzero byte here is a store that landed after the zero.
      byte[] tail = ba.payload();
      for (int i = 32; i < 64; i++) {
        if (tail[i] != 0) {
          throw new AssertionError(
              "shrink race round " + round + " tail resurrected at " + i);
        }
      }
      if (RtsSwitchPoints.isNoPinOrShrink()) {
        throw new AssertionError("shrink race round " + round + " guard survived shrink()");
      }
    }
    check("registered-carrier shrink race: 100 rounds zero loss, zero resurrection", true);
  }

  // ------------------------------------------------------------------
  // Warm fast-vs-slow throughput report (ns/op, informational).
  // ------------------------------------------------------------------

  private static void throughputReport() {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(4_096);
    ByteArray dst = new ByteArray(4_096);
    for (int i = 0; i < 4_096; i++) {
      ba.writeInt8(i, (byte) (i * 31 + 7));
      dst.writeInt8(i, (byte) 0);
    }
    // Warmup on the fast path (scalars and both bulk shapes).
    long warm = 0;
    for (int k = 0; k < 200_000; k++) {
      ba.writeInt8(k & 0xFFF, (byte) k);
      warm += ba.readInt8(k & 0xFFF);
    }
    for (int k = 0; k < 1_000; k++) {
      ByteArray.copy(ba, 0, dst, 0, 4_096);
      warm += ByteArray.compare(ba, 0, dst, 0, 4_096);
    }
    sink = warm;
    check("guard true during fast bench", RtsSwitchPoints.isNoPinOrShrink());

    final int iters = 2_000_000;
    double fastRead = bestOf(3, iters, () -> {
      long s = 0;
      for (int k = 0; k < iters; k++) {
        s += ba.readInt8(k & 0xFFF);
      }
      return s;
    });
    double fastWrite = bestOf(3, iters, () -> {
      for (int k = 0; k < iters; k++) {
        ba.writeInt8(k & 0xFFF, (byte) k);
      }
      return 0L;
    });
    double fastCopy = bestOf(3, 2_000, () -> {
      for (int k = 0; k < 2_000; k++) {
        ByteArray.copy(ba, 0, dst, 0, 4_096);
      }
      return 0L;
    });
    double fastCompare = bestOf(3, 2_000, () -> {
      long m = 0;
      for (int k = 0; k < 2_000; k++) {
        m += ByteArray.compare(ba, 0, dst, 0, 4_096);
      }
      return m;
    });

    // Same loops on the exact D2 slow path over the SAME heap segments: kill
    // the guard with an unrelated pin so ba/dst stay unpinned (apples to
    // apples; a pinned-direct comparison would measure segment kind, not
    // locking).
    new ByteArray(8).pin();
    check("guard false during slow bench", !RtsSwitchPoints.isNoPinOrShrink());
    warm = 0;
    for (int k = 0; k < 200_000; k++) {
      ba.writeInt8(k & 0xFFF, (byte) k);
      warm += ba.readInt8(k & 0xFFF);
    }
    for (int k = 0; k < 1_000; k++) {
      ByteArray.copy(ba, 0, dst, 0, 4_096);
      warm += ByteArray.compare(ba, 0, dst, 0, 4_096);
    }
    sink = warm;
    double slowRead = bestOf(3, iters, () -> {
      long s = 0;
      for (int k = 0; k < iters; k++) {
        s += ba.readInt8(k & 0xFFF);
      }
      return s;
    });
    double slowWrite = bestOf(3, iters, () -> {
      for (int k = 0; k < iters; k++) {
        ba.writeInt8(k & 0xFFF, (byte) k);
      }
      return 0L;
    });
    double slowCopy = bestOf(3, 2_000, () -> {
      for (int k = 0; k < 2_000; k++) {
        ByteArray.copy(ba, 0, dst, 0, 4_096);
      }
      return 0L;
    });
    double slowCompare = bestOf(3, 2_000, () -> {
      long m = 0;
      for (int k = 0; k < 2_000; k++) {
        m += ByteArray.compare(ba, 0, dst, 0, 4_096);
      }
      return m;
    });

    System.out.println(String.format(
        "w13-perf readInt8 fast=%.2fns/op slow=%.2fns/op", fastRead, slowRead));
    System.out.println(String.format(
        "w13-perf writeInt8 fast=%.2fns/op slow=%.2fns/op", fastWrite, slowWrite));
    System.out.println(String.format(
        "w13-perf copy4096 fast=%.2fns/op slow=%.2fns/op", fastCopy, slowCopy));
    System.out.println(String.format(
        "w13-perf compare4096 fast=%.2fns/op slow=%.2fns/op", fastCompare, slowCompare));
    check("throughput loops executed", fastRead > 0 && slowCompare > 0);
  }

  /**
   * Best-of-{@code rounds} per-op nanoseconds for one loop body (suppresses
   * one-off compilation stalls so the report compares steady states). The
   * body result lands in {@link #sink} so loops are never eliminated.
   */
  private static double bestOf(int rounds, int ops, java.util.function.LongSupplier body) {
    double best = Double.MAX_VALUE;
    for (int r = 0; r < rounds; r++) {
      long t0 = System.nanoTime();
      sink = body.getAsLong();
      best = Math.min(best, (double) (System.nanoTime() - t0) / ops);
    }
    return best;
  }
}
