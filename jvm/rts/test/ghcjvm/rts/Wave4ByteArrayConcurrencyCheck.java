// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 4 acceptance: unpinned {@code ByteArray} fast path (W4-3) plus
 * concurrency census / fiber registration and uncontended {@code MVar}
 * paths (W4-6).
 *
 * <p>Positive legs: aligned and unaligned {@code compare}, {@code copy},
 * {@code setRange}, and scalar lanes across sizes {@code 0, 1, 7, 8, 9, 63,
 * 64, 65, 4096} against a byte-array reference model; high-churn
 * {@code fork} + {@code listThreads#} + {@code MVar} synchronization with
 * exact census assertions (spawn order, canonical holders, snapshot
 * stability, DONE handling).
 *
 * <p>Negative and concurrency-regression legs (the standing
 * {@code ByteArrayConcurrencyCheck} replacement — no such file exists in the
 * tree): disjoint sub-word write litmus (no read-modify-write tears),
 * concurrent {@code pin()} vs writes on the same array (every acknowledged
 * write preserved), concurrent {@code shrinkMutableByteArray#} vs accesses
 * (no out-of-bounds read/write; the dropped tail stays zero across an
 * in-capacity regrow), overlapping self-copy vs {@code pin()} (applied
 * exactly once), and out-of-bounds / frozen refusal checks.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave4ByteArrayConcurrencyCheck}.
 */
public final class Wave4ByteArrayConcurrencyCheck {
  private Wave4ByteArrayConcurrencyCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectThrow(
      String name, Class<? extends Throwable> want, Runnable body) {
    try {
      body.run();
    } catch (Throwable t) {
      check(name, want.isInstance(t),
          "want " + want.getSimpleName() + " got " + t);
      return;
    }
    check(name, false, "no throw, want " + want.getSimpleName());
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      scalarFunctional();
    } catch (Throwable t) {
      check("wave4-scalar-ran", false, t.toString());
    }
    try {
      bulkFunctional();
    } catch (Throwable t) {
      check("wave4-bulk-ran", false, t.toString());
    }
    try {
      negativeLegs();
    } catch (Throwable t) {
      check("wave4-negative-ran", false, t.toString());
    }
    try {
      disjointSubWordLitmus();
    } catch (Throwable t) {
      check("wave4-disjoint-ran", false, t.toString());
    }
    try {
      pinVsWritesLitmus();
    } catch (Throwable t) {
      check("wave4-pin-ran", false, t.toString());
    }
    try {
      shrinkVsAccessLitmus();
    } catch (Throwable t) {
      check("wave4-shrink-ran", false, t.toString());
    }
    try {
      selfCopyPinRace();
    } catch (Throwable t) {
      check("wave4-selfcopy-ran", false, t.toString());
    }
    try {
      censusChurn();
    } catch (Throwable t) {
      check("wave4-census-ran", false, t.toString());
    }
    try {
      mvarFastPaths();
    } catch (Throwable t) {
      check("wave4-mvar-ran", false, t.toString());
    }
    try {
      mvarConcurrentStress();
    } catch (Throwable t) {
      check("wave4-mvar-stress-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ------------------------------------------------------------------
  // Reference model helpers.
  // ------------------------------------------------------------------

  private static final int[] SIZES = {0, 1, 7, 8, 9, 63, 64, 65, 4096};

  /** Deterministic fill: xorshift32 over the index, one byte per cell. */
  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    int x = 0x9E3779B9 ^ seed;
    for (int i = 0; i < n; i++) {
      x ^= x << 13;
      x ^= x >>> 17;
      x ^= x << 5;
      out[i] = (byte) (x >>> 11);
    }
    return out;
  }

  private static ByteArray ofBytes(byte[] model) {
    ByteArray a = new ByteArray(model.length);
    for (int i = 0; i < model.length; i++) {
      a.writeInt8(i, model[i]);
    }
    return a;
  }

  private static byte[] snapshot(ByteArray a) {
    byte[] out = new byte[a.length()];
    for (int i = 0; i < out.length; i++) {
      out[i] = a.readInt8(i);
    }
    return out;
  }

  private static int memcmp(byte[] a, int aOff, byte[] b, int bOff, int n) {
    for (int i = 0; i < n; i++) {
      int d = (a[aOff + i] & 0xff) - (b[bOff + i] & 0xff);
      if (d != 0) {
        return d;
      }
    }
    return 0;
  }

  // ------------------------------------------------------------------
  // Positive: scalar lanes vs reference.
  // ------------------------------------------------------------------

  private static void scalarFunctional() {
    for (int n : SIZES) {
      byte[] model = pattern(n, n + 1);
      ByteArray a = ofBytes(model);
      check("scalar-snap-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
      // Unaligned 16-bit lanes.
      for (int i = 0; i + 2 <= n; i++) {
        int want = ByteBuffer.wrap(model, i, 2).order(ByteOrder.LITTLE_ENDIAN).getShort();
        check("scalar-i16-" + n + "-" + i, a.readInt16(i) == want,
            "n=" + n + " i=" + i);
      }
      // Aligned and unaligned 32-bit lanes.
      for (int i = 0; i + 4 <= n; i++) {
        int want = ByteBuffer.wrap(model, i, 4).order(ByteOrder.LITTLE_ENDIAN).getInt();
        check("scalar-i32-" + n + "-" + i, a.readInt32(i) == want,
            "n=" + n + " i=" + i);
      }
      // Aligned and unaligned 64-bit lanes.
      for (int i = 0; i + 8 <= n; i++) {
        long want = ByteBuffer.wrap(model, i, 8).order(ByteOrder.LITTLE_ENDIAN).getLong();
        check("scalar-i64-" + n + "-" + i, a.readInt64(i) == want,
            "n=" + n + " i=" + i);
      }
      // Float / double round trips at every legal offset.
      for (int i = 0; i + 4 <= n; i++) {
        float f = Float.intBitsToFloat(0x3F800000 + i);
        a.writeFloat(i, f);
        model[i] = (byte) Float.floatToRawIntBits(f);
        model[i + 1] = (byte) (Float.floatToRawIntBits(f) >>> 8);
        model[i + 2] = (byte) (Float.floatToRawIntBits(f) >>> 16);
        model[i + 3] = (byte) (Float.floatToRawIntBits(f) >>> 24);
        check("scalar-f32-" + n + "-" + i, a.readFloat(i) == f,
            "n=" + n + " i=" + i);
      }
      for (int i = 0; i + 8 <= n; i++) {
        double v = Double.longBitsToDouble(0x3FF0000000000000L + i);
        a.writeDouble(i, v);
        long bits = Double.doubleToRawLongBits(v);
        for (int j = 0; j < 8; j++) {
          model[i + j] = (byte) (bits >>> (8 * j));
        }
        check("scalar-f64-" + n + "-" + i, a.readDouble(i) == v,
            "n=" + n + " i=" + i);
      }
      check("scalar-final-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
      // Scalar writes at every offset, verified through the word lanes too.
      for (int i = 0; i < n; i++) {
        a.writeInt8(i, (byte) (i * 31 + 7));
        model[i] = (byte) (i * 31 + 7);
      }
      check("scalar-write8-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
      for (int i = 0; i + 2 <= n; i++) {
        a.writeInt16(i, (short) (i * 257 + 13));
        ByteBuffer.wrap(model, i, 2).order(ByteOrder.LITTLE_ENDIAN)
            .putShort((short) (i * 257 + 13));
      }
      check("scalar-write16-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
      for (int i = 0; i + 4 <= n; i++) {
        a.writeInt32(i, i * 0x01010101 + 0x55);
        ByteBuffer.wrap(model, i, 4).order(ByteOrder.LITTLE_ENDIAN)
            .putInt(i * 0x01010101 + 0x55);
      }
      check("scalar-write32-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
      for (int i = 0; i + 8 <= n; i++) {
        a.writeInt64(i, i * 0x0101010101010101L + 0x33);
        ByteBuffer.wrap(model, i, 8).order(ByteOrder.LITTLE_ENDIAN)
            .putLong(i * 0x0101010101010101L + 0x33);
      }
      check("scalar-write64-" + n, Arrays.equals(snapshot(a), model),
          "n=" + n);
    }
  }

  // ------------------------------------------------------------------
  // Positive: bulk compare / copy / set vs reference.
  // ------------------------------------------------------------------

  private static void bulkFunctional() {
    for (int n : SIZES) {
      byte[] ma = pattern(n, 11);
      byte[] mb = pattern(n, 77);
      ByteArray a = ofBytes(ma);
      ByteArray b = ofBytes(mb);
      int[][] spans = {{0, 0}, {0, 1}, {0, n}, {1, Math.max(0, n - 1)},
          {n / 2, n - n / 2}, {Math.max(0, n - 3), Math.min(3, n)}};
      for (int[] sp : spans) {
        int off = Math.min(sp[0], n);
        int len = Math.min(sp[1], n - off);
        int want = memcmp(ma, off, mb, off, len);
        int got = ByteArray.compare(a, off, b, off, len);
        check("bulk-cmp-" + n + "-" + off + "-" + len,
            Integer.signum(got) == Integer.signum(want),
            "n=" + n + " want=" + want + " got=" + got);
        // Unaligned cross offsets.
        int offB = Math.min(off + 1, n);
        int lenB = Math.min(len, n - offB);
        int wantU = memcmp(ma, off, mb, offB, lenB);
        int gotU = ByteArray.compare(a, off, b, offB, lenB);
        check("bulk-cmp-u-" + n + "-" + off + "-" + lenB,
            Integer.signum(gotU) == Integer.signum(wantU),
            "n=" + n + " want=" + wantU + " got=" + gotU);
        // Copy (including self-overlap) vs System.arraycopy.
        byte[] expect = ma.clone();
        System.arraycopy(ma, off, expect, offB, lenB);
        ByteArray c = ofBytes(ma);
        ByteArray.copy(c, off, c, offB, lenB);
        check("bulk-copy-self-" + n + "-" + off + "-" + lenB,
            Arrays.equals(snapshot(c), expect), "n=" + n);
        byte[] expectD = mb.clone();
        System.arraycopy(ma, off, expectD, offB, lenB);
        ByteArray d = ofBytes(mb);
        ByteArray.copy(ofBytes(ma), off, d, offB, lenB);
        check("bulk-copy-cross-" + n + "-" + off + "-" + lenB,
            Arrays.equals(snapshot(d), expectD), "n=" + n);
        // Set vs Arrays.fill.
        byte[] expectS = ma.clone();
        Arrays.fill(expectS, off, off + len, (byte) 0xA5);
        ByteArray e = ofBytes(ma);
        e.setRange(off, len, (byte) 0xA5);
        check("bulk-set-" + n + "-" + off + "-" + len,
            Arrays.equals(snapshot(e), expectS), "n=" + n);
      }
      // Frozen source compares and copies identically.
      ByteArray fa = ofBytes(ma).freeze();
      int full = n == 0 ? 0 : n;
      check("bulk-frozen-cmp-" + n,
          Integer.signum(ByteArray.compare(fa, 0, b, 0, full))
              == Integer.signum(memcmp(ma, 0, mb, 0, full)),
          "n=" + n);
    }
  }

  // ------------------------------------------------------------------
  // Negative legs: bounds and frozen refusals.
  // ------------------------------------------------------------------

  private static void negativeLegs() {
    ByteArray a = ofBytes(pattern(16, 5));
    expectThrow("neg-r8-oob", IndexOutOfBoundsException.class,
        () -> a.readInt8(16));
    expectThrow("neg-r8-neg", IndexOutOfBoundsException.class,
        () -> a.readInt8(-1));
    expectThrow("neg-w8-oob", IndexOutOfBoundsException.class,
        () -> a.writeInt8(16, (byte) 1));
    expectThrow("neg-r16-oob", IndexOutOfBoundsException.class,
        () -> a.readInt16(15));
    expectThrow("neg-w16-oob", IndexOutOfBoundsException.class,
        () -> a.writeInt16(15, (short) 1));
    expectThrow("neg-r32-oob", IndexOutOfBoundsException.class,
        () -> a.readInt32(13));
    expectThrow("neg-w32-oob", IndexOutOfBoundsException.class,
        () -> a.writeInt32(13, 1));
    expectThrow("neg-r64-oob", IndexOutOfBoundsException.class,
        () -> a.readInt64(9));
    expectThrow("neg-w64-oob", IndexOutOfBoundsException.class,
        () -> a.writeInt64(9, 1L));
    expectThrow("neg-rf32-oob", IndexOutOfBoundsException.class,
        () -> a.readFloat(13));
    expectThrow("neg-wf32-oob", IndexOutOfBoundsException.class,
        () -> a.writeFloat(13, 1.0f));
    expectThrow("neg-rf64-oob", IndexOutOfBoundsException.class,
        () -> a.readDouble(9));
    expectThrow("neg-wf64-oob", IndexOutOfBoundsException.class,
        () -> a.writeDouble(9, 1.0));
    expectThrow("neg-cmp-n", IndexOutOfBoundsException.class,
        () -> ByteArray.compare(a, 0, a, 0, -1));
    expectThrow("neg-cmp-oob", IndexOutOfBoundsException.class,
        () -> ByteArray.compare(a, 0, a, 15, 2));
    expectThrow("neg-copy-n", IndexOutOfBoundsException.class,
        () -> ByteArray.copy(a, 0, a, 0, -1));
    expectThrow("neg-copy-oob", IndexOutOfBoundsException.class,
        () -> ByteArray.copy(a, 0, a, 15, 2));
    expectThrow("neg-set-len", IndexOutOfBoundsException.class,
        () -> a.setRange(0, -1, (byte) 0));
    expectThrow("neg-set-oob", IndexOutOfBoundsException.class,
        () -> a.setRange(15, 2, (byte) 0));
    expectThrow("neg-shrink-grow", IndexOutOfBoundsException.class,
        () -> a.shrink(17));
    expectThrow("neg-resize-neg", IndexOutOfBoundsException.class,
        () -> a.resize(-1));
    ByteArray frozen = ofBytes(pattern(8, 9)).freeze();
    expectThrow("neg-frozen-w8", IllegalStateException.class,
        () -> frozen.writeInt8(0, (byte) 1));
    expectThrow("neg-frozen-w16", IllegalStateException.class,
        () -> frozen.writeInt16(0, (short) 1));
    expectThrow("neg-frozen-w32", IllegalStateException.class,
        () -> frozen.writeInt32(0, 1));
    expectThrow("neg-frozen-w64", IllegalStateException.class,
        () -> frozen.writeInt64(0, 1L));
    expectThrow("neg-frozen-set", IllegalStateException.class,
        () -> frozen.setRange(0, 1, (byte) 1));
    expectThrow("neg-frozen-shrink", IllegalStateException.class,
        () -> frozen.shrink(4));
    ByteArray dst = ofBytes(pattern(8, 3)).freeze();
    expectThrow("neg-frozen-copy-dst", IllegalStateException.class,
        () -> ByteArray.copy(a, 0, dst, 0, 8));
    // Frozen + out-of-bounds still refuses frozen first (slow-path precedence).
    expectThrow("neg-frozen-oob", IllegalStateException.class,
        () -> frozen.writeInt8(99, (byte) 1));
  }

  // ------------------------------------------------------------------
  // Concurrency regression B1: disjoint sub-word writes never tear.
  //
  // Eight threads each own one byte lane of every 8-byte word (512 bytes).
  // Every store is exactly-sized, so a final byte must carry its owner's
  // high nibble even though lanes share 64-bit words.
  // ------------------------------------------------------------------

  private static void disjointSubWordLitmus() throws Exception {
    int bytes = 512;
    ByteArray a = new ByteArray(bytes);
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
            for (int base = lane; base < bytes; base += 8) {
              a.writeInt8(base, v);
            }
            // Mixed-width disjoint lanes sharing the same words. Both bytes
            // of each int16 carry the lane id in their high nibble, so any
            // cross-lane pollution is detectable.
            for (int base = 0; base + 2 <= bytes; base += 16) {
              int v16 = (lane << 12) | (((k >>> 4) & 0x0F) << 8)
                  | (lane << 4) | (k & 0x0F);
              a.writeInt16(base + 8 + (lane % 4) * 2, (short) v16);
            }
          }
        } catch (Throwable th2) {
          fault.compareAndSet(null, th2);
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    done.await();
    check("disjoint-no-fault", fault.get() == null,
        String.valueOf(fault.get()));
    byte[] got = snapshot(a);
    // Every byte is written by its int8 owner (high nibble == i % 8) and,
    // for the second half of each 16-byte block, additionally by the two
    // int16 writers sharing that pair (high nibble in {g, g + 4}). Any other
    // high nibble is cross-lane pollution from a torn read-modify-write.
    boolean lanesClean = true;
    for (int i = 0; i < bytes; i++) {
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
    check("disjoint-lanes-clean", lanesClean, "cross-lane pollution");
  }

  // ------------------------------------------------------------------
  // Concurrency regression B2: pin() vs writes — no lost writes.
  //
  // Phased (deterministic): writers join, then pin; the native view must
  // carry every completed write. Racy: pin racing with writers must stay
  // in-bounds and consistent, and writes after pin must be visible through
  // migrateFromPin.
  // ------------------------------------------------------------------

  private static void pinVsWritesLitmus() throws Exception {
    // Deterministic phase.
    ByteArray a = new ByteArray(256);
    int writers = 4;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(writers);
    for (int t = 0; t < writers; t++) {
      int base = t * 64;
      Thread th = new Thread(() -> {
        try {
          start.await();
          for (int i = 0; i < 64; i++) {
            a.writeInt8(base + i, (byte) (base + i));
          }
        } catch (Throwable ignored) {
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    done.await();
    ByteBuffer view = a.pin();
    boolean pinnedFull = true;
    for (int i = 0; i < 256; i++) {
      if (view.get(i) != (byte) i) {
        pinnedFull = false;
        break;
      }
    }
    check("pin-completed-writes-visible", pinnedFull, "lost write across pin()");
    check("pin-flag", a.isPinned(), "isPinned after pin()");
    // Writes after pin route to the native view and come back via migrate.
    for (int i = 0; i < 256; i++) {
      a.writeInt8(i, (byte) (255 - i));
    }
    a.migrateFromPin();
    byte[] back = snapshot(a);
    boolean migrated = true;
    for (int i = 0; i < 256; i++) {
      if (back[i] != (byte) (255 - i)) {
        migrated = false;
        break;
      }
    }
    check("pin-migrate-roundtrip", migrated, "writes lost across migrateFromPin()");
    // Racy phase: pin() on the SAME array racing with disjoint writers.
    // Every write that returns is acknowledged in ack[] by its lane owner;
    // after the race every acknowledged write must be preserved in (or via)
    // the pinned view: pin/unpin transitions copy the full logical span
    // under the same monitor that serializes the writes, so no acknowledged
    // write is ever lost.
    ByteArray b = new ByteArray(256);
    byte[] ack = new byte[256];
    AtomicReference<Throwable> fault = new AtomicReference<>();
    CountDownLatch go = new CountDownLatch(1);
    CountDownLatch writersDone = new CountDownLatch(writers);
    for (int t = 0; t < writers; t++) {
      int lane = t;
      Thread th = new Thread(() -> {
        try {
          go.await();
          for (int k = 0; k < 5_000; k++) {
            for (int i = lane; i < 256; i += 4) {
              byte v = (byte) (k + i);
              b.writeInt8(i, v);
              ack[i] = v;
            }
          }
        } catch (Throwable th2) {
          fault.compareAndSet(null, th2);
        } finally {
          writersDone.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    Thread pinner = new Thread(() -> {
      try {
        go.await();
        for (int k = 0; k < 500; k++) {
          b.pin();
          b.unpin();
        }
      } catch (Throwable th2) {
        fault.compareAndSet(null, th2);
      }
    });
    pinner.setDaemon(true);
    pinner.start();
    go.countDown();
    writersDone.await();
    pinner.join(30_000);
    check("pin-race-no-fault", fault.get() == null,
        String.valueOf(fault.get()));
    check("pin-race-joined", !pinner.isAlive(), "pinner stuck");
    if (b.isPinned()) {
      b.unpin();
    }
    boolean preserved = true;
    int badIdx = -1;
    for (int i = 0; i < 256; i++) {
      if (b.readInt8(i) != ack[i]) {
        preserved = false;
        badIdx = i;
        break;
      }
    }
    check("pin-race-acked-preserved", preserved,
        "acknowledged write lost at " + badIdx);
    // Post-race the array is fully usable (pinned or not).
    for (int i = 0; i < 256; i++) {
      b.writeInt8(i, (byte) (i + 1));
    }
    boolean usable = true;
    for (int i = 0; i < 256; i++) {
      if (b.readInt8(i) != (byte) (i + 1)) {
        usable = false;
        break;
      }
    }
    check("pin-race-usable", usable, "array unusable after pin/write race");
  }

  // ------------------------------------------------------------------
  // Concurrency regression B3: shrink vs accesses — no OOB, tail zeroed.
  // ------------------------------------------------------------------

  private static void shrinkVsAccessLitmus() throws Exception {
    ByteArray a = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      a.writeInt8(i, (byte) (i + 10));
    }
    AtomicReference<Throwable> fault = new AtomicReference<>();
    AtomicInteger unexpected = new AtomicInteger(0);
    AtomicInteger progress = new AtomicInteger(0);
    CountDownLatch go = new CountDownLatch(1);
    Thread writer = new Thread(() -> {
      try {
        go.await();
        int k = 0;
        for (;;) {
          for (int i = 32; i < 64; i++) {
            try {
              a.writeInt8(i, (byte) k);
            } catch (IndexOutOfBoundsException expectedAfterShrink) {
              // Legal only once the shrink has landed.
              if (a.length() == 64) {
                unexpected.incrementAndGet();
              }
              return;
            }
          }
          k++;
          progress.lazySet(k);
          if (k >= 5_000_000) {
            return;
          }
        }
      } catch (Throwable th) {
        fault.compareAndSet(null, th);
      }
    });
    writer.setDaemon(true);
    writer.start();
    go.countDown();
    // Wait until the writer is provably mid-flight, then shrink under it.
    while (progress.get() < 1_000) {
      Thread.onSpinWait();
    }
    a.shrink(32);
    writer.join(30_000);
    check("shrink-writer-done", !writer.isAlive(), "writer stuck");
    check("shrink-race-no-fault", fault.get() == null,
        String.valueOf(fault.get()));
    check("shrink-race-no-early-oob", unexpected.get() == 0,
        "OOB before shrink landed");
    check("shrink-length", a.length() == 32, "length=" + a.length());
    // High region is either the racing pattern or zeros (writer-then-zero
    // vs zero-then-writer are both legal); low region is intact.
    boolean lowIntact = true;
    for (int i = 0; i < 32; i++) {
      if (a.readInt8(i) != (byte) (i + 10)) {
        lowIntact = false;
        break;
      }
    }
    check("shrink-low-intact", lowIntact, "low region corrupted");
    // Post-shrink out-of-bounds accesses throw on the authoritative path.
    expectThrow("shrink-oob-read", IndexOutOfBoundsException.class,
        () -> a.readInt8(32));
    expectThrow("shrink-oob-write", IndexOutOfBoundsException.class,
        () -> a.writeInt8(63, (byte) 1));
    // A shrunk array stays fully functional (slow path) afterwards.
    for (int i = 0; i < 32; i++) {
      a.writeInt32(i % 29, i * 3 + 1);
    }
    check("shrink-slow-usable", a.length() == 32, "length=" + a.length());
    // Regrow in capacity: the shrunk-and-dropped tail [32, 64) must read
    // back as strict zeros. A racing write that passed the old bounds check
    // can never dirty the dropped region: under the Pin monitor the shrink
    // zeroes the tail while every racing write either lands before the
    // shrink (and is zeroed) or throws after it (and stores nothing).
    ByteArray grown = a.resize(64);
    check("shrink-regrow-length", grown.length() == 64,
        "length=" + grown.length());
    boolean tailZero = true;
    int dirtyIdx = -1;
    for (int i = 32; i < 64; i++) {
      if (grown.readInt8(i) != 0) {
        tailZero = false;
        dirtyIdx = i;
        break;
      }
    }
    check("shrink-regrow-tail-zero", tailZero, "dirtied tail byte at " + dirtyIdx);
  }

  // ------------------------------------------------------------------
  // Concurrency regression B4: overlapping self-copy racing pin() applies
  // exactly once. Sequential semantics of copy(a, 0, a, 1, 3) on [1,2,3,4]
  // is [1,1,2,3]; a copy that mutated its source and then re-ran (the P1
  // double-application) would yield [1,1,1,2].
  // ------------------------------------------------------------------

  private static void selfCopyPinRace() throws Exception {
    AtomicReference<Throwable> fault = new AtomicReference<>();
    boolean exact = true;
    String detail = "";
    for (int iter = 0; iter < 200 && exact; iter++) {
      ByteArray a = new ByteArray(4);
      for (int i = 0; i < 4; i++) {
        a.writeInt8(i, (byte) (i + 1));
      }
      CountDownLatch go = new CountDownLatch(1);
      Thread pinner = new Thread(() -> {
        try {
          go.await();
          for (int k = 0; k < 20; k++) {
            a.pin();
            a.unpin();
          }
        } catch (Throwable th) {
          fault.compareAndSet(null, th);
        }
      });
      pinner.setDaemon(true);
      pinner.start();
      go.countDown();
      ByteArray.copy(a, 0, a, 1, 3);
      pinner.join(30_000);
      if (fault.get() != null) {
        exact = false;
        detail = String.valueOf(fault.get());
        break;
      }
      if (pinner.isAlive()) {
        exact = false;
        detail = "pinner stuck at iter " + iter;
        break;
      }
      if (a.isPinned()) {
        a.unpin();
      }
      byte[] got = snapshot(a);
      byte[] want = {1, 1, 2, 3};
      if (!Arrays.equals(got, want)) {
        exact = false;
        detail = "iter " + iter + " got=" + Arrays.toString(got);
      }
    }
    check("selfcopy-pin-no-fault", fault.get() == null,
        String.valueOf(fault.get()));
    check("selfcopy-pin-exactly-once", exact, detail);
  }

  // ------------------------------------------------------------------
  // W4-6: high-churn fork + listThreads# census accuracy.
  // ------------------------------------------------------------------

  private static void censusChurn() {
    Scheduler s = new Scheduler(1);
    int n = 500;
    List<Fiber> fibers = new ArrayList<>(n);
    for (int i = 0; i < n; i++) {
      fibers.add(s.newFiber(0));
    }
    HsArray got = ThreadObserveOps.listThreads(s);
    check("census-size", got.length() == n,
        "want " + n + " got " + got.length());
    check("census-frozen", got.isFrozen(), "not frozen");
    boolean order = true;
    Set<ThreadId> seen = new HashSet<>();
    for (int i = 0; i < n; i++) {
      Object o = got.read(i);
      if (!(o instanceof ThreadId t) || t != ThreadId.forFiber(fibers.get(i))) {
        order = false;
        break;
      }
      if (t.id != i + 1 || !seen.add(t)) {
        order = false;
        break;
      }
    }
    check("census-spawn-order-canonical", order, "order/identity mismatch");
    // Snapshots are stable prefixes: later spawns do not affect old arrays.
    HsArray before = ThreadObserveOps.listThreads(s);
    Fiber extra = s.newFiber(0);
    HsArray after = ThreadObserveOps.listThreads(s);
    check("census-stable-prefix",
        before.length() == n && after.length() == n + 1
            && after.read(n) == ThreadId.forFiber(extra),
        "before=" + before.length() + " after=" + after.length());
    boolean prefix = true;
    for (int i = 0; i < n; i++) {
      if (after.read(i) != before.read(i)) {
        prefix = false;
        break;
      }
    }
    check("census-prefix-eq", prefix, "old entries moved");
    // DONE fibers stay listed while eligible (permitted either way by GHC).
    fibers.get(0).state = FiberState.DONE;
    HsArray withDone = ThreadObserveOps.listThreads(s);
    check("census-done-listed", withDone.length() == n + 1,
        "got " + withDone.length());
    // Churn: many more spawns keep enumeration exact and duplicate-free.
    for (int i = 0; i < 1500; i++) {
      s.newFiber(0);
    }
    HsArray churned = ThreadObserveOps.listThreads(s);
    Set<ThreadId> uniq = new HashSet<>();
    boolean coherent = churned.length() == n + 1 + 1500;
    for (int i = 0; coherent && i < churned.length(); i++) {
      Object o = churned.read(i);
      if (!(o instanceof ThreadId t) || !uniq.add(t)) {
        coherent = false;
      }
    }
    check("census-churn-coherent", coherent,
        "length=" + churned.length());
    // Multi-capability spawn order is still a single coherent census.
    Scheduler s2 = new Scheduler(2);
    Fiber a2 = s2.newFiber(0);
    Fiber b2 = s2.newFiber(1);
    HsArray got2 = ThreadObserveOps.listThreads(s2);
    check("census-cross-cap",
        got2.length() == 2 && got2.read(0) == ThreadId.forFiber(a2)
            && got2.read(1) == ThreadId.forFiber(b2),
        "length=" + got2.length());
  }

  // ------------------------------------------------------------------
  // W4-6: uncontended MVar fast paths preserve protocol and trace lines.
  // ------------------------------------------------------------------

  private static void mvarFastPaths() {
    List<String> trace = new ArrayList<>();
    MVar m = new MVar(trace);
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("mvar-empty", m.isEmpty() && !m.isFull(), "fresh MVar full");
    // Uncontended put/take round trip.
    f.r[1] = "hello";
    check("mvar-put-cont", m.put(f) == Abi.CONTINUE, "put not CONTINUE");
    check("mvar-full", m.isFull() && !m.isEmpty(), "not full after put");
    check("mvar-put-traced", trace.contains("mvar-put"),
        "trace=" + trace);
    Fiber g = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("mvar-take-cont", m.take(g) == Abi.CONTINUE, "take not CONTINUE");
    check("mvar-take-value", "hello".equals(g.r[0]) && g.r[1] == null,
        "r0=" + g.r[0]);
    check("mvar-take-traced", trace.contains("mvar-take"),
        "trace=" + trace);
    check("mvar-drained", m.isEmpty() && m.waiters() == 0, "not drained");
    // Uncontended read observes without consuming.
    f.r[1] = "world";
    m.put(f);
    check("mvar-read-cont", m.read(g) == Abi.CONTINUE, "read not CONTINUE");
    check("mvar-read-value", "world".equals(g.r[0]), "r0=" + g.r[0]);
    check("mvar-read-traced", trace.contains("mvar-read"),
        "trace=" + trace);
    check("mvar-still-full", m.isFull(), "read consumed");
    // try* fast paths, success and fail-fast.
    Fiber h = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    check("mvar-try-take-cont", m.tryTake(h) == Abi.CONTINUE
        && h.w[0] == 1 && "world".equals(h.r[0]), "tryTake");
    check("mvar-try-take-traced", trace.contains("mvar-try-take"),
        "trace=" + trace);
    Fiber p = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    p.r[1] = "again";
    check("mvar-try-put-cont", m.tryPut(p) == Abi.CONTINUE && p.w[0] == 1,
        "tryPut");
    check("mvar-try-read-cont", m.tryRead(h) == Abi.CONTINUE && h.w[0] == 1
        && "again".equals(h.r[0]), "tryRead");
    Fiber q = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    q.r[1] = "blocked";
    check("mvar-try-put-fail", m.tryPut(q) == Abi.CONTINUE && q.w[0] == 0
        && trace.contains("mvar-try-put-fail"), "tryPut on full");
    check("mvar-still-again", m.tryRead(h) == Abi.CONTINUE
        && "again".equals(h.r[0]), "value clobbered");
    check("mvar-try-take-drain", m.tryTake(h) == Abi.CONTINUE && h.w[0] == 1
        && "again".equals(h.r[0]), "drain take r0=" + h.r[0]);
    check("mvar-try-take-empty", m.tryTake(h) == Abi.CONTINUE && h.w[0] == 0,
        "empty take not fail-fast");
    check("mvar-try-take-fail-traced",
        trace.contains("mvar-try-take-fail"), "trace=" + trace);
    check("mvar-try-read-fail", m.tryRead(h) == Abi.CONTINUE && h.w[0] == 0
        && trace.contains("mvar-try-read-fail"), "tryRead on empty");
    // Cancel of a non-waiter is a no-op returning false.
    check("mvar-cancel-idle", !m.cancel(f), "idle cancel removed");
    check("mvar-protocol-lines",
        trace.contains("mvar-put") && trace.contains("mvar-take")
            && trace.contains("mvar-read") && trace.contains("mvar-try-put")
            && trace.contains("mvar-try-take") && trace.contains("mvar-try-read"),
        "trace=" + trace);
  }

  // ------------------------------------------------------------------
  // W4-6: concurrent MVar ping-pong across carrier threads.
  //
  // Producers/consumers spin on tryPut/tryTake with per-thread fibers, so
  // no dispatcher is involved; every value must be delivered exactly once.
  // ------------------------------------------------------------------

  private static void mvarConcurrentStress() throws Exception {
    int producers = 4;
    int perProducer = 25_000;
    MVar m = new MVar();
    AtomicInteger produced = new AtomicInteger(0);
    AtomicInteger consumed = new AtomicInteger(0);
    boolean[] seen = new boolean[producers * perProducer];
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(producers * 2);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    for (int t = 0; t < producers; t++) {
      int base = t * perProducer;
      Thread prod = new Thread(() -> {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        try {
          start.await();
          for (int i = 0; i < perProducer; i++) {
            for (;;) {
              // Reset every spin: a failed tryPut consumes the registers.
              f.r[1] = base + i;
              if (m.tryPut(f) == Abi.CONTINUE && f.w[0] == 1) {
                break;
              }
              Thread.onSpinWait();
            }
            produced.incrementAndGet();
          }
        } catch (Throwable th) {
          fault.compareAndSet(null, th);
        } finally {
          done.countDown();
        }
      });
      prod.setDaemon(true);
      prod.start();
      Thread cons = new Thread(() -> {
        Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
        try {
          start.await();
          for (int i = 0; i < perProducer; i++) {
            int v;
            for (;;) {
              if (m.tryTake(f) == Abi.CONTINUE && f.w[0] == 1) {
                v = (Integer) f.r[0];
                break;
              }
              Thread.onSpinWait();
            }
            if (v < 0 || v >= seen.length) {
              fault.compareAndSet(null,
                  new AssertionError("value out of range: " + v));
              return;
            }
            synchronized (seen) {
              if (seen[v]) {
                fault.compareAndSet(null,
                    new AssertionError("duplicate delivery: " + v));
                return;
              }
              seen[v] = true;
            }
            consumed.incrementAndGet();
          }
        } catch (Throwable th) {
          fault.compareAndSet(null, th);
        } finally {
          done.countDown();
        }
      });
      cons.setDaemon(true);
      cons.start();
    }
    start.countDown();
    done.await();
    check("mvar-stress-no-fault", fault.get() == null,
        String.valueOf(fault.get()));
    check("mvar-stress-counts",
        produced.get() == producers * perProducer
            && consumed.get() == producers * perProducer,
        "produced=" + produced + " consumed=" + consumed);
    boolean allSeen = true;
    synchronized (seen) {
      for (boolean b : seen) {
        if (!b) {
          allSeen = false;
          break;
        }
      }
    }
    check("mvar-stress-exactly-once", allSeen, "missing values");
    check("mvar-stress-drained", m.isEmpty() && m.waiters() == 0,
        "not drained");
  }
}
