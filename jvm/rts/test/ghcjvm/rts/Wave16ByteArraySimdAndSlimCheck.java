// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.util.SplittableRandom;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 16-3 slim-allocation + SWAR scan checks (ADR 0022 D2b).
 *
 * <ul>
 *   <li>Slim: {@code new ByteArray(64)} leaves the shared {@code Pin} slot
 *       {@code null} (2-object birth: no {@code Length}, no eager {@code
 *       Pin}) until the first {@code pin()}/monitor use, while {@code
 *       freeze()} aliases share the owner (seeing {@code shrink}) and all
 *       racing {@code ensurePin} users observe the exact same {@code Pin}
 *       monitor.
 *   <li>SIMD: {@code elemIndex} SWAR parity against a scalar model across
 *       all alignments {@code 0..64}, lengths {@code 0..4096}, signed-byte
 *       edge cases ({@code 0x00}/{@code 0x7f}/{@code 0x80}/{@code 0xff}),
 *       frozen/shrunk bounds, and pinned/unpinned storage, plus a warm
 *       ns/op speedup report.
 * </ul>
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave16ByteArraySimdAndSlimCheck}. Prints one ok line per check
 * plus perf lines and a summary line; any failure throws.
 */
public final class Wave16ByteArraySimdAndSlimCheck {
  private Wave16ByteArraySimdAndSlimCheck() {}

  private static int checks;

  /** Perf sink so the throughput loops cannot be dead-code eliminated. */
  private static volatile long sink;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave16ByteArraySimdAndSlimCheck: " + name);
    }
    checks++;
    System.out.println("ok simd-slim " + name);
  }

  private static Field pinField() throws Exception {
    Field f = ByteArray.class.getDeclaredField("pin");
    f.setAccessible(true);
    return f;
  }

  private static Field ownerField() throws Exception {
    Field f = ByteArray.class.getDeclaredField("lengthOwner");
    f.setAccessible(true);
    return f;
  }

  public static void main(String[] args) throws Throwable {
    RtsSwitchPoints.resetForTests();
    slimBirth();
    frozenAliasSharing();
    concurrentPinSharing();
    elemIndexParity();
    elemIndexStorageVariants();
    elemIndexBounds();
    elemIndexReport();
    System.out.println("wave16-bytearray-simd-slim " + checks);
  }

  // ------------------------------------------------------------------
  // Slim: 2-object birth, lazy Pin, alias sharing.
  // ------------------------------------------------------------------

  private static void slimBirth() throws Throwable {
    // The D2a Length box is gone: no nested Length class remains.
    boolean noLength;
    try {
      Class.forName("ghcjvm.rts.ByteArray$Length");
      noLength = false;
    } catch (ClassNotFoundException expected) {
      noLength = true;
    }
    check("no Length class", noLength);
    // The Pin carrier still exists but installs lazily.
    Class.forName("ghcjvm.rts.ByteArray$Pin");
    check("Pin class present", true);

    Field pin = pinField();
    Field owner = ownerField();
    for (int cap : new int[] {0, 1, 7, 8, 9, 63, 64, 65, 4096}) {
      ByteArray ba = new ByteArray(cap);
      check("birth pin null cap=" + cap, pin.get(ba) == null);
      check("birth owner self cap=" + cap, owner.get(ba) == ba);
      check("birth length cap=" + cap, ba.length() == cap);
      // Reads and length do not install the monitor.
      for (int i = 0; i < cap; i++) {
        ba.writeInt8(i, (byte) (i * 7 + 1));
      }
      long sum = 0;
      for (int i = 0; i < cap; i++) {
        sum += ba.readInt8(i);
      }
      sink = sum;
      check("fast ops pin still null cap=" + cap, pin.get(ba) == null);
    }
    // First monitor use installs exactly one shared Pin.
    ByteArray ba = new ByteArray(64);
    Object m = ba.pinMonitor();
    check("monitor installs pin", pin.get(ba) != null && pin.get(ba) == m);
    // Pinned birth installs eagerly.
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(64);
    check("pinned birth pin present", pin.get(pinned) != null);
    ByteArray aligned = ByteArrayOps.newAlignedPinnedByteArray(64, 32);
    check("aligned birth pin present", pin.get(aligned) != null);
  }

  private static void frozenAliasSharing() throws Throwable {
    Field pin = pinField();
    Field owner = ownerField();
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(64);
    for (int i = 0; i < 64; i++) {
      ba.writeInt8(i, (byte) (i + 1));
    }
    ByteArray frozen = ba.freeze();
    check("alias shares owner", owner.get(frozen) == ba);
    check("alias pin still null", pin.get(frozen) == null && pin.get(ba) == null);
    // MM-8: the frozen view observes subsequent shrink mutations.
    ba.shrink(32);
    check("alias observes shrink", frozen.length() == 32 && ba.length() == 32);
    ByteArray thawed = frozen.thaw();
    check("thaw shares owner", owner.get(thawed) == ba);
    thawed.resize(64);
    check("thaw resize visible", ba.length() == 64 && frozen.length() == 64);
  }

  private static void concurrentPinSharing() throws Throwable {
    RtsSwitchPoints.resetForTests();
    Field pin = pinField();
    Field owner = ownerField();
    ByteArray ba = new ByteArray(64);
    ByteArray alias = ba.freeze();
    int threads = 8;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(threads);
    AtomicReference<Throwable> fault = new AtomicReference<>();
    Object[] seen = new Object[threads];
    for (int t = 0; t < threads; t++) {
      final int at = t;
      Thread th = new Thread(() -> {
        try {
          start.await();
          // Half the racers enter through the alias, half through the owner.
          seen[at] = (at & 1) == 0 ? alias.pinMonitor() : ba.pinMonitor();
        } catch (Throwable e) {
          fault.compareAndSet(null, e);
        } finally {
          done.countDown();
        }
      });
      th.setDaemon(true);
      th.start();
    }
    start.countDown();
    if (!done.await(30, TimeUnit.SECONDS)) {
      throw new AssertionError("pin race stuck");
    }
    if (fault.get() != null) {
      throw new AssertionError("pin race fault", fault.get());
    }
    Object first = seen[0];
    check("race installed one pin", first != null && pin.get(ba) == first);
    for (int t = 1; t < threads; t++) {
      if (seen[t] != first) {
        throw new AssertionError("pin race forked monitors");
      }
    }
    // Aliases never install their own slot (it stays null by design); they
    // share the owner's slot, so the owner's pin is the exact same object
    // every racer observed.
    check("alias slot stays null", pin.get(alias) == null);
    check("race shares exact Pin", pin.get(owner.get(alias)) == first);
  }

  // ------------------------------------------------------------------
  // elemIndex parity.
  // ------------------------------------------------------------------

  private static int brute(ByteArray ba, int off, int len, byte needle) {
    for (int i = 0; i < len; i++) {
      if (ba.readInt8(off + i) == needle) {
        return i;
      }
    }
    return -1;
  }

  private static final int[] LENGTHS =
      {0, 1, 2, 3, 5, 7, 8, 9, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128,
       255, 256, 257, 511, 512, 513, 1023, 1024, 1025, 2048, 2049, 4095, 4096};

  private static final byte[] NEEDLES = {0x00, 0x01, 0x7F, (byte) 0x80, (byte) 0xFF, 0x3C};

  private static void elemIndexParity() {
    RtsSwitchPoints.resetForTests();
    SplittableRandom rng = new SplittableRandom(0x1635EED1L);
    ByteArray ba = new ByteArray(4096 + 64);
    // Fill with nonzero bytes that avoid the absent-needle below.
    for (int i = 0; i < 4096 + 64; i++) {
      ba.writeInt8(i, (byte) (1 + rng.nextInt(255)));
    }
    int cases = 0;
    for (int align = 0; align <= 64; align++) {
      for (int len : LENGTHS) {
        int off = align;
        if ((long) off + len > 4096 + 64) {
          continue;
        }
        // Present needles at start/middle/end plus edge bytes.
        int[] spots = len == 0 ? new int[0]
            : new int[] {0, len / 2, len - 1};
        for (int spot : spots) {
          byte needle = (byte) (0xA0 + (spot & 0x1F));
          ba.writeInt8(off + spot, needle);
          int got = ba.elemIndex(off, len, needle);
          int want = brute(ba, off, len, needle);
          if (got != want || got != spot - firstOccurrenceShift(ba, off, spot, needle)) {
            throw new AssertionError(
                "parity align=" + align + " len=" + len + " spot=" + spot
                + " got=" + got + " want=" + want);
          }
          // Restore a non-matching byte for the absent leg below.
          ba.writeInt8(off + spot, (byte) (spot + 1));
          cases++;
        }
        // Absent needle: values avoid 0x00 here by construction... instead
        // use a dedicated fill below (see absent leg).
        for (byte needle : NEEDLES) {
          int got = ba.elemIndex(off, len, needle);
          int want = brute(ba, off, len, needle);
          if (got != want) {
            throw new AssertionError(
                "parity needles align=" + align + " len=" + len
                + " needle=" + needle + " got=" + got + " want=" + want);
          }
          cases++;
        }
      }
    }
    check("parity cases=" + cases, cases > 10_000);
    // Dedicated absent leg: fill excludes 0xFF, needle 0xFF must miss.
    for (int i = 0; i < 4096; i++) {
      ba.writeInt8(i, (byte) (i & 0x7F));
    }
    for (int len : LENGTHS) {
      if (ba.elemIndex(0, len, (byte) 0xFF) != -1) {
        throw new AssertionError("absent needle found len=" + len);
      }
    }
    check("absent needle misses", true);
    // ByteArrayOps parity (Object + typed overloads).
    for (int len : new int[] {0, 1, 8, 64, 4096}) {
      long a = ByteArrayOps.elemIndex((Object) ba, 0, len, 0x3C);
      long b = ByteArrayOps.elemIndex(ba, 0, len, 0x3C);
      if (a != b || a != ba.elemIndex(0, len, (byte) 0x3C)) {
        throw new AssertionError("ops parity len=" + len);
      }
    }
    check("ops overload parity", true);
  }

  /** 0 unless an earlier equal needle precedes spot (dedup guard). */
  private static int firstOccurrenceShift(ByteArray ba, int off, int spot, byte needle) {
    for (int i = 0; i < spot; i++) {
      if (ba.readInt8(off + i) == needle) {
        return spot - i;
      }
    }
    return 0;
  }

  private static void elemIndexStorageVariants() {
    RtsSwitchPoints.resetForTests();
    // Frozen, shrunk, and pinned storage agree with the scalar model.
    ByteArray ba = new ByteArray(256);
    for (int i = 0; i < 256; i++) {
      ba.writeInt8(i, (byte) i);
    }
    ByteArray frozen = ba.freeze();
    ba.shrink(200);
    if (frozen.elemIndex(0, 200, (byte) 199) != 199) {
      throw new AssertionError("frozen scan");
    }
    if (ba.elemIndex(0, 200, (byte) 199) != 199) {
      throw new AssertionError("shrunk scan");
    }
    if (ba.elemIndex(0, 200, (byte) 200) != -1) {
      throw new AssertionError("shrunk bound");
    }
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(256);
    for (int i = 0; i < 256; i++) {
      pinned.writeInt8(i, (byte) (255 - i));
    }
    if (pinned.elemIndex(0, 256, (byte) 0x80) != 127) {
      throw new AssertionError("pinned scan");
    }
    check("storage variants agree", true);
  }

  private static void elemIndexBounds() {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(64);
    // Zero-fence tier (guard live) and locked tier (guard dead) agree.
    for (int round = 0; round < 2; round++) {
      refuse("elemIndex neg-off", () -> ba.elemIndex(-1, 4, (byte) 0));
      refuse("elemIndex neg-len", () -> ba.elemIndex(0, -1, (byte) 0));
      refuse("elemIndex past-end", () -> ba.elemIndex(60, 8, (byte) 0));
      refuse("elemIndex huge", () -> ba.elemIndex(0, Integer.MAX_VALUE, (byte) 0));
      check("elemIndex empty ok round=" + round, ba.elemIndex(64, 0, (byte) 0) == -1);
      new ByteArray(8).pin();
    }
  }

  private static void refuse(String name, Runnable r) {
    try {
      r.run();
    } catch (IndexOutOfBoundsException expected) {
      check(name, true);
      return;
    }
    throw new AssertionError("elemIndex accepted: " + name);
  }

  private static void elemIndexReport() {
    RtsSwitchPoints.resetForTests();
    ByteArray ba = new ByteArray(4096);
    for (int i = 0; i < 4096; i++) {
      ba.writeInt8(i, (byte) (i * 31 + 7));
    }
    // Warmup on the zero-fence path.
    for (int k = 0; k < 50_000; k++) {
      sink += ba.elemIndex(0, 4096, (byte) k);
    }
    final int iters = 20_000;
    double swar = bestOf(3, iters, () -> {
      long s = 0;
      for (int k = 0; k < iters; k++) {
        s += ba.elemIndex(0, 4096, (byte) k);
      }
      return s;
    });
    double scalar = bestOf(3, iters, () -> {
      long s = 0;
      for (int k = 0; k < iters; k++) {
        s += brute(ba, 0, 4096, (byte) k);
      }
      return s;
    });
    System.out.println(String.format(
        "w16-perf elemIndex4096 swar=%.2fns/op scalar=%.2fns/op speedup=%.2fx",
        swar, scalar, scalar / swar));
    check("report executed", swar > 0 && scalar > 0);
  }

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
