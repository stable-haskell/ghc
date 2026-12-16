// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Discriminating concurrency triad for a mid-word {@code shrink} racing
 * prefix writes on one combined array (plus focused straddle trials).
 *
 * <p>There is no {@code ByteArrayConcurrencyCheck} file in the tree;
 * {@code Wave4ByteArrayConcurrencyCheck#shrinkVsAccessLitmus} is its standing
 * replacement, and this check reuses its barrier shapes: writers released by
 * one {@link CountDownLatch}, progress published in an {@link AtomicInteger}
 * after every completed operation, the main thread spinning until every
 * writer is provably mid-flight, then {@code shrink}, then bounded joins.
 *
 * <p>Linearization rules under test (see {@code ByteArray} shrink/pin notes):
 * every racing operation linearizes either before the shrink, in which case
 * it succeeds against the old length and the shrink zeroes
 * {@code [newLength, capacity)} afterwards, or after the shrink, in which
 * case it succeeds only when fully inside {@code [0, newLength)} and
 * otherwise refuses with {@link IndexOutOfBoundsException} storing nothing.
 * A straddling write that lands before the shrink therefore leaves exactly
 * its low bytes below {@code newLength}; a refused write leaves the prior
 * successful iteration (or the original pattern) there. No store may land
 * after the tail zeroing, tear across lanes, or resurrect on regrow.
 *
 * <p>Each writer owns a disjoint byte range and publishes its completed
 * iteration count, so the byte-exact oracle is a pure function of that
 * count: last-write-wins for scalar/CAS lanes, {@code init + count * operand}
 * for fetch-add lanes, then the zeroed tail and preserved padding.
 *
 * <ul>
 *   <li>Regression: a late/torn/partial store or a lost prefix update after
 *       the shrink breaks the oracle equality, the alias reads, or the
 *       regrown zero tail.
 *   <li>Positive (+): prefix aligned write, unaligned write, fetch-add and
 *       CAS writers keep succeeding across the shrink with exact retained
 *       bytes, observed through the owner, a held freeze alias, and (in the
 *       pinned trial) a materialized live {@code pin()} view.
 *   <li>Negative (-): straddling aligned/unaligned/atomic writers refuse
 *       only once the shrunk length is visible and store nothing when they
 *       refuse; post-shrink straddle writes and frozen-alias writes refuse
 *       leaving storage untouched.
 * </ul>
 *
 * <p>Run: {@code make rts-bytearray-shrink-race-check} against prebuilt
 * artifacts, or {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.ByteArrayShrinkRaceCheck}.
 */
public final class ByteArrayShrinkRaceCheck {
  private ByteArrayShrinkRaceCheck() {}

  private static final boolean LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;
  private static final int THRESHOLD = 1_000;
  private static final int CAP = 50_000_000;
  private static final long FETCH_OP = 0x0101010101010101L;
  private static final long CAS_BASE = 0xC0C0000000000000L;
  private static int passed;
  private static int total;
  private static final List<String> failures = new ArrayList<>();
  private static Field wordsF;

  public static void main(String[] args) throws Exception {
    wordsF = ByteArray.class.getDeclaredField("words");
    wordsF.setAccessible(true);
    try {
      if (!LE) {
        System.out.println("skip ByteArrayShrinkRaceCheck on non-LE host");
      } else {
        combinedTrial();
        unalignedStraddleTrial();
        atomicStraddleTrial();
        pinnedTrial();
      }
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      failures.add("threw: " + t);
    } finally {
      System.out.println(
          "ByteArrayShrinkRaceCheck: " + passed + "/" + total + " assertions passed");
      if (!failures.isEmpty()) {
        System.out.println("FAILURES:");
        for (String f : failures) {
          System.out.println("  - " + f);
        }
        System.exit(1);
      }
    }
  }

  private static void check(String name, boolean ok, String detail) {
    total++;
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void expect(Class<? extends Throwable> cls, Runnable r, String name) {
    total++;
    try {
      r.run();
      failures.add(name + ": no throw");
      System.out.println("FAIL " + name + ": no throw");
    } catch (Throwable t) {
      if (cls.isInstance(t)) {
        passed++;
        System.out.println("ok " + name);
      } else {
        failures.add(name + ": wrong " + t.getClass().getName() + ": " + t.getMessage());
        System.out.println("FAIL " + name + ": wrong " + t);
      }
    }
  }

  // ------------------------------------------------------------------
  // Oracle helpers (independent byte-lane model, as in ShrinkTailCheck).
  // ------------------------------------------------------------------

  private static long[] words(ByteArray ba) throws Exception {
    return (long[]) wordsF.get(ba);
  }

  private static byte[] snapshotWords(ByteArray ba) throws Exception {
    long[] w = words(ba);
    byte[] out = new byte[w.length * 8];
    for (int i = 0; i < out.length; i++) {
      out[i] = (byte) (w[i >>> 3] >>> ((i & 7) << 3));
    }
    return out;
  }

  /** Fills every backing byte (padding included) bypassing all lanes. */
  private static byte[] filled(ByteArray ba) throws Exception {
    long[] w = words(ba);
    for (int i = 0; i < w.length * 8; i++) {
      w[i >>> 3] |= (long) (byte) (i * 31 + 17) << ((i & 7) << 3);
    }
    return snapshotWords(ba);
  }

  private static void put64LE(byte[] b, int off, long v) {
    for (int k = 0; k < 8; k++) {
      b[off + k] = (byte) (v >>> (8 * k));
    }
  }

  private static long get64LE(byte[] b, int off) {
    long v = 0L;
    for (int k = 7; k >= 0; k--) {
      v = (v << 8) | (b[off + k] & 0xFFL);
    }
    return v;
  }

  private static byte[] tailZeroCopy(byte[] src, int from, int to) {
    byte[] copy = src.clone();
    Arrays.fill(copy, from, to, (byte) 0);
    return copy;
  }

  private static boolean nativeRange(ByteBuffer view, byte[] expected, int from, int to) {
    if (view.capacity() < to) {
      return false;
    }
    for (int i = from; i < to; i++) {
      if (view.get(i) != expected[i]) {
        return false;
      }
    }
    return true;
  }

  // ------------------------------------------------------------------
  // Racing writer: one disjoint range, progress == completed ops.
  // ------------------------------------------------------------------

  @FunctionalInterface
  private interface RaceOp {
    void run(int k);
  }

  private static final class Writer {
    final Thread thread;
    final AtomicInteger progress = new AtomicInteger();
    final AtomicInteger faults = new AtomicInteger();
    final AtomicInteger earlyRefusals = new AtomicInteger();
    final AtomicBoolean refused = new AtomicBoolean();
    final AtomicReference<Throwable> fault = new AtomicReference<>();

    Writer(ByteArray ba, int newLength, boolean straddle, AtomicBoolean stop,
        CountDownLatch go, RaceOp op) {
      this.thread = new Thread(() -> {
        try {
          go.await();
        } catch (InterruptedException e) {
          fault.compareAndSet(null, e);
          faults.incrementAndGet();
          return;
        }
        for (int k = 0; k < CAP; k++) {
          if (!straddle && stop.get()) {
            return;
          }
          try {
            op.run(k);
          } catch (IndexOutOfBoundsException e) {
            if (!straddle) {
              fault.compareAndSet(null, e);
              faults.incrementAndGet();
            } else {
              if (ba.length() != newLength) {
                earlyRefusals.incrementAndGet();
              }
              refused.set(true);
            }
            return;
          } catch (Throwable t) {
            fault.compareAndSet(null, t);
            faults.incrementAndGet();
            return;
          }
          progress.lazySet(k + 1);
        }
        fault.compareAndSet(null, new AssertionError("iteration cap reached"));
        faults.incrementAndGet();
      });
      this.thread.setDaemon(true);
    }
  }

  /** Starts writers behind one latch and spins until mid-flight (bounded). */
  private static void raceShrink(ByteArray ba, int newLength, AtomicBoolean stop,
      CountDownLatch go, List<Writer> writers, String tag) throws Exception {
    for (Writer w : writers) {
      w.thread.start();
    }
    go.countDown();
    long deadline = System.nanoTime() + 30_000_000_000L;
    boolean ready = false;
    while (!ready && System.nanoTime() < deadline) {
      ready = true;
      for (Writer w : writers) {
        if (w.progress.get() < THRESHOLD && w.thread.isAlive()
            && w.faults.get() == 0 && !w.refused.get()) {
          ready = false;
        }
      }
      if (!ready) {
        Thread.onSpinWait();
      }
    }
    check(tag + "-writers-midflight", ready,
        "progress=" + writers.stream().map(w -> w.progress.get()).toList());
    ba.shrink(newLength);
    stop.set(true);
    boolean stuck = false;
    for (Writer w : writers) {
      w.thread.join(30_000);
      stuck |= w.thread.isAlive();
    }
    check(tag + "-writers-done", !stuck, "a writer is stuck");
    check(tag + "-no-fault",
        writers.stream().allMatch(w -> w.faults.get() == 0 && w.earlyRefusals.get() == 0),
        writers.stream().map(w -> String.valueOf(w.fault.get())).toList().toString());
  }

  private static long valA(int k) {
    return 0xA0A1A2A3A4A5A6A7L + k;
  }

  private static long valB(int k) {
    return 0xB0B1B2B3B4B5B6B7L + k;
  }

  private static long valE(int k) {
    return 0xE0E1E2E3E4E5E6E7L + k;
  }

  /**
   * Combined trial: five disjoint writers race one mid-word shrink
   * (cap 64, shrink to 45, inside the word at 40..47) on a single array.
   * A aligned prefix @0, B unaligned prefix @11, C fetch-add @24, D CAS @32,
   * E aligned straddle @40. Expectations are exact functions of each
   * writer's completed-op count.
   */
  private static void combinedTrial() throws Exception {
    ByteArray ba = new ByteArray(64);
    byte[] exp = filled(ba);
    ba.writeInt64(32, CAS_BASE);
    put64LE(exp, 32, CAS_BASE);
    long initC = get64LE(exp, 24);
    ByteArray alias = ba.freeze();
    AtomicBoolean stop = new AtomicBoolean();
    CountDownLatch go = new CountDownLatch(1);
    Writer wa = new Writer(ba, 45, false, stop, go, k -> ba.writeInt64(0, valA(k)));
    Writer wb = new Writer(ba, 45, false, stop, go, k -> ba.writeInt64(11, valB(k)));
    Writer wc = new Writer(ba, 45, false, stop, go, k -> {
      long old = ba.fetchAddWord(24, FETCH_OP);
      if (old != initC + (long) k * FETCH_OP) {
        throw new AssertionError("fetchAdd witness k=" + k + " old=" + old);
      }
    });
    Writer wd = new Writer(ba, 45, false, stop, go, k -> {
      long witness = ba.casWord(32, CAS_BASE + k, CAS_BASE + k + 1L);
      if (witness != CAS_BASE + k) {
        throw new AssertionError("cas witness k=" + k + " got=" + witness);
      }
    });
    Writer we = new Writer(ba, 45, true, stop, go, k -> ba.writeInt64(40, valE(k)));
    List<Writer> writers = List.of(wa, wb, wc, wd, we);
    raceShrink(ba, 45, stop, go, writers, "race-combined");

    int pa = wa.progress.get();
    int pb = wb.progress.get();
    int pc = wc.progress.get();
    int pd = wd.progress.get();
    int pe = we.progress.get();
    if (pa > 0) {
      put64LE(exp, 0, valA(pa - 1));
    }
    if (pb > 0) {
      put64LE(exp, 11, valB(pb - 1));
    }
    put64LE(exp, 24, initC + (long) pc * FETCH_OP);
    put64LE(exp, 32, CAS_BASE + pd);
    if (pe > 0) {
      put64LE(exp, 40, valE(pe - 1));
    }
    byte[] oracle = tailZeroCopy(exp, 45, 64);
    check("race-combined-length", ba.length() == 45 && alias.length() == 45,
        "len=" + ba.length() + " aliasLen=" + alias.length());
    check("race-combined-straddle-refused", we.refused.get(),
        "straddle writer never refused, progress=" + pe);
    check("race-combined-retained-exact", Arrays.equals(oracle, snapshotWords(ba)),
        "pa=" + pa + " pb=" + pb + " pc=" + pc + " pd=" + pd + " pe=" + pe);
    check("race-combined-alias-reads", alias.readInt64(0) == get64LE(oracle, 0)
            && alias.readInt64(11) == get64LE(oracle, 11)
            && alias.readInt64(24) == get64LE(oracle, 24)
            && alias.readInt64(32) == get64LE(oracle, 32)
            && alias.readInt64(37) == get64LE(oracle, 37),
        "alias retained reads mismatch");
    byte[] settled = snapshotWords(ba);
    expect(IndexOutOfBoundsException.class, () -> ba.writeInt64(40, -1L),
        "race-combined-neg-aligned-straddle");
    expect(IndexOutOfBoundsException.class, () -> ba.fetchAddWord(40, 1L),
        "race-combined-neg-atomic-straddle");
    expect(IllegalStateException.class, () -> alias.writeInt64(0, -1L),
        "race-combined-neg-frozen-write");
    check("race-combined-negatives-untouched",
        Arrays.equals(settled, snapshotWords(ba)), "refused op changed storage");
    ba.resize(64);
    check("race-combined-regrow-tail-zero", Arrays.equals(oracle, snapshotWords(ba)),
        "regrown tail resurrected raced bytes");
  }

  /** Unaligned straddle: writeInt64 @11 vs shrink to 13 (cap 29, padding kept). */
  private static void unalignedStraddleTrial() throws Exception {
    ByteArray ba = new ByteArray(29);
    byte[] exp = filled(ba);
    ByteArray alias = ba.freeze();
    AtomicBoolean stop = new AtomicBoolean();
    CountDownLatch go = new CountDownLatch(1);
    Writer w = new Writer(ba, 13, true, stop, go,
        k -> ba.writeInt64(11, 0x1234567809ABCDEFL + k));
    raceShrink(ba, 13, stop, go, List.of(w), "race-unaligned");
    int p = w.progress.get();
    if (p > 0) {
      put64LE(exp, 11, 0x1234567809ABCDEFL + (p - 1));
    }
    byte[] oracle = tailZeroCopy(exp, 13, 29);
    check("race-unaligned-length", ba.length() == 13 && alias.length() == 13
            && w.refused.get(),
        "len=" + ba.length() + " refused=" + w.refused.get());
    check("race-unaligned-retained-exact", Arrays.equals(oracle, snapshotWords(ba)),
        "progress=" + p);
    check("race-unaligned-alias-read", alias.readInt64(5) == get64LE(oracle, 5),
        "alias cross-lane read mismatch");
    byte[] settled = snapshotWords(ba);
    expect(IndexOutOfBoundsException.class, () -> ba.writeInt64(11, -1L),
        "race-unaligned-neg-past-shrunk");
    check("race-unaligned-neg-untouched", Arrays.equals(settled, snapshotWords(ba)),
        "refused op changed storage");
    ba.resize(29);
    check("race-unaligned-regrow-tail-zero",
        ba.length() == 29 && Arrays.equals(oracle, snapshotWords(ba)),
        "regrown tail resurrected raced bytes");
  }

  /** Atomic straddle: fetchAddWord @8 vs shrink to 13 (cap 29, padding kept). */
  private static void atomicStraddleTrial() throws Exception {
    ByteArray ba = new ByteArray(29);
    byte[] exp = filled(ba);
    long init8 = get64LE(exp, 8);
    AtomicBoolean stop = new AtomicBoolean();
    CountDownLatch go = new CountDownLatch(1);
    Writer w = new Writer(ba, 13, true, stop, go, k -> {
      long old = ba.fetchAddWord(8, FETCH_OP);
      if (old != init8 + (long) k * FETCH_OP) {
        throw new AssertionError("fetchAdd straddle witness k=" + k);
      }
    });
    raceShrink(ba, 13, stop, go, List.of(w), "race-atomic");
    int p = w.progress.get();
    put64LE(exp, 8, init8 + (long) p * FETCH_OP);
    byte[] oracle = tailZeroCopy(exp, 13, 29);
    check("race-atomic-length-refused", ba.length() == 13 && w.refused.get(),
        "len=" + ba.length() + " refused=" + w.refused.get());
    check("race-atomic-retained-exact", Arrays.equals(oracle, snapshotWords(ba)),
        "progress=" + p);
    byte[] settled = snapshotWords(ba);
    expect(IndexOutOfBoundsException.class, () -> ba.atomicWriteWord(8, -1L),
        "race-atomic-neg-write-past-shrunk");
    expect(IndexOutOfBoundsException.class, () -> ba.casWord(8, 0L, -1L),
        "race-atomic-neg-cas-past-shrunk");
    check("race-atomic-negatives-untouched",
        Arrays.equals(settled, snapshotWords(ba)), "refused op changed storage");
    ba.resize(29);
    check("race-atomic-regrow-tail-zero",
        ba.length() == 29 && Arrays.equals(oracle, snapshotWords(ba)),
        "regrown tail resurrected raced bytes");
  }

  /**
   * Materialized-pin trial: pin() and a freeze alias are held before the
   * race (cap 32, shrink to 11). Aligned prefix writer @0 and straddling
   * atomicWriteWord @8 race; the live native view, the alias, and the
   * words lane after unpin must all carry the same retained oracle.
   */
  private static void pinnedTrial() throws Exception {
    ByteArray ba = new ByteArray(32);
    byte[] exp = filled(ba);
    ByteBuffer live = ba.pin();
    ByteArray alias = ba.freeze();
    AtomicBoolean stop = new AtomicBoolean();
    CountDownLatch go = new CountDownLatch(1);
    Writer wa = new Writer(ba, 11, false, stop, go, k -> ba.writeInt64(0, valA(k)));
    Writer wb = new Writer(ba, 11, true, stop, go,
        k -> ba.atomicWriteWord(8, 0x5700000000000000L + k));
    raceShrink(ba, 11, stop, go, List.of(wa, wb), "race-pinned");
    int pa = wa.progress.get();
    int pb = wb.progress.get();
    if (pa > 0) {
      put64LE(exp, 0, valA(pa - 1));
    }
    if (pb > 0) {
      put64LE(exp, 8, 0x5700000000000000L + (pb - 1));
    }
    byte[] oracle = tailZeroCopy(exp, 11, 32);
    check("race-pinned-length-alias", ba.length() == 11 && alias.length() == 11
            && wb.refused.get(),
        "len=" + ba.length() + " refused=" + wb.refused.get());
    check("race-pinned-live-native-view", nativeRange(live, oracle, 0, 11)
            && nativeRange(live, oracle, 11, 32),
        "pa=" + pa + " pb=" + pb);
    check("race-pinned-alias-reads", alias.readInt64(0) == get64LE(oracle, 0)
            && alias.readInt64(3) == get64LE(oracle, 3),
        "alias retained reads mismatch");
    ba.unpin();
    check("race-pinned-words-after-unpin", Arrays.equals(oracle, snapshotWords(ba)),
        "words lane diverged from native oracle across unpin");
    ba.resize(32);
    check("race-pinned-regrow-tail-zero",
        ba.length() == 32 && Arrays.equals(oracle, snapshotWords(ba)),
        "regrown tail resurrected raced bytes");
  }
}
