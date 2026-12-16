// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Word30 triad for the aligned {@code long[] words[]} exact-width lane in
 * {@code ByteArray.writeInt64Slow} (synchronized heap case only).
 *
 * <p>Forcing the locked lane: {@code invalidateNoPinOrShrink()} retires the
 * D2a epoch lane JVM-wide, so every {@code writeInt64} below takes the exact
 * D2 synchronized body (monitor, {@code mutate()}, logical {@code bounds},
 * lifted-intersect scan, representation selection). Restored via
 * {@code resetForTests()} in {@code finally}.
 *
 * <ul>
 *   <li>Regression (exact allocation): on a little-endian host a fresh
 *       array's aligned locked writes must not materialize the lazy
 *       {@code heapView}/{@code heapEnvelope} {@code MemorySegment}s at all
 *       (the JFR {@code heapEnvelope} hot lane). Fails before the lane
 *       existed: the old segment store allocated both wrappers.
 *   <li>Positive (+): aligned full-word writes round-trip byte-exactly in
 *       little-endian order at word 0, a middle word, and the last aligned
 *       word; neighbours are preserved; pinned storage still round-trips
 *       through the retained segment lane; disjoint aligned words stay
 *       exact under concurrency (all under the Pin monitor).
 *   <li>Negative (-): unaligned/straddling writes keep the retained
 *       segment lane and stay byte-exact; out-of-logical-length aligned
 *       writes refuse (including into physical padding past a
 *       non-multiple-of-8 capacity) and write nothing; frozen aliases
 *       refuse. Blocked writes leave storage untouched.
 * </ul>
 *
 * <p>Run: {@code java --enable-native-access=ALL-UNNAMED -cp <rts>:<rts-test>
 * ghcjvm.rts.ByteArrayWriteInt64AlignedCheck}.
 */
public final class ByteArrayWriteInt64AlignedCheck {
  private ByteArrayWriteInt64AlignedCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static final boolean LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  public static int run() {
    FAILURES.clear();
    // Retire the epoch lane so writeInt64 takes the synchronized heap case.
    RtsSwitchPoints.invalidateNoPinOrShrink();
    try {
      alignedNoSegmentAllocation();
      alignedPositive();
      unalignedRetainedSegmentLane();
      boundsAndFrozenNegatives();
      pinnedRetainedSegmentLane();
      concurrentDisjointAligned();
    } catch (Throwable t) {
      check("w30-ran", false, t.toString());
    } finally {
      RtsSwitchPoints.resetForTests();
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

  private static Object field(ByteArray ba, String name) throws Exception {
    Field f = ByteArray.class.getDeclaredField(name);
    f.setAccessible(true);
    return f.get(ba);
  }

  /** Regression: aligned locked writes allocate no segment wrappers (LE). */
  private static void alignedNoSegmentAllocation() throws Exception {
    ByteArray ba = new ByteArray(32);
    ba.writeInt64(0, 0x0102030405060708L);
    ba.writeInt64(8, -1L);
    ba.writeInt64(24, Long.MIN_VALUE);
    // Capture before any verification read (payload() would materialize).
    boolean noView = field(ba, "heapView") == null;
    boolean noEnvelope = field(ba, "heapEnvelope") == null;
    check("w30-aligned-no-segment-allocation", !LE || (noView && noEnvelope),
        "heapViewNull=" + noView + " heapEnvelopeNull=" + noEnvelope);
    boolean ok = ba.readInt64(0) == 0x0102030405060708L
        && ba.readInt64(8) == -1L
        && ba.readInt64(24) == Long.MIN_VALUE;
    check("w30-aligned-values-after-noalloc", ok, "aligned round-trip mismatch");
  }

  /** Positive: byte-exact LE image, neighbour preservation, last word. */
  private static void alignedPositive() {
    ByteArray ba = new ByteArray(32);
    ba.writeInt64(0, 0xA0A1A2A3A4A5A6A7L);
    ba.writeInt64(8, 0xB0B1B2B3B4B5B6B7L);
    ba.writeInt64(16, 0L);
    ba.writeInt64(24, 0xD0D1D2D3D4D5D6D7L);
    // Rewrite the middle word; neighbours must not move.
    ba.writeInt64(8, 0x0102030405060708L);
    boolean ok = ba.readInt64(0) == 0xA0A1A2A3A4A5A6A7L
        && ba.readInt64(16) == 0L
        && ba.readInt64(24) == 0xD0D1D2D3D4D5D6D7L;
    check("w30-aligned-neighbours-preserved", ok, "neighbour word clobbered");
    // Independent byte-lane oracle: LE byte order of the rewritten word.
    boolean bytesOk = true;
    for (int k = 0; k < 8; k++) {
      long want = (0x0102030405060708L >>> (8 * k)) & 0xFFL;
      if ((ba.readInt8(8 + k) & 0xFFL) != want) {
        bytesOk = false;
      }
    }
    check("w30-aligned-le-bytes", bytesOk, "byte image is not little-endian lane");
    // Non-multiple-of-8 capacity: last fully in-range aligned word is at 8.
    ByteArray odd = new ByteArray(20);
    odd.writeInt64(8, 0x1122334455667788L);
    check("w30-aligned-odd-capacity",
        odd.readInt64(8) == 0x1122334455667788L, "odd-capacity aligned write mismatch");
  }

  /** Negative retained lane: unaligned/straddling writes use the segment. */
  private static void unalignedRetainedSegmentLane() throws Exception {
    ByteArray ba = new ByteArray(32);
    ba.writeInt64(0, -1L);
    ba.writeInt64(3, 0x0102030405060708L);
    check("w30-unaligned-roundtrip", ba.readInt64(3) == 0x0102030405060708L,
        "unaligned write/read mismatch");
    boolean headOk = ba.readInt8(0) == (byte) 0xFF
        && ba.readInt8(1) == (byte) 0xFF
        && ba.readInt8(2) == (byte) 0xFF;
    check("w30-unaligned-head-preserved", headOk, "unaligned write clobbered head bytes");
    // Straddle the word0/word1 boundary, then overwrite word1 aligned.
    ba.writeInt64(7, 0xA0A1A2A3A4A5A6A7L);
    ba.writeInt64(8, 0xB0B1B2B3B4B5B6B7L);
    // Bytes 3..10 now compose 08 07 06 05 A7 | B7 B6 B5 across the lanes.
    boolean straddleOk = (ba.readInt8(7) & 0xFFL) == 0xA7L
        && ba.readInt64(8) == 0xB0B1B2B3B4B5B6B7L
        && ba.readInt64(3) == 0xB5B6B7A705060708L;
    check("w30-straddle-then-aligned", straddleOk, "straddle/alignment overlap mismatch");
    // The retained segment lane materializes the cached view (LE or not).
    check("w30-unaligned-uses-segment", field(ba, "heapView") != null,
        "unaligned lane did not take the segment path");
  }

  /** Negative: logical bounds (incl. padding) and frozen refuse, no writes. */
  private static void boundsAndFrozenNegatives() throws Exception {
    // Capacity 20: words[2] physically exists (bytes 16..23) but bytes
    // 20..23 are padding beyond the logical length.
    ByteArray ba = new ByteArray(20);
    boolean refused = false;
    try {
      ba.writeInt64(16, -1L);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    long[] words = (long[]) field(ba, "words");
    check("w30-negative-refuses-into-padding",
        refused && words[2] == 0L, "padding write allowed or partially landed");
    refused = false;
    try {
      ba.writeInt64(13, -1L);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("w30-negative-refuses-past-end", refused, "write at 13 over length 20 allowed");
    refused = false;
    try {
      ba.writeInt64(-8, -1L);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("w30-negative-refuses-negative", refused && words[0] == 0L,
        "negative aligned write allowed or landed");
    // Boundary positive on the same array: 12+8 == 20 exactly.
    ba.writeInt64(12, 0x0102030405060708L);
    check("w30-boundary-exact-end-ok", ba.readInt64(12) == 0x0102030405060708L,
        "exact-end write mismatch");

    ByteArray frozen = ba.freeze();
    boolean frozenRefused = false;
    try {
      frozen.writeInt64(0, -1L);
    } catch (IllegalStateException expected) {
      frozenRefused = true;
    }
    check("w30-negative-frozen-refuses",
        frozenRefused && ba.readInt64(0) == 0L, "frozen write allowed or landed");
  }

  /** Retained lane: pinned storage serves aligned writes via its segment. */
  private static void pinnedRetainedSegmentLane() {
    ByteArray ba = new ByteArray(16);
    ByteBuffer view = ba.pin();
    ba.writeInt64(8, 0x0102030405060708L);
    boolean viewOk = true;
    for (int k = 0; k < 8; k++) {
      long want = (0x0102030405060708L >>> (8 * k)) & 0xFFL;
      if ((view.get(8 + k) & 0xFFL) != want) {
        viewOk = false;
      }
    }
    check("w30-pinned-view-le-bytes", viewOk, "pinned view does not hold the LE lane");
    ba.unpin();
    check("w30-pinned-roundtrip-after-unpin",
        ba.readInt64(8) == 0x0102030405060708L, "value lost across unpin");
  }

  /** Race: disjoint aligned locked writes never lose a store. */
  private static void concurrentDisjointAligned() throws Exception {
    final int iters = 2_000;
    ByteArray ba = new ByteArray(16);
    AtomicInteger lost = new AtomicInteger();
    Thread t0 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        long v = 0x1000000000000000L | k;
        ba.writeInt64(0, v);
        if (ba.readInt64(0) != v) {
          lost.incrementAndGet();
        }
      }
    });
    Thread t1 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        long v = 0x2000000000000000L | (k * 0x9E3779B1L);
        ba.writeInt64(8, v);
        if (ba.readInt64(8) != v) {
          lost.incrementAndGet();
        }
      }
    });
    t0.start();
    t1.start();
    t0.join();
    t1.join();
    boolean tailOk = ba.readInt64(0) == (0x1000000000000000L | (iters - 1))
        && ba.readInt64(8) == (0x2000000000000000L | ((iters - 1) * 0x9E3779B1L));
    check("w30-concurrent-disjoint-aligned", lost.get() == 0 && tailOk,
        "lost=" + lost.get() + " tailOk=" + tailOk);
  }
}
