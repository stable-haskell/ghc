// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * WT-1A heap-{@code ByteArray} regression probe: unpinned {@code ByteArray#}s
 * stay on the Java heap (no off-heap arena, no cleaner, no {@code
 * NativeSegment} owner), serve every indexed and unaligned lane, and keep the
 * copy/compare/set/shrink/resize contracts. Also measures the allocation
 * throughput of the unpinned limb-temporary shape ({@code newByteArray(32)} +
 * word traffic) that backs {@code BigNat} and builder buffers.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.HeapByteArrayPerfCheck}.
 * Also driven by {@link SelfCheck}.
 */
public final class HeapByteArrayPerfCheck {
  private HeapByteArrayPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. Callable from {@link SelfCheck}. */
  public static int run() {
    FAILURES.clear();
    try {
      unpinnedStaysHeap();
    } catch (Throwable t) {
      check("heapba-ran-heap", false, t.toString());
    }
    try {
      indexedLanes();
    } catch (Throwable t) {
      check("heapba-ran-indexed", false, t.toString());
    }
    try {
      unalignedLanes();
    } catch (Throwable t) {
      check("heapba-ran-unaligned", false, t.toString());
    }
    try {
      copyCompareSet();
    } catch (Throwable t) {
      check("heapba-ran-copy", false, t.toString());
    }
    try {
      compareFastPath();
    } catch (Throwable t) {
      check("heapba-ran-compare-fast", false, t.toString());
    }
    try {
      copyFastPath();
    } catch (Throwable t) {
      check("heapba-ran-copy-fast", false, t.toString());
    }
    try {
      shrinkResizeFreeze();
    } catch (Throwable t) {
      check("heapba-ran-resize", false, t.toString());
    }
    try {
      allocThroughput();
    } catch (Throwable t) {
      check("heapba-ran-perf", false, t.toString());
    }
    try {
      concurrentDisjointInt8();
    } catch (Throwable t) {
      check("heapba-ran-disjoint-int8", false, t.toString());
    }
    try {
      concurrentDisjointInt32();
    } catch (Throwable t) {
      check("heapba-ran-disjoint-int32", false, t.toString());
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

  /** Unpinned arrays carry no native owner and refuse the contents paths. */
  private static void unpinnedStaysHeap() {
    ByteArray ba = ByteArrayOps.newByteArray(64);
    check("heapba-unpinned-shape",
        ba.length() == 64 && ba.capacity() == 64 && !ba.isFrozen(), "len=" + ba.length());
    check("heapba-unpinned-not-pinned", !ba.isPinned() && !ba.isWeaklyPinned(), "pinned?");
    check("heapba-unpinned-no-owner", ba.nativeSegment() == null, "owner installed");
    ByteArrayOps.writeInt64(ba, 0, 0x0102030405060708L);
    ByteArrayOps.writeWord8(ba, 8, 0xAA);
    check("heapba-plain-rw-no-owner",
        ba.nativeSegment() == null
            && ByteArrayOps.indexInt64(ba, 0) == 0x0102030405060708L
            && ByteArrayOps.indexWord8(ba, 8) == 0xAAL,
        "plain R/W installed an owner or misread");
    boolean mutableRefused = false;
    try {
      ByteArrayOps.mutableByteArrayContents(ba);
    } catch (IllegalStateException expected) {
      mutableRefused = true;
    }
    check("heapba-mutable-contents-refuses", mutableRefused, "unpinned mutable contents allowed");
    boolean frozenRefused = false;
    try {
      ByteArrayOps.byteArrayContents(ba.freeze());
    } catch (IllegalStateException expected) {
      frozenRefused = true;
    }
    check("heapba-frozen-contents-refuses", frozenRefused, "unpinned frozen contents allowed");
    // Pinned control: the contents path still works when declared pinned.
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(32);
    check("heapba-pinned-control",
        pinned.isPinned() && ByteArrayOps.mutableByteArrayContents(pinned) != null,
        "pinned contents path broken");
  }

  /** Every element-indexed lane round-trips on an unpinned array. */
  private static void indexedLanes() {
    ByteArray ba = ByteArrayOps.newByteArray(64);
    // Disjoint byte spans: w64[0,8) i32[8,12) w16[12,14) i8[14] ch[15]
    // f32[16,20) wc[20,24) f64[24,32) f64[40,48).
    ByteArrayOps.writeWord64(ba, 0, 0xFEDCBA9876543210L);
    ByteArrayOps.writeInt32(ba, 2, -123456789);
    ByteArrayOps.writeWord16(ba, 6, 0xABCD);
    ByteArrayOps.writeInt8(ba, 14, -5);
    ByteArrayOps.writeChar(ba, 15, 'Z');
    ByteArrayOps.writeFloatBits(ba, 4, Float.floatToRawIntBits(1.5f));
    ByteArrayOps.writeWideChar(ba, 5, 0x20AC);
    ByteArrayOps.writeDoubleBits(ba, 3, Double.doubleToRawLongBits(-2.25));
    ByteArrayOps.writeDoubleBits(ba, 5, Double.doubleToRawLongBits(0.5));
    boolean ok = ByteArrayOps.indexWord64(ba, 0) == 0xFEDCBA9876543210L
        && ByteArrayOps.indexInt32(ba, 2) == -123456789L
        && ByteArrayOps.indexWord16(ba, 6) == 0xABCDL
        && ByteArrayOps.indexInt8(ba, 14) == -5
        && ByteArrayOps.indexChar(ba, 15) == 'Z'
        && Float.intBitsToFloat((int) ByteArrayOps.indexFloatBits(ba, 4)) == 1.5f
        && ByteArrayOps.indexWideChar(ba, 5) == 0x20ACL
        && Double.longBitsToDouble(ByteArrayOps.indexDoubleBits(ba, 3)) == -2.25
        && Double.longBitsToDouble(ByteArrayOps.indexDoubleBits(ba, 5)) == 0.5;
    check("heapba-indexed-lanes", ok, "indexed lane mismatch");
  }

  /**
   * Byte-offset lanes at unaligned offsets must not fault with a misaligned
   * access: heap backing serves them through the unaligned handles.
   */
  private static void unalignedLanes() {
    ByteArray ba = ByteArrayOps.newByteArray(64);
    ByteArrayOps.writeAsInt16(ba, 1, 0x1234);
    ByteArrayOps.writeAsInt32(ba, 3, 0x89ABCDEF);
    ByteArrayOps.writeAsInt64(ba, 9, 0x1122334455667788L);
    ByteArrayOps.writeAsFloatBits(ba, 17, Float.floatToRawIntBits(3.75f));
    ByteArrayOps.writeAsDoubleBits(ba, 21, Double.doubleToRawLongBits(0.125));
    boolean ok = ByteArrayOps.asInt16(ba, 1) == 0x1234L
        && ByteArrayOps.asWord32(ba, 3) == 0x89ABCDEFL
        && ByteArrayOps.asInt64(ba, 9) == 0x1122334455667788L
        && Float.intBitsToFloat((int) ByteArrayOps.asFloatBits(ba, 17)) == 3.75f
        && Double.longBitsToDouble(ByteArrayOps.asDoubleBits(ba, 21)) == 0.125;
    check("heapba-unaligned-lanes", ok, "unaligned lane mismatch or fault");
    // Overlapping unaligned writes stay byte-exact.
    ByteArrayOps.writeAsWord16(ba, 0, 0xFFFF);
    ByteArrayOps.writeAsWord16(ba, 1, 0x0000);
    check("heapba-unaligned-overlap",
        ByteArrayOps.asWord16(ba, 0) == 0x00FFL && ByteArrayOps.asWord16(ba, 1) == 0x0000L,
        "overlapping unaligned write mismatch");
  }

  /** Copy (including overlap), compare, and setRange keep their contracts. */
  private static void copyCompareSet() {
    ByteArray src = ByteArrayOps.newByteArray(32);
    ByteArray dst = ByteArrayOps.newByteArray(32);
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(src, i, i);
    }
    ByteArrayOps.copy(src, 0, dst, 0, 32);
    check("heapba-copy-full", ByteArrayOps.compare(src, 0, dst, 0, 32) == 0, "full copy differs");
    // memmove overlap: shift [0,16) to [8,24) inside one array.
    ByteArrayOps.copy(dst, 0, dst, 8, 16);
    boolean overlapOk = true;
    for (int i = 0; i < 16; i++) {
      if (ByteArrayOps.indexWord8(dst, 8 + i) != i) {
        overlapOk = false;
      }
    }
    check("heapba-copy-overlap", overlapOk, "overlapping copy differs");
    ByteArrayOps.writeWord8(dst, 0, 0xFF);
    check("heapba-compare-sign",
        ByteArrayOps.compare(src, 0, src, 0, 32) == 0
            && ByteArrayOps.compare(dst, 0, src, 0, 32) > 0
            && ByteArrayOps.compare(src, 0, dst, 0, 32) < 0,
        "compare sign wrong");
    ByteArrayOps.set(src, 4, 8, 0x7E);
    boolean setOk = true;
    for (int i = 0; i < 32; i++) {
      long want = (i >= 4 && i < 12) ? 0x7EL : (long) i;
      if (ByteArrayOps.indexWord8(src, i) != want) {
        setOk = false;
      }
    }
    check("heapba-set-range", setOk, "setRange mismatch");
  }

  /** Unpinned compare fast path: aligned/unaligned, head/tail diffs, signs. */
  private static void compareFastPath() {
    ByteArray a = ByteArrayOps.newByteArray(40);
    ByteArray b = ByteArrayOps.newByteArray(40);
    for (int i = 0; i < 40; i++) {
      ByteArrayOps.writeWord8(a, i, i * 3 + 1);
      ByteArrayOps.writeWord8(b, i, i * 3 + 1);
    }
    check("heapba-cmp-aligned-equal", ByteArrayOps.compare(a, 0, b, 0, 32) == 0, "equal differs");
    check("heapba-cmp-self", ByteArrayOps.compare(a, 8, a, 8, 16) == 0, "self differs");
    check("heapba-cmp-empty", ByteArrayOps.compare(a, 40, b, 40, 0) == 0, "empty differs");
    // First-word diff, aligned: sign follows the unsigned byte order.
    ByteArrayOps.writeWord8(b, 0, 0xFF);
    check("heapba-cmp-aligned-first-diff",
        ByteArrayOps.compare(a, 0, b, 0, 32) < 0
            && ByteArrayOps.compare(b, 0, a, 0, 32) > 0,
        "first-diff sign wrong");
    ByteArrayOps.writeWord8(b, 0, 1);
    // Last-word diff, aligned.
    ByteArrayOps.writeWord8(b, 31, 0xFF);
    check("heapba-cmp-aligned-last-diff",
        ByteArrayOps.compare(a, 0, b, 0, 32) < 0
            && ByteArrayOps.compare(b, 0, a, 0, 32) > 0,
        "last-diff sign wrong");
    ByteArrayOps.writeWord8(b, 31, 31 * 3 + 1);
    check("heapba-cmp-aligned-restored", ByteArrayOps.compare(a, 0, b, 0, 32) == 0, "restore differs");
    // Tail diff: n is not a word multiple; the diff sits in the tail bytes.
    ByteArrayOps.writeWord8(b, 34, 0xFF);
    check("heapba-cmp-aligned-tail-diff",
        ByteArrayOps.compare(a, 0, b, 0, 35) < 0
            && ByteArrayOps.compare(b, 0, a, 0, 35) > 0
            && ByteArrayOps.compare(a, 0, b, 0, 34) == 0,
        "tail-diff wrong");
    ByteArrayOps.writeWord8(b, 34, 34 * 3 + 1);
    check("heapba-cmp-aligned-tail-equal",
        ByteArrayOps.compare(a, 0, b, 0, 35) == 0, "tail-equal differs");
    // Unaligned offsets: equal, first-diff, last-diff.
    check("heapba-cmp-unaligned-equal",
        ByteArrayOps.compare(a, 1, b, 1, 37) == 0, "unaligned equal differs");
    ByteArrayOps.writeWord8(b, 1, 0xFF);
    check("heapba-cmp-unaligned-first-diff",
        ByteArrayOps.compare(a, 1, b, 1, 37) < 0
            && ByteArrayOps.compare(b, 1, a, 1, 37) > 0,
        "unaligned first-diff sign wrong");
    ByteArrayOps.writeWord8(b, 1, 1 * 3 + 1);
    ByteArrayOps.writeWord8(b, 37, 0xFF);
    check("heapba-cmp-unaligned-last-diff",
        ByteArrayOps.compare(a, 1, b, 1, 37) < 0
            && ByteArrayOps.compare(b, 1, a, 1, 37) > 0,
        "unaligned last-diff sign wrong");
    ByteArrayOps.writeWord8(b, 37, 37 * 3 + 1);
    // Same array, overlapping ranges: [0,16) vs [8,24) differ at index 0.
    check("heapba-cmp-overlap-same",
        ByteArrayOps.compare(a, 0, a, 8, 16) != 0
            && ByteArrayOps.compare(a, 0, a, 0, 40) == 0,
        "same-array overlap wrong");
    // Frozen unpinned arrays compare without monitors too.
    ByteArray frozen = ByteArrayOps.freeze(a);
    check("heapba-cmp-frozen", ByteArrayOps.compare(frozen, 0, b, 0, 40) == 0, "frozen differs");
    // Out-of-range compares refuse.
    boolean refused = false;
    try {
      ByteArrayOps.compare(a, 0, b, 0, 41);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("heapba-cmp-refuses-past-end", refused, "past-end compare allowed");
    refused = false;
    try {
      ByteArrayOps.compare(a, 0, b, 0, -1);
    } catch (IndexOutOfBoundsException | ArithmeticException expected) {
      refused = true;
    }
    check("heapba-cmp-refuses-negative", refused, "negative compare allowed");
  }

  /** Unpinned copy fast path: aligned/unaligned, overlap both directions. */
  private static void copyFastPath() {
    ByteArray src = ByteArrayOps.newByteArray(32);
    ByteArray dst = ByteArrayOps.newByteArray(32);
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(src, i, 0xA0 + i);
    }
    // Aligned word-multiple copy (System.arraycopy path).
    ByteArrayOps.copy(src, 0, dst, 0, 32);
    check("heapba-copy-aligned-full", ByteArrayOps.compare(src, 0, dst, 0, 32) == 0, "aligned copy differs");
    // Aligned sub-range at a word offset.
    ByteArrayOps.set(dst, 0, 32, (byte) 0);
    ByteArrayOps.copy(src, 8, dst, 16, 16);
    boolean subOk = true;
    for (int i = 0; i < 32; i++) {
      long want = (i >= 16 && i < 32) ? 0xA0L + (i - 8) : 0L;
      if (ByteArrayOps.indexWord8(dst, i) != want) {
        subOk = false;
      }
    }
    check("heapba-copy-aligned-sub", subOk, "aligned sub-range differs");
    // Unaligned offsets and odd length (segment path).
    ByteArrayOps.set(dst, 0, 32, (byte) 0);
    ByteArrayOps.copy(src, 1, dst, 3, 17);
    boolean unOk = true;
    for (int i = 0; i < 32; i++) {
      long want = (i >= 3 && i < 20) ? 0xA0L + (i - 2) : 0L;
      if (ByteArrayOps.indexWord8(dst, i) != want) {
        unOk = false;
      }
    }
    check("heapba-copy-unaligned", unOk, "unaligned copy differs");
    // Overlapping same-array copies in both directions, aligned and not.
    ByteArray both = ByteArrayOps.newByteArray(32);
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(both, i, i);
    }
    ByteArrayOps.copy(both, 0, both, 8, 16);
    boolean fwdOk = true;
    for (int i = 0; i < 16; i++) {
      if (ByteArrayOps.indexWord8(both, 8 + i) != i) {
        fwdOk = false;
      }
    }
    check("heapba-copy-overlap-fwd", fwdOk, "forward overlap differs");
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(both, i, 0x40 + i);
    }
    ByteArrayOps.copy(both, 8, both, 0, 16);
    boolean backOk = true;
    for (int i = 0; i < 16; i++) {
      if (ByteArrayOps.indexWord8(both, i) != 0x40 + 8 + i) {
        backOk = false;
      }
    }
    check("heapba-copy-overlap-back", backOk, "backward overlap differs");
    for (int i = 0; i < 32; i++) {
      ByteArrayOps.writeWord8(both, i, i);
    }
    ByteArrayOps.copy(both, 1, both, 5, 13);
    boolean unOverlapOk = true;
    for (int i = 0; i < 13; i++) {
      if (ByteArrayOps.indexWord8(both, 5 + i) != 1 + i) {
        unOverlapOk = false;
      }
    }
    check("heapba-copy-overlap-unaligned", unOverlapOk, "unaligned overlap differs");
    // Zero-length copy at the exact end is a no-op.
    ByteArrayOps.copy(src, 32, dst, 32, 0);
    check("heapba-copy-empty", ByteArrayOps.compare(src, 0, dst, 0, 0) == 0, "empty copy failed");
    // Copies into frozen arrays refuse; past-end ranges refuse.
    ByteArray frozen = ByteArrayOps.freeze(ByteArrayOps.newByteArray(32));
    boolean refused = false;
    try {
      ByteArrayOps.copy(src, 0, frozen, 0, 32);
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("heapba-copy-refuses-frozen", refused, "copy into frozen allowed");
    refused = false;
    try {
      ByteArrayOps.copy(src, 0, dst, 0, 33);
    } catch (IndexOutOfBoundsException expected) {
      refused = true;
    }
    check("heapba-copy-refuses-past-end", refused, "past-end copy allowed");
  }

  /** Shrink zeroes the tail, in-place resize reuses storage, grow copies. */
  private static void shrinkResizeFreeze() {
    ByteArray ba = ByteArrayOps.newByteArray(64);
    for (int i = 0; i < 8; i++) {
      ByteArrayOps.writeWord64(ba, i, ~0L);
    }
    ByteArrayOps.shrink(ba, 16);
    check("heapba-shrink-len", ByteArrayOps.sizeof(ba) == 16, "len=" + ByteArrayOps.sizeof(ba));
    byte[] tail = ba.payload();
    boolean tailZero = true;
    for (int i = 16; i < 64; i++) {
      if (tail[i] != 0) {
        tailZero = false;
      }
    }
    check("heapba-shrink-zeroes", tailZero, "dropped tail not zeroed");
    ByteArray same = ByteArrayOps.resize(ba, 64);
    check("heapba-resize-inplace", same == ba && ByteArrayOps.sizeof(ba) == 64, "in-place grow moved");
    boolean regrowZero = true;
    for (int i = 16; i < 64; i++) {
      if (ByteArrayOps.indexWord8(ba, i) != 0) {
        regrowZero = false;
      }
    }
    check("heapba-regrow-zero", regrowZero, "regrown span not zero");
    ByteArray grown = ByteArrayOps.resize(ba, 128);
    check("heapba-resize-grow",
        grown != ba && ByteArrayOps.sizeof(grown) == 128
            && ByteArrayOps.indexWord64(grown, 0) == ~0L,
        "growing resize lost the prefix");
    ByteArray frozen = ByteArrayOps.freeze(ba);
    check("heapba-freeze-thaw",
        frozen.isFrozen() && ByteArrayOps.sizeof(frozen) == 64
            && !ByteArrayOps.thaw(frozen).isFrozen(),
        "freeze/thaw shape wrong");
  }

  /**
   * Two threads write disjoint {@code Int8} lanes (byte offsets 0 and 1)
   * within the same 64-bit word 10,000 times each. Every write is read back
   * on the same thread: a torn 64-bit read-modify-write on {@code words[0]}
   * (or a lost in-flight heap write) surfaces as a read-back mismatch. The
   * final bytes must equal each lane's last value. ADR 0022 D2 requires all
   * plain lanes to hold the shared {@code Pin} monitor, so the loss count
   * must be 0.
   */
  private static void concurrentDisjointInt8() throws Exception {
    final int iters = 10_000;
    ByteArray ba = ByteArrayOps.newByteArray(8);
    final java.util.concurrent.atomic.AtomicInteger lost = new java.util.concurrent.atomic.AtomicInteger();
    Thread t0 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        byte v = (byte) (k & 0xFF);
        ByteArrayOps.writeWord8(ba, 0, v & 0xFFL);
        if (ByteArrayOps.indexWord8(ba, 0) != (v & 0xFFL)) {
          lost.incrementAndGet();
        }
      }
    });
    Thread t1 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        byte v = (byte) ((k * 31 + 17) & 0xFF);
        ByteArrayOps.writeWord8(ba, 1, v & 0xFFL);
        if (ByteArrayOps.indexWord8(ba, 1) != (v & 0xFFL)) {
          lost.incrementAndGet();
        }
      }
    });
    t0.start();
    t1.start();
    t0.join();
    t1.join();
    byte last0 = (byte) ((iters - 1) & 0xFF);
    byte last1 = (byte) (((iters - 1) * 31 + 17) & 0xFF);
    boolean tailOk = ByteArrayOps.indexWord8(ba, 0) == (last0 & 0xFFL)
        && ByteArrayOps.indexWord8(ba, 1) == (last1 & 0xFFL);
    check("heapba-disjoint-int8-no-loss", lost.get() == 0 && tailOk,
        "lost=" + lost.get() + " tailOk=" + tailOk);
  }

  /**
   * Two threads write disjoint aligned {@code Int32} lanes (byte offsets 0
   * and 4) within the same 64-bit word 10,000 times each. Same read-back
   * discipline as {@link #concurrentDisjointInt8}: any torn 32-bit lane
   * store on {@code words[0]} surfaces as a mismatch, and the final lanes
   * must equal each thread's last value.
   */
  private static void concurrentDisjointInt32() throws Exception {
    final int iters = 10_000;
    ByteArray ba = ByteArrayOps.newByteArray(8);
    final java.util.concurrent.atomic.AtomicInteger lost = new java.util.concurrent.atomic.AtomicInteger();
    Thread t0 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        int v = 0x10000000 | k;
        ByteArrayOps.writeAsInt32(ba, 0, v & 0xFFFFFFFFL);
        if (ByteArrayOps.asWord32(ba, 0) != (v & 0xFFFFFFFFL)) {
          lost.incrementAndGet();
        }
      }
    });
    Thread t1 = new Thread(() -> {
      for (int k = 0; k < iters; k++) {
        int v = 0x20000000 | (k * 0x9E3779B1);
        ByteArrayOps.writeAsInt32(ba, 4, v & 0xFFFFFFFFL);
        if (ByteArrayOps.asWord32(ba, 4) != (v & 0xFFFFFFFFL)) {
          lost.incrementAndGet();
        }
      }
    });
    t0.start();
    t1.start();
    t0.join();
    t1.join();
    int last0 = 0x10000000 | (iters - 1);
    int last1 = 0x20000000 | ((iters - 1) * 0x9E3779B1);
    boolean tailOk = ByteArrayOps.asWord32(ba, 0) == (last0 & 0xFFFFFFFFL)
        && ByteArrayOps.asWord32(ba, 4) == (last1 & 0xFFFFFFFFL);
    check("heapba-disjoint-int32-no-loss", lost.get() == 0 && tailOk,
        "lost=" + lost.get() + " tailOk=" + tailOk);
  }

  /**
   * 100,000 unpinned 32-byte allocations with limb-style word traffic; asserts
   * the checksum (no silent miscompile) and reports throughput.
   */
  private static void allocThroughput() {
    final int iters = 100_000;
    long acc = 0;
    long start = System.nanoTime();
    for (int k = 0; k < iters; k++) {
      ByteArray ba = ByteArrayOps.newByteArray(32);
      ByteArrayOps.writeWord64(ba, 0, k);
      ByteArrayOps.writeWord64(ba, 1, ~k);
      ByteArrayOps.writeWord64(ba, 2, k * 0x9E3779B97F4A7C15L);
      ByteArrayOps.writeWord64(ba, 3, Long.reverseBytes(k));
      acc += ByteArrayOps.indexWord64(ba, 0)
          + ByteArrayOps.indexWord64(ba, 1)
          + ByteArrayOps.indexWord64(ba, 2)
          + ByteArrayOps.indexWord64(ba, 3);
    }
    long elapsedNs = System.nanoTime() - start;
    long expect = 0;
    for (int k = 0; k < iters; k++) {
      expect += k + ~k + k * 0x9E3779B97F4A7C15L + Long.reverseBytes(k);
    }
    double secs = elapsedNs / 1_000_000_000.0;
    // ok-prefixed like ffimh-perf: SelfCheck output stays machine-checkable
    // (tests/e2e/test_runtime.py requires every line to start with "ok ").
    System.out.println("ok heapba-throughput: " + iters + " allocs in "
        + String.format("%.3f", secs) + "s ("
        + String.format("%.0f", iters / secs) + " allocs/s)");
    check("heapba-throughput-checksum", acc == expect, "checksum mismatch");
  }
}
