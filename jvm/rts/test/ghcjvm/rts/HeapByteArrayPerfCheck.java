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
      shrinkResizeFreeze();
    } catch (Throwable t) {
      check("heapba-ran-resize", false, t.toString());
    }
    try {
      allocThroughput();
    } catch (Throwable t) {
      check("heapba-ran-perf", false, t.toString());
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
    System.out.println("heapba-throughput: " + iters + " allocs in "
        + String.format("%.3f", secs) + "s ("
        + String.format("%.0f", iters / secs) + " allocs/s)");
    check("heapba-throughput-checksum", acc == expect, "checksum mismatch");
  }
}
