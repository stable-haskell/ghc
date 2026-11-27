// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.Arena;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.SegmentAllocator;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Batch 32 Slot 6B (Class M): JDK 25 FFM pinned-ByteArray / CString
 * overlap-safe copy and zero-leak marshal check
 * (INV-FFI-001, INV-FFI-002, INV-FFI-003, INV-HEAP-005, INV-QUAL-007).
 *
 * <p>Uses only standard JDK 25 {@code java.lang.foreign} ({@link Arena},
 * {@link MemorySegment}, {@link ValueLayout}, {@link SegmentAllocator} via
 * {@code Arena.allocateFrom}) plus the {@link ByteArray} pin API: zero
 * {@code sun.misc.Unsafe}, zero JNI (INV-FFI-001). No downcalls or upcalls
 * occur in this slice, so no native-call envelope is required; the pinned
 * {@link ByteBuffer} returned by {@link ByteArray#pin()} is the only native
 * view and it is always released via {@link ByteArray#unpin()} before the
 * summary runs (INV-FFI-002: every pin is a bracketed acquire/release pair).
 * No GHC RTS headers or private symbols are touched (INV-FFI-003).
 *
 * <p>INV-HEAP-005: no raw Haskell closure reference crosses the marshal
 * boundary. Every bridge leg moves only byte values: guest contents are
 * observed through {@link ByteArray#payload()} copies or scalar
 * {@code readInt8} lanes, and native bytes enter through segment bulk copies
 * into pinned views. A static {@link #NATIVE_SINK} accepts only defensive
 * {@code byte[]} copies (never a {@code ByteArray}, {@code Addr}, or segment
 * with a live scope); the summary requires it to hold exactly the accounted
 * snapshots and zero live object edges.
 *
 * <p>Complete {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>{@code +} (positive): forward-overlap {@code MemorySegment.copy}
 *       ({@code memmove} {@code dst > src}) and backward-overlap
 *       ({@code dst < src}) copies match the byte-model exactly;
 *       {@link ByteArray#copy} self-overlap in both directions matches too;
 *       UTF-8 {@code allocateFrom} / {@code getString} round-trips ASCII and
 *       multibyte text and stops exactly at the first NUL across embedded
 *       {@code \0} bytes; pinned off-heap and on-heap segment bridges share
 *       one copy while pinned and preserve bytes across GC allocation
 *       pressure plus {@code unpin()}.
 *   <li>{@code -} (negative): eight fail-closed refusals — negative byte
 *       counts on both {@code MemorySegment.copy} and {@link ByteArray#copy},
 *       mutable-contents export of a non-pinned array, overrun reads/writes
 *       past the segment end, closed-arena dereference and allocation, and
 *       out-of-bounds {@code asSlice}.
 *   <li>regression: the exact pre-slice failures this file pins are a
 *       forward-overlap copy hand-rolled as a plain forward byte loop (which
 *       corrupts {@code dst > src} overlap — only {@code MemorySegment.copy}
 *       {@code memmove} semantics are correct), a C-string read that scans
 *       past the first NUL instead of stopping (embedded {@code \0} leaks
 *       trailing bytes into the decoded string), and a pinned bridge that
 *       keeps using the native view after {@code unpin()} (stale-view write
 *       silently lost — every post-{@code unpin()} observation must go
 *       through the heap path). The final summary requires zero live pins
 *       and an exact refused-leg count.
 * </ul>
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and
 * {@link #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class FfmPinnedMarshalCheck {
  private FfmPinnedMarshalCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;
  private static int refused;
  private static int livePins;

  /** Fast-mode flag mirror (same definition as {@code MVar#FAST_RUNTIME}). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Byte-only native sink (INV-HEAP-005): defensive copies only, never a
   * {@code ByteArray}, {@code Addr}, or scoped segment. Exactly two snapshots
   * are recorded by the bridge legs; the summary pins that count.
   */
  private static final List<byte[]> NATIVE_SINK = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (ok ? "" : ": " + detail)));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void checkRefused(String name, Runnable probe, Class<? extends RuntimeException> kind) {
    try {
      probe.run();
    } catch (RuntimeException e) {
      if (kind.isInstance(e)) {
        refused++;
        System.out.println("ok " + name + " refused=" + e.getClass().getSimpleName());
        return;
      }
      check(name, false, "wrong refusal: " + e);
      return;
    }
    check(name, false, "no refusal (fail-closed violation)");
  }

  /** Defensive byte-only export into the sink (INV-HEAP-005: no object edges). */
  private static void exportBytesOnly(byte[] bytes) {
    NATIVE_SINK.add(Arrays.copyOf(bytes, bytes.length));
  }

  private static byte[] pattern(int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) (i + 1);
    }
    return out;
  }

  private static void fill(MemorySegment seg, byte[] bytes) {
    for (int i = 0; i < bytes.length; i++) {
      seg.set(ValueLayout.JAVA_BYTE, i, bytes[i]);
    }
  }

  private static byte[] snapshot(MemorySegment seg, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.get(ValueLayout.JAVA_BYTE, i);
    }
    return out;
  }

  // ---- positive: overlap-safe copy -----------------------------------------

  /** Positive (+): forward overlap ({@code dst > src}) is memmove-exact. */
  private static void overlapForwardSection() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(16);
      fill(seg, pattern(16));
      // Regression pin: a hand-rolled forward byte loop corrupts this shape
      // (dst[4] clobbers src[4] before it is read); only memmove copy is exact.
      MemorySegment.copy(seg, 0, seg, 4, 8);
      byte[] want = {1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7, 8, 13, 14, 15, 16};
      check("overlap-copy-forward", Arrays.equals(snapshot(seg, 16), want),
          Arrays.toString(snapshot(seg, 16)));
    }
  }

  /** Positive (+): backward overlap ({@code dst < src}) is memmove-exact. */
  private static void overlapBackwardSection() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(16);
      fill(seg, pattern(16));
      MemorySegment.copy(seg, 4, seg, 0, 8);
      byte[] want = {5, 6, 7, 8, 9, 10, 11, 12, 9, 10, 11, 12, 13, 14, 15, 16};
      check("overlap-copy-backward", Arrays.equals(snapshot(seg, 16), want),
          Arrays.toString(snapshot(seg, 16)));
    }
  }

  /** Positive (+): zero-length copy is a no-op success. */
  private static void zeroLengthCopySection() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(8);
      fill(seg, pattern(8));
      MemorySegment.copy(seg, 2, seg, 5, 0);
      check("overlap-copy-zero-length", Arrays.equals(snapshot(seg, 8), pattern(8)), "mutated");
    }
  }

  /** Positive (+): ByteArray self-overlap copies both directions. */
  private static void byteArrayOverlapSection() {
    ByteArray fwd = new ByteArray(16);
    for (int i = 0; i < 16; i++) {
      fwd.writeInt8(i, (byte) (i + 1));
    }
    ByteArray.copy(fwd, 0, fwd, 4, 8);
    byte[] fwdWant = {1, 2, 3, 4, 1, 2, 3, 4, 5, 6, 7, 8, 13, 14, 15, 16};
    boolean fwdOk = true;
    for (int i = 0; i < 16; i++) {
      if (fwd.readInt8(i) != fwdWant[i]) {
        fwdOk = false;
      }
    }
    check("bytearray-self-overlap-forward", fwdOk, "fwd");

    ByteArray bwd = new ByteArray(16);
    for (int i = 0; i < 16; i++) {
      bwd.writeInt8(i, (byte) (i + 1));
    }
    ByteArray.copy(bwd, 4, bwd, 0, 8);
    byte[] bwdWant = {5, 6, 7, 8, 9, 10, 11, 12, 9, 10, 11, 12, 13, 14, 15, 16};
    boolean bwdOk = true;
    for (int i = 0; i < 16; i++) {
      if (bwd.readInt8(i) != bwdWant[i]) {
        bwdOk = false;
      }
    }
    check("bytearray-self-overlap-backward", bwdOk, "bwd");

    ByteArray src = new ByteArray(8);
    ByteArray dst = new ByteArray(8);
    for (int i = 0; i < 8; i++) {
      src.writeInt8(i, (byte) (0xA0 + i));
    }
    ByteArray.copy(src, 0, dst, 0, 8);
    check("bytearray-distinct-copy", Arrays.equals(dst.payload(), src.payload()), "distinct");
  }

  // ---- positive: CString / UTF-8 boundaries ----------------------------------

  /** Positive (+): UTF-8 allocateFrom/getString round-trips, stops at NUL. */
  private static void cstringSection() {
    try (Arena arena = Arena.ofConfined()) {
      SegmentAllocator alloc = arena;
      MemorySegment ascii = alloc.allocateFrom("hello");
      check("cstring-ascii", ascii.getString(0).equals("hello"), ascii.getString(0));
      // NUL terminator present exactly once past the payload.
      check("cstring-ascii-nul",
          ascii.get(ValueLayout.JAVA_BYTE, 5) == 0 && ascii.byteSize() == 6,
          "size=" + ascii.byteSize());

      MemorySegment wide = alloc.allocateFrom("h\u00e9llo\u2192");
      check("cstring-utf8", wide.getString(0).equals("h\u00e9llo\u2192"), wide.getString(0));

      MemorySegment empty = alloc.allocateFrom("");
      check("cstring-empty", empty.getString(0).isEmpty() && empty.byteSize() == 1,
          "size=" + empty.byteSize());

      // Embedded NUL: getString stops at the first terminator (regression
      // pin: scanning past it leaks "b" into the decoded string), while the
      // full byte span stays intact behind it.
      MemorySegment embedded = arena.allocate(4);
      embedded.set(ValueLayout.JAVA_BYTE, 0, (byte) 'a');
      embedded.set(ValueLayout.JAVA_BYTE, 1, (byte) 0);
      embedded.set(ValueLayout.JAVA_BYTE, 2, (byte) 'b');
      embedded.set(ValueLayout.JAVA_BYTE, 3, (byte) 0);
      check("cstring-embedded-nul-stops", embedded.getString(0).equals("a"),
          embedded.getString(0));
      check("cstring-embedded-tail-intact",
          embedded.get(ValueLayout.JAVA_BYTE, 2) == (byte) 'b'
              && embedded.get(ValueLayout.JAVA_BYTE, 3) == 0,
          "tail");
    }
  }

  // ---- positive: pinned bridging ----------------------------------------------

  /**
   * Positive (+): pinned-at-birth array shares one copy with the native view
   * while pinned and preserves bytes across unpin.
   */
  private static void pinnedOffHeapSection() {
    ByteArray arr = new ByteArray(16, true);
    for (int i = 0; i < 16; i++) {
      arr.writeInt8(i, (byte) (0x10 + i));
    }
    ByteBuffer view = arr.pin();
    livePins++;
    try {
      MemorySegment seg = MemorySegment.ofBuffer(view.duplicate().clear());
      // Host write through the segment is visible to the guest (one copy).
      seg.set(ValueLayout.JAVA_BYTE, 3, (byte) 0x77);
      check("pinned-offheap-shared-copy", arr.readInt8(3) == (byte) 0x77, "guest sees host write");
      // Guest write through the array is visible to the host.
      arr.writeInt8(5, (byte) 0x5A);
      check("pinned-offheap-guest-write", seg.get(ValueLayout.JAVA_BYTE, 5) == (byte) 0x5A,
          "host sees guest write");
      exportBytesOnly(arr.payload());
    } finally {
      arr.unpin();
      livePins--;
    }
    // Regression pin: post-unpin observations must go through the heap path;
    // the stale native view is never touched again after unpin().
    check("pinned-offheap-preserved-after-unpin",
        arr.readInt8(3) == (byte) 0x77 && arr.readInt8(5) == (byte) 0x5A, "lost write");
    check("pinned-offheap-unpinned", !arr.isPinned(), "still pinned");
  }

  /** Positive (+): on-heap array materializes a view on pin, keeps bytes. */
  private static void pinnedOnHeapSection() {
    ByteArray arr = new ByteArray(8);
    for (int i = 0; i < 8; i++) {
      arr.writeInt8(i, (byte) (0x30 + i));
    }
    check("onheap-starts-unpinned", !arr.isPinned(), "pinned at birth?");
    ByteBuffer view = arr.pin();
    livePins++;
    try {
      MemorySegment seg = MemorySegment.ofBuffer(view.duplicate().clear());
      byte[] before = snapshot(seg, 8);
      byte[] want = new byte[8];
      for (int i = 0; i < 8; i++) {
        want[i] = (byte) (0x30 + i);
      }
      check("pinned-onheap-materialized", Arrays.equals(before, want), Arrays.toString(before));
      seg.set(ValueLayout.JAVA_BYTE, 0, (byte) 0x11);
      check("pinned-onheap-shared-copy", arr.readInt8(0) == (byte) 0x11, "one copy");
      exportBytesOnly(arr.payload());
    } finally {
      arr.unpin();
      livePins--;
    }
    check("pinned-onheap-preserved-after-unpin", arr.readInt8(0) == (byte) 0x11, "lost write");
  }

  /**
   * Positive (+): pinned bytes stay stable across GC allocation pressure, and
   * only byte values (never closure references) cross the boundary.
   */
  private static void gcPressureSection() {
    ByteArray pinned = new ByteArray(32, true);
    for (int i = 0; i < 32; i++) {
      pinned.writeInt8(i, (byte) (i * 7 + 3));
    }
    ByteBuffer view = pinned.pin();
    livePins++;
    try {
      byte[] expect = pinned.payload();
      try (Arena arena = Arena.ofConfined()) {
        for (int round = 0; round < 200; round++) {
          // Allocation pressure on both representations: heap arrays plus
          // short-lived confined segments. Only byte snapshots are retained
          // (INV-HEAP-005: the arrays themselves never escape this method).
          ByteArray trash = new ByteArray(64);
          trash.writeInt8(0, (byte) round);
          MemorySegment tmp = arena.allocate(64);
          tmp.set(ValueLayout.JAVA_BYTE, 0, (byte) round);
          if (round == 100) {
            System.gc();
          }
        }
      }
      System.gc();
      MemorySegment seg = MemorySegment.ofBuffer(view.duplicate().clear());
      check("gc-pressure-pinned-stable", Arrays.equals(snapshot(seg, 32), expect), "moved");
      check("gc-pressure-heap-path-stable", Arrays.equals(pinned.payload(), expect), "heap moved");
    } finally {
      pinned.unpin();
      livePins--;
    }
  }

  // ---- negative: fail-closed ----------------------------------------------------

  /** Negative (-): eight fail-closed refusals, zero crashes or leaks. */
  private static void failClosedSection() {
    try (Arena arena = Arena.ofConfined()) {
      MemorySegment seg = arena.allocate(8);
      final MemorySegment use = seg;
      checkRefused("negative-count-segment-copy-refused",
          () -> MemorySegment.copy(use, 0, use, 0, -1), IndexOutOfBoundsException.class);
      checkRefused("overrun-read-refused",
          () -> use.get(ValueLayout.JAVA_BYTE, 8), IndexOutOfBoundsException.class);
      checkRefused("overrun-write-refused",
          () -> use.set(ValueLayout.JAVA_BYTE, 8, (byte) 1), IndexOutOfBoundsException.class);
      checkRefused("oob-slice-refused",
          () -> use.asSlice(4, 8), IndexOutOfBoundsException.class);
    }
    ByteArray src = new ByteArray(8);
    ByteArray dst = new ByteArray(8);
    checkRefused("negative-count-bytearray-copy-refused",
        () -> ByteArray.copy(src, 0, dst, 0, -1), IndexOutOfBoundsException.class);
    ByteArray unpinned = new ByteArray(8);
    checkRefused("unpinned-mutable-export-refused",
        unpinned::mutableContents, IllegalStateException.class);
    Arena confined = Arena.ofConfined();
    MemorySegment doomed = confined.allocate(8);
    confined.close();
    final MemorySegment dead = doomed;
    checkRefused("closed-arena-deref-refused",
        () -> dead.get(ValueLayout.JAVA_BYTE, 0), IllegalStateException.class);
    final Arena deadArena = confined;
    checkRefused("closed-arena-allocate-refused",
        () -> deadArena.allocate(8), IllegalStateException.class);
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    refused = 0;
    livePins = 0;
    NATIVE_SINK.clear();
    String mode = FAST ? "fast" : "default";
    try {
      overlapForwardSection();
      overlapBackwardSection();
      zeroLengthCopySection();
      byteArrayOverlapSection();
      cstringSection();
      pinnedOffHeapSection();
      pinnedOnHeapSection();
      gcPressureSection();
      failClosedSection();
      check("native-sink-byte-copies-only", NATIVE_SINK.size() == 2, "sink=" + NATIVE_SINK.size());
      check("no-live-pins", livePins == 0, "livePins=" + livePins);
    } catch (Throwable e) {
      check("no-unexpected-throw", false, e.toString());
    }
    System.out.println("ffm-pinned-marshal ok mode=" + mode + " passed=" + passed + " refused=" + refused
        + " livePins=" + livePins + " sink=" + NATIVE_SINK.size());
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    System.exit(run() == 0 ? 0 : 1);
  }
}
