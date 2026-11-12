// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Wave 8 scalar-memory fast-path checks: unpinned {@code ByteArray} scalar
 * lanes across every width and alignment (including straddling word lanes),
 * {@code Addr.plus(0L)} identity, and consolidated native {@code Addr}
 * scalar access over owned and borrowed segments.
 *
 * <p>Covers the positive lanes (heap words at every offset, float/double raw
 * bits incl. NaN payloads, pinned round-trip migration, owned/borrowed native
 * lanes) and the refusal edges (frozen writes, negative/out-of-bounds/
 * overflowing offsets on both carriers, closed-segment refusal shared by
 * co-owned addresses, lifted-cell overlap on pinned arrays and native
 * addresses).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave8ScalarMemoryCheck}.
 */
public final class Wave8ScalarMemoryCheck {
  private Wave8ScalarMemoryCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static void expectThrows(String name, Class<? extends Throwable> type, Runnable r) {
    try {
      r.run();
      check(name, false, "expected " + type.getSimpleName() + " but nothing was thrown");
    } catch (Throwable t) {
      check(name, type.isInstance(t), "threw " + t);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      heapScalarLanes();
    } catch (Throwable t) {
      check("w8-ran-heap-lanes", false, String.valueOf(t));
    }
    try {
      heapFloatDoubleBits();
    } catch (Throwable t) {
      check("w8-ran-float-bits", false, String.valueOf(t));
    }
    try {
      byteArrayNegative();
    } catch (Throwable t) {
      check("w8-ran-ba-negative", false, String.valueOf(t));
    }
    try {
      pinTransitionAndLifted();
    } catch (Throwable t) {
      check("w8-ran-pin-transition", false, String.valueOf(t));
    }
    try {
      plusZeroIdentity();
    } catch (Throwable t) {
      check("w8-ran-plus-zero", false, String.valueOf(t));
    }
    try {
      nativeScalarLanes();
    } catch (Throwable t) {
      check("w8-ran-native-lanes", false, String.valueOf(t));
    }
    try {
      addrNegative();
    } catch (Throwable t) {
      check("w8-ran-addr-negative", false, String.valueOf(t));
    }
    try {
      addrLiftedCells();
    } catch (Throwable t) {
      check("w8-ran-addr-lifted", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave8-scalar-memory-cases " + passed);
  }

  // --- Unpinned heap lanes at every offset, including straddling ---

  private static void heapScalarLanes() {
    ByteArray ba = new ByteArray(64);
    byte[] base = new byte[64];
    for (int i = 0; i < 64; i++) {
      base[i] = (byte) (i * 31 + 7);
      ba.writeInt8(i, base[i]);
    }
    // 16-bit at every offset (7, 15, ... straddle words).
    for (int i = 0; i + 2 <= 64; i++) {
      short want = (short) ((base[i] & 0xFF) | ((base[i + 1] & 0xFF) << 8));
      check("w8-heap-r16-" + i, ba.readInt16(i) == want, "at " + i);
    }
    // 32-bit at every offset (5..7, 13..15, ... straddle words).
    for (int i = 0; i + 4 <= 64; i++) {
      int want = (base[i] & 0xFF) | ((base[i + 1] & 0xFF) << 8)
          | ((base[i + 2] & 0xFF) << 16) | ((base[i + 3] & 0xFF) << 24);
      check("w8-heap-r32-" + i, ba.readInt32(i) == want, "at " + i);
    }
    // 64-bit at every offset (only multiples of 8 are aligned).
    for (int i = 0; i + 8 <= 64; i++) {
      long want = 0L;
      for (int b = 0; b < 8; b++) {
        want |= ((long) (base[i + b] & 0xFF)) << (8 * b);
      }
      check("w8-heap-r64-" + i, ba.readInt64(i) == want, "at " + i);
    }
    // Straddling stores change exactly their lane bytes, neighbors kept.
    int[] probes32 = new int[] {0, 1, -1, 0x01020304, Integer.MIN_VALUE, Integer.MAX_VALUE};
    for (int i = 0; i + 4 <= 64; i++) {
      int v = probes32[i % probes32.length] ^ (i * 0x9E3779B9);
      reset(ba, base);
      ba.writeInt32(i, v);
      boolean ok = ba.readInt32(i) == v;
      for (int k = 0; ok && k < 64; k++) {
        byte expect = (k >= i && k < i + 4) ? (byte) (v >>> (8 * (k - i))) : base[k];
        ok = ba.readInt8(k) == expect;
      }
      check("w8-heap-w32-" + i, ok, "at " + i + " v=" + Integer.toHexString(v));
    }
    short[] probes16 =
        new short[] {0, 1, -1, 0x1234, Short.MIN_VALUE, Short.MAX_VALUE, (short) 0xABCD};
    for (int i = 0; i + 2 <= 64; i++) {
      short v = probes16[i % probes16.length];
      reset(ba, base);
      ba.writeInt16(i, v);
      boolean ok = ba.readInt16(i) == v && ba.readInt8(i) == (byte) v
          && ba.readInt8(i + 1) == (byte) (v >>> 8);
      for (int k = 0; ok && k < 64; k++) {
        if (k == i || k == i + 1) {
          continue;
        }
        ok = ba.readInt8(k) == base[k];
      }
      check("w8-heap-w16-" + i, ok, "at " + i);
    }
    long[] probes64 = new long[] {0L, 1L, -1L, 0x0102030405060708L, Long.MIN_VALUE,
        Long.MAX_VALUE, 0xDEADBEEFCAFEBABEL};
    for (int i = 0; i + 8 <= 64; i++) {
      long v = probes64[i % probes64.length] + i;
      reset(ba, base);
      ba.writeInt64(i, v);
      boolean ok = ba.readInt64(i) == v;
      for (int b = 0; ok && b < 8; b++) {
        ok = ba.readInt8(i + b) == (byte) (v >>> (8 * b));
      }
      for (int k = 0; ok && k < 64; k++) {
        if (k >= i && k < i + 8) {
          continue;
        }
        ok = ba.readInt8(k) == base[k];
      }
      check("w8-heap-w64-" + i, ok, "at " + i);
    }
  }

  private static void reset(ByteArray ba, byte[] base) {
    for (int k = 0; k < base.length; k++) {
      ba.writeInt8(k, base[k]);
    }
  }

  // --- Float/Double raw bits at every alignment, heap and pinned ---

  private static void heapFloatDoubleBits() {
    int[] fbits = new int[] {0x00000000, 0x80000000, 0x3FC00000, 0x7F800000, 0xFF800000,
        0x7FC00000, 0x7FC00001, 0xFFC00002, 0x7FC01234, 0x7FA00000};
    long[] dbits = new long[] {0x0000000000000000L, 0x8000000000000000L, 0x3FF8000000000000L,
        0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
        0x7FF8000000000001L, 0xFFF8000000000001L, 0x7FF80123456789ABL, 0x7FF4000000000001L};
    ByteArray heap = new ByteArray(64);
    for (int f = 0; f < fbits.length; f++) {
      float v = Float.intBitsToFloat(fbits[f]);
      for (int i = 0; i + 4 <= 64; i++) {
        heap.writeFloat(i, v);
        boolean bitsOk = Float.floatToRawIntBits(heap.readFloat(i)) == fbits[f];
        boolean laneOk = heap.readInt32(i) == fbits[f];
        check("w8-heap-f32-" + f + "-" + i, bitsOk && laneOk, "at " + i);
      }
    }
    for (int d = 0; d < dbits.length; d++) {
      double v = Double.longBitsToDouble(dbits[d]);
      for (int i = 0; i + 8 <= 64; i++) {
        heap.writeDouble(i, v);
        boolean bitsOk = Double.doubleToRawLongBits(heap.readDouble(i)) == dbits[d];
        boolean laneOk = heap.readInt64(i) == dbits[d];
        check("w8-heap-f64-" + d + "-" + i, bitsOk && laneOk, "at " + i);
      }
    }
    // Same patterns on pinned storage (segment path) must agree bit-for-bit.
    ByteArray pinned = new ByteArray(64, true);
    pinned.pin();
    try {
      for (int f = 0; f < fbits.length; f++) {
        float v = Float.intBitsToFloat(fbits[f]);
        for (int a = 0; a < 8; a++) {
          int i = 8 + a;
          pinned.writeFloat(i, v);
          heap.writeFloat(i, v);
          check("w8-pinned-f32-" + f + "-" + a,
              Float.floatToRawIntBits(pinned.readFloat(i)) == fbits[f]
                  && pinned.readInt32(i) == heap.readInt32(i),
              "at " + i);
        }
      }
      for (int d = 0; d < dbits.length; d++) {
        double v = Double.longBitsToDouble(dbits[d]);
        for (int a = 0; a < 8; a++) {
          int i = 16 + a;
          pinned.writeDouble(i, v);
          check("w8-pinned-f64-" + d + "-" + a,
              Double.doubleToRawLongBits(pinned.readDouble(i)) == dbits[d],
              "at " + i);
        }
      }
    } finally {
      pinned.unpin();
    }
  }

  // --- ByteArray refusal edges ---

  private static void byteArrayNegative() {
    ByteArray ba = new ByteArray(16);
    final ByteArray fba = ba;
    expectThrows("w8-ba-neg-r8", IndexOutOfBoundsException.class, () -> fba.readInt8(-1));
    expectThrows("w8-ba-neg-r8-end", IndexOutOfBoundsException.class, () -> fba.readInt8(16));
    expectThrows("w8-ba-neg-r16", IndexOutOfBoundsException.class, () -> fba.readInt16(15));
    expectThrows("w8-ba-neg-w16", IndexOutOfBoundsException.class,
        () -> fba.writeInt16(-2, (short) 0));
    expectThrows("w8-ba-neg-r32", IndexOutOfBoundsException.class, () -> fba.readInt32(14));
    expectThrows("w8-ba-neg-w64", IndexOutOfBoundsException.class,
        () -> fba.writeInt64(9, 0L));
    expectThrows("w8-ba-neg-rf", IndexOutOfBoundsException.class, () -> fba.readFloat(13));
    expectThrows("w8-ba-neg-wd", IndexOutOfBoundsException.class,
        () -> fba.writeDouble(9, 0.0));
    // offset+width overflow must refuse, never wrap.
    expectThrows("w8-ba-neg-overflow-r", IndexOutOfBoundsException.class,
        () -> fba.readInt64(Integer.MAX_VALUE));
    expectThrows("w8-ba-neg-overflow-w", IndexOutOfBoundsException.class,
        () -> fba.writeInt32(Integer.MAX_VALUE, 0));
    expectThrows("w8-ba-neg-overflow-rf", IndexOutOfBoundsException.class,
        () -> fba.readFloat(Integer.MAX_VALUE));
    ByteArray frozen = ba.freeze();
    final ByteArray ffrozen = frozen;
    expectThrows("w8-ba-frozen-w8", IllegalStateException.class,
        () -> ffrozen.writeInt8(0, (byte) 1));
    expectThrows("w8-ba-frozen-w16", IllegalStateException.class,
        () -> ffrozen.writeInt16(0, (short) 1));
    expectThrows("w8-ba-frozen-w32", IllegalStateException.class,
        () -> ffrozen.writeInt32(0, 1));
    expectThrows("w8-ba-frozen-w64", IllegalStateException.class,
        () -> ffrozen.writeInt64(0, 1L));
    expectThrows("w8-ba-frozen-wf", IllegalStateException.class,
        () -> ffrozen.writeFloat(0, 1.0f));
    expectThrows("w8-ba-frozen-wd", IllegalStateException.class,
        () -> ffrozen.writeDouble(0, 1.0));
    // Frozen reads still work.
    check("w8-ba-frozen-read", ffrozen.readInt8(0) == 0 && ffrozen.readInt64(0) == 0L,
        "frozen reads pass");
  }

  // --- Heap -> pinned -> heap transition with data + lifted invalidation ---

  private static void pinTransitionAndLifted() {
    ByteArray ba = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      ba.writeInt8(i, (byte) (i * 3 + 1));
    }
    ba.writeInt64(8, 0x0102030405060708L);
    ba.pin();
    try {
      check("w8-pin-data",
          ba.readInt64(8) == 0x0102030405060708L && ba.readInt8(0) == (byte) 1
              && ba.readInt8(31) == (byte) (31 * 3 + 1),
          "pin() must preserve heap data");
      ba.writeInt32(12, 0xAABBCCDD);
      check("w8-pinned-write", ba.readInt32(12) == 0xAABBCCDD, "pinned write visible");
      // Install a lifted cell on the pinned owner: overlap refuses, disjoint passes.
      ba.mutableContents();
      NativeSegment owner = ba.nativeSegment();
      check("w8-pin-owner", owner != null, "contents path must install the owner");
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(owner, Map.of(8L, ptr));
        final ByteArray pba = ba;
        expectThrows("w8-pin-lifted-w8", IllegalStateException.class,
            () -> pba.writeInt8(8, (byte) 1));
        expectThrows("w8-pin-lifted-w16", IllegalStateException.class,
            () -> pba.writeInt16(9, (short) 1));
        expectThrows("w8-pin-lifted-w32", IllegalStateException.class,
            () -> pba.writeInt32(8, 1));
        expectThrows("w8-pin-lifted-w64", IllegalStateException.class,
            () -> pba.writeInt64(8, 1L));
        expectThrows("w8-pin-lifted-wf", IllegalStateException.class,
            () -> pba.writeFloat(12, 1.0f));
        expectThrows("w8-pin-lifted-wd", IllegalStateException.class,
            () -> pba.writeDouble(8, 1.0));
        pba.writeInt8(0, (byte) 0x11);
        pba.writeInt64(24, 0x66778899AABBCCDDL);
        check("w8-pin-lifted-disjoint",
            pba.readInt8(0) == (byte) 0x11 && pba.readInt64(24) == 0x66778899AABBCCDDL,
            "disjoint lanes stay writable");
        pba.readInt64(8);
        check("w8-pin-lifted-read", true, "reads over lifted cells pass");
        // Alias through thaw shares the owner: same refusal.
        final ByteArray thawed = ba.thaw();
        expectThrows("w8-pin-lifted-alias", IllegalStateException.class,
            () -> thawed.writeInt8(8, (byte) 2));
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    } finally {
      ba.unpin();
    }
    // unpin() drops the owner: the lifted protection is invalidated with it,
    // and the pinned writes migrated back to the heap words. The earlier
    // writeInt32(12) overlaps the writeInt64(8) lane, so the merged word is
    // 0xAABBCCDD05060708 (little-endian).
    check("w8-unpin-data",
        ba.readInt32(12) == 0xAABBCCDD && ba.readInt64(8) == 0xAABBCCDD05060708L
            && ba.readInt8(0) == (byte) 0x11 && ba.readInt64(24) == 0x66778899AABBCCDDL,
        "unpin() must migrate data back to heap");
    ba.writeInt8(8, (byte) 0x42);
    ba.writeInt64(8, 0x1122334455667788L);
    check("w8-unpin-lifted-gone", ba.readInt64(8) == 0x1122334455667788L,
        "dropped owner must invalidate lifted refusal");
  }

  // --- plus(0L) identity ---

  private static void plusZeroIdentity() {
    Addr pure = Addr.pure(7L);
    check("w8-plus0-pure", pure.plus(0L) == pure, "pure plus(0) must be identical");
    check("w8-plusN-pure", pure.plus(0L).asPureToken() == 7L && pure.plus(2L) != pure
        && pure.plus(2L).asPureToken() == 9L, "pure plus(n) still offsets");
    NativeSegment seg = new NativeSegment(16);
    Addr nat = Addr.nativeAddr(seg, 4);
    try {
      check("w8-plus0-native", nat.plus(0L) == nat, "native plus(0) must be identical");
      Addr moved = nat.plus(8L);
      check("w8-plusN-native", moved != nat && moved.asNativeOffset() == 12L,
          "native plus(n) still offsets");
      Addr staticAddr = Addr.staticBytes(new byte[] {0x41});
      check("w8-plus0-static", staticAddr.plus(0L) == staticAddr,
          "static plus(0) must be identical");
      Addr managed = Addr.managedAddr(new Object());
      check("w8-plus0-managed", managed.plus(0L) == managed,
          "managed plus(0) must be identical");
    } finally {
      seg.close();
    }
    // plus(0L) on a closed native owner still refuses (validation preserved).
    final Addr closed = Addr.nativeAddr(new NativeSegment(8), 0);
    ((NativeSegment) closed.owner).close();
    expectThrows("w8-plus0-closed", IllegalStateException.class, () -> closed.plus(0L));
  }

  // --- Native Addr lanes over owned and borrowed segments ---

  private static void nativeScalarLanes() {
    // Owned segment.
    NativeSegment owned = new NativeSegment(48);
    try {
      Addr base = Addr.nativeAddr(owned, 0);
      scalarLaneMatrix(base, "w8-owned");
      // Offset base in the middle of the segment.
      Addr mid = Addr.nativeAddr(owned, 16);
      mid.writeInt32OffAt(0, 0x11223344L);
      check("w8-owned-mid", mid.readInt32OffAt(0) == 0x11223344L, "offset base lanes");
    } finally {
      owned.close();
    }
    // Borrowed segment via a pinned ByteArray's contents address.
    ByteArray pinned = new ByteArray(48, true);
    pinned.pin();
    Addr borrowed = pinned.mutableContents();
    scalarLaneMatrix(borrowed, "w8-borrowed");
    // The borrowed view and the heap agree after migration back.
    long expect0 = borrowed.readInt32OffAt(0);
    long expect8 = borrowed.readInt64OffAt(8);
    pinned.unpin();
    check("w8-borrowed-migrated",
        pinned.readInt32(0) == expect0 && pinned.readInt64(8) == expect8,
        "unpin() must migrate borrowed-view writes back to heap");
  }

  private static void scalarLaneMatrix(Addr base, String tag) {
    for (long i = 0; i < 40; i++) {
      byte v = (byte) (i * 17 + 3);
      base.writeInt8Off(i, v);
      check(tag + "-r8-" + i, base.readInt8Off(i) == v, "at " + i);
    }
    // 16-bit element lanes (index*2) and raw byte offsets incl. odd bases.
    for (long e = 0; e < 20; e++) {
      long v = 0x1000 + e * 0x111;
      base.writeInt16Off(e, v);
      long got = base.readInt16Off(e);
      check(tag + "-e16-" + e, got == (short) v, "elem " + e + " got " + got);
    }
    for (long i = 0; i + 2 <= 40; i++) {
      base.writeInt16OffAt(i, 0x2000 + i);
      check(tag + "-r16-" + i, base.readInt16OffAt(i) == (short) (0x2000 + i), "at " + i);
    }
    // 32-bit lanes incl. unaligned byte offsets.
    for (long i = 0; i + 4 <= 40; i++) {
      long v = 0x01020304L + i * 0x01010101L;
      base.writeInt32OffAt(i, v);
      check(tag + "-r32-" + i, base.readInt32OffAt(i) == (int) v, "at " + i);
    }
    // 64-bit lanes incl. unaligned byte offsets.
    for (long i = 0; i + 8 <= 40; i++) {
      long v = 0x0102030405060708L + i * 0x0202020202020202L;
      base.writeInt64OffAt(i, v);
      check(tag + "-r64-" + i, base.readInt64OffAt(i) == v, "at " + i);
    }
    // 64-bit element lanes (index*8); only the first cells fit a 40-byte window.
    for (long e = 0; e < 5; e++) {
      long v = 0x0F0F0F0F0F0F0F0FL + e;
      base.writeInt64Off(e, v);
      check(tag + "-e64-" + e, base.readInt64Off(e) == v, "elem at " + e);
    }
    // Wide-char lane (index*4, zero-extended word).
    base.writeWideCharOff(2, 0x44556677L);
    check(tag + "-wide", base.readWideCharOff(2) == 0x44556677L, "wide char lane");
  }

  // --- Addr refusal edges ---

  private static void addrNegative() {
    NativeSegment seg = new NativeSegment(32);
    final Addr fa = Addr.nativeAddr(seg, 0);
      expectThrows("w8-addr-neg-r8", IndexOutOfBoundsException.class,
          () -> fa.readInt8Off(-1));
      expectThrows("w8-addr-neg-w8", IndexOutOfBoundsException.class,
          () -> fa.writeInt8Off(-1, (byte) 0));
      expectThrows("w8-addr-oob-r8", IndexOutOfBoundsException.class,
          () -> fa.readInt8Off(32));
      expectThrows("w8-addr-oob-w64", IndexOutOfBoundsException.class,
          () -> fa.writeInt64OffAt(25, 0L));
      expectThrows("w8-addr-oob-elem", IndexOutOfBoundsException.class,
          () -> fa.readInt64Off(Long.MAX_VALUE));
      expectThrows("w8-addr-overflow-off", IndexOutOfBoundsException.class,
          () -> fa.readInt64OffAt(Long.MAX_VALUE));
      expectThrows("w8-addr-overflow-add", IndexOutOfBoundsException.class,
          () -> fa.writeInt32OffAt(Long.MAX_VALUE, 0L));
      final Addr pure = Addr.pure(3L);
      expectThrows("w8-addr-pure-r", IllegalStateException.class, () -> pure.readInt8Off(0));
      expectThrows("w8-addr-pure-w", IllegalStateException.class,
          () -> pure.writeInt8Off(0, (byte) 0));
      expectThrows("w8-addr-pure-w32", IllegalStateException.class,
          () -> pure.writeInt32OffAt(0, 0L));
      Addr staticAddr = Addr.staticBytes(new byte[] {0x41, 0x42});
      final Addr sfa = staticAddr;
      expectThrows("w8-addr-static-w", IllegalStateException.class,
          () -> sfa.writeInt8Off(0, (byte) 0));
      expectThrows("w8-addr-static-w32", IllegalStateException.class,
          () -> sfa.writeInt32OffAt(0, 0L));
      // A second address co-owning the segment refuses after close too.
      final Addr coOwned = Addr.nativeAddr(seg, 8);
      seg.close();
      expectThrows("w8-addr-closed-r", IllegalStateException.class, () -> fa.readInt8Off(0));
      expectThrows("w8-addr-closed-w", IllegalStateException.class,
          () -> fa.writeInt8Off(0, (byte) 0));
      expectThrows("w8-addr-closed-w64", IllegalStateException.class,
          () -> fa.writeInt64OffAt(0, 0L));
      expectThrows("w8-addr-closed-coowned", IllegalStateException.class,
          () -> coOwned.readInt32OffAt(0));
      expectThrows("w8-addr-closed-plus", IllegalStateException.class, () -> fa.plus(1L));
  }

  private static void addrLiftedCells() {
    NativeSegment seg = new NativeSegment(32);
    try {
      final Addr fa = Addr.nativeAddr(seg, 0);
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(8L, ptr));
        expectThrows("w8-addr-lifted-w8", IllegalStateException.class,
            () -> fa.writeInt8Off(8, (byte) 1));
        expectThrows("w8-addr-lifted-w16", IllegalStateException.class,
            () -> fa.writeInt16OffAt(9, 1L));
        expectThrows("w8-addr-lifted-w32", IllegalStateException.class,
            () -> fa.writeInt32OffAt(8, 1L));
        expectThrows("w8-addr-lifted-w64", IllegalStateException.class,
            () -> fa.writeInt64OffAt(8, 1L));
        expectThrows("w8-addr-lifted-wide", IllegalStateException.class,
            () -> fa.writeWideCharOff(2, 1L));
        fa.writeInt8Off(0, (byte) 0x22);
        fa.writeInt32OffAt(16, 0x33445566L);
        fa.writeInt64OffAt(24, 0x778899AABBCCDDEEL);
        check("w8-addr-lifted-disjoint",
            fa.readInt8Off(0) == (byte) 0x22 && fa.readInt32OffAt(16) == 0x33445566
                && fa.readInt64OffAt(24) == 0x778899AABBCCDDEEL,
            "disjoint lanes stay writable");
        fa.readInt8Off(8);
        fa.readInt64OffAt(8);
        check("w8-addr-lifted-reads", true, "reads over lifted cells pass");
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    } finally {
      seg.close();
    }
  }
}
