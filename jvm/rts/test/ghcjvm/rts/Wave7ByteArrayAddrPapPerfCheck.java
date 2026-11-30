// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Wave 7 RTS perf-slice checks: scalar {@code ByteArray} direct-word access,
 * native {@code Addr} scalar fast paths, and {@code Pap} descriptor caching
 * with zero-clone {@code Pap}/{@code FrameSnap} adoption.
 *
 * <p>Covers the positive lanes (every alignment, straddling, NaN payloads,
 * pinned migration, freeze views, saturation across every apply shape,
 * multi-resume snapshot sharing), the negative/refusal edges (bounds,
 * frozen writes, lifted-cell overwrites, closed/pure owners, defensive
 * public-constructor clones) and a bounded pin-vs-reader race stress.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave7ByteArrayAddrPapPerfCheck}.
 */
public final class Wave7ByteArrayAddrPapPerfCheck {
  private Wave7ByteArrayAddrPapPerfCheck() {}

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
      byteArrayScalarLanes();
    } catch (Throwable t) {
      check("w7-ran-ba-lanes", false, String.valueOf(t));
    }
    try {
      byteArrayPinnedAndFrozen();
    } catch (Throwable t) {
      check("w7-ran-ba-pinned", false, String.valueOf(t));
    }
    try {
      byteArrayNegative();
    } catch (Throwable t) {
      check("w7-ran-ba-negative", false, String.valueOf(t));
    }
    try {
      byteArrayPinRaceStress();
    } catch (Throwable t) {
      check("w7-ran-ba-race", false, String.valueOf(t));
    }
    try {
      addrScalarLanes();
    } catch (Throwable t) {
      check("w7-ran-addr-lanes", false, String.valueOf(t));
    }
    try {
      addrNegative();
    } catch (Throwable t) {
      check("w7-ran-addr-negative", false, String.valueOf(t));
    }
    try {
      papDescriptorsAndSaturation();
    } catch (Throwable t) {
      check("w7-ran-pap", false, String.valueOf(t));
    }
    try {
      apStackSnapshots();
    } catch (Throwable t) {
      check("w7-ran-apstack", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave7-bytearray-addr-pap-cases " + passed);
  }

  // --- ByteArray scalar lanes across every alignment (positive) ---

  private static void byteArrayScalarLanes() {
    ByteArray ba = new ByteArray(48);
    for (int i = 0; i < 48; i++) {
      ba.writeInt8(i, (byte) (i * 31 + 7));
    }
    byte[] base = new byte[48];
    for (int i = 0; i < 48; i++) {
      base[i] = (byte) (i * 31 + 7);
    }
    // Reads at every offset against an independent LE oracle.
    for (int i = 0; i < 48; i++) {
      check("w7-ba-r8-" + i, ba.readInt8(i) == base[i], "at " + i);
    }
    for (int i = 0; i + 2 <= 48; i++) {
      short want = (short) ((base[i] & 0xFF) | ((base[i + 1] & 0xFF) << 8));
      check("w7-ba-r16-" + i, ba.readInt16(i) == want,
          "at " + i + " got " + ba.readInt16(i) + " want " + want);
    }
    for (int i = 0; i + 4 <= 48; i++) {
      int want =
          (base[i] & 0xFF)
              | ((base[i + 1] & 0xFF) << 8)
              | ((base[i + 2] & 0xFF) << 16)
              | ((base[i + 3] & 0xFF) << 24);
      check("w7-ba-r32-" + i, ba.readInt32(i) == want, "at " + i);
    }
    for (int i = 0; i + 8 <= 48; i++) {
      long want = 0L;
      for (int b = 0; b < 8; b++) {
        want |= ((long) (base[i + b] & 0xFF)) << (8 * b);
      }
      check("w7-ba-r64-" + i, ba.readInt64(i) == want, "at " + i);
    }
    // Writes at every offset: only the target span changes, neighbors kept.
    short[] s16 = new short[] {Short.MIN_VALUE, -1, 0, 1, 0x1234, -0x1234, Short.MAX_VALUE};
    for (int i = 0; i + 2 <= 48; i++) {
      short v = s16[i % s16.length];
      for (int k = 0; k < 48; k++) {
        ba.writeInt8(k, base[k]);
      }
      ba.writeInt16(i, v);
      boolean lanesOk = ba.readInt16(i) == v;
      boolean bytesOk =
          (ba.readInt8(i) == (byte) v) && (ba.readInt8(i + 1) == (byte) (v >>> 8));
      boolean neighborsOk = true;
      for (int k = 0; k < 48; k++) {
        if (k == i || k == i + 1) {
          continue;
        }
        if (ba.readInt8(k) != base[k]) {
          neighborsOk = false;
        }
      }
      check("w7-ba-w16-" + i, lanesOk && bytesOk && neighborsOk, "at " + i + " v=" + v);
    }
    int[] s32 =
        new int[] {Integer.MIN_VALUE, -1, 0, 1, 0x01020304, -0x01020304, Integer.MAX_VALUE};
    for (int i = 0; i + 4 <= 48; i++) {
      int v = s32[i % s32.length];
      for (int k = 0; k < 48; k++) {
        ba.writeInt8(k, base[k]);
      }
      ba.writeInt32(i, v);
      boolean lanesOk = ba.readInt32(i) == v;
      boolean bytesOk = true;
      for (int b = 0; b < 4; b++) {
        if (ba.readInt8(i + b) != (byte) (v >>> (8 * b))) {
          bytesOk = false;
        }
      }
      boolean neighborsOk = true;
      for (int k = 0; k < 48; k++) {
        if (k >= i && k < i + 4) {
          continue;
        }
        if (ba.readInt8(k) != base[k]) {
          neighborsOk = false;
        }
      }
      check("w7-ba-w32-" + i, lanesOk && bytesOk && neighborsOk, "at " + i);
    }
    long[] s64 =
        new long[] {Long.MIN_VALUE, -1L, 0L, 1L, 0x0102030405060708L, -0x0102030405060708L,
            Long.MAX_VALUE};
    for (int i = 0; i + 8 <= 48; i++) {
      long v = s64[(i / 8) % s64.length];
      for (int k = 0; k < 48; k++) {
        ba.writeInt8(k, base[k]);
      }
      ba.writeInt64(i, v);
      boolean lanesOk = ba.readInt64(i) == v;
      boolean bytesOk = true;
      for (int b = 0; b < 8; b++) {
        if (ba.readInt8(i + b) != (byte) (v >>> (8 * b))) {
          bytesOk = false;
        }
      }
      check("w7-ba-w64-" + i, lanesOk && bytesOk, "at " + i + " v=" + v);
    }
    // Float/Double incl. NaN payloads, infinities and negative zero.
    // Every bit pattern (incl. distinct quiet/signaling NaN payloads) at
    // every byte alignment 0..7, on the unpinned heap and on pinned arrays.
    int[] fbits =
        new int[] {0x00000000, 0x80000000, 0x3FC00000, 0xC2F6E978, 0x7F800000, 0xFF800000,
            0x7FC00000, 0x7FC00001, 0xFFC00002, 0x7FC01234, 0x7FA00000, 0xFFC00042};
    long[] dbits =
        new long[] {0x0000000000000000L, 0x8000000000000000L, 0x3FF8000000000000L,
            0xC05EDD2F1A9FBE77L, 0x7FF0000000000000L, 0xFFF0000000000000L,
            0x7FF8000000000000L, 0x7FF8000000000001L, 0xFFF8000000000001L,
            0x7FF80123456789ABL, 0xFFF8000000000042L, 0x7FF4000000000000L,
            0x7FF7FFFFFFFFFFFFL, 0xFFF4000000000001L};
    floatDoubleMatrix(ba, base, fbits, dbits, "heap");
    ByteArray pinnedFd = new ByteArray(48, true);
    pinnedFd.pin();
    try {
      floatDoubleMatrix(pinnedFd, base, fbits, dbits, "pinned");
      pinnedFd.writeFloat(16, Float.intBitsToFloat(0x7FC01234));
      pinnedFd.writeDouble(8, Double.longBitsToDouble(0x7FF80123456789ABL));
    } finally {
      pinnedFd.unpin();
    }
    check("w7-ba-f32-pinned-migrated",
        Float.floatToRawIntBits(pinnedFd.readFloat(16)) == 0x7FC01234,
        "unpin() must migrate pinned float NaN payload back to heap");
    check("w7-ba-f64-pinned-migrated",
        Double.doubleToRawLongBits(pinnedFd.readDouble(8)) == 0x7FF80123456789ABL,
        "unpin() must migrate pinned double NaN payload back to heap");
    // Negative values read back with sign extension on every lane.
    ba.writeInt16(3, (short) -2);
    check("w7-ba-neg16", ba.readInt16(3) == (short) -2, "straddling negative");
    ba.writeInt32(7, -2);
    check("w7-ba-neg32", ba.readInt32(7) == -2, "unaligned negative");
    ba.writeInt64(8, -2L);
    check("w7-ba-neg64", ba.readInt64(8) == -2L, "aligned negative");
  }

  /**
   * Every float/double bit pattern at every byte alignment 0..7, at two word
   * positions (covering in-word and straddling cross-word offsets),
   * asserting raw-bit round-trips plus neighbor preservation against {@code
   * base}. Callers pass an unpinned heap array or a pinned array.
   */
  private static void floatDoubleMatrix(ByteArray ba, byte[] base, int[] fbits, long[] dbits,
      String tag) {
    int[] positions = new int[] {0, 24};
    for (int d = 0; d < fbits.length; d++) {
      float v = Float.intBitsToFloat(fbits[d]);
      for (int a = 0; a < 8; a++) {
        for (int p = 0; p < positions.length; p++) {
          int i = positions[p] + a;
          for (int k = 0; k < 48; k++) {
            ba.writeInt8(k, base[k]);
          }
          ba.writeFloat(i, v);
          boolean bitsOk = Float.floatToRawIntBits(ba.readFloat(i)) == fbits[d];
          boolean neighborsOk = true;
          for (int k = 0; k < 48; k++) {
            if (k >= i && k < i + 4) {
              continue;
            }
            if (ba.readInt8(k) != base[k]) {
              neighborsOk = false;
            }
          }
          check("w7-ba-f32-" + tag + "-" + d + "-" + a + "-" + p, bitsOk && neighborsOk,
              "bits=0x" + Integer.toHexString(fbits[d]) + " at " + i);
        }
      }
    }
    for (int d = 0; d < dbits.length; d++) {
      double v = Double.longBitsToDouble(dbits[d]);
      for (int a = 0; a < 8; a++) {
        for (int p = 0; p < positions.length; p++) {
          int i = positions[p] + a;
          for (int k = 0; k < 48; k++) {
            ba.writeInt8(k, base[k]);
          }
          ba.writeDouble(i, v);
          boolean bitsOk = Double.doubleToRawLongBits(ba.readDouble(i)) == dbits[d];
          boolean neighborsOk = true;
          for (int k = 0; k < 48; k++) {
            if (k >= i && k < i + 8) {
              continue;
            }
            if (ba.readInt8(k) != base[k]) {
              neighborsOk = false;
            }
          }
          check("w7-ba-f64-" + tag + "-" + d + "-" + a + "-" + p, bitsOk && neighborsOk,
              "bits=0x" + Long.toHexString(dbits[d]) + " at " + i);
        }
      }
    }
  }

  private static void byteArrayPinnedAndFrozen() {
    // Words-written bytes survive pin(); pinned writes survive unpin().
    ByteArray ba = new ByteArray(32);
    for (int i = 0; i < 32; i++) {
      ba.writeInt8(i, (byte) (i * 17 + 3));
    }
    ba.writeInt32(5, 0x0A0B0C0D);
    ba.writeDouble(16, 1.25);
    ba.pin();
    check("w7-ba-pin-visible", ba.isPinned(), "pin() must mark pinned");
    boolean pinOk = true;
    for (int i = 0; i < 32; i++) {
      byte want = i >= 5 && i < 9 ? (byte) (0x0A0B0C0D >>> (8 * (i - 5))) : (byte) (i * 17 + 3);
      if (i >= 16 && i < 24) {
        long bits = Double.doubleToRawLongBits(1.25);
        want = (byte) (bits >>> (8 * (i - 16)));
      }
      if (ba.readInt8(i) != want) {
        pinOk = false;
      }
    }
    check("w7-ba-pin-reads-words", pinOk, "pinned reads must see words-written bytes");
    check("w7-ba-pin-r32", ba.readInt32(5) == 0x0A0B0C0D, "pinned int32 lane");
    check("w7-ba-pin-r64",
        Double.doubleToRawLongBits(ba.readDouble(16)) == Double.doubleToRawLongBits(1.25),
        "pinned double lane");
    ba.writeInt16(1, (short) 0x4242);
    ba.writeInt64(24, 0x1122334455667788L);
    ba.unpin();
    check("w7-ba-unpinned", !ba.isPinned(), "unpin() must clear pinned");
    check("w7-ba-unpin-keeps16", ba.readInt16(1) == (short) 0x4242, "heap must see pinned i16");
    check("w7-ba-unpin-keeps64", ba.readInt64(24) == 0x1122334455667788L,
        "heap must see pinned i64");
    check("w7-ba-unpin-keeps32", ba.readInt32(5) == 0x0A0B0C0D, "heap keeps old i32");
    // Pin-then-write on a freshly pinned array routes to the native view.
    ByteArray pinned = new ByteArray(24, true);
    pinned.pin();
    pinned.writeInt32(3, -123456);
    pinned.writeFloat(8, -0.5f);
    pinned.writeInt8(0, (byte) 0x7F);
    check("w7-ba-pinned-w32", pinned.readInt32(3) == -123456, "pinned w32");
    check("w7-ba-pinned-f32",
        Float.floatToRawIntBits(pinned.readFloat(8)) == Float.floatToRawIntBits(-0.5f),
        "pinned f32");
    check("w7-ba-pinned-r8", pinned.readInt8(0) == (byte) 0x7F, "pinned r8");
    // Frozen views read through the fast path; writes refuse.
    ByteArray frozen = ba.freeze();
    check("w7-ba-frozen-kind", frozen.isFrozen(), "freeze() must mark frozen");
    check("w7-ba-frozen-r32", frozen.readInt32(5) == 0x0A0B0C0D, "frozen reads see storage");
    check("w7-ba-frozen-r64", frozen.readInt64(24) == 0x1122334455667788L, "frozen i64");
    final ByteArray frozenFinal = frozen;
    expectThrows("w7-ba-frozen-w8", IllegalStateException.class,
        () -> frozenFinal.writeInt8(0, (byte) 0));
    expectThrows("w7-ba-frozen-w64", IllegalStateException.class,
        () -> frozenFinal.writeInt64(0, 0L));
    // Freeze-then-pin is an ephemeral snapshot: shared pin state unchanged.
    ByteArray fresh = new ByteArray(16);
    ByteArray frozenFresh = fresh.freeze();
    frozenFresh.pin();
    check("w7-ba-frozen-ephemeral", !frozenFresh.isPinned(),
        "pin() on frozen unpinned alias must stay unpinned");
  }

  private static void byteArrayNegative() {
    ByteArray ba = new ByteArray(16);
    final ByteArray fba = ba;
    expectThrows("w7-ba-neg-r8", IndexOutOfBoundsException.class, () -> fba.readInt8(-1));
    expectThrows("w7-ba-neg-r8-end", IndexOutOfBoundsException.class, () -> fba.readInt8(16));
    expectThrows("w7-ba-neg-r32", IndexOutOfBoundsException.class, () -> fba.readInt32(14));
    expectThrows("w7-ba-neg-r64", IndexOutOfBoundsException.class, () -> fba.readInt64(9));
    expectThrows("w7-ba-neg-w8", IndexOutOfBoundsException.class,
        () -> fba.writeInt8(16, (byte) 0));
    expectThrows("w7-ba-neg-w16", IndexOutOfBoundsException.class,
        () -> fba.writeInt16(-2, (short) 0));
    // offset+width overflow must refuse, never wrap.
    expectThrows("w7-ba-neg-overflow", IndexOutOfBoundsException.class,
        () -> fba.readInt64(Integer.MAX_VALUE));
    expectThrows("w7-ba-neg-overflow-w", IndexOutOfBoundsException.class,
        () -> fba.writeInt32(Integer.MAX_VALUE, 0));
    ByteArray frozen = ba.freeze();
    final ByteArray ffrozen = frozen;
    expectThrows("w7-ba-frozen-w16", IllegalStateException.class,
        () -> ffrozen.writeInt16(0, (short) 1));
    expectThrows("w7-ba-frozen-wf", IllegalStateException.class,
        () -> ffrozen.writeFloat(0, 1.0f));
    // Lifted-cell intersection refuses; disjoint lanes pass; reads pass.
    ByteArray pinned = new ByteArray(32, true);
    pinned.pin();
    pinned.mutableContents();
    NativeSegment owner = pinned.nativeSegment();
    check("w7-ba-lifted-owner", owner != null, "contents path must install the owner");
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
    try {
      StablePtrCells.installStablePtrCells(owner, Map.of(8L, ptr));
      final ByteArray pba = pinned;
      expectThrows("w7-ba-lifted-w8", IllegalStateException.class,
          () -> pba.writeInt8(8, (byte) 1));
      expectThrows("w7-ba-lifted-w16", IllegalStateException.class,
          () -> pba.writeInt16(8, (short) 1));
      expectThrows("w7-ba-lifted-w32", IllegalStateException.class,
          () -> pba.writeInt32(8, 1));
      expectThrows("w7-ba-lifted-w64", IllegalStateException.class,
          () -> pba.writeInt64(8, 1L));
      expectThrows("w7-ba-lifted-tail", IllegalStateException.class,
          () -> pba.writeInt8(15, (byte) 1));
      pba.writeInt8(0, (byte) 0x11);
      pba.writeInt32(16, 0x22334455);
      pba.writeInt64(24, 0x66778899AABBCCDDL);
      check("w7-ba-lifted-disjoint",
          pba.readInt8(0) == (byte) 0x11 && pba.readInt32(16) == 0x22334455
              && pba.readInt64(24) == 0x66778899AABBCCDDL,
          "disjoint lanes must stay writable");
      pba.readInt8(8);
      pba.readInt64(8);
      check("w7-ba-lifted-reads", true, "reads over lifted cells pass");
      expectThrows("w7-ba-lifted-shrink", IllegalStateException.class, () -> pba.shrink(8));
    } finally {
      StableTable.RUNTIME.free(ptr.id);
    }
  }

  private static void byteArrayPinRaceStress() throws Exception {
    final ByteArray ba = new ByteArray(64);
    final int writers = 4;
    final int iters = 2000;
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] threads = new Thread[writers + 1];
    for (int w = 0; w < writers; w++) {
      final int base = w * 16;
      threads[w] = new Thread(() -> {
        try {
          for (int k = 0; k < iters; k++) {
            for (int off = 0; off < 16; off += 4) {
              ba.writeInt32(base + off, base * 1000 + k);
            }
            for (int off = 0; off < 16; off += 4) {
              ba.readInt32(base + off);
              ba.readInt8(base + off);
            }
          }
        } catch (Throwable t) {
          failure.compareAndSet(null, t);
        }
      });
    }
    threads[writers] = new Thread(() -> {
      try {
        for (int k = 0; k < 200; k++) {
          ba.pin();
          ba.readInt32(0);
          ba.unpin();
        }
      } catch (Throwable t) {
        failure.compareAndSet(null, t);
      }
    });
    for (Thread t : threads) {
      t.start();
    }
    for (Thread t : threads) {
      t.join(120000L);
      check("w7-ba-race-join", !t.isAlive(), "worker thread must terminate");
    }
    check("w7-ba-race-clean", failure.get() == null,
        failure.get() == null ? "" : String.valueOf(failure.get()));
    check("w7-ba-race-len", ba.length() == 64, "length stable at " + ba.length());
  }

  private static void addrScalarLanes() {
    NativeSegment seg = new NativeSegment(64);
    try {
      Addr a = Addr.nativeAddr(seg, 0);
      // 8-bit lanes at every offset.
      for (int i = 0; i < 64; i++) {
        a.writeInt8Off(i, (byte) (i * 13 + 5));
      }
      boolean r8ok = true;
      for (int i = 0; i < 64; i++) {
        if (a.readInt8Off(i) != (byte) (i * 13 + 5)) {
          r8ok = false;
        }
      }
      check("w7-addr-r8", r8ok, "8-bit lanes at every offset");
      // Wide lanes at aligned and unaligned byte offsets.
      a.writeInt16OffAt(1, -0x1234L);
      a.writeInt32OffAt(3, -0x01020304L);
      a.writeInt64OffAt(7, 0x0102030405060708L);
      check("w7-addr-16at", a.readInt16OffAt(1) == (short) -0x1234, "unaligned i16");
      check("w7-addr-32at", a.readInt32OffAt(3) == -0x01020304, "unaligned i32");
      check("w7-addr-64at", a.readInt64OffAt(7) == 0x0102030405060708L, "unaligned i64");
      a.writeInt16OffAt(0, 0x7F7FL);
      a.writeInt32OffAt(60, 0x7FFFFFFF);
      a.writeInt64OffAt(48, Long.MIN_VALUE);
      check("w7-addr-16at0", a.readInt16OffAt(0) == 0x7F7F, "aligned i16");
      check("w7-addr-32at60", a.readInt32OffAt(60) == 0x7FFFFFFF, "tail i32");
      check("w7-addr-64at56", a.readInt64OffAt(48) == Long.MIN_VALUE, "tail i64");
      // Element-indexed lanes.
      for (int e = 0; e < 8; e++) {
        a.writeInt64Off(e, 0x1111111111111111L * (e + 1));
      }
      boolean e64ok = true;
      for (int e = 0; e < 8; e++) {
        if (a.readInt64Off(e) != 0x1111111111111111L * (e + 1)) {
          e64ok = false;
        }
      }
      check("w7-addr-e64", e64ok, "element-indexed i64 lanes");
      for (int e = 0; e < 32; e++) {
        a.writeInt16Off(e, (e % 2 == 0 ? e * 257 : -e * 257));
      }
      boolean e16ok = true;
      for (int e = 0; e < 32; e++) {
        short want = (short) (e % 2 == 0 ? e * 257 : -e * 257);
        if (a.readInt16Off(e) != want) {
          e16ok = false;
        }
      }
      check("w7-addr-e16", e16ok, "element-indexed i16 lanes incl. negatives");
      a.writeWideCharOff(2, 0x0041L);
      a.writeWideCharOff(5, 0x1F600L & 0xFFFFFFFFL);
      check("w7-addr-wide",
          a.readWideCharOff(2) == 0x0041L && a.readWideCharOff(5) == (0x1F600L & 0xFFFFFFFFL),
          "wide-char lanes");
      // Negative offset addressing the same owner stays in span.
      Addr shifted = Addr.nativeAddr(seg, 16);
      shifted.writeInt32OffAt(-16, 0x55555555);
      check("w7-addr-neg-off", a.readInt32OffAt(0) == 0x55555555, "negative offset in span");
    } finally {
      seg.close();
    }
  }

  private static void addrNegative() {
    NativeSegment seg = new NativeSegment(32);
    final Addr a;
    try {
      a = Addr.nativeAddr(seg, 0);
      final Addr fa = a;
      expectThrows("w7-addr-oob-r64", IndexOutOfBoundsException.class,
          () -> fa.readInt64OffAt(28));
      expectThrows("w7-addr-oob-w32", IndexOutOfBoundsException.class,
          () -> fa.writeInt32OffAt(30, 1L));
      expectThrows("w7-addr-oob-elem", IndexOutOfBoundsException.class,
          () -> fa.readInt64Off(Long.MAX_VALUE));
      final Addr pure = Addr.pure(3L);
      expectThrows("w7-addr-pure-r", IllegalStateException.class, () -> pure.readInt8Off(0));
      expectThrows("w7-addr-pure-w", IllegalStateException.class,
          () -> pure.writeInt8Off(0, (byte) 0));
      expectThrows("w7-addr-pure-w64", IllegalStateException.class,
          () -> pure.writeInt64OffAt(0, 0L));
      Addr staticAddr = Addr.staticBytes(new byte[] {0x41, 0x42});
      final Addr sfa = staticAddr;
      check("w7-addr-static-r", sfa.readInt8Off(0) == (byte) 0x41, "static byte");
      check("w7-addr-static-nul", sfa.readInt8Off(2) == (byte) 0, "static NUL terminator");
      expectThrows("w7-addr-static-w", IllegalStateException.class,
          () -> sfa.writeInt8Off(0, (byte) 0));
      // Lifted-cell overwrite refuses; disjoint passes; reads pass.
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(seg, Map.of(8L, ptr));
        expectThrows("w7-addr-lifted-w8", IllegalStateException.class,
            () -> fa.writeInt8Off(8, (byte) 1));
        expectThrows("w7-addr-lifted-w16", IllegalStateException.class,
            () -> fa.writeInt16OffAt(8, 1L));
        expectThrows("w7-addr-lifted-w32", IllegalStateException.class,
            () -> fa.writeInt32OffAt(8, 1L));
        expectThrows("w7-addr-lifted-w64", IllegalStateException.class,
            () -> fa.writeInt64OffAt(8, 1L));
        fa.writeInt8Off(0, (byte) 0x22);
        fa.writeInt32OffAt(16, 0x33445566L);
        fa.writeInt64OffAt(24, 0x778899AABBCCDDEEL);
        check("w7-addr-lifted-disjoint",
            fa.readInt8Off(0) == (byte) 0x22 && fa.readInt32OffAt(16) == 0x33445566
                && fa.readInt64OffAt(24) == 0x778899AABBCCDDEEL,
            "disjoint lanes must stay writable");
        fa.readInt8Off(8);
        fa.readInt64OffAt(8);
        check("w7-addr-lifted-reads", true, "reads over lifted cells pass");
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    } finally {
      seg.close();
    }
    final Addr closed = Addr.nativeAddr(new NativeSegment(8), 0);
    ((NativeSegment) closed.owner).close();
    expectThrows("w7-addr-closed-r", IllegalStateException.class, () -> closed.readInt8Off(0));
    expectThrows("w7-addr-closed-w", IllegalStateException.class,
        () -> closed.writeInt8Off(0, (byte) 0));
  }

  // --- Pap descriptors, saturation and zero-clone adoption (positive) ---

  private static final class Done extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return Info.block(this, 0, Abi.FUNCTION, "w7-done", 0, 0, 0, 0);
    }
  }

  private static Info funInfo(String name, int words, int refs, int arity) {
    return Info.blockWithFormal(new Done(), 0, Abi.FUNCTION, name, words, refs, arity, 0, 0);
  }

  private static void papDescriptorsAndSaturation() throws Exception {
    // Descriptor interning: same name shares one immutable instance.
    Info d1 = Pap.descriptor("w7/pap");
    Info d2 = Pap.descriptor("w7/pap");
    check("w7-pap-desc-ident", d1 == d2, "same name must return the canonical Info");
    Info d3 = Pap.descriptor("w7/other");
    check("w7-pap-desc-distinct", d3 != d1, "different names stay distinct");
    Info anonA = Pap.descriptor(null);
    Info anonB = Pap.descriptor(null);
    check("w7-pap-desc-null", anonA != null && anonA == anonB,
        "null names must return the canonical anonymous Info");
    check("w7-pap-desc-null-shape", anonA.name == null && anonA.kind == Abi.PAP,
        "anonymous descriptor must carry a null name and PAP kind");
    papDescriptorConcurrentRace();
    papDescriptorBoundedEviction();
    check("w7-pap-desc-shape",
        d1.kind == Abi.PAP && d1.code == null && d1.tag == 0 && d1.wordArgs == 0
            && d1.refArgs == 0 && d1.formalArity == 0 && d1.wordSlots == 0
            && d1.refSlots == 0 && d1.fieldCount() == 0 && "w7/pap".equals(d1.name),
        "cached descriptor fields must match a fresh Info");
    // ofFunction still caches one PAP per FUNCTION descriptor.
    Info fun = funInfo("w7-f", 1, 0, 2);
    check("w7-pap-offunction", Pap.ofFunction(fun) == Pap.ofFunction(fun),
        "ofFunction must return the cached PAP");
    // Multi-use of one Pap with different final arguments never aliases.
    Pap base = Pap.ofFunction(funInfo("w7-g", 1, 0, 2));
    Pap p1 = (Pap) base.applyWord(11L);
    Pap.Saturated sA = (Pap.Saturated) p1.applyWord(21L);
    Pap.Saturated sB = (Pap.Saturated) p1.applyWord(22L);
    check("w7-pap-sat-ab",
        sA.words()[0] == 11L && sA.words()[1] == 21L && sB.words()[0] == 11L
            && sB.words()[1] == 22L && sA.fun() == sB.fun(),
        "sequential applies must capture their own arguments");
    sA.words()[1] = 999L;
    // Flat shapes carry no backing array (arrayWordsOrNull is the shared
    // empty singleton), so isolation is asserted on values: the sibling
    // saturation keeps its own arguments and the prefixes still extend
    // with exactly their captured argument.
    long[] p1w = new long[p1.wordCount()];
    p1.copyWordsInto(p1w, 0);
    Object sC = p1.applyWord(23L);
    check("w7-pap-sat-isolated",
        sB.words()[0] == 11L && sB.words()[1] == 22L && p1w.length == 1 && p1w[0] == 11L
            && base.wordCount() == 0 && base.arityLeft == 2
            && sC instanceof Pap.Saturated sc
            && sc.words()[0] == 11L && sc.words()[1] == 23L,
        "mutating one saturation must not touch siblings or prefixes");
    // Reference-lane saturation and void delivery.
    Info funR = funInfo("w7-r", 0, 2, 2);
    Pap baseR = Pap.ofFunction(funR);
    Pap pR = (Pap) baseR.applyRef("a0");
    Pap.Saturated sR = (Pap.Saturated) pR.applyRef("a1");
    check("w7-pap-sat-ref",
        sR.refs()[0].equals("a0") && sR.refs()[1].equals("a1") && sR.words().length == 0,
        "reference saturation order");
    Info funV = funInfo("w7-v", 0, 0, 2);
    Pap baseV = Pap.ofFunction(funV);
    Pap pV = (Pap) baseV.applyVoid();
    check("w7-pap-void-step", pV.arityLeft == 1, "void consumes exactly one formal");
    // Public constructors still defensively clone caller-mutated arrays.
    long[] words = new long[] {7L};
    Object[] refs = new Object[] {"x"};
    byte[] reps = new byte[] {Abi.REP_INT, Abi.REP_REF};
    Pap cloned =
        Pap.ofN(Pap.descriptor("w7/clone"), funR, words, refs, reps, 2);
    words[0] = 99L;
    refs[0] = "mut";
    reps[0] = Abi.REP_REF;
    check("w7-pap-ctor-clone",
        cloned.arrayWordsOrNull()[0] == 7L && cloned.arrayRefsOrNull()[0].equals("x")
            && cloned.argReps()[0] == Abi.REP_INT && cloned.argReps()[1] == Abi.REP_REF,
        "public constructor must snapshot caller arrays");
    // unsafeSharingEnv keeps sharing (sealed-by-contract path).
    long[] sharedW = new long[] {1L};
    Object[] sharedR = new Object[0];
    byte[] sharedA = new byte[] {Abi.REP_INT};
    Pap shared = Pap.unsafeSharingEnv(Pap.descriptor("w7/shared"), fun, sharedW, sharedR, sharedA, 1);
    check("w7-pap-sharing",
        shared.arrayWordsOrNull() == sharedW && shared.arrayRefsOrNull() == sharedR && shared.argReps() == sharedA,
        "unsafeSharingEnv must adopt caller arrays");
    // Adopting factory: validation intact, zero copies. Wide captures land
    // in array-backed N storing the caller arrays by reference; lane-only
    // captures land in the flat subclass (no backing array exists).
    long[] aw = new long[] {3L, 4L, 5L};
    Object[] ar = new Object[] {"r", "s"};
    byte[] aa = new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF};
    Pap adopted = Pap.adopt(Pap.descriptor("w7/adopt"), funR, aw, ar, aa, 2);
    check("w7-pap-adopt-ident",
        adopted.arrayWordsOrNull() == aw && adopted.arrayRefsOrNull() == ar && adopted.argReps() == aa
            && adopted.arityLeft == 2 && adopted.wordCount() == 3 && adopted.refCount() == 2,
        "adopt must store caller arrays by reference");
    Pap adoptedFlat = Pap.adopt(Pap.descriptor("w7/adopt-flat"), funR, new long[] {3L},
        new Object[] {"r"}, new byte[] {Abi.REP_INT, Abi.REP_REF}, 2);
    long[] afw = new long[adoptedFlat.wordCount()];
    Object[] afr = new Object[adoptedFlat.refCount()];
    adoptedFlat.copyWordsInto(afw, 0);
    adoptedFlat.copyRefsInto(afr, 0);
    check("w7-pap-adopt-flat",
        adoptedFlat.arityLeft == 2 && afw.length == 1 && afw[0] == 3L && afr.length == 1
            && afr[0].equals("r")
            && Arrays.equals(adoptedFlat.argReps(), new byte[] {Abi.REP_INT, Abi.REP_REF}),
        "lane-only adopt lands flat with exact lanes");
    final Pap badFun = adopted;
    expectThrows("w7-pap-adopt-badfun", IllegalArgumentException.class,
        () -> Pap.adopt(Pap.descriptor("w7/adopt"), badFun.fun, new long[0], new Object[0],
            new byte[0], 0));
    expectThrows("w7-pap-adopt-badrep", IllegalArgumentException.class,
        () -> Pap.adopt(Pap.descriptor("w7/adopt"), funR, new long[0], new Object[0],
            new byte[] {Abi.REP_INT}, 1));
    applyPairs();
  }

  private static void papDescriptorConcurrentRace() throws Exception {
    // Concurrent misses on the same name must converge on one canonical Info:
    // 8 threads race on 256 fresh names with pairwise-distinct slots (so no
    // two names collide), and every thread must observe the same reference.
    List<String> names = new ArrayList<>();
    java.util.HashSet<Integer> usedSlots = new java.util.HashSet<>();
    for (int i = 0; names.size() < 256 && i < 200000; i++) {
      String cand = "w7/race-" + i;
      if (usedSlots.add(Pap.descriptorCacheSlot(cand))) {
        names.add(cand);
      }
    }
    check("w7-pap-desc-race-names", names.size() == 256, "must mint 256 distinct-slot names");
    if (names.size() != 256) {
      return;
    }
    final int threads = 8;
    final CyclicBarrier barrier = new CyclicBarrier(threads);
    final Info[][] seen = new Info[threads][names.size()];
    final AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] workers = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      final int id = t;
      workers[t] = new Thread(() -> {
        try {
          barrier.await();
          for (int j = 0; j < names.size(); j++) {
            seen[id][j] = Pap.descriptor(names.get(j));
          }
        } catch (Throwable th) {
          failure.compareAndSet(null, th);
        }
      });
    }
    for (Thread w : workers) {
      w.start();
    }
    for (Thread w : workers) {
      w.join(120000L);
      check("w7-pap-desc-race-join", !w.isAlive(), "race worker must terminate");
    }
    check("w7-pap-desc-race-clean", failure.get() == null,
        failure.get() == null ? "" : String.valueOf(failure.get()));
    if (failure.get() != null) {
      return;
    }
    boolean identOk = true;
    String detail = "";
    for (int j = 0; j < names.size(); j++) {
      Info first = seen[0][j];
      if (first == null || !names.get(j).equals(first.name)) {
        identOk = false;
        detail = "bad descriptor for " + names.get(j);
        break;
      }
      for (int t = 1; t < threads; t++) {
        if (seen[t][j] != first) {
          identOk = false;
          detail = "thread " + t + " diverged on " + names.get(j);
          break;
        }
      }
      if (!identOk) {
        break;
      }
    }
    check("w7-pap-desc-race-ident", identOk, identOk ? "" : detail);
  }

  private static void papDescriptorBoundedEviction() {
    // Colliding names evict cleanly: every lookup returns its own name's Info,
    // never the colliding slot occupant's Info.
    String base = "w7/collide-base";
    int baseSlot = Pap.descriptorCacheSlot(base);
    String colliding = null;
    for (int i = 0; i < 100000; i++) {
      String cand = "w7/collide-" + i;
      if (!cand.equals(base) && Pap.descriptorCacheSlot(cand) == baseSlot) {
        colliding = cand;
        break;
      }
    }
    check("w7-pap-desc-collide-found", colliding != null, "must find a colliding name");
    if (colliding == null) {
      return;
    }
    Info b1 = Pap.descriptor(base);
    check("w7-pap-desc-collide-base", base.equals(b1.name), "base lookup keeps its name");
    Info c1 = Pap.descriptor(colliding);
    check("w7-pap-desc-collide-name", colliding.equals(c1.name),
        "colliding lookup must return its own name, never the evicted entry");
    check("w7-pap-desc-collide-shape", c1.kind == Abi.PAP && c1.code == null,
        "evicted-then-rebuilt descriptor keeps PAP shape");
    Info b2 = Pap.descriptor(base);
    check("w7-pap-desc-collide-reevict", base.equals(b2.name) && b2 != c1,
        "re-requesting the evicted name rebuilds its own Info");
    // More distinct names than slots: every lookup keeps its own name and the
    // retained slot count stays bounded.
    int cap = Pap.descriptorCacheCapacity();
    check("w7-pap-desc-cap", cap == 4096, "cache capacity must be 4096, got " + cap);
    boolean namesOk = true;
    for (int i = 0; i < 6000; i++) {
      String nm = "w7/flood-" + i;
      Info got = Pap.descriptor(nm);
      if (got == null || !nm.equals(got.name)) {
        namesOk = false;
        break;
      }
    }
    check("w7-pap-desc-flood-names", namesOk, "every flooded name must get its own Info");
    int live = Pap.descriptorCacheLiveEntries();
    check("w7-pap-desc-flood-bound", live <= cap,
        "retained slots must stay bounded, live=" + live + " cap=" + cap);
    Info f1 = Pap.descriptor("w7/flood-5999");
    Info f2 = Pap.descriptor("w7/flood-5999");
    check("w7-pap-desc-flood-ident", f1 == f2, "uncontended repeat hit must be identical");
  }

  private static void applyPairs() {
    // Undersaturation across RR/RW/WR/WW: one combined PAP, no intermediates.
    Info fun4 = funInfo("w7-f4", 2, 2, 4);
    Pap pap4 = Pap.ofFunction(fun4);
    Fiber f = new Fiber(1_000_000L, 4096, false);
    // Lane assertions read through the representation-agnostic accessors:
    // lane-only undersaturations land flat (no backing array exists), so
    // lane content is asserted on values, never on backing identity. The
    // vacuous flat sharing conjuncts are dropped; w7-apply-src-intact pins
    // source non-mutation.
    check("w7-apply-rr", Apply.applyRR(f, pap4, "a0", "a1") == Abi.RETURN, "RR undersat status");
    Pap rRR = (Pap) f.r[0];
    Object[] rRRr = new Object[rRR.refCount()];
    rRR.copyRefsInto(rRRr, 0);
    check("w7-apply-rr-pap",
        rRR.arityLeft == 2 && rRR.wordCount() == 0 && rRRr.length == 2
            && rRRr[0].equals("a0") && rRRr[1].equals("a1")
            && Arrays.equals(rRR.argReps(), new byte[] {Abi.REP_REF, Abi.REP_REF}),
        "RR lanes and reps");
    check("w7-apply-rw", Apply.applyRW(f, pap4, "b0", 11L) == Abi.RETURN, "RW undersat status");
    Pap rRW = (Pap) f.r[0];
    long[] rRWw = new long[rRW.wordCount()];
    Object[] rRWr = new Object[rRW.refCount()];
    rRW.copyWordsInto(rRWw, 0);
    rRW.copyRefsInto(rRWr, 0);
    check("w7-apply-rw-pap",
        rRW.arityLeft == 2 && rRWw.length == 1 && rRWw[0] == 11L
            && rRWr.length == 1 && rRWr[0].equals("b0")
            && Arrays.equals(rRW.argReps(), new byte[] {Abi.REP_REF, Abi.REP_INT}),
        "RW lanes and reps");
    check("w7-apply-wr", Apply.applyWR(f, pap4, 22L, "c1") == Abi.RETURN, "WR undersat status");
    Pap rWR = (Pap) f.r[0];
    long[] rWRw = new long[rWR.wordCount()];
    Object[] rWRr = new Object[rWR.refCount()];
    rWR.copyWordsInto(rWRw, 0);
    rWR.copyRefsInto(rWRr, 0);
    check("w7-apply-wr-pap",
        rWR.arityLeft == 2 && rWRw.length == 1 && rWRw[0] == 22L
            && rWRr.length == 1 && rWRr[0].equals("c1")
            && Arrays.equals(rWR.argReps(), new byte[] {Abi.REP_INT, Abi.REP_REF}),
        "WR lanes and reps");
    check("w7-apply-ww", Apply.applyWW(f, pap4, 33L, 44L) == Abi.RETURN, "WW undersat status");
    Pap rWW = (Pap) f.r[0];
    long[] rWWw = new long[rWW.wordCount()];
    rWW.copyWordsInto(rWWw, 0);
    check("w7-apply-ww-pap",
        rWW.arityLeft == 2 && rWWw.length == 2 && rWWw[0] == 33L
            && rWWw[1] == 44L && rWW.refCount() == 0
            && Arrays.equals(rWW.argReps(), new byte[] {Abi.REP_INT, Abi.REP_INT}),
        "WW lanes and reps");
    check("w7-apply-src-intact",
        pap4.arrayWordsOrNull().length == 0 && pap4.arrayRefsOrNull().length == 0 && pap4.argReps().length == 0
            && pap4.arityLeft == 4,
        "undersaturated applies must not mutate the source Pap");
    // Exact saturation installs banks and enters.
    Info fun2rr = funInfo("w7-f2rr", 0, 2, 2);
    Fiber g = new Fiber(1_000_000L, 4096, false);
    check("w7-apply-rr-sat",
        Apply.applyRR(g, fun2rr, "s0", "s1") == Abi.CONTINUE && g.next == fun2rr
            && g.r[0].equals("s0") && g.r[1].equals("s1"),
        "RR saturation enters with both refs");
    Info fun2rw = funInfo("w7-f2rw", 1, 1, 2);
    Fiber h = new Fiber(1_000_000L, 4096, false);
    check("w7-apply-rw-sat",
        Apply.applyRW(h, fun2rw, "t0", 77L) == Abi.CONTINUE && h.next == fun2rw
            && h.r[0].equals("t0") && h.w[0] == 77L,
        "RW saturation enters with ref+word");
    Info fun2ww = funInfo("w7-f2ww", 2, 0, 2);
    Fiber k = new Fiber(1_000_000L, 4096, false);
    check("w7-apply-ww-sat",
        Apply.applyWW(k, fun2ww, 88L, 99L) == Abi.CONTINUE && k.next == fun2ww
            && k.w[0] == 88L && k.w[1] == 99L,
        "WW saturation enters with both words");
    // Oversaturation pushes the surplus frame, then enters with the head.
    Info fun1 = funInfo("w7-f1", 0, 1, 1);
    Fiber o = new Fiber(1_000_000L, 4096, false);
    check("w7-apply-rr-over",
        Apply.applyRR(o, fun1, "u0", "u1") == Abi.CONTINUE && o.next == Pap.ofFunction(fun1).fun
            && o.r[0].equals("u0"),
        "RR oversaturation enters with the head");
    check("w7-apply-rr-over-frame",
        o.topInfo() == ApplyFrame.ref() && o.popR() == ApplyFrame.ref()
            && o.popR().equals("u1"),
        "RR oversaturation leaves the surplus frame");
    // combineDrained folds head plus k frames into one adopting PAP.
    Info fun6 = funInfo("w7-f6", 2, 2, 6);
    Pap pap6 = (Pap) Pap.ofFunction(fun6).applyWord(10L);
    Fiber d = new Fiber(1_000_000L, 4096, false);
    if (!d.reserve(1, 3)) {
      check("w7-apply-drain-reserve", false, "reserve failed");
      return;
    }
    d.pushR("r1");
    d.pushInfo(ApplyFrame.ref());
    d.pushW(20L);
    d.pushInfo(ApplyFrame.word());
    Pap folded = Apply.combineDrained(d, pap6, Apply.HEAD_WORD, 30L, null, 2);
    check("w7-apply-drain-fold",
        folded.arityLeft == 2 && Arrays.equals(folded.arrayWordsOrNull(), new long[] {10L, 30L, 20L})
            && Arrays.equals(folded.arrayRefsOrNull(), new Object[] {"r1"})
            && Arrays.equals(folded.argReps(),
                new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_REF}),
        "combineDrained lane order and arity");
    check("w7-apply-drain-adopt",
        folded.arrayWordsOrNull() != pap6.arrayWordsOrNull() && folded.arrayRefsOrNull() != pap6.arrayRefsOrNull()
            && folded.argReps() != pap6.argReps(),
        "combineDrained must own fresh arrays");
    // pap6 is a lane-only flat shape (no backing array); source integrity
    // is asserted on values through the lane accessors.
    long[] p6w = new long[pap6.wordCount()];
    pap6.copyWordsInto(p6w, 0);
    check("w7-apply-drain-src",
        p6w.length == 1 && p6w[0] == 10L && pap6.arityLeft == 5,
        "combineDrained must not mutate the source Pap");
  }

  private static void apStackSnapshots() {
    Info frame = Info.block(new Done(), 0, Abi.FUNCTION, "w7-frame", 0, 0, 0, 0);
    long[] words = new long[] {1L, 2L, 3L};
    Object[] refs = new Object[] {"r0"};
    // Adopting factory stores by reference; the public ctor still clones.
    ApStack.FrameSnap adopted = ApStack.FrameSnap.adopt(frame, words, refs);
    check("w7-snap-adopt-ident", adopted.words == words && adopted.refs == refs,
        "adopt must store caller arrays by reference");
    ApStack.FrameSnap cloned = new ApStack.FrameSnap(frame, words, refs);
    check("w7-snap-ctor-clone", cloned.words != words && cloned.refs != refs
        && Arrays.equals(cloned.words, words) && Arrays.equals(cloned.refs, refs),
        "public FrameSnap must keep its defensive clones");
    // Two captures share one adopted snapshot; entering never mutates it.
    ApStack first = new ApStack(List.of(adopted));
    ApStack second = new ApStack(List.of(adopted));
    check("w7-snap-shared",
        first.frames().get(0) == adopted && second.frames().get(0) == adopted
            && first.frameCount() == 1,
        "captures must share the adopted snapshot");
    Fiber f1 = new Fiber(1_000_000L, 4096, false);
    Info e1 = first.entry();
    check("w7-snap-enter", e1.code.run(e1.label, f1) == Abi.RETURN, "first enter must return");
    boolean snapIntact =
        adopted.words == words && adopted.refs == refs && words[0] == 1L && words[1] == 2L
            && words[2] == 3L && refs[0].equals("r0");
    check("w7-snap-intact-after-enter", snapIntact, "enter must only copy out of the snapshot");
    Info e1b = first.entry();
    Fiber f1b = new Fiber(1_000_000L, 4096, false);
    check("w7-snap-reentry",
        e1b.code.run(e1b.label, f1b) == Abi.FAULT, "re-entering one capture must fault");
    check("w7-snap-intact-after-fault",
        words[0] == 1L && words[1] == 2L && words[2] == 3L && refs[0].equals("r0"),
        "refused re-entry must not touch the snapshot");
    Fiber f2 = new Fiber(1_000_000L, 4096, false);
    Info e2 = second.entry();
    check("w7-snap-multi-resume", e2.code.run(e2.label, f2) == Abi.RETURN,
        "a second capture over the same snapshot must still resume");
    check("w7-snap-intact-after-multi",
        words[0] == 1L && words[1] == 2L && words[2] == 3L && refs[0].equals("r0"),
        "multi-resume must never mutate shared snapshot state");
  }
}
