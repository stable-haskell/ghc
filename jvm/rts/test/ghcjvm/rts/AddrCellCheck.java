// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;

/** Focused checks for signed, unaligned OffAddr scalar helpers. */
public final class AddrCellCheck {
  private AddrCellCheck() {}

  public static void main(String[] args) {
    run();
  }

  private static void run() {
    try (NativeSegment storage = new NativeSegment(41)) {
      Addr base = storage.addr(1);
      storage.addr(3).writeInt16Off(0, 0x9123);
      eq("negative element index remains valid inside owner",
          storage.addr(5).readInt16Off(-1), (long) (short) 0x9123);

      base.writeInt64OffAt(2, 0x0102030405060708L);
      eq("64-bit raw byte offset", base.readInt64OffAt(2), 0x0102030405060708L);
      bytes(storage.segment(), 3, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01);

      base.writeInt16Off(1, 0x89ab);
      bytes(storage.segment(), 3, 0xab, 0x89);
      eq("signed 16-bit element read", base.readInt16Off(1), (long) (short) 0x89ab);
      eq("16-bit byte-offset read", base.readInt16OffAt(2), (long) (short) 0x89ab);

      base.writeInt16OffAt(5, 0x7654);
      eq("16-bit byte offset stays unscaled", base.readInt16OffAt(5), 0x7654L);
      bytes(storage.segment(), 6, 0x54, 0x76);

      base.writeInt32OffAt(7, 0x89abcdefL);
      eq("32-bit byte-offset read", base.readInt32OffAt(7), (long) 0x89abcdef);
      bytes(storage.segment(), 8, 0xef, 0xcd, 0xab, 0x89);

      long pattern = 0x8877665544332211L;
      base.writeInt64Off(2, pattern);
      eq("64-bit element read", base.readInt64Off(2), pattern);
      eq("64-bit byte-offset read", base.readInt64OffAt(16), pattern);
      bytes(storage.segment(), 17, 0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88);
      base.writeInt64OffAt(25, 0xfedcba9876543210L);
      eq("64-bit byte offset stays unscaled", base.readInt64OffAt(25), 0xfedcba9876543210L);

      base.writeInt16OffAt(38, 0x8abc);
      eq("unaligned 16-bit cell ends at owner boundary", base.readInt16OffAt(38),
          (long) (short) 0x8abc);
      base.writeInt32OffAt(36, 0x12345678L);
      eq("unaligned 32-bit cell ends at owner boundary", base.readInt32OffAt(36), 0x12345678L);
      base.writeInt64OffAt(32, 0x8877665544332211L);
      eq("unaligned 64-bit cell ends at owner boundary", base.readInt64OffAt(32), 0x8877665544332211L);

      byte[] before = snapshot(storage.segment());
      expect("negative 16-bit element read", IndexOutOfBoundsException.class,
          () -> base.readInt16Off(-1));
      expect("16-bit element multiply overflow", IndexOutOfBoundsException.class,
          () -> base.readInt16Off(Long.MAX_VALUE));
      expect("64-bit element multiply overflow", IndexOutOfBoundsException.class,
          () -> base.writeInt64Off(Long.MAX_VALUE, 0));
      expect("negative byte-offset read", IndexOutOfBoundsException.class,
          () -> base.readInt32OffAt(-2));
      expect("32-bit write beyond span", IndexOutOfBoundsException.class,
          () -> base.writeInt32OffAt(40, 0x12345678L));
      expect("16-bit partial-span write", IndexOutOfBoundsException.class,
          () -> base.writeInt16OffAt(39, 0x1234));
      expect("32-bit partial-span write", IndexOutOfBoundsException.class,
          () -> base.writeInt32OffAt(37, 0x12345678L));
      expect("64-bit partial-span write", IndexOutOfBoundsException.class,
          () -> base.writeInt64OffAt(33, 0x123456789abcdef0L));
      expect("base plus offset overflow", IndexOutOfBoundsException.class,
          () -> Addr.nativeAddr(storage, Long.MAX_VALUE).readInt64OffAt(1));
      bytesEqual("failed writes preserve storage", before, snapshot(storage.segment()));

    }

    NativeSegment closedStorage = new NativeSegment(4);
    Addr closed = closedStorage.addr(0);
    closedStorage.close();
    expect("closed owner refused", IllegalStateException.class, () -> closed.readInt16Off(0));

    expect("pure address refused", IllegalStateException.class,
        () -> Addr.pure(0).readInt64OffAt(0));
    expect("static address refused", IllegalStateException.class,
        () -> Addr.staticBytes(new byte[16]).writeInt16Off(0, 1));

    // setAddrRange# range fill (F-N1-narrow): low-8-bit fill, fail-closed bounds.
    try (NativeSegment fill = new NativeSegment(16)) {
      Addr fillBase = fill.addr(0);
      fillBase.setRange(16, 0xAB);
      bytes(fill.segment(), 0, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB,
          0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB);
      fill.addr(4).setRange(4, 0x11);
      bytes(fill.segment(), 0, 0xAB, 0xAB, 0xAB, 0xAB, 0x11, 0x11, 0x11, 0x11,
          0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB, 0xAB);
      fillBase.setRange(1, 0x1AB);
      bytes(fill.segment(), 0, 0xAB);
      eq("low 8 bits kept", fill.getByte(0) & 0xff, 0xAB);
      fill.addr(16).setRange(0, 0xFF);
      eq("zero-len end-exact no-op", fill.getByte(15) & 0xff, 0xAB);
      expect("negative length refused", IndexOutOfBoundsException.class,
          () -> fillBase.setRange(-1, 0));
      expect("overrun refused", IndexOutOfBoundsException.class, () -> fillBase.setRange(17, 0));
      expect("tail overrun refused", IndexOutOfBoundsException.class,
          () -> fill.addr(15).setRange(2, 0));
      expect("past-end base refused", IndexOutOfBoundsException.class,
          () -> fill.addr(17).setRange(0, 0));
      fillBase.setRange(16, 0xCC);
      byte[] before = snapshot(fill.segment());
      expect("partial overrun refused", IndexOutOfBoundsException.class,
          () -> fill.addr(8).setRange(9, 0xDD));
      bytesEqual("failed fill preserves bytes", before, snapshot(fill.segment()));
      expect("pure setRange refused", IllegalStateException.class, () -> Addr.pure(7).setRange(1, 0));
      expect("static setRange refused", IllegalStateException.class,
          () -> Addr.staticBytes(new byte[] {1}).setRange(1, 0));
    }
    NativeSegment closedFill = new NativeSegment(8);
    Addr closedFillAddr = closedFill.addr(0);
    closedFill.close();
    expect("closed setRange refused", IllegalStateException.class, () -> closedFillAddr.setRange(1, 0));
    System.out.println("ok AddrCellCheck");
  }

  private static byte[] snapshot(MemorySegment segment) {
    byte[] bytes = new byte[(int) segment.byteSize()];
    for (int i = 0; i < bytes.length; i++) {
      bytes[i] = segment.get(java.lang.foreign.ValueLayout.JAVA_BYTE, i);
    }
    return bytes;
  }

  private static void bytes(MemorySegment segment, int offset, int... expected) {
    for (int i = 0; i < expected.length; i++) {
      int actual = segment.get(java.lang.foreign.ValueLayout.JAVA_BYTE, offset + i) & 0xff;
      if (actual != expected[i]) {
        throw new AssertionError("byte " + (offset + i) + ": expected " + expected[i] + " got " + actual);
      }
    }
  }

  private static void bytesEqual(String name, byte[] expected, byte[] actual) {
    if (!java.util.Arrays.equals(expected, actual)) {
      throw new AssertionError(name);
    }
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }
}
