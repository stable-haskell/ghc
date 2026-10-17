// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.util.Arrays;
import java.util.Map;

/** Focused checks for the lease-protected C-order memmove entry point. */
public final class MemMoveCheck {
  private static int passed;

  private MemMoveCheck() {}

  public static void main(String[] args) {
    overlap();
    profilesAndBounds();
    failuresReleaseLeases();
    System.out.println("ok MemMoveCheck (" + passed + " checks)");
  }

  private static void overlap() {
    try (NativeSegment owner = new NativeSegment(12)) {
      put(owner, 0, 1, 2, 3, 4, 5, 6, 7, 8);
      Addr original = owner.addr(2);
      same("right overlap returns destination", MemMoveOps.move(original, owner.addr(0), 6), original);
      bytes(owner, 0, 1, 2, 1, 2, 3, 4, 5);
      same("same pointer", MemMoveOps.move(original, original, 3), original);
      MemMoveOps.move(owner.addr(0), owner.addr(2), 6);
      bytes(owner, 0, 1, 2, 3, 4, 5, 6, 5);
      eq("no lease remains", NativeOpLease.leasedCount(owner), 0);
    }
    try (NativeSegment a = new NativeSegment(8); NativeSegment b = new NativeSegment(8)) {
      put(a, 0, 9, 8, 7, 6);
      Addr dst = b.addr(2);
      same("cross-owner identity", MemMoveOps.move(dst, a.addr(0), 4), dst);
      bytes(b, 2, 9, 8, 7, 6);
      eq("cross-owner source lease released", NativeOpLease.leasedCount(a), 0);
      eq("cross-owner destination lease released", NativeOpLease.leasedCount(b), 0);
    }
    ByteBuffer backing = ByteBuffer.allocateDirect(12);
    NativeSegment left = NativeSegment.borrowPinnedBuffer(backing);
    NativeSegment right = NativeSegment.borrowPinnedBuffer(backing);
    put(left, 0, 1, 2, 3, 4, 5, 6);
    MemMoveOps.move(right.addr(2), left.addr(0), 6);
    bytes(left, 0, 1, 2, 1, 2, 3, 4, 5);
    ByteArray pinned = new ByteArray(8, true);
    pinned.pin();
    pinned.writeBytes(0, new byte[] {31, 32, 33, 34});
    Addr pinnedAddr = pinned.mutableContents();
    try (NativeSegment copy = new NativeSegment(4)) {
      MemMoveOps.move(copy.addr(0), pinnedAddr, 4);
      bytes(copy, 0, 31, 32, 33, 34);
    }
  }

  private static void profilesAndBounds() {
    try (NativeSegment dst = new NativeSegment(8)) {
      Addr d = dst.addr(0);
      same("static NUL copy", MemMoveOps.move(d, Addr.staticBytes(new byte[] {65, 66}), 3), d);
      bytes(dst, 0, 65, 66, 0);
      Addr end = dst.addr(8);
      same("zero end exact", MemMoveOps.move(end, end, 0), end);
      expect("unsigned high bit rejected", IndexOutOfBoundsException.class,
          () -> MemMoveOps.move(d, d, Long.MIN_VALUE));
      expect("unsigned max rejected", IndexOutOfBoundsException.class,
          () -> MemMoveOps.move(d, d, -1L));
      expect("span rejected", IllegalStateException.class,
          () -> MemMoveOps.move(dst.addr(7), Addr.staticBytes(new byte[] {1, 2}), 2));
      expect("past-end zero rejected", IllegalStateException.class,
          () -> MemMoveOps.move(dst.addr(9), d, 0));
      expect("pure source rejected", IllegalStateException.class,
          () -> MemMoveOps.move(d, Addr.pure(0), 0));
      expect("managed source rejected", IllegalStateException.class,
          () -> MemMoveOps.move(d, Addr.managedAddr(new Object()), 0));
      expect("static destination rejected", IllegalStateException.class,
          () -> MemMoveOps.move(Addr.staticBytes(new byte[] {0}), d, 0));
      expect("pure destination rejected", IllegalStateException.class,
          () -> MemMoveOps.move(Addr.pure(0), d, 0));
      expect("managed destination rejected", IllegalStateException.class,
          () -> MemMoveOps.move(Addr.managedAddr(new Object()), d, 0));
      expect("null source rejected", IllegalArgumentException.class,
          () -> MemMoveOps.move(d, null, 0));
    }
    try (NativeSegment src = new NativeSegment(1)) {
      expect("null destination rejected", IllegalArgumentException.class,
          () -> MemMoveOps.move(null, src.addr(0), 1));
      eq("null destination releases source lease", NativeOpLease.leasedCount(src), 0);
    }
    NativeSegment readOnly = NativeSegment.readOnlyBytes(new byte[] {1, 2, 3});
    Addr ro = readOnly.addr(0);
    byte[] before = snapshot(readOnly.segment());
    expect("read-only destination rejected", RuntimeException.class,
        () -> MemMoveOps.move(ro, Addr.staticBytes(new byte[] {8}), 1));
    bytesEqual("read-only destination unchanged", before, snapshot(readOnly.segment()));
    try (NativeSegment src = new NativeSegment(1)) {
      put(src, 0, 7);
      expect("read-only destination rejects after both native leases", RuntimeException.class,
          () -> MemMoveOps.move(ro, src.addr(0), 1));
      eq("read-only destination lease released", NativeOpLease.leasedCount(readOnly), 0);
      eq("read-only source lease released", NativeOpLease.leasedCount(src), 0);
    }
  }

  private static void failuresReleaseLeases() {
    try (NativeSegment dst = new NativeSegment(4); NativeSegment src = new NativeSegment(4)) {
      Addr d = dst.addr(0);
      Addr s = src.addr(0);
      put(dst, 0, 10, 11, 12, 13);
      put(src, 0, 20, 21, 22, 23);
      byte[] before = snapshot(dst.segment());
      MemMoveOps.move(d, d, 4);
      bytesEqual("self-copy preserves bytes", before, snapshot(dst.segment()));
      expect("source range failure", RuntimeException.class,
          () -> MemMoveOps.move(d, src.addr(3), 2));
      eq("destination lease released on second acquisition failure", NativeOpLease.leasedCount(dst), 0);
      eq("failed source acquisition leaves no lease", NativeOpLease.leasedCount(src), 0);
      bytesEqual("second acquisition failure does not write", before, snapshot(dst.segment()));

      expect("static source overrun", RuntimeException.class,
          () -> MemMoveOps.move(d, Addr.staticBytes(new byte[] {1}), 3));
      eq("destination lease released after downstream failure", NativeOpLease.leasedCount(dst), 0);
      bytesEqual("downstream failure does not write", before, snapshot(dst.segment()));

      Object referent = new Object();
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(referent);
      dst.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
      try {
        expect("lifted intersection", IllegalStateException.class,
            () -> MemMoveOps.move(d, s, 1));
        eq("leases released after lifted refusal", NativeOpLease.leasedCount(dst), 0);
        eq("source lease released after lifted refusal", NativeOpLease.leasedCount(src), 0);
      } finally {
        dst.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    NativeSegment closed = new NativeSegment(1);
    Addr old = closed.addr(0);
    closed.close();
    expect("closed destination rejected", IllegalStateException.class,
        () -> MemMoveOps.move(old, Addr.staticBytes(new byte[0]), 0));
    try (NativeSegment live = new NativeSegment(1)) {
      expect("closed source rejected", IllegalStateException.class,
          () -> MemMoveOps.move(live.addr(0), old, 0));
    }
  }

  private static byte[] snapshot(MemorySegment s) {
    byte[] out = new byte[(int) s.byteSize()];
    for (int i = 0; i < out.length; i++) out[i] = s.get(ValueLayout.JAVA_BYTE, i);
    return out;
  }

  private static void put(NativeSegment s, int at, int... values) {
    for (int i = 0; i < values.length; i++) s.segment().set(ValueLayout.JAVA_BYTE, at + i, (byte) values[i]);
  }

  private static void bytes(NativeSegment s, int at, int... expected) {
    for (int i = 0; i < expected.length; i++) {
      int actual = s.segment().get(ValueLayout.JAVA_BYTE, at + i) & 0xff;
      if (actual != expected[i]) throw new AssertionError("byte " + (at + i) + ": " + actual);
    }
    passed++;
  }

  private static void bytesEqual(String name, byte[] a, byte[] b) {
    if (!Arrays.equals(a, b)) throw new AssertionError(name);
    passed++;
  }

  private static void same(String name, Object a, Object b) {
    if (a != b) throw new AssertionError(name + ": identity changed");
    passed++;
  }

  private static void eq(String name, int actual, int expected) {
    if (actual != expected) throw new AssertionError(name + ": expected " + expected + " got " + actual);
    passed++;
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) { passed++; return; }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }
}
