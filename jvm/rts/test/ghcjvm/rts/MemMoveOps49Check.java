// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.util.Arrays;
import java.util.Map;

/**
 * Triad for the C-order {@code memcmp}/{@code memset} entries in {@link
 * MemMoveOps}: the unsigned comparison/fill behaviour over validated spans,
 * plus fail-closed refusals that read and write nothing.
 */
public final class MemMoveOps49Check {
  private static int passed;

  private MemMoveOps49Check() {}

  public static void main(String[] args) {
    comparePositives();
    fillPositives();
    refusals();
    System.out.println("ok MemMoveOps49Check (" + passed + " checks)");
  }

  private static void comparePositives() {
    try (NativeSegment a = new NativeSegment(16); NativeSegment b = new NativeSegment(16)) {
      put(a, 0, 0xFF, 0x00, 65, 66);
      put(b, 0, 0x00, 0xFF, 65, 66);
      // Unsigned: 0xFF vs 0x00 is +255, never the signed-byte -1.
      eq("cmp unsigned greater", MemMoveOps.compare(a.addr(0), b.addr(0), 4), 255);
      eq("cmp unsigned lesser", MemMoveOps.compare(b.addr(0), a.addr(0), 4), -255);
      eq("cmp equal prefix", MemMoveOps.compare(a.addr(2), b.addr(2), 2), 0);
      eq("cmp equal at end", MemMoveOps.compare(a.addr(4), a.addr(4), 0), 0);
      eq("cmp zero end exact", MemMoveOps.compare(a.addr(16), b.addr(16), 0), 0);
      put(a, 8, 1, 2, 3, 4, 5, 6, 7, 8);
      put(b, 8, 1, 2, 3, 4, 5, 6, 7, 9);
      eq("cmp word tail", MemMoveOps.compare(a.addr(8), b.addr(8), 8), -1);
      eq("cmp leases released", NativeOpLease.leasedCount(a), 0);
      eq("cmp leases released b", NativeOpLease.leasedCount(b), 0);
    }
    // Cross-space: STATIC literal (with its NUL terminator) vs NATIVE.
    try (NativeSegment n = new NativeSegment(4)) {
      put(n, 0, 65, 66, 0, 67);
      Addr lit = Addr.staticBytes(new byte[] {65, 66});
      eq("cmp static nul", MemMoveOps.compare(lit, n.addr(0), 3), 0);
      eq("cmp static vs native", MemMoveOps.compare(lit, n.addr(0), 2), 0);
      eq("cmp static differs", MemMoveOps.compare(Addr.staticBytes(new byte[] {65, 67}), n.addr(0), 2), 1);
    }
    // Pinned ByteArray contents are a NATIVE Addr view.
    ByteArray pinned = new ByteArray(4, true);
    pinned.pin();
    pinned.writeBytes(0, new byte[] {9, 8, 7, 6});
    try (NativeSegment n = new NativeSegment(4)) {
      put(n, 0, 9, 8, 7, 5);
      eq("cmp pinned bytearray", MemMoveOps.compare(pinned.mutableContents(), n.addr(0), 4), 1);
    }
  }

  private static void fillPositives() {
    try (NativeSegment dst = new NativeSegment(8)) {
      Addr d = dst.addr(2);
      same("fill returns dst", MemMoveOps.fill(d, 65, 3), d);
      bytes(dst, 0, 0, 0, 65, 65, 65, 0, 0, 0);
      // C converts the int lane to unsigned char: only the low byte paints.
      MemMoveOps.fill(dst.addr(0), 0x1AB, 1);
      MemMoveOps.fill(dst.addr(1), -1, 1);
      bytes(dst, 0, 0xAB, 0xFF, 65, 65, 65);
      Addr end = dst.addr(8);
      same("fill zero returns dst", MemMoveOps.fill(end, 65, 0), end);
      bytes(dst, 0, 0xAB, 0xFF, 65, 65, 65, 0, 0, 0);
      eq("fill leases released", NativeOpLease.leasedCount(dst), 0);
    }
    ByteArray pinned = new ByteArray(4, true);
    pinned.pin();
    Addr p = pinned.mutableContents();
    same("fill pinned returns dst", MemMoveOps.fill(p, 7, 4), p);
    if (pinned.readInt8(0) != 7 || pinned.readInt8(3) != 7) {
      throw new AssertionError("fill pinned contents");
    }
    passed++;
  }

  private static void refusals() {
    try (NativeSegment a = new NativeSegment(4); NativeSegment b = new NativeSegment(4)) {
      put(a, 0, 1, 2, 3, 4);
      byte[] beforeA = snapshot(a.segment());
      byte[] beforeB = snapshot(b.segment());
      expect("cmp overrun left", RuntimeException.class,
          () -> MemMoveOps.compare(a.addr(3), b.addr(0), 2));
      expect("cmp overrun right", RuntimeException.class,
          () -> MemMoveOps.compare(a.addr(0), b.addr(3), 2));
      expect("cmp past end zero", RuntimeException.class,
          () -> MemMoveOps.compare(a.addr(5), b.addr(0), 0));
      expect("cmp pure", RuntimeException.class,
          () -> MemMoveOps.compare(Addr.pure(5), a.addr(0), 1));
      expect("cmp managed", RuntimeException.class,
          () -> MemMoveOps.compare(Addr.managedAddr(new Object()), a.addr(0), 1));
      expect("cmp null", RuntimeException.class,
          () -> MemMoveOps.compare(null, a.addr(0), 1));
      expect("cmp unsigned huge", IndexOutOfBoundsException.class,
          () -> MemMoveOps.compare(a.addr(0), b.addr(0), -1L));
      expect("cmp over snapshot limit", IndexOutOfBoundsException.class,
          () -> MemMoveOps.compare(a.addr(0), b.addr(0), 0x1_0000_0000L));
      expect("cmp static overrun", RuntimeException.class,
          () -> MemMoveOps.compare(Addr.staticBytes(new byte[] {1}), a.addr(0), 3));
      eq("cmp refusal leases released", NativeOpLease.leasedCount(a), 0);
      bytesEqual("cmp refusals read only a", beforeA, snapshot(a.segment()));
      bytesEqual("cmp refusals read only b", beforeB, snapshot(b.segment()));

      expect("fill overrun", RuntimeException.class,
          () -> MemMoveOps.fill(a.addr(3), 65, 2));
      expect("fill static dst", RuntimeException.class,
          () -> MemMoveOps.fill(Addr.staticBytes(new byte[] {0}), 65, 1));
      expect("fill pure dst", RuntimeException.class,
          () -> MemMoveOps.fill(Addr.pure(0), 65, 1));
      expect("fill managed dst", RuntimeException.class,
          () -> MemMoveOps.fill(Addr.managedAddr(new Object()), 65, 1));
      expect("fill null dst", RuntimeException.class,
          () -> MemMoveOps.fill(null, 65, 1));
      expect("fill unsigned huge", IndexOutOfBoundsException.class,
          () -> MemMoveOps.fill(a.addr(0), 65, Long.MIN_VALUE));
      expect("fill over snapshot limit", IndexOutOfBoundsException.class,
          () -> MemMoveOps.fill(a.addr(0), 65, 0x1_0000_0000L));
      eq("fill refusal leases released", NativeOpLease.leasedCount(a), 0);
      // No partial writes: every refused fill above left the span intact.
      bytesEqual("fill refusals write nothing", beforeA, snapshot(a.segment()));
    }
    NativeSegment readOnly = NativeSegment.readOnlyBytes(new byte[] {1, 2, 3});
    byte[] beforeRo = snapshot(readOnly.segment());
    expect("fill read-only dst", RuntimeException.class,
        () -> MemMoveOps.fill(readOnly.addr(0), 65, 2));
    bytesEqual("fill read-only unchanged", beforeRo, snapshot(readOnly.segment()));
    eq("cmp read-only ok", MemMoveOps.compare(readOnly.addr(0),
        Addr.staticBytes(new byte[] {1, 2, 3}), 3), 0);

    NativeSegment closed = new NativeSegment(2);
    Addr old = closed.addr(0);
    closed.close();
    expect("cmp closed", RuntimeException.class,
        () -> MemMoveOps.compare(old, Addr.staticBytes(new byte[] {0}), 1));
    expect("fill closed", RuntimeException.class,
        () -> MemMoveOps.fill(old, 65, 1));

    try (NativeSegment dst = new NativeSegment(4)) {
      put(dst, 0, 10, 11, 12, 13);
      byte[] before = snapshot(dst.segment());
      Object referent = new Object();
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(referent);
      dst.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(0L, new NativeSegment.StablePtrCell(carrier))));
      try {
        expect("fill lifted intersect", IllegalStateException.class,
            () -> MemMoveOps.fill(dst.addr(0), 65, 1));
        expect("cmp lifted intersect", IllegalStateException.class,
            () -> MemMoveOps.compare(dst.addr(0), dst.addr(0), 1));
      } finally {
        dst.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
      bytesEqual("lifted refusals write nothing", before, snapshot(dst.segment()));
      eq("lifted refusal leases released", NativeOpLease.leasedCount(dst), 0);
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
