// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Map;

/**
 * Focused check for MEM-NATIVE-SPAN-001: whole-span native byte transfer on
 * {@link Addr}. Pins the frozen edge policy (profile precedence, full-span
 * validation before any copy, read-only/lifted write guards with byte
 * preservation, fresh read arrays).
 */
public final class NativeSpanCheck {
  static int passed;
  static int failed;

  static void check(String name, boolean cond) {
    if (cond) {
      passed++;
    } else {
      failed++;
      System.out.println("FAIL " + name);
    }
  }

  static void expect(String name, Class<? extends Throwable> cls, Runnable r) {
    try {
      r.run();
      failed++;
      System.out.println("FAIL " + name + " (no throw)");
    } catch (Throwable t) {
      check(name, cls.isInstance(t));
    }
  }

  public static void main(String[] args) {
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr a = seg.addr(0);
      byte[] v = new byte[16];
      for (int i = 0; i < 16; i++) {
        v[i] = (byte) (i * 7 + 1);
      }
      a.writeNativeBytes(0, v);
      check("roundtrip", Arrays.equals(a.readNativeBytes(0, 16), v));
      byte[] r1 = a.readNativeBytes(0, 16);
      r1[0] = (byte) 0x7f;
      check("fresh-array", a.readNativeBytes(0, 1)[0] == v[0]);
    }
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr mid = seg.addr(8);
      byte[] v = new byte[] {1, 2, 3, 4};
      mid.writeNativeBytes(-8, v);
      check("neg-in-span", Arrays.equals(seg.addr(0).readNativeBytes(0, 4), v));
      expect("neg-underrun",
          IndexOutOfBoundsException.class, () -> mid.readNativeBytes(-9, 4));
      seg.addr(0).writeNativeBytes(28, new byte[] {9, 9, 9, 9});
      check("exact-end", seg.addr(0).readNativeBytes(28, 4)[3] == 9);
      expect("end-exceed",
          IndexOutOfBoundsException.class,
          () -> seg.addr(0).writeNativeBytes(29, new byte[] {1, 2, 3, 4}));
      check("zero-at-end", seg.addr(0).readNativeBytes(32, 0).length == 0);
      expect("start-past-end",
          IndexOutOfBoundsException.class, () -> seg.addr(0).readNativeBytes(33, 0));
      expect("offset-overflow",
          IndexOutOfBoundsException.class,
          () -> seg.addr(0).readNativeBytes(Long.MAX_VALUE, 1));
      expect("neg-length",
          IndexOutOfBoundsException.class, () -> seg.addr(0).readNativeBytes(0, -1));
      expect("null-bytes",
          IllegalStateException.class, () -> seg.addr(0).writeNativeBytes(0, null));
    }
    Addr st = Addr.staticBytes(new byte[] {1, 2, 3});
    expect("static-refused", IllegalStateException.class, () -> st.readNativeBytes(0, -1));
    expect("pure-refused",
        IllegalStateException.class, () -> Addr.pure(7).writeNativeBytes(0, null));
    expect("nulladdr-refused",
        IllegalStateException.class, () -> Addr.nullAddr().readNativeBytes(0, -1));
    NativeSegment c = new NativeSegment(8);
    Addr ca = c.addr(0);
    c.close();
    expect("closed-read", IllegalStateException.class, () -> ca.readNativeBytes(0, 1));
    expect("closed-write",
        IllegalStateException.class, () -> ca.writeNativeBytes(0, new byte[] {1}));
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {10, 11, 12, 13});
    Addr ra = ro.addr(0);
    check("ro-read", Arrays.equals(ra.readNativeBytes(0, 4), new byte[] {10, 11, 12, 13}));
    expect("ro-write", IllegalStateException.class,
        () -> ra.writeNativeBytes(0, new byte[] {1, 1, 1, 1}));
    check("ro-bytes-intact",
        Arrays.equals(ra.readNativeBytes(0, 4), new byte[] {10, 11, 12, 13}));
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr a = seg.addr(0);
      byte[] base = new byte[32];
      for (int i = 0; i < 32; i++) {
        base[i] = (byte) i;
      }
      a.writeNativeBytes(0, base);
      StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
      try {
        seg.setLiftedCells(new NativeSegment.StablePtrCellTable(
            Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
        expect("lifted-intersect",
            IllegalStateException.class, () -> a.writeNativeBytes(4, new byte[8]));
        check("lifted-bytes-intact", Arrays.equals(a.readNativeBytes(0, 32), base));
        a.writeNativeBytes(16, new byte[] {77, 77, 77, 77});
        check("lifted-disjoint-ok", a.readNativeBytes(16, 4)[0] == 77);
      } finally {
        seg.setLiftedCells(null);
        StableTable.RUNTIME.free(carrier.id);
      }
    }
    System.out.println("NativeSpanCheck: " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      System.exit(1);
    }
  }
}
