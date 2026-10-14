// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Map;

/**
 * Focused SIMD ByteArray memory-seam checks (Goal 0024 MEM): the two
 * coordinator-frozen methods {@code snapshotBytes}/{@code writeBytes} the
 * VecByteArray writer builds on — whole-span validation before effects,
 * logical (never capacity) bounds, frozen rules, intersect-only lifted
 * guard with disjoint/abutting success, and heap/pinned/freeze-alias
 * roundtrips. Geometry (B-vs-S scaling, index math) belongs to the
 * writer slice, not this seam.
 */
public final class ByteArrayVecMemSeamCheck {
  private ByteArrayVecMemSeamCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) (seed * 31 + i * 17 + (i >>> 3));
    }
    return out;
  }

  private static void roundtrips() {
    for (boolean pinned : new boolean[] {false, true}) {
      String tag = pinned ? "pinned" : "heap";
      ByteArray a = new ByteArray(64, pinned);
      if (pinned) {
        a.pin();
      }
      byte[] full = pattern(64, 3);
      a.writeBytes(0, full);
      check("seam-" + tag + "-full-roundtrip", Arrays.equals(a.snapshotBytes(0, 64), full));
      for (int width : new int[] {16, 32, 64}) {
        for (int off : new int[] {0, 1, 7}) {
          if (off + width > 64) {
            continue;
          }
          byte[] vec = pattern(width, off + width);
          a.writeBytes(off, vec);
          check("seam-" + tag + "-w" + width + "-o" + off,
              Arrays.equals(a.snapshotBytes(off, width), vec));
        }
      }
      check("seam-" + tag + "-empty-snapshot", a.snapshotBytes(5, 0).length == 0);
      a.writeBytes(9, new byte[0]);
      check("seam-" + tag + "-empty-write-noop", a.snapshotBytes(0, 64).length == 64);
      byte[] enc = pattern(16, 11);
      a.writeBytes(16, enc);
      enc[0] ^= (byte) 0xFF;
      check("seam-" + tag + "-defensive-copy", a.snapshotBytes(16, 16)[0] == pattern(16, 11)[0]);
    }
  }

  private static void validationBeforeEffects() {
    ByteArray a = new ByteArray(64, false);
    byte[] full = pattern(64, 5);
    a.writeBytes(0, full);
    expect("seam-overrun-refuses", IndexOutOfBoundsException.class,
        () -> a.writeBytes(48, new byte[32]));
    check("seam-overrun-unchanged", Arrays.equals(a.snapshotBytes(0, 64), full));
    expect("seam-overrun-snapshot-refuses", IndexOutOfBoundsException.class,
        () -> a.snapshotBytes(63, 2));
    expect("seam-negative-offset-refuses", IndexOutOfBoundsException.class,
        () -> a.writeBytes(-1, new byte[4]));
    expect("seam-negative-length-refuses", IndexOutOfBoundsException.class,
        () -> a.snapshotBytes(0, -1));
    expect("seam-wrap-refuses", IndexOutOfBoundsException.class,
        () -> a.writeBytes(Integer.MAX_VALUE - 4, new byte[16]));
    check("seam-wrap-unchanged", Arrays.equals(a.snapshotBytes(0, 64), full));
    expect("seam-null-refuses", NullPointerException.class, () -> a.writeBytes(0, null));
    ByteArray capped = new ByteArray(64, false);
    capped.shrink(16);
    check("seam-shrink-keeps-capacity", capped.capacity() == 64 && capped.length() == 16);
    expect("seam-logical-not-capacity-refuses", IndexOutOfBoundsException.class,
        () -> capped.writeBytes(16, new byte[16]));
    expect("seam-logical-snapshot-refuses", IndexOutOfBoundsException.class,
        () -> capped.snapshotBytes(0, 17));
    check("seam-shrink-end-exact-ok", capped.snapshotBytes(0, 16).length == 16);
  }

  private static void frozenRules() {
    ByteArray a = new ByteArray(32, false);
    byte[] full = pattern(32, 7);
    a.writeBytes(0, full);
    ByteArray frozen = a.freeze();
    expect("seam-frozen-write-refuses", IllegalStateException.class,
        () -> frozen.writeBytes(0, new byte[4]));
    check("seam-frozen-snapshot-ok", Arrays.equals(frozen.snapshotBytes(0, 32), full));
    byte[] vec = pattern(8, 9);
    a.writeBytes(8, vec);
    check("seam-freeze-alias-sees-write", Arrays.equals(frozen.snapshotBytes(8, 8), vec));
  }

  private static void liftedIntersectOnly() {
    ByteArray pinned = new ByteArray(64, true);
    pinned.pin();
    byte[] full = pattern(64, 13);
    pinned.writeBytes(0, full);
    NativeSegment owner = (NativeSegment) pinned.mutableContents().owner;
    check("seam-lifted-owner-pinned", owner != null);
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    try {
      owner.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
      expect("seam-lifted-intersect-refuses", IllegalStateException.class,
          () -> pinned.writeBytes(4, new byte[16]));
      check("seam-lifted-refusal-unchanged", Arrays.equals(pinned.snapshotBytes(0, 64), full));
      expect("seam-lifted-head-overlap-refuses", IllegalStateException.class,
          () -> pinned.writeBytes(0, new byte[9]));
      byte[] abut = pattern(16, 21);
      pinned.writeBytes(16, abut);
      check("seam-lifted-abut-ok", Arrays.equals(pinned.snapshotBytes(16, 16), abut));
      byte[] far = pattern(16, 23);
      pinned.writeBytes(48, far);
      check("seam-lifted-disjoint-ok", Arrays.equals(pinned.snapshotBytes(48, 16), far));
      check("seam-lifted-cell-intact",
          owner.liftedCells() != null && owner.liftedCells().cells().get(8L) != null
              && owner.liftedCells().cells().get(8L).carrier() == carrier);
      byte[] overlap = pinned.snapshotBytes(8, 8);
      check("seam-lifted-read-returns-bytes", overlap.length == 8);
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  public static void main(String[] args) {
    roundtrips();
    validationBeforeEffects();
    frozenRules();
    liftedIntersectOnly();
    System.out.println("vecmem-seam-checks " + checks);
  }
}
