// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.Reference;

/**
 * Pinned lifecycle regression through existing public RTS APIs.
 *
 * <p>Contract notes (Root hold 2026-10-30, verified against pinned GHC
 * primops.txt.pp): resizeMutableByteArray# may grow in place or return a
 * fresh UNPINNED array, and the pre-resize binding must not be read after
 * resize; newAlignedPinnedByteArray# promises alignment of the ORIGINAL
 * allocation only. Requested-alignment preservation across resize is NOT
 * asserted here: only the DEFECTS D-008 minimum alignment (8-byte gate) on
 * the RETURNED binding is checked. Alias/native-view Java API expectations
 * (canonical addresses, old-Addr boundedness) are target-defined
 * Java-storage assertions, not native oracles. Qualification status: UNRUN;
 * no run-based RED/GREEN is claimed.
 *
 * <p>Covers the pinned slice the aligned-pinned corpus leaves open: same-array
 * overlap copy in both directions on pinned storage (copyMutableByteArray#
 * semantics, which explicitly allow same-array overlap), overlap observed
 * through a frozen alias, freeze-before-pin shared canonical addresses at 64
 * and 4096, within-capacity grow reusing the wrapper, and fresh
 * over-capacity grow of a 4096-aligned array staying pinned with minimum
 * alignment and bytes preserved. Boundaries: zero-length arrays and copies,
 * invalid alignments 0/3/12 refused, and the pre-grow Addr staying bounded
 * after fresh growth (target-defined lifetime assertion only).
 *
 * <p>Single-threaded. After the maintained RTS/test build: timeout 60
 * {@code java -Xmx256m --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PinnedByteArrayLifecycleCheck}.
 * Any failure throws AssertionError, so the process exits nonzero.
 * Every assertion is independent: each section allocates its own arrays and
 * shares no mutable state with any other section.
 */
public final class PinnedByteArrayLifecycleCheck {
  private PinnedByteArrayLifecycleCheck() {}

  private static int checks;
  private static int refusals;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
  }

  private static void refuses(String name, Class<? extends RuntimeException> type, Runnable op) {
    try {
      op.run();
    } catch (RuntimeException failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(name + ": wrong refusal " + failure, failure);
      }
      refusals++;
      return;
    }
    throw new AssertionError(name + ": accepted");
  }

  private static void overlapPinned() {
    ByteArray ba = ByteArrayOps.newAlignedPinnedByteArray(5, 64);
    try {
      for (long i = 0; i < 5; i++) {
        ByteArrayOps.writeWord8(ba, i, i + 1);
      }
      // Forward: [1,2,3,4,5] copy 0->1 n=4 gives [1,1,2,3,4].
      ByteArrayOps.copy(ba, 0, ba, 1, 4);
      long[] fwd = {1, 1, 2, 3, 4};
      for (long i = 0; i < 5; i++) {
        check("forward " + i, ByteArrayOps.indexWord8(ba, i) == fwd[(int) i]);
      }
      // Backward on its own array: [1,2,3,4,5] copy 1->0 n=4 gives [2,3,4,5,5].
      ByteArray rev = ByteArrayOps.newAlignedPinnedByteArray(5, 64);
      try {
        for (long i = 0; i < 5; i++) {
          ByteArrayOps.writeWord8(rev, i, i + 1);
        }
        ByteArrayOps.copy(rev, 1, rev, 0, 4);
        long[] want = {2, 3, 4, 5, 5};
        for (long i = 0; i < 5; i++) {
          check("backward " + i, ByteArrayOps.indexWord8(rev, i) == want[(int) i]);
        }
        // Boundary: a zero-length copy is a no-op, not a refusal.
        ByteArrayOps.copy(rev, 0, rev, 0, 0);
        for (long i = 0; i < 5; i++) {
          check("zero-copy stable " + i, ByteArrayOps.indexWord8(rev, i) == want[(int) i]);
        }
      } finally {
        Reference.reachabilityFence(rev);
      }
    } finally {
      Reference.reachabilityFence(ba);
    }
  }

  private static void frozenAliasOverlap(long alignment) {
    ByteArray mutable = ByteArrayOps.newAlignedPinnedByteArray(8, alignment);
    ByteArray frozen = ByteArrayOps.freeze(mutable);
    ByteArray thawed = ByteArrayOps.thaw(frozen);
    try {
      // Freeze precedes the first materialization, so every public alias must
      // expose the same allocation at the requested alignment.
      Addr frozenAddress = ByteArrayOps.byteArrayContents(frozen);
      Addr mutableAddress = ByteArrayOps.mutableByteArrayContents(mutable);
      Addr thawedAddress = ByteArrayOps.mutableByteArrayContents(thawed);
      check("canonical " + alignment,
          frozenAddress.eq(mutableAddress) && frozenAddress.eq(thawedAddress));
      check("aligned " + alignment,
          frozenAddress.rem(alignment) == 0 && frozenAddress.rem(8) == 0);
      for (long i = 0; i < 8; i++) {
        ByteArrayOps.writeWord8(thawed, i, i + 1);
      }
      // Overlap through the thawed alias is observed through the frozen one:
      // [1..8] copy 0->1 n=4 gives [1,1,2,3,4,6,7,8].
      ByteArrayOps.copy(thawed, 0, thawed, 1, 4);
      long[] want = {1, 1, 2, 3, 4, 6, 7, 8};
      for (long i = 0; i < 8; i++) {
        check("alias overlap " + alignment + " @" + i,
            ByteArrayOps.indexWord8(frozen, i) == want[(int) i]);
      }
      refuses("frozen guest mutation " + alignment, IllegalStateException.class,
          () -> ByteArrayOps.writeWord8(frozen, 0, 1));
      refuses("mutable accessor on frozen " + alignment, IllegalStateException.class,
          () -> ByteArrayOps.mutableByteArrayContents(frozen));
      refuses("frozen accessor on mutable " + alignment, IllegalStateException.class,
          () -> ByteArrayOps.byteArrayContents(mutable));
    } finally {
      Reference.reachabilityFence(mutable);
      Reference.reachabilityFence(frozen);
      Reference.reachabilityFence(thawed);
    }
  }

  private static void withinCapacityGrow() {
    ByteArray ba = ByteArrayOps.newAlignedPinnedByteArray(48, 4096);
    try {
      ByteArrayOps.writeWord8(ba, 0, 0x31);
      ByteArray same = ByteArrayOps.resize(ba, 24);
      check("within-capacity reuses wrapper", same == ba);
      check("within-capacity size", same.length() == 24 && same.capacity() == 48);
      check("within-capacity bytes", ByteArrayOps.indexWord8(same, 0) == 0x31
          && ByteArrayOps.indexWord8(same, 23) == 0);
    } finally {
      Reference.reachabilityFence(ba);
    }
  }

  private static void freshOverCapacityGrow() {
    ByteArray ba = ByteArrayOps.newAlignedPinnedByteArray(16, 4096);
    try {
      ByteArrayOps.writeWord8(ba, 0, 0x51);
      ByteArrayOps.writeWord8(ba, 15, 0x4b);
      Addr oldAddress = ByteArrayOps.mutableByteArrayContents(ba);
      check("old span aligned", oldAddress.rem(4096) == 0 && oldAddress.rem(8) == 0);
      ByteArray grown = ByteArrayOps.resize(ba, 128);
      check("fresh grow is a fresh wrapper", grown != ba);
      check("fresh grow size", grown.length() == 128 && grown.capacity() >= 128);
      check("fresh grow stays pinned", ByteArrayOps.isPinned(grown) == 1);
      Addr grownAddress = ByteArrayOps.mutableByteArrayContents(grown);
      // Contract: newAlignedPinnedByteArray# promises alignment of the
      // ORIGINAL allocation only (asserted at creation above).
      // Requested-alignment preservation across resize is NOT promised, so
      // only the DEFECTS D-008 minimum alignment (8-byte gate) is asserted
      // here, on the RETURNED binding only. The old binding is never read
      // after resize. Pinned-ness of the returned wrapper is a target-defined
      // RTS property, not a GHC promise.
      check("fresh grow keeps minimum alignment", grownAddress.rem(8) == 0);
      check("fresh grow preserves bytes", ByteArrayOps.indexWord8(grown, 0) == 0x51
          && ByteArrayOps.indexWord8(grown, 15) == 0x4b
          && ByteArrayOps.indexWord8(grown, 127) == 0);
      // Target-defined Java-storage lifetime assertion only (not a GHC
      // promise): the old Addr stays attached to the old span and stays
      // bounded. Asserts nothing about native post-resize alias validity.
      refuses("old Addr stays bounded", IndexOutOfBoundsException.class,
          () -> oldAddress.readInt8Off(16));
      Reference.reachabilityFence(grown);
    } finally {
      Reference.reachabilityFence(ba);
    }
  }

  private static void boundaries() {
    ByteArray empty = ByteArrayOps.newAlignedPinnedByteArray(0, 4096);
    try {
      Addr address = ByteArrayOps.mutableByteArrayContents(empty);
      check("zero-length aligned", address.rem(4096) == 0);
      refuses("zero span read", IndexOutOfBoundsException.class,
          () -> address.readInt8Off(0));
      refuses("zero span write", IndexOutOfBoundsException.class,
          () -> address.writeInt8Off(0, (byte) 1));
      // Zero-length copy on an empty array is a no-op, not a refusal.
      ByteArrayOps.copy(empty, 0, empty, 0, 0);
      check("zero copy no-op", empty.length() == 0);
    } finally {
      Reference.reachabilityFence(empty);
    }
    // Outside the primop input precondition: the selected target safety
    // contract refuses non-positive and non-power-of-two alignments.
    for (long alignment : new long[] {0, 3, 12}) {
      refuses("invalid alignment " + alignment, IllegalArgumentException.class,
          () -> ByteArrayOps.newAlignedPinnedByteArray(1, alignment));
    }
  }

  public static void main(String[] args) {
    overlapPinned();
    for (long alignment : new long[] {64, 4096}) {
      frozenAliasOverlap(alignment);
    }
    withinCapacityGrow();
    freshOverCapacityGrow();
    boundaries();
    System.out.println(
        "ok pinned-bytearray-lifecycle (" + checks + " checks, " + refusals + " refusals)");
  }
}
