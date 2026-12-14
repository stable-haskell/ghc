// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Goal 0037 stable314 T4442 triad: genuine ByteArray# StablePtr writes
 * store the carrier's exact {@code ptr.id} bytes AND publish the
 * identical checked lifted carrier (element + Word8As writers,
 * unaligned offsets 0..16, pinned and unpinned).
 *
 * <p>Regression: upstream {@code primops/should_run/T4442.hs} fills a
 * 24-byte array with {@code 0x34}, writes a StablePtr# at offsets
 * 0..16, and reads plain Word8 bytes back (mutable and frozen);
 * before this slice the genuine write registered the carrier but
 * stored no payload bytes in the pure profile, so the byte pattern
 * stayed filler. Positive (+): id bytes amid untouched filler,
 * identical-carrier loads mutable and frozen, exact-offset
 * replacement, inert round trips and inert de-registration preserved.
 * Adversarial (-): fake byte copies of a live id never resolve (no raw
 * id authority), and frozen/span/partial-overlap/F-A2/read-only/
 * closed/impostor refusals mutate no bytes.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.Stable314Check}.
 */
public final class Stable314Check {
  private Stable314Check() {}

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

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got "
              + failure,
          failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static ByteArray filled(int size, byte value, boolean pinned) {
    ByteArray ba = new ByteArray(size, pinned);
    ba.setRange(0, size, value);
    return ba;
  }

  /** T4442 filler: every byte outside {@code [off, off+8)} stays 0x34. */
  private static boolean fillerOutside(ByteArray ba, int off) {
    for (int i = 0; i < 24; i++) {
      if ((i < off || i >= off + 8) && ba.readInt8(i) != (byte) 0x34) {
        return false;
      }
    }
    return true;
  }

  /** T4442 expected cell bytes: little-endian {@code ptr.id} (the upstream layout). */
  private static boolean cellBytesLE(ByteArray ba, int off, long id) {
    for (int k = 0; k < 8; k++) {
      if (ba.readInt8(off + k) != (byte) (id >>> (k << 3))) {
        return false;
      }
    }
    return true;
  }

  /** Exact T4442 regression: 0x34 filler, offsets 0..16, mutable + frozen byte reads. */
  private static void regressionT4442() {
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr("t4442-payload");
    try {
      for (int off = 0; off <= 16; off++) {
        ByteArray arr = filled(24, (byte) 0x34, false);
        StablePtrCells.writeWord8ArrayAsStablePtr(arr, off, ptr);
        check("regression-t4442-offset-" + off + "-ptr-id-bytes",
            arr.readInt64(off) == ptr.id && cellBytesLE(arr, off, ptr.id)
                && fillerOutside(arr, off));
        check("regression-t4442-offset-" + off + "-mutable-read-identical",
            StablePtrCells.readWord8ArrayAsStablePtr(arr, off) == ptr);
        ByteArray frozen = arr.freeze();
        check("regression-t4442-offset-" + off + "-frozen-index-identical",
            StablePtrCells.indexWord8ArrayAsStablePtr(frozen, off) == ptr);
        check("regression-t4442-offset-" + off + "-frozen-bytes",
            frozen.readInt64(off) == ptr.id && cellBytesLE(frozen, off, ptr.id)
                && fillerOutside(frozen, off));
      }
    } finally {
      StableTable.RUNTIME.free(ptr.id);
    }
  }

  /** Positive: element writer pinned/unpinned/owner-backed; replacement; inert preserved. */
  private static void positiveGenuineWrites() {
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr("element-payload");
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("replacement-payload");
    try {
      ByteArray unpinned = filled(24, (byte) 0x34, false);
      StablePtrCells.writeStablePtrArray(unpinned, 2, ptr);
      check("positive-element-unpinned-bytes-and-identity",
          unpinned.readInt64(16) == ptr.id
              && StablePtrCells.readStablePtrArray(unpinned, 2) == ptr);

      ByteArray pinnedBirth = filled(24, (byte) 0x34, true);
      StablePtrCells.writeStablePtrArray(pinnedBirth, 1, ptr);
      check("positive-element-pinned-at-birth-bytes-and-identity",
          pinnedBirth.readInt64(8) == ptr.id
              && StablePtrCells.readStablePtrArray(pinnedBirth, 1) == ptr);

      ByteArray ownerBacked = filled(24, (byte) 0x34, true);
      NativeSegment owner = (NativeSegment) ownerBacked.mutableContents().owner;
      StablePtrCells.writeWord8ArrayAsStablePtr(ownerBacked, 3, ptr);
      check("positive-word8as-owner-backed-bytes",
          ownerBacked.readInt64(3) == ptr.id && owner.getLong(3) == ptr.id
              && StablePtrCells.readWord8ArrayAsStablePtr(ownerBacked, 3) == ptr);

      // Exact-offset genuine replacement updates bytes and identity together.
      StablePtrCells.writeWord8ArrayAsStablePtr(ownerBacked, 3, other);
      check("positive-exact-replacement-bytes-and-identity",
          ownerBacked.readInt64(3) == other.id && owner.getLong(3) == other.id
              && StablePtrCells.readWord8ArrayAsStablePtr(ownerBacked, 3) == other);

      // Inert round trip preserved: arbitrary bits move without registering.
      ByteArray src = new ByteArray(16);
      src.writeInt64(0, 0x0123456789abcdefL);
      Object inert = StablePtrCells.readStablePtrArray(src, 0);
      ByteArray dst = filled(24, (byte) 0x34, false);
      StablePtrCells.writeStablePtrArray(dst, 1, inert);
      check("positive-inert-bits-preserved", dst.readInt64(8) == 0x0123456789abcdefL);

      // Inert exact-offset store de-registers the genuine cell, bytes = inert bits.
      StablePtrCells.writeStablePtrArray(dst, 1, ptr);
      check("positive-genuine-over-inert-registered",
          dst.readInt64(8) == ptr.id && StablePtrCells.readStablePtrArray(dst, 1) == ptr);
      StablePtrCells.writeStablePtrArray(dst, 1, inert);
      Object deregistered = StablePtrCells.readStablePtrArray(dst, 1);
      check("positive-inert-deregisters-exact-offset",
          deregistered != ptr && dst.readInt64(8) == 0x0123456789abcdefL);
      expectMsg("positive-inert-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(deregistered));
    } finally {
      StableTable.RUNTIME.free(ptr.id);
      StableTable.RUNTIME.free(other.id);
    }
  }

  /** Positive/negative boundary: fake byte copies of a live id never resolve. */
  private static void fakeByteCopyNeverResolves() {
    Object payload = new Object();
    StableTable.StablePtr live = StableTable.RUNTIME.mkPtr(payload);
    try {
      ByteArray genuine = filled(24, (byte) 0x34, false);
      StablePtrCells.writeStablePtrArray(genuine, 0, live);
      check("positive-fake-source-genuine-bytes", genuine.readInt64(0) == live.id);

      // Plain scalar byte copy of the live id, no registration anywhere.
      ByteArray fake = filled(24, (byte) 0x34, false);
      fake.writeInt64(0, live.id);
      Object loaded = StablePtrCells.readStablePtrArray(fake, 0);
      check("adversarial-fake-copy-not-carrier",
          loaded != live && !(loaded instanceof StableTable.StablePtr));
      expectMsg("adversarial-fake-copy-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(loaded));
      expectMsg("adversarial-fake-copy-free-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.free(loaded));
      expectMsg("adversarial-fake-copy-equal-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.equal(loaded, live));
      check("adversarial-fake-live-carrier-unaffected",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);

      // Same fake bits at an unaligned offset on a pinned array stay inert too.
      ByteArray fakeAt = filled(24, (byte) 0x34, true);
      fakeAt.writeInt64(5, live.id);
      Object loadedAt = StablePtrCells.readWord8ArrayAsStablePtr(fakeAt, 5);
      check("adversarial-fake-copy-unaligned-not-carrier", loadedAt != live);
      expectMsg("adversarial-fake-copy-unaligned-deref-refused", IllegalStateException.class,
          "non-StablePtr carrier", () -> StablePtrOps.deRef(loadedAt));
      check("adversarial-fake-live-still-live",
          StableTable.RUNTIME.contains(live) && StablePtrOps.deRef(live) == payload);
    } finally {
      StableTable.RUNTIME.free(live.id);
    }
  }

  /** Adversarial: every refusal fires before any byte mutation. */
  private static void adversarialRefusals() {
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr("adversarial-payload");
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("adversarial-other");
    try {
      // Frozen carrier refuses genuine writes; frozen bytes unchanged.
      ByteArray frozen = filled(24, (byte) 0x34, false).freeze();
      expectMsg("adversarial-frozen-write-refused", IllegalStateException.class, "frozen",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(frozen, 0, ptr));
      check("adversarial-frozen-bytes-unchanged", frozen.readInt64(0) == 0x3434343434343434L);

      // Logical span refuses before storage is touched.
      ByteArray mut = filled(24, (byte) 0x34, false);
      expectMsg("adversarial-span-write-refused", IndexOutOfBoundsException.class, "span",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(mut, 17, ptr));
      expectMsg("adversarial-span-element-refused", IndexOutOfBoundsException.class, "span",
          () -> StablePtrCells.writeStablePtrArray(mut, 3, ptr));
      check("adversarial-span-bytes-unchanged", mut.readInt64(16) == 0x3434343434343434L);

      // Null and impostor values refuse strict carrier validation, bytes unchanged.
      expectMsg("adversarial-null-value-refused", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeStablePtrArray(mut, 0, null));
      expectMsg("adversarial-impostor-refused", IllegalStateException.class,
          "non-StablePtr carrier",
          () -> StablePtrCells.writeStablePtrArray(mut, 0, "not-a-carrier"));
      check("adversarial-impostor-bytes-unchanged", mut.readInt64(0) == 0x3434343434343434L);

      // Partial overlap refuses; the registered cell keeps bytes and identity.
      ByteArray pinned = filled(32, (byte) 0x34, true);
      StablePtrCells.writeStablePtrArray(pinned, 1, ptr);
      expectMsg("adversarial-partial-overlap-refused", IllegalStateException.class,
          "partially overlaps",
          () -> StablePtrCells.writeWord8ArrayAsStablePtr(pinned, 9, other));
      check("adversarial-partial-overlap-no-mutation",
          pinned.readInt64(8) == ptr.id
              && StablePtrCells.readStablePtrArray(pinned, 1) == ptr);

      // F-A2 overlap refuses cross-kind; F-A2 bytes unchanged.
      try (NativeSegment target = new NativeSegment(8)) {
        ByteArray fa2Carrier = filled(24, (byte) 0x34, true);
        NativeSegment fa2Owner = (NativeSegment) fa2Carrier.mutableContents().owner;
        fa2Owner.setLong(0, target.baseAddress());
        Addr.installPointerCells(fa2Owner,
            Map.of(0L, new Addr.PointerTarget(target, 0)));
        expectMsg("adversarial-fa2-overlap-refused", IllegalStateException.class,
            "overlaps an F-A2 pointer cell",
            () -> StablePtrCells.writeStablePtrArray(fa2Carrier, 0, ptr));
        check("adversarial-fa2-bytes-unchanged",
            fa2Owner.getLong(0) == target.baseAddress());
      }

      // Read-only OffAddr lane refuses as before (profile behavior preserved).
      NativeSegment ro = NativeSegment.readOnlyCString(new byte[32]);
      Addr roBase = ro.addr(0);
      expectMsg("adversarial-readonly-offaddr-refused", IllegalStateException.class, "read-only",
          () -> StablePtrCells.writeStablePtrOffAddr(roBase, 0, ptr));
      check("adversarial-readonly-publishes-nothing",
          ro.getLong(0) == 0L && ro.liftedCells() == null);

      // Pinned ByteArray owners are borrowed. Exercise the closed-owner
      // guard with an owning segment, and check that borrowing stays intact.
      ByteArray borrowed = filled(24, (byte) 0x34, true);
      NativeSegment borrowedOwner = (NativeSegment) borrowed.mutableContents().owner;
      expectMsg("adversarial-borrowed-close-refused", IllegalStateException.class,
          "borrowed pinned storage", borrowedOwner::close);
      StablePtrCells.writeStablePtrArray(borrowed, 0, ptr);
      check("adversarial-borrowed-still-live", StablePtrCells.readStablePtrArray(borrowed, 0) == ptr);
      NativeSegment closedOwner = new NativeSegment(24);
      Addr closedBase = closedOwner.addr(0);
      closedOwner.close();
      expectMsg("adversarial-closed-owner-refused", IllegalStateException.class,
          "closed or missing",
          () -> StablePtrCells.writeStablePtrOffAddr(closedBase, 0, ptr));

      // Stale-after-free loads still refuse with op + id + offset context.
      ByteArray staleCarrier = filled(24, (byte) 0x34, false);
      StablePtrCells.writeStablePtrArray(staleCarrier, 1, other);
      StableTable.RUNTIME.free(other.id);
      expectMsg("adversarial-stale-refused", IllegalStateException.class, "stale StablePtr",
          () -> StablePtrCells.readStablePtrArray(staleCarrier, 1));
    } finally {
      StableTable.RUNTIME.free(ptr.id);
      if (StableTable.RUNTIME.contains(other)) {
        StableTable.RUNTIME.free(other.id);
      }
    }
  }

  public static void main(String[] args) throws Exception {
    regressionT4442();
    positiveGenuineWrites();
    fakeByteCopyNeverResolves();
    adversarialRefusals();
    System.out.println("Stable314Check PASS " + checks);
  }
}
