// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Upstream {@code UnalignedAddrPrimOps} {@code StablePtr#} section over
 * {@code mutableByteArrayContents#} (pinned ByteArray storage addressed
 * through the {@code OffAddrAsStablePtr#} lanes).
 *
 * <p>Regression: genuine {@code writeWord8OffAddrAsStablePtr#} at byte
 * offsets 0..16 over a 0x34-filled 24-byte array left every byte
 * untouched (34 byte mismatches in the pixel log: expected the 8
 * little-endian {@code ptr.id} bytes, got 0x34 filler), because the
 * pure-profile OffAddr lane stored no payload bytes while the genuine
 * ByteArray carrier lane already stored {@code ptr.id} (T4442).
 * Positive: ByteArray-backed guest-only OffAddr writes (Word8As at any
 * offset and indexed element form, including a nonzero/unaligned base)
 * store exactly the {@code ptr.id} bytes amid untouched filler and load
 * back the identical carrier, before and after freezing; exact-offset
 * replacement updates bytes and identity together. Negative: generic
 * native owners and C-touched ByteArray-backed owners keep
 * bytes-untouched writes (registration only); bulk installs store no
 * bytes; partial-overlap, F-A2-overlap, span, null/impostor, read-only,
 * pure/static and stale-after-free refusals mutate no bytes and publish
 * nothing; a plain scalar copy of a live id with no registration never
 * resolves to that carrier (raw bits are never authority).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.UnalignedStablePtrOffAddrCheck}.
 */
public final class UnalignedStablePtrOffAddrCheck {
  private UnalignedStablePtrOffAddrCheck() {}

  private static int checks;
  private static final long FILLER_WORD = 0x3434343434343434L;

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
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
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
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure,
          failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  private static ByteArray filled24() {
    ByteArray arr = new ByteArray(24, true);
    arr.setRange(0, 24, (byte) 0x34);
    return arr;
  }

  /** Exactly the 8 little-endian bytes of {@code id} at {@code at}. */
  private static boolean cellLe(ByteArray ba, int at, long id) {
    for (int i = 0; i < 8; i++) {
      if (ba.readInt8(at + i) != (byte) (id >>> (8 * i))) {
        return false;
      }
    }
    return true;
  }

  /** Every byte outside {@code [lo, hi)} equals the 0x34 filler. */
  private static boolean fillerOutside(ByteArray ba, int lo, int hi) {
    for (int i = 0; i < ba.length(); i++) {
      if ((i < lo || i >= hi) && ba.readInt8(i) != (byte) 0x34) {
        return false;
      }
    }
    return true;
  }

  /** Bytes through a contents Addr (the upstream bytesViaAddrAfterWrite view). */
  private static boolean bytesViaAddrLe(Addr base, int at, long id, int len) {
    for (int i = 0; i < len; i++) {
      byte want = (i >= at && i < at + 8) ? (byte) (id >>> (8 * (i - at))) : (byte) 0x34;
      if (base.readInt8Off(i) != want) {
        return false;
      }
    }
    return true;
  }

  private static void freeIfLive(StableTable.StablePtr ptr) {
    if (StableTable.RUNTIME.contains(ptr)) {
      StableTable.RUNTIME.free(ptr.id);
    }
  }

  /** Exact upstream shape: fresh 24-byte pinned array per offset 0..16. */
  private static void regression(StableTable.StablePtr ptr) {
    for (int off = 0; off <= 16; off++) {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, off, ptr);
      check("regression-off" + off + "-bytes-indexed",
          cellLe(arr, off, ptr.id) && fillerOutside(arr, off, off + 8));
      check("regression-off" + off + "-identity-mutable",
          StablePtrCells.readWord8ArrayAsStablePtr(arr, off) == ptr
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, off) == ptr
              && StablePtrCells.indexWord8OffAddrAsStablePtr(base, off) == ptr);
      ByteArray frozen = arr.freeze();
      Addr frozenBase = frozen.immutableContents();
      check("regression-off" + off + "-bytes-via-addr",
          bytesViaAddrLe(frozenBase, off, ptr.id, 24));
      check("regression-off" + off + "-identity-frozen",
          StablePtrCells.indexWord8OffAddrAsStablePtr(frozenBase, off) == ptr
              && StablePtrCells.indexWord8ArrayAsStablePtr(frozen, off) == ptr);
      int frozenOffset = off;
      expectMsg("negative-off" + off + "-mutable-read-frozen", IllegalStateException.class,
          "frozen ByteArray",
          () -> StablePtrCells.readWord8ArrayAsStablePtr(frozen, frozenOffset));
    }
    // The exact first pixel-log mismatch: offset 0, bytes [3,0,0,0,0,0,0,0].
    ByteArray first = filled24();
    Addr firstBase = first.mutableContents();
    StablePtrCells.writeWord8OffAddrAsStablePtr(firstBase, 0, ptr);
    check("regression-first-offset0",
        first.readInt64(0) == ptr.id && cellLe(first, 0, ptr.id));
  }

  private static void positive(StableTable.StablePtr ptr, StableTable.StablePtr other) {
    // Indexed element form over the same ByteArray-backed storage.
    for (int idx = 0; idx <= 2; idx++) {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      StablePtrCells.writeStablePtrOffAddr(base, idx, ptr);
      int at = idx * 8;
      check("positive-indexed-" + idx,
          cellLe(arr, at, ptr.id) && fillerOutside(arr, at, at + 8)
              && StablePtrCells.readStablePtrOffAddr(base, idx) == ptr
              && StablePtrCells.indexStablePtrOffAddr(base, idx) == ptr);
    }
    // Nonzero base + negative in-span index lands at byte 8.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents().plus(16);
      StablePtrCells.writeStablePtrOffAddr(base, -1, ptr);
      check("positive-nonzero-negative-index",
          cellLe(arr, 8, ptr.id) && fillerOutside(arr, 8, 16)
              && StablePtrCells.readStablePtrOffAddr(arr.mutableContents(), 1) == ptr);
    }
    // Unaligned indexed form: base token 1 + index 1 names byte 9.
    {
      ByteArray arr = filled24();
      NativeSegment owner = (NativeSegment) arr.mutableContents().owner;
      StablePtrCells.writeStablePtrOffAddr(owner.addr(1), 1, ptr);
      check("positive-unaligned-indexed",
          cellLe(arr, 9, ptr.id) && fillerOutside(arr, 9, 17)
              && StablePtrCells.readWord8OffAddrAsStablePtr(owner.addr(0), 9) == ptr);
    }
    // Exact-offset replacement updates bytes and identity together.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 3, ptr);
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 3, other);
      check("positive-exact-replacement",
          cellLe(arr, 3, other.id) && fillerOutside(arr, 3, 11)
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, 3) == other);
    }
  }

  private static void negative(StableTable.StablePtr ptr, StableTable.StablePtr other) {
    // Generic native owner: registration only, payload bytes untouched.
    try (NativeSegment seg = new NativeSegment(24)) {
      seg.fill(0, 24, (byte) 0x34);
      Addr base = seg.addr(0);
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 5, ptr);
      StablePtrCells.writeStablePtrOffAddr(base, 2, ptr);
      check("negative-generic-native-bytes-untouched",
          seg.getLong(5) == FILLER_WORD && seg.getLong(16) == FILLER_WORD
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, 5) == ptr
              && StablePtrCells.readStablePtrOffAddr(base, 2) == ptr);
    }
    // C-touched ByteArray-backed owner: still bytes-untouched.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      NativeSegment owner = (NativeSegment) base.owner;
      owner.markNativeTouched();
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, ptr);
      check("negative-touched-bytes-untouched",
          owner.getLong(0) == FILLER_WORD
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, 0) == ptr);
    }
    // Bulk install over ByteArray-backed storage stores no bytes (unchanged).
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      NativeSegment owner = (NativeSegment) base.owner;
      StablePtrCells.installStablePtrCells(owner, Map.of(8L, (Object) ptr));
      check("negative-bulk-install-bytes-untouched",
          owner.getLong(8) == FILLER_WORD
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, 8) == ptr);
    }
    // Partial overlap refuses; original bytes and identity stay.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, ptr);
      expectMsg("negative-partial-overlap", IllegalStateException.class, "partially overlaps",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 4, other));
      check("negative-partial-overlap-keeps",
          cellLe(arr, 0, ptr.id) && fillerOutside(arr, 0, 8)
              && StablePtrCells.readWord8OffAddrAsStablePtr(base, 0) == ptr);
    }
    // F-A2 overlap (exact and partial) refuses; F-A2 bytes unchanged.
    try (NativeSegment target = new NativeSegment(8)) {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      NativeSegment owner = (NativeSegment) base.owner;
      owner.setLong(8, target.baseAddress());
      Addr.installPointerCells(owner, Map.of(8L, new Addr.PointerTarget(target, 0)));
      expectMsg("negative-fa2-exact", IllegalStateException.class, "overlaps an F-A2 pointer cell",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 1, ptr));
      expectMsg("negative-fa2-partial", IllegalStateException.class,
          "overlaps an F-A2 pointer cell",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 9, ptr));
      check("negative-fa2-bytes-unchanged", owner.getLong(8) == target.baseAddress());
    }
    // Span refusals mutate no bytes.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      expectMsg("negative-span-at", IndexOutOfBoundsException.class, "out of span",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 17, ptr));
      expectMsg("negative-span-index", IndexOutOfBoundsException.class, "out of span",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 3, ptr));
      check("negative-span-bytes-unchanged", fillerOutside(arr, 0, 0));
    }
    // Null and impostor values refuse before any byte is stored.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      expectMsg("negative-null-value", IllegalStateException.class, "null carrier",
          () -> StablePtrCells.writeWord8OffAddrAsStablePtr(base, 0, null));
      expectMsg("negative-impostor-value", IllegalStateException.class, "non-StablePtr carrier",
          () -> StablePtrCells.writeStablePtrOffAddr(base, 0, "sp"));
      check("negative-null-impostor-bytes-unchanged", fillerOutside(arr, 0, 0));
    }
    // Wrong-profile bases refuse (pure and static), as before.
    expectMsg("negative-pure-base", IllegalStateException.class, "wrong-profile",
        () -> StablePtrCells.writeWord8OffAddrAsStablePtr(Addr.pure(0L), 0, ptr));
    expectMsg("negative-static-base", IllegalStateException.class, "static Addr",
        () -> StablePtrCells.writeStablePtrOffAddr(Addr.staticBytes(new byte[24]), 0, ptr));
    // Read-only generic owner refuses and publishes nothing.
    {
      NativeSegment ro = NativeSegment.readOnlyCString(new byte[32]);
      expectMsg("negative-readonly", IllegalStateException.class, "read-only",
          () -> StablePtrCells.writeStablePtrOffAddr(ro.addr(0), 0, ptr));
      check("negative-readonly-publishes-nothing", ro.getLong(0) == 0L && ro.liftedCells() == null);
    }
    // A plain scalar copy of a live id, with no registration, never
    // resolves to that carrier on either lane: raw bits are not authority.
    {
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      NativeSegment owner = (NativeSegment) base.owner;
      owner.setLong(0, ptr.id);
      expectMsg("negative-fake-copy-offaddr", IllegalStateException.class,
          "unregistered lifted cell",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 0));
      Object inert = StablePtrCells.readWord8ArrayAsStablePtr(arr, 0);
      check("negative-fake-copy-bytearray-inert",
          inert != ptr && !(inert instanceof StableTable.StablePtr));
    }
    // Stale-after-free: load refuses with stale context; stored bytes stay.
    {
      StableTable.StablePtr stale = StableTable.RUNTIME.mkPtr("unaligned-stale");
      ByteArray arr = filled24();
      Addr base = arr.mutableContents();
      StablePtrCells.writeWord8OffAddrAsStablePtr(base, 8, stale);
      check("negative-stale-setup", cellLe(arr, 8, stale.id));
      StableTable.RUNTIME.free(stale.id);
      expectMsg("negative-stale-load", IllegalStateException.class, "stale StablePtr",
          () -> StablePtrCells.readWord8OffAddrAsStablePtr(base, 8));
      check("negative-stale-bytes-stay", cellLe(arr, 8, stale.id) && fillerOutside(arr, 8, 16));
    }
    expect("negative-overflow", IndexOutOfBoundsException.class,
        () -> StablePtrCells.writeWord8OffAddrAsStablePtr(filled24().mutableContents(),
            Long.MAX_VALUE, ptr));
  }

  public static void main(String[] args) {
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr("unaligned-stable-ptr");
    StableTable.StablePtr other = StableTable.RUNTIME.mkPtr("unaligned-stable-other");
    try {
      regression(ptr);
      positive(ptr, other);
      negative(ptr, other);
    } finally {
      freeIfLive(ptr);
      freeIfLive(other);
    }
    System.out.println("UnalignedStablePtrOffAddrCheck: " + checks + " checks ok");
  }
}
