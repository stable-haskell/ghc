// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.nio.ByteBuffer;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.AtomicReferenceArray;

/**
 * Mutable pinned contents bridge checks (Goal 0024). Post-resize/unpin reads
 * below record target-defined detached-storage safety, not native-GHC parity.
 * The bounded two-reader case checks first materialization only; payload races,
 * general JMM behavior, alignment and semantic weak-key liveness are not tested.
 */
public final class ContentsCheck {
  private ContentsCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    System.out.println("ok contents: " + name);
  }

  private static void refuses(String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      check(name, type.isInstance(e));
      return;
    }
    throw new AssertionError(name + ": accepted");
  }

  private static NativeSegment owner(Addr address) {
    check("native owner", address.profile == Addr.Profile.NATIVE && address.owner instanceof NativeSegment);
    return (NativeSegment) address.owner;
  }

  private static void aliasAndIdentity() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    array.writeInt8(0, (byte) 0x12);
    Addr first = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment storage = owner(first);
    check("native storage and span", storage.segment().isNative() && storage.byteSize() == 8);
    check("pre-materialization bytes", first.readInt8Off(0) == (byte) 0x12);
    array.writeInt8(1, (byte) 0x34);
    check("guest write aliases address", first.readInt8Off(1) == (byte) 0x34);
    first.writeInt8Off(0, (byte) 0x56);
    check("address write aliases guest", array.readInt8(0) == (byte) 0x56);
    Addr second = ByteArrayOps.mutableByteArrayContents(array);
    check("repeated owner identity", second.owner == first.owner);
    check("repeated pointer arithmetic", second.eq(first) && second.minus(first) == 0 && second.plus(3).minus(first) == 3);
    ByteBuffer view = array.pin();
    view.put(5, (byte) 0x67);
    check("pin duplicate shares storage", second.readInt8Off(5) == (byte) 0x67);
    check("duplicate does not replace owner", ByteArrayOps.mutableByteArrayContents(array).owner == storage);
    ByteArray frozen = array.freeze();
    ByteArray mutableAlias = frozen.thaw();
    Addr alias = ByteArrayOps.mutableByteArrayContents(mutableAlias);
    check("shared mutable alias owner", alias.owner == first.owner);
    alias.writeInt8Off(2, (byte) 0x78);
    check("shared pin bytes", array.readInt8(2) == (byte) 0x78 && frozen.readInt8(2) == (byte) 0x78);
    array.migrateFromPin();
    check("migration copies bytes back", array.payload()[2] == (byte) 0x78);
    check("migration retains owner", ByteArrayOps.mutableByteArrayContents(array).owner == storage);
    first.writeInt8Off(2, (byte) 0x79);
    check("migration retains active alias", mutableAlias.readInt8(2) == (byte) 0x79);
  }

  private static void refusals() {
    refuses("wrong type", IllegalArgumentException.class, () -> ByteArrayOps.mutableByteArrayContents(new Object()));
    refuses("null type", IllegalArgumentException.class, () -> ByteArrayOps.mutableByteArrayContents(null));
    ByteArray unpinned = ByteArrayOps.newByteArray(4);
    unpinned.writeInt8(0, (byte) 23);
    refuses("unpinned", IllegalStateException.class, () -> ByteArrayOps.mutableByteArrayContents(unpinned));
    check("unpinned refusal leaves state", !unpinned.isPinned() && unpinned.readInt8(0) == 23 && unpinned.payload()[0] == 23);
    ByteArray declared = ByteArrayOps.newPinnedByteArray(4);
    declared.writeInt8(0, (byte) 24);
    ByteArray frozen = declared.freeze();
    refuses("frozen declared pinned", IllegalStateException.class, () -> ByteArrayOps.mutableByteArrayContents(frozen));
    check("frozen refusal leaves heap storage", declared.isPinned() && declared.payload()[0] == 24 && frozen.readInt8(0) == 24);
    // A later mutable extraction still installs the shared active view.
    Addr mutable = ByteArrayOps.mutableByteArrayContents(declared);
    mutable.writeInt8Off(0, (byte) 25);
    check("frozen alias observes later materialization", frozen.readInt8(0) == 25);
    ByteArray frozenUnpinned = unpinned.freeze();
    refuses("frozen unpinned", IllegalStateException.class, () -> ByteArrayOps.mutableByteArrayContents(frozenUnpinned));
    check("frozen refusal does not pin aliases", !unpinned.isPinned() && !frozenUnpinned.isPinned());
  }

  private static void zeroAndBounds() {
    ByteArray empty = ByteArrayOps.newPinnedByteArray(0);
    Addr zero = ByteArrayOps.mutableByteArrayContents(empty);
    check("zero native span", owner(zero).byteSize() == 0);
    check("zero repeated identity", ByteArrayOps.mutableByteArrayContents(empty).owner == zero.owner);
    refuses("zero read", IndexOutOfBoundsException.class, () -> zero.readInt8Off(0));
    refuses("zero write", IndexOutOfBoundsException.class, () -> zero.writeInt8Off(0, (byte) 1));
    Addr four = ByteArrayOps.mutableByteArrayContents(ByteArrayOps.newPinnedByteArray(4));
    four.writeInt8Off(3, (byte) 41);
    check("last storage byte", four.readInt8Off(3) == 41);
    refuses("negative offset", IndexOutOfBoundsException.class, () -> four.readInt8Off(-1));
    refuses("one past storage", IndexOutOfBoundsException.class, () -> four.readInt8Off(4));
    refuses("huge offset", IndexOutOfBoundsException.class, () -> four.readInt8Off(Long.MAX_VALUE));
  }

  private static void shrinkAndReuse() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    array.setRange(0, 8, (byte) 9);
    Addr old = ByteArrayOps.mutableByteArrayContents(array);
    array.shrink(4);
    Addr shrunk = ByteArrayOps.mutableByteArrayContents(array);
    check("logical shrink retains allocation", array.length() == 4 && shrunk.owner == old.owner && owner(shrunk).byteSize() == 8);
    check("physical tail zeroed", old.readInt8Off(4) == 0);
    refuses("guest logical bound remains", IndexOutOfBoundsException.class, () -> array.readInt8(4));
    check("grow reuses array", array.resize(6) == array);
    Addr grown = ByteArrayOps.mutableByteArrayContents(array);
    check("limit change retains owner", grown.owner == old.owner && owner(grown).byteSize() == 8);
    grown.writeInt8Off(5, (byte) 52);
    check("grown guest byte aliases", array.readInt8(5) == 52);
  }

  private static void replacement() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    array.writeInt8(0, (byte) 61);
    array.shrink(4);
    Addr old = ByteArrayOps.mutableByteArrayContents(array);
    long oldBase = owner(old).baseAddress();
    check("span uses direct allocation", owner(old).byteSize() == 4 && array.capacity() == 8);
    check("replacement keeps wrapper", array.resize(8) == array);
    Addr current = ByteArrayOps.mutableByteArrayContents(array);
    check("replacement gets new owner", current.owner != old.owner && owner(current).byteSize() == 8);
    check("replacement copies prefix", current.readInt8Off(0) == 61);
    old.writeInt8Off(0, (byte) 62);
    check("old address remains detached", old.readInt8Off(0) == 62 && array.readInt8(0) == 61);
    current.writeInt8Off(6, (byte) 63);
    check("new address aliases grown wrapper", array.readInt8(6) == 63);
    check("old address never retargets", owner(old).baseAddress() == oldBase && !owner(old).isClosed());
    refuses("old span does not grow", IndexOutOfBoundsException.class, () -> old.readInt8Off(6));
    ByteArray larger = array.resize(12);
    Addr largerAddress = ByteArrayOps.mutableByteArrayContents(larger);
    check("out-of-capacity returns new wrapper", larger != array && largerAddress.owner != current.owner);
    check("new wrapper copies current bytes", larger.readInt8(6) == 63);
    current.writeInt8Off(6, (byte) 64);
    check("old wrapper storage retained separately", array.readInt8(6) == 64 && larger.readInt8(6) == 63);
  }

  private static void unpinAndClose() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(4);
    Addr old = ByteArrayOps.mutableByteArrayContents(array);
    NativeSegment borrowed = owner(old);
    old.writeInt8Off(0, (byte) 71);
    refuses("borrowed close", IllegalStateException.class, borrowed::close);
    refuses("borrowed repeat close", IllegalStateException.class, borrowed::close);
    check("borrowed close does not revoke", !borrowed.isClosed() && old.readInt8Off(0) == 71);
    check("borrowed close retains cache", ByteArrayOps.mutableByteArrayContents(array).owner == borrowed);
    array.unpin();
    check("unpin copies back", !array.isPinned() && array.readInt8(0) == 71 && array.payload()[0] == 71);
    old.writeInt8Off(0, (byte) 72);
    check("unpin old pointer divergence", old.readInt8Off(0) == 72 && array.readInt8(0) == 71);
    refuses("unpin extraction refused", IllegalStateException.class, () -> ByteArrayOps.mutableByteArrayContents(array));
    array.pin();
    Addr repinned = ByteArrayOps.mutableByteArrayContents(array);
    check("repin installs separate storage", repinned.owner != borrowed && repinned.readInt8Off(0) == 71);
    repinned.writeInt8Off(0, (byte) 73);
    check("repin leaves old address detached", array.readInt8(0) == 73 && old.readInt8Off(0) == 72);
    NativeSegment owned = new NativeSegment(4);
    Addr ownedAddress = owned.addr(0);
    MemorySegment raw = owned.segment();
    owned.close();
    owned.close();
    check("owning close preserved", owned.isClosed());
    refuses("owning address use after close", IllegalStateException.class, () -> ownedAddress.readInt8Off(0));
    refuses("owning raw segment use after close", IllegalStateException.class, () -> raw.get(ValueLayout.JAVA_BYTE, 0));
  }

  private static void concurrentFirstExtraction() throws Exception {
    ByteArray first = ByteArrayOps.newPinnedByteArray(8);
    first.writeInt8(0, (byte) 81);
    ByteArray second = first.freeze().thaw();
    CyclicBarrier start = new CyclicBarrier(3);
    AtomicReferenceArray<Addr> results = new AtomicReferenceArray<>(2);
    AtomicReference<Throwable> failure = new AtomicReference<>();
    Thread[] readers = new Thread[2];
    ByteArray[] aliases = {first, second};
    for (int i = 0; i < readers.length; i++) {
      final int at = i;
      readers[i] = new Thread(() -> {
        try {
          start.await(5, TimeUnit.SECONDS);
          results.set(at, ByteArrayOps.mutableByteArrayContents(aliases[at]));
        } catch (Throwable e) {
          failure.compareAndSet(null, e);
        }
      }, "contents-first-reader-" + i);
      readers[i].setDaemon(true);
      readers[i].start();
    }
    start.await(5, TimeUnit.SECONDS);
    for (Thread reader : readers) {
      reader.join(5_000);
      check("reader joined", !reader.isAlive());
    }
    if (failure.get() != null) {
      throw new AssertionError("first extraction failed", failure.get());
    }
    Addr left = results.get(0);
    Addr right = results.get(1);
    check("two-reader canonical owner", left != null && right != null && left.owner == right.owner);
    check("two-reader initial bytes", left.readInt8Off(0) == 81 && right.readInt8Off(0) == 81);
    first.writeInt8(1, (byte) 82);
    check("post-join guest to both addresses", left.readInt8Off(1) == 82 && right.readInt8Off(1) == 82);
    right.writeInt8Off(2, (byte) 83);
    check("post-join address to both guests", first.readInt8(2) == 83 && second.readInt8(2) == 83);
  }

  private static void nativeIntStore() {
    ByteArray array = ByteArrayOps.newPinnedByteArray(8);
    array.writeInt8(0, (byte) 0x55);
    array.writeInt8(5, (byte) 0x66);
    NativeSegment storage = owner(ByteArrayOps.mutableByteArrayContents(array));
    storage.setInt(1, 0x810203ff);
    check("unaligned int store aliases guest", storage.getInt(1) == 0x810203ff && array.readInt32(1) == 0x810203ff);
    check("int store little endian bytes", array.readInt8(1) == (byte) 0xff && array.readInt8(2) == 3
        && array.readInt8(3) == 2 && array.readInt8(4) == (byte) 0x81);
    check("int store keeps neighbors", array.readInt8(0) == 0x55 && array.readInt8(5) == 0x66);
  }

  public static void main(String[] args) throws Exception {
    aliasAndIdentity();
    refusals();
    zeroAndBounds();
    shrinkAndReuse();
    replacement();
    unpinAndClose();
    concurrentFirstExtraction();
    nativeIntStore();
    System.out.println("contents bridge checks passed");
  }
}
