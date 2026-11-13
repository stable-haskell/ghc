// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.ref.Reference;
import java.nio.ByteBuffer;

/**
 * D-008 checks through existing public APIs, without inspecting alignment metadata.
 * The address oracle is the actual native MemorySegment address, not an offset.
 * Expectations derive from pinned GHC 9.14 primops.txt.pp NewAlignedPinnedByteArrayOp
 * and AllocArray.c:allocateArrBytesPinned (at least one 64-bit word alignment).
 *
 * <p>Allocation may coincidentally satisfy an ignored alignment: no guaranteed
 * parent RED is claimed for address observations. Non-power-of-two refusals are
 * selected target safety behavior outside GHC's input precondition, not a native
 * differential oracle. All Java/native/JVM runs are UNRUN in this source slice.
 *
 * <p>After the maintained RTS/test build: timeout 60 java -Xmx256m
 * --enable-native-access=ALL-UNNAMED -cp &lt;rts&gt;:&lt;rts-test&gt;
 * ghcjvm.rts.AlignedPinnedByteArrayCheck. No threads, GC assumptions, or raw pointers.
 */
public final class AlignedPinnedByteArrayCheck {
  private AlignedPinnedByteArrayCheck() {}

  private static int checks;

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
      checks++;
      return;
    }
    throw new AssertionError(name + ": accepted");
  }

  private static MemorySegment span(String name, Addr address, int bytes, long alignment) {
    check(name + " native carrier", address.profile() == Addr.Profile.NATIVE
        && address.owner instanceof NativeSegment && address.token == 0);
    NativeSegment owner = (NativeSegment) address.owner;
    MemorySegment segment = owner.segment();
    check(name + " native live exact span", segment.isNative() && segment.scope().isAlive()
        && segment.byteSize() == bytes && owner.byteSize() == bytes && !owner.isClosed());
    long effective = Math.max(8L, alignment);
    check(name + " absolute alignment=" + effective,
        Long.remainderUnsigned(segment.address(), effective) == 0);
    check(name + " remAddr agrees", address.rem(effective) == 0);
    if (bytes > 1) {
      // A shifted address is deliberately misaligned: the remainder detector
      // must not just report zero for every address from an aligned owner.
      check(name + " shifted remainder", address.plus(1).rem(effective) == 1);
    }
    return segment;
  }

  private static void allocation(long alignment) {
    ByteArray ba = ByteArrayOps.newAlignedPinnedByteArray(37, alignment);
    try {
      check("declared pinned " + alignment, ByteArrayOps.isPinned(ba) == 1
          && ByteArrayOps.isWeaklyPinned(ba) == 1);
      check("exact guest size " + alignment, ByteArrayOps.sizeof(ba) == 37 && ba.capacity() == 37);
      ByteArrayOps.writeWord8(ba, 0, 0x35);
      ByteArrayOps.writeWord8(ba, 36, 0xa7);
      Addr address = ByteArrayOps.mutableByteArrayContents(ba);
      MemorySegment segment = span("contents " + alignment, address, 37, alignment);
      check("pre-materialization bytes", segment.get(ValueLayout.JAVA_BYTE, 0) == (byte) 0x35
          && segment.get(ValueLayout.JAVA_BYTE, 36) == (byte) 0xa7);
      address.writeInt8Off(36, (byte) 0x62);
      check("Addr write reaches guest", ByteArrayOps.indexWord8(ba, 36) == 0x62);
      ByteArrayOps.writeWord8(ba, 0, 0x91);
      check("guest write reaches Addr", address.readInt8Off(0) == (byte) 0x91);
      check("canonical repeated contents", address.eq(ByteArrayOps.mutableByteArrayContents(ba)));
      ByteBuffer view = ba.pin();
      check("pin agrees with contents", view.isDirect() && view.capacity() == 37
          && view.limit() == 37 && MemorySegment.ofBuffer(view).address() == segment.address());
      refuses("no exposed padding", IndexOutOfBoundsException.class,
          () -> address.readInt8Off(37));
      NativeSegment owner = (NativeSegment) address.owner;
      refuses("borrow cannot close", IllegalStateException.class, owner::close);
      check("failed close leaves storage live", !owner.isClosed()
          && address.readInt8Off(36) == (byte) 0x62);
    } finally {
      Reference.reachabilityFence(ba);
    }
  }

  private static void aliases(long alignment) {
    ByteArray mutable = ByteArrayOps.newAlignedPinnedByteArray(17, alignment);
    ByteArray frozen = ByteArrayOps.freeze(mutable);
    ByteArray thawed = ByteArrayOps.thaw(frozen);
    try {
      // Freeze precedes the FIRST materialization, then all public aliases
      // must expose the same allocation with the requested alignment.
      Addr frozenAddress = ByteArrayOps.byteArrayContents(frozen);
      MemorySegment segment = span("frozen-first " + alignment, frozenAddress, 17, alignment);
      Addr mutableAddress = ByteArrayOps.mutableByteArrayContents(mutable);
      Addr thawedAddress = ByteArrayOps.mutableByteArrayContents(thawed);
      check("aliases share canonical address", frozenAddress.eq(mutableAddress)
          && frozenAddress.eq(thawedAddress));
      ByteArrayOps.writeWord8(thawed, 16, 0x5a);
      check("thawed write visible through frozen", ByteArrayOps.indexWord8(frozen, 16) == 0x5a
          && segment.get(ValueLayout.JAVA_BYTE, 16) == (byte) 0x5a);
      frozenAddress.writeInt8Off(0, (byte) 0x73);
      check("writable contents alias", ByteArrayOps.indexWord8(mutable, 0) == 0x73);
      refuses("frozen guest mutation", IllegalStateException.class,
          () -> ByteArrayOps.writeWord8(frozen, 0, 1));
      refuses("mutable accessor on frozen", IllegalStateException.class,
          () -> ByteArrayOps.mutableByteArrayContents(frozen));
      refuses("frozen accessor on mutable", IllegalStateException.class,
          () -> ByteArrayOps.byteArrayContents(mutable));
    } finally {
      Reference.reachabilityFence(mutable);
      Reference.reachabilityFence(frozen);
      Reference.reachabilityFence(thawed);
    }
  }

  /** Same Pin lifecycle checks are JVM behavior, not native post-resize use. */
  private static void lifecycle(long alignment) {
    ByteArray ba = ByteArrayOps.newAlignedPinnedByteArray(48, alignment);
    try {
      ByteArrayOps.writeWord8(ba, 0, 0x31);
      ByteArrayOps.shrink(ba, 9);
      ByteBuffer firstPin = ba.pin();
      check("pin-first absolute alignment", Long.remainderUnsigned(
          MemorySegment.ofBuffer(firstPin).address(), Math.max(8L, alignment)) == 0);
      Addr oldAddress = ByteArrayOps.mutableByteArrayContents(ba);
      // Selected JVM behavior retains lazy materialization: the first native
      // span is nine bytes. This is not a GHC allocation-timing assertion.
      span("shrunk materialization " + alignment, oldAddress, 9, alignment);
      ByteArray same = ByteArrayOps.resize(ba, 24);
      check("within-capacity grow reuses wrapper", same == ba && same.length() == 24
          && same.capacity() == 48);
      Addr replacement = ByteArrayOps.mutableByteArrayContents(same);
      span("replacement " + alignment, replacement, 24, alignment);
      check("growth preserves bytes and zeroed tail", ByteArrayOps.indexWord8(same, 0) == 0x31
          && ByteArrayOps.indexWord8(same, 23) == 0);
      ByteArrayOps.writeWord8(same, 23, 0x4b);
      check("grown in-span last byte", replacement.readInt8Off(23) == (byte) 0x4b);
      // Existing Java storage-only lifetime rule: an old Addr stays attached
      // to the old span. GHC forbids accessing the source after resize; this
      // assertion is NOT copied to the native Haskell fixture.
      check("replacement detaches old storage", oldAddress.owner != replacement.owner);
      span("detached old span " + alignment, oldAddress, 9, alignment);
      refuses("old span stays bounded", IndexOutOfBoundsException.class,
          () -> oldAddress.readInt8Off(9));
      same.unpin();
      check("unpin clears pin flag", !same.isPinned() && same.readInt8(23) == (byte) 0x4b);
      refuses("unpinned contents refuse", IllegalStateException.class,
          () -> ByteArrayOps.mutableByteArrayContents(same));
      ByteBuffer repinned = same.pin();
      check("repin retains alignment", Long.remainderUnsigned(
          MemorySegment.ofBuffer(repinned).address(), Math.max(8L, alignment)) == 0);
      span("repinned " + alignment, ByteArrayOps.mutableByteArrayContents(same), 24, alignment);
      ByteArray grown = ByteArrayOps.resize(same, 80);
      check("fresh grow size and content", grown.length() == 80 && grown.capacity() >= 80
          && ByteArrayOps.indexWord8(grown, 0) == 0x31
          && ByteArrayOps.indexWord8(grown, 23) == 0x4b);
      // GHC permits a fresh resize result to be unpinned; do not demand
      // requested over-alignment from the fresh result. A pinned result
      // still owes the established base-8 public storage contract.
      if (grown.isPinned()) {
        span("fresh grow base alignment", ByteArrayOps.mutableByteArrayContents(grown), 80, 8);
      } else {
        refuses("fresh unpinned contents refuse", IllegalStateException.class,
            () -> ByteArrayOps.mutableByteArrayContents(grown));
      }
      Reference.reachabilityFence(grown);
    } finally {
      Reference.reachabilityFence(ba);
    }
  }

  private static void boundaries() {
    ByteArray empty = ByteArrayOps.newAlignedPinnedByteArray(0, 4096);
    try {
      Addr address = ByteArrayOps.mutableByteArrayContents(empty);
      span("zero bytes", address, 0, 4096);
      refuses("zero span read", IndexOutOfBoundsException.class, () -> address.readInt8Off(0));
      refuses("zero span write", IndexOutOfBoundsException.class,
          () -> address.writeInt8Off(0, (byte) 1));
    } finally {
      Reference.reachabilityFence(empty);
    }
    // Valid power of two, but its alignment padding exceeds the int-sized
    // direct-buffer cap even for zero payload. Selected lazy construction
    // succeeds; materialization must refuse before allocateDirect, without
    // changing logical size or the declared-pinned state. No native claim.
    ByteArray hugeAlignment = ByteArrayOps.newAlignedPinnedByteArray(0, 1L << 62);
    try {
      check("huge alignment constructs lazily", hugeAlignment.length() == 0
          && hugeAlignment.capacity() == 0 && hugeAlignment.isPinned());
      boolean refused = false;
      try {
        ByteArrayOps.mutableByteArrayContents(hugeAlignment);
      } catch (OutOfMemoryError expected) {
        check("huge alignment checked-padding refusal",
            "pinned ByteArray backing 0".equals(expected.getMessage()));
        refused = true;
      }
      check("huge alignment materialization refused", refused);
      check("huge alignment refusal preserves state", hugeAlignment.length() == 0
          && hugeAlignment.capacity() == 0 && hugeAlignment.isPinned());
    } finally {
      Reference.reachabilityFence(hugeAlignment);
    }
    // No native execution uses these invalid alignments. Refusal is the
    // selected target safety contract outside the primop precondition.
    for (long alignment : new long[] {0, -1, Long.MIN_VALUE, 3, 12, 24, Long.MAX_VALUE}) {
      refuses("invalid alignment " + alignment, IllegalArgumentException.class,
          () -> ByteArrayOps.newAlignedPinnedByteArray(1, alignment));
    }
    refuses("negative size", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.newAlignedPinnedByteArray(-1, 64));
    refuses("out-of-int size", ArithmeticException.class,
        () -> ByteArrayOps.newAlignedPinnedByteArray((long) Integer.MAX_VALUE + 1, 64));
  }

  public static void main(String[] args) {
    for (long alignment : new long[] {1, 2, 4, 8, 16, 64, 4096}) {
      allocation(alignment);
    }
    for (long alignment : new long[] {64, 4096}) {
      aliases(alignment);
      lifecycle(alignment);
    }
    boundaries();
    System.out.println("ok aligned-pinned-bytearray (" + checks + " checks)");
  }
}
