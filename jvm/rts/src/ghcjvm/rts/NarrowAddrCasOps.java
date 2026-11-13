// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.VarHandle;
import java.nio.ByteOrder;

/**
 * Width-specific CAS helpers for the admitted 8/16/32/64-bit Addr primops.
 *
 * <p>Every op runs under its allocation's storage-only gate (Goal 0024
 * narrow-Addr gate; see {@link AtomicStorage} for the ordering contract), so
 * overlapping widths linearize: a narrow cover sharing bytes with a word lane
 * never witnesses across a concurrent participant. The 32/64-bit lanes keep
 * their single in-span compare-and-exchange; the 8/16-bit lanes run one
 * volatile cover read plus one cover compare-and-exchange on the
 * padded envelope, preserving neighbors and padding (a lane mismatch still
 * issues the single full-barrier CAX with desired == observed, storing
 * nothing). FFM byte/short {@code
 * compareAndExchange} throws {@link UnsupportedOperationException} on the
 * pinned JDK (probe-confirmed), hence the 4-aligned 32-bit covers; lane shifts
 * follow the cover layout order (native order, as in the 32-bit precedent).
 *
 * <p>Narrow CAS checks, in order: the logical 1/2-byte lane inside the exact
 * public span, read-only refusal, lane alignment (16-bit lanes are even),
 * absolute 4-byte cover alignment, envelope cover fit (proven for padded
 * allocations; unpadded raw borrows keep the held refusal), and full-cover
 * lifted-cell intersection. Inputs truncate to the low 8/16 bits; witnesses
 * zero-extend (Word8#/Word16#). A cover word that changes under the gate can
 * only come from excluded non-participant interference (raw/external writers,
 * setup-time table replacement, close races, native/Pin lifecycle sharing
 * outside the contract), so the op fails closed loudly there instead of ever
 * reporting a false narrow mismatch. Numeric writes never invent pointer
 * ownership: these paths touch no pointer-cell table.
 */
public final class NarrowAddrCasOps {
  private static final VarHandle VH_WORD32_ATOMIC =
      ValueLayout.JAVA_INT.withOrder(ByteOrder.nativeOrder()).varHandle();
  private static final boolean NATIVE_LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private NarrowAddrCasOps() {}

  /** One narrow 8-bit CAS over the envelope cover; the returned witness is unsigned. */
  public static long casWord8(Addr address, long expected, long update) {
    String operation = "atomicCasWord8Addr#";
    NarrowLane lane = checkedNarrow(address, 1, operation);
    int shift = NATIVE_LE ? (int) (lane.token & 3) * 8 : (int) (3 - (lane.token & 3)) * 8;
    int e = ((byte) expected) & 0xFF;
    int d = ((byte) update) & 0xFF;
    int mask = 0xFF << shift;
    synchronized (lane.gate) {
      address.refuseIfLiftedIntersect(operation, lane.cover, 4);
      int observed = (int) VH_WORD32_ATOMIC.getVolatile(lane.envelope, lane.cover);
      int observedLane = lane8(observed, shift);
      // Adopted mismatch discipline: no early return. A lane mismatch still
      // issues the single full-barrier cover CAX with desired == observed
      // (storing nothing); the witness is always the volatile lane read.
      int desiredCover =
          observedLane == e ? ((observed & ~mask) | (d << shift)) : observed;
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          lane.envelope, lane.cover, observed, desiredCover);
      if (witness != observed) {
        throw new IllegalStateException("REFUSED: " + operation + " cover word changed under the"
            + " storage gate (excluded non-participant interference; never a narrow mismatch)");
      }
      return observedLane;
    }
  }

  /** One narrow 16-bit CAS over the envelope cover; the returned witness is unsigned. */
  public static long casWord16(Addr address, long expected, long update) {
    String operation = "atomicCasWord16Addr#";
    NarrowLane lane = checkedNarrow(address, 2, operation);
    int shift = NATIVE_LE ? (int) (lane.token & 2) * 8 : (int) (2 - (lane.token & 3)) * 8;
    int e = ((short) expected) & 0xFFFF;
    int d = ((short) update) & 0xFFFF;
    int mask = 0xFFFF << shift;
    synchronized (lane.gate) {
      address.refuseIfLiftedIntersect(operation, lane.cover, 4);
      int observed = (int) VH_WORD32_ATOMIC.getVolatile(lane.envelope, lane.cover);
      int observedLane = lane16(observed, shift);
      // Adopted mismatch discipline: no early return. A lane mismatch still
      // issues the single full-barrier cover CAX with desired == observed
      // (storing nothing); the witness is always the volatile lane read.
      int desiredCover =
          observedLane == e ? ((observed & ~mask) | (d << shift)) : observed;
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          lane.envelope, lane.cover, observed, desiredCover);
      if (witness != observed) {
        throw new IllegalStateException("REFUSED: " + operation + " cover word changed under the"
            + " storage gate (excluded non-participant interference; never a narrow mismatch)");
      }
      return observedLane;
    }
  }

  /** One strong 32-bit compare-and-exchange; the returned witness is unsigned. */
  public static long casWord32(Addr address, long expected, long update) {
    NativeSegment segment = checkedLane(address, 4, "atomicCasWord32Addr#");
    address.refuseIfLiftedIntersect("atomicCasWord32Addr#", address.token, 4);
    synchronized (segment.atomicStorage().gate()) {
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          segment.segment(), address.token, (int) expected, (int) update);
      return Integer.toUnsignedLong(witness);
    }
  }

  /** One strong 64-bit compare-and-exchange, delegated to the frozen word lane. */
  public static long casWord64(Addr address, long expected, long update) {
    checkedLane(address, 8, "atomicCasWord64Addr#");
    address.refuseIfLiftedIntersect("atomicCasWord64Addr#", address.token, 8);
    return address.casWord(expected, update);
  }

  private static int lane8(int word, int shift) {
    return (word >>> shift) & 0xFF;
  }

  private static int lane16(int word, int shift) {
    return (word >>> shift) & 0xFFFF;
  }

  private static long coverOf(long token) {
    return token & ~3L;
  }

  /** A validated narrow lane: owner, envelope cover, and the gate to take. */
  private record NarrowLane(
      NativeSegment segment, MemorySegment envelope, Object gate, long token, long cover) {}

  private static NarrowLane checkedNarrow(Addr address, int width, String operation) {
    if (address == null) {
      throw new IllegalStateException("REFUSED: " + operation + " on null Addr");
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: " + operation + " requires NATIVE Addr");
    }
    if (!(address.owner instanceof NativeSegment segment)) {
      throw new IllegalStateException("REFUSED: " + operation + " has no native owner");
    }
    var memory = segment.segment(); // also refuses a closed owner
    long size = segment.byteSize();
    long token = address.token;
    if (token < 0 || token > size - width) {
      throw new IndexOutOfBoundsException(operation + " lane out of span: " + token);
    }
    if (memory.isReadOnly()) {
      throw new IllegalStateException("REFUSED: " + operation + " on read-only native storage");
    }
    if (width == 2 && (token & 1L) != 0) {
      throw new IndexOutOfBoundsException(operation + " token is not 2-byte aligned: " + token);
    }
    long cover = coverOf(token);
    final long absolute;
    try {
      absolute = Math.addExact(segment.baseAddress(), cover);
    } catch (ArithmeticException overflow) {
      throw new IndexOutOfBoundsException(operation + " absolute address overflow");
    }
    if ((absolute & 3L) != 0) {
      throw new IndexOutOfBoundsException(operation + " absolute address is not "
          + "4-byte aligned");
    }
    AtomicStorage storage = segment.atomicStorage();
    MemorySegment envelope = storage.envelope();
    if (cover > envelope.byteSize() - 4) {
      throw new IllegalStateException("REFUSED: " + operation + " lane " + token
          + " has no 32-bit atomic cover in its envelope");
    }
    return new NarrowLane(segment, envelope, storage.gate(), token, cover);
  }

  private static NativeSegment checkedLane(Addr address, int width, String operation) {
    if (address == null) {
      throw new IllegalStateException("REFUSED: " + operation + " on null Addr");
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: " + operation + " requires NATIVE Addr");
    }
    if (!(address.owner instanceof NativeSegment segment)) {
      throw new IllegalStateException("REFUSED: " + operation + " has no native owner");
    }
    var memory = segment.segment(); // also refuses a closed owner
    long size = segment.byteSize();
    long token = address.token;
    if (token < 0 || token > size - width) {
      throw new IndexOutOfBoundsException(operation + " lane out of span: " + token);
    }
    if (memory.isReadOnly()) {
      throw new IllegalStateException("REFUSED: " + operation + " on read-only native storage");
    }
    final long absolute;
    try {
      absolute = Math.addExact(segment.baseAddress(), token);
    } catch (ArithmeticException overflow) {
      throw new IndexOutOfBoundsException(operation + " absolute address overflow");
    }
    if ((absolute & (width - 1L)) != 0) {
      throw new IndexOutOfBoundsException(operation + " absolute address is not "
          + width + "-byte aligned");
    }
    return segment;
  }
}
