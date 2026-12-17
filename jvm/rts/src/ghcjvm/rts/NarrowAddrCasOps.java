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
  private static final VarHandle VH_WORD64_ATOMIC =
      ValueLayout.JAVA_LONG.withOrder(ByteOrder.nativeOrder()).varHandle();
  private static final boolean NATIVE_LE = ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private NarrowAddrCasOps() {}

  /** One narrow 8-bit CAS over the envelope cover; the returned witness is unsigned. */
  public static long casWord8(Addr address, long expected, long update) {
    String operation = "atomicCasWord8Addr#";
    // B3: validation returns the segment only; cover/envelope/gate derive
    // from the final token with plain arithmetic and field reads, so the hot
    // lane allocates no carrier object per call.
    NativeSegment segment = checkedNarrow(address, 1, operation);
    long token = address.token;
    long cover = coverOf(token);
    int shift = NATIVE_LE ? (int) (token & 3) * 8 : (int) (3 - (token & 3)) * 8;
    int e = ((byte) expected) & 0xFF;
    int d = ((byte) update) & 0xFF;
    int mask = 0xFF << shift;
    AtomicStorage storage = segment.atomicStorage();
    synchronized (storage.gate()) {
      address.refuseIfLiftedIntersect(operation, cover, 4);
      int observed = (int) VH_WORD32_ATOMIC.getVolatile(storage.envelope(), cover);
      int observedLane = lane8(observed, shift);
      // Adopted mismatch discipline: no early return. A lane mismatch still
      // issues the single full-barrier cover CAX with desired == observed
      // (storing nothing); the witness is always the volatile lane read.
      int desiredCover =
          observedLane == e ? ((observed & ~mask) | (d << shift)) : observed;
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          storage.envelope(), cover, observed, desiredCover);
      if (witness != observed) {
        failCoverChanged(operation);
      }
      return observedLane;
    }
  }

  /** One narrow 16-bit CAS over the envelope cover; the returned witness is unsigned. */
  public static long casWord16(Addr address, long expected, long update) {
    String operation = "atomicCasWord16Addr#";
    // B3: allocation-free lane derivation, as in {@link #casWord8}.
    NativeSegment segment = checkedNarrow(address, 2, operation);
    long token = address.token;
    long cover = coverOf(token);
    int shift = NATIVE_LE ? (int) (token & 2) * 8 : (int) (2 - (token & 3)) * 8;
    int e = ((short) expected) & 0xFFFF;
    int d = ((short) update) & 0xFFFF;
    int mask = 0xFFFF << shift;
    AtomicStorage storage = segment.atomicStorage();
    synchronized (storage.gate()) {
      address.refuseIfLiftedIntersect(operation, cover, 4);
      int observed = (int) VH_WORD32_ATOMIC.getVolatile(storage.envelope(), cover);
      int observedLane = lane16(observed, shift);
      // Adopted mismatch discipline: no early return. A lane mismatch still
      // issues the single full-barrier cover CAX with desired == observed
      // (storing nothing); the witness is always the volatile lane read.
      int desiredCover =
          observedLane == e ? ((observed & ~mask) | (d << shift)) : observed;
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          storage.envelope(), cover, observed, desiredCover);
      if (witness != observed) {
        failCoverChanged(operation);
      }
      return observedLane;
    }
  }

  /** One strong 32-bit compare-and-exchange; the returned witness is unsigned. */
  public static long casWord32(Addr address, long expected, long update) {
    NativeSegment segment = checkedLane(address, 4, "atomicCasWord32Addr#");
    synchronized (segment.atomicStorage().gate()) {
      // Lifted guard inside the gate (as in the 8/16-bit lanes above): a
      // lifted-cell publication joins the same gate, so the check and the
      // CX are one serialized step and cannot straddle a registration.
      address.refuseIfLiftedIntersect("atomicCasWord32Addr#", address.token, 4);
      int witness = (int) VH_WORD32_ATOMIC.compareAndExchange(
          segment.segment(), address.token, (int) expected, (int) update);
      return Integer.toUnsignedLong(witness);
    }
  }

  /**
   * One strong 64-bit compare-and-exchange on this lane's absolute-alignment
   * contract ({@link #checkedLane}), mirroring {@link #casWord32}. Not
   * delegated to {@code Addr.casWord}: that frozen lane re-checks alignment
   * on the relative token, so on a sliced/borrowed owner it refused lanes
   * whose absolute address is 8-aligned (and reported them under the
   * {@code atomicCasWordAddr#} name), while this lane's contract — like
   * the 8/16/32-bit lanes — is absolute. Span, read-only, closed-owner,
   * and overflow refusals stay with {@link #checkedLane}; the lifted guard
   * runs inside the gate as in {@link #casWord32}.
   */
  public static long casWord64(Addr address, long expected, long update) {
    NativeSegment segment = checkedLane(address, 8, "atomicCasWord64Addr#");
    synchronized (segment.atomicStorage().gate()) {
      address.refuseIfLiftedIntersect("atomicCasWord64Addr#", address.token, 8);
      return (long) VH_WORD64_ATOMIC.compareAndExchange(
          segment.segment(), address.token, expected, update);
    }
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

  /**
   * Validated narrow/wide lane owner (B3: the segment only — cover, envelope,
   * and gate re-derive at the call site from the final token with no carrier
   * allocation).
   */
  private static NativeSegment checkedNarrow(Addr address, int width, String operation) {
    if (address == null) {
      throw refuseNullAddr(operation);
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw refuseNativeAddr(operation);
    }
    if (!(address.owner instanceof NativeSegment segment)) {
      throw refuseNativeOwner(operation);
    }
    var memory = segment.segment(); // also refuses a closed owner
    long size = segment.byteSize();
    long token = address.token;
    if (token < 0 || token > size - width) {
      throw refuseLaneSpan(operation, token);
    }
    if (memory.isReadOnly()) {
      throw refuseReadOnly(operation);
    }
    if (width == 2 && (token & 1L) != 0) {
      throw refuseAlign2(operation, token);
    }
    long cover = coverOf(token);
    final long absolute;
    try {
      absolute = Math.addExact(segment.baseAddress(), cover);
    } catch (ArithmeticException overflow) {
      throw refuseAbsoluteOverflow(operation);
    }
    if ((absolute & 3L) != 0) {
      throw refuseAbsoluteAlign4(operation);
    }
    AtomicStorage storage = segment.atomicStorage();
    MemorySegment envelope = storage.envelope();
    if (cover > envelope.byteSize() - 4) {
      throw refuseNoCover(operation, token);
    }
    return segment;
  }

  private static NativeSegment checkedLane(Addr address, int width, String operation) {
    if (address == null) {
      throw refuseNullAddr(operation);
    }
    if (address.profile() != Addr.Profile.NATIVE) {
      throw refuseNativeAddr(operation);
    }
    if (!(address.owner instanceof NativeSegment segment)) {
      throw refuseNativeOwner(operation);
    }
    var memory = segment.segment(); // also refuses a closed owner
    long size = segment.byteSize();
    long token = address.token;
    if (token < 0 || token > size - width) {
      throw refuseLaneSpan(operation, token);
    }
    if (memory.isReadOnly()) {
      throw refuseReadOnly(operation);
    }
    final long absolute;
    try {
      absolute = Math.addExact(segment.baseAddress(), token);
    } catch (ArithmeticException overflow) {
      throw refuseAbsoluteOverflow(operation);
    }
    if ((absolute & (width - 1L)) != 0) {
      throw refuseAbsoluteAlign(operation, width);
    }
    return segment;
  }

  /**
   * Cold refusal builders (B3 inline-budget outlining): every guard string
   * concatenation lives here, never in the hot validators above, so the
   * validators and the CAS lanes carry zero {@code invokedynamic} string
   * concats. Messages are byte-identical to the pre-B3 inline strings.
   */
  private static IllegalStateException refuseNullAddr(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " on null Addr");
  }

  private static IllegalStateException refuseNativeAddr(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " requires NATIVE Addr");
  }

  private static IllegalStateException refuseNativeOwner(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " has no native owner");
  }

  private static IndexOutOfBoundsException refuseLaneSpan(String operation, long token) {
    return new IndexOutOfBoundsException(operation + " lane out of span: " + token);
  }

  private static IllegalStateException refuseReadOnly(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " on read-only native storage");
  }

  private static IndexOutOfBoundsException refuseAlign2(String operation, long token) {
    return new IndexOutOfBoundsException(operation + " token is not 2-byte aligned: " + token);
  }

  private static IndexOutOfBoundsException refuseAbsoluteOverflow(String operation) {
    return new IndexOutOfBoundsException(operation + " absolute address overflow");
  }

  private static IndexOutOfBoundsException refuseAbsoluteAlign4(String operation) {
    return new IndexOutOfBoundsException(operation + " absolute address is not "
        + "4-byte aligned");
  }

  private static IndexOutOfBoundsException refuseAbsoluteAlign(String operation, int width) {
    return new IndexOutOfBoundsException(operation + " absolute address is not "
        + width + "-byte aligned");
  }

  private static IllegalStateException refuseNoCover(String operation, long token) {
    return new IllegalStateException("REFUSED: " + operation + " lane " + token
        + " has no 32-bit atomic cover in its envelope");
  }

  private static void failCoverChanged(String operation) {
    throw new IllegalStateException("REFUSED: " + operation + " cover word changed under the"
        + " storage gate (excluded non-participant interference; never a narrow mismatch)");
  }
}
