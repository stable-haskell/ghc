// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Checked JVM typed fills for primitive-0.9.1.0 ({@code
 * Data.Primitive.Internal.Operations} {@code set*Array#} / {@code
 * set*OffAddr#}, backed by {@code hsprimitive_memset_*} in {@code
 * cbits/primitive-memops.c}): fill {@code count} consecutive elements of
 * {@code width} bytes starting at element offset {@code off} with one
 * repeated value. {@code off} is an ELEMENT offset, exactly as in the C
 * ({@code p += off}, then {@code n} element stores); the byte span is
 * {@code [off*width, off*width + count*width)}, overflow-checked.
 *
 * <p>Every entry shares descriptor {@code (Ljava/lang/Object;JJJ)V} (the
 * pointer fill takes {@code Object} value:
 * {@code (Ljava/lang/Object;JJLjava/lang/Object;)V}); {@code dst} is an
 * unlifted {@code ByteArray} or an {@code Addr}. Word8/16/32/64 and Word
 * truncate the value to their width, as the C stores do. Char is the
 * 4-byte wide-char element ({@code HsChar}, upstream {@code
 * setWideChar*Array#}). Float/Double values arrive as raw bits in the
 * long lane and are stored as raw integer lanes: they are never routed
 * through a floating-point conversion. The C {@code MEMSET} macro's
 * {@code if (x == 0) memset(...,0,...)} shortcut is replicated exactly
 * for these two fills and only these: in C, {@code -0.0 == 0} is true,
 * so a negative-zero fill collapses to {@code +0.0} (all zero bytes) on
 * both destinations. Every nonzero pattern — NaN payloads of either
 * sign, infinities, subnormals — is stored bit-exactly, never
 * canonicalised. Ordinary floating-point stores and the integer fills
 * are unaffected and keep their sign bits.
 *
 * <p>Locking: each lane holds ONE monitor span across whole-span
 * preflight AND mutation — the Pin monitor for a ByteArray carrier
 * (plus the native owner monitor nested inside it, Pin -&gt; owner, when
 * an owner exists), the owner monitor for an Addr destination. That is
 * the order the delegated stores and StablePtr registrations already
 * use (owner -&gt; storage gate inside the pointer stores; {@code close}
 * takes the owner monitor), so no lock-order inversion is introduced
 * and a registration or close cannot land between the overlap checks
 * and the last element store.
 *
 * <p>Safety contract (whole span validated before any byte changes):
 * null/foreign destinations refuse; negative counts and overflowing
 * element/byte arithmetic refuse; frozen ByteArrays, closed or read-only
 * native owners, STATIC/PURE/MANAGED/inert Addr destinations refuse;
 * ByteArray spans bound by the logical length and Addr spans by the
 * owner's logical size — a write into the W294 envelope pad
 * {@code [logicalSize, envelopeSize)} refuses (pad bytes stay read-only
 * zero, never guest-writable). Zero-count fills still validate the base
 * (end-exact is lawful, past-end refuses) and the value. Scalar fills
 * refuse any intersection with a registered lifted (StablePtr) cell,
 * exactly like the scalar stores they reuse. The loops then delegate to
 * the existing stores — {@code ByteArrayOps} scalar lanes and {@link
 * ByteArray#setRange} for the byte bulk lane, the {@link Addr} scalar
 * lanes, {@link ByteArrayPointerOps} / {@link OffAddrPointerOps} for Addr
 * pointer values, and {@link StablePtrCells} for StablePtr values — so
 * frozen, epoch, gate, registered-cell and publication semantics are
 * inherited, not re-implemented. No per-call staging arrays are allocated;
 * the only bulk lane is the segment slice fill inside {@code setRange}.
 *
 * <p>Pointer values confer authority by type and identity only, never by
 * bits: an {@code Addr} value is validated as an address carrier (native
 * target open, in span, address arithmetic overflow-checked; static and
 * managed values refuse), and a StablePtr value must be the identical
 * runtime-registered carrier ({@link StablePtrOps#requireCarrier}) or an
 * inert StablePtr word the existing ByteArray store lane already admits.
 * A boxed {@code Long} id, a forged same-id carrier, a freed carrier, and
 * every other junk carrier refuse before any mutation. Both foreign
 * forms (ByteArray contents and bare Addr) share the one symbol because
 * they share one pointer representation; the lane is chosen by the
 * destination's actual type, never by numeric lookup.
 */
public final class PrimitiveFillOps {
  private PrimitiveFillOps() {}

  public static void fillWord8(Object dst, long off, long count, long value) {
    fillScalar("fillWord8#", 1, dst, off, count, value);
  }

  public static void fillWord16(Object dst, long off, long count, long value) {
    fillScalar("fillWord16#", 2, dst, off, count, value);
  }

  public static void fillWord32(Object dst, long off, long count, long value) {
    fillScalar("fillWord32#", 4, dst, off, count, value);
  }

  public static void fillWord64(Object dst, long off, long count, long value) {
    fillScalar("fillWord64#", 8, dst, off, count, value);
  }

  public static void fillWord(Object dst, long off, long count, long value) {
    fillScalar("fillWord#", 8, dst, off, count, value);
  }

  /** 4-byte {@code HsChar} element, low 32 bits of the value (upstream setWideChar). */
  public static void fillChar(Object dst, long off, long count, long value) {
    fillScalar("fillChar#", 4, dst, off, count, value);
  }

  /**
   * Raw float bits in the low 32 bits of the value. C {@code x == 0}
   * ({@code -0.0} included) takes the memset path: collapse to +0.0.
   */
  public static void fillFloat(Object dst, long off, long count, long value) {
    fillScalar("fillFloat#", 4, dst, off, count, collapseFloatZero(value));
  }

  /** Raw double bits in the value; -0.0 collapses to +0.0 as in C. */
  public static void fillDouble(Object dst, long off, long count, long value) {
    fillScalar("fillDouble#", 8, dst, off, count, collapseDoubleZero(value));
  }

  /** C {@code x == 0} on the low 32 bits: +0.0 and -0.0 both become +0.0. */
  private static long collapseFloatZero(long value) {
    long bits = value & 0xFFFF_FFFFL;
    return bits == 0L || bits == 0x8000_0000L ? 0L : value;
  }

  /** C {@code x == 0} on all 64 bits: +0.0 and -0.0 both become +0.0. */
  private static long collapseDoubleZero(long value) {
    return value == 0L || value == Long.MIN_VALUE ? 0L : value;
  }

  /**
   * Fill {@code count} 8-byte pointer cells at element offset {@code off}
   * with {@code value}: an {@link Addr} (native/pure/inert, per the
   * existing pointer-store lanes) or an existing StablePtr carrier
   * (genuine registered carrier, or an inert StablePtr word where the
   * existing ByteArray store lane admits one).
   */
  public static void fillPtr(Object dst, long off, long count, Object value) {
    String op = "fillPtr#";
    if (dst == null) {
      throw refuseNullDst(op);
    }
    boolean dstIsArray = dst instanceof ByteArray;
    if (!dstIsArray && !(dst instanceof Addr)) {
      throw failForeignDst(dst);
    }
    if (count < 0) {
      throw failNegativeCount(op, count);
    }
    if (value == null) {
      throw refuseNullValue(op);
    }
    long byteOff = scaled(op, off, 8L);
    long byteLen = scaled(op, count, 8L);
    if (value instanceof Long) {
      // A boxed numeric id is data, never a pointer carrier: no numeric
      // lookup may mint authority in this lane, on any profile.
      throw refuseNonCarrier(op, value);
    }
    if (value instanceof Addr addrValue) {
      Addr checked = requireAddrValue(op, addrValue);
      if (dstIsArray) {
        fillPtrAddrToArray(op, (ByteArray) dst, checked, off, count, byteOff, byteLen);
      } else {
        fillPtrAddrToAddr(op, (Addr) dst, checked, off, count, byteOff, byteLen);
      }
      return;
    }
    requireStableValue(op, value, count);
    if (dstIsArray) {
      fillPtrStableToArray(op, (ByteArray) dst, value, off, count, byteOff, byteLen);
    } else {
      fillPtrStableToAddr(op, (Addr) dst, value, off, count, byteOff, byteLen);
    }
  }

  // --- scalar fills ---

  private static void fillScalar(String op, long width, Object dst, long off, long count, long value) {
    if (dst == null) {
      throw refuseNullDst(op);
    }
    boolean isArray = dst instanceof ByteArray;
    if (!isArray && !(dst instanceof Addr)) {
      throw failForeignDst(dst);
    }
    if (count < 0) {
      throw failNegativeCount(op, count);
    }
    long byteOff = scaled(op, off, width);
    long byteLen = scaled(op, count, width);
    if (isArray) {
      ByteArray ba = (ByteArray) dst;
      // One Pin span covers preflight and mutation. With a native owner,
      // the owner monitor nests inside Pin (Pin -> owner) so Addr-lane
      // registrations (owner monitor only) also serialize with the fill;
      // without an owner no registered cell can exist yet.
      synchronized (ba.pinMonitor()) {
        ba.requireFillSpanLocked(op, byteOff, byteLen);
        NativeSegment owner = ba.nativeSegment();
        if (owner == null) {
          fillScalarArrayLocked(op, width, ba, off, count, value, byteOff, byteLen);
        } else {
          synchronized (owner) {
            refuseLiftedIntersectLocked(op, owner, byteOff, byteLen);
            fillScalarArrayLocked(op, width, ba, off, count, value, byteOff, byteLen);
          }
        }
      }
      return;
    }
    Addr addr = (Addr) dst;
    NativeSegment seg = nativeOwner(op, addr);
    long at = addrPlus(op, addr, byteOff);
    synchronized (seg) {
      checkedNativeDstLocked(op, seg, at, byteLen);
      addr.refuseIfLiftedIntersect(op, at, byteLen);
      for (long i = 0; i < count; i++) {
        long atByte = byteOff + i * width;
        if (width == 1L) {
          addr.writeInt8Off(atByte, (byte) value);
        } else if (width == 2L) {
          addr.writeInt16OffAt(atByte, value);
        } else if (width == 4L) {
          addr.writeInt32OffAt(atByte, value);
        } else {
          addr.writeInt64OffAt(atByte, value);
        }
      }
    }
  }

  /** ByteArray scalar stores. Caller holds Pin (and owner, when present). */
  private static void fillScalarArrayLocked(
      String op, long width, ByteArray ba, long off, long count, long value,
      long byteOff, long byteLen) {
    if (width == 1L) {
      ba.setRange((int) byteOff, (int) byteLen, (byte) value);
      return;
    }
    for (long i = 0; i < count; i++) {
      long index = off + i;
      if (width == 2L) {
        ByteArrayOps.writeWord16(ba, index, value);
      } else if (width == 4L) {
        // Float bits and Char both land here as raw 32-bit lanes.
        ByteArrayOps.writeWord32(ba, index, value);
      } else {
        // Word64, Word and raw Double bits share the 64-bit lane.
        ByteArrayOps.writeWord64(ba, index, value);
      }
    }
  }

  // --- pointer fills ---

  private static void fillPtrAddrToArray(
      String op, ByteArray ba, Addr value, long off, long count, long byteOff, long byteLen) {
    // One Pin span (owner nested Pin -> owner when present) covers the
    // lifted/F-A2 traversals and every store: no registration can land
    // between a traversal and a later element.
    synchronized (ba.pinMonitor()) {
      ba.requireFillSpanLocked(op, byteOff, byteLen);
      NativeSegment owner = ba.nativeSegment();
      if (owner == null) {
        fillPtrAddrArrayLocked(ba, value, off, count);
      } else {
        synchronized (owner) {
          refuseLiftedIntersectLocked(op, owner, byteOff, byteLen);
          if (value.isInertWord()) {
            refuseFa2OverlapsLocked(op, owner, byteOff, byteLen);
          }
          fillPtrAddrArrayLocked(ba, value, off, count);
        }
      }
    }
  }

  /** Caller holds Pin (and owner, when present). */
  private static void fillPtrAddrArrayLocked(ByteArray ba, Addr value, long off, long count) {
    for (long i = 0; i < count; i++) {
      ByteArrayPointerOps.writeAddrArray(ba, off + i, value);
    }
  }

  private static void fillPtrAddrToAddr(
      String op, Addr dst, Addr value, long off, long count, long byteOff, long byteLen) {
    NativeSegment seg = nativeOwner(op, dst);
    long at = addrPlus(op, dst, byteOff);
    synchronized (seg) {
      checkedNativeDstLocked(op, seg, at, byteLen);
      dst.refuseIfLiftedIntersect(op, at, byteLen);
      for (long i = 0; i < count; i++) {
        OffAddrPointerOps.writeAddrOff(dst, off + i, value);
      }
    }
  }

  private static void fillPtrStableToArray(
      String op, ByteArray ba, Object value, long off, long count, long byteOff, long byteLen) {
    // One Pin span covers preflight and mutation. Ownerless arrays can
    // carry no registered cells; the first delegated store pins on
    // demand under this same Pin span, so no Addr to a fresh owner can
    // be obtained (contents requires Pin) until the fill completes.
    synchronized (ba.pinMonitor()) {
      ba.requireFillSpanLocked(op, byteOff, byteLen);
      NativeSegment owner = ba.nativeSegment();
      if (owner == null) {
        fillPtrStableArrayLocked(ba, value, off, count);
      } else {
        synchronized (owner) {
          refuseTableOverlapsLocked(op, owner, byteOff, byteLen);
          fillPtrStableArrayLocked(ba, value, off, count);
        }
      }
    }
  }

  /** Caller holds Pin (and owner, when present). */
  private static void fillPtrStableArrayLocked(ByteArray ba, Object value, long off, long count) {
    for (long i = 0; i < count; i++) {
      StablePtrCells.writeStablePtrArray(ba, off + i, value);
    }
  }

  private static void fillPtrStableToAddr(
      String op, Addr dst, Object value, long off, long count, long byteOff, long byteLen) {
    NativeSegment seg = nativeOwner(op, dst);
    long at = addrPlus(op, dst, byteOff);
    synchronized (seg) {
      checkedNativeDstLocked(op, seg, at, byteLen);
      refuseTableOverlapsLocked(op, seg, at, byteLen);
      for (long i = 0; i < count; i++) {
        StablePtrCells.writeStablePtrOffAddr(dst, off + i, value);
      }
    }
  }

  /**
   * Whole-span cross-kind preflight for a StablePtr fill: any registered
   * F-A2 cell overlapping the span refuses, and any existing lifted cell
   * overlapping the span must coincide exactly with a fill cell (exact
   * replacement is the existing store rule; partial overlap refuses).
   * REQUIRES {@code synchronized(owner)} held by the caller across this
   * traversal and the whole mutation, so registrations (which publish
   * under the owner monitor) cannot land between the check and a store.
   * The span was already bounds-validated against the owner/logical
   * size under the same monitor hold, so {@code at + byteLen} cannot
   * overflow and every registered cell offset is in span.
   */
  private static void refuseTableOverlapsLocked(
      String op, NativeSegment owner, long at, long byteLen) {
    if (byteLen == 0) {
      return;
    }
    if (owner.isClosed()) {
      throw refuseClosedOwner(op);
    }
    refuseFa2OverlapsLocked(op, owner, at, byteLen);
    long end = at + byteLen;
    NativeSegment.StablePtrCellTable lifted = owner.liftedCells();
    if (lifted != null) {
      for (long cell : lifted.cells().keySet()) {
        if (cell < end && at < cell + 8 && (cell < at || (cell - at) % 8L != 0L)) {
          throw refuseLiftedPartial(op, at, cell);
        }
      }
    }
  }

  /**
   * Refuse any overlap with a registered F-A2 cell (existing inert /
   * StablePtr store rule, whole span). REQUIRES {@code synchronized(owner)}.
   */
  private static void refuseFa2OverlapsLocked(
      String op, NativeSegment owner, long at, long byteLen) {
    if (byteLen == 0) {
      return;
    }
    NativeSegment.PointerCellTable fa2 = owner.pointerCells();
    if (fa2 == null) {
      return;
    }
    long end = at + byteLen;
    for (long cell : fa2.cells().keySet()) {
      if (cell < end && at < cell + 8) {
        throw refuseFa2Overlap(op, at, cell);
      }
    }
  }

  /**
   * Refuse any intersection with a registered lifted cell (scalar and
   * Addr-value store rule, whole span). REQUIRES {@code
   * synchronized(owner)}. An empty span touches nothing and passes,
   * exactly like the per-element store guards it precedes.
   */
  private static void refuseLiftedIntersectLocked(
      String op, NativeSegment owner, long at, long byteLen) {
    if (byteLen <= 0) {
      return;
    }
    NativeSegment.StablePtrCellTable lifted = owner.liftedCells();
    if (lifted == null) {
      return;
    }
    long end = at + byteLen;
    for (long cell : lifted.cells().keySet()) {
      if (cell < end && at < cell + 8) {
        throw refuseLiftedIntersect(op, at, cell);
      }
    }
  }

  /**
   * Validate an Addr pointer value once, before any store: static and
   * managed values refuse (they have no storable word); a native target
   * must be open, its token in span (end-exact lawful), and its absolute
   * address overflow-free — the same checks the registering store makes
   * per cell. Pure and inert values carry their token bits, exactly as
   * in the existing pointer stores.
   */
  private static Addr requireAddrValue(String op, Addr value) {
    Addr.Profile profile = value.profile();
    if (profile == Addr.Profile.STATIC) {
      throw refuseStaticValue(op);
    }
    if (profile == Addr.Profile.MANAGED) {
      throw refuseManagedValue(op);
    }
    if (profile == Addr.Profile.NATIVE) {
      if (!(value.owner instanceof NativeSegment target) || target.isClosed()) {
        throw refuseClosedTarget(op);
      }
      long size = target.byteSize();
      if (value.token < 0 || value.token > size) {
        throw failTargetSpan(op, value.token);
      }
      try {
        Math.addExact(target.baseAddress(), value.token);
      } catch (ArithmeticException e) {
        throw refuseTargetOverflow(op);
      }
    }
    return value;
  }

  /**
   * Validate a genuine StablePtr carrier once, before any store. Inert
   * StablePtr words (admitted by the existing ByteArray store lane) are
   * not nameable outside {@link StablePtrCells}; with a positive count
   * the first existing store validates them (and refuses junk) before
   * its first byte, so only the zero-count case refuses eagerly here.
   */
  private static void requireStableValue(String op, Object value, long count) {
    if (value instanceof StableTable.StablePtr ptr) {
      StablePtrOps.requireCarrier(ptr);
      return;
    }
    if (count == 0) {
      throw refuseNonCarrier(op, value);
    }
  }

  // --- shared span helpers ---

  private static long scaled(String op, long v, long width) {
    try {
      return Math.multiplyExact(v, width);
    } catch (ArithmeticException e) {
      throw failSpanOverflow(op, v, width);
    }
  }

  private static long addrPlus(String op, Addr addr, long byteOff) {
    try {
      return Math.addExact(addr.token, byteOff);
    } catch (ArithmeticException e) {
      throw failAddrOverflow(op);
    }
  }

  /**
   * The destination's native owner, refusing every non-NATIVE Addr.
   * Profile and owner identity are immutable, so this runs before the
   * owner monitor is taken; open/writable/span state is validated
   * under the monitor by {@link #checkedNativeDstLocked}.
   */
  private static NativeSegment nativeOwner(String op, Addr addr) {
    if (addr.profile() != Addr.Profile.NATIVE || !(addr.owner instanceof NativeSegment seg)) {
      throw refuseNonNativeDst(op, addr);
    }
    return seg;
  }

  /**
   * NATIVE destination validation under {@code synchronized(seg)}:
   * open, writable, and the whole span inside the logical size (the
   * envelope pad beyond it is never a lawful write target — W294).
   * Base must be in span-or-end even for a zero-length fill. Checking
   * under the owner monitor keeps {@code close} (same monitor) from
   * revoking the owner between validation and the stores.
   */
  private static void checkedNativeDstLocked(String op, NativeSegment seg, long at, long byteLen) {
    if (seg.isClosed()) {
      throw refuseClosedOwner(op);
    }
    if (seg.segmentOpen().isReadOnly()) {
      throw refuseReadOnlyDst(op);
    }
    long size = seg.byteSize();
    if (at < 0 || at > size || byteLen > size - at) {
      throw failDstSpan(op, at, byteLen, size);
    }
  }

  // --- cold refusal builders ---

  private static IllegalStateException refuseNullDst(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null destination");
  }

  private static IllegalStateException refuseNullValue(String op) {
    return new IllegalStateException("REFUSED: " + op + " with null value");
  }

  private static IllegalArgumentException failForeignDst(Object dst) {
    return new IllegalArgumentException(
        "REFUSED: fill destination must be a ByteArray or an Addr: " + dst);
  }

  private static IndexOutOfBoundsException failNegativeCount(String op, long count) {
    return new IndexOutOfBoundsException(op + " negative count: " + count);
  }

  private static IndexOutOfBoundsException failSpanOverflow(String op, long v, long width) {
    return new IndexOutOfBoundsException(op + " index*width overflow: " + v + "*" + width);
  }

  private static IndexOutOfBoundsException failAddrOverflow(String op) {
    return new IndexOutOfBoundsException(op + " addr+offset overflow");
  }

  private static IllegalStateException refuseNonNativeDst(String op, Addr addr) {
    return new IllegalStateException(
        "REFUSED: " + op + " requires a NATIVE Addr destination, got " + addr.profile());
  }

  private static IllegalStateException refuseClosedOwner(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a closed native owner");
  }

  private static IllegalStateException refuseReadOnlyDst(String op) {
    return new IllegalStateException("REFUSED: " + op + " on a read-only native owner");
  }

  private static IndexOutOfBoundsException failDstSpan(String op, long at, long len, long size) {
    return new IndexOutOfBoundsException(
        op + " fill span [" + at + ", +" + len + ") over native span of " + size + " bytes");
  }

  private static IllegalStateException refuseStaticValue(String op) {
    return new IllegalStateException("REFUSED: " + op + " with a STATIC Addr value");
  }

  private static IllegalStateException refuseManagedValue(String op) {
    return new IllegalStateException("REFUSED: " + op + " with a MANAGED Addr value");
  }

  private static IllegalStateException refuseClosedTarget(String op) {
    return new IllegalStateException("REFUSED: " + op + " with a closed or missing target owner");
  }

  private static IndexOutOfBoundsException failTargetSpan(String op, long token) {
    return new IndexOutOfBoundsException(op + " target offset out of span: " + token);
  }

  private static IllegalStateException refuseTargetOverflow(String op) {
    return new IllegalStateException("REFUSED: " + op + " target address overflow");
  }

  private static IllegalStateException refuseNonCarrier(String op, Object value) {
    return new IllegalStateException(
        "REFUSED: " + op + " with a non-carrier pointer value: " + value);
  }

  private static IllegalStateException refuseFa2Overlap(String op, long at, long cell) {
    return new IllegalStateException(
        "REFUSED: " + op + " span at " + at + " overlaps a registered pointer cell at " + cell);
  }

  private static IllegalStateException refuseLiftedIntersect(String op, long at, long cell) {
    return new IllegalStateException(
        "REFUSED: " + op + " span at " + at + " intersects a registered lifted cell at " + cell);
  }

  private static IllegalStateException refuseLiftedPartial(String op, long at, long cell) {
    return new IllegalStateException(
        "REFUSED: " + op + " span at " + at + " partially overlaps a lifted cell at " + cell);
  }
}
