// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Owner-preserving typed Addr stores for the F-A2 pointer-cell lane.
 *
 * <p>The raw store plus its table publication run under the allocation's
 * storage-only gate inside the source monitor (Goal 0024 narrow-Addr gate;
 * lock order source-owner {@code ->} gate, never reversed, never a
 * target-owner monitor), so a typed store linearizes against overlapping
 * word/narrow/pointer atomics. Raw-first / table-second order and the
 * winner semantics are unchanged.
 */
public final class NativePointerStoreOps {
  private NativePointerStoreOps() {}

  /** Store one typed address word at a byte offset, updating F-A2 ownership with it. */
  public static void writeAddrOffAt(Addr base, long byteOffset, Addr value) {
    write(base, byteOffset, value, "writeWord8OffAddrAsAddr#");
  }

  /** Store one typed address word at an element index (eight-byte scaling). */
  public static void writeAddrOff(Addr base, long index, Addr value) {
    long byteOffset;
    try {
      byteOffset = Math.multiplyExact(index, 8L);
    } catch (ArithmeticException e) {
      throw coldIndexOverflow(index);
    }
    write(base, byteOffset, value, "writeAddrOffAddr#");
  }

  /**
   * Cold index-overflow builder (B3 inline-budget outlining). Message
   * byte-identical to the pre-B3 inline string.
   */
  private static IndexOutOfBoundsException coldIndexOverflow(long index) {
    return new IndexOutOfBoundsException("index*width overflow: " + index + "*8");
  }

  /**
   * Cold refusal builders (B3 inline-budget outlining): every carrier
   * string concatenation in the hot {@link #write} entry lives here, so
   * the entry carries zero {@code invokedynamic} string concats. Every
   * message is byte-identical to the pre-B3 inline string.
   */
  private static IllegalStateException coldNullBase(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " with null base Addr");
  }

  private static IllegalStateException coldNullValue(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " with null value Addr");
  }

  private static IllegalStateException coldStaticBase(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " on a static Addr# byte region");
  }

  private static IllegalStateException coldNonNative(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " requires a NATIVE destination");
  }

  private static IllegalStateException coldStaticTarget(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " with a STATIC target Addr");
  }

  private static IllegalStateException coldManagedTarget(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " with a MANAGED target Addr");
  }

  private static IllegalStateException coldClosedSource(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " on a closed source owner");
  }

  private static IndexOutOfBoundsException coldCellSpan(String operation, long at, long size) {
    return new IndexOutOfBoundsException(
        operation + " destination cell out of span: " + at + " over " + size);
  }

  private static IllegalStateException coldReadOnly(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " on a read-only NATIVE owner");
  }

  private static IllegalStateException coldClosedTarget(String operation) {
    return new IllegalStateException(
        "REFUSED: " + operation + " with a closed or missing target owner");
  }

  private static IndexOutOfBoundsException coldTargetSpan(String operation, long targetOffset) {
    return new IndexOutOfBoundsException(
        operation + " target offset out of span: " + targetOffset);
  }

  private static IllegalStateException coldTargetOverflow(String operation) {
    return new IllegalStateException("REFUSED: " + operation + " target address overflow");
  }

  /**
   * B3 split of the NATIVE-target arm of {@link #write}: the resolved
   * absolute bits plus the cell to install (null when the bits are zero,
   * so the zero rule clears overlapping ownership exactly as before).
   * One short-lived carrier per typed NATIVE-target store; checks run in
   * the exact pre-B3 order with byte-identical messages.
   */
  private static final class TargetStore {
    final long bits;
    final NativeSegment.PointerCell cell;

    TargetStore(long bits, NativeSegment.PointerCell cell) {
      this.bits = bits;
      this.cell = cell;
    }
  }

  private static TargetStore resolveTarget(Addr value, String operation) {
    NativeSegment target = (NativeSegment) value.owner;
    if (target == null || target.isClosed()) {
      throw coldClosedTarget(operation);
    }
    long targetOffset = value.token;
    long targetSize = target.byteSize();
    if (targetOffset < 0 || targetOffset > targetSize) {
      throw coldTargetSpan(operation, targetOffset);
    }
    long bits;
    try {
      bits = Math.addExact(target.baseAddress(), targetOffset);
    } catch (ArithmeticException e) {
      throw coldTargetOverflow(operation);
    }
    return new TargetStore(
        bits, bits != 0L ? new NativeSegment.PointerCell(target, targetOffset, bits) : null);
  }

  private static void write(Addr base, long byteOffset, Addr value, String operation) {
    if (base == null) throw coldNullBase(operation);
    if (value == null) throw coldNullValue(operation);
    // B3: hoisted profile projection (Addr.profile() re-derives from the
    // final owner per call; the owner never changes under this method, so
    // one read per Addr is exact and skips the repeated instanceof
    // chains on the hot store entry).
    Addr.Profile baseProfile = base.profile();
    Addr.Profile valueProfile = value.profile();
    if (baseProfile == Addr.Profile.STATIC) {
      throw coldStaticBase(operation);
    }
    if (baseProfile != Addr.Profile.NATIVE) {
      throw coldNonNative(operation);
    }
    if (valueProfile == Addr.Profile.STATIC) {
      throw coldStaticTarget(operation);
    }
    if (valueProfile == Addr.Profile.MANAGED) {
      // HEAPADDR-PROFILE: a managed identity address has no native
      // bits to store. Refuse BEFORE any mutation or cell contact
      // (the NATIVE branch below would otherwise ClassCast the opaque
      // anchor or fabricate a zero-token success).
      throw coldManagedTarget(operation);
    }

    NativeSegment source = (NativeSegment) base.owner;
    synchronized (source) {
      if (source.isClosed()) {
        throw coldClosedSource(operation);
      }
      long at;
      try {
        at = Math.addExact(base.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("addr+offset overflow");
      }
      long size = source.byteSize();
      if (at < 0 || at > size || size - at < Long.BYTES) {
        throw coldCellSpan(operation, at, size);
      }
      if (source.segment().isReadOnly()) {
        throw coldReadOnly(operation);
      }
      base.refuseIfLiftedIntersect(operation, at, Long.BYTES);

      // B3: the NATIVE-target ownership resolution (checks, absolute bits,
      // cell) lives in resolveTarget so this hot entry stays under the
      // 325 B inline budget; the check order and messages are unchanged.
      NativeSegment.PointerCell newCell;
      long bits;
      if (valueProfile == Addr.Profile.PURE) {
        bits = value.token;
        newCell = null;
      } else {
        TargetStore resolved = resolveTarget(value, operation);
        bits = resolved.bits;
        newCell = resolved.cell;
      }

      publishLocked(source, at, bits, newCell);
    }
  }

  /**
   * B3 split of the store-publication tail of {@link #write}: the immutable
   * replacement builds (still before the first byte change) and the
   * raw-store plus publication join the storage gate, so no overlapping
   * participating atomic can interleave between them. Locking is unchanged
   * (source monitor held by the caller, gate joined here; both reentrant).
   */
  private static void publishLocked(
      NativeSegment source, long at, long bits, NativeSegment.PointerCell newCell) {
    NativeSegment.PointerCellTable current = source.pointerCells();
    NativeSegment.PointerCellTable replacement =
        NativeSegment.PointerCellTable.putReplacingOverlaps(
            current, at, (newCell != null && bits != 0L) ? newCell : null);

    // All shape, owner, span, readonly and lifted checks, plus immutable
    // replacement construction, precede the first byte change. The raw
    // store and its publication join the storage gate, so no overlapping
    // participating atomic can interleave between them.
    synchronized (source.atomicStorage().gate()) {
      source.setLong(at, bits);
      source.setPointerCells(replacement);
    }
  }
}
