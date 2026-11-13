// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.LinkedHashMap;
import java.util.Map;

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
      throw new IndexOutOfBoundsException("index*width overflow: " + index + "*8");
    }
    write(base, byteOffset, value, "writeAddrOffAddr#");
  }

  private static void write(Addr base, long byteOffset, Addr value, String operation) {
    if (base == null) throw new IllegalStateException("REFUSED: " + operation + " with null base Addr");
    if (value == null) throw new IllegalStateException("REFUSED: " + operation + " with null value Addr");
    if (base.profile() == Addr.Profile.STATIC) {
      throw new IllegalStateException("REFUSED: " + operation + " on a static Addr# byte region");
    }
    if (base.profile() != Addr.Profile.NATIVE) {
      throw new IllegalStateException("REFUSED: " + operation + " requires a NATIVE destination");
    }
    if (value.profile() == Addr.Profile.STATIC) {
      throw new IllegalStateException("REFUSED: " + operation + " with a STATIC target Addr");
    }
    if (value.profile() == Addr.Profile.MANAGED) {
      // HEAPADDR-PROFILE: a managed identity address has no native
      // bits to store. Refuse BEFORE any mutation or cell contact
      // (the NATIVE branch below would otherwise ClassCast the opaque
      // anchor or fabricate a zero-token success).
      throw new IllegalStateException("REFUSED: " + operation + " with a MANAGED target Addr");
    }

    NativeSegment source = (NativeSegment) base.owner;
    synchronized (source) {
      if (source.isClosed()) {
        throw new IllegalStateException("REFUSED: " + operation + " on a closed source owner");
      }
      long at;
      try {
        at = Math.addExact(base.token, byteOffset);
      } catch (ArithmeticException e) {
        throw new IndexOutOfBoundsException("addr+offset overflow");
      }
      long size = source.byteSize();
      if (at < 0 || at > size || size - at < Long.BYTES) {
        throw new IndexOutOfBoundsException(
            operation + " destination cell out of span: " + at + " over " + size);
      }
      if (source.segment().isReadOnly()) {
        throw new IllegalStateException("REFUSED: " + operation + " on a read-only NATIVE owner");
      }
      base.refuseIfLiftedIntersect(operation, at, Long.BYTES);

      NativeSegment.PointerCell newCell = null;
      long bits;
      if (value.profile() == Addr.Profile.PURE) {
        bits = value.token;
      } else {
        NativeSegment target = (NativeSegment) value.owner;
        if (target == null || target.isClosed()) {
          throw new IllegalStateException("REFUSED: " + operation + " with a closed or missing target owner");
        }
        long targetOffset = value.token;
        long targetSize = target.byteSize();
        if (targetOffset < 0 || targetOffset > targetSize) {
          throw new IndexOutOfBoundsException(
              operation + " target offset out of span: " + targetOffset);
        }
        try {
          bits = Math.addExact(target.baseAddress(), targetOffset);
        } catch (ArithmeticException e) {
          throw new IllegalStateException("REFUSED: " + operation + " target address overflow");
        }
        newCell = new NativeSegment.PointerCell(target, targetOffset, bits);
      }

      NativeSegment.PointerCellTable current = source.pointerCells();
      Map<Long, NativeSegment.PointerCell> next = new LinkedHashMap<>();
      if (current != null) {
        for (Map.Entry<Long, NativeSegment.PointerCell> entry : current.cells().entrySet()) {
          long other = entry.getKey();
          if (at >= other + Long.BYTES || other >= at + Long.BYTES) {
            next.put(entry.getKey(), entry.getValue());
          }
        }
      }
      if (newCell != null && bits != 0L) next.put(at, newCell);
      NativeSegment.PointerCellTable replacement = next.isEmpty()
          ? null : new NativeSegment.PointerCellTable(Map.copyOf(next));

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
}
