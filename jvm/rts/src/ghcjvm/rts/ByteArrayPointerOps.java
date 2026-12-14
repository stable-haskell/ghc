// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * F-A2-BA source-scoped trusted-cell helpers for the Goal 0024 Q2
 * bytearray-pointer lane (L2b): {@code indexAddrArray#}, {@code
 * readAddrArray#}, {@code writeAddrArray#}, {@code
 * indexWord8ArrayAsAddr#}, {@code readWord8ArrayAsAddr#}, {@code
 * writeWord8ArrayAsAddr#} (bytearray-carrier, Addr-target pointer ops).
 *
 * <p>This class adds no cell kinds, no table storage, and no ordering change:
 * every load resolves the carrier through the validated pinned-contents path
 * ({@link ByteArray#immutableContents} for the {@code index} pair, {@link
 * ByteArray#mutableContents} for the {@code read}/{@code write} pairs) and
 * then goes through {@link Addr#readAddrOff(long)} (volatile acquire before
 * the raw load, zero rule, registered-bits equality), and every store goes
 * through the existing {@code Addr.writeInt64Off}/{@code writeInt64OffAt}
 * raw-word primitives on that same resolved base. Pointer-cell tables live
 * on the carrier's pinned segment owner via the frozen {@link
 * Addr#installPointerCells}; carriers without a pinned segment refuse
 * through the contents path (except the D-134 {@code allowUserFfi}
 * raw-word lane, which reads the heap word directly with no cell
 * consult), and no address is ever fabricated for a heap
 * carrier.
 *
 * <p><b>Pure inert word copies (Goal0037 addr253).</b> ByteArray carriers
 * that were never pinned carry no F-A2 table and no native domain: their
 * logical bytes are pure JVM words, and GHC's CheckBoundsOK pattern (a
 * {@code 0x7b}-filled {@code newByteArray#}, read unaligned and aligned,
 * indexed frozen, written back pinned or unpinned) copies Addr# words
 * through them as data. For such carriers only — pinnedness captured
 * before any contents resolution, so the pure lane never pins — loads
 * reinterpret the logical 8-byte word at an element index or an arbitrary
 * byte offset and return it as an inert {@link Addr} (see
 * {@code Addr.InertWords}): non-authoritative, retaining no carrier, with
 * only its bits. A zero word still maps to {@code nullAddr#}. Stores to a
 * mutable unpinned carrier write the value's word bits through the
 * logical ByteArray lane without pinning. Inert values store their bits;
 * pure and open-native values keep their existing word-bits meaning;
 * static/managed/closed values refuse as before. No inert word can be
 * dereferenced, compared numerically, subtracted, or presented to FFI
 * (see {@code Addr}): even bits colliding with a live native handle
 * grant nothing, and reading the same bits back from a pinned carrier
 * refuses unregistered exactly as before.
 *
 * <p>Pinned carriers keep the frozen F-A2 discipline unchanged: aligned
 * Word8As offsets delegate to {@code readAddrOff(off / 8)} (exact — {@code
 * multiplyExact(off / 8, 8)} cannot overflow), unaligned byte offsets
 * refuse loudly before any load including before the zero rule,
 * initialized registered cells return their exact native provenance, and
 * overlap (lifted-cell intersect inside {@code readAddrOffAt}), stale
 * words, and closed targets refuse. The {@code OffAddr} lane
 * ({@code readAddrOffAddr#}) is untouched and stays strict for every
 * profile, inert included. The {@code allowUserFfi} raw-word lane is
 * likewise unchanged.</p>
 *
 * <p>Writes store the value's machine word ({@code Addr.byteArrayWordBits}:
 * absolute address for native values, identity token for pure values,
 * copied bits for inert values) as a raw 64-bit word. A later F-A2 load
 * of a pinned cell succeeds only when the
 * trusted producer registered the identical cell and target; otherwise it
 * stale-refuses honestly ({@code unregistered pointer cell} or {@code
 * stale or unregistered pointer word}). Writing {@code nullAddr#} stores
 * zero, which the zero rule maps back to null. Static-literal and
 * closed-owner values refuse inside {@code wordBits}. Pin migration drops
 * the table with the old owner: after {@code unpin} + {@code pin} the new
 * owner carries no table, so later loads of the (copied-back) words refuse
 * as unregistered. Carrier, span, overflow, alignment, and value failures
 * all refuse before any memory is changed.
 *
 * <p>Note [B3 RTS ByteString-ApStack Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Perf Wave B3 keeps every hot entry in this class (the six public entries
 * plus the shared {@code elementLoad} funnel, {@code readAt} delegation,
 * and carrier resolution) at most 325 bytes of HotSpot C2 {@code
 * FreqInlineSize} bytecode, verified from the compiled class bytes by
 * {@code PerfRtsByteStringApStackB3Check}. Hot entries keep only their
 * loads, the single {@code allowUserFfi} gate, the span/table discipline,
 * and the typed raw-word decodes: every cold arm (null/foreign carriers,
 * null values, index-width overflow, unaligned cells and byte offsets)
 * lives in an outlined private builder below. Refusal types and messages
 * are byte-identical (INV-STACK-001..005, INV-RTS-001/002).
 */
public final class ByteArrayPointerOps {
  private ByteArrayPointerOps() {}

  /**
   * D-110: raw-word ByteArray pointer traffic is an allowUserFfi
   * native-pointer lane only. checkPrimBounds alone (pure bounds testing)
   * must not switch loads to raw words: it would observe a registered
   * cell as a pure token and skip the alignment refusal in readAddrOff.
   */
  private static boolean useRawWords() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  /**
   * Element pointer load for {@code indexAddrArray#}: frozen pinned carrier
   * only, resolved through the validated immutable-contents path, then the
   * frozen F-A2 element load.
   */
  public static Addr indexAddrArray(Object carrier, long index) {
    return elementLoad(carrier, index, "indexAddrArray#", false);
  }

  /**
   * Element pointer load for {@code readAddrArray#}: mutable pinned carrier
   * only, resolved through the validated mutable-contents path, then the
   * frozen F-A2 element load.
   */
  public static Addr readAddrArray(Object carrier, long index) {
    return elementLoad(carrier, index, "readAddrArray#", true);
  }

  /**
   * B3-BULK: shared element-load body behind the {@code index}/{@code read}
   * pair (single maintenance point for the D-110/D-134 discipline). The
   * carrier validates exactly once up front, the {@code allowUserFfi} flag
   * reads once per call, and both raw-word decodes reuse the proven carrier
   * through the typed {@code ByteArrayOps} lane instead of revalidating the
   * {@code Object} overload. Refusal order and diagnostics are unchanged:
   * null/wrong carriers refuse in {@code asBA} exactly as the old
   * contents-path validation did, then the unpinned raw lane, then the
   * contents resolution, alignment, table, and fallback sequence.
   */
  private static Addr elementLoad(Object carrier, long index, String op, boolean mutable) {
    ByteArray arr = asBA(carrier, op);
    boolean raw = useRawWords();
    // D-134: an unpinned carrier (newByteArray#) has no validated contents
    // path; under allowUserFfi read the raw 64-bit word directly instead of
    // refusing on the unpinned contents. Without allowUserFfi the pure
    // inert lane below (addr253) reinterprets the logical word instead.
    if (!arr.isPinned() && raw) {
      return Addr.pure(ByteArrayOps.indexInt64(arr, index));
    }
    if (!arr.isPinned()) {
      // Pinnedness is read before any contents call: mutableContents() /
      // immutableContents() would pin on demand, and a pinned carrier
      // must stay on the strict F-A2 path below. The pure lane never pins.
      return pureElementLoad(arr, index, op, mutable);
    }
    Addr base = mutable ? arr.mutableContents() : arr.immutableContents();
    // D-110: alignment + registered F-A2 cell first; only raw-word decode
    // when allowUserFfi and no cell is registered at the offset.
    long at;
    try {
      at = Math.addExact(base.token, Math.multiplyExact(index, 8L));
    } catch (ArithmeticException e) {
      throw failIndexWidthOverflow(index);
    }
    if ((at & 7L) != 0L) {
      throw refuseUnalignedCell(op, at);
    }
    if (base.owner instanceof NativeSegment seg) {
      NativeSegment.PointerCellTable table = seg.pointerCells();
      if (table != null && table.get(at) != null) {
        return base.readAddrOff(index);
      }
    }
    if (raw) {
      return Addr.pure(ByteArrayOps.indexInt64(arr, index));
    }
    return base.readAddrOff(index);
  }

  /**
   * Element pointer store for {@code writeAddrArray#}: raw-word store of the
   * value's machine word at {@code base + index*8}, so a later F-A2 load
   * stale-refuses unless the trusted producer registered the cell.
   */
  public static void writeAddrArray(Object carrier, long index, Addr value) {
    // D-142: a null value refuses before the raw-word lane (which would
    // otherwise store a zero word) on every profile.
    if (value == null) {
      throw new IllegalStateException(
          "REFUSED: writeAddrArray# with null value Addr");
    }
    if (useRawWords()) {
      ByteArrayOps.writeInt64(carrier, index, value.byteArrayWordBits());
      return;
    }
    ByteArray arr = asBA(carrier, "writeAddrArray#");
    if (!arr.isPinned()) {
      pureElementStore(arr, index, value, "writeAddrArray#");
      return;
    }
    Addr base = mutableBase(carrier, "writeAddrArray#");
    base.writeInt64Off(index, value.byteArrayWordBits());
  }

  /**
   * Byte-offset trusted pointer load for {@code indexWord8ArrayAsAddr#}:
   * exact F-A2 delegation on aligned offsets, loud refusal on unaligned ones.
   */
  public static Addr indexWord8ArrayAsAddr(Object carrier, long byteOffset) {
    if (useRawWords()) {
      return Addr.pure(ByteArrayOps.asInt64(carrier, byteOffset));
    }
    ByteArray arr = asBA(carrier, "indexWord8ArrayAsAddr#");
    if (!arr.isPinned()) {
      return pureByteLoad(arr, byteOffset, "indexWord8ArrayAsAddr#", false);
    }
    Addr base = immutableBase(carrier, "indexWord8ArrayAsAddr#");
    return readAt(base, byteOffset, "indexWord8ArrayAsAddr#");
  }

  /**
   * Byte-offset trusted pointer load for {@code readWord8ArrayAsAddr#}:
   * exact F-A2 delegation on aligned offsets, loud refusal on unaligned ones.
   */
  public static Addr readWord8ArrayAsAddr(Object carrier, long byteOffset) {
    if (useRawWords()) {
      return Addr.pure(ByteArrayOps.asInt64(carrier, byteOffset));
    }
    ByteArray arr = asBA(carrier, "readWord8ArrayAsAddr#");
    if (!arr.isPinned()) {
      return pureByteLoad(arr, byteOffset, "readWord8ArrayAsAddr#", true);
    }
    Addr base = mutableBase(carrier, "readWord8ArrayAsAddr#");
    return readAt(base, byteOffset, "readWord8ArrayAsAddr#");
  }

  /**
   * Byte-offset pointer store for {@code writeWord8ArrayAsAddr#}: raw-word
   * store of the value's machine word at {@code base + byteOffset}.
   */
  public static void writeWord8ArrayAsAddr(Object carrier, long byteOffset, Addr value) {
    // D-142: a null value refuses before the raw-word lane (which would
    // otherwise store a zero word) on every profile.
    if (value == null) {
      throw new IllegalStateException(
          "REFUSED: writeWord8ArrayAsAddr# with null value Addr");
    }
    if (useRawWords()) {
      ByteArrayOps.writeAsInt64(carrier, byteOffset, value.byteArrayWordBits());
      return;
    }
    ByteArray arr = asBA(carrier, "writeWord8ArrayAsAddr#");
    if (!arr.isPinned()) {
      pureByteStore(arr, byteOffset, value, "writeWord8ArrayAsAddr#");
      return;
    }
    Addr base = mutableBase(carrier, "writeWord8ArrayAsAddr#");
    base.writeInt64OffAt(byteOffset, value.byteArrayWordBits());
  }

  /** Aligned-only Word8As delegation; unaligned offsets refuse before any load. */
  private static Addr readAt(Addr base, long byteOffset, String op) {
    if ((byteOffset & 7L) != 0L) {
      throw refuseUnalignedByteOffset(op, byteOffset);
    }
    return base.readAddrOff(byteOffset / 8);
  }

  /**
   * Pure inert lane (addr253): unpinned carriers only, never pinned and
   * never through a contents Addr. Shape is checked before any load or
   * store (frozen for the index pair, mutable for read/write), then the
   * logical word is reinterpreted (element or arbitrary byte offset, full
   * logical span via the ByteArrayOps lane checks) or stored. Zero loads
   * map to {@code nullAddr#} through {@link Addr#inertWord}.
   */
  private static Addr pureElementLoad(ByteArray arr, long index, String op, boolean mutable) {
    requirePureShape(arr, op, mutable);
    return Addr.inertWord(ByteArrayOps.indexInt64(arr, index));
  }

  private static Addr pureByteLoad(ByteArray arr, long byteOffset, String op, boolean mutable) {
    requirePureShape(arr, op, mutable);
    return Addr.inertWord(ByteArrayOps.asInt64(arr, byteOffset));
  }

  private static void pureElementStore(ByteArray arr, long index, Addr value, String op) {
    requirePureShape(arr, op, true);
    ByteArrayOps.writeInt64(arr, index, value.byteArrayWordBits());
  }

  private static void pureByteStore(ByteArray arr, long byteOffset, Addr value, String op) {
    requirePureShape(arr, op, true);
    ByteArrayOps.writeAsInt64(arr, byteOffset, value.byteArrayWordBits());
  }

  private static void requirePureShape(ByteArray arr, String op, boolean mutable) {
    if (mutable) {
      if (arr.isFrozen()) {
        throw refuseFrozenCarrier(op);
      }
    } else if (!arr.isFrozen()) {
      throw refuseMutableCarrier(op);
    }
  }

  /** Frozen pinned carrier only; unpinned/mutable carriers refuse here. */
  private static Addr immutableBase(Object carrier, String op) {
    return asBA(carrier, op).immutableContents();
  }

  /** Mutable pinned carrier only; unpinned/frozen carriers refuse here. */
  private static Addr mutableBase(Object carrier, String op) {
    return asBA(carrier, op).mutableContents();
  }

  private static ByteArray asBA(Object carrier, String op) {
    if (carrier == null) {
      throw refuseNullCarrier(op);
    }
    if (!(carrier instanceof ByteArray ba)) {
      throw failNotByteArray(carrier);
    }
    return ba;
  }

  /**
   * Cold refusal builders, outlined (See Note [B3 RTS ByteString-ApStack
   * Inline Budget]): every string assembly for a refusal lives here, never
   * on the hot validation/load/store entries above, so those entries carry
   * zero {@code invokedynamic} string concats. Messages are byte-identical
   * to the pre-B3 inline strings.
   */
  private static IndexOutOfBoundsException failIndexWidthOverflow(long index) {
    return new IndexOutOfBoundsException("index*width overflow: " + index + "*8");
  }

  private static IllegalStateException refuseUnalignedCell(String op, long at) {
    return new IllegalStateException(
        "REFUSED: " + op + " at unaligned cell " + at);
  }

  private static IllegalStateException refuseUnalignedByteOffset(String op, long byteOffset) {
    return new IllegalStateException(
        "REFUSED: " + op + " at unaligned byte offset "
            + byteOffset
            + " (F-A2 element discipline addresses 8-byte cells;"
            + " no silent unaligned pointer reinterpretation)");
  }

  private static IllegalStateException refuseNullCarrier(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " with null carrier");
  }

  private static IllegalStateException refuseFrozenCarrier(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " on frozen ByteArray");
  }

  private static IllegalStateException refuseMutableCarrier(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " on mutable ByteArray");
  }

  private static IllegalArgumentException failNotByteArray(Object carrier) {
    return new IllegalArgumentException("not a ByteArray: " + carrier);
  }
}
