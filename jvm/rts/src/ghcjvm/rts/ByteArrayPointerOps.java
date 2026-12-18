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
 * <p><b>Pure inert word copies (Goal0037 addr253).</b> GHC's CheckBoundsOK
 * pattern (a {@code 0x7b}-filled {@code newByteArray#}, read unaligned and
 * aligned, indexed frozen, written back pinned or unpinned) copies Addr#
 * words through ByteArrays as data. Every non-FFI pure load/store here
 * runs atomically under {@code synchronized (arr.pinMonitor())} (the
 * shared Pin monitor every {@code pin}/{@code unpin}/{@code shrink}
 * transition also takes): shape check, logical-span access, owner
 * sampling, and registered/lifted resolution are one snapshot, so a
 * racing unpin/re-pin can neither split the bytes from the owner they
 * are resolved against (authority resurrection) nor lose a store across
 * a representation change. Lock order is Pin -&gt; owner only; the
 * resolution/guard helpers never acquire a Pin monitor. The pure lane
 * still never pins on demand. Only then does a load resolve through
 * {@code Addr.resolveByteArrayWord}: lifted-cell
 * intersections refuse; a registered F-A2 cell partially overlapped by
 * the word refuses; an exactly registered cell returns its exact native
 * provenance only while open, in span, and bit-identical (a stale word,
 * zero included, and a closed target refuse — inert never replaces a
 * registered cell, and coincident forged bits against a registered cell
 * for another target stale-refuse); every other word, pinned or
 * unpinned, aligned or unaligned, is inert data ({@code
 * Addr.InertWords}), retaining no carrier, with a zero word mapping to
 * {@code nullAddr#}. Stores write the value's word bits through the
 * logical lane without pinning, pinned or unpinned alike: the actual
 * logical span (after any shrink, not the physical contents allocation)
 * is checked first, then lifted intersections refuse, and an inert word
 * additionally refuses any overlap with a registered F-A2 cell — exact
 * or partial, coincident bits included — so inert data can never be
 * written onto a slot a later load would mint provenance from.
 * Non-inert values (pure tokens, open-native, zero) keep their existing
 * word-bits meaning and overwrite behaviour; static/managed/closed
 * values refuse as before. No inert word can be
 * dereferenced, compared numerically, subtracted, or presented to FFI
 * (see {@code Addr} — fused and two-lane forms included; {@code
 * MallocOps} separately requires a {@code NativeSegment} owner, which the
 * inert sentinel is not): even bits colliding with a live native handle
 * grant nothing.</p>
 *
 * <p>The {@code OffAddr} lane ({@code readAddrOffAddr#}) stays strict
 * for every owner except a pure ByteArray contents owner, which
 * resolves through this same inert discipline at any byte offset (see
 * {@code Addr.resolveByteArrayContentsWord8}). The {@code allowUserFfi}
 * raw-word lane is likewise unchanged for
 * non-inert values, pinned carriers included; an inert value never
 * takes the raw store shortcut, so the profile flag cannot bypass the
 * registered-overwrite refusal above.</p>
 *
 * <p>Writes store the value's machine word ({@code Addr.byteArrayWordBits}:
 * absolute address for native values, identity token for pure values,
 * copied bits for inert values) as a raw 64-bit word. A later load of an
 * exactly registered pinned cell succeeds only when the trusted producer
 * registered the identical cell and target and the word is unchanged
 * ({@code stale or unregistered pointer word} otherwise, zero included);
 * unregistered words load inertly instead. Writing {@code nullAddr#}
 * stores zero, which loads back as null unless a registered cell owns the
 * word (then the changed zero stale-refuses). Static-literal and
 * closed-owner values refuse inside {@code wordBits}. Pin migration drops
 * the table with the old owner: after {@code unpin} + {@code pin} the new
 * owner carries no table, so later loads of the (copied-back) words are
 * inert until the producer registers the new owner. Carrier, span, and
 * value failures all refuse before any memory is changed.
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
    if (!useRawWords()) {
      // addr253 logical lane (pinned and unpinned alike): one atomic
      // Pin-monitor snapshot of shape, span word, owner, and resolution
      // (see logicalElementLoad), so this lane never pins on demand and
      // never splits bytes from the owner they resolve against.
      return logicalElementLoad(arr, index, op, mutable);
    }
    // D-134 allowUserFfi raw-word lane, unchanged: an unpinned carrier has
    // no validated contents path, so read the raw word directly.
    if (!arr.isPinned()) {
      return Addr.pure(ByteArrayOps.indexInt64(arr, index));
    }
    Addr base = mutable ? mutableBase(carrier, op) : immutableBase(carrier, op);
    // D-110: alignment + registered F-A2 cell first; only raw-word decode
    // when allowUserFfi and no cell overlaps the word (exact or partial:
    // an unaligned cell overlapping the aligned word must delegate to the
    // refusing F-A2 load, never mint a pure token from its raw bits).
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
      if (table != null && table.firstOverlappingOffset(at) != null) {
        return base.readAddrOff(index);
      }
    }
    return Addr.pure(ByteArrayOps.indexInt64(arr, index));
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
    // An inert value never takes the raw shortcut: it must pass the
    // logical span/lifted/registered-overwrite guard below even under
    // allowUserFfi, so the profile flag cannot launder inert data onto
    // a registered slot. Non-inert raw stores are unchanged.
    if (useRawWords() && !value.isInertWord()) {
      ByteArrayOps.writeInt64(carrier, index, value.byteArrayWordBits());
      return;
    }
    ByteArray arr = asBA(carrier, "writeAddrArray#");
    logicalElementStore(arr, index, value, "writeAddrArray#");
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
    return logicalByteLoad(arr, byteOffset, "indexWord8ArrayAsAddr#", false);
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
    return logicalByteLoad(arr, byteOffset, "readWord8ArrayAsAddr#", true);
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
    // As in writeAddrArray#: inert values never take the raw shortcut.
    if (useRawWords() && !value.isInertWord()) {
      ByteArrayOps.writeAsInt64(carrier, byteOffset, value.byteArrayWordBits());
      return;
    }
    ByteArray arr = asBA(carrier, "writeWord8ArrayAsAddr#");
    logicalByteStore(arr, byteOffset, value, "writeWord8ArrayAsAddr#");
  }

  /** Aligned-only Word8As delegation; unaligned offsets refuse before any load. */
  private static Addr readAt(Addr base, long byteOffset, String op) {
    if ((byteOffset & 7L) != 0L) {
      throw refuseUnalignedByteOffset(op, byteOffset);
    }
    return base.readAddrOff(byteOffset / 8);
  }

  /**
   * Logical inert lane (addr253): pinned and unpinned carriers alike,
   * never through a contents Addr and never pinning on demand. The
   * whole load — shape check (frozen for the index pair, mutable for
   * read/write), logical-span word read, owner sampling, and
   * {@code Addr.resolveByteArrayWord} lifted/registered resolution —
   * runs under {@code synchronized (arr.pinMonitor())}, the same Pin
   * monitor {@code pin}/{@code unpin}/{@code shrink} mutate under, so
   * bytes and owner are one atomic snapshot (Pin -&gt; owner ordering;
   * resolution never acquires a Pin monitor). Span, partial-cell,
   * negative and overflow refusals come from the ByteArrayOps lanes.
   * Zero loads map to {@code nullAddr#} through {@link Addr#inertWord}
   * unless a registered cell owns the word.
   */
  private static Addr logicalElementLoad(ByteArray arr, long index, String op, boolean mutable) {
    synchronized (arr.pinMonitor()) {
      requirePureShape(arr, op, mutable);
      long word = ByteArrayOps.indexInt64(arr, index);
      // The logical read succeeded, so index*8 is a non-negative in-span
      // offset and cannot overflow.
      long at = Math.multiplyExact(index, 8L);
      return Addr.resolveByteArrayWord(logicalOwner(arr), at, word);
    }
  }

  private static Addr logicalByteLoad(ByteArray arr, long byteOffset, String op, boolean mutable) {
    synchronized (arr.pinMonitor()) {
      requirePureShape(arr, op, mutable);
      // Check the full long offset before the byte accessor narrows to int.
      refuseOutsideLogicalSpan(arr, byteOffset);
      long word = ByteArrayOps.asInt64(arr, byteOffset);
      return Addr.resolveByteArrayWord(logicalOwner(arr), byteOffset, word);
    }
  }

  /**
   * Pinned contents owner; null when unpinned or contents were never
   * taken. Callers MUST hold {@code synchronized (arr.pinMonitor())} so
   * the sample cannot race a pin/unpin transition (the accessor's own
   * synchronized block then re-enters the same monitor).
   */
  private static NativeSegment logicalOwner(ByteArray arr) {
    return arr.isPinned() ? arr.nativeSegment() : null;
  }

  /**
   * Logical inert store, pinned and unpinned alike, atomic under the
   * Pin monitor exactly like the loads: shape, value bits, actual
   * logical-span bounds (after any shrink — never the physical contents
   * allocation), lifted overlap, and (for inert values) any registered
   * F-A2 overlap are all checked against the same snapshot the write
   * then lands in, so no store is lost across, or attributed to, a
   * racing representation change. Non-inert values keep their validated
   * overwrite behaviour (a changed registered word stale-refuses on
   * load); inert data never overwrites a registered slot.
   */
  private static void logicalElementStore(ByteArray arr, long index, Addr value, String op) {
    synchronized (arr.pinMonitor()) {
      requirePureShape(arr, op, true);
      long bits = value.byteArrayWordBits();
      long at;
      try {
        at = Math.multiplyExact(index, 8L);
      } catch (ArithmeticException e) {
        throw failIndexWidthOverflow(index);
      }
      refuseOutsideLogicalSpan(arr, at);
      Addr.refuseByteArrayStoreOverlap(logicalOwner(arr), at, value.isInertWord());
      ByteArrayOps.writeInt64(arr, index, bits);
    }
  }

  private static void logicalByteStore(ByteArray arr, long byteOffset, Addr value, String op) {
    synchronized (arr.pinMonitor()) {
      requirePureShape(arr, op, true);
      long bits = value.byteArrayWordBits();
      refuseOutsideLogicalSpan(arr, byteOffset);
      Addr.refuseByteArrayStoreOverlap(logicalOwner(arr), byteOffset, value.isInertWord());
      ByteArrayOps.writeAsInt64(arr, byteOffset, bits);
    }
  }

  /**
   * Logical-span check before a byte load or pure store, under the Pin
   * monitor: {@code at} must name a full word inside the current
   * logical length, so a word past a shrunk length refuses even when
   * the physical contents allocation still covers it.
   */
  private static void refuseOutsideLogicalSpan(ByteArray arr, long at) {
    int len = arr.length();
    if (at < 0 || at > (long) len - 8L) {
      throw failLogicalSpan(at, len);
    }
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

  private static IndexOutOfBoundsException failLogicalSpan(long at, int len) {
    return new IndexOutOfBoundsException(
        "bytearray word at " + at + " outside logical span " + len);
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
