// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.LinkedHashMap;
import java.util.Map;

/**
 * F-STAB source-owner-scoped lifted-cell helpers for the Goal 0024
 * stableptrcell lane (L-StablePtr): {@code indexStablePtrArray#}, {@code
 * readStablePtrArray#}, {@code writeStablePtrArray#}, {@code
 * indexWord8ArrayAsStablePtr#}, {@code readWord8ArrayAsStablePtr#}, {@code
 * writeWord8ArrayAsStablePtr#} (bytearray-carrier ops) and {@code
 * indexStablePtrOffAddr#}, {@code readStablePtrOffAddr#}, {@code
 * writeStablePtrOffAddr#}, {@code indexWord8OffAddrAsStablePtr#}, {@code
 * readWord8OffAddrAsStablePtr#}, {@code writeWord8OffAddrAsStablePtr#}
 * (offaddr-carrier ops).
 *
 * <p>This class adds no table storage and no ordering change: tables live on
 * the source {@link NativeSegment} owner beside the F-A2 table (Option B,
 * frozen coordinator seam), keyed by exact cell byte offset, holding {@link
 * StableTable.StablePtr} carriers. Cell-to-carrier edges are classified
 * SEMANTIC-ROOT (Goal 0027 reachability enumerates lifted tables). The
 * frozen publication discipline is release/acquire: a completed immutable
 * table is release-published once, and every load acquires it (volatile
 * read) before observing. Same-owner copy/merge/publish serializes on the
 * source owner monitor ({@code synchronized(owner)}): the volatile edge
 * alone cannot prevent a lost update between two concurrent lifted
 * installs. Single-cell validation and merge also use that monitor, closing
 * a check-then-act overlap hole. Cross-installer (F-A2 vs lifted)
 * interleaving stays explicitly
 * UNQUALIFIED — either order may win, and loads fail loud on any overlap.
 * Loads stay lock-free (volatile acquires only): tables are immutable, so
 * a load never observes a torn table.
 *
 * <p>Bytes-untouched (frozen F-STAB policy), with one approved exception:
 * the bulk installer never stores any payload bytes, and OffAddr guest
 * writes store none over a generic native owner or a C-touched owner.
 * Genuine ByteArray# writes additionally store the carrier's exact
 * {@code ptr.id} bits (see Note [T4442 StablePtr# bytes on ByteArray#]
 * below), as do OffAddr guest writes (indexed and Word8As forms) over a
 * pure, never-C-touched ByteArray contents owner — the same storage
 * reached through its contents Addr. Either way cell bytes are
 * non-authoritative on load — there is
 * NO raw id authority: a registered lifted load never consults them, and
 * bytes naming a live id never resolve without the checked registration.
 * An OffAddr exact-offset lookup miss refuses as unregistered — including
 * over all-zero bytes — while a ByteArray miss yields an inert word (see
 * Note [Inert StablePtr words on ByteArray#] below); a registered carrier
 * that fails {@link StableTable#contains} refuses as stale with op +
 * offset context. Successful loads return the IDENTICAL stored carrier
 * ({@code ==}, as {@code eqStablePtr#} requires). Every install/write
 * path refuses read-only (and closed) sources explicitly, before any
 * byte is stored.
 *
 * <p>Addressing (F-B1 span checks, alignment vacuous): element ops scale
 * {@code index*8} overflow-checked; Word8As ops take ANY byte offset
 * (unaligned-tolerant — F-A1 need not gate) with the full 8-byte cell in
 * span. Negative indices/offsets are legal when the cell stays in span.
 * Lifted installs refuse any range overlap with an F-A2 cell (mirroring
 * {@link Addr#installPointerCells} in the other direction: one memory cell
 * holds one value). Lifted-vs-lifted PARTIAL overlaps also refuse: both the
 * bulk installer and guest writes allow exact same-offset replacement but
 * reject a different offset whose 8-byte range overlaps an existing cell.
 * The bulk installer REPLACES the owner's whole lifted table
 * (mirror F-A2); guest writes merge one cell copy-on-write (other cells
 * stay). Already-returned carriers are never retargeted by either.
 *
 * <p>Cross-kind confusion refuses structurally. Lifted loads range-refuse
 * over F-A2 cells: any overlap of {@code [at, at+8)} with an F-A2 cell
 * range refuses cross-kind, mirroring the installer's range rule
 * (exact-miss alone is not enough — a race-built dual registration fails
 * loud instead of returning either meaning). The seam's {@code readAddrOff}
 * guard covers the other direction. ByteArray carriers keep their
 * frozen/mutable kind discipline without pinning on demand: the {@code
 * index} pair takes frozen carriers and the {@code read}/{@code write}
 * pairs mutable carriers, pinned or unpinned; a genuine carrier write
 * to an ownerless array pins through {@link ByteArray#mutableContents}
 * to register, while inert words move as plain bits (see the inert
 * note below). Array-side loads and writes check the ARRAY LOGICAL
 * length as well as the owner allocation span (the contents span may
 * exceed logical after shrink; cells past logical refuse). F-P1: {@code
 * index} and {@code read} issue the same load modulo sequencing (the
 * bytearray pair differs only in carrier resolution, like L2b; the offaddr
 * pair shares one implementation).
 *
 * <p>Note [Inert StablePtr words on ByteArray#] (Goal 0037 stable253):
 * upstream {@code codeGen/should_run/CheckBoundsOK.hs} fills its arrays
 * with the repeated byte {@code 0x7b} and moves the resulting {@code
 * StablePtr#} words from a mutable unpinned array to a pinned one and
 * from a frozen array to a mutable unpinned one, without ever
 * dereferencing them. A ByteArray# load with no registered lifted cell
 * therefore returns a private inert word preserving all 64 bits
 * (including zero); bits that happen to name a live carrier id stay
 * inert and are never resolved to that carrier, hold no referent root,
 * and are never freed or dereferenced. Writing an inert word stores
 * its bits and drops any exact-offset registration. Registered
 * identity, partial-overlap and stale refusals are unchanged, as are
 * the strict OffAddr# lane and the independent explicit raw-word lane.
 *
 * <p>Note [T4442 StablePtr# bytes on ByteArray#] (Goal 0037 stable314):
 * upstream {@code primops/should_run/T4442.hs} fills a 24-byte array
 * with {@code 0x34}, writes a genuine {@code StablePtr#} at every byte
 * offset {@code 0..16} via {@code writeWord8ArrayAsStablePtr#}, then
 * reads the cell back both as a StablePtr# (mutable, then frozen via
 * {@code unsafeFreezeByteArray#}) and as plain Word8 bytes, expecting
 * the exact {@code ptr.id} byte pattern amid the filler. A genuine
 * ByteArray# write therefore stores {@code ptr.id}'s exact 64 bits
 * AND publishes the identical checked carrier — after closed /
 * read-only / span / F-A2 / partial-overlap refusals and strict
 * {@code requireCarrier} validation, all before any byte mutation,
 * under the existing Pin -&gt; owner order. Registration remains the
 * only load authority: a fake byte copy of a live id (plain scalar
 * store, no registration) still loads inert on ByteArray# and never
 * dereferences. Bulk installs are unchanged (bytes-untouched). OffAddr#
 * writes are likewise unchanged except over such a pure ByteArray
 * contents owner ({@link NativeSegment#canIndexGuestBytes()} — a
 * ByteArray bridge view C has never touched): upstream
 * {@code UnalignedAddrPrimOps} writes a genuine {@code StablePtr#}
 * through {@code mutableByteArrayContents#} at every byte offset
 * {@code 0..16} via {@code writeWord8OffAddrAsStablePtr#} and reads the
 * plain bytes back, so that owner stores the exact {@code ptr.id}
 * bits through both OffAddr forms (indexed and Word8As, any byte
 * offset) under the same refusals and checked registration. Generic
 * native owners and C-touched owners keep the bytes-untouched pure
 * OffAddr lane; registration stays the only load authority there too.
 *
 * <p>Out of scope (refused/omitted, never faked): free/cast smuggling (no
 * such primops), compact regions, StableName transport, guest-closure
 * observation, interop, preserving-resize/copy (later goal).
 * Addr-alias/FFI/payload-view writes outside the controlled Addr and
 * ByteArray mutation paths stay UNQUALIFIED mixed-view (frozen seam); plain
 * byte reads over a lifted cell are likewise UNQUALIFIED, never a refusal.
 * Pure ByteArray# loads/stores hold the Pin monitor ({@code
 * synchronized(ba.pinMonitor())}) across logical-span validation, the
 * owner snapshot, registration lookup and the cell access itself
 * (owner-null included), then owner (Pin -&gt; owner, never reversed), so a
 * racing unpin/resize/re-pin cannot detach the storage mid-operation:
 * no store lands on a detached alias and no load reads stale provenance.
 */
public final class StablePtrCells {
  private StablePtrCells() {}

  /**
   * Private inert StablePtr# word (see Note [Inert StablePtr words on
   * ByteArray#]): all 64 bits preserved and no referent reference, hence
   * no GC root. Only ByteArray# StablePtr loads create it and only
   * ByteArray# writes consume it; every other entry point refuses it as
   * a non-carrier, so it is never freed, dereferenced, or invoked.
   */
  private static final class InertStablePtrWord {
    final long bits;

    private InertStablePtrWord(long bits) {
      this.bits = bits;
    }
  }

  /** Cold: bulk-install span refusal (never on a hot load path). */
  private static void faultInstallSpan(Long cellOff) {
    throw new IndexOutOfBoundsException(
        "installStablePtrCells source cell out of span: " + cellOff);
  }

  /** Cold: bulk-install null-carrier refusal (never on a hot load path). */
  private static void faultInstallNullCarrier(Long cellOff) {
    throw new IllegalStateException(
        "REFUSED: installStablePtrCells with null carrier at cell " + cellOff);
  }

  /**
   * Trusted package-private install of one source owner's completed
   * immutable lifted table (F-STAB). Release-publishes the table once, AFTER
   * all validation, replacing any previous lifted table; the publish
   * serializes on the source owner monitor so concurrent lifted installs
   * cannot lose updates. Writes NO payload bytes: the installer's
   * bytes-untouched discipline means read-only sources must refuse
   * explicitly (there is no FFM store to fault). Source cells must be full
   * 8-byte in-span cells at any byte offset and pairwise range-disjoint;
   * every stored carrier is validated through {@link
   * StablePtrOps#requireCarrier} (runtime
   * ownership + intact edges), and any range overlap with an F-A2 cell
   * refuses.
   */
  static void installStablePtrCells(NativeSegment source, Map<Long, Object> cells) {
    if (source == null || source.isClosed()) {
      throw new IllegalStateException(
          "REFUSED: installStablePtrCells on a closed or missing source owner");
    }
    if (cells == null) {
      throw new IllegalStateException("REFUSED: installStablePtrCells with null cells");
    }
    if (source.segment().isReadOnly()) {
      throw new IllegalStateException(
          "REFUSED: installStablePtrCells on a read-only source owner"
              + " (bytes-untouched installs get no FFM store protection)");
    }
    long srcSize = source.byteSize();
    NativeSegment.PointerCellTable fa2 = source.pointerCells();
    Map<Long, NativeSegment.StablePtrCell> built = new LinkedHashMap<>();
    for (Map.Entry<Long, Object> entry : cells.entrySet()) {
      Long cellOff = entry.getKey();
      if (cellOff == null || cellOff < 0 || cellOff > srcSize - 8) {
        faultInstallSpan(cellOff);
      }
      refuseF2Overlap("installStablePtrCells", fa2, cellOff);
      refuseLiftedPartialOverlap("installStablePtrCells", built, cellOff);
      Object carrier = entry.getValue();
      if (carrier == null) {
        faultInstallNullCarrier(cellOff);
      }
      StableTable.StablePtr ptr = StablePtrOps.requireCarrier(carrier);
      built.put(cellOff, new NativeSegment.StablePtrCell(ptr));
    }
    NativeSegment.StablePtrCellTable table =
        new NativeSegment.StablePtrCellTable(Map.copyOf(built));
    synchronized (source) {
      source.setLiftedCells(table);
    }
  }

  /**
   * D-133: raw-word StablePtr array traffic is an allowUserFfi native-pointer
   * lane only. checkPrimBounds alone (pure bounds testing) must not switch
   * stores/loads to raw words: it would skip lifted-cell publication and
   * return pure addresses of stored ids.
   */
  private static boolean useRawWords() {
    return Boolean.getBoolean("ghcjvm.allowUserFfi");
  }

  private static Object decodeRawStablePtr(long bits) {
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      StableTable.StablePtr sp = StableTable.RUNTIME.findPtr(bits);
      if (sp != null) {
        return sp;
      }
    }
    return Addr.pure(bits);
  }

  /**
   * Fail-closed raw-word encoding (see Note [Stable FFI audit] in {@code
   * RtsStableFfiAuditCheck}): only native addresses and registered
   * StablePtr carriers have a word meaning. Null and every other value
   * refuse loudly — the lifted profile refuses the same inputs through
   * {@code refuseNullValue} + {@code requireCarrier}, so silently
   * persisting {@code 0L} here would be a profile-divergent fail-open.
   * Decoding foreign (C-written) words is unchanged: unknown words still
   * decode as pure addresses, which is that lane's native-pointer purpose.
   */
  private static long encodeRawStablePtr(Object value) {
    if (value instanceof Addr a) {
      return a.wordBits();
    }
    if (value instanceof StableTable.StablePtr sp) {
      return sp.id;
    }
    throw new IllegalStateException(
        "REFUSED: raw-word StablePtr store with non-word value "
            + (value == null ? "null" : value.getClass().getName()));
  }

  /**
   * Element load for {@code indexStablePtrArray#}: frozen carrier
   * (pinned or unpinned), then the shared ByteArray load — identical
   * carrier for a registered cell, inert word bits otherwise.
   */
  public static Object indexStablePtrArray(Object carrier, long index) {
    if (useRawWords()) {
      return decodeRawStablePtr(ByteArrayOps.indexInt64(carrier, index));
    }
    ByteArray ba = asBA(carrier, "indexStablePtrArray#");
    requireFrozenCarrier(ba, "indexStablePtrArray#");
    return loadByteArrayCell(ba, elementOffset(index), "indexStablePtrArray#");
  }

  /**
   * Element load for {@code readStablePtrArray#}: mutable carrier
   * (pinned or unpinned), then the shared ByteArray load (F-P1 with
   * the index form modulo carrier kind).
   */
  public static Object readStablePtrArray(Object carrier, long index) {
    if (useRawWords()) {
      return decodeRawStablePtr(ByteArrayOps.indexInt64(carrier, index));
    }
    ByteArray ba = asBA(carrier, "readStablePtrArray#");
    requireMutableCarrier(ba, "readStablePtrArray#");
    return loadByteArrayCell(ba, elementOffset(index), "readStablePtrArray#");
  }

  /**
   * Element store for {@code writeStablePtrArray#}: mutable carrier
   * only. A genuine carrier registers a lifted cell and stores its
   * exact {@code ptr.id} bits (a later load returns the identical
   * carrier); an inert word stores its bits and de-registers.
   */
  public static void writeStablePtrArray(Object carrier, long index, Object value) {
    if (useRawWords()) {
      ByteArrayOps.writeInt64(carrier, index, encodeRawStablePtr(value));
      return;
    }
    ByteArray ba = asBA(carrier, "writeStablePtrArray#");
    requireMutableCarrier(ba, "writeStablePtrArray#");
    refuseNullValue(value, "writeStablePtrArray#");
    long at = elementOffset(index);
    spanLogical(ba, at, "writeStablePtrArray#");
    storeByteArrayCell(ba, at, value, "writeStablePtrArray#");
  }

  /**
   * Byte-offset load for {@code indexWord8ArrayAsStablePtr#}: frozen
   * carrier, any byte offset with the full 8-byte cell in span
   * (unaligned-tolerant), then the shared ByteArray load.
   */
  public static Object indexWord8ArrayAsStablePtr(Object carrier, long byteOffset) {
    if (useRawWords()) {
      return decodeRawStablePtr(ByteArrayOps.asInt64(carrier, byteOffset));
    }
    ByteArray ba = asBA(carrier, "indexWord8ArrayAsStablePtr#");
    requireFrozenCarrier(ba, "indexWord8ArrayAsStablePtr#");
    return loadByteArrayCell(ba, byteOffset, "indexWord8ArrayAsStablePtr#");
  }

  /**
   * Byte-offset load for {@code readWord8ArrayAsStablePtr#}: mutable
   * carrier (F-P1 with the index form modulo carrier kind).
   */
  public static Object readWord8ArrayAsStablePtr(Object carrier, long byteOffset) {
    if (useRawWords()) {
      return decodeRawStablePtr(ByteArrayOps.asInt64(carrier, byteOffset));
    }
    ByteArray ba = asBA(carrier, "readWord8ArrayAsStablePtr#");
    requireMutableCarrier(ba, "readWord8ArrayAsStablePtr#");
    return loadByteArrayCell(ba, byteOffset, "readWord8ArrayAsStablePtr#");
  }

  /**
   * Byte-offset store for {@code writeWord8ArrayAsStablePtr#}: mutable
   * carrier, any byte offset with the full 8-byte cell in span
   * (unaligned-tolerant); a genuine carrier also stores {@code ptr.id}
   * bits (see Note [T4442 StablePtr# bytes on ByteArray#]).
   */
  public static void writeWord8ArrayAsStablePtr(Object carrier, long byteOffset, Object value) {
    if (useRawWords()) {
      ByteArrayOps.writeAsInt64(carrier, byteOffset, encodeRawStablePtr(value));
      return;
    }
    ByteArray ba = asBA(carrier, "writeWord8ArrayAsStablePtr#");
    requireMutableCarrier(ba, "writeWord8ArrayAsStablePtr#");
    refuseNullValue(value, "writeWord8ArrayAsStablePtr#");
    spanLogical(ba, byteOffset, "writeWord8ArrayAsStablePtr#");
    storeByteArrayCell(ba, byteOffset, value, "writeWord8ArrayAsStablePtr#");
  }

  /** Frozen-kind discipline for the index pair (pinned or unpinned). */
  private static void requireFrozenCarrier(ByteArray ba, String op) {
    if (!ba.isFrozen()) {
      throw new IllegalStateException("REFUSED: " + op + " on mutable ByteArray");
    }
  }

  /** Mutable-kind discipline for the read/write pairs (pinned or unpinned). */
  private static void requireMutableCarrier(ByteArray ba, String op) {
    if (ba.isFrozen()) {
      throw new IllegalStateException("REFUSED: " + op + " on frozen ByteArray");
    }
  }

  /**
   * Shared ByteArray load (see Note [Inert StablePtr words on
   * ByteArray#]): strict logical span first; on an owner-backed array
   * the owner span, F-A2 cross-kind refusal, exact registered-cell
   * load (identical carrier or stale refusal) and partial-overlap
   * refusal run exactly as for OffAddr#, and only a disjoint miss
   * returns the stored bits as an inert word. On an ownerless array
   * no registration can exist, so the stored bits are inert directly.
   */
  private static Object loadByteArrayCell(ByteArray ba, long at, String op) {
    // Pin monitor held across span validation, owner snapshot, lookup and
    // access (owner-null path included): unpin/resize/re-pin serialize on
    // the same monitor, so the snapshot cannot go stale mid-load. Owner
    // monitors nest inside Pin (Pin -> owner), never the reverse.
    synchronized (ba.pinMonitor()) {
      spanLogical(ba, at, op);
      NativeSegment owner = ba.nativeSegment();
      if (owner == null) {
        return new InertStablePtrWord(ba.readInt64((int) at));
      }
      if (owner.isClosed()) {
        throw closedOwnerFault(op);
      }
      spanCell(owner, at, op);
      Long fa2Hit = fa2OverlapAt(owner.pointerCells(), at);
      if (fa2Hit != null) {
        return faultFa2Overlap(op, at, fa2Hit);
      }
      NativeSegment.StablePtrCellTable table = owner.liftedCells();
      NativeSegment.StablePtrCell cell = table == null ? null : table.cells().get(at);
      if (cell != null) {
        return loadCell(owner, at, op);
      }
      if (table != null) {
        for (long other : table.cells().keySet()) {
          if (other != at && at < other + 8 && other < at + 8) {
            return faultUnregistered(op, at);
          }
        }
      }
      return new InertStablePtrWord(owner.getLong(at));
    }
  }

  /**
   * Shared ByteArray store (see Note [Inert StablePtr words on
   * ByteArray#]): an inert word stores its bits — into the canonical
   * owner storage under the same read-only, span, F-A2 and
   * partial-overlap refusals as a registered store, dropping any
   * exact-offset registration — or into ownerless storage through the
   * ByteArray scalar lane. Every other value keeps the registered
   * store: an ownerless array pins on demand through the validated
   * contents path, then {@code ptr.id} bytes are stored and the
   * identical carrier publishes (T4442, see the class-level note).
   */
  private static void storeByteArrayCell(ByteArray ba, long at, Object value, String op) {
    // Pin monitor held across span validation, owner snapshot/pinning,
    // registration lookup and the store itself (owner-null path included):
    // a racing unpin cannot copy back and detach storage between the
    // snapshot and the owner store, so no completed store lands on a
    // detached alias. Owner monitors nest inside Pin (Pin -> owner).
    synchronized (ba.pinMonitor()) {
      spanLogical(ba, at, op);
      if (value instanceof InertStablePtrWord inert) {
        NativeSegment owner = ba.nativeSegment();
        if (owner == null) {
          ba.writeInt64((int) at, inert.bits);
          return;
        }
        if (owner.isClosed()) {
          throw closedOwnerFault(op);
        }
        synchronized (owner) {
          if (owner.segment().isReadOnly()) {
            faultReadOnlyStore(op);
          }
          spanCell(owner, at, op);
          refuseF2Overlap(op, owner.pointerCells(), at);
          NativeSegment.StablePtrCellTable current = owner.liftedCells();
          if (current != null) {
            refuseLiftedPartialOverlap(op, current.cells(), at);
            Map<Long, NativeSegment.StablePtrCell> next =
                new LinkedHashMap<>(current.cells());
            next.remove(at);
            owner.setLong(at, inert.bits);
            owner.setLiftedCells(new NativeSegment.StablePtrCellTable(Map.copyOf(next)));
          } else {
            owner.setLong(at, inert.bits);
          }
        }
        return;
      }
      NativeSegment owner = ba.nativeSegment();
      if (owner == null) {
        owner = (NativeSegment) ba.mutableContents().owner;
      }
      storeCell(owner, at, value, op, true);
    }
  }

  /** Overflow-checked element scaling for ownerless ByteArray offsets. */
  private static long elementOffset(long index) {
    try {
      return Math.multiplyExact(index, 8L);
    } catch (ArithmeticException e) {
      throw scaleOverflowFault(index);
    }
  }

  /**
   * Element lifted load for {@code indexStablePtrOffAddr#}: native base
   * only (pure/static/closed refuse), then the shared lifted load.
   */
  public static Object indexStablePtrOffAddr(Addr base, long index) {
    NativeSegment owner = nativeOwner(base, "indexStablePtrOffAddr#");
    long at = elementAddress(base.token, index);
    spanCell(owner, at, "indexStablePtrOffAddr#");
    return loadCell(owner, at, "indexStablePtrOffAddr#");
  }

  /**
   * Element lifted load for {@code readStablePtrOffAddr#}: the F-P1 same
   * load as the index form (sequencing differs only at the Core level).
   */
  public static Object readStablePtrOffAddr(Addr base, long index) {
    NativeSegment owner = nativeOwner(base, "readStablePtrOffAddr#");
    long at = elementAddress(base.token, index);
    spanCell(owner, at, "readStablePtrOffAddr#");
    return loadCell(owner, at, "readStablePtrOffAddr#");
  }

  /**
   * Element lifted store for {@code writeStablePtrOffAddr#}:
   * single-cell registration at {@code base + index*8}. Bytes are
   * untouched in the pure profile except over a pure ByteArray
   * contents owner, which stores the exact {@code ptr.id} bits like
   * the T4442 ByteArray carrier lane (see {@link #storeCell}).
   */
  public static void writeStablePtrOffAddr(Addr base, long index, Object value) {
    NativeSegment owner = nativeOwner(base, "writeStablePtrOffAddr#");
    refuseNullValue(value, "writeStablePtrOffAddr#");
    long at = elementAddress(base.token, index);
    storeCell(owner, at, value, "writeStablePtrOffAddr#", useRawWords());
  }

  /**
   * Byte-offset lifted load for {@code indexWord8OffAddrAsStablePtr#}: any
   * byte offset with the full 8-byte cell in span (unaligned-tolerant).
   */
  public static Object indexWord8OffAddrAsStablePtr(Addr base, long byteOffset) {
    NativeSegment owner = nativeOwner(base, "indexWord8OffAddrAsStablePtr#");
    long at = byteAddress(base.token, byteOffset);
    spanCell(owner, at, "indexWord8OffAddrAsStablePtr#");
    return loadCell(owner, at, "indexWord8OffAddrAsStablePtr#");
  }

  /**
   * Byte-offset lifted load for {@code readWord8OffAddrAsStablePtr#}: the
   * F-P1 same load as the index form.
   */
  public static Object readWord8OffAddrAsStablePtr(Addr base, long byteOffset) {
    NativeSegment owner = nativeOwner(base, "readWord8OffAddrAsStablePtr#");
    long at = byteAddress(base.token, byteOffset);
    spanCell(owner, at, "readWord8OffAddrAsStablePtr#");
    return loadCell(owner, at, "readWord8OffAddrAsStablePtr#");
  }

  /**
   * Byte-offset lifted store for {@code writeWord8OffAddrAsStablePtr#}:
   * any byte offset with the full 8-byte cell in span (unaligned-tolerant).
   * The {@code ptr.id} bytes are stored over a pure ByteArray contents
   * owner exactly as for the indexed form (see {@link #storeCell}).
   */
  public static void writeWord8OffAddrAsStablePtr(Addr base, long byteOffset, Object value) {
    NativeSegment owner = nativeOwner(base, "writeWord8OffAddrAsStablePtr#");
    refuseNullValue(value, "writeWord8OffAddrAsStablePtr#");
    long at = byteAddress(base.token, byteOffset);
    storeCell(owner, at, value, "writeWord8OffAddrAsStablePtr#", useRawWords());
  }

  /**
   * B3 cold refusal arms for {@link #loadCell}, outlined so the hot lifted
   * load stays under the C2 {@code FreqInlineSize} (325 B) budget with no
   * {@code invokedynamic} string concatenation. Behavior-identical: the same
   * op + offset context on every refusal. Each arm never returns (declared
   * {@code Object} so the hot body simply {@code return}s it).
   */
  private static Object faultFa2Overlap(String op, long at, long fa2Hit) {
    throw new IllegalStateException(
        "REFUSED: " + op + " lifted load at "
            + at
            + " overlaps an F-A2 pointer cell at "
            + fa2Hit);
  }

  /** Cold: exact-offset lookup miss (never a zero rule). */
  private static Object faultUnregistered(String op, long at) {
    throw new IllegalStateException(
        "REFUSED: " + op + " unregistered lifted cell at " + at);
  }

  /** Cold: freed or bytes-untouched lifted cell on any profile. */
  private static Object faultStaleCell(String op, long id, long at) {
    throw new IllegalStateException(
        "REFUSED: " + op + " stale StablePtr " + id + " at cell " + at);
  }

  /**
   * Shared lifted load: acquire the published table before observing, then
   * range-refuse over F-A2 cells (any overlap of {@code [at, at+8)} with an
   * F-A2 cell range refuses cross-kind, mirroring the installer's range
   * rule — exact-miss alone is not enough), then exact-offset lookup with
   * unregistered refusal (never a zero rule — there is no StablePtr null
   * word), then stale refusal via {@link StableTable#contains}, else the
   * IDENTICAL stored carrier.
   */
  private static Object loadCell(NativeSegment owner, long at, String op) {
    // D-137/D-111/D-109: the F-A2 overlap refusal runs unconditionally; the
    // unregistered/stale paths admit C-written cells only under allowUserFfi
    // on native-touched owners (never a pure Addr).
    Long fa2Hit = fa2OverlapAt(owner.pointerCells(), at);
    if (fa2Hit != null) {
      return faultFa2Overlap(op, at, fa2Hit);
    }
    NativeSegment.StablePtrCellTable table = owner.liftedCells();
    NativeSegment.StablePtrCell cell = table == null ? null : table.cells().get(at);
    boolean allowUserFfi = Boolean.getBoolean("ghcjvm.allowUserFfi");
    if (cell == null) {
      if (allowUserFfi && owner.isNativeTouched()) {
        long bits = owner.getLong(at);
        StableTable.StablePtr sp = StableTable.RUNTIME.getById(bits);
        if (sp != null) {
          return sp;
        }
        return faultUnregistered(op, at);
      }
      return faultUnregistered(op, at);
    }
    StableTable.StablePtr carrier = cell.carrier();
    if (allowUserFfi) {
      long bits = owner.getLong(at);
      if (bits != carrier.id) {
        if (owner.isNativeTouched()) {
          StableTable.StablePtr sp = StableTable.RUNTIME.getById(bits);
          if (sp != null) {
            return sp;
          }
          return faultStaleCell(op, carrier.id, at);
        }
        return faultStaleCell(op, carrier.id, at);
      }
      if (!owner.isNativeTouched() && !StableTable.RUNTIME.contains(carrier)) {
        return faultStaleCell(op, carrier.id, at);
      }
    }
    // D-111: a freed or bytes-untouched lifted cell is a stale refusal on
    // every profile, never a decoded raw address.
    if (!StableTable.RUNTIME.contains(carrier)) {
      return faultStaleCell(op, carrier.id, at);
    }
    return carrier;
  }

  /** Cold: store on a read-only owner (never on a hot load path). */
  private static void faultReadOnlyStore(String op) {
    throw new IllegalStateException(
        "REFUSED: " + op + " on a read-only source owner"
            + " (refused before any byte store)");
  }

  /**
   * Single-cell registration: closed, read-only, span, F-A2, and lifted
   * partial-overlap checks, then carrier validation through {@link
   * StablePtrOps#requireCarrier}, then a copy-on-write merge that
   * release-publishes the completed immutable table. Validation and
   * copy/merge/publish serialize on the owner monitor. Exact same-offset
   * replacement is allowed; partial overlap with another cell refuses.
   * No byte is stored before every refusal and validation above has
   * passed. Payload bytes are stored
   * always for genuine ByteArray# writes (T4442), and for OffAddr#
   * writes under the {@code allowUserFfi} raw-word profile or over a
   * pure ByteArray contents owner (see {@link NativeSegment#canIndexGuestBytes}) —
   * every other pure OffAddr# owner stays bytes-untouched.
   */
  private static void storeCell(
      NativeSegment owner, long at, Object value, String op, boolean storeIdBytes) {
    synchronized (owner) {
      if (owner.isClosed()) {
        throw closedOwnerFault(op);
      }
      if (owner.segment().isReadOnly()) {
        faultReadOnlyStore(op);
      }
      spanCell(owner, at, op);
      // D-134: the F-A2 and lifted partial-overlap refusals run on every
      // profile. A partially overlapping neighbor refuses instead of being
      // dropped; no payload bytes are stored before them.
      refuseF2Overlap(op, owner.pointerCells(), at);
      NativeSegment.StablePtrCellTable current = owner.liftedCells();
      if (current != null) {
        refuseLiftedPartialOverlap(op, current.cells(), at);
      }
      // The pure profile requires the registered object. Only the explicit
      // FFI profile can exchange an id for that object. In either case the
      // cell retains its checked identity independently of the payload.
      // See Note [Unlifted StablePtr word-lane carrier] in StablePtrOps.
      StableTable.StablePtr ptr = StablePtrOps.requireCarrier(value);
      NativeSegment.StablePtrCell merged = new NativeSegment.StablePtrCell(ptr);
      Map<Long, NativeSegment.StablePtrCell> next = current == null
          ? new LinkedHashMap<>()
          : new LinkedHashMap<>(current.cells());
      next.put(at, merged);
      NativeSegment.StablePtrCellTable table =
          new NativeSegment.StablePtrCellTable(Map.copyOf(next));
      // Check the ByteArray alias at the write, under the owner lock.
      // The lifted table remains the sole authority for this cell.
      if (storeIdBytes || owner.canIndexGuestBytes()) {
        owner.setLong(at, ptr.id);
      }
      owner.setLiftedCells(table);
    }
  }

  /**
   * F-B1 full-8-byte cell span check against the source owner (mirror
   * {@code readAddrOffAddr#}).
   */
  private static void spanCell(NativeSegment owner, long at, String op) {
    long size = owner.byteSize();
    if (at < 0 || at > size - 8) {
      throw spanCellFault(op, at);
    }
  }

  /**
   * Cold span refusal for {@link #spanCell} (B3): the string concatenation
   * lives out of line so the per-load/per-store span guard stays small
   * enough for C2 to inline. Behavior-identical: same exception, same text.
   */
  private static IndexOutOfBoundsException spanCellFault(String op, long at) {
    return new IndexOutOfBoundsException(op + " cell out of span: " + at);
  }

  /**
   * F-STAB install-time disjointness, mirrored from {@link
   * Addr#installPointerCells}: a lifted cell must not range-overlap any
   * F-A2 cell's full 8-byte range. A null or empty F-A2 table passes.
   */
  private static void refuseF2Overlap(
      String op, NativeSegment.PointerCellTable fa2, long cellOff) {
    Long hit = fa2OverlapAt(fa2, cellOff);
    if (hit != null) {
      throw fa2OverlapFault(op, cellOff, hit);
    }
  }

  /**
   * Cold cross-kind refusal for {@link #refuseF2Overlap} (B3): the string
   * concatenation lives out of line so the per-store overlap guard stays
   * small enough for C2 to inline. Behavior-identical: same text.
   */
  private static IllegalStateException fa2OverlapFault(String op, long cellOff, Long hit) {
    return new IllegalStateException(
        "REFUSED: " + op + " lifted cell at "
            + cellOff
            + " overlaps an F-A2 pointer cell at "
            + hit);
  }

  /**
   * First F-A2 cell whose full 8-byte range overlaps {@code [at, at+8)},
   * or null when the F-A2 table is absent or disjoint. Shared by the
   * install-time disjointness rule and the load-time cross-kind range
   * rule (one range predicate, two refusal sites).
   */
  private static Long fa2OverlapAt(NativeSegment.PointerCellTable fa2, long at) {
    if (fa2 == null) {
      return null;
    }
    return fa2.firstOverlappingOffset(at);
  }

  /**
   * Refuse partial overlap with a different lifted-cell offset. Exact
   * same-offset replacement is allowed. Bulk replacement checks its incoming
   * map; a guest write checks the current table while holding the owner
   * monitor.
   */
  private static void refuseLiftedPartialOverlap(
      String op, Map<Long, NativeSegment.StablePtrCell> cells, long at) {
    for (long other : cells.keySet()) {
      if (other != at && at < other + 8 && other < at + 8) {
        throw liftedOverlapFault(op, at, other);
      }
    }
  }

  /**
   * Cold partial-overlap refusal for {@link #refuseLiftedPartialOverlap}
   * (B3): the string concatenation lives out of line so the per-store
   * overlap scan stays small enough for C2 to inline. Same text.
   */
  private static IllegalStateException liftedOverlapFault(String op, long at, long other) {
    return new IllegalStateException(
        "REFUSED: " + op + " lifted cell at "
            + at
            + " partially overlaps a lifted StablePtr cell at "
            + other
            + " (exact replacement only)");
  }

  /**
   * F-B1 array-level span check against the LOGICAL length: the contents
   * allocation may exceed logical after shrink, so cells past logical
   * refuse even when the owner span covers them. Runs before the owner
   * span check; both report the same out-of-span shape.
   */
  private static void spanLogical(ByteArray ba, long at, String op) {
    long len = ba.length();
    if (at < 0 || at > len - 8) {
      throw spanLogicalFault(op, at);
    }
  }

  /** Cold logical-span refusal for {@link #spanLogical} (B3): same text, out of line. */
  private static IndexOutOfBoundsException spanLogicalFault(String op, long at) {
    return new IndexOutOfBoundsException(op + " cell out of logical span: " + at);
  }

  private static void refuseNullValue(Object value, String op) {
    if (value == null) {
      throw nullCarrierFault(op);
    }
  }

  /** Cold null-carrier refusal for {@link #refuseNullValue} (B3): same text, out of line. */
  private static IllegalStateException nullCarrierFault(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " with null carrier value");
  }

  /** Native base only; pure/static/closed refuse (no cross-profile loads). */
  private static NativeSegment nativeOwner(Addr base, String op) {
    if (base == null) {
      throw nullBaseFault(op);
    }
    if (base.profile() == Addr.Profile.STATIC) {
      throw staticRegionFault(op);
    }
    if (base.profile() != Addr.Profile.NATIVE) {
      throw wrongProfileFault(op, base.profile());
    }
    if (!(base.owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw closedOwnerFault(op);
    }
    return seg;
  }

  /** Cold null-base refusal for {@link #nativeOwner} (B3): same text, out of line. */
  private static IllegalStateException nullBaseFault(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " with null base Addr");
  }

  /** Cold static-region refusal for {@link #nativeOwner} (B3): same text, out of line. */
  private static IllegalStateException staticRegionFault(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " on a static Addr# byte region");
  }

  /** Cold wrong-profile refusal for {@link #nativeOwner} (B3): same text, out of line. */
  private static IllegalStateException wrongProfileFault(String op, Addr.Profile profile) {
    return new IllegalStateException(
        "REFUSED: " + op + " wrong-profile Addr op: have " + profile + " want NATIVE");
  }

  /** Cold closed-owner refusal for {@link #nativeOwner} (B3): same text, out of line. */
  private static IllegalStateException closedOwnerFault(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " native Addr owner closed or missing");
  }

  private static ByteArray asBA(Object carrier, String op) {
    if (carrier == null) {
      throw nullArrayCarrierFault(op);
    }
    if (!(carrier instanceof ByteArray ba)) {
      throw notByteArrayFault(carrier);
    }
    return ba;
  }

  /** Cold null-carrier refusal for {@link #asBA} (B3): same text, out of line. */
  private static IllegalStateException nullArrayCarrierFault(String op) {
    return new IllegalStateException(
        "REFUSED: " + op + " with null carrier");
  }

  /** Cold carrier-shape refusal for {@link #asBA} (B3): same text, out of line. */
  private static IllegalArgumentException notByteArrayFault(Object carrier) {
    return new IllegalArgumentException("not a ByteArray: " + carrier);
  }

  private static long elementAddress(long token, long index) {
    long scaled;
    try {
      scaled = Math.multiplyExact(index, 8L);
    } catch (ArithmeticException e) {
      throw scaleOverflowFault(index);
    }
    return byteAddress(token, scaled);
  }

  /** Cold scale-overflow refusal for {@link #elementAddress} (B3): same text, out of line. */
  private static IndexOutOfBoundsException scaleOverflowFault(long index) {
    return new IndexOutOfBoundsException("index*width overflow: " + index + "*8");
  }

  private static long byteAddress(long token, long offset) {
    try {
      return Math.addExact(token, offset);
    } catch (ArithmeticException e) {
      throw new IndexOutOfBoundsException("addr+offset overflow");
    }
  }
}
