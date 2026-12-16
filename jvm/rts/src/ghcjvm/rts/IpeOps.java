// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;

/**
 * IPE lookup/materialization primitives (Goal 0024, IPE-META-001).
 *
 * <p>Frozen native contract (pinned GHC rev {@code 2c2ebfa8}): {@code bool
 * lookupIPE(StgInfoTable*, InfoProvEnt*)} fills {@code ent = {info@0, prov@8}}
 * (72 bytes); {@code prov} carries 7 CStrings plus a u32 closure descriptor at
 * {@code 0/8/16/24/32/40/48/56} (64 bytes, 64-bit profile). The JSTG form is a
 * foreign ccall safe static is_function {@code label=lookupIPE} with args
 * {@code [ADDR,ADDR,VOID]} and result {@code [WORD8]}.
 *
 * <p>Ent byte layout written by {@link #lookup} (offsets from the out-buffer
 * base, little-endian):
 *
 * <pre>
 *   0   info         absolute key address word (echoes the input key; NEVER a
 *                    registered pointer cell: loading it faults closed)
 *   8   table_name   CString pointer (registered cell)
 *   16  closure_desc u32 (4 bytes) + 4 zero padding bytes at 20
 *   24  ty_desc      CString pointer (registered cell)
 *   32  label        CString pointer (registered cell)
 *   40  unit_id      CString pointer (registered cell)
 *   48  module       CString pointer (registered cell)
 *   56  src_file     CString pointer (registered cell)
 *   64  src_span     CString pointer (registered cell)
 * </pre>
 *
 * <p>On a hit the 7 field strings materialize as private {@link
 * NativeSegment#readOnlyCString} snapshots (one fresh copy per call), the
 * exact 72-byte image above is written into the caller's out buffer, and the 7
 * string cells are published with {@link Addr#installPointerCells} strictly
 * AFTER the word writes (F-A2 acquire/release: the volatile table publish is
 * the release edge, so loads observe the registered words). On a miss
 * (unknown, foreign-profile, closed, or wrong-token key, or a registered key
 * with no published entry) the call returns {@code false} and leaves the out
 * buffer byte-identical, without even validating it. A null key refuses loudly
 * ({@link NullPointerException}); on a hit, a null, wrong-profile, closed,
 * read-only, short, or lifted-cell-overlapping out buffer refuses loudly
 * before any write (the read-only and overlap gates run pre-write so no raw
 * FFM store fault escapes and no record ever clobbers a lifted cell).
 *
 * <p>All reads and writes use the existing {@link Addr}/{@link NativeSegment}
 * APIs only. No Java-stack state is load-bearing: lookup state lives in the
 * explicit registry and the caller's out buffer.
 */
public final class IpeOps {
  private IpeOps() {}

  /** Total InfoProvEnt image size in bytes ({@code info@0, prov@8}). */
  public static final int ENT_BYTES = 72;
  /** InfoProv payload size in bytes (7 CStrings plus the u32 descriptor). */
  public static final int PROV_BYTES = 64;

  /** Ent offset of the echoed info word (never a registered cell). */
  public static final int OFF_INFO = 0;
  /** Ent offset of the table_name CString cell. */
  public static final int OFF_TABLE_NAME = 8;
  /** Ent offset of the u32 closure descriptor (4 bytes LE, zero pad at +4). */
  public static final int OFF_CLOSURE_DESC = 16;
  /** Ent offset of the ty_desc CString cell. */
  public static final int OFF_TY_DESC = 24;
  /** Ent offset of the label CString cell. */
  public static final int OFF_LABEL = 32;
  /** Ent offset of the unit_id CString cell. */
  public static final int OFF_UNIT_ID = 40;
  /** Ent offset of the module CString cell. */
  public static final int OFF_MODULE = 48;
  /** Ent offset of the src_file CString cell. */
  public static final int OFF_SRC_FILE = 56;
  /** Ent offset of the src_span CString cell. */
  public static final int OFF_SRC_SPAN = 64;

  /**
   * Looks up one IPE key and, on a hit, materializes the 72-byte
   * InfoProvEnt image into {@code outBufAddr}.
   *
   * @return {@code true} on a hit (image written, 7 cells installed), {@code
   *     false} on a miss with the out buffer untouched.
   */
  /*
   * Note [IPE Lookup Cold-Refusal Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `lookup` runs on every foreign `lookupIPE` downcall, so it stays on
   * the C2 `FreqInlineSize` fast path (`Code` length `<= 325`B, zero
   * `invokedynamic` string concatenations): the hot body keeps only the
   * null guards, the two miss legs, the profile/owner gates, the seven
   * per-call snapshots, the word writes, and the install. Every refusal
   * builder (all string building lives here, never on the hot path) and
   * the whole prior-cell carry merge (IPE-D1 overlap walk) move to the
   * cold out-of-line helpers below, reached only after the hot gates.
   * Exception types, messages (byte-identical), the info-cell non
   * registration rule, and the F-A2 acquire/release install order are
   * unchanged.
   */

  public static boolean lookup(Addr keyAddr, Addr outBufAddr) {
    Objects.requireNonNull(keyAddr, "null IPE key");
    // Miss legs return before the out buffer is touched or validated.
    if (StackDecodeItbl.lookupImageByKey(keyAddr) == null) {
      return false;
    }
    IpeRegistry.Entry entry = IpeRegistry.lookup((NativeSegment) keyAddr.owner);
    if (entry == null) {
      return false;
    }
    Objects.requireNonNull(outBufAddr, "null IPE out buffer");
    if (outBufAddr.profile() != Addr.Profile.NATIVE) {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseOutProfile(outBufAddr);
    }
    if (!(outBufAddr.owner instanceof NativeSegment out) || out.isClosed()) {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseOutOwner();
    }
    if (out.segment().isReadOnly()) {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseOutReadOnly();
    }
    // See Note [IPE Lookup Cold-Refusal Outlining].
    long base = outBufAddr.token;
    long end = rangeEnd(base, out);
    refuseLiftedOverlap(out, base, end);
    writeHitImage(out, base, end, entry, keyAddr);
    return true;
  }

  /**
   * Narrow {@code word8} leg of {@link #lookup} for lane-based emitters
   * whose result lanes carry {@code int} (the production foreign-call
   * dispatch): {@code 1} on a hit (72-byte image written into the
   * caller-owned out buffer, seven cells installed), {@code 0} on a
   * miss (out buffer byte-identical, without even validating it).
   * Pure delegation: null-key, profile, closed-owner, and short-buffer
   * refusals, the miss-before-validation order, and the buffer lifetime
   * (no allocation, ownership transfer, or pre-validation here) are
   * exactly {@link #lookup}'s.
   */
  public static int lookupWord8(Addr keyAddr, Addr outBufAddr) {
    return lookup(keyAddr, outBufAddr) ? 1 : 0;
  }

  /**
   * Hit-leg image writer for {@link #lookup} (See Note [IPE Lookup
   * Cold-Refusal Outlining]): the seven private per-call snapshots, the
   * word writes (info echoes the input key's absolute address), then the
   * cell install strictly AFTER the word writes (F-A2 release edge). The
   * info cell at offset 0 is deliberately never registered: loading it
   * faults closed instead of forging a key address.
   */
  private static void writeHitImage(
      NativeSegment out, long base, long end, IpeRegistry.Entry entry, Addr keyAddr) {
    // Private per-call snapshots: readOnlyCString copies the stored bytes.
    NativeSegment tableName = NativeSegment.readOnlyCString(entry.tableName);
    NativeSegment tyDesc = NativeSegment.readOnlyCString(entry.tyDesc);
    NativeSegment label = NativeSegment.readOnlyCString(entry.label);
    NativeSegment unitId = NativeSegment.readOnlyCString(entry.unitId);
    NativeSegment module = NativeSegment.readOnlyCString(entry.module);
    NativeSegment srcFile = NativeSegment.readOnlyCString(entry.srcFile);
    NativeSegment srcSpan = NativeSegment.readOnlyCString(entry.srcSpan);
    // Word writes first: info echoes the input key's absolute address.
    NativeSegment keyOwner = (NativeSegment) keyAddr.owner;
    long infoBits;
    try {
      infoBits = Math.addExact(keyOwner.baseAddress(), keyAddr.token);
    } catch (ArithmeticException overflow) {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseKeyOverflow();
    }
    out.setLong(base + OFF_INFO, infoBits);
    out.setLong(base + OFF_TABLE_NAME, absoluteAddress(tableName));
    out.setInt(base + OFF_CLOSURE_DESC, entry.closureDesc);
    out.setInt(base + OFF_CLOSURE_DESC + 4, 0);
    out.setLong(base + OFF_TY_DESC, absoluteAddress(tyDesc));
    out.setLong(base + OFF_LABEL, absoluteAddress(label));
    out.setLong(base + OFF_UNIT_ID, absoluteAddress(unitId));
    out.setLong(base + OFF_MODULE, absoluteAddress(module));
    out.setLong(base + OFF_SRC_FILE, absoluteAddress(srcFile));
    out.setLong(base + OFF_SRC_SPAN, absoluteAddress(srcSpan));
    // Cell install strictly AFTER the word writes (F-A2 release edge). The
    // info cell at offset 0 is deliberately never registered: loading it
    // faults closed instead of forging a key address.
    //
    // IPE-D1: installPointerCells replaces the owner's WHOLE table, so a
    // bare seven-cell install would delete unrelated registrations on a
    // shared owner. Carry every prior cell whose FULL 8-byte range does
    // not overlap this record [base, end); overlapping cells (including
    // any prior info-word registration) are replaced, never merged.
    // Carried cells keep their targets; a carried cell whose target has
    // since closed is dropped (it refuses at load either way, and
    // carrying it would fail this unrelated lookup at install).
    // See Note [IPE Lookup Cold-Refusal Outlining].
    installCells(out, base, end, tableName, tyDesc, label, unitId, module, srcFile, srcSpan);
  }

  /**
   * Hit-leg cell install for {@link #writeHitImage} (See Note [IPE Lookup
   * Cold-Refusal Outlining]): the IPE-D1 prior-cell carry, the seven
   * puts, then the install strictly AFTER the word writes (F-A2 release
   * edge, established by the caller).
   */
  private static void installCells(
      NativeSegment out, long base, long end, NativeSegment tableName, NativeSegment tyDesc,
      NativeSegment label, NativeSegment unitId, NativeSegment module, NativeSegment srcFile,
      NativeSegment srcSpan) {
    // IPE-D1: installPointerCells replaces the owner's WHOLE table, so a
    // bare seven-cell install would delete unrelated registrations on a
    // shared owner. Carried cells keep their targets; a carried cell whose
    // target has since closed is dropped.
    // See Note [IPE Lookup Cold-Refusal Outlining].
    Map<Long, Addr.PointerTarget> cells = carriedCells(out, base, end);
    cells.put(base + OFF_TABLE_NAME, new Addr.PointerTarget(tableName, 0));
    cells.put(base + OFF_TY_DESC, new Addr.PointerTarget(tyDesc, 0));
    cells.put(base + OFF_LABEL, new Addr.PointerTarget(label, 0));
    cells.put(base + OFF_UNIT_ID, new Addr.PointerTarget(unitId, 0));
    cells.put(base + OFF_MODULE, new Addr.PointerTarget(module, 0));
    cells.put(base + OFF_SRC_FILE, new Addr.PointerTarget(srcFile, 0));
    cells.put(base + OFF_SRC_SPAN, new Addr.PointerTarget(srcSpan, 0));
    Addr.installPointerCells(out, cells);
  }

  private static long absoluteAddress(NativeSegment target) {
    try {
      return Math.addExact(target.baseAddress(), 0);
    } catch (ArithmeticException overflow) {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseSnapshotOverflow();
    }
  }

  // Cold out-of-line legs of lookup (See Note [IPE Lookup Cold-Refusal
  // Outlining]). Messages are byte-identical to the inline sequences.

  private static IllegalStateException refuseOutProfile(Addr outBufAddr) {
    return new IllegalStateException(
        "REFUSED: lookupIPE out buffer must be a NATIVE Addr, have " + outBufAddr.profile());
  }

  private static IllegalStateException refuseOutOwner() {
    return new IllegalStateException("REFUSED: lookupIPE out buffer owner closed or missing");
  }

  private static IllegalStateException refuseOutReadOnly() {
    return new IllegalStateException("REFUSED: lookupIPE out buffer owner is read-only");
  }

  /**
   * Pre-write lifted-overlap gate (See Note [IPE Lookup Cold-Refusal
   * Outlining]): {@code installPointerCells} refuses any F-A2 cell whose
   * full 8-byte range overlaps a lifted StablePtr cell, but it runs after
   * the word writes — without this gate a hit into a record overlapping a
   * lifted cell would clobber the lifted bytes and then refuse. Refusing
   * here, before any write, keeps the out buffer byte-identical.
   */
  private static void refuseLiftedOverlap(NativeSegment out, long base, long end) {
    NativeSegment.StablePtrCellTable lifted = out.liftedCells();
    if (lifted == null) {
      return;
    }
    for (Long at : lifted.cells().keySet()) {
      // Full-range disjointness; at+8 cannot overflow (at <= size-8).
      if (!(at + 8 <= base || at >= end)) {
        // See Note [IPE Lookup Cold-Refusal Outlining].
        throw refuseLiftedAt(at);
      }
    }
  }

  private static IllegalStateException refuseLiftedAt(long at) {
    return new IllegalStateException(
        "REFUSED: lookupIPE out buffer overlaps a lifted StablePtr cell at " + at);
  }

  private static long rangeEnd(long base, NativeSegment out) {
    long end;
    try {
      end = Math.addExact(base, ENT_BYTES);
    } catch (ArithmeticException overflow) {
      // See Note [B3 Message Link Inline Budget] in Linker.
      throw refuseRangeOverflow();
    }
    if (base < 0 || end > out.byteSize()) {
      // See Note [B3 Message Link Inline Budget] in Linker.
      throw refuseRangeSpan(base, end, out.byteSize());
    }
    return end;
  }

  /**
   * Cold range-overflow refusal (See Note [B3 Message Link Inline Budget]
   * in {@link Linker}): the hit-path helper {@link #rangeEnd} keeps zero
   * {@code invokedynamic} concatenation and zero {@code new} allocations,
   * so both refusal constructions live here. Messages byte-identical to
   * the pre-B3 inline strings.
   */
  private static IndexOutOfBoundsException refuseRangeOverflow() {
    return new IndexOutOfBoundsException("lookupIPE out buffer range overflow");
  }

  /**
   * Cold range-span refusal (See Note [B3 Message Link Inline Budget] in
   * {@link Linker}): the only string concatenation on the {@link #lookup}
   * hit path lives here, never in the hot gates.
   */
  private static IndexOutOfBoundsException refuseRangeSpan(long base, long end, long size) {
    return new IndexOutOfBoundsException(
        "lookupIPE out buffer needs [" + base + ", " + end + ") over a span of " + size);
  }

  private static IllegalStateException refuseKeyOverflow() {
    return new IllegalStateException("REFUSED: lookupIPE key address overflow");
  }

  private static IllegalStateException refuseSnapshotOverflow() {
    return new IllegalStateException("REFUSED: lookupIPE snapshot address overflow");
  }

  /**
   * IPE-D1 prior-cell carry for {@link #lookup}: every prior cell whose
   * FULL 8-byte range does not overlap {@code [base, end)} is carried
   * (closed targets dropped); overlapping cells are replaced, never
   * merged.
   */
  private static Map<Long, Addr.PointerTarget> carriedCells(
      NativeSegment out, long base, long end) {
    Map<Long, Addr.PointerTarget> cells = new LinkedHashMap<>();
    NativeSegment.PointerCellTable prior = out.pointerCells();
    if (prior != null) {
      for (Map.Entry<Long, NativeSegment.PointerCell> kept : prior.cells().entrySet()) {
        long at = kept.getKey();
        NativeSegment.PointerCell cell = kept.getValue();
        if (cell.target() == null || cell.target().isClosed()) {
          continue;
        }
        // Full-range disjointness; at+8 cannot overflow (at <= size-8).
        if (at + 8 <= base || at >= end) {
          cells.put(at, new Addr.PointerTarget(cell.target(), cell.targetOffset()));
        }
      }
    }
    return cells;
  }

  /**
   * THUNK/PAP IPE publication (Goal 0024 contract §6). THUNK entries use
   * descriptor identity ({@code tableName}/{@code label} are the
   * descriptor name, null refused; empty stays legal as the explicit
   * unknown marker, like the five always-empty fields); PAP entries use the
   * FIXED generic {@code PAP/PAP} pair (one immutable entry per shared image
   * owner — per-value descriptor names would conflict, so no per-PAP
   * provenance is claimed and a non-null PAP name refuses loudly instead of
   * being silently dropped). Type/unit/module/source stay explicitly empty
   * (unknown, never invented); {@code closureDescU32} is the native type.
   */
  private static IllegalArgumentException refuseKind(int kind) {
    return new IllegalArgumentException(
        "publishThunkPapIpe needs THUNK or PAP, have kind " + kind);
  }

  private static IllegalArgumentException refusePapName() {
    return new IllegalArgumentException(
        "publishThunkPapIpe takes no PAP name (entries are generic PAP/PAP); pass null");
  }

  static void publishThunkPapIpe(Addr keyAddr, int kind, String name, int closureDescU32) {
    if (kind == Abi.THUNK) {
      Objects.requireNonNull(name, "null THUNK descriptor name");
      IpeRegistry.publish(keyAddr, name, "", name, "", "", "", "", closureDescU32);
    } else if (kind == Abi.PAP) {
      if (name != null) {
        // See Note [IPE Lookup Cold-Refusal Outlining].
        throw refusePapName();
      }
      IpeRegistry.publish(keyAddr, "PAP", "", "PAP", "", "", "", "", closureDescU32);
    } else {
      // See Note [IPE Lookup Cold-Refusal Outlining].
      throw refuseKind(kind);
    }
  }
}
