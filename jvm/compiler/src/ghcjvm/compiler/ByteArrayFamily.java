// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code bytearray} family (SPEC-GEN S2b, R2): ByteArray# /
 * MutableByteArray# corpus ops against {@code ghcjvm.rts.ByteArrayOps}.
 * Emitters moved from {@code Primops}; {@code Primops} keeps the
 * {@code Spec} shapes. Claims: {@code primops/families/bytearray.json}.
 *
 * <p>B3 table-driven lowering: the index/read/write/flag rows below share
 * four shapes apart from the {@code ByteArrayOps} entry name, so they are
 * enumerated in the {@code INDEX_PAIRS}/{@code WRITE_ROWS}/{@code
 * FLAG_GROUPS} tables and lowered by the four shared helpers. The helpers
 * emit byte-identical bodies to the pre-B3 per-row lambdas (same
 * checkcast, same static descriptor, same result store); only the ~115
 * duplicate lambda classes leave the compiler.
 *
 * <p>B3 intword slice: every shape helper carries one shared cold
 * arity-refusal builder (no per-name duplication, no per-emit allocation);
 * the hot path keeps only the length tests plus the throw so every entry
 * stays well under the C2 {@code FreqInlineSize} (325 B) budget.
 */
public final class ByteArrayFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "bytearray";
  }

  // B3 allocation hoist: see ArrayFamily.NO_HANDLERS (one static per empty
  // registry; the dispatch fill and S3 gates query these per instantiation).
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_BA_OPS = ClassDesc.of("ghcjvm.rts.ByteArrayOps");
  private static final ClassDesc CD_BA = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc CD_CHARGE = ClassDesc.of("ghcjvm.rts.AllocationCharge");
  private static final MethodTypeDesc MT_FIBER_J_BA =
      MethodTypeDesc.of(CD_BA, CD_FIBER, CD_long);
  private static final MethodTypeDesc MT_FIBER_JJ_BA =
      MethodTypeDesc.of(CD_BA, CD_FIBER, CD_long, CD_long);
  private static final MethodTypeDesc MT_J_BA = MethodTypeDesc.of(CD_BA, CD_long);
  private static final MethodTypeDesc MT_JJ_BA = MethodTypeDesc.of(CD_BA, CD_long, CD_long);
  // W16-3 D2b direct lowering: same entrypoints typed on ByteArray (the
  // (Object,...) overloads stay for native-hs ABI / FinishedModuleReplay).
  // Loader allowlists ghcjvm/rts/ByteArray, so the guest checkcast below is
  // confinement-clean and lets C2 inline the exact carrier call.
  private static final MethodTypeDesc MT_BA_J = MethodTypeDesc.of(CD_long, CD_BA);
  private static final MethodTypeDesc MT_BA_BA = MethodTypeDesc.of(CD_BA, CD_BA);
  private static final MethodTypeDesc MT_BAJ_V = MethodTypeDesc.of(CD_void, CD_BA, CD_long);
  private static final MethodTypeDesc MT_BAJ_BA = MethodTypeDesc.of(CD_BA, CD_BA, CD_long);
  private static final MethodTypeDesc MT_BAJ_J = MethodTypeDesc.of(CD_long, CD_BA, CD_long);
  private static final MethodTypeDesc MT_BAJJ_V =
      MethodTypeDesc.of(CD_void, CD_BA, CD_long, CD_long);
  private static final MethodTypeDesc MT_BAJJJ_V =
      MethodTypeDesc.of(CD_void, CD_BA, CD_long, CD_long, CD_long);
  private static final MethodTypeDesc MT_BAJBAJJ_V =
      MethodTypeDesc.of(CD_void, CD_BA, CD_long, CD_BA, CD_long, CD_long);
  private static final MethodTypeDesc MT_BAJBAJJ_J =
      MethodTypeDesc.of(CD_long, CD_BA, CD_long, CD_BA, CD_long, CD_long);

  /**
   * B3 cold arity-refusal builder shared by all bytearray lanes (no
   * per-name duplication). The {@code checked} guard keeps only the length
   * tests plus the throw on the hot path; the message concat and the {@code
   * IllegalArgumentException} construction live here so every hot entry
   * stays well under the 325 B C2 inline budget. The assembly uses {@code
   * .concat} chains, never {@code +}: zero {@code invokedynamic} in the
   * checked helpers (ArrayFamily precedent). Previously a short slot
   * array surfaced as the JVM's own bounds refusal; valid arities emit
   * byte-identical code. Twins and flag groups share one checked instance
   * per entry, so the instance-sharing pins still hold.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "bytearray ".concat(op).concat(" emitter physical slot arity: saw (")
            .concat(Integer.toString(args)).concat(",")
            .concat(Integer.toString(results)).concat("), want (")
            .concat(Integer.toString(wantArgs)).concat(",")
            .concat(Integer.toString(wantResults)).concat(")"));
  }

  /** Slot count with a null-hostile sentinel: a null array saws -1, never 0. */
  private static int slotCount(int[] slots) {
    return slots == null ? -1 : slots.length;
  }

  /**
   * B3 cold null-builder refusal builder (NarrowByteArrayCasFamily parity):
   * a null {@code CodeBuilder} refuses with an attributed {@code
   * IllegalArgumentException} naming the op instead of escaping as a raw
   * {@code NullPointerException} inside the classfile API. Outlined so hot
   * entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseBuilder(String op) {
    return new IllegalArgumentException(
        "bytearray ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /**
   * B3 cold slot-bounds refusal builder: a negative physical slot would
   * otherwise emit a corrupt classfile (or a verifier refusal far from this
   * site) instead of a fail-closed diagnostic at the offending primop.
   * Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "bytearray ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)));
  }

  /**
   * W283-s4c: local slots are u2 indices in the classfile; a slot above
   * {@code 65535} would truncate or refuse obscurely inside the classfile
   * API instead of failing closed with attribution at this primop.
   */
  static final int MAX_SLOT = 65535;

  /** Slot-bounds guard: every physical slot must name an allocated local. */
  static void requireSlot(String op, int slot) {
    if (slot < 0 || slot > MAX_SLOT) {
      throw refuseSlot(op, slot);
    }
  }

  private static void requireSlots(String op, int[] args, int[] results) {
    for (int s : args) {
      requireSlot(op, s);
    }
    for (int s : results) {
      requireSlot(op, s);
    }
  }

  /**
   * W283-s4c overflow-safe bulk-range refusal mirroring the RTS
   * {@code checkCopyRange} contract for {@code set/copy/compare}
   * ({@code ByteArrayOps} validates every runtime range; this predicate
   * pins the same arithmetic at the emitter boundary). The subtraction
   * form {@code len > size - off} never computes {@code off + len}, so
   * near-{@code Long.MAX_VALUE} offsets cannot wrap into acceptance.
   * Empty ranges at {@code off == size} stay valid (upstream
   * CheckBoundsOK parity, Note [W191-03] below).
   */
  static boolean bulkRangeRefused(long off, long len, long size) {
    return off < 0L || len < 0L || size < 0L || off > size || len > size - off;
  }

  /**
   * Arity guard: fail closed on malformed slots, delegate unchanged otherwise.
   * A null builder or null slot array refuses with an op-naming {@code
   * IllegalArgumentException} (a null side saws -1, never 0, so it cannot
   * alias a valid zero-slot shape); negative slots refuse via the cold slot
   * arm. An exact-arity, non-negative shape delegates unchanged, so valid
   * arities emit byte-identical bodies. The (null, [], []) audit probe
   * refuses closed here (fail-closed parity with the ThreadFamily and
   * CatchStmFamily null-builder gates).
   */
  private static Primops.Emitter checked(String op, int wantArgs, int wantResults,
      Primops.Emitter body) {
    return (cb, a, r) -> {
      if (cb == null) {
        throw refuseBuilder(op);
      }
      int sawArgs = slotCount(a);
      int sawResults = slotCount(r);
      if (sawArgs != wantArgs || sawResults != wantResults) {
        throw refuseArity(op, sawArgs, sawResults, wantArgs, wantResults);
      }
      requireSlots(op, a, r);
      body.emit(cb, a, r);
    };
  }

  /**
   * B3 shared two-operand index shape: {@code arr[idx]} with the entry
   * name as the only row identity. Emits the exact pre-B3 body.
   */
  private static Primops.Emitter baIndex(String method) {
    return checked("index:" + method, 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, method, MT_BAJ_J);
      cb.lstore(r[0]);
    });
  }

  /**
   * B3 shared three-operand write shape: {@code arr[idx] = val} with the
   * entry name as the only row identity. Emits the exact pre-B3 body.
   */
  private static Primops.Emitter baWrite(String method) {
    return checked("write:" + method, 3, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);
      cb.lload(a[2]);

      cb.invokestatic(CD_BA_OPS, method, MT_BAJJ_V);
    });
  }

  /**
   * B3 shared single-operand flag/size shape: {@code f(arr)} with the
   * entry name as the only row identity. Emits the exact pre-B3 body.
   */
  private static Primops.Emitter baFlag(String method) {
    return checked("flag:" + method, 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);

      cb.invokestatic(CD_BA_OPS, method, MT_BA_J);
      cb.lstore(r[0]);
    });
  }

  /**
   * B3 shared carrier-preserving shape: {@code f(arr)} returning the
   * carrier with the entry name as the only row identity.
   */
  private static Primops.Emitter baSelf(String method) {
    return checked("self:" + method, 1, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);

      cb.invokestatic(CD_BA_OPS, method, MT_BA_BA);
      cb.astore(r[0]);
    });
  }

  /**
   * B3 {indexPrimop, readPrimop, entry}: the {@code readXArray#} rows are
   * byte-identical to their {@code indexXArray#} twins (same carrier,
   * same exact entry, State# zero-width on both), so both rows share one
   * emitter instance.
   */
  private static final String[][] INDEX_PAIRS = {
    {"indexCharArray#", "readCharArray#", "indexChar"},
    {"indexWideCharArray#", "readWideCharArray#", "indexWideChar"},
    {"indexIntArray#", "readIntArray#", "indexInt"},
    {"indexWordArray#", "readWordArray#", "indexWord"},
    {"indexFloatArray#", "readFloatArray#", "indexFloatBits"},
    {"indexDoubleArray#", "readDoubleArray#", "indexDoubleBits"},
    {"indexInt8Array#", "readInt8Array#", "indexInt8"},
    {"indexWord8Array#", "readWord8Array#", "indexWord8"},
    {"indexInt16Array#", "readInt16Array#", "indexInt16"},
    {"indexWord16Array#", "readWord16Array#", "indexWord16"},
    {"indexInt32Array#", "readInt32Array#", "indexInt32"},
    {"indexWord32Array#", "readWord32Array#", "indexWord32"},
    {"indexInt64Array#", "readInt64Array#", "indexInt64"},
    {"indexWord64Array#", "readWord64Array#", "indexWord64"},
    {"indexWord8ArrayAsChar#", "readWord8ArrayAsChar#", "asChar"},
    {"indexWord8ArrayAsWideChar#", "readWord8ArrayAsWideChar#", "asWideChar"},
    {"indexWord8ArrayAsInt#", "readWord8ArrayAsInt#", "asInt"},
    {"indexWord8ArrayAsWord#", "readWord8ArrayAsWord#", "asWord"},
    {"indexWord8ArrayAsFloat#", "readWord8ArrayAsFloat#", "asFloatBits"},
    {"indexWord8ArrayAsDouble#", "readWord8ArrayAsDouble#", "asDoubleBits"},
    {"indexWord8ArrayAsInt16#", "readWord8ArrayAsInt16#", "asInt16"},
    {"indexWord8ArrayAsWord16#", "readWord8ArrayAsWord16#", "asWord16"},
    {"indexWord8ArrayAsInt32#", "readWord8ArrayAsInt32#", "asInt32"},
    {"indexWord8ArrayAsWord32#", "readWord8ArrayAsWord32#", "asWord32"},
    {"indexWord8ArrayAsInt64#", "readWord8ArrayAsInt64#", "asInt64"},
    {"indexWord8ArrayAsWord64#", "readWord8ArrayAsWord64#", "asWord64"},
  };

  /** B3 {primop, entry}: the 26 three-operand {@code (BA, idx, val)} writes. */
  private static final String[][] WRITE_ROWS = {
    {"writeCharArray#", "writeChar"},
    {"writeWideCharArray#", "writeWideChar"},
    {"writeIntArray#", "writeInt"},
    {"writeWordArray#", "writeWord"},
    {"writeFloatArray#", "writeFloatBits"},
    {"writeDoubleArray#", "writeDoubleBits"},
    {"writeInt8Array#", "writeInt8"},
    {"writeWord8Array#", "writeWord8"},
    {"writeInt16Array#", "writeInt16"},
    {"writeWord16Array#", "writeWord16"},
    {"writeInt32Array#", "writeInt32"},
    {"writeWord32Array#", "writeWord32"},
    {"writeInt64Array#", "writeInt64"},
    {"writeWord64Array#", "writeWord64"},
    {"writeWord8ArrayAsChar#", "writeAsChar"},
    {"writeWord8ArrayAsWideChar#", "writeAsWideChar"},
    {"writeWord8ArrayAsInt#", "writeAsInt"},
    {"writeWord8ArrayAsWord#", "writeAsWord"},
    {"writeWord8ArrayAsFloat#", "writeAsFloatBits"},
    {"writeWord8ArrayAsDouble#", "writeAsDoubleBits"},
    {"writeWord8ArrayAsInt16#", "writeAsInt16"},
    {"writeWord8ArrayAsWord16#", "writeAsWord16"},
    {"writeWord8ArrayAsInt32#", "writeAsInt32"},
    {"writeWord8ArrayAsWord32#", "writeAsWord32"},
    {"writeWord8ArrayAsInt64#", "writeAsInt64"},
    {"writeWord8ArrayAsWord64#", "writeAsWord64"},
  };

  /**
   * B3 {entry, primops...}: single-operand {@code (BA)} flags and sizes.
   * Rows naming the same entry share one emitter instance.
   */
  private static final String[][] FLAG_GROUPS = {
    {"isPinned", "isMutableByteArrayPinned#", "isByteArrayPinned#"},
    {"isWeaklyPinned", "isByteArrayWeaklyPinned#", "isMutableByteArrayWeaklyPinned#"},
    {"sizeof", "sizeofByteArray#", "sizeofMutableByteArray#", "getSizeofMutableByteArray#"},
  };

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /*
   * Note [W191-03 ByteArray bulk-copy audit + w272-s4c empty-range parity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Zero-length ranges: an empty range is NOT out-of-bounds (upstream
   * CheckBoundsOK, compiled -fcheck-prim-bounds, drives n == 0 at
   * offsets in [-4, size+4] for set/copy/compare and expects no trap),
   * so the set/copy/compare emitters below branch over the RTS entries
   * when the length slot is zero (compare then yields 0) and the RTS
   * fail-closed validation stays reachable exactly for n != 0
   * (negative lengths, positive overruns). ByteArrayOps itself keeps
   * validating every range for direct RTS callers (D-122/D-141).
   * Overlap: copyByteArray#, copyMutableByteArray# and
   * copyMutableByteArrayNonOverlapping# share the one memmove entry
   * (ByteArray.copy over MemorySegment.copy, correct in both directions
   * on same-buffer overlap), so overlapping same-buffer copies land
   * correctly; the NonOverlapping disjoint-spans promise stays an
   * unchecked caller-side contract (the AddrCopyFamily precedent) and
   * routing it through the safe entry keeps a violated promise correct.
   * Negative/out-of-bounds: checkSize refuses negative offsets/counts
   * (IndexOutOfBoundsException) and out-of-int sizes (ArithmeticException,
   * never silent truncation); overruns refuse from checkCopyRange. Arity:
   * the copy triple shares one checked(..., 5, 0) instance pinned as
   * "copy" (see the copy registrations below).
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    // Guest logical allocation accounting, first slice (bytearray only):
    // the charged wrappers allocate first and debit exactly once after
    // success (16+roundUp8(payload) shape count). The running fiber
    // rides local slot 1 (AllocationCounterFamily precedent). Direct
    // ByteArrayOps calls elsewhere stay uncharged (non-guest paths).
    out.put("newByteArray#", checked("newByteArray#", 1, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.lload(a[0]);

      cb.invokestatic(CD_CHARGE, "newByteArrayCharged", MT_FIBER_J_BA);
      cb.astore(r[0]);
    }));
    out.put("newPinnedByteArray#", checked("newPinnedByteArray#", 1, 1, (cb, a, r) -> {
      cb.aload(1);
      cb.lload(a[0]);

      cb.invokestatic(CD_CHARGE, "newPinnedByteArrayCharged", MT_FIBER_J_BA);
      cb.astore(r[0]);
    }));
    out.put("newAlignedPinnedByteArray#",
        checked("newAlignedPinnedByteArray#", 2, 1, (cb, a, r) -> {
          cb.aload(1);
          cb.lload(a[0]);
          cb.lload(a[1]);

          cb.invokestatic(CD_CHARGE, "newAlignedPinnedByteArrayCharged", MT_FIBER_JJ_BA);
          cb.astore(r[0]);
        }));
    // B3: one shared instance per entry; the loop only names rows.
    for (String[] g : FLAG_GROUPS) {
      Primops.Emitter one = baFlag(g[0]);
      for (int i = 1; i < g.length; i++) {
        out.put(g[i], one);
      }
    }
    out.put("shrinkMutableByteArray#", checked("shrinkMutableByteArray#", 2, 0, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "shrink", MT_BAJ_V);
    }));
    out.put("resizeMutableByteArray#", checked("resizeMutableByteArray#", 2, 1, (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);

      cb.invokestatic(CD_BA_OPS, "resize", MT_BAJ_BA);
      cb.astore(r[0]);
    }));
    out.put("unsafeFreezeByteArray#", baSelf("freeze"));
    out.put("unsafeThawByteArray#", baSelf("thaw"));
    // B3: index/read twins share one instance per entry (see INDEX_PAIRS).
    for (String[] e : INDEX_PAIRS) {
      Primops.Emitter one = baIndex(e[2]);
      out.put(e[0], one);
      out.put(e[1], one);
    }
    // B3: the 26 writes share the (BA, idx, val) shape (see WRITE_ROWS).
    for (String[] e : WRITE_ROWS) {
      out.put(e[0], baWrite(e[1]));
    }
    out.put("compareByteArrays#", checked("compareByteArrays#", 5, 1, (cb, a, r) -> {
      // w272-s4c empty-range parity: n == 0 compares equal (0) at any offsets.
      Label done = cb.newLabel();
      Label empty = cb.newLabel();
      cb.lload(a[4]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(empty);
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.checkcast(CD_BA);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "compare", MT_BAJBAJJ_J);
      cb.lstore(r[0]);
      cb.goto_(done);
      cb.labelBinding(empty);
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.labelBinding(done);
    }));
    // B3: the three copy rows name the same entry with the same descriptor,
    // so they share one emitter instance (overlap semantics stay in
    // ByteArrayOps.copy, owned by the RTS side).
    // See Note [W191-03 ByteArray bulk-copy audit].
    Primops.Emitter copy = checked("copy", 5, 0, (cb, a, r) -> {
      // w272-s4c empty-range parity: n == 0 touches no byte; skip the call.
      Label done = cb.newLabel();
      cb.lload(a[4]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(done);
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);
      cb.aload(a[2]);
      cb.checkcast(CD_BA);
      cb.lload(a[3]);
      cb.lload(a[4]);

      cb.invokestatic(CD_BA_OPS, "copy", MT_BAJBAJJ_V);
      cb.labelBinding(done);
    });
    out.put("copyByteArray#", copy);
    out.put("copyMutableByteArray#", copy);
    out.put("copyMutableByteArrayNonOverlapping#", copy);
    out.put("setByteArray#", checked("setByteArray#", 4, 0, (cb, a, r) -> {
      // w272-s4c empty-range parity: len == 0 writes no byte; skip the call.
      Label done = cb.newLabel();
      cb.lload(a[2]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(done);
      cb.aload(a[0]);
      cb.checkcast(CD_BA);
      cb.lload(a[1]);
      cb.lload(a[2]);
      cb.lload(a[3]);

      cb.invokestatic(CD_BA_OPS, "set", MT_BAJJJ_V);
      cb.labelBinding(done);
    }));
    return Map.copyOf(out);
  }

  @Override
  public Map<String, Primops.Emitter> emitters() {
    return EMITTERS;
  }

  @Override
  public Set<String> codegenOwned() {
    return NO_CODEGEN_OWNED;
  }

  @Override
  public Set<String> controlEffects() {
    return NO_CONTROL_EFFECTS;
  }
}
