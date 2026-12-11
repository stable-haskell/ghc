// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_void;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Set;

/**
 * The {@code array} family (SPEC-GEN S2b, R2): Array# / SmallArray# core new/read/write plus AR-2 discriminating shapes (copy / freeze / unsafeFreeze / clone / cas) plus W2-R2 size queries
 * (sizeof / getSizeof), frozen-source copies (copyArray# / copySmallArray#), and
 * immutable-array views (clone / thaw / unsafeThaw). Emitters moved from
 * {@code Primops}; {@code Primops} keeps the {@code Spec} shapes. Claims:
 * {@code primops/families/array.json}.
 *
 * <p>Note [B3 Compiler Tail Fams Perf]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Batch 138 tail-family throughput slice (Array, Bulk, Concurrency,
 * StableName, StablePtrCell, StablePtr, Tag, Ar6Gate, ClassLimits,
 * Features; every other {@code *Family} and {@code Codegen} untouched):
 * hot emission paths carry only slot loads plus the call. Class-load
 * {@code static final} {@code ClassDesc}/{@code MethodTypeDesc} constants
 * (duplicate shapes share one instance: the freeze/clone {@code
 * (HsArray,int,int)->HsArray} slice below, the StablePtr make/deRef
 * {@code (Object)->Object} shape), duplicated emitter bodies live in
 * exactly one shared lambda per shape (see the aliasing comments at each
 * {@code out.put}), and every refusal's string formatting plus exception
 * construction sits in an outlined cold builder using {@code
 * .concat(...)} (never {@code +}: zero {@code invokedynamic}
 * string-concat in hot paths and checked helpers). 100% general-purpose
 * (keyed only on lane shapes and slot identity; zero workload, symbol,
 * module, or constant recognition; zero new flags, INV-QUAL-006).
 * Byte-identical emission and refusal contracts throughout.
 */
public final class ArrayFamily implements PrimopFamilySpi {
  @Override
  public String id() {
    return "array";
  }

  // B3 allocation hoist: the dispatch fill (Codegen) and the S3 gates query
  // these on every family instantiation; a fresh Map.of()/Set.of() per call
  // is a per-query allocation with zero information. One static each.
  private static final Map<String, Handler> NO_HANDLERS = Map.of();
  private static final Set<String> NO_CODEGEN_OWNED = Set.of();
  private static final Set<String> NO_CONTROL_EFFECTS = Set.of();

  @Override
  public Map<String, Handler> handlers() {
    return NO_HANDLERS;
  }

  private static final ClassDesc CD_HS_ARRAY = ClassDesc.of("ghcjvm.rts.HsArray");
  private static final MethodTypeDesc MT_NEW_FILLED =
      MethodTypeDesc.of(CD_HS_ARRAY, CD_int, CD_Object);
  private static final MethodTypeDesc MT_ARRAY_WRITE =
      MethodTypeDesc.of(CD_void, CD_int, CD_Object);
  private static final MethodTypeDesc MT_ARRAY_READ =
      MethodTypeDesc.of(CD_Object, CD_int);
  private static final MethodTypeDesc MT_UNSAFE_FREEZE =
      MethodTypeDesc.of(CD_HS_ARRAY);
  private static final MethodTypeDesc MT_FREEZE_SLICE =
      MethodTypeDesc.of(CD_HS_ARRAY, CD_int, CD_int);
  // B3 shape table (see Note [B3 Compiler Tail Fams Perf]): the clone
  // slice carries the exact frozen (HsArray,int,int)->HsArray shape, so
  // it shares the one freeze-slice instance (byte-identical emission).
  private static final MethodTypeDesc MT_CLONE_SLICE = MT_FREEZE_SLICE;
  private static final MethodTypeDesc MT_COPY_TO =
      MethodTypeDesc.of(CD_void, CD_HS_ARRAY, CD_int, CD_int, CD_int);
  private static final MethodTypeDesc MT_ARRAY_CAX =
      MethodTypeDesc.of(CD_Object, CD_int, CD_Object, CD_Object);
  private static final MethodTypeDesc MT_ARRAY_LENGTH =
      MethodTypeDesc.of(CD_int);
  private static final MethodTypeDesc MT_ARRAY_SHRINK =
      MethodTypeDesc.of(CD_void, CD_int);
  private static final ClassDesc CD_THUNK = ClassDesc.of("ghcjvm.rts.Thunk");
  private static final MethodTypeDesc O_O = MethodTypeDesc.of(CD_Object, CD_Object);

  private static final Map<String, Primops.Emitter> EMITTERS = buildEmitters();

  /**
   * B3 cold arity-refusal builder shared by all array lanes. The {@code
   * checked} guard keeps only the length tests plus the throw on the hot
   * path; the message assembly and the {@code IllegalArgumentException}
   * construction live here so every hot entry stays well under the C2
   * {@code FreqInlineSize} budget. Previously a short slot array surfaced
   * as the JVM's own bounds refusal; valid arities emit byte-identical
   * code. Twins share one body instance per entry shape; each row keeps
   * its own name in the refusal.
   */
  private static IllegalArgumentException refuseArity(
      String op, int args, int results, int wantArgs, int wantResults) {
    return new IllegalArgumentException(
        "array ".concat(op).concat(" emitter physical slot arity: saw (")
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
        "array ".concat(op).concat(" emitter null CodeBuilder"));
  }

  /**
   * B3 cold slot-bounds refusal builder: a negative physical slot would
   * otherwise emit a corrupt classfile (or a verifier refusal far from this
   * site) instead of a fail-closed diagnostic at the offending primop.
   * Outlined so hot entries carry no error-string materialization.
   */
  private static IllegalArgumentException refuseSlot(String op, int slot) {
    return new IllegalArgumentException(
        "array ".concat(op).concat(" emitter bad physical slot: saw ")
            .concat(Integer.toString(slot)));
  }

  /** Largest admittable method-local index (JVMS max_locals is u2). */
  static final int MAX_LOCAL = 0xFFFF;

  /** W288 copyMutable word lanes (srcOff, destOff, n) proven in int range. */
  private static final int[] COPY_WORD_SLOTS = {1, 3, 4};

  /**
   * Deterministic slot guard (w285-s6a): negative or past-limit slots name
   * no allocated local. Previously only negatives refused here and an
   * oversize slot escaped into the classfile API with no op attribution.
   */
  static boolean slotRefused(int slot) {
    return slot < 0 || slot > MAX_LOCAL;
  }

  /**
   * Deterministic runtime index guard (w285-s6a): the exact condition the
   * {@code readArray#} fast lane below branches on. {@code length} is the
   * array's logical length; any negative length refuses every index.
   */
  static boolean indexRefused(long idx, long length) {
    return idx < 0 || idx >= length;
  }

  /** Slot-bounds guard: every physical slot must name an allocated local. */
  private static void requireSlots(String op, int[] args, int[] results) {
    for (int s : args) {
      if (slotRefused(s)) {
        throw refuseSlot(op, s);
      }
    }
    for (int s : results) {
      if (slotRefused(s)) {
        throw refuseSlot(op, s);
      }
    }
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

  /*
   * Note [W191-03 Array bulk-copy audit + w272-s4c empty-range parity]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Zero-length copies: an empty range is NOT out-of-bounds (upstream
   * CheckBoundsOK, compiled -fcheck-prim-bounds, drives n == 0 at
   * offsets in [-4, size+4] and expects no trap), so the copy emitter
   * below branches over HsArray.copyTo when the length slot is zero and
   * the RTS entry's fail-closed validation stays reachable exactly for
   * n != 0 (negative lengths, positive overruns). HsArray.copyTo itself
   * keeps validating every range for direct RTS callers (D-122/D-141).
   * Overlap: copyMutableArray#,
   * copySmallMutableArray#, copyArray# and copySmallArray# all lower to
   * HsArray.copyTo (System.arraycopy memmove), so same-array regions copy
   * correctly in both directions, including a copyArray# whose frozen
   * source aliases the mutable destination through unsafeFreezeArray#.
   * Negative/out-of-bounds: negative offsets/counts and overruns refuse
   * from HsArray.copyTo; the Int# lanes narrow via
   * EmitterSupport.emitExactInt (Math.toIntExact: ArithmeticException on
   * out-of-int values, never silent truncation). Arity: every copy row
   * pins (5, 0) with its own op name in the refusal (see the checked
   * wrappers at the copy registrations below).
   */
  private static Map<String, Primops.Emitter> buildEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    Primops.Emitter newArr = (cb, a, r) -> {
      EmitterSupport.emitExactInt(cb, a[0]);
      cb.aload(a[1]);
      cb.invokestatic(CD_HS_ARRAY, "newFilled", MT_NEW_FILLED);
      cb.astore(r[0]);
    };
    // W288 inline lanes (readArr/writeArr/copyMutable below): the index
    // word is proven in [0, Integer.MAX_VALUE] by two standalone long
    // compares before the carrier is ever loaded, so the hot lane narrows
    // with l2i and compares in the int domain (if_icmpge) -- no
    // Math.toIntExact helper call, no i2l widening, and no length() call
    // on guard-failed lanes. Every failing index (negative, past int
    // range, or >= logical length) falls through to the original
    // exact-int + HsArray lane, so ArithmeticException (wide) and
    // IndexOutOfBoundsException (negative/end, from HsArray.bounds) keep
    // their previous types and messages exactly. HsArray.read/write still
    // re-prove bounds internally as the final authority; the emitter only
    // removes the redundant narrowing helper on proven-valid lanes.
    Primops.Emitter writeArr = (cb, a, r) -> {
      Label slow = cb.newLabel();
      Label slowFast = cb.newLabel();
      Label done = cb.newLabel();
      cb.lload(a[1]);
      cb.lconst_0();
      cb.lcmp();
      cb.iflt(slow);
      cb.lload(a[1]);
      cb.ldc(2147483647L);
      cb.lcmp();
      cb.ifgt(slow);
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.dup();
      cb.invokevirtual(CD_HS_ARRAY, "length", MT_ARRAY_LENGTH); // [arr, len]
      cb.lload(a[1]);
      cb.l2i(); // [arr, len, idx]
      cb.if_icmpge(slowFast); // idx >= len -> slow lane; stack: [arr]
      cb.lload(a[1]);
      cb.l2i();
      cb.aload(a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "write", MT_ARRAY_WRITE);
      cb.goto_(done);
      cb.labelBinding(slowFast); // [arr]
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.aload(a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "write", MT_ARRAY_WRITE);
      cb.goto_(done);
      cb.labelBinding(slow);
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.aload(a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "write", MT_ARRAY_WRITE);
      cb.labelBinding(done);
    };
    // readArr (w285-s6a guard, W288 int-domain tightening): same proven
    // shape as writeArr above -- no Math.toIntExact call and no boxing on
    // the arr018 read loop; slow lane keeps the previous trap contracts.
    Primops.Emitter readArr = (cb, a, r) -> {
      Label slow = cb.newLabel();
      Label slowFast = cb.newLabel();
      Label done = cb.newLabel();
      cb.lload(a[1]);
      cb.lconst_0();
      cb.lcmp();
      cb.iflt(slow);
      cb.lload(a[1]);
      cb.ldc(2147483647L);
      cb.lcmp();
      cb.ifgt(slow);
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.dup();
      cb.invokevirtual(CD_HS_ARRAY, "length", MT_ARRAY_LENGTH); // [arr, len]
      cb.lload(a[1]);
      cb.l2i(); // [arr, len, idx]
      cb.if_icmpge(slowFast); // idx >= len -> slow lane; stack: [arr]
      cb.lload(a[1]);
      cb.l2i();
      cb.invokevirtual(CD_HS_ARRAY, "read", MT_ARRAY_READ);
      cb.astore(r[0]);
      cb.goto_(done);
      cb.labelBinding(slowFast); // [arr]
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.invokevirtual(CD_HS_ARRAY, "read", MT_ARRAY_READ);
      cb.astore(r[0]);
      cb.goto_(done);
      cb.labelBinding(slow);
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.invokevirtual(CD_HS_ARRAY, "read", MT_ARRAY_READ);
      cb.astore(r[0]);
      cb.labelBinding(done);
    };
    Primops.Emitter unsafeFreeze = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.invokevirtual(CD_HS_ARRAY, "unsafeFreeze", MT_UNSAFE_FREEZE);
      cb.astore(r[0]);
    };
    Primops.Emitter freezeSlice = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      EmitterSupport.emitExactInt(cb, a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "freezeSlice", MT_FREEZE_SLICE);
      cb.astore(r[0]);
    };
    Primops.Emitter cloneSlice = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      EmitterSupport.emitExactInt(cb, a[2]);
      cb.invokevirtual(CD_HS_ARRAY, "cloneSlice", MT_CLONE_SLICE);
      cb.astore(r[0]);
    };
    Primops.Emitter thawSlice = cloneSlice;
    Primops.Emitter unsafeThaw = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.invokevirtual(CD_HS_ARRAY, "unsafeThaw", MT_UNSAFE_FREEZE);
      cb.astore(r[0]);
    };
    // copyMutableArray#: src, src_off, dest, dest_off, n, State#.
    // See Note [W191-03 Array bulk-copy audit]: shared memmove body for
    // all four copy rows; each registration below keeps its own op name.
    Primops.Emitter copyMutable = (cb, a, r) -> {
      // w272-s4c empty-range parity (see the W191-03 note above): n == 0
      // touches no element, so skip the validating call entirely; any
      // nonzero length (including negative) still traps via copyTo.
      // W288: nonzero copies whose three words are proven in
      // [0, Integer.MAX_VALUE] by standalone compares (same proven shape
      // as readArr/writeArr) narrow with l2i -- three Math.toIntExact
      // helper calls fall away on the hot lane. Any negative/wide word
      // takes the exact-int slow lane, keeping ArithmeticException
      // (wide) and copyTo's IndexOutOfBoundsException (negative/overrun)
      // contracts exactly; copyTo remains the range authority.
      Label done = cb.newLabel();
      Label slow = cb.newLabel();
      cb.lload(a[4]);
      cb.lconst_0();
      cb.lcmp();
      cb.ifeq(done);
      for (int slot : COPY_WORD_SLOTS) {
        cb.lload(a[slot]);
        cb.lconst_0();
        cb.lcmp();
        cb.iflt(slow);
        cb.lload(a[slot]);
        cb.ldc(2147483647L);
        cb.lcmp();
        cb.ifgt(slow);
      }
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.aload(a[2]);
      cb.checkcast(CD_HS_ARRAY);
      cb.lload(a[1]);
      cb.l2i();
      cb.lload(a[3]);
      cb.l2i();
      cb.lload(a[4]);
      cb.l2i();
      cb.invokevirtual(CD_HS_ARRAY, "copyTo", MT_COPY_TO);
      cb.goto_(done);
      cb.labelBinding(slow);
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.aload(a[2]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      EmitterSupport.emitExactInt(cb, a[3]);
      EmitterSupport.emitExactInt(cb, a[4]);
      cb.invokevirtual(CD_HS_ARRAY, "copyTo", MT_COPY_TO);
      cb.labelBinding(done);
    };
    // casArray#: arr, ix, old, new, State# → (# State#, Int#, a #)
    // XS-OD-4: the success check resolves published link holders on both
    // sides first (the shared Thunk.derefLinkHolder helper), matching the
    // holder-transparent swap in HsArray.compareAndExchange. Shared by
    // casSmallArray#.
    Primops.Emitter casArr = (cb, a, r) -> {
      Label ok = cb.newLabel();
      Label done = cb.newLabel();
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.aload(a[2]);
      cb.aload(a[3]);
      cb.invokevirtual(CD_HS_ARRAY, "compareAndExchange", MT_ARRAY_CAX);
      // B3 raw-identity fast path (same shape as MutVarFamily's casMutVar#
      // Wave 29AE lane): derefLinkHolder is a pure function of its input,
      // so a raw prev == expect hit already proves the holder-transparent
      // match with zero static calls; only a raw miss pays the two
      // resolves. Same verdict either way, no new slots, no stack-tax
      // change (raw hit leaves [prev] for the ok lane, as before).
      cb.dup(); // prev, prev
      cb.aload(a[2]); // prev, prev, expect
      cb.if_acmpeq(ok); // raw hit -> success (stack: prev)
      cb.dup();
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.aload(a[2]);
      cb.invokestatic(CD_THUNK, "derefLinkHolder", O_O);
      cb.if_acmpeq(ok);
      cb.lconst_1();
      cb.lstore(r[0]);
      cb.astore(r[1]);
      cb.goto_(done);
      cb.labelBinding(ok);
      cb.pop();
      cb.lconst_0();
      cb.lstore(r[0]);
      cb.aload(a[3]);
      cb.astore(r[1]);
      cb.labelBinding(done);
    };

    // newArray#: Int# -> a -> State# s -> (# State# s, MutableArray# s a #)
    out.put("newArray#", checked("newArray#", 2, 1, newArr));
    // writeArray#: MutableArray# -> Int# -> a -> State# s -> State# s
    out.put("writeArray#", checked("writeArray#", 3, 0, writeArr));
    // readArray#: MutableArray# -> Int# -> State# s -> (# State# s, a #)
    out.put("readArray#", checked("readArray#", 2, 1, readArr));

    out.put("newSmallArray#", checked("newSmallArray#", 2, 1, newArr));
    out.put("writeSmallArray#", checked("writeSmallArray#", 3, 0, writeArr));
    out.put("readSmallArray#", checked("readSmallArray#", 2, 1, readArr));

    // unsafeFreezeArray#: MutableArray# -> State# -> (# State#, Array# #)
    out.put("unsafeFreezeArray#", checked("unsafeFreezeArray#", 1, 1, unsafeFreeze));
    out.put("unsafeFreezeSmallArray#", checked("unsafeFreezeSmallArray#", 1, 1, unsafeFreeze));

    // freezeArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, Array# #)
    out.put("freezeArray#", checked("freezeArray#", 3, 1, freezeSlice));
    out.put("freezeSmallArray#", checked("freezeSmallArray#", 3, 1, freezeSlice));

    // copyMutableArray#: src -> soff -> dest -> doff -> n -> State# -> State#
    out.put("copyMutableArray#", checked("copyMutableArray#", 5, 0, copyMutable));
    out.put("copySmallMutableArray#", checked("copySmallMutableArray#", 5, 0, copyMutable));

    // copyArray# / copySmallArray# (W2-R2 continuation): Array# -> Int# ->
    // MutableArray# -> Int# -> Int# -> State# -> State# (6|1, state-only).
    // Pinned type_sig matches copyMutableArray# up to the frozen source
    // carrier; both carriers are HsArray, so the existing copyMutable
    // emitter body (HsArray.copyTo, which already documents copyArray#)
    // serves both rows with no new helper, SPI, lanes, or ordering.
    out.put("copyArray#", checked("copyArray#", 5, 0, copyMutable));
    out.put("copySmallArray#", checked("copySmallArray#", 5, 0, copyMutable));

    // cloneMutableArray#: MutableArray# -> Int# -> Int# -> State# -> (# State#, MutableArray# #)
    out.put("cloneMutableArray#", checked("cloneMutableArray#", 3, 1, cloneSlice));
    out.put("cloneSmallMutableArray#", checked("cloneSmallMutableArray#", 3, 1, cloneSlice));

    // cloneArray# copies a frozen slice; thawArray# copies the same slice
    // into mutable storage. State# and the tuple's state result are VOID and
    // absent from the emitter's physical slot arrays, so each result is r[0].
    out.put("cloneArray#", checked("cloneArray#", 3, 1, freezeSlice));
    out.put("cloneSmallArray#", checked("cloneSmallArray#", 3, 1, freezeSlice));
    out.put("thawArray#", checked("thawArray#", 3, 1, thawSlice));
    out.put("thawSmallArray#", checked("thawSmallArray#", 3, 1, thawSlice));

    // unsafeThawArray# / unsafeThawSmallArray#: same closure, with the
    // informational frozen flag cleared (matching unsafeFreeze's carrier).
    out.put("unsafeThawArray#", checked("unsafeThawArray#", 1, 1, unsafeThaw));
    out.put("unsafeThawSmallArray#", checked("unsafeThawSmallArray#", 1, 1, unsafeThaw));

    // casArray#: MutableArray# -> Int# -> a -> a -> State# -> (# State#, Int#, a #)
    out.put("casArray#", checked("casArray#", 4, 2, casArr));
    out.put("casSmallArray#", checked("casSmallArray#", 4, 2, casArr));

    // indexArray#: Array# -> Int# -> (# a #)  (no State#)
    // B3 aliasing: byte-identical body to readArr above (checkcast carrier +
    // exact-int lane + invokevirtual read + single ref store; State# is
    // zero-width and elided on both rows), so both rows share the one
    // closure: one fewer lambda body in the compiler class, zero behavior
    // delta, bounds/null checks unchanged (HsArray.read owns them).
    Primops.Emitter indexArr = readArr;
    out.put("indexArray#", checked("indexArray#", 2, 1, indexArr));
    out.put("indexSmallArray#", checked("indexSmallArray#", 2, 1, indexArr));

    // sizeofArray# / sizeofMutableArray# / sizeofSmallArray# /
    // sizeofSmallMutableArray# / getSizeofSmallMutableArray# (W2-R2): logical
    // length queries. HsArray is the single carrier for all four array types,
    // so one emitter serves all five rows; the getSizeof State# positions are
    // zero-width and elided from the slot arrays (shape precedent:
    // getSizeofMutableByteArray# shares the sizeof emitter body in
    // ByteArrayFamily). The Int# result rides the long word lane (i2l
    // precedent: ReadWord8Family).
    Primops.Emitter sizeofArr = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      cb.invokevirtual(CD_HS_ARRAY, "length", MT_ARRAY_LENGTH);
      cb.i2l();
      cb.lstore(r[0]);
    };
    out.put("sizeofArray#", checked("sizeofArray#", 1, 1, sizeofArr));
    out.put("sizeofMutableArray#", checked("sizeofMutableArray#", 1, 1, sizeofArr));
    out.put("sizeofSmallArray#", checked("sizeofSmallArray#", 1, 1, sizeofArr));
    out.put("sizeofSmallMutableArray#", checked("sizeofSmallMutableArray#", 1, 1, sizeofArr));
    out.put("getSizeofSmallMutableArray#", checked("getSizeofSmallMutableArray#", 1, 1, sizeofArr));

    // shrinkSmallMutableArray# (W2-SHRINK): SmallMutableArray# -> Int# ->
    // State# -> State# (3|1, state-only). Direct HsArray.shrink reuse:
    // logical length moves down only and refuses grow/negative with
    // IndexOutOfBoundsException (R-11), matching the pinned
    // ShrinkSmallMutableArrayOp_Char "newSize <= oldSize" requirement.
    // Shape precedent: shrinkMutableByteArray# in ByteArrayFamily
    // (checkcast carrier + exact-int lane + void result).
    Primops.Emitter shrinkSmall = (cb, a, r) -> {
      cb.aload(a[0]);
      cb.checkcast(CD_HS_ARRAY);
      EmitterSupport.emitExactInt(cb, a[1]);
      cb.invokevirtual(CD_HS_ARRAY, "shrink", MT_ARRAY_SHRINK);
    };
    out.put("shrinkSmallMutableArray#", checked("shrinkSmallMutableArray#", 2, 0, shrinkSmall));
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
