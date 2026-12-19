// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.WeakHashMap;

/**
 * First faithful {@code unpackClosure#} source slice (Goal 0028).
 *
 * <p>Status entry: {@link #unpack} returns {@link Abi#RETURN} with the
 * pinned triple on the reference bank ({@code r[0]} the {@link
 * Info#heapInfo} struct-base {@code Addr#}, {@code r[1]} a fresh frozen
 * {@code ByteArray#} of the <em>entire</em> closure raw bytes including
 * the 8-byte header, {@code r[2]} a fresh frozen payload {@code Array#}),
 * or {@link Abi#FAULT} with a {@code REFUSED} diagnostic. The result
 * order is the pinned {@code a -> (# Addr#, ByteArray#, Array# b #)}
 * ({@code PrimOps.cmm} {@code return (info, dat_arr, ptrArray)}), never
 * swapped. On any fault both banks keep their prior values; on return
 * {@code r[3..]} are nulled (live extent) and the word bank is untouched.
 * The explicit stack is never touched. Nothing is entered, forced,
 * parked, or scheduled.
 *
 * <p>SECOND CARRIER (Goal 0024 THUNK/PAP seam): dynamic UNEVALUATED
 * non-CAF {@link Thunk} closures unpack through the no-force gate
 * ({@link #unpack} dispatches to the THUNK path: validated, lazily
 * attached, two-header-word data image, fresh frozen payload array).
 *
 * <p>WAVE 303 CARRIERS (ghc-heap {@code heap_all}/{@code T21622}):
 * {@link Pap} values and bare FUNCTION entries unpack through the
 * carrier arms in {@link #unpackCarrier} (the resolved FUNCTION
 * descriptor is the function value in the eager lanes), constructors
 * admit guest-valued pointer fields, and ByteArray/HsArray/MutVar/
 * MVar/TVar/{@link Weak}/{@link Bco}/mkApUpd0-AP carriers decode at
 * their pinned native types and layouts. See Note [Wave 303 ghc-heap
 * Carrier Unpack] below for the per-carrier slot honesty rules.
 *
 * <p>FIRST SLICE: pointer-free NONEMPTY full-word {@code Int#}/{@code
 * Word#}/{@code Double#} constructors only (every field 8 bytes at
 * payload offsets {@code 0/8/16...}). Everything else refuses loudly
 * with a named fault: null/non-constructor carriers, non-{@code
 * CONSTRUCTOR} descriptors, legacy descriptors without manifest
 * metadata, empty (nullary) shapes, any pointer or {@code Addr#} field,
 * any narrow (8/16/32-bit, Float) or unknown lane, non-positive tags,
 * shape/extent mismatches between the descriptor and the {@link Con}
 * carrier, descriptors without heap metadata, and heap records that
 * disagree with the admitted shape. There are no zero/fake pointer
 * bytes anywhere: the payload array is a fresh empty frozen array and
 * the payload section carries exact numerics only.
 *
 * <p>FROZEN HEADER DECISION (integrator-owned, explicit target-defined
 * behavior): the JVM exposes no numeric info pointers, and native
 * headers are run-varying addresses no test can assert exactly. The
 * {@code ByteArray#} header slot (first 8 bytes, little-endian u64)
 * therefore carries a STABLE PER-IMAGE ORDINAL from the private
 * canonical map below (first-observation order within a run, starting at
 * 1). Same constructor ({@code Info} identity) always yields the same
 * ordinal; distinct constructors yield distinct ordinals. The
 * AUTHORITATIVE key remains the {@code Addr} pair: struct/key exactness
 * is asserted separately through the returned struct address.
 *
 * <p>REAL SEAM BINDING (Goal 0028 heap seam, batch 9): constructor
 * metadata comes ONLY from the {@link Info#heapInfo} record the {@link
 * Linker} attached — a null record refuses loudly with a named fault
 * and nothing is ever inferred. The members bound here are {@code
 * structAddr} (the returned {@code r[0]}), {@code keyAddr} (the {@link
 * #canonicalKey} check seam; the {@link
 * StackDecodeItbl#lookupImageByKey} roundtrip is asserted by the
 * focused check), the zero-based {@code constrTag}, the {@code
 * ptrCount}, the PACKED-WORD {@code nonptrCount}, and the
 * payload-relative {@code fieldOffsets} (raw byte index {@code 8 +
 * offset}). The admitted shape cross-checks every member: {@code
 * ptrCount == 0}, {@code nonptrCount == fieldCount}, {@code constrTag ==
 * info.tag - 1}, and offsets exactly {@code 0/8/16...}; any
 * disagreement refuses loudly instead of silently mis-unpacking. This
 * slice materializes NO info-table images and performs NO layout
 * arithmetic of its own: there is no private {@code constrNativeType},
 * no struct/key synthesis, and no count derivation outside the seam.
 *
 * <p>QUEUED BEHIND THE INTEGRATOR (not this slice): family /
 * registration / Codegen / Loader wiring; fixture execution behind the
 * single heavy lease.
 *
 * <p>Registries: exactly ONE private static map ({@code Info} identity
 * to frozen-header ordinal), guarded by one lock. Values are plain
 * ordinals; keys are WEAK references to RTS descriptors (never strong:
 * a strong static key would pin the descriptor's {@code Code} and its
 * statics with no lifecycle clear), never guest closures or snapshots.
 * No addresses are retained here (the struct/key pair lives in the
 * seam-owned heap record), so this map holds no guest edges and no
 * storage. Canonicalization is fully synchronized, so ordinals are
 * deterministic within a run for live descriptors.
 *
 * <p>Known first-slice limitation: {@link Con.ConN} exposes no lane
 * lengths, so a {@code ConN} carrying MORE words than the descriptor
 * declares (overhang) is unobservable and unchecked; fewer words, or
 * any reference lane, faults loudly. Consistent producers never
 * overhang.
 */
public final class UnpackClosureOps {
  private UnpackClosureOps() {}

  // Note [B3 RTS Spark/Spec Inline Budget]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The C2 FreqInlineSize budget (325 B) governs every hot entry in the
  // RTS spark/spec/PAP-specializer/closure-inspect lane (SparkPool.create /
  // turn / pending, SparkPrimopOps.par / spark / getSpark / numSparks /
  // fizzled, SpeculationProfiler fast/record paths,
  // SpeculativeEvalBootstrap.bootstrap / warmupProbe / eagerBounded,
  // ThunkClosureSizeOps.thunkSizeWords, ThunkPapLayout facts,
  // PapSpecializer observe / tryEnter* hooks, UnpackClosureOps.unpack,
  // WhereFromOps.whereFrom). The success paths below build no strings, so
  // no invokedynamic concat executes on them; every REFUSED diagnostic,
  // resize/overflow guard message, and OOM fallback lives in a private
  // cold refuse* helper (never inlined into the hot body at 325 B). The
  // outlining is order- and value-preserving: each helper records exactly
  // the fault the inline arm recorded, and returns it. No new flags, no
  // workload-specific arms (INV-QUAL-006).
  //
  // Related allocation wins in this slice: SparkPool.capCount answers the
  // fixed pool count with no boxing snapshot (getSpark# no longer pays an
  // ArrayList plus per-cap Integer on the hot path), and SparkPool.turn
  // reads each deque once per call.

  /** Machine word size in bytes. */
  private static final int WORD_BYTES = 8;

  /** Guard for {@link #ORDINALS} and {@link #nextOrdinal}. */
  private static final Object ORDINAL_LOCK = new Object();
  /**
   * Frozen-header ordinals by exact {@code Info} identity ({@code Info} is
   * final and defines no equality, so this is identity-keyed). WEAK keys
   * (RO-HIGH-3): a strong static entry would pin {@code Info.code} and the
   * generated {@code Code}'s statics indefinitely with no lifecycle clear,
   * violating the no-guest-globals invariant. Values are plain {@code
   * Long} ordinals with no back-reference, so collection of an unreachable
   * descriptor drops its entry; live descriptors keep stable ordinals.
   * Still guarded by {@link #ORDINAL_LOCK} ({@code WeakHashMap} is not
   * thread-safe). The single private registry of this slice.
   */
  private static final WeakHashMap<Info, Long> ORDINALS = new WeakHashMap<>();
  /** Next frozen-header ordinal; starts at 1 (0 is never a header). */
  private static long nextOrdinal = 1;

  /**
   * {@code unpackClosure#} over one heap value (first slice:
   * pointer-free nonempty full-word constructors only).
   *
   * @param f the running fiber; non-null
   * @param closure the value to unpack; only admitted constructors
   *     return, everything else faults with a named {@code REFUSED}
   *     diagnostic
   * @return {@link Abi#RETURN} with {@code r[0]} the heap struct-base
   *     {@code Addr#}, {@code r[1]} the fresh frozen whole-closure
   *     {@code ByteArray#}, {@code r[2]} the fresh empty frozen payload
   *     array (stale reference registers cleared), or {@link Abi#FAULT}
   *     with a {@code REFUSED} diagnostic and both banks preserved
   * @throws NullPointerException when {@code f} is null
   */
  public static int unpack(Fiber f, Object closure) {
    if (f == null) {
      throw new NullPointerException("UnpackClosureOps.unpack fiber");
    }
    // Wave 303 carrier arms (ghc-heap heap_all/T21622): PAP/FUN, arrays,
    // cells, Weak, BCO, AP, and bare FUNCTION entries decode here so the
    // thunk/constructor cascades below stay within their inline budget.
    int carrier = unpackCarrier(f, closure);
    if (carrier >= 0) {
      return carrier;
    }
    if (closure instanceof Thunk thunk) {
      return unpackThunk(f, thunk);
    }
    if (!(closure instanceof Con con)) {
      return refuseNonConstructor(f);
    }
    return unpackCon(f, con);
  }

  /**
   * Constructor arm of {@link #unpack}: full-word payload lanes plus
   * lifted/unlifted/boxed pointer fields holding guest heap values (the
   * ghc-heap {@code Just}-shape case: pointers-first heap image with
   * zero placeholder slots, real references in the payload array).
   * Narrow lanes, Addr# fields, non-guest references, shape/extent
   * mismatches, and heap-record disagreements refuse named, banks
   * preserved. Outlined from {@link #unpack} for the inline budget.
   */
  private static int unpackCon(Fiber f, Con con) {
    Info info = con.info;
    if (info == null || info.kind != Abi.CONSTRUCTOR) {
      return refuseBadKind(f);
    }
    if (!info.hasSemanticFieldReps()) {
      return refuseLegacy(f);
    }
    int fields = info.fieldCount();
    if (fields == 0) {
      return refuseEmpty(f);
    }
    if (fields > (Integer.MAX_VALUE - WORD_BYTES) / WORD_BYTES) {
      return refuseHuge(f, fields);
    }
    int refFields = 0;
    int wordFields = 0;
    for (int i = 0; i < fields; i++) {
      String refusal = laneRefusal(info, i);
      if (refusal != null) {
        return f.fault(refusal);
      }
      if (info.fieldIsClosure(i)) {
        refFields++;
      } else {
        wordFields++;
      }
    }
    Object[] refs = new Object[refFields];
    for (int k = 0; k < refFields; k++) {
      try {
        refs[k] = con.ref(k);
      } catch (IndexOutOfBoundsException shortShape) {
        return refuseRefCount(f, refFields, k);
      }
      if (!isGuestValue(refs[k])) {
        return refusePointerField(f, k);
      }
    }
    if (hasRefBeyond(con, refFields)) {
      return refuseExtraRef(f, refFields);
    }
    long[] words = new long[wordFields];
    for (int k = 0; k < wordFields; k++) {
      try {
        words[k] = con.word(k);
      } catch (IndexOutOfBoundsException shortShape) {
        return refuseWordCount(f, wordFields, k);
      }
    }
    if (hasWordBeyond(con, wordFields)) {
      return refuseExtraWord(f, wordFields);
    }
    if (info.tag < 1) {
      return refuseBadTag(f, info.tag);
    }
    Info.HeapInfo heap = info.heapInfo();
    if (heap == null) {
      return refuseNoHeap(f);
    }
    if (!shapeMatchesHeap(heap, info, refFields, wordFields)) {
      return refuseHeapDisagree(f, heap, fields, info.name);
    }
    long ordinal = ordinal(info);
    return publishUnpackedCon(f, heap, ordinal, refs, words);
  }

  /** Cold lane-extraction refusals for the constructor arm (see {@link #unpackCon}). */
  private static int refuseRefCount(Fiber f, int want, int have) {
    return f.fault("REFUSED: unpackClosure# shape/extent mismatch: descriptor has " + want
        + " reference fields but shape carries " + have);
  }

  private static int refuseExtraRef(Fiber f, int declared) {
    return f.fault("REFUSED: unpackClosure# shape/extent mismatch: shape carries reference"
        + " field(s) beyond the " + declared + " the descriptor admits");
  }

  private static int refuseWordCount(Fiber f, int want, int have) {
    return f.fault("REFUSED: unpackClosure# shape/extent mismatch: descriptor has " + want
        + " word fields but shape carries " + have);
  }

  private static int refuseExtraWord(Fiber f, int declared) {
    return f.fault("REFUSED: unpackClosure# shape/extent mismatch: shape carries word"
        + " field(s) beyond the " + declared + " the descriptor admits");
  }

  private static int refusePointerField(Fiber f, int index) {
    return f.fault("REFUSED: unpackClosure# on a constructor with a non-guest pointer field"
        + " at index " + index + " (partial: heap-value references only)");
  }

  private static boolean hasRefBeyond(Con con, int refFields) {
    try {
      con.ref(refFields);
      return true;
    } catch (IndexOutOfBoundsException absent) {
      return false;
    }
  }

  private static boolean hasWordBeyond(Con con, int wordFields) {
    try {
      con.word(wordFields);
      return true;
    } catch (IndexOutOfBoundsException absent) {
      return false;
    }
  }

  /**
   * Whether one captured/field reference is a guest heap value that may
   * ride in the payload {@code Array#} unentered: the {@link HeapAddrOps}
   * admission set plus dialect BCO carriers. Anything else (JDK values,
   * descriptors of non-function kinds, null) refuses the observation.
   */
  static boolean isGuestValue(Object value) {
    return value instanceof Con || value instanceof Pap || value instanceof Thunk
        || value instanceof MutVar || value instanceof MVar || value instanceof TVar
        || value instanceof HsArray || value instanceof ByteArray || value instanceof Weak
        || value instanceof Bco
        || (value instanceof Info info && info.kind == Abi.FUNCTION && info.code != null);
  }

  /**
   * Cold constructor publish (see {@link #unpackCon}): pointers-first
   * image {@code [ordinal, refFields x 0, words...]} (ptr slots are
   * NON-ADDRESSES, exactly as on the THUNK arm) and the payload array
   * carrying the classified references in slot order.
   */
  private static int publishUnpackedCon(
      Fiber f, Info.HeapInfo heap, long ordinal, Object[] refs, long[] words) {
    ByteArray bytes;
    try {
      ByteArray out = new ByteArray(WORD_BYTES * (1 + refs.length + words.length));
      out.writeInt64(0, ordinal);
      for (int i = 0; i < words.length; i++) {
        out.writeInt64(WORD_BYTES * (1 + refs.length + i), words[i]);
      }
      bytes = out.freeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload allocation failed");
    }
    HsArray ptrs;
    try {
      HsArray arr = new HsArray(refs.length);
      for (int i = 0; i < refs.length; i++) {
        arr.write(i, refs[i]);
      }
      ptrs = arr.unsafeFreeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload array allocation failed");
    }
    f.r[0] = heap.structAddr();
    f.r[1] = bytes;
    f.r[2] = ptrs;
    for (int i = 3; i < f.r.length; i++) {
      f.r[i] = null;
    }
    return Abi.RETURN;
  }

  /**
   * Cold success-path materialization for the constructor arm (see Note [B3
   * RTS Spark/Spec Inline Budget]): builds the frozen whole-closure image
   * and the empty payload array and publishes the pinned triple. Outlined so
   * the hot gate cascade in {@link #unpack} stays under the inline budget;
   * the values, order, and faults are identical. The payload index is the
   * verified full-word stride directly (no offsets re-read, no extra
   * allocation on the success path).
   */
  private static int publishUnpackedWords(
      Fiber f, Info.HeapInfo heap, long ordinal, long[] words, int fields) {
    ByteArray bytes;
    try {
      ByteArray out = new ByteArray(WORD_BYTES + WORD_BYTES * fields);
      out.writeInt64(0, ordinal);
      for (int i = 0; i < fields; i++) {
        out.writeInt64(WORD_BYTES * (1 + i), words[i]);
      }
      bytes = out.freeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload allocation failed");
    }
    HsArray ptrs;
    try {
      ptrs = new HsArray(0);
      ptrs.unsafeFreeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload array allocation failed");
    }
    f.r[0] = heap.structAddr();
    f.r[1] = bytes;
    f.r[2] = ptrs;
    for (int i = 3; i < f.r.length; i++) {
      f.r[i] = null;
    }
    return Abi.RETURN;
  }

  /**
   * Cold constructor-path refusal builders (see Note [B3 RTS Spark/Spec
   * Inline Budget]): each records exactly the fault the inline arm recorded.
   * Never on the success path; never inlined into the hot body at 325 B.
   */
  private static int refusePap(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on a PAP"
        + " (fun is a descriptor, not a closure; no honest mapping exists)");
  }

  private static int refuseNonConstructor(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on a non-constructor value"
        + " (partial: pointer-free nonempty full-word constructors only)");
  }

  private static int refuseBadKind(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on a non-CONSTRUCTOR descriptor"
        + " (partial: pointer-free nonempty full-word constructors only)");
  }

  private static int refuseLegacy(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on a legacy constructor descriptor"
        + " without manifest metadata (never inferred)");
  }

  private static int refuseEmpty(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on an empty (nullary) constructor"
        + " (partial: nonempty constructors only)");
  }

  private static int refuseHuge(Fiber f, int fields) {
    return f.fault("REFUSED: unpackClosure# on a constructor with " + fields
        + " fields (payload exceeds addressable bytes)");
  }

  private static int refuseBadTag(Fiber f, int tag) {
    return f.fault("REFUSED: unpackClosure# on a constructor with non-positive tag "
        + tag + " (partial: ordinary tagged DataCons only)");
  }

  private static int refuseNoHeap(Fiber f) {
    return f.fault("REFUSED: unpackClosure# on a constructor descriptor"
        + " without heap metadata (Info.heapInfo unavailable; never inferred)");
  }

  /**
   * The admitted-shape cross-check over the seam-owned heap record (pure:
   * records nothing). Outlined from {@link #unpack} with the heap-disagree
   * diagnostic so the hot body keeps one call and one branch.
   */
  private static boolean shapeMatchesHeap(Info.HeapInfo heap, Info info, int refFields,
      int wordFields) {
    return heap.ptrCount() == refFields
        && heap.nonptrCount() == wordFields
        && heap.constrTag() == info.tag - 1
        && offsetsEqual(heap.fieldOffsets(), HeapClosureOps.fieldOffsets(info));
  }

  /** Pure offset-array equality (records nothing; see {@link #shapeMatchesHeap}). */
  private static boolean offsetsEqual(int[] a, int[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  private static int refuseHeapDisagree(Fiber f, Info.HeapInfo heap, int fields, String name) {
    return f.fault("REFUSED: unpackClosure# heap record disagrees with the admitted shape:"
        + " ptrs=" + heap.ptrCount() + " nonptrs=" + heap.nonptrCount()
        + " tag=" + heap.constrTag() + " for " + fields
        + " full-word fields of " + name);
  }

  /**
   * Cold THUNK-path refusal builders (see Note [B3 RTS Spark/Spec Inline
   * Budget]): each records exactly the fault the inline arm recorded.
   */
  private static int refuseThunkHuge(Fiber f, int ptrs, int nonptrs) {
    return f.fault("REFUSED: unpackClosure# on a THUNK with " + ptrs + "p/"
        + nonptrs + "n (payload exceeds addressable bytes)");
  }

  private static int refuseThunkAttach(Fiber f, String detail) {
    return f.fault("REFUSED: unpackClosure# on a THUNK: attach failed (" + detail + ")");
  }

  /**
   * {@code unpackClosure#} over a THUNK carrier (Goal 0024 THUNK/PAP seam):
   * full no-force validation, then lazy attach, then the pinned triple
   * with the TWO-header-word THUNK data image ({@code [ordinal@0,
   * reserved0@8, ptrs x 8 ZERO bytes, ...words]}, total {@code
   * 8*(2+ptrs+nptrs)}; ptr slots are NON-ADDRESSES, never interpreted)
   * and a fresh frozen payload {@code Array#} holding the classified
   * pointers in slot order (never forced). Ordinals share the canonical
   * per-{@code Info} map with constructors. On any fault both banks keep
   * their prior values; the explicit stack is never touched.
   */
  private static int unpackThunk(Fiber f, Thunk thunk) {
    StackDecodeItbl.ThunkObservation obs;
    try {
      obs = StackDecodeItbl.validateThunk(thunk, "unpackClosure#");
    } catch (StackDecodeItbl.ThunkGateRefusal refused) {
      return f.fault(refused.getMessage());
    }
    long total = 16L + 8L * obs.ptrs + 8L * obs.nonptrs;
    if (total > Integer.MAX_VALUE) {
      return refuseThunkHuge(f, obs.ptrs, obs.nonptrs);
    }
    Info.HeapInfo heap;
    try {
      heap = StackDecodeItbl.attachThunkInfo(thunk.info, obs.ptrs, obs.nonptrs);
    } catch (StackClone.CloneFailedException
        | IllegalStateException
        | IllegalArgumentException attachFailed) {
      // IllegalArgumentException covers a hostile descriptor name the IPE
      // encoder refuses (e.g. an unpaired surrogate): fail closed with a
      // named fault, never an uncaught throw. The record stays null: the
      // publish precedes the attach, so nothing is half-published.
      return refuseThunkAttach(f, attachFailed.getMessage());
    }
    long ordinal = ordinal(thunk.info);
    return publishUnpackedThunk(f, heap, ordinal, obs);
  }

  /**
   * Cold success-path materialization for the THUNK arm (see Note [B3 RTS
   * Spark/Spec Inline Budget]): builds the frozen two-header-word data image
   * and payload array and publishes the pinned triple. Outlined so the hot
   * gate cascade in {@link #unpackThunk} stays under the inline budget; the
   * values, order, and faults are identical.
   */
  private static int publishUnpackedThunk(
      Fiber f, Info.HeapInfo heap, long ordinal, StackDecodeItbl.ThunkObservation obs) {
    ByteArray bytes;
    try {
      ByteArray out = new ByteArray(ThunkPapLayout.dataSizeBytes(obs.ptrs, obs.nonptrs));
      out.writeInt64(0, ordinal);
      out.writeInt64(8, ThunkPapLayout.THUNK_HEADER_RESERVED);
      for (int k = 0; k < obs.ptrs; k++) {
        out.writeInt64(16 + 8 * k, 0L);
      }
      int base = ThunkPapLayout.numericBase(obs.ptrs);
      for (int j = 0; j < obs.nonptrs; j++) {
        out.writeInt64(base + 8 * j, obs.words[j]);
      }
      bytes = out.freeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload allocation failed");
    }
    HsArray ptrs;
    try {
      HsArray arr = new HsArray(obs.ptrs);
      for (int k = 0; k < obs.ptrs; k++) {
        arr.write(k, obs.refs[k]);
      }
      ptrs = arr.unsafeFreeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload array allocation failed");
    }
    f.r[0] = heap.structAddr();
    f.r[1] = bytes;
    f.r[2] = ptrs;
    for (int i = 3; i < f.r.length; i++) {
      f.r[i] = null;
    }
    return Abi.RETURN;
  }

  /**
   * The refusal diagnostic for field {@code i}, or null when the lane is
   * an admitted full-word payload lane. Pure: records nothing.
   */
  private static String laneRefusal(Info info, int i) {
    byte rep = info.fieldRep(i);
    switch (rep) {
      case Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE:
        return null;
      case Abi.REP_REF:
        if (info.fieldIsClosure(i)) {
          // Lifted/unlifted/boxed pointer fields are admitted (wave 303):
          // the constructor arm guest-gates each carrier reference and
          // places classified references in the payload array.
          return null;
        }
        if ("addr".equals(info.fieldSemanticRep(i))) {
          return "REFUSED: unpackClosure# on a constructor with an Addr# field"
              + " at index " + i + " (partial: pointer-free constructors only)";
        }
        return "REFUSED: unpackClosure# on a constructor with a reference-lane"
            + " field at index " + i + " (partial: pointer-free constructors only)";
      case Abi.REP_INT8, Abi.REP_INT16, Abi.REP_INT32,
          Abi.REP_WORD8, Abi.REP_WORD16, Abi.REP_WORD32, Abi.REP_FLOAT:
        return "REFUSED: unpackClosure# on a constructor with a narrow lane " + rep
            + " at index " + i + " (partial: full-word Int#/Word#/Double# fields only)";
      default:
        return "REFUSED: unpackClosure# on a constructor with unknown lane " + rep
            + " at index " + i;
    }
  }

  /**
   * Word-lane field values in field order, cross-checked against the
   * descriptor extent. Returns null after recording a named fault on any
   * shape/extent mismatch.
   */
  private static long[] shapeWords(Fiber f, Con con, int fields) {
    if (con instanceof Con.W1 w1) {
      return fields == 1 ? new long[] {w1.w0} : refuseShapeWords(f, fields, 1);
    }
    if (con instanceof Con.W2 w2) {
      return fields == 2 ? new long[] {w2.w0, w2.w1} : refuseShapeWords(f, fields, 2);
    }
    if (con instanceof Con.W3 w3) {
      return fields == 3 ? new long[] {w3.w0, w3.w1, w3.w2} : refuseShapeWords(f, fields, 3);
    }
    if (con instanceof Con.W4 w4) {
      return fields == 4 ? new long[] {w4.w0, w4.w1, w4.w2, w4.w3}
          : refuseShapeWords(f, fields, 4);
    }
    if (con instanceof Con.ConN nn) {
      return conNWords(f, nn, fields);
    }
    if (con instanceof Con.C0) {
      return refuseEmptyShape(f, fields);
    }
    // The reference-shape arm runs only for already-refused carriers (every
    // admitted word shape returned above), so it lives in one cold
    // predicate with zero success-path cost.
    if (isRefShape(con)) {
      return refuseRefShape(f);
    }
    return refuseUnknownShape(f);
  }

  /**
   * Cold reference-shape predicate (see Note [B3 RTS Spark/Spec Inline
   * Budget]): true for every reference-carrying {@link Con} shape the
   * admitted word-only slice refuses. Pure: records nothing.
   */
  private static boolean isRefShape(Con con) {
    return con instanceof Con.R1 || con instanceof Con.R2 || con instanceof Con.W1R1
        || con instanceof Con.R3 || con instanceof Con.R4 || con instanceof Con.W1R2
        || con instanceof Con.W1R3 || con instanceof Con.W1R4
        || con instanceof Con.W2R1 || con instanceof Con.W2R2 || con instanceof Con.W2R3
        || con instanceof Con.W3R1
        || con instanceof Con.R5 || con instanceof Con.R6
        || con instanceof Con.R7 || con instanceof Con.R8;
  }

  /**
   * Cold shape/extent refusal builders (see Note [B3 RTS Spark/Spec Inline
   * Budget]): each records exactly the fault the inline arm recorded, then
   * returns null so the caller takes the {@code Abi.FAULT} path.
   */
  private static long[] refuseShapeWords(Fiber f, int fields, int have) {
    f.fault("REFUSED: unpackClosure# shape/extent mismatch: descriptor has " + fields
        + " fields but shape carries " + have + (have == 1 ? " word" : " words"));
    return null;
  }

  private static long[] conNWords(Fiber f, Con.ConN nn, int fields) {
    try {
      nn.r(0);
    } catch (IndexOutOfBoundsException expected) {
      // Zero reference fields: the admitted shape.
      long[] words = new long[fields];
      try {
        for (int i = 0; i < fields; i++) {
          words[i] = nn.w(i);
        }
      } catch (IndexOutOfBoundsException shortShape) {
        return refuseShortShape(f, fields);
      }
      return words;
    }
    return refuseRefShape(f);
  }

  private static long[] refuseShortShape(Fiber f, int fields) {
    f.fault("REFUSED: unpackClosure# shape/extent mismatch: descriptor has " + fields
        + " word fields but shape carries fewer");
    return null;
  }

  private static long[] refuseEmptyShape(Fiber f, int fields) {
    f.fault("REFUSED: unpackClosure# shape/extent mismatch: empty shape but descriptor has "
        + fields + " field(s)");
    return null;
  }

  private static long[] refuseRefShape(Fiber f) {
    f.fault("REFUSED: unpackClosure# shape/extent mismatch: shape carries reference"
        + " field(s) but the descriptor admits none (partial: pointer-free only)");
    return null;
  }

  private static long[] refuseUnknownShape(Fiber f) {
    f.fault("REFUSED: unpackClosure# on an unknown Con shape"
        + " (partial: W1/W2/W3/W4/ConN word shapes only)");
    return null;
  }

  /**
   * True when {@code offsets} is exactly the full-word payload layout
   * for {@code fields} fields: one offset per field at {@code
   * 0/8/16...}. Pure: records nothing.
   */
  private static boolean fullWordOffsets(int[] offsets, int fields) {
    if (offsets.length != fields) {
      return false;
    }
    for (int i = 0; i < fields; i++) {
      if (offsets[i] != WORD_BYTES * i) {
        return false;
      }
    }
    return true;
  }

  /**
   * The stable frozen-header ordinal for one descriptor identity
   * (first-observation order within a run, starting at 1). The map
   * holds ordinals only; the authoritative struct/key pair lives in
   * the seam-owned heap record.
   */
  private static long ordinal(Info info) {
    synchronized (ORDINAL_LOCK) {
      Long hit = ORDINALS.get(info);
      if (hit != null) {
        return hit;
      }
      long fresh = nextOrdinal++;
      ORDINALS.put(info, fresh);
      return fresh;
    }
  }

  // ------------------------------------------------------ wave-303 carriers
  //
  // Note [Wave 303 ghc-heap Carrier Unpack]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // `getClosureData` (ghc-heap) decodes every carrier through
  // `unpackClosure#`: constructors, FUN/PAP, THUNK, AP, BCO, ARR_WORDS,
  // mutable arrays, MVar/MutVar/TVar, and Weak (heap_all, T21622). The
  // arms below materialize the pinned native layouts for the carriers
  // above alongside the constructor and THUNK arms:
  //
  //   * heap image (`r[1]`): `[ordinal@0, payload...]` with ONE header
  //     word, except AP whose StgThunkHeader carries a second reserved
  //     zero word (native closureTypeHeaderSize: THUNK/AP/AP_STACK = 2,
  //     everything else = 1). Pointer slots in the image are ZERO
  //     placeholders (non-addresses, never interpreted); the classified
  //     guest references ride only in the payload array (`r[2]`), in
  //     slot order — exactly the THUNK arm's discipline.
  //   * PAP image: `[ordinal, split(arityLeft | n_args<<32), fun=0,
  //     interleaved payload...]` per `StgPAP` (header, split word, fun,
  //     payload interleaved by the fun bitmap = argReps order here).
  //     `r[2] = [fun, captured refs...]`; the fun slot carries the
  //     resolved FUNCTION descriptor, which is the function value in
  //     the eager lanes (admitted by HeapAddrOps/HeapClosureOps).
  //     A zero-capture PAP is a bare FUN closure: header only.
  //     A descriptor-only fun (kind FUNCTION but code null) is not a
  //     callable entry: the whole observation takes the legacy
  //     `refusePap` named refusal before any allocation, and a
  //     reps/lane count drift likewise refuses whole with no
  //     partial publish.
  //   * AP (mkApUpd0 synthetic thunk): `[ordinal, 0, split(0), fun=0]`,
  //     `r[2] = [bco]`.
  //   * BCO: `[ordinal, instrs=0, literals=0, ptrs=0,
  //     split(arity | sizeInWords<<32), bitmap...]`, `r[2]` the three
  //     tables in slot order (StgBCO).
  //   * ARR_WORDS (ByteArray): `[ordinal, byteLength, dataWords...]`
  //     (last word zero-padded; native carries the payload verbatim).
  //   * MUT_ARR_PTRS_DIRTY (HsArray): `[ordinal, size, cardinality,
  //     elems=0...]`, `r[2]` the elements (StgMutArrPtrs).
  //   * MUT_VAR_DIRTY: `[ordinal, var=0]`, `r[2] = [value]`.
  //   * MVAR_DIRTY: `[ordinal, head=0, tail=0, value=0]`, `r[2] =
  //     [null, null, value]` — the JVM waiter queues have no Haskell
  //     queue-entry carrier, so head/tail publish as native NULL
  //     pointers (target-defined; value is the live cell peek).
  //   * TVAR: `[ordinal, value=0, watch=0, version]`, `r[2] =
  //     [value, null]` (watch-queue entries have no JVM carrier).
  //   * WEAK: `[ordinal, cfinalizers=0, key=0, value=0, finalizer=0]`
  //     (plus a fifth zero word when a link is published), `r[2] =
  //     [null, key, value, action]` with the native link word appended
  //     ONLY when non-null (pinned Heap.c collect_pointers): the link
  //     is the previous live registry weak from `Weak.heapLink` (the
  //     native `StgWeak_link`, previous capability-list head — e.g. the
  //     `mkWeakThreadId` weak `runMainIO` registers before user main),
  //     published as the wrapper object only, never rooting its
  //     key/value/action. With no such predecessor the slot is omitted
  //     (4 pointers, weakLink = Nothing), exactly the trimmed native
  //     shape; no node is synthesized. The cfinalizers list likewise
  //     has no JVM carrier and rides as a null slot when none are
  //     attached it is the empty list head.
  //   * DEAD_WEAK (native `INFO_TABLE_CONSTR(stg_DEAD_WEAK,0,5,0,CONSTR,
  //     "DEAD_WEAK",...)`): a claimed-dead weak is no longer a WEAK at
  //     all. It decodes as a nullary CONSTR with 0 pointers and 5
  //     non-pointer words — image `[ordinal, 0, 0, 0, 0, 0]` (six words,
  //     frozen payload), empty pointer array, and the one canonical
  //     DEAD_WEAK struct whose tables-next-to-code prefix word carries
  //     offset 0 to the exact ASCII NUL-terminated `DEAD_WEAK`
  //     descriptor at struct+16 (see `deadWeakStructAddr`). No key,
  //     value, action, registry link, or FFI word is published.
  //     Liveness and triple come from ONE `Weak.activationView`
  //     snapshot taken BEFORE the `Weak.heapDead` acquire read and
  //     released before publishing: if the later read says DEAD the
  //     snapshot is discarded whole (death linearizes at that read);
  //     if it says LIVE the claim (which always precedes the triple
  //     clear) had not happened yet, so the snapshot is the intact
  //     live triple. Neither arm can publish a torn mix.
  //
  // The struct address (`r[0]`) is a canonical per-shape info-table
  // image materialized through the same ByteArray contents bridge the
  // stack decoder uses (`ptrs@0, nptrs@4, type@8, tag@12`); these
  // synthetic static-kind images are not registered in the IPE owner
  // registry, so `whereFrom#` over them is an honest lookup miss.
  // Nothing is entered, forced, or chased on any arm.

  /** Native closure type tags for the wave-303 carrier images (pinned ClosureTypes.h). */
  private static final int TYPE_CONSTR = 1;
  private static final int TYPE_BCO = 23;
  private static final int TYPE_AP = 24;
  private static final int TYPE_MVAR_DIRTY = 40;
  private static final int TYPE_TVAR = 41;
  private static final int TYPE_ARR_WORDS = 42;
  private static final int TYPE_MUT_ARR_DIRTY = 44;
  private static final int TYPE_MUT_VAR_DIRTY = 48;
  private static final int TYPE_WEAK = 49;

  /** Canonical carrier info-table images by packed (type, ptrs, nptrs, tag). */
  private static final java.util.concurrent.ConcurrentHashMap<Long, Addr> CARRIER_IMAGES =
      new java.util.concurrent.ConcurrentHashMap<>();
  /** Frozen-header ordinals for descriptor-less carrier kinds, by kind name. */
  private static final java.util.concurrent.ConcurrentHashMap<String, Long> CARRIER_ORDINALS =
      new java.util.concurrent.ConcurrentHashMap<>();

  /**
   * The canonical struct address for one synthetic carrier info-table
   * shape, materialized once through the ByteArray contents bridge
   * (16-byte standard struct; see Note [Wave 303 ghc-heap Carrier
   * Unpack]). Package-private: shared with {@link WhereFromOps}.
   */
  static Addr carrierStructAddr(int nativeType, int ptrs, int nonptrs, int tag0) {
    long key = ((long) nativeType << 42) | ((long) (ptrs & 0x3FF) << 21)
        | ((long) (nonptrs & 0xFFFFF) << 1) | (tag0 & 1L);
    Addr hit = CARRIER_IMAGES.get(key);
    if (hit != null) {
      return hit;
    }
    ByteArray img = new ByteArray(16, true);
    img.writeInt32(0, ptrs);
    img.writeInt32(4, nonptrs);
    img.writeInt32(8, nativeType);
    img.writeInt32(12, tag0);
    Addr fresh = img.freeze().immutableContents();
    Addr raced = CARRIER_IMAGES.putIfAbsent(key, fresh);
    return raced != null ? raced : fresh;
  }

  /** The key address (struct + 16) for one synthetic carrier shape. */
  static Addr carrierKeyAddr(int nativeType, int ptrs, int nonptrs, int tag0) {
    return carrierStructAddr(nativeType, ptrs, nonptrs, tag0).plus(16);
  }

  /** Stable per-kind frozen-header ordinal for descriptor-less carriers. */
  private static long carrierOrdinal(String kind) {
    Long hit = CARRIER_ORDINALS.get(kind);
    if (hit != null) {
      return hit;
    }
    long fresh;
    synchronized (ORDINAL_LOCK) {
      fresh = nextOrdinal++;
    }
    Long raced = CARRIER_ORDINALS.putIfAbsent(kind, fresh);
    return raced != null ? raced : fresh;
  }

  /**
   * Carrier dispatch for {@link #unpack}: handles PAP/bare-FUN values,
   * bare FUNCTION entries, ByteArray, HsArray, MutVar, MVar, TVar,
   * Weak, BCO, and the synthetic mkApUpd0 AP thunk. Returns the
   * dispatch status, or {@code -1} when the carrier belongs to the
   * THUNK/CONSTRUCTOR arms (or refuses there).
   */
  private static int unpackCarrier(Fiber f, Object closure) {
    if (closure instanceof Pap pap) {
      return unpackPap(f, pap);
    }
    if (closure instanceof Thunk thunk && thunk.info == BcoOps.ap0Info()) {
      return unpackAp0(f, thunk);
    }
    if (closure instanceof ByteArray bytes) {
      return unpackByteArray(f, bytes);
    }
    if (closure instanceof HsArray array) {
      return unpackHsArray(f, array);
    }
    if (closure instanceof MutVar mutVar) {
      return publishCarrier(f, TYPE_MUT_VAR_DIRTY, 1, 0, 0,
          new long[] {carrierOrdinal("MUT_VAR"), 0L}, new Object[] {mutVar.read()});
    }
    if (closure instanceof MVar mvar) {
      return publishCarrier(f, TYPE_MVAR_DIRTY, 3, 0, 0,
          new long[] {carrierOrdinal("MVAR"), 0L, 0L, 0L},
          new Object[] {null, null, mvar.peekTrace()});
    }
    if (closure instanceof TVar tvar) {
      return publishCarrier(f, TYPE_TVAR, 2, 1, 0,
          new long[] {carrierOrdinal("TVAR"), 0L, 0L, tvar.version()},
          new Object[] {tvar.readRaw(), null});
    }
    if (closure instanceof Weak weak) {
      return unpackWeak(f, weak);
    }
    if (closure instanceof Bco bco) {
      return unpackBco(f, bco);
    }
    if (closure instanceof Info info && info.kind == Abi.FUNCTION && info.code != null) {
      return publishFun(f, info);
    }
    return -1;
  }

  /**
   * Bare-FUN publish for a zero-capture function value (see Note [Wave 303
   * ghc-heap Carrier Unpack] and {@link Info#funOrigin}): the type and
   * non-pointer count come from the descriptor's codegen-recorded origin
   * through the faithful {@code rtsClosureType} port — static publishes
   * {@code FUN_STATIC} (14) with no payload, dynamic publishes the
   * post-slop shape ({@code FUN_0_1} (10) with one zero data word at
   * (0,0)), and UNKNOWN keeps the legacy generic {@code FUN} (8) at
   * (0,0) with no invented payload.
   */
  private static int publishFun(Fiber f, Info fun) {
    int nonptrs = fun.bareFunPadding();
    int nativeType = fun.bareFunType();
    long[] image = new long[1 + nonptrs];
    image[0] = ordinal(fun);
    return publishCarrier(f, nativeType, 0, nonptrs, 0, image, new Object[0]);
  }

  /** Shared triple publish for the wave-303 carriers (see the Note above). */
  private static int publishCarrier(Fiber f, int nativeType, int ptrs, int nonptrs, int tag0,
      long[] imageWords, Object[] ptrValues) {
    return publishCarrierWithStruct(f, carrierStructAddr(nativeType, ptrs, nonptrs, tag0),
        imageWords, ptrValues);
  }

  /** Triple publish against an explicit canonical struct (DEAD_WEAK). */
  private static int publishCarrierWithStruct(Fiber f, Addr structAddr,
      long[] imageWords, Object[] ptrValues) {
    ByteArray bytes;
    try {
      ByteArray out = new ByteArray(imageWords.length * WORD_BYTES);
      for (int i = 0; i < imageWords.length; i++) {
        out.writeInt64(i * WORD_BYTES, imageWords[i]);
      }
      bytes = out.freeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload allocation failed");
    }
    HsArray ptrsArr;
    try {
      HsArray arr = new HsArray(ptrValues.length);
      for (int i = 0; i < ptrValues.length; i++) {
        arr.write(i, ptrValues[i]);
      }
      ptrsArr = arr.unsafeFreeze();
    } catch (OutOfMemoryError oom) {
      return f.fault("REFUSED: unpackClosure# payload array allocation failed");
    }
    f.r[0] = structAddr;
    f.r[1] = bytes;
    f.r[2] = ptrsArr;
    for (int i = 3; i < f.r.length; i++) {
      f.r[i] = null;
    }
    return Abi.RETURN;
  }

  private static int refusePapRef(Fiber f, String detail) {
    return f.fault("REFUSED: unpackClosure# on a PAP with a " + detail
        + " (partial: guest heap values only)");
  }

  /** PAP arm (see Note [Wave 303 ghc-heap Carrier Unpack]). */
  private static int unpackPap(Fiber f, Pap pap) {
    Info fun = pap.resolvedFun();
    // Descriptor-only fun (no Code: the legacy shape pinned by
    // UnpackThunkPapCheck's pap-unpack legs) has no callable entry to
    // publish as the fun pointer, so the whole observation takes the
    // legacy named refusal. A real FUNCTION descriptor (kind FUNCTION
    // with a Code, the same admission isGuestValue uses for bare FUN
    // values) unpacks honestly. Guard runs before any ordinal or
    // image allocation, so a refusal leaks no map entry and touches
    // no bank.
    if (fun == null || fun.kind != Abi.FUNCTION || fun.code == null) {
      return refusePap(f);
    }
    byte[] reps = pap.argReps();
    if (reps == null) {
      return refusePapRef(f, "drifted capture shape");
    }
    if (reps.length == 0) {
      // Bare FUN closure: header word, no captured payload (the dynamic
      // slop word, when the recorded origin calls for one, is published
      // by publishFun from the descriptor's origin, never guessed here).
      return publishFun(f, fun);
    }
    int refCount = 0;
    for (byte rep : reps) {
      if (rep == Abi.REP_REF) {
        refCount++;
      }
    }
    // Capture-shape drift refuses whole, before any lane is read or
    // image word allocated: the reps classification must account for
    // exactly the carrier's word and reference lanes (a mismatch
    // would otherwise publish a prefix of the captures).
    if (pap.refCount() != refCount || pap.wordCount() != reps.length - refCount) {
      return refusePapRef(f, "drifted capture shape");
    }
    Object[] ptrValues = new Object[1 + refCount];
    ptrValues[0] = fun;
    long[] image = new long[3 + reps.length];
    image[0] = ordinal(fun);
    image[1] = (pap.arityLeft & 0xFFFF_FFFFL) | ((long) reps.length << 32);
    int wordIdx = 0;
    int refIdx = 0;
    try {
      for (int i = 0; i < reps.length; i++) {
        if (reps[i] == Abi.REP_REF) {
          Object ref = pap.refAt(refIdx);
          if (!isGuestValue(ref)) {
            return refusePapRef(f, "non-guest captured reference at capture " + i);
          }
          ptrValues[1 + refIdx] = ref;
          refIdx++;
        } else {
          image[3 + i] = pap.wordAt(wordIdx);
          wordIdx++;
        }
      }
    } catch (IndexOutOfBoundsException drift) {
      return refusePapRef(f, "drifted capture shape");
    }
    return publishCarrier(f, ThunkPapLayout.TAG_PAP, 0, 0, 0, image, ptrValues);
  }

  /** AP arm over the synthetic mkApUpd0 thunk (see the Note above). */
  private static int unpackAp0(Fiber f, Thunk thunk) {
    if (thunk.stateAcquire() != Thunk.UNEVALUATED || thunk.caf) {
      return f.fault("REFUSED: unpackClosure# on an AP thunk that is not a dynamic"
          + " unevaluated thunk");
    }
    Object[] refs = thunk.refs();
    if (refs.length != 1 || !(refs[0] instanceof Bco bco)) {
      return f.fault("REFUSED: unpackClosure# on an AP thunk without a single BCO"
          + " environment (partial dialect: mkapupd0 carrier only)");
    }
    return publishCarrier(f, TYPE_AP, 0, 0, 0,
        new long[] {carrierOrdinal("AP"), 0L, 0L, 0L}, new Object[] {bco});
  }

  /** ARR_WORDS arm over a ByteArray carrier (see the Note above). */
  private static int unpackByteArray(Fiber f, ByteArray bytes) {
    int length = bytes.length();
    int words = (length + WORD_BYTES - 1) / WORD_BYTES;
    long[] image = new long[2 + words];
    image[0] = carrierOrdinal("ARR_WORDS");
    image[1] = length;
    for (int w = 0; w < words; w++) {
      long word = 0L;
      for (int b = 0; b < WORD_BYTES; b++) {
        int idx = w * WORD_BYTES + b;
        if (idx < length) {
          word |= (bytes.readInt8(idx) & 0xFFL) << (8 * b);
        }
      }
      image[2 + w] = word;
    }
    return publishCarrier(f, TYPE_ARR_WORDS, 0, 0, 0, image, new Object[0]);
  }

  /** MUT_ARR_PTRS_DIRTY arm over an HsArray carrier (see the Note above). */
  private static int unpackHsArray(Fiber f, HsArray array) {
    int n = array.length();
    long[] image = new long[3 + n];
    image[0] = carrierOrdinal("MUT_ARR");
    image[1] = n;
    image[2] = n;
    Object[] ptrValues = new Object[n];
    for (int i = 0; i < n; i++) {
      ptrValues[i] = array.read(i);
    }
    return publishCarrier(f, TYPE_MUT_ARR_DIRTY, 0, 0, 0, image, ptrValues);
  }

  /** The one canonical DEAD_WEAK struct address; guarded by {@link #ORDINAL_LOCK}. */
  private static Addr deadWeakStruct;

  /**
   * The shared canonical DEAD_WEAK info-table struct. The 16-byte native
   * header at the returned address is exactly {@code ptrs=0, nonptrs=5,
   * type=CONSTR(1), tag=0}. Its backing segment additionally carries the
   * tables-next-to-code surroundings ghc-heap's {@code dataConNames}
   * reads (Utils.hsc): the word BEFORE the struct holds the Int32 string
   * offset (0), and the bytes AT struct+16 are the exact ASCII
   * NUL-terminated {@code DEAD_WEAK} descriptor, so
   * {@code ptr + stdInfoTableSizeB(16) + offset(0)} lands on it.
   * Materialized once through the same ByteArray contents bridge as
   * every other carrier image; no per-death allocation, no registry link.
   */
  private static Addr deadWeakStructAddr() {
    synchronized (ORDINAL_LOCK) {
      if (deadWeakStruct != null) {
        return deadWeakStruct;
      }
      byte[] descriptor = {'D', 'E', 'A', 'D', '_', 'W', 'E', 'A', 'K'};
      ByteArray img = new ByteArray(8 + 16 + descriptor.length + 1, true);
      img.writeInt32(8, 0);
      img.writeInt32(12, 5);
      img.writeInt32(16, TYPE_CONSTR);
      img.writeInt32(20, 0);
      for (int i = 0; i < descriptor.length; i++) {
        img.writeInt8(24 + i, descriptor[i]);
      }
      deadWeakStruct = img.freeze().immutableContents().plus(8);
      return deadWeakStruct;
    }
  }

  /**
   * WEAK / DEAD_WEAK arm (see the Note above): live weaks publish the
   * [null, key, value, action] pointers (cfinalizers null), plus the
   * previous-live-registry-weak link as a fifth pointer exactly when
   * {@link Weak#heapLink} supplies one (see Note [Weak heap link
   * enumeration] in {@code Weak}); dead weaks publish the frozen
   * six-word DEAD_WEAK constr with no references at all. One
   * `activationView` snapshot (released before publishing) plus the
   * subsequent `heapDead` acquire read decide the arm with no torn
   * triple in either outcome; the link is read only on the live arm,
   * sequentially after the snapshot, and a predecessor that dies
   * concurrently is spliced out by the same invariant the native list
   * relies on.
   */
  private static int unpackWeak(Fiber f, Weak weak) {
    Object[] view = Weak.activationView(weak);
    if (Weak.heapDead(weak)) {
      return publishCarrierWithStruct(f, deadWeakStructAddr(),
          new long[] {carrierOrdinal("DEAD_WEAK"), 0L, 0L, 0L, 0L, 0L}, new Object[0]);
    }
    Weak link = Weak.heapLink(weak);
    if (link == null) {
      return publishCarrier(f, TYPE_WEAK, 5, 0, 0,
          new long[] {carrierOrdinal("WEAK"), 0L, 0L, 0L, 0L},
          new Object[] {null, view[0], view[1], view[2]});
    }
    return publishCarrier(f, TYPE_WEAK, 5, 0, 0,
        new long[] {carrierOrdinal("WEAK"), 0L, 0L, 0L, 0L, 0L},
        new Object[] {null, view[0], view[1], view[2], link});
  }

  /** BCO arm (see the Note above). */
  private static int unpackBco(Fiber f, Bco bco) {
    long[] bitmap = bco.bitmap();
    long[] image = new long[5 + bitmap.length];
    image[0] = carrierOrdinal("BCO");
    // See stg_newBCOzh in rts/PrimOps.cmm. The high half stores
    // SIZEOF_StgBCO in words plus the words of the copied bitmap.
    image[4] = (bco.arity() & 0xFFFF_FFFFL) | ((long) image.length << 32);
    for (int i = 0; i < bitmap.length; i++) {
      image[5 + i] = bitmap[i];
    }
    return publishCarrier(f, TYPE_BCO, 4, 0, 0, image,
        new Object[] {bco.instrs(), bco.literals(), bco.ptrs()});
  }

  /**
   * Check seam: the heap key ({@code struct + 16}) for one
   * descriptor's seam-owned image, or null when the descriptor carries
   * no heap record. Never attaches or materializes as a side effect.
   * Package-private for the focused check (and the integrator's intake
   * wiring); not part of the primop ABI.
   */
  static Addr canonicalKey(Info info) {
    if (info == null) {
      return null;
    }
    Info.HeapInfo heap = info.heapInfo();
    return heap == null ? null : heap.keyAddr();
  }
}
