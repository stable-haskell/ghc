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
 * {@link Pap} values refuse named (fun is a descriptor, not a closure).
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
    if (closure instanceof Thunk thunk) {
      return unpackThunk(f, thunk);
    }
    if (closure instanceof Pap) {
      return refusePap(f);
    }
    if (!(closure instanceof Con con)) {
      return refuseNonConstructor(f);
    }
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
    for (int i = 0; i < fields; i++) {
      String refusal = laneRefusal(info, i);
      if (refusal != null) {
        return f.fault(refusal);
      }
    }
    long[] words = shapeWords(f, con, fields);
    if (words == null) {
      return Abi.FAULT;
    }
    if (info.tag < 1) {
      return refuseBadTag(f, info.tag);
    }
    Info.HeapInfo heap = info.heapInfo();
    if (heap == null) {
      return refuseNoHeap(f);
    }
    if (!shapeMatchesHeap(heap, info, fields)) {
      return refuseHeapDisagree(f, heap, fields, info.name);
    }
    long ordinal = ordinal(info);
    return publishUnpackedWords(f, heap, ordinal, words, fields);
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
  private static boolean shapeMatchesHeap(Info.HeapInfo heap, Info info, int fields) {
    int[] offsets = heap.fieldOffsets();
    return heap.ptrCount() == 0
        && heap.nonptrCount() == fields
        && heap.constrTag() == info.tag - 1
        && fullWordOffsets(offsets, fields);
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
          return "REFUSED: unpackClosure# on a constructor with a pointer field"
              + " at index " + i + " (partial: pointer-free constructors only)";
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
