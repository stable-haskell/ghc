// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Partial {@code closureSize#}: pinned 64-bit nonprofiling logical native
 * size for ORDINARY manifest-linked boxed DataCons, for dynamic
 * UNEVALUATED non-CAF full-width THUNKs (THUNK-CLOSURE-SIZE-ADOPTED
 * narrow extension), and (W294) for FUN/PAP closures, HsArray, and
 * ByteArray carriers at their pinned header-plus-payload sizes; not a
 * full-closureSize claim, not Goal 0013.
 *
 * <p>Status entry: {@link #closureSize} returns {@link Abi#RETURN} with the
 * size in machine words in {@code f.w[0]}, or {@link Abi#FAULT} with a
 * {@code REFUSED} diagnostic. It never enters, forces, or parks: every other
 * carrier refuses explicitly without entering.
 *
 * <p>Accepted constructor input is exactly: a {@link Con} whose {@link
 * Info#kind} is {@link Abi#CONSTRUCTOR} and which carries additive manifest
 * semantic tags ({@link Info#hasSemanticFieldReps}). Lane geometry comes from
 * {@link Info#fieldRep} only; closure-vs-payload meaning comes from {@link
 * Info#fieldIsClosure} only (closure is exactly {@code lifted}, {@code
 * unlifted}, {@code boxed}; {@code addr} and numerics are payload).
 * Reachability is never consulted and never changes here.
 *
 * <p>Accepted THUNK input is exactly: a {@link Thunk} passing the shared
 * count gate ({@code StackDecodeItbl.validateThunk} with {@code
 * "closureSize#"}), used ONCE per measurement with NO attach, IPE,
 * ordinal, or cache allocation. Size is {@code 2 + ptrs + nonptrs}
 * machine words (two header words plus the captured environment, NOT a
 * max-payload rule; minimum total 2, zero-payload 2). CAF, BLACKHOLE,
 * INDIRECTION, drifted, unproven-width, non-pointer-slot, and untrusted
 * thunks refuse with the gate's named diagnostic; every other carrier
 * except the W294 PAP/array admissions refuses as a non-constructor
 * non-THUNK value.
 *
 * <p>Pinned layout (64-bit, nonprofiling, logical native constructor):
 * {@code 1 + max(1, packedPayloadWords)}. The header is one standard word.
 * Payload is pointers-first: one word per closure field in field order, then
 * the non-pointer section laid out in field order with each field at {@code
 * min(8, fieldBytes)} alignment, the section rounded up to whole words.
 * Static and nullary constructors share the rule with NO static-link
 * trailer; a nullary constructor is 2 words. Sizes are machine words, never
 * JVM object sizes. Claims stay PARTIAL: no unpackClosure, compact, BCO, or
 * full-closureSize claim.
 *
 * <p>No name-based exception: a descriptor name never admits a size. A
 * legacy intrinsic descriptor (no manifest semantic tags, whatever its
 * name, including {@code stg_NO_FINALIZER}) refuses; the same name as an
 * EXPLICIT ordinary nullary (empty semantic array) measures 2 words via
 * the ordinary path. Name match is not provenance.
 */
public final class HeapClosureOps {
  private HeapClosureOps() {}

  /**
   * Copy one bounded captured-word prefix from the active Fiber register bank.
   * The result is a fresh array and is safe to retain in a closure constructor;
   * this helper has no scheduler or Haskell-visible effects.
   *
   * @param source active word bank
   * @param count source-proven prefix length
   * @return a fresh array containing exactly {@code source[0..count)}
   * @throws NullPointerException if {@code source} is null
   * @throws IllegalArgumentException if the prefix is outside the bank or
   *     {@link Abi#REGISTER_CAPACITY}
   */
  public static long[] captureWords(long[] source, int count) {
    requireCapturePrefix(source == null ? -1 : source.length, count, "word");
    return java.util.Arrays.copyOf(source, count);
  }

  /**
   * Copy one bounded captured-reference prefix from the active Fiber register
   * bank. The returned array is fresh; the input register bank is unchanged.
   *
   * @param source active reference bank
   * @param count source-proven prefix length
   * @return a fresh array containing exactly {@code source[0..count)}
   * @throws NullPointerException if {@code source} is null
   * @throws IllegalArgumentException if the prefix is outside the bank or
   *     {@link Abi#REGISTER_CAPACITY}
   */
  public static Object[] captureRefs(Object[] source, int count) {
    requireCapturePrefix(source == null ? -1 : source.length, count, "reference");
    return java.util.Arrays.copyOf(source, count);
  }

  /**
   * Read one reference (lifted) constructor field by field position.
   * The index counts reference fields only ({@code r0} is index 0), matching
   * the source-declared field order of the constructor. Generated resume code
   * uses this to unpack data constructors of any shape without naming a
   * shape class: the call site proves the index from the constructor
   * descriptor, so a mismatch faults here rather than misreading the heap.
   *
   * @param closure a boxed data constructor; non-{@link Con} values fault
   * @param index reference-field position, source-proven
   * @return the field value
   * @throws NullPointerException if {@code closure} is null
   * @throws IllegalStateException with a named diagnostic for a non-{@link
   *     Con} value or an out-of-shape index
   */
  public static Object refField(Object closure, int index) {
    if (closure == null) {
      throw new NullPointerException("HeapClosureOps.refField closure");
    }
    if (!(closure instanceof Con con)) {
      throw new IllegalStateException("REFUSED: refField on a non-constructor value (partial: ordinary boxed DataCons only)");
    }
    try {
      return con.ref(index);
    } catch (IndexOutOfBoundsException outOfShape) {
      throw refIndexFailure(index, con, outOfShape);
    }
  }

  /**
   * Read one word (unboxed) constructor field by field position.
   * The index counts word fields only ({@code w0} is index 0), matching the
   * source-declared field order of the constructor. Generated resume code
   * uses this to unpack data constructors of any shape without naming a
   * shape class: the call site proves the index from the constructor
   * descriptor, so a mismatch faults here rather than misreading the heap.
   *
   * @param closure a boxed data constructor; non-{@link Con} values fault
   * @param index word-field position, source-proven
   * @return the field value
   * @throws NullPointerException if {@code closure} is null
   * @throws IllegalStateException with a named diagnostic for a non-{@link
   *     Con} value or an out-of-shape index
   */
  public static long wordField(Object closure, int index) {
    if (closure == null) {
      throw new NullPointerException("HeapClosureOps.wordField closure");
    }
    if (!(closure instanceof Con con)) {
      throw new IllegalStateException("REFUSED: wordField on a non-constructor value (partial: ordinary boxed DataCons only)");
    }
    try {
      return con.word(index);
    } catch (IndexOutOfBoundsException outOfShape) {
      throw wordIndexFailure(index, con, outOfShape);
    }
  }

  private static void requireCapturePrefix(int length, int count, String bank) {
    if (length < 0) throw captureBankFailure(bank);
    if (count < 0 || count > Abi.REGISTER_CAPACITY || count > length) {
      throw capturePrefixFailure(bank, count, length);
    }
  }

  /*
   * Note [B3 Heap Cold Refusal Outlines]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `refField`/`wordField`/`requireCapturePrefix` and the unknown-lane
   * `closureSize#` arms are hot unpack/measure entries: each inline
   * concatenation is an `invokedynamic makeConcatWithConstants` that spends
   * the C2 inline budget of a path whose success arm does no allocation.
   * The helpers below build byte-identically the same refusal messages
   * (same class, same text, same cause) and run at most once per refusal.
   * Reachability is never consulted and never changes here; no barrier,
   * lock, or root edge moves (INV-RTS-004, INV-STACK-001..005,
   * INV-HEAP-002). Zero new flags, zero workload identity (INV-QUAL-006).
   */

  private static IllegalStateException refIndexFailure(
      int index, Con con, IndexOutOfBoundsException cause) {
    return new IllegalStateException("REFUSED: refField index " + index
        + " outside constructor shape " + con.getClass().getSimpleName(), cause);
  }

  private static IllegalStateException wordIndexFailure(
      int index, Con con, IndexOutOfBoundsException cause) {
    return new IllegalStateException("REFUSED: wordField index " + index
        + " outside constructor shape " + con.getClass().getSimpleName(), cause);
  }

  private static NullPointerException captureBankFailure(String bank) {
    return new NullPointerException("HeapClosureOps.capture " + bank + " bank");
  }

  private static IllegalArgumentException capturePrefixFailure(String bank, int count, int length) {
    return new IllegalArgumentException("REFUSED: captured " + bank
        + " prefix outside register bank (count=" + count + ", length=" + length + ")");
  }

  private static IllegalStateException unknownLaneFailure(Info info, int i) {
    return new IllegalStateException("REFUSED: closureSize# on a constructor descriptor"
        + " with unknown lane " + info.fieldRep(i) + " at field " + i);
  }

  /** Standard nonprofiling 64-bit constructor header, in machine words. */
  public static final int HEADER_WORDS = 1;

  /** Machine word size in bytes. */
  private static final int WORD_BYTES = 8;

  /**
   * {@code closureSize#} over one heap value.
   *
   * @param f the running fiber; non-null
   * @param closure the value to measure; only ordinary manifest-linked
   *     boxed DataCons and dynamic UNEVALUATED non-CAF full-width THUNKs
   *     admit, everything else refuses
   * @return {@link Abi#RETURN} with the size in machine words in {@code
   *     f.w[0]} (stale reference registers cleared, the result carries no
   *     refs), or {@link Abi#FAULT} with a {@code REFUSED} diagnostic
   * @throws NullPointerException when {@code f} is null
   */
  public static int closureSize(Fiber f, Object closure) {
    if (f == null) {
      throw new NullPointerException("HeapClosureOps.closureSize fiber");
    }
    if (closure instanceof Thunk t) {
      // Note [W303 closureSize# AP Admission]: the synthetic mkApUpd0 AP
      // thunk measures its native StgAP extent (2 header words + split
      // word + fun slot = 4), not the generic THUNK extent (3). Only the
      // exact dialect carrier (one BCO environment) admits; every other
      // AP-shaped thunk keeps the THUNK-arm refusal below.
      if (t.info == BcoOps.ap0Info()) {
        Object[] env = t.refs();
        if (env.length == 1 && env[0] instanceof Bco) {
          f.w[0] = 4;
          clearStaleRefs(f);
          return Abi.RETURN;
        }
      }
      final int words;
      try {
        words = ThunkClosureSizeOps.thunkSizeWords(t);
      } catch (IllegalStateException refused) {
        return f.fault(refused.getMessage());
      }
      f.w[0] = words;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    // Note [W294 closureSize# PAP/Array/ByteArray Admission]
    //
    // Pinned MEASUREMENT sizes (64-bit nonprofiling): FUN/PAP closures
    // measure 1 + packed captured payload words (no constructor payload
    // floor: a zero-capture function measures 1, pap 1 measuring 2);
    // BYTEARRAY/MUT_BYTEARRAY measure 2 + ceil(bytes/8) (header plus the
    // bytes word; empty measures 2); ARRAY/MUT_ARRAY/SMALL_ARRAY measure
    // 3 + elements (header plus size and cardinality words; empty
    // measures 3). These are the exact values libraries/ghc-heap
    // closure_size/closure_size_noopt assert; refusing them exited rc=3.
    // Every other carrier still refuses below.
    if (closure instanceof Pap pap) {
      final long words;
      try {
        words = papSizeWords(pap);
      } catch (IllegalStateException refused) {
        return f.fault(refused.getMessage());
      }
      f.w[0] = words;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (closure instanceof HsArray array) {
      f.w[0] = 3L + array.length();
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (closure instanceof ByteArray bytes) {
      f.w[0] = 2L + (bytes.length() + 7L) / WORD_BYTES;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    // Note [W303 closureSize# BCO Admission]: pinned StgBCO extent —
    // header + instrs/literals/ptrs slots + split word + bitmap words
    // (5 + bitmap words; the dialect BCO measures 6).
    if (closure instanceof Bco bco) {
      f.w[0] = 5L + bco.bitmap().length;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    // Note [W297 closureSize# Mutable Cell Admission]
    //
    // Pinned native layouts (rts/include/rts/storage/Closures.h, 64-bit
    // nonprofiling): StgMutVar is header + var (2 words); StgMVar is
    // header + head + tail + value (4); StgTVar is header +
    // current_value + first_watch_queue_entry + num_updates (4);
    // StgWeak is header + cfinalizers + key + value + finalizer + link
    // (6). ghc-heap traversal (getClosureData over MVar/MutVar/TVar/Weak
    // closures) measures these carriers through this primop; refusing
    // them exited rc=3. Measurement only: no state is read or entered.
    if (closure instanceof MutVar) {
      f.w[0] = HEADER_WORDS + 1L;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (closure instanceof MVar) {
      f.w[0] = HEADER_WORDS + 3L;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (closure instanceof TVar) {
      f.w[0] = HEADER_WORDS + 3L;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (closure instanceof Weak) {
      f.w[0] = HEADER_WORDS + 5L;
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    // Note [W296 bare FUNCTION entry size]
    //
    // A function value reaches this primop either as Pap.ofFunction or as its bare FUNCTION entry Info in
    // eager/direct lanes (the same shape ContinuationOps.applicable and
    // HeapAddrOps admit as a closure value). Both are the same native FUN
    // object. See Note [Bare function layout]. Non-FUNCTION
    // descriptors stay refused below: a CONSTRUCTOR/THUNK descriptor alone
    // is metadata, never a measured closure.
    if (closure instanceof Info info && info.kind == Abi.FUNCTION && info.code != null) {
      // Same recorded-origin rule as the Pap arm above: dynamic adds the
      // minimum-payload slop word, static/UNKNOWN stay at the header.
      f.w[0] = HEADER_WORDS + info.bareFunPadding();
      clearStaleRefs(f);
      return Abi.RETURN;
    }
    if (!(closure instanceof Con con)) {
      return f.fault("REFUSED: closureSize# on a non-constructor non-THUNK value (partial: ordinary manifest-linked boxed DataCons and dynamic THUNKs only)");
    }
    final int words;
    try {
      words = constructorSizeWords(con.info);
    } catch (IllegalStateException refused) {
      return f.fault(refused.getMessage());
    }
    f.w[0] = words;
    clearStaleRefs(f);
    return Abi.RETURN;
  }

  /**
   * Pure logical constructor size in machine words for one descriptor
   * (Goal 0028 compact/heap seam; no fiber, no fault channel). Ordinary
   * manifest-linked boxed DataCons only, including static/nullary:
   * {@code 1 + max(1, packedPayloadWords)}. Unsupported descriptors
   * throw {@code IllegalStateException} with the exact {@code
   * closureSize#} refusal text (callers map it to their own fault
   * channel); nothing is inferred for legacy descriptors.
   */
  public static int constructorSizeWords(Info info) {
    if (info != null) {
      int cached = info.cachedConstructorSizeWords;
      if (cached > 0) {
        return cached;
      }
    }
    return constructorSizeWordsSlow(info);
  }

  // See Note [B3 Gc Memory Inline Budget]: cold descriptor-refusal
  // builders shared by the constructorSizeWordsSlow and fieldOffsets
  // measure arms. The hot measure path (cached hit, ordinary manifest
  // loop) carries zero invokedynamic string concatenation and stays
  // under the C2 325-byte inline budget; messages are byte-identical
  // to the pre-B3 inline throws.
  private static IllegalStateException coldNonConstructor() {
    return new IllegalStateException("REFUSED: closureSize# on a non-CONSTRUCTOR descriptor"
        + " (partial: ordinary manifest-linked boxed DataCons only)");
  }

  private static IllegalStateException coldLegacyDescriptor() {
    return new IllegalStateException("REFUSED: closureSize# on a legacy constructor descriptor"
        + " without manifest semantic tags (never inferred)");
  }

  private static int constructorSizeWordsSlow(Info info) {
    if (info == null || info.kind != Abi.CONSTRUCTOR) {
      throw coldNonConstructor();
    }
    if (!info.hasSemanticFieldReps()) {
      throw coldLegacyDescriptor();
    }
    int pointers = 0;
    long sectionBytes = 0;
    int fields = info.fieldCount();
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        pointers++;
        continue;
      }
      int bytes = fieldBytes(info.fieldRep(i));
      if (bytes < 0) {
        throw unknownLaneFailure(info, i);
      }
      int align = Math.min(WORD_BYTES, bytes);
      sectionBytes = alignUp(sectionBytes, align) + bytes;
    }
    long payloadWords = (long) pointers + (sectionBytes + WORD_BYTES - 1) / WORD_BYTES;
    int sizeWords = HEADER_WORDS + (int) Math.max(1, payloadWords);
    info.cachedConstructorSizeWords = sizeWords;
    return sizeWords;
  }

  /**
   * Pure logical PAP/FUN size in machine words (See Note [W294 closureSize#
   * PAP/Array/ByteArray Admission]): one header word plus the packed
   * captured payload, pointers first then the aligned non-pointer section,
   * with NO payload floor for static/UNKNOWN origins (zero captures
   * measure exactly 1); a dynamic-origin zero-capture FUN measures 2
   * (the pinned minimum-payload slop word, see {@link Info#bareFunPadding}).
   * Unknown capture lanes throw with the exact {@code closureSize#}
   * refusal text.
   * Package-visible for the {@link #closureSize} entry only.
   */
  static long papSizeWords(Pap pap) {
    byte[] reps = pap.argReps();
    int pointers = 0;
    long sectionBytes = 0;
    for (int i = 0; i < reps.length; i++) {
      if (reps[i] == Abi.REP_REF) {
        pointers++;
        continue;
      }
      int bytes = fieldBytes(reps[i]);
      if (bytes < 0) {
        throw unknownPapLaneFailure(reps[i], i);
      }
      int align = Math.min(WORD_BYTES, bytes);
      sectionBytes = alignUp(sectionBytes, align) + bytes;
    }
    long payloadWords = (long) pointers + (sectionBytes + WORD_BYTES - 1) / WORD_BYTES;
    if (reps.length == 0) {
      Info fun = pap.resolvedFun();
      if (fun != null) {
        payloadWords = fun.bareFunPadding();
      }
    }
    return (long) HEADER_WORDS + payloadWords;
  }

  private static IllegalStateException unknownPapLaneFailure(byte rep, int i) {
    return new IllegalStateException("REFUSED: closureSize# on a PAP descriptor"
        + " with unknown lane " + rep + " at field " + i);
  }

  /**
   * Payload byte offset of every field from the closure payload base
   * (after the header), in field index order (Goal 0028 heap seam).
   * Pointers pack first in field order (8 bytes each), then payload
   * fields in field order with {@code min(8, width)} alignment — the
   * same layout {@link #constructorSizeWords} measures. Throws {@code
   * IllegalStateException} with the exact {@code closureSize#} refusal
   * text for legacy descriptors and unknown lanes.
   */
  static int[] fieldOffsets(Info info) {
    // See Note [B3 Gc Memory Inline Budget]: shares the cold descriptor
    // builders above; the hot offset-pack loop carries no string assembly.
    if (info == null || info.kind != Abi.CONSTRUCTOR) {
      throw coldNonConstructor();
    }
    if (!info.hasSemanticFieldReps()) {
      throw coldLegacyDescriptor();
    }
    int fields = info.fieldCount();
    int[] offsets = new int[fields];
    long next = 0;
    for (int i = 0; i < fields; i++) {
      if (info.fieldIsClosure(i)) {
        offsets[i] = (int) next;
        next += WORD_BYTES;
      }
    }
    for (int i = 0; i < fields; i++) {
      if (!info.fieldIsClosure(i)) {
        int bytes = fieldBytes(info.fieldRep(i));
        if (bytes < 0) {
          throw unknownLaneFailure(info, i);
        }
        int align = Math.min(WORD_BYTES, bytes);
        next = alignUp(next, align);
        offsets[i] = (int) next;
        next += bytes;
      }
    }
    return offsets;
  }

  /**
   * Payload byte width of one non-pointer lane byte: word lanes by
   * representation, any reference lane by machine word ({@code addr} is
   * payload, never a pointer). Returns -1 for an unknown lane.
   * Package-visible for {@link Info}'s cached charge computation, which
   * replicates this packing at construction time.
   */
  static int fieldBytes(byte rep) {
    return switch (rep) {
      case Abi.REP_REF -> WORD_BYTES;
      case Abi.REP_INT, Abi.REP_WORD, Abi.REP_DOUBLE -> WORD_BYTES;
      case Abi.REP_INT32, Abi.REP_WORD32, Abi.REP_FLOAT -> 4;
      case Abi.REP_INT16, Abi.REP_WORD16 -> 2;
      case Abi.REP_INT8, Abi.REP_WORD8 -> 1;
      default -> -1;
    };
  }

  private static long alignUp(long offset, int align) {
    return ((offset + align - 1) / align) * align;
  }

  /** The result carries no refs: stale reference registers are cleared. */
  private static void clearStaleRefs(Fiber f) {
    for (int i = 0; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  /**
   * Pointer identity ignoring GC tags ({@code
   * reallyUnsafePtrEqualityUpToTag#} in {@code GHC.Internal.Heap.Closures},
   * used by {@code areBoxesEqual}).
   *
   * <p>Native STG tests raw pointer identity after masking the tag bits the
   * garbage collector steals for marking. The JVM object model has no
   * tagged pointers, so masking is the identity: this is plain reference
   * identity ({@code a == b}), exactly like the admitted {@code
   * reallyUnsafePtrEquality#} eager/worker legs. Nothing is entered,
   * forced, unwrapped, or read: thunks (including bottom) compare by
   * reference and never run, equal-valued but distinct closures compare
   * unequal, and Java {@code null} compares identical only to itself.
   *
   * @param a the first box; never entered
   * @param b the second box; never entered
   * @return {@code 1} when both operands are the identical reference,
   *     {@code 0} otherwise
   */
  public static int pointerEqualityUpToTag(Object a, Object b) {
    return a == b ? 1 : 0;
  }

  /**
   * Status entry for {@code reallyUnsafePtrEqualityUpToTag#}: two lifted
   * boxes in, one {@code Int#} out. The {@code 1}/{@code 0} verdict arrives
   * in {@code f.w[0]} (stale reference registers cleared, the result
   * carries no refs). Straight-line: never enters, never bounces, never
   * parks.
   *
   * @param f the running fiber; non-null
   * @param a the first box; never entered
   * @param b the second box; never entered
   * @return {@link Abi#RETURN}
   * @throws NullPointerException when {@code f} is null
   */
  public static int areBoxesEqual(Fiber f, Object a, Object b) {
    if (f == null) {
      throw new NullPointerException("HeapClosureOps.areBoxesEqual fiber");
    }
    f.w[0] = pointerEqualityUpToTag(a, b);
    clearStaleRefs(f);
    return Abi.RETURN;
  }
}
