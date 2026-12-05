// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Pure THUNK/PAP carrier layout facts for the no-force carrier
 * image/layout/ownership contract (Goal 0024, section "No-force carrier
 * image/layout/ownership contract (ADOPTED 2026-10-16, goal-only;
 * THUNK/PAP seam)", plus the verified corrections: two-word THUNK data
 * header, generic PAP IPE entry, static/CAF origin discrimination, the
 * FINAL geometry/JMM delta, the width-proof/CAF-factory delta, and the
 * FINAL data-layout/trust-gate delta).
 *
 * <p>This class computes pointer classification, counts, offsets, native
 * types, header words, data sizes, and tag-slot values from carrier
 * facts ONLY. It holds no RTS state, materializes no images, reads no
 * heap metadata, enters nothing, and forces nothing: every method is a
 * pure function of its arguments. The integrator's gate widening ({@code
 * WhereFromOps}, {@code UnpackClosureOps}), lazy attach, image entries
 * ({@code StackDecodeItbl.imageForThunk/imageForPap}), and IPE publish
 * call into these facts; the checks pin them standalone.
 *
 * <p>GEOMETRY: capture representations are erased to LIFTED/INT at
 * codegen and dropped from descriptors, so {@code refs.length} is NOT
 * a pointer count — the gate CLASSIFIES each captured reference with
 * {@link #isGuestPointer} and never assumes. POINTER slots are {@code
 * Con}/{@code Pap}/{@code Thunk}/{@code MutVar}/{@code MVar}/{@code
 * TVar}/{@code HsArray}/{@code ByteArray} ONLY, in slot order, into
 * the payload {@code Array#} (never forced). ANYTHING else in {@code
 * refs[]} refuses the WHOLE observation with a named slot-index +
 * class diagnostic. Non-closures are NEVER placed in the {@code
 * Array#}.
 *
 * <p>WIDTH: scalar packing is real, so {@code words[]}-as-raw64 needs
 * proof. The width gate ({@link #widthGateSatisfied}) admits zero-word
 * carriers unconditionally (the refs-only path is first-class) and
 * requires the per-site full-width proof bit for nonzero-word
 * carriers. Info counts ({@code wordArgs}/{@code refArgs}) are
 * compiler-authoritative: snapshot lengths must equal them, never
 * first-observed-wins.
 *
 * <p>DATA IMAGE (THUNK only; the constructor path is untouched): {@code
 * r[1] = [ordinal@0, reserved0@8, ptrs x 8 ZERO bytes, ...words]},
 * total {@code 8*(2+ptrs+nptrs)} bytes, numeric base {@code 16+8*ptrs}.
 * The ptr-slot zeros are explicitly NON-ADDRESSES (asserted {@code
 * == 0}, never interpreted as addresses); actual GC refs live ONLY in
 * the returned copied {@code HsArray}. Offsets stay payload-relative
 * refs-first, and now index the image directly: data index {@code =
 * 16 + off}. Total closure extent identity: {@code 2 + ptrs + nptrs}
 * words.
 *
 * <p>TRUST (integrator wiring; this class serves it): a THUNK
 * observation requires (a) snapshot lengths equal Info counts, (b)
 * canonical self-lookup {@code info.code.info(info.label) == info},
 * (c) Linker-marked trusted {@code Code} — else named refusal with
 * ZERO allocation (validation runs before the first allocation, every
 * observation including the first). PAP observations are trust-exempt
 * (shared image + generic entry over per-value descriptors);
 * constructor observations keep their unchanged path.
 *
 * <p>Native ground truth: pinned {@code
 * rts-headers/include/rts/storage/ClosureTypes.h:40-52} (THUNK 15-20,
 * PAP 25) and pinned {@code rts/include/.../Closures.h:22-24} ({@code
 * $A} pointers then {@code $B} non-pointers). The THUNK shape rule is
 * the exact analog of {@link Info#constrNativeType} for the THUNK
 * family: 15 baseline, 16/17/18/19/20 on exact 1_0/0_1/2_0/1_1/0_2
 * match over CLASSIFIED counts. Unlike CONSTR there is no NOCAF arm:
 * every other shape, including the empty (0,0) shape, is generic
 * THUNK 15. PAP is always 25. IND, BLACKHOLE, and every other kind
 * have NO layout facts here and are refused loudly.
 *
 * <p>Static origin has NO layout facts here either: THUNK_STATIC 21
 * header/extent semantics are an explicitly outstanding later slice.
 * Per-value static (CAF) carriers refuse at the gates before any heap
 * metadata is consulted; the per-Info {@link Info.HeapInfo} record
 * always describes the DYNAMIC interpretation. Nothing here infers
 * origin from Info, env, or state.
 *
 * <p>Data-image headers (pinned {@code Closures.h:77-85} {@code
 * StgThunkHeader = StgHeader + smp}, {@code ClosureMacros:385-389}):
 * the non-profiling 64-bit THUNK data image carries TWO header words
 * (stable per-image ordinal at byte 0, {@link #THUNK_HEADER_RESERVED}
 * zero at byte 8, payload after), unlike the constructor single-header
 * path. {@link #headerWords} makes the asymmetry explicit so no caller
 * silently reuses the constructor single-header copy. The native
 * {@code smp} word has no JVM counterpart and is explicitly 0, never
 * invented.
 *
 * <p>JMM: the gate admits on {@code stateAcquire() == UNEVALUATED}
 * (acquire) plus non-{@code caf}; the captured env is fixed after
 * claim ({@code setEnv} is single-threaded pre-share construction),
 * so the gate captures each array once and copies, and plain reads
 * after the acquire need no lock, no volatile re-read, and no state
 * re-gate. The primop never reads {@code payload()}, never enters,
 * never chases, never publishes, never reverts.
 */
public final class ThunkPapLayout {
  private ThunkPapLayout() {}

  /** Native THUNK tag: generic dynamic thunk (all unmatched shapes). */
  public static final int TAG_THUNK = 15;
  /** Native THUNK_1_0 tag: exactly one pointer, zero non-pointers. */
  public static final int TAG_THUNK_1_0 = 16;
  /** Native THUNK_0_1 tag: exactly zero pointers, one non-pointer. */
  public static final int TAG_THUNK_0_1 = 17;
  /** Native THUNK_2_0 tag: exactly two pointers, zero non-pointers. */
  public static final int TAG_THUNK_2_0 = 18;
  /** Native THUNK_1_1 tag: exactly one pointer, one non-pointer. */
  public static final int TAG_THUNK_1_1 = 19;
  /** Native THUNK_0_2 tag: exactly zero pointers, two non-pointers. */
  public static final int TAG_THUNK_0_2 = 20;
  /** Native PAP tag: every PAP, regardless of captured shape. */
  public static final int TAG_PAP = 25;

  /**
   * {@link Info.HeapInfo} tag for non-constructors: the constructor tag
   * is not applicable. The image tag slot stays {@link #IMAGE_TAG_SLOT}.
   */
  public static final int NON_CONSTRUCTOR_TAG = -1;
  /** Info-table image tag slot (u32 at byte 12): reserved 0 for non-constructors. */
  public static final int IMAGE_TAG_SLOT = 0;
  /** Machine word size in bytes. */
  public static final int WORD_BYTES = 8;
  /**
   * THUNK data-image second header word (byte 8): the native {@code
   * smp} word has no JVM counterpart, so it is explicitly 0, never
   * invented.
   */
  public static final long THUNK_HEADER_RESERVED = 0L;

  /**
   * Whether one captured reference-lane slot is a guest pointer: true
   * for exactly {@code Con}, {@code Pap}, {@code Thunk}, {@code
   * MutVar}, {@code MVar}, {@code TVar}, {@code HsArray}, {@code
   * ByteArray} — and false for everything else, including null.
   * Instanceof only, never forcing (no enter, no payload read, no
   * state change). Style precedent: {@code Weak.isHeapValue} (private
   * creation gate there); the SET here is deliberately narrower
   * (THUNK env pointers exclude unlifted values, descriptors,
   * administrative handles, and raise/stack closures, which refuse
   * with slot geometry instead).
   */
  public static boolean isGuestPointer(Object value) {
    return value instanceof Con
        || value instanceof Pap
        || value instanceof Thunk
        || value instanceof MutVar
        || value instanceof MVar
        || value instanceof TVar
        || value instanceof HsArray
        || value instanceof ByteArray;
  }

  /**
   * Classified pointer-field count for a THUNK carrier: the number of
   * {@code refs} slots satisfying {@link #isGuestPointer}, in slot
   * order. The gate classifies; it never assumes {@code refs.length}.
   * A dirty slot does NOT shrink this count: the gate refuses the
   * whole observation with the slot index + class instead.
   *
   * @throws NullPointerException when {@code refs} is null (caller bug;
   *     live carriers never carry a null env array)
   */
  public static int ptrCount(Object[] refs) {
    if (refs == null) {
      throw new NullPointerException("ThunkPapLayout: null refs");
    }
    int ptrs = 0;
    for (Object slot : refs) {
      if (isGuestPointer(slot)) {
        ptrs++;
      }
    }
    return ptrs;
  }

  /**
   * Non-pointer-word count for a THUNK carrier: exactly the captured
   * word-lane length (payload only; words are copied as full-width
   * raw64 ONLY under the width gate, never assumed).
   */
  public static int nonptrCount(int wordsLen) {
    if (wordsLen < 0) {
      throw negativeWordsLen(wordsLen);
    }
    return wordsLen;
  }

  /**
   * The width gate: zero-word carriers need NO proof (the refs-only
   * path is first-class); nonzero-word carriers REQUIRE the per-site
   * full-width proof bit.
   */
  public static boolean widthGateSatisfied(int wordCount, boolean proof) {
    if (wordCount < 0) {
      throw negativeWordCount(wordCount);
    }
    return wordCount == 0 || proof;
  }

  /**
   * Pinned native THUNK closure type for a pointer/non-pointer shape
   * over CLASSIFIED counts. Exact analog of {@link
   * Info#constrNativeType} for the THUNK family: specialized while
   * the shape matches a small rule exactly, else generic {@link
   * #TAG_THUNK} (no NOCAF arm).
   */
  public static int thunkNativeType(int ptrs, int nonptrs) {
    if (ptrs < 0 || nonptrs < 0) {
      throw negativeThunkShape(ptrs, nonptrs);
    }
    if (ptrs == 1 && nonptrs == 0) {
      return TAG_THUNK_1_0;
    }
    if (ptrs == 0 && nonptrs == 1) {
      return TAG_THUNK_0_1;
    }
    if (ptrs == 2 && nonptrs == 0) {
      return TAG_THUNK_2_0;
    }
    if (ptrs == 1 && nonptrs == 1) {
      return TAG_THUNK_1_1;
    }
    if (ptrs == 0 && nonptrs == 2) {
      return TAG_THUNK_0_2;
    }
    return TAG_THUNK;
  }

  /** Pinned native PAP closure type: always {@link #TAG_PAP}. */
  public static int papNativeType() {
    return TAG_PAP;
  }

  /**
   * Pinned native closure type for a carrier kind over CLASSIFIED
   * counts (the caller classifies first): the THUNK shape rule for
   * {@link Abi#THUNK}, {@link #TAG_PAP} for {@link Abi#PAP}. Every
   * other kind (IND, BLACKHOLE, constructors, functions, and the
   * rest) is refused: it has no carrier layout here.
   */
  public static int nativeTypeFor(int kind, int ptrs, int nonptrs) {
    if (kind == Abi.PAP) {
      if (ptrs < 0 || nonptrs < 0) {
        throw negativePapShape(ptrs, nonptrs);
      }
      return TAG_PAP;
    }
    if (kind == Abi.THUNK) {
      return thunkNativeType(ptrs, nonptrs);
    }
    throw noCarrierLayout(kind);
  }

  /**
   * Payload-relative field offsets over CLASSIFIED counts (the caller
   * classifies first): pointers first ({@code ptrs} entries: ref slot
   * {@code k} at byte {@code 8k}) then non-pointer words ({@code
   * nonptrs} entries: word slot {@code j} at byte {@code 8*ptrs+8j}),
   * 8-byte stride, one entry per field in field order. Offsets index
   * the THUNK data image directly (data index {@code = 16 + off}).
   *
   * <p>Note [Fail-Closed Carrier Guards]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The pure carrier facts stay total over small shapes and refuse
   * before any allocation once a shape leaves the addressable range:
   * run geometry is {@code int}-indexed, so a shape whose 8-byte-stride
   * offsets exceed {@link Integer#MAX_VALUE} refuses here instead of
   * allocating a gigabyte array or, worse, returning wrapped-negative
   * offsets on a large heap. The same construction-time discipline
   * covers {@link ApStack.FrameSnap} (a null {@code Info} is refused
   * where the snapshot is built, never as a far-away {@code
   * NullPointerException} mid-restore) and {@link CafRegistry} reads (a
   * null key is refused like the write path, never as a host {@code
   * ConcurrentHashMap} {@code NullPointerException}). Real producers
   * stay far below the bound (register-bank snapshots); the guards
   * change nothing on reachable shapes (INV-RTS-003/004 intact).
   */
  public static int[] offsetsFor(int ptrs, int nonptrs) {
    if (ptrs < 0 || nonptrs < 0) {
      throw negativeOffsetShape(ptrs, nonptrs);
    }
    int fields;
    try {
      fields = Math.addExact(ptrs, nonptrs);
    } catch (ArithmeticException overflow) {
      throw fieldCountOverflow(ptrs, nonptrs);
    }
    // See Note [Fail-Closed Carrier Guards]: refuse before allocating.
    if (fields > Integer.MAX_VALUE / WORD_BYTES) {
      throw fieldCountExceeds(ptrs, nonptrs);
    }
    int[] offsets = new int[fields];
    for (int i = 0; i < fields; i++) {
      offsets[i] = WORD_BYTES * i;
    }
    return offsets;
  }

  /**
   * Payload-relative field offsets for a carrier kind over CLASSIFIED
   * counts: {@link #offsetsFor} for {@link Abi#THUNK}. PAP has no
   * unpack layout (its {@code fun} is a descriptor, not a closure, so
   * no honest mapping exists) and every other kind has no carrier
   * layout: both refuse loudly.
   */
  public static int[] fieldOffsets(int kind, int ptrs, int nonptrs) {
    if (kind == Abi.PAP) {
      throw new IllegalArgumentException(
          "ThunkPapLayout: PAP has no unpack layout (fun is a descriptor, not a closure)");
    }
    if (kind != Abi.THUNK) {
      throw noCarrierLayout(kind);
    }
    return offsetsFor(ptrs, nonptrs);
  }

  /**
   * {@link Info.HeapInfo} tag for a carrier kind: {@link
   * #NON_CONSTRUCTOR_TAG} for THUNK and PAP (the constructor tag is
   * not applicable). Every other kind is refused.
   */
  public static int constrTag(int kind) {
    if (kind == Abi.THUNK || kind == Abi.PAP) {
      return NON_CONSTRUCTOR_TAG;
    }
    throw noCarrierLayout(kind);
  }

  /**
   * Info-table image tag slot (u32 at byte 12) for a carrier kind:
   * {@link #IMAGE_TAG_SLOT} (reserved 0) for THUNK and PAP. Every
   * other kind is refused.
   */
  public static int imageTagSlot(int kind) {
    if (kind == Abi.THUNK || kind == Abi.PAP) {
      return IMAGE_TAG_SLOT;
    }
    throw noCarrierLayout(kind);
  }

  /**
   * Data-image header words for a kind: 1 for {@link Abi#CONSTRUCTOR}
   * (stable ordinal only), 2 for {@link Abi#THUNK} (ordinal at byte 0
   * plus the reserved zero at byte 8). PAP has no data image (unpack
   * refused) and every other kind has no carrier layout: both refuse
   * loudly. Only this method spans constructors: it exists so the
   * shared unpack path cannot silently reuse the constructor
   * single-header copy for THUNK.
   */
  public static int headerWords(int kind) {
    if (kind == Abi.CONSTRUCTOR) {
      return 1;
    }
    if (kind == Abi.THUNK) {
      return 2;
    }
    if (kind == Abi.PAP) {
      throw new IllegalArgumentException(
          "ThunkPapLayout: PAP has no data-image header (unpack refused)");
    }
    throw noCarrierLayout(kind);
  }

  /**
   * Total THUNK data-image ({@code ByteArray#}) size in bytes: {@code
   * 8*(2+ptrs+nptrs)} (two header words, {@code ptrs} zero slots, then
   * the words). The pointer slots are explicitly NON-ADDRESSES: zeros
   * in the image, with actual GC refs living ONLY in the payload
   * array. (Constructor images keep their untouched path elsewhere.)
   */
  public static int dataSizeBytes(int ptrs, int nonptrs) {
    if (ptrs < 0 || nonptrs < 0) {
      throw negativeDataShape(ptrs, nonptrs);
    }
    long total = 16L + 8L * ptrs + 8L * nonptrs;
    if (total > Integer.MAX_VALUE) {
      throw dataImageExceeds(ptrs, nonptrs);
    }
    return (int) total;
  }

  /**
   * THUNK data-image numeric base: byte offset of word slot 0 ({@code
   * 16+8*ptrs}, past the two header words and the zero slots).
   */
  public static int numericBase(int ptrs) {
    if (ptrs < 0) {
      throw negativePtrs(ptrs);
    }
    long base = 16L + 8L * ptrs;
    if (base > Integer.MAX_VALUE) {
      throw numericBaseExceeds(ptrs);
    }
    return (int) base;
  }

  /*
   * Cold refusal builders, outlined (See Note [B3 Thunk CAF
   * Cold-Format Outlining] in {@link Thunk}): every hot carrier fact
   * keeps only its comparisons and branches; the string assembly lives
   * here. Messages are byte-identical to the old inline shape.
   */

  /** Cold negative-count refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativeWordsLen(int wordsLen) {
    return new IllegalArgumentException("ThunkPapLayout: negative wordsLen " + wordsLen);
  }

  /** Cold negative-count refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativeWordCount(int wordCount) {
    return new IllegalArgumentException("ThunkPapLayout: negative wordCount " + wordCount);
  }

  /** Cold negative-shape refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativeThunkShape(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: negative THUNK shape " + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold negative-shape refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativePapShape(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: negative PAP shape " + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold no-layout refusal, outlined. Never returns normally. */
  private static IllegalArgumentException noCarrierLayout(int kind) {
    return new IllegalArgumentException("ThunkPapLayout: no carrier layout for kind " + kind);
  }

  /** Cold negative-shape refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativeOffsetShape(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: negative offset shape " + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold overflow refusal, outlined. Never returns normally. */
  private static IllegalArgumentException fieldCountOverflow(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: field count overflows: " + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold range refusal, outlined. Never returns normally. */
  private static IllegalArgumentException fieldCountExceeds(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: field count exceeds addressable offsets for "
            + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold negative-shape refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativeDataShape(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: negative data shape " + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold range refusal, outlined. Never returns normally. */
  private static IllegalArgumentException dataImageExceeds(int ptrs, int nonptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: data image exceeds addressable bytes for "
            + ptrs + "p/" + nonptrs + "n");
  }

  /** Cold negative-count refusal, outlined. Never returns normally. */
  private static IllegalArgumentException negativePtrs(int ptrs) {
    return new IllegalArgumentException("ThunkPapLayout: negative ptrs " + ptrs);
  }

  /** Cold range refusal, outlined. Never returns normally. */
  private static IllegalArgumentException numericBaseExceeds(int ptrs) {
    return new IllegalArgumentException(
        "ThunkPapLayout: numeric base exceeds addressable bytes for " + ptrs + " ptrs");
  }
}
