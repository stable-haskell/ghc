// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * An immutable descriptor of an entry point, return point, join-point block,
 * constructor or stop frame (ADR 0012 section 1).
 *
 * <p>Every field is final and set in the constructor, so an Info is safely
 * published once constructed — except the link-time {@link #heapInfo}
 * descriptor, attached once under a volatile write before publication.
 */
public final class Info {
  /**
   * Precomputed unwind class (W17-HF1): {@link #UNWIND_NORMAL} for ordinary
   * default-unwind frames, {@link #UNWIND_SPECIAL} for frames whose {@link
   * Code#unwind} runs an effect beyond pop-and-raise, {@link #UNWIND_CATCH}
   * for synchronous and asynchronous exception handlers. Computed once in the canonical
   * constructor from {@code (code, kind)} so {@link Fiber#pushInfo} checks a
   * single byte with zero reflection, zero string compares, and zero virtual
   * calls on the hot call path.
   */
  public static final byte UNWIND_NORMAL = 0;
  public static final byte UNWIND_SPECIAL = 1;
  public static final byte UNWIND_CATCH = 2;

  /** The precomputed unwind class of this descriptor (see above). */
  public final byte unwindKind;

  /**
   * Code-class to unwind-class table. Keyed by exact {@code Class} (plus the
   * {@link AnnotateStackFrame} family via assignability, mirroring {@code
   * instanceof}), never by {@link Info} identity: every singleton unwind
   * {@link Code} is final with a private constructor and a single instance,
   * so exact-class membership coincides with the old identity audit on every
   * descriptor the RTS can build. {@link Abi#STOP} kind is handled in the
   * constructor (per-arity descriptors share one {@link Code}).
   *
   * <p>CRITICAL {@code <clinit>} SAFETY: {@link #computeValue} touches only
   * class literals (never an active use, so no initialization), {@link
   * Class#isAssignableFrom} (no initialization), and {@link Class#getName}
   * string compares. It never calls {@code ThunkUpdate.frame()}, {@code
   * CatchFrame.frame()}, or any other {@code frame()} accessor: those run
   * during their holder's own {@code <clinit>}, which is what constructs
   * this {@link Info} in the first place.
   */
  private static final ClassValue<Byte> CODE_UNWIND_KIND =
      new ClassValue<>() {
        @Override
        protected Byte computeValue(Class<?> c) {
          String n = c.getName();
          if ("ghcjvm.rts.ApStack$ResumeMarker".equals(n)
              || "ghcjvm.rts.Scheduler$FinalizerReturn".equals(n)) {
            return UNWIND_SPECIAL;
          }
          // Note [Terminal exception delivery]
          // Both callback terminal entries catch a fresh exception, including
          // self-throwTo during message forcing. Classifying them as SPECIAL
          // would let AsyncUnwind discard them and their reporting state.
          if (c == CatchFrame.class || "ghcjvm.rts.CatchFrame$Compiled".equals(n)
              || c == MallocOps.AdjustorTerminalCode.class) {
            return UNWIND_CATCH;
          }
          if (c == ThunkUpdate.class
              || c == CostCentreStack.SetCcsFrame.class
              || c == MaskFrame.class
              || c == AtomicallyFrame.class
              || c == AtomicallyRestartFrame.class
              || c == CatchRetryFrame.class
              || c == CatchStmFrame.class
              || c == UnderflowFrame.class
              || c == StmCatchOps.R0Seed.class
              || c == Thunk.EnterUpdatee.class
              || c == AsyncResume.class
              || AnnotateStackFrame.class.isAssignableFrom(c)) {
            return UNWIND_SPECIAL;
          }
          // O2R/GC-1 (opt.deep-unwound): the table above pins the known
          // RTS sites, but any other Code subclass may still override
          // unwind (test-local verification frames, future generated
          // frames). A custom override always carries an effect beyond
          // pop-and-raise, so classify it SPECIAL: the range pre-pass
          // then runs the real override instead of bulk-skipping it.
          // One cached lookup per distinct class (same shape as
          // Dispatcher.usesDefaultUnwind); ordinary generated blocks
          // still read NORMAL with zero hot-path cost.
          return overridesUnwind(c) ? UNWIND_SPECIAL : UNWIND_NORMAL;
        }
      };

  /** The Code instance holding the block; null for a constructor. */
  public final Code code;
  /** The block label within {@link #code}. */
  public final int label;
  /** One of the Abi kind constants. */
  public final int kind;
  /** A diagnostic name: the JSTG identity rendered for people. */
  public final String name;
  /**
   * Lexical cost-center identity for causal laziness attribution (Slice 3).
   * Zero bytes of extra heap state per {@link Thunk} or {@link Con}: this
   * lives strictly on the shared static descriptor.
   *
   * <p>{@code 0L} is reserved for synthetic/internal runtime frames
   * ({@code <update>}, {@code <catch>}, {@code <stop>}, constructors with
   * no cost center, etc.). Named function/thunk descriptors (kind {@link
   * Abi#FUNCTION} or {@link Abi#THUNK} with a non-synthetic name) carry a
   * deterministic non-zero 64-bit ID derived from the name (see {@link
   * #deriveLexicalCostCenterId}), unless an explicit {@code H_mstg}-derived
   * ID was supplied via {@link #withLexicalCostCenterId}.
   */
  public final long lexicalCostCenterId;
  /** Word-lane registers the block reads on entry. */
  public final int wordArgs;
  /** Reference-lane registers the block reads on entry. */
  public final int refArgs;
  /**
   * Formal arity on the RepArity scale (ADR 0018 §1): the number of
   * post-unarise JSTG formals, each void formal counting one, free variables
   * excluded. For FUNCTION kinds from codegen this is explicit; the
   * {@link #block} overload defaults it to {@code wordArgs + refArgs} for
   * test-only compatibility (R-6 rule choice (a)). Formal 0 on FUNCTION means
   * "entered, never a value" (R-7).
   */
  public final int formalArity;
  /** Word slots of the frame, for a return point. */
  public final int wordSlots;
  /** Reference slots of the frame, excluding the Info itself. */
  public final int refSlots;
  /** The constructor tag, from 1; 0 for other kinds. */
  public final int tag;
  /**
   * Compiler-recorded per-site proof that every captured WORD lane of a
   * THUNK value is full machine-word width (Goal 0024 THUNK/PAP seam).
   * False everywhere except descriptors built with an explicit per-site
   * computation (integrator-owned codegen); {@link #thunkBlock} is the
   * only factory that can set it true, and all existing constructors
   * and factories default it to false. The word-lane admission gate
   * consults this bit together with the compiler-authoritative capture
   * counts ({@link #wordArgs}/{@link #refArgs}); it is never inferred
   * at runtime.
   */
  public final boolean captureWordsFullWidth;
  /** Packed FUNCTION flag 0: origin unrecorded (legacy/test descriptors). */
  static final int FUN_ORIGIN_UNKNOWN = 0;
  /** Packed FUNCTION flag 1: a top-level (static) closure, codegen-recorded. */
  static final int FUN_ORIGIN_STATIC = 1;
  /** Packed FUNCTION flag 2: a local (dynamic) closure, codegen-recorded. */
  static final int FUN_ORIGIN_DYNAMIC = 2;
  /**
   * Codegen-recorded static/dynamic origin of a FUNCTION descriptor
   * for heap inspection. {@link #FUN_ORIGIN_STATIC} for a top-level bind
   * ({@code CgStgTopBinding}), {@link #FUN_ORIGIN_DYNAMIC} for a local
   * closure allocation site, {@link #FUN_ORIGIN_UNKNOWN} everywhere the
   * emitter recorded nothing. Never inferred at runtime: consumers treat
   * UNKNOWN exactly as the legacy generic FUN shape. Meaningless on
   * non-FUNCTION kinds. This is the JVM carrier of pinned
   * {@code IsStatic} in {@code GHC.Runtime.Heap.Layout.mkHeapRep} /
   * {@code rtsClosureType} (pinned {@code Layout.hs}).
   */
  final int funOrigin;
  /** A constructor's field representations, in field order; empty otherwise. */
  private final byte[] fieldReps;
  /**
   * Additive per-field semantic tags, parallel to {@link #fieldReps}, or null
   * when unavailable (every legacy descriptor, even empty ones). Tags are the
   * EXACT manifest {@code field_reps} strings ({@code lifted}, {@code
   * unlifted}, {@code boxed}, {@code addr}, numerics) — never a new
   * vocabulary, never inferred from the byte lane. Lane geometry always comes
   * from {@link #fieldReps}; these tags only refine closure-vs-payload
   * meaning for size accounting. Never consulted by reachability (WeakTrace).
   */
  private final String[] semanticReps;

  /**
   * Immutable constructor heap-info descriptor (Goal 0028 heap seam),
   * attached once by the {@link Linker} to canonical manifest
   * constructor Infos. Null means unavailable (every non-manifest
   * descriptor and any manifest shape the layout cannot represent —
   * consumers refuse, nothing is inferred). Volatile: written once on
   * the linking thread before the descriptor is published.
   */
  private volatile HeapInfo heapInfo;
  /** Cached positive constructorSizeWords result (0 when uncomputed). */
  int cachedConstructorSizeWords;
  /**
   * W16-4: precomputed guest-logical allocation charge in bytes for one
   * freshly allocated value of this descriptor, so RTS intrinsics (such as
   * {@code BigNatOps}) read a single final {@code long} instead of
   * recomputing field-width math on every allocation. For {@link
   * Abi#CONSTRUCTOR} descriptors this is byte-identical to {@code 8L *
   * HeapClosureOps.constructorSizeWords(info)} wherever the runtime
   * defines it (one STG header word plus packed payload words, e.g. 16
   * bytes for {@code IS}/{@code IP}/{@code IN}/{@code C#} and 24 bytes
   * for {@code (:)}); for every other descriptor the entry widths ({@code
   * wordArgs}/{@code refArgs}) keep the two-header-word convention
   * ({@code 16L + 8L * (wordArgs + refArgs)}). Matches the Codegen
   * per-constructor charge arithmetic exactly.
   */
  public final long chargeBytes;
  /**
   * Cached zero-capture PAP for FUNCTION descriptors (W10-2). Volatile:
   * {@link Pap#ofFunction} reads it on every function-value materialization
   * (plain hit read, acquire-or-stronger via volatility) and publishes the
   * first-built PAP with a volatile release, so concurrent racers either see
   * null (then build an equal PAP, last write wins, both valid) or a safely
   * published immutable PAP. Never mutated after publication.
   */
  volatile Pap cachedFunctionPap;
  /**
   * rem-p2-perf-sub2x: cached derived flat-PAP descriptor for FUNCTION
   * descriptors ({@code name + "/pap"}, the canonical instance {@link
   * Pap#descriptor} interns for that name). {@link Pap#derivedInfo} reads it
   * on every flat-PAP {@code info()} call (a plain hit read,
   * acquire-or-stronger via volatility) and publishes the first-built
   * descriptor with a volatile release, so concurrent racers either see null
   * (then compute the equal canonical descriptor, last write wins) or a
   * safely published immutable PAP-kind descriptor. Saves one string
   * concatenation plus one descriptor-cache lookup per undersaturated apply
   * across all workloads. Only FUNCTION entries ever derive one (PAP-kind
   * descriptors never call {@code derivedInfo}), so the added conjunct in
   * {@link #isCodeFreePapDescriptor} keeps that predicate exact.
   */
  volatile Info cachedPapDescriptor;
  /**
   * Precomputed static-pointer identity: true when this descriptor names a
   * {@code GHC.Internal.StaticPtr.StaticPtr} constructor, either unqualified
   * or unit-qualified ({@code ghc-internal:...}). Computed once in the
   * canonical constructor so {@link Con#noteConstructed} degrades to a single
   * predicted-false boolean read instead of a {@code String.equals} plus a
   * {@code String.endsWith} on every constructor allocation.
   */
  public final boolean isStaticPtrCon;
  /** Precomputed canonical {@code GHC.Internal.Types.I#} constructor identity (W12-0/W12-5). */
  public final boolean isIntLikeCon;
  /** Precomputed canonical {@code GHC.Internal.Types.C#} constructor identity (W12-0/W12-5). */
  public final boolean isCharLikeCon;
  /** Per-descriptor static box table for {@code INTLIKE}/{@code CHARLIKE} (W12-0/W12-5). */
  volatile Con.W1[] boxedStaticCache;
  /**
   * Wave 41-02: unboxed scalar-result descriptor for {@link Thunk.PrimResult}
   * (PRD {@code iso-w41-02}). The canonical lifted box constructor for this
   * scalar thunk's result bits (e.g. the {@code I#}/{@code C#} constructor
   * {@link Info} for {@code BOX_INT_CACHE}/{@code BOX_CHAR_CACHE}, the
   * {@code W#}/{@code D#}/{@code F#} constructor for the direct kinds).
   * Null unless {@link #withPrimResult} attached one: only scalar-thunk
   * descriptors carry it, so every other descriptor keeps its exact
   * historical footprint.
   *
   * <p>Zero bytes per heap {@link Thunk.PrimResult} instance: this lives
   * strictly on the shared static descriptor.
   *
   * <p>See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   * in {@link Thunk}.
   */
  public final Info resultConInfo;
  /**
   * Wave 41-02: boxing lane for {@link #boxPrim}, one of the {@code
   * BOX_CON_W1}/{@code BOX_INT_CACHE}/{@code BOX_CHAR_CACHE}/{@code
   * BOX_WORD}/{@code BOX_DOUBLE}/{@code BOX_FLOAT} constants below.
   * {@code BOX_PRIM_NONE} (0) unless {@link #withPrimResult} attached a
   * lane. Zero bytes per heap {@link Thunk.PrimResult} instance.
   *
   * <p>See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   * in {@link Thunk}.
   */
  public final byte primBoxKind;

  /** Wave 41-02: no scalar-result lane attached (the default). */
  public static final byte BOX_PRIM_NONE = 0;
  /** Wave 41-02: box through {@code new Con.W1(resultConInfo, bits)}. */
  public static final byte BOX_CON_W1 = 1;
  /**
   * Wave 41-02: box through {@link Con#boxInt}, hitting the {@code INTLIKE}
   * per-descriptor static cache at 0 B for {@code -128..255}.
   */
  public static final byte BOX_INT_CACHE = 2;
  /**
   * Wave 41-02: box through {@link Con#boxChar}, hitting the {@code
   * CHARLIKE} per-descriptor static cache at 0 B for {@code 0..255}.
   */
  public static final byte BOX_CHAR_CACHE = 3;
  /** Wave 41-02: box a machine word through {@code new Con.W1}. */
  public static final byte BOX_WORD = 4;
  /**
   * Wave 41-02: box a {@code Double.doubleToRawLongBits} payload through
   * {@code new Con.W1} (NaN-bit-preserving round trip).
   */
  public static final byte BOX_DOUBLE = 5;
  /**
   * Wave 41-02: box a {@code Float.floatToRawIntBits} payload (low 32 bits)
   * through {@code new Con.W1}.
   */
  public static final byte BOX_FLOAT = 6;
  /**
   * W20-3: precomputed unwind-special bit, so {@link Fiber#pushInfo} tests
   * one boolean field instead of {@link Fiber#isUnwindSpecial}'s 13-branch
   * {@code instanceof}/identity chain on every push. Computed from the
   * descriptor's own kind plus the code object's runtime class name — never
   * by dereferencing other classes' frame singletons, which would be unsound
   * while those classes are mid-{@code <clinit>} constructing this very
   * descriptor (the singleton field still reads null). The closed world
   * mirrors {@code Fiber.isUnwindSpecial} exactly (13 singletons by code
   * class, every {@link Abi#STOP} arity by kind, multi-geometry {@code
   * AnnotateStackFrame} by type, two private-nested classes by name); any
   * future frame added there must be added to {@link #computeUnwindSpecial}
   * too (the Wave 20 check asserts field/method agreement on every known
   * frame).
   */
  public final boolean isUnwindSpecial;
  /**
   * Wave 33J: precomputed {@code MVar.hasGeneratedReturnFrame} bit, computed
   * once per {@code Code} class in the canonical constructor so contended
   * {@code MVar.take} parks read a single final boolean instead of running
   * {@code getClass().getName().startsWith(...)} plus 5 {@code instanceof}
   * checks inside the {@code RtsLock -> MVar} critical section.
   */
  public final boolean mvarTakeResumable;
  /**
   * Note [Negative thunk block lookups]
   * A fresh thunk at an apply site can settle to a Pap on every call without
   * ever installing a guard. When the block is private or missing, repeating
   * publicLookup for every such thunk allocates a new exception each time.
   * The code receiver and label are final. Remember a failed lookup only on
   * this descriptor, without retaining the receiver in a global cache.
   * Concurrent first misses may repeat the lookup. A volatile true only
   * suppresses optional specialization, never ordinary entry or evaluation.
   */
  volatile boolean noPublicThunkBlock;

  /** Lazily bound or linker-attached scalar {@code b<label>$direct} handle (W12-0/W12-4). */
  private volatile java.lang.invoke.MethodHandle directEntry;
  private volatile boolean directEntryResolved;
  /**
   * Wave 34AJ: slow-mode direct-entry eligibility. Set once when the {@link
   * Linker} records this entry as the resolution target of a lazy import
   * proxy (patch or first enter), never cleared: a saturated scalar apply
   * of a materialized lazy import may then enter the compiled {@code
   * $direct} body even outside the fast configuration (the Wave 34AJ unwrap
   * contract), while ordinary entries keep the legacy slow register path
   * (see the {@code w10-sat-direct} default-mode legs). Volatile for safe
   * publication: the recording thread's materialization happens-before any
   * reader of this flag, mirroring {@link #directEntry}.
   */
  private volatile boolean slowDirectEligible;
  /**
   * W23: cached bound {@code $unboxed} worker handle plus the exact call-site
   * type it was resolved for (single-slot: one descriptor exposes at most
   * one carrier shape). Guarded by the {@code unboxedEntry} monitor.
   */
  private java.lang.invoke.MethodHandle unboxedEntry;
  private java.lang.invoke.MethodType unboxedEntryType;

  /**
   * Constructor heap identity: the canonical info-table image addresses
   * plus the pinned native layout facts, built by the {@link Linker}
   * from structured constructor identity and the exact manifest {@code
   * field_reps} (never name parsing).
   *
   * @param structAddr standard-struct base (ptrs u32@0, nptrs u32@4,
   *     native type u32@8, zero-based constructor tag u32@12)
   * @param keyAddr info key at {@code struct + 16} (the {@code whereFrom#}
   *     / IPE lookup key)
   * @param nativeType pinned native closure type ({@code CONSTR} family)
   * @param constrTag zero-based constructor tag ({@code Info.tag - 1})
   * @param ptrCount GC-pointer fields (one word each)
   * @param nonptrCount payload NON-POINTER WORDS (packed per the pinned
   *     size rule, never field counts)
   * @param fieldOffsets payload byte offset per field index, in field
   *     order (pointers first, then payload with native alignment)
   */
  public record HeapInfo(
      Addr structAddr,
      Addr keyAddr,
      int nativeType,
      int constrTag,
      int ptrCount,
      int nonptrCount,
      int[] fieldOffsets) {
    public HeapInfo {
      if (structAddr == null || keyAddr == null || fieldOffsets == null) {
        throw new NullPointerException("HeapInfo null member");
      }
      // W305: ptr/nonptr counts and per-field offsets are the GC-traced shape
      // of the closure (WeakTrace/HeapClosureOps consume them verbatim), so a
      // negative count, a tag below the -1 non-constructor sentinel, a
      // negative offset, or fewer offsets than ptr+nonptr words (every
      // pointer word and every packed payload word carries a field offset;
      // sub-word payload fields only ever add more) refuses here, at attach
      // time, instead of poisoning a later trace.
      //
      // Sole exception, the ordinary nullary constructor: the pinned size
      // rule floors the payload at one word (HeapClosureOps
      // constructorSizeWordsSlow: HEADER + max(1, payloadWords)), so the
      // Linker derives ptrs=0 / nonptrs=1 / CONSTR_0_1 (nativeType 3) for a
      // fieldless constructor while fieldOffsets — one entry per field —
      // is empty. That one non-pointer word is minimum-payload padding,
      // not a field, so it carries no offset. The exception is exactly
      // that derived shape, zero-based constructor tag included (the -1
      // sentinel belongs to non-constructors, whose native types are
      // never 3); every other shortfall still refuses.
      boolean nullaryMinPayload = nativeType == 3 && ptrCount == 0 && nonptrCount == 1
          && constrTag >= 0 && fieldOffsets.length == 0;
      if (ptrCount < 0 || nonptrCount < 0 || nativeType < 0 || constrTag < -1
          || (!nullaryMinPayload
              && (long) ptrCount + (long) nonptrCount > fieldOffsets.length)) {
        throw heapInfoShapeFailure(ptrCount, nonptrCount, nativeType, constrTag, fieldOffsets.length);
      }
      for (int off : fieldOffsets) {
        if (off < 0) {
          throw heapInfoShapeFailure(ptrCount, nonptrCount, nativeType, constrTag, fieldOffsets.length);
        }
      }
      fieldOffsets = fieldOffsets.clone();
    }

    @Override
    public int[] fieldOffsets() {
      return fieldOffsets.clone();
    }
  }

  /**
   * Deferred heap-info materialization (OPT-14): a one-shot factory for
   * the descriptor, registered by the {@link Linker} instead of eagerly
   * allocating the native info-table image for every manifest
   * constructor. Cleared once the descriptor materializes (or fails, in
   * which case the descriptor stays unavailable exactly as if the eager
   * attach had thrown). Volatile for safe publication; materialization
   * itself serializes on the descriptor.
   */
  private volatile java.util.function.Supplier<HeapInfo> heapInfoSupplier;

  /**
   * The attached heap-info descriptor, or null when unavailable.
   * Materializes a deferred {@link #attachHeapInfoLazy} factory on first
   * query so unreachable constructors never allocate native info-table
   * images.
   */
  public HeapInfo heapInfo() {
    HeapInfo h = this.heapInfo;
    if (h != null) {
      return h;
    }
    if (this.heapInfoSupplier == null) {
      return this.heapInfo;
    }
    synchronized (this) {
      h = heapInfo;
      if (h != null) {
        return h;
      }
      java.util.function.Supplier<HeapInfo> s2 = heapInfoSupplier;
      if (s2 == null) {
        return heapInfo;
      }
      HeapInfo fresh = null;
      try {
        fresh = s2.get();
      } catch (RuntimeException | Error materializeFailed) {
        fresh = null;
      }
      if (fresh != null) {
        this.heapInfo = fresh;
      }
      this.heapInfoSupplier = null;
      return this.heapInfo;
    }
  }

  /**
   * Attach the heap-info descriptor once, on the linking thread.
   *
   * @throws NullPointerException when {@code heapInfo} is null
   * @throws IllegalStateException when a descriptor is already attached
   */
  void attachHeapInfo(HeapInfo heapInfo) {
    if (heapInfo == null) {
      throw new NullPointerException("Info.attachHeapInfo null");
    }
    synchronized (this) {
      if (this.heapInfo != null || this.heapInfoSupplier != null) {
        throw heapAttachedFailure(name);
      }
      this.heapInfo = heapInfo;
    }
  }

  /**
   * Register a one-shot deferred heap-info factory (OPT-14), materialized
   * on the first {@link #heapInfo()} query. A null factory result (or a
   * factory throw) leaves the descriptor unavailable, mirroring the eager
   * attach's best-effort catch in the linker.
   *
   * @throws NullPointerException when {@code supplier} is null
   * @throws IllegalStateException when a descriptor or factory is already attached
   */
  void attachHeapInfoLazy(java.util.function.Supplier<HeapInfo> supplier) {
    if (supplier == null) {
      throw new NullPointerException("Info.attachHeapInfoLazy null");
    }
    synchronized (this) {
      if (this.heapInfo != null || this.heapInfoSupplier != null) {
        throw heapAttachedFailure(name);
      }
      this.heapInfoSupplier = supplier;
    }
  }

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Link-time descriptor attach paths stay a null check plus one
   * synchronized publish with zero `invokedynamic` string concatenation
   * (see Note [B3 Caf Closure Inline Budget] in {@link Pap}). The
   * double-attach conflict text lives in the single cold builder below,
   * shared by the eager and lazy attach entries; messages are
   * byte-identical to the inline throws they replace.
   */

  /** Cold double-attach refusal (See Note [B3 Caf Closure Inline Budget]). */
  private static IllegalArgumentException heapInfoShapeFailure(
      int ptrCount, int nonptrCount, int nativeType, int constrTag, int offsets) {
    return new IllegalArgumentException(
        "HeapInfo shape ptrCount=" + ptrCount + " nonptrCount=" + nonptrCount
            + " nativeType=" + nativeType + " constrTag=" + constrTag
            + " fieldOffsets=" + offsets);
  }

  private static IllegalStateException heapAttachedFailure(String name) {
    return new IllegalStateException("Info heap descriptor already attached: " + name);
  }

  /**
   * Pinned native constructor closure type for a pointer/non-pointer
   * shape (Goal 0028 heap seam). Exact port of {@code rtsClosureType}
   * for {@code Constr} (pinned {@code compiler/GHC/Runtime/Heap/
   * Layout.hs:452-459}; numbers from pinned {@code rts-headers/include/
   * rts/storage/ClosureTypes.h:27-34}): specialized while the shape is
   * small, {@code CONSTR_NOCAF} for pointer-free shapes past two
   * non-pointers, else generic {@code CONSTR}.
   */
  public static int constrNativeType(int ptrs, int nonptrs) {
    if (ptrs == 1 && nonptrs == 0) {
      return 2; // CONSTR_1_0
    }
    if (ptrs == 0 && nonptrs == 1) {
      return 3; // CONSTR_0_1
    }
    if (ptrs == 2 && nonptrs == 0) {
      return 4; // CONSTR_2_0
    }
    if (ptrs == 1 && nonptrs == 1) {
      return 5; // CONSTR_1_1
    }
    if (ptrs == 0 && nonptrs == 2) {
      return 6; // CONSTR_0_2
    }
    if (ptrs == 0) {
      return 7; // CONSTR_NOCAF
    }
    return 1; // CONSTR
  }

  /**
   * Note [Bare function layout]
   * GHC.Runtime.Heap.Layout.mkHeapRep pads a dynamic closure to at least
   * one payload word. With no captures this word is non-pointer slop.
   * Static functions have no payload. Old rows keep the generic FUN
   * layout because arity alone cannot tell us where a function was built.
   */
  int bareFunPadding() {
    return funOrigin == FUN_ORIGIN_DYNAMIC ? 1 : 0;
  }

  /** Pinned rtsClosureType for the zero-capture case only. */
  int bareFunType() {
    return switch (funOrigin) {
      case FUN_ORIGIN_DYNAMIC -> 10; // FUN_0_1
      case FUN_ORIGIN_STATIC -> 14; // FUN_STATIC
      default -> 8; // legacy FUN
    };
  }

  public Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps) {
    this(code, label, kind, name, wordArgs, refArgs, wordArgs + refArgs, wordSlots, refSlots, tag, fieldReps);
  }

  public Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int formalArity,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps) {
    this(code, label, kind, name, wordArgs, refArgs, formalArity, wordSlots, refSlots, tag, fieldReps, null);
  }

  public Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int formalArity,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps,
      String[] semanticReps) {
    this(
        code,
        label,
        kind,
        name,
        wordArgs,
        refArgs,
        formalArity,
        wordSlots,
        refSlots,
        tag,
        fieldReps,
        semanticReps,
        false,
        null,
        BOX_PRIM_NONE);
  }

  /**
   * Deterministic non-zero 64-bit ID for a named function/thunk
   * descriptor, {@code 0L} for everything synthetic.
   *
   * <p>Only kinds {@link Abi#FUNCTION}/{@link Abi#THUNK} with a
   * non-synthetic name (non-null, non-empty, not starting with {@code
   * '<'}) hash to a non-zero ID. Every other shape — synthetic frames,
   * constructors, PAPs, return points — maps to {@code 0L}. The mix is a
   * fast FNV-1a plus SplitMix64 finalizer over the name chars only:
   * {@code <clinit>}-safe (touches no other class, allocates nothing).
   * A zero mixer output folds to {@code 1L} so named descriptors never
   * read as synthetic.
   */
  static long deriveLexicalCostCenterId(int kind, String name) {
    if ((kind != Abi.THUNK && kind != Abi.FUNCTION)
        || name == null
        || name.isEmpty()
        || name.charAt(0) == '<') {
      return 0L;
    }
    long h = 0xcbf29ce484222325L;
    for (int i = 0; i < name.length(); i++) {
      h ^= name.charAt(i);
      h *= 0x100000001b3L;
    }
    h ^= h >>> 30;
    h *= 0xbf58476d1ce4e5b9L;
    h ^= h >>> 27;
    h *= 0x94d049bb133111ebL;
    h ^= h >>> 31;
    return h == 0L ? 1L : h;
  }

  private Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int formalArity,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps,
      String[] semanticReps,
      boolean captureWordsFullWidth,
      Info resultConInfo,
      byte primBoxKind) {
    this(
        code,
        label,
        kind,
        name,
        wordArgs,
        refArgs,
        formalArity,
        wordSlots,
        refSlots,
        tag,
        fieldReps,
        semanticReps,
        captureWordsFullWidth,
        deriveLexicalCostCenterId(kind, name),
        resultConInfo,
        primBoxKind,
        FUN_ORIGIN_UNKNOWN);
  }

  private Info(
      Code code,
      int label,
      int kind,
      String name,
      int wordArgs,
      int refArgs,
      int formalArity,
      int wordSlots,
      int refSlots,
      int tag,
      byte[] fieldReps,
      String[] semanticReps,
      boolean captureWordsFullWidth,
      long lexicalCostCenterId,
      Info resultConInfo,
      byte primBoxKind,
      int funOrigin) {
    this.code = code;
    this.label = label;
    this.kind = kind;
    this.name = name;
    this.lexicalCostCenterId = lexicalCostCenterId;
    this.wordArgs = wordArgs;
    this.refArgs = refArgs;
    this.formalArity = formalArity;
    this.wordSlots = wordSlots;
    this.refSlots = refSlots;
    this.tag = tag;
    this.captureWordsFullWidth = captureWordsFullWidth;
    this.funOrigin = funOrigin;
    this.resultConInfo = resultConInfo;
    this.primBoxKind = primBoxKind;
    this.unwindKind = kind == Abi.STOP ? UNWIND_SPECIAL : unwindKindFor(code);
    this.isStaticPtrCon = "GHC.Internal.StaticPtr.StaticPtr".equals(name)
        || (name != null && name.endsWith(":GHC.Internal.StaticPtr.StaticPtr"));
    this.isIntLikeCon =
        kind == Abi.CONSTRUCTOR
            && ("GHC.Internal.Types.I#".equals(name)
                || (name != null && name.endsWith(":GHC.Internal.Types.I#")));
    this.isCharLikeCon =
        kind == Abi.CONSTRUCTOR
            && ("GHC.Internal.Types.C#".equals(name)
                || (name != null && name.endsWith(":GHC.Internal.Types.C#")));
    if (fieldReps == null) {
      throw new NullPointerException("fieldReps");
    }
    this.fieldReps = fieldReps.clone();
    if (semanticReps != null && semanticReps.length != fieldReps.length) {
      throw new IllegalArgumentException("semanticReps must parallel fieldReps");
    }
    this.semanticReps = semanticReps == null ? null : semanticReps.clone();
    this.chargeBytes = chargeBytesOf(kind, wordArgs, refArgs, this.fieldReps, this.semanticReps);
    this.isUnwindSpecial = computeUnwindSpecial(code, kind);
    this.mvarTakeResumable = computeMVarTakeResumable(code);
  }

  private static final ClassValue<Boolean> CODE_MVAR_TAKE_RESUMABLE =
      new ClassValue<>() {
        @Override
        protected Boolean computeValue(Class<?> c) {
          String cls = c.getName();
          return cls.startsWith("hs.")
              || cls.startsWith("ghcjvm.gen.")
              || ThunkUpdate.class.isAssignableFrom(c)
              || CatchFrame.class.isAssignableFrom(c)
              || MaskFrame.class.isAssignableFrom(c)
              || UnderflowFrame.class.isAssignableFrom(c)
              || Stop.class.isAssignableFrom(c);
        }
      };

  private static boolean computeMVarTakeResumable(Code code) {
    return code != null && CODE_MVAR_TAKE_RESUMABLE.get(code.getClass());
  }

  /**
   * W20-3: closed-world unwind-special computation for {@link #isUnwindSpecial}.
   * Uses only the descriptor's own kind and the code object's runtime class
   * (an {@code instanceof} check, which never triggers class initialization,
   * plus exact binary-name matches): safe while the frame classes themselves
   * are mid-{@code <clinit>}. Must be kept in agreement with {@link
   * Fiber#isUnwindSpecial} (which stays the audit source of truth).
   */
  private static boolean computeUnwindSpecial(Code code, int kind) {
    if (code == null) {
      return false;
    }
    if (kind == Abi.STOP) {
      // Every Stop arity (per-arity Info, shared singleton Code).
      return true;
    }
    if (code instanceof AnnotateStackFrame) {
      // frameFor(word, ref) geometries share the override.
      return true;
    }
    return switch (code.getClass().getName()) {
      case "ghcjvm.rts.ThunkUpdate",
          "ghcjvm.rts.CatchFrame",
          "ghcjvm.rts.CatchFrame$Compiled",
          "ghcjvm.rts.MaskFrame",
          "ghcjvm.rts.AtomicallyFrame",
          "ghcjvm.rts.AtomicallyRestartFrame",
          "ghcjvm.rts.CatchRetryFrame",
          "ghcjvm.rts.CatchStmFrame",
          "ghcjvm.rts.UnderflowFrame",
          "ghcjvm.rts.StmCatchOps$R0Seed",
          "ghcjvm.rts.Thunk$EnterUpdatee",
          "ghcjvm.rts.AsyncResume",
          "ghcjvm.rts.AnnotateStackFrame",
          "ghcjvm.rts.ApStack$ResumeMarker",
          "ghcjvm.rts.Scheduler$FinalizerReturn" -> true;
      default -> false;
    };
  }

  /**
   * True when {@code c} overrides {@link Code#unwind} with a custom effect.
   * Clinit-safe: class literals never trigger initialization and {@link
   * Class#getMethod} works on a merely loaded class, so this never runs a
   * frame accessor mid-{@code <clinit>}. Fail-closed: a reflection failure
   * classifies SPECIAL so the real virtual call still runs.
   */
  private static boolean overridesUnwind(Class<?> c) {
    try {
      return c.getMethod("unwind", Fiber.class).getDeclaringClass() != Code.class;
    } catch (NoSuchMethodException | SecurityException e) {
      return true;
    }
  }

  /**
   * Classify {@code code} for {@link #unwindKind}: null code (constructors)
   * is ordinary; otherwise one {@link ClassValue} lookup per distinct class.
   */
  private static byte unwindKindFor(Code code) {
    if (code == null) {
      return UNWIND_NORMAL;
    }
    return CODE_UNWIND_KIND.get(code.getClass());
  }

  /**
   * W16-4: the {@link #chargeBytes} formula. Constructor descriptors
   * replicate {@link HeapClosureOps#constructorSizeWords} packing exactly
   * (one STG header word plus packed payload words with the {@code
   * max(1, payload)} floor): closure lanes ({@code lifted}/{@code
   * unlifted}/{@code boxed} with semantic tags, else raw {@code REP_REF}
   * lanes) pack first at one word each, payload lanes pack with {@code
   * min(8, width)} alignment via {@link HeapClosureOps#fieldBytes}, and
   * unknown lanes conservatively count one word (the runtime refuses
   * those descriptors instead of inferring them, so parity is only
   * required where the runtime defines the size). Every other descriptor
   * counts its entry widths with the two-header-word convention.
   */
  private static long chargeBytesOf(
      int kind, int wordArgs, int refArgs, byte[] fieldReps, String[] semanticReps) {
    if (kind == Abi.CONSTRUCTOR) {
      int pointers = 0;
      long sectionBytes = 0;
      int total = fieldReps == null ? 0 : fieldReps.length;
      for (int i = 0; i < total; i++) {
        boolean isRef;
        if (semanticReps != null && i < semanticReps.length && semanticReps[i] != null) {
          String s = semanticReps[i];
          isRef = "lifted".equals(s) || "unlifted".equals(s) || "boxed".equals(s);
        } else {
          isRef = fieldReps[i] == Abi.REP_REF;
        }
        if (isRef) {
          pointers++;
          continue;
        }
        int bytes = HeapClosureOps.fieldBytes(fieldReps[i]);
        if (bytes < 0) {
          bytes = 8;
        }
        int align = Math.min(8, bytes);
        sectionBytes = ((sectionBytes + align - 1) / align) * align + bytes;
      }
      long payloadWords = (long) pointers + (sectionBytes + 8 - 1) / 8;
      int sizeWords = 1 + (int) Math.max(1, payloadWords);
      return 8L * sizeWords;
    }
    return 16L + 8L * ((long) Math.max(0, wordArgs) + (long) Math.max(0, refArgs));
  }

  /**
   * A block descriptor. The formal arity defaults to {@code wordArgs + refArgs}
   * (the lanes sum); test-only. Production FUNCTION descriptors from codegen
   * must use {@link #blockWithFormal} (ADR 0018 §8, R-6).
   */
  public static Info block(Code code, int label, int kind, String name, int wordArgs, int refArgs, int wordSlots, int refSlots) {
    return new Info(code, label, kind, name, wordArgs, refArgs, wordSlots, refSlots, 0, new byte[0]);
  }

  /**
   * A block descriptor with an explicit formal arity (ADR 0018 §1). S1 codegen
   * uses this overload for every FUNCTION {@link Info}; the lanes-sum default
   * is test-only.
   */
  public static Info blockWithFormal(
      Code code, int label, int kind, String name, int wordArgs, int refArgs, int formalArity, int wordSlots, int refSlots) {
    return new Info(code, label, kind, name, wordArgs, refArgs, formalArity, wordSlots, refSlots, 0, new byte[0]);
  }

  /**
   * A FUNCTION block descriptor carrying the codegen-recorded
   * static/dynamic origin ({@link #FUN_ORIGIN_STATIC} for a top-level
   * bind, {@link #FUN_ORIGIN_DYNAMIC} for a local closure site). The
   * packed-info decoder reaches this factory from the FUNCTION flags
   * lane; every other construction path keeps {@link #FUN_ORIGIN_UNKNOWN}.
   *
   * @throws IllegalArgumentException on an origin
   *     outside {@code [FUN_ORIGIN_UNKNOWN..FUN_ORIGIN_DYNAMIC]}
   */
  static Info functionBlock(
      Code code, int label, String name, int wordArgs, int refArgs, int formalArity, int wordSlots, int refSlots, int funOrigin) {
    if (funOrigin < FUN_ORIGIN_UNKNOWN || funOrigin > FUN_ORIGIN_DYNAMIC) {
      throw new IllegalArgumentException("functionBlock: unknown funOrigin " + funOrigin + " on " + name);
    }
    return new Info(
        code, label, Abi.FUNCTION, name, wordArgs, refArgs, formalArity, wordSlots, refSlots, 0,
        new byte[0], null, false, deriveLexicalCostCenterId(Abi.FUNCTION, name), null,
        BOX_PRIM_NONE, funOrigin);
  }

  /** A constructor descriptor. */
  public static Info constructor(String name, int tag, byte[] fieldReps) {
    return new Info(null, 0, Abi.CONSTRUCTOR, name, 0, 0, 0, 0, tag, fieldReps);
  }

  /**
   * A constructor descriptor with additive per-field semantic tags parallel
   * to {@code laneReps} (same length; both defensively copied). Lane
   * geometry is unchanged; the tags only refine closure-vs-payload meaning.
   */
  public static Info constructor(String name, int tag, byte[] laneReps, String[] semanticReps) {
    return new Info(null, 0, Abi.CONSTRUCTOR, name, 0, 0, 0, 0, 0, tag, laneReps, semanticReps);
  }

  /** A thunk entry descriptor (Goal 0006). */
  public static Info thunk(Code code, int label, String name) {
    return new Info(code, label, Abi.THUNK, name, 0, 0, 0, 0, 0, new byte[0]);
  }

  /**
   * A thunk-block descriptor with compiler-authoritative capture counts
   * and the per-site full-width word proof (Goal 0024 THUNK/PAP seam).
   * Kind is {@link Abi#THUNK}, tag 0, empty field representations; the
   * formal arity defaults to the lanes sum ({@code wordArgs + refArgs},
   * same rule as {@link #block}). The counts are the compiler's exact
   * capture counts for this site: observation gates validate snapshot
   * lengths against them and consult {@code captureWordsFullWidth}
   * before admitting word lanes.
   */
  public static Info thunkBlock(
      Code code,
      int label,
      String name,
      int wordArgs,
      int refArgs,
      int wordSlots,
      int refSlots,
      boolean captureWordsFullWidth) {
    return new Info(
        code,
        label,
        Abi.THUNK,
        name,
        wordArgs,
        refArgs,
        wordArgs + refArgs,
        wordSlots,
        refSlots,
        0,
        new byte[0],
        null,
        captureWordsFullWidth,
        null,
        BOX_PRIM_NONE);
  }

  /**
   * Wave 41-02: a scalar-thunk entry descriptor for {@link Thunk.PrimResult}
   * (PRD {@code iso-w41-02}). Identical to {@link #thunk} plus the attached
   * scalar-result lane ({@code resultConInfo}, {@code primBoxKind}).
   *
   * <p>See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   * in {@link Thunk}.
   */
  public static Info primThunk(
      Code code, int label, String name, Info resultConInfo, byte primBoxKind) {
    return thunk(code, label, name).withPrimResult(resultConInfo, primBoxKind);
  }

  /**
   * Wave 33E packed descriptor-table fill: decodes one codegen {@code
   * <init>} chunk into {@code dst} starting at {@code base}, in a tight
   * loop with no splits, no boxing, and no per-entry allocation beyond the
   * descriptors themselves.
   *
   * <p>Two modes, selected by {@code code}:
   *
   * <ul>
   *   <li>Block mode ({@code code != null}): {@code packed} holds one
   *       {@code label,kind,wordArgs,refArgs,formalArity,wordSlots,refSlots,flags;}
   *       entry per descriptor (all values non-negative ASCII decimal), and
   *       {@code names} holds the entry names joined with {@code '\0'}
   *       (with a trailing separator). THUNK entries decode through {@link
   *       #thunkBlock} ({@code flags != 0} is the full-width capture
   *       proof), FUNCTION entries through {@link #blockWithFormal}
   *       (flags 1/2 decode to a recorded static/dynamic origin via
   *       {@link #functionBlock}; flag 0 stays UNKNOWN), every
   *       other kind through {@link #block}.</li>
   *   <li>PAP-descriptor mode ({@code code == null}): {@code packed} is
   *       ignored and each {@code '\0'}-separated name in {@code names}
   *       decodes through {@link Pap#descriptor}. Generated {@code <init>}
   *       code stays on the single allowlisted {@code Info} owner; the
   *       {@code Pap} reference lives here, inside the RTS.</li>
   * </ul>
   *
   * <p>Codegen keeps every {@code packed} and {@code names} chunk at or
   * under 16,000 chars per {@code ldc}, well under the 65,535-byte JVM
   * {@code CONSTANT_Utf8} limit even at maximum UTF-8 expansion.
   */
  public static void initPackedInfos(Code code, Info[] dst, String packed, String names, int base) {
    int count = 0;
    for (int i = 0, n = names.length(); i < n; i++) {
      if (names.charAt(i) == '\0') {
        count++;
      }
    }
    if (count == 0) {
      return;
    }
    if (base < 0 || base + count > dst.length) {
      throw new IllegalArgumentException(
          "initPackedInfos range [" + base + ", " + (base + count) + ") over dst length " + dst.length);
    }
    if (code == null) {
      int s = 0;
      for (int k = 0; k < count; k++) {
        int e = names.indexOf('\0', s);
        dst[base + k] = Pap.descriptor(names.substring(s, e));
        s = e + 1;
      }
      return;
    }
    int p = 0;
    int s = 0;
    int plen = packed.length();
    for (int k = 0; k < count; k++) {
      int label = 0;
      int kind = 0;
      int wordArgs = 0;
      int refArgs = 0;
      int formalArity = 0;
      int wordSlots = 0;
      int refSlots = 0;
      int flags = 0;
      for (int f = 0; f < 8; f++) {
        int acc = 0;
        while (true) {
          if (p >= plen) {
            throw new IllegalArgumentException("initPackedInfos truncated at entry " + k);
          }
          char c = packed.charAt(p++);
          if (c == ',' || c == ';') {
            break;
          }
          acc = acc * 10 + (c - '0');
        }
        if (f == 0) {
          label = acc;
        } else if (f == 1) {
          kind = acc;
        } else if (f == 2) {
          wordArgs = acc;
        } else if (f == 3) {
          refArgs = acc;
        } else if (f == 4) {
          formalArity = acc;
        } else if (f == 5) {
          wordSlots = acc;
        } else if (f == 6) {
          refSlots = acc;
        } else {
          flags = acc;
        }
      }
      int e = names.indexOf('\0', s);
      String name = names.substring(s, e);
      s = e + 1;
      Info info;
      if (kind == Abi.THUNK) {
        info = thunkBlock(code, label, name, wordArgs, refArgs, wordSlots, refSlots, flags != 0);
      } else if (kind == Abi.FUNCTION) {
        info = functionBlock(code, label, name, wordArgs, refArgs, formalArity, wordSlots, refSlots, flags);
      } else {
        info = block(code, label, kind, name, wordArgs, refArgs, wordSlots, refSlots);
      }
      dst[base + k] = info;
    }
  }

  /**
   * Runtime re-enter descriptor for RC-2 option A (W0.7). Install into
   * {@link Fiber#next} before {@link Fiber#park}.
   */
  public static Info reEnter() {
    return ReEnter.frame();
  }

  /**
   * Copy this descriptor with an explicit {@code H_mstg}-derived lexical
   * cost-center ID (Slice 3). Pass {@code 0L} for synthetic descriptors;
   * named function/thunk descriptors normally use the derived ID already
   * present. Returns {@code this} when the ID is unchanged.
   *
   * <p>S7: strictly for descriptor <em>construction</em>, before the
   * descriptor is published. The copy preserves every field faithfully —
   * geometry, code, tags, field representations, and all link-time
   * attachments ({@code heapInfo}, {@code cachedFunctionPap}, {@code
   * directEntry}, unboxed entries, static caches) — so identity-sensitive
   * caches (PIC / ApplyBootstrap, which key on {@code ==} descriptors)
   * never observe a divergent twin. Synthetic singleton frames are
   * refused outright ({@code unwindKind != UNWIND_NORMAL}, plus an
   * explicit {@code ThunkUpdate.frame()} check): re-IDing a shared frame
   * would fork the singleton every consumer compares by identity.
   */
  public Info withLexicalCostCenterId(long id) {
    if (id == this.lexicalCostCenterId) {
      return this;
    }
    if (this == ThunkUpdate.frame() || unwindKind != UNWIND_NORMAL) {
      throw new IllegalStateException(
          "withLexicalCostCenterId is construction-time only: refusing "
              + "singleton/special frame "
              + name);
    }
    Info copy =
        new Info(
            code,
            label,
            kind,
            name,
            wordArgs,
            refArgs,
            formalArity,
            wordSlots,
            refSlots,
            tag,
            fieldReps,
            semanticReps,
            captureWordsFullWidth,
            id,
            resultConInfo,
            primBoxKind,
            funOrigin);
    copy.heapInfo = this.heapInfo;
    copy.heapInfoSupplier = this.heapInfoSupplier;
    copy.cachedFunctionPap = this.cachedFunctionPap;
    copy.cachedPapDescriptor = this.cachedPapDescriptor;
    copy.boxedStaticCache = this.boxedStaticCache;
    copy.directEntry = this.directEntry;
    copy.directEntryResolved = this.directEntryResolved;
    copy.slowDirectEligible = this.slowDirectEligible;
    copy.unboxedEntry = this.unboxedEntry;
    copy.unboxedEntryType = this.unboxedEntryType;
    return copy;
  }

  /**
   * B3 (perf-con-info-b3) link-time validation prefix of {@link
   * #withPrimResult}: every fail-closed refusal (non-THUNK kind,
   * singleton/special frame, missing or non-constructor result lane,
   * unknown box kind) lives here so the hot copy entry stays small.
   * Behavior is identical to the old inline prefix, arm for arm.
   */
  private void checkPrimResultArgs(Info resultConInfo, byte primBoxKind) {
    if (kind != Abi.THUNK) {
      throw new IllegalStateException(
          "withPrimResult is THUNK-only: refusing kind " + kind + " on " + name);
    }
    if (this == ThunkUpdate.frame() || unwindKind != UNWIND_NORMAL) {
      throw new IllegalStateException(
          "withPrimResult is construction-time only: refusing singleton/special frame " + name);
    }
    if (resultConInfo == null) {
      throw new NullPointerException("withPrimResult requires a resultConInfo on " + name);
    }
    if (resultConInfo.kind != Abi.CONSTRUCTOR) {
      throw new IllegalArgumentException(
          "withPrimResult resultConInfo must be a constructor, got kind "
              + resultConInfo.kind
              + " on "
              + name);
    }
    switch (primBoxKind) {
      case BOX_CON_W1, BOX_INT_CACHE, BOX_CHAR_CACHE, BOX_WORD, BOX_DOUBLE, BOX_FLOAT -> {}
      default -> throw new IllegalArgumentException(
          "withPrimResult unknown primBoxKind " + primBoxKind + " on " + name);
    }
  }

  /**
   * Wave 41-02: copy this THUNK descriptor with the scalar-result lane
   * attached ({@code resultConInfo}, {@code primBoxKind}) for {@link
   * Thunk.PrimResult} (PRD {@code iso-w41-02}). Strictly for descriptor
   * <em>construction</em>, before the descriptor is published: the copy
   * preserves every field faithfully (same discipline as {@link
   * #withLexicalCostCenterId}), so identity-sensitive caches never observe
   * a divergent twin. The lane lives strictly on the shared static
   * descriptor: 0 bytes per heap {@link Thunk.PrimResult} instance.
   *
   * <p>Refuses non-THUNK descriptors (only scalar-thunk entries carry a
   * result lane), a null or non-constructor {@code resultConInfo}, and an
   * unknown {@code primBoxKind}: a misclassified descriptor fails here at
   * link time, never as a silent misbox at force time.
   *
   * <p>See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   * in {@link Thunk}.
   */
  public Info withPrimResult(Info resultConInfo, byte primBoxKind) {
    // B3 (perf-con-info-b3): the link-time validation prefix lives in
    // checkPrimResultArgs so this hot descriptor-copy entry stays well
    // under FreqInlineSize (325 B) with headroom for future lanes.
    checkPrimResultArgs(resultConInfo, primBoxKind);
    Info copy =
        new Info(
            code,
            label,
            kind,
            name,
            wordArgs,
            refArgs,
            formalArity,
            wordSlots,
            refSlots,
            tag,
            fieldReps,
            semanticReps,
            captureWordsFullWidth,
            lexicalCostCenterId,
            resultConInfo,
            primBoxKind,
            funOrigin);
    copy.heapInfo = this.heapInfo;
    copy.heapInfoSupplier = this.heapInfoSupplier;
    copy.cachedFunctionPap = this.cachedFunctionPap;
    copy.cachedPapDescriptor = this.cachedPapDescriptor;
    copy.boxedStaticCache = this.boxedStaticCache;
    copy.directEntry = this.directEntry;
    copy.directEntryResolved = this.directEntryResolved;
    copy.slowDirectEligible = this.slowDirectEligible;
    copy.unboxedEntry = this.unboxedEntry;
    copy.unboxedEntryType = this.unboxedEntryType;
    return copy;
  }

  /**
   * Wave 41-02: box {@code bits} through this descriptor's scalar-result
   * lane for polymorphic {@link Thunk.PrimResult} readers (PRD {@code
   * iso-w41-02}). {@code BOX_INT_CACHE}/{@code BOX_CHAR_CACHE} hit the
   * {@code INTLIKE}/{@code CHARLIKE} per-descriptor static caches (0 B for
   * cached payloads); every other lane mints one fresh {@link Con.W1} per
   * call without caching any reference on the thunk.
   *
   * <p>Refuses fail-closed (no sentinel bits: every {@code long} is a valid
   * scalar) when no lane is attached.
   *
   * <p>See Note [PrimResult 32-Byte Unboxed Scalar Thunk & JMM Ordering]
   * in {@link Thunk}.
   */
  public Con boxPrim(long bits) {
    Info r = resultConInfo;
    if (r == null) {
      throw new IllegalStateException("Info.boxPrim without resultConInfo on " + name);
    }
    switch (primBoxKind) {
      case BOX_INT_CACHE:
        return Con.boxInt(r, bits);
      case BOX_CHAR_CACHE:
        return Con.boxChar(r, bits);
      case BOX_CON_W1:
      case BOX_WORD:
      case BOX_DOUBLE:
      case BOX_FLOAT:
        return new Con.W1(r, bits);
      default:
        throw new IllegalStateException(
            "Info.boxPrim unknown primBoxKind " + primBoxKind + " on " + name);
    }
  }

  public int fieldCount() {
    return fieldReps.length;
  }

  public byte fieldRep(int i) {
    return fieldReps[i];
  }

  /** Whether additive per-field semantic tags are available (never for legacy descriptors). */
  public boolean hasSemanticFieldReps() {
    return semanticReps != null;
  }

  /**
   * The semantic tag of field {@code i}.
   *
   * @throws IllegalStateException when semantic tags are unavailable
   */
  public String fieldSemanticRep(int i) {
    if (semanticReps == null) {
      throw new IllegalStateException("Info has no semantic field tags");
    }
    return semanticReps[i];
  }

  /**
   * Whether field {@code i} is a GC-managed Haskell closure reference: true
   * for exactly {@code lifted}, {@code unlifted}, {@code boxed}; false for
   * {@code addr} and numerics. Size accounting only; never consulted by
   * reachability.
   *
   * @throws IllegalStateException when semantic tags are unavailable
   */
  public boolean fieldIsClosure(int i) {
    String rep = fieldSemanticRep(i);
    return "lifted".equals(rep) || "unlifted".equals(rep) || "boxed".equals(rep);
  }

  /**
   * True when this descriptor is a code-free {@link Abi#PAP} site metadata
   * leaf carrying no {@code Code}, cached function PAP, or heap-info
   * attachment (used by {@link WeakTrace} R3-R3 validation of hoisted
   * {@code papDescriptors}).
   */
  boolean isCodeFreePapDescriptor() {
    return kind == Abi.PAP
        && code == null
        && cachedFunctionPap == null
        && cachedPapDescriptor == null
        && heapInfo == null
        && heapInfoSupplier == null
        && directEntry == null
        && !directEntryResolved
        && unboxedEntry == null
        && unboxedEntryType == null
        && boxedStaticCache == null
        && resultConInfo == null
        && primBoxKind == BOX_PRIM_NONE;
  }

  /**
   * Attach an explicit bound scalar {@code b<label>$direct} handle on a
   * {@link Abi#FUNCTION} descriptor (W12-0/W12-4).
   */
  public void attachDirectEntry(java.lang.invoke.MethodHandle mh) {
    if (mh == null) {
      throw new NullPointerException("Info.attachDirectEntry null");
    }
    this.directEntry = mh;
    this.directEntryResolved = true;
  }

  /**
   * Wave 34AJ: whether a saturated scalar apply may enter this entry's
   * compiled {@code $direct} body outside the fast configuration. True only
   * for entries the {@link Linker} recorded as a lazy import proxy's
   * resolution target; ordinary entries always answer false and keep the
   * legacy slow register path.
   */
  boolean slowDirectEligible() {
    return slowDirectEligible;
  }

  /**
   * Wave 34AJ: record this entry as a materialized lazy import target,
   * enabling the slow-mode direct speculation in {@link
   * ghcjvm.rts.Apply#directGuard}. Write-once ({@code false -> true});
   * concurrent recordings store the same value.
   */
  void markSlowDirectEligible() {
    slowDirectEligible = true;
  }

  /**
   * Return the bound scalar {@code (Fiber, long * wordArgs, Object * refArgs)int}
   * {@code b<label>$direct} {@link java.lang.invoke.MethodHandle} for this
   * {@link Abi#FUNCTION} descriptor, lazily resolving it on {@link #code} when
   * present, or {@code null} when this block has no public {@code $direct}
   * entrypoint.
   */
  public java.lang.invoke.MethodHandle directEntry() {
    java.lang.invoke.MethodHandle h = this.directEntry;
    if (h != null || this.directEntryResolved) {
      return h;
    }
    if (kind != Abi.FUNCTION || code == null || wordArgs < 0 || refArgs < 0) {
      this.directEntryResolved = true;
      return null;
    }
    synchronized (this) {
      h = this.directEntry;
      if (h != null || this.directEntryResolved) {
        return h;
      }
      Class<?>[] ptypes = new Class<?>[1 + wordArgs + refArgs];
      ptypes[0] = Fiber.class;
      for (int i = 0; i < wordArgs; i++) {
        ptypes[1 + i] = long.class;
      }
      for (int i = 0; i < refArgs; i++) {
        ptypes[1 + wordArgs + i] = Object.class;
      }
      java.lang.invoke.MethodHandle bound = null;
      try {
        bound =
            java.lang.invoke.MethodHandles.publicLookup()
                .findVirtual(
                    code.getClass(),
                    "b" + label + "$direct",
                    java.lang.invoke.MethodType.methodType(int.class, ptypes))
                .bindTo(code);
      } catch (ReflectiveOperationException | RuntimeException | LinkageError ignored) {
        bound = null;
      }
      this.directEntry = bound;
      this.directEntryResolved = true;
      return bound;
    }
  }

  /**
   * W23: bound {@code $unboxed} worker handle for one exact call-site type,
   * or {@code null} when this block has no public {@code $unboxed} entry of
   * that type. Mirrors {@link #directEntry}: lazy resolution on {@link
   * #code} through {@code publicLookup} (the worker is {@code public},
   * like {@code $direct}). The single-slot cache keys on the requested
   * type: a descriptor exposes at most one {@code $unboxed} shape (the
   * carrier return is fixed), so re-resolution only happens when a second
   * shape is probed (link-time fallback probing for cross-module callers).
   */
  public synchronized java.lang.invoke.MethodHandle unboxedEntry(
      java.lang.invoke.MethodType type) {
    if (type == null || kind != Abi.FUNCTION || code == null) {
      return null;
    }
    if (type.equals(unboxedEntryType)) {
      return unboxedEntry;
    }
    java.lang.invoke.MethodType checked = type;
    Class<?> rt = checked.returnType();
    if (rt == null || !UnboxedRet.class.isAssignableFrom(rt) || rt == UnboxedRet.class) {
      return null;
    }
    java.lang.invoke.MethodHandle bound = null;
    try {
      bound =
          java.lang.invoke.MethodHandles.publicLookup()
              .findVirtual(code.getClass(), "b" + label + "$unboxed", checked)
              .bindTo(code);
    } catch (ReflectiveOperationException | RuntimeException | LinkageError ignored) {
      bound = null;
    }
    this.unboxedEntryType = checked;
    this.unboxedEntry = bound;
    return bound;
  }

  /**
   * Note [Direct-Entry Trampoline Shape]: every {@code invokeDirect*} bridge
   * below is a two-hop enter — a statically bound hop into this final class
   * plus one virtual hop into {@code Code.runDirect*} across all generated
   * {@code Code} subclasses. The JFR hot-method harvest names {@code
   * invokeDirectR3} among the top frames, but the audit keeps the virtual
   * shape deliberately: each generated override is a label {@code
   * tableswitch} into its own scalar {@code b<N>$direct} body, so
   * monomorphic call sites already inline through the virtual, while a
   * generic {@code MethodHandle.invoke} on the cached bound {@link
   * #directEntry} handle cannot beat the guarded virtual (non-constant
   * handles get no call-site PIC). The bounded-nesting grant at every
   * {@code tryDirect*} caller keeps each hop a bounded accelerator
   * (INV-STACK-001/004/005), and the single-pass counts plus the
   * bound-entry PIC targets keep pressure off the megamorphic hop for hot
   * callees without touching the bridge contract.
   * See Note [Saturated Direct-Entry Single-Pass Counts] in {@link Apply}.
   *
   * <p>W12-0/W12-4 cross-module scalar entry trampolines delegating to
   * {@link Code#runDirect0}..
   */
  public int invokeDirect0(Fiber f) {
    return code.runDirect0(label, f);
  }

  public int invokeDirectW1(Fiber f, long w0) {
    return code.runDirectW1(label, f, w0);
  }

  public int invokeDirectW2(Fiber f, long w0, long w1) {
    return code.runDirectW2(label, f, w0, w1);
  }

  public int invokeDirectW3(Fiber f, long w0, long w1, long w2) {
    return code.runDirectW3(label, f, w0, w1, w2);
  }

  public int invokeDirectR1(Fiber f, Object r0) {
    return code.runDirectR1(label, f, r0);
  }

  public int invokeDirectR2(Fiber f, Object r0, Object r1) {
    return code.runDirectR2(label, f, r0, r1);
  }

  public int invokeDirectR3(Fiber f, Object r0, Object r1, Object r2) {
    return code.runDirectR3(label, f, r0, r1, r2);
  }

  public int invokeDirectW1R1(Fiber f, long w0, Object r0) {
    return code.runDirectW1R1(label, f, w0, r0);
  }

  public int invokeDirectW2R1(Fiber f, long w0, long w1, Object r0) {
    return code.runDirectW2R1(label, f, w0, w1, r0);
  }

  public int invokeDirectW1R2(Fiber f, long w0, Object r0, Object r1) {
    return code.runDirectW1R2(label, f, w0, r0, r1);
  }

  /** W13-3 2-lane {@code (Addr#, Int#)} entry delegating to {@link Code#runDirectAddrW1}. */
  public int invokeDirectAddrW1(Fiber f, Object addrOwner, long addrOffset, long w0) {
    return code.runDirectAddrW1(label, f, addrOwner, addrOffset, w0);
  }

  /** W13-3 2-lane {@code (Addr#, Addr#, Int#)} entry delegating to {@link Code#runDirectAddr2W1}. */
  public int invokeDirectAddr2W1(
      Fiber f, Object aOwner, long aOff, Object bOwner, long bOff, long w0) {
    return code.runDirectAddr2W1(label, f, aOwner, aOff, bOwner, bOff, w0);
  }

  /** W13-3 2-lane single-{@code Addr#} entry delegating to {@link Code#runDirectAddr}. */
  public int invokeDirectAddr(Fiber f, Object addrOwner, long addrOffset) {
    return code.runDirectAddr(label, f, addrOwner, addrOffset);
  }

  /** W13-3 2-lane double-{@code Addr#} entry delegating to {@link Code#runDirectAddr2}. */
  public int invokeDirectAddr2(Fiber f, Object aOwner, long aOff, Object bOwner, long bOff) {
    return code.runDirectAddr2(label, f, aOwner, aOff, bOwner, bOff);
  }

  /**
   * W14-3: Loader-safe read of {@link RtsSwitchPoints#isNoPrompts()} for
   * generated shadow-frame guards. {@code RtsSwitchPoints} is outside {@link
   * ghcjvm.rts.Loader#RTS_ALLOWLIST}, so generated bytecode routes through
   * this allowlisted entry instead of naming the switchpoint class.
   */
  public static boolean isNoPrompts() {
    return RtsSwitchPoints.isNoPrompts();
  }

  /**
   * Wave 19 Track 4: Loader-safe read of {@link
   * RtsSwitchPoints#isSingleFiberUnbounded()} for generated fuel/alloc
   * guards. Same allowlist routing as {@link #isNoPrompts}: generated
   * {@code $direct} backedges gate the fuel-decrement skip on this entry.
   * While valid the loop still terminates promptly on interrupt: every
   * interrupt path invalidates the guard <em>before</em> delivering, so
   * the next backedge takes the legacy fuel/yield lane.
   */
  public static boolean isSingleFiberUnbounded() {
    return RtsSwitchPoints.isSingleFiberUnbounded();
  }

  @Override
  public String toString() {
    return name;
  }
}
