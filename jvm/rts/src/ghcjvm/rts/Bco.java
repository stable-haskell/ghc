// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A bytecode object (BCO) carrier for the REAL first BCO dialect (Goal 0028
 * slice {@code 0028-bco-dialect}). PARTIAL DIALECT: this class admits exactly
 * one two-op program and refuses everything else; no general-BCO claim
 * follows from it.
 *
 * <p>Pinned native sources (source root {@code
 * /nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source}, read-only):
 * {@code rts-headers/include/rts/Bytecodes.h:36} ({@code bci_PUSH_G 11})
 * and {@code :82} ({@code bci_ENTER 58}); {@code rts/Interpreter.c:97-118}
 * ({@code BCO_NEXT} 16-bit instruction fetch), {@code :1466-72} (register
 * setup: {@code instrs} as {@code StgWord16*}, no count prefix — size comes
 * from the array), {@code :1509-14} (dispatch), {@code :1803-42}
 * ({@code bci_PUSH_G}: push {@code ptrs[o1]}), {@code :2514-24}
 * ({@code bci_ENTER}: evaluate the pushed closure); {@code
 * rts/PrimOps.cmm:2156-77} ({@code stg_newBCOzh}: alias {@code instrs}/
 * {@code literals}/{@code ptrs}, copy the bitmap words into the BCO;
 * {@code stg_mkApUpd0zh}: wrap a zero-arity BCO in an updatable AP thunk).
 *
 * <p>EXACT first dialect: native {@code Word16 [11,0,58]} ({@code PUSH_G 0;
 * ENTER}) as instruction LE bytes {@code 0b 00 00 00 3a 00} with NO
 * instruction-count prefix; empty literals; {@code ptrs} an {@link HsArray}
 * holding exactly one non-null closure; arity 0; a COPIED bitmap
 * {@code Word64[0]} (stack slots, NOT a ptr-table bitmap).
 *
 * <p>Alias contract (per native {@code stg_newBCOzh}): the constructor keeps
 * the original {@code instrs}/{@code literals}/{@code ptrs} aliases (no
 * defensive reshape that would break aliasing) and COPIES the bitmap into a
 * private {@code long[]}. The {@link #instrs()}, {@link #literals()} and
 * {@link #ptrs()} accessors return the live aliases (integrator-owned
 * state-aware tracing must see the same objects); {@link #bitmap()} returns
 * a fresh copy on every call so the copied bitmap can never be mutated back.
 *
 * <p>Because the aliased arrays stay mutable after construction ({@link
 * HsArray#shrink}, {@link ByteArray} writes), every entry point rechecks the
 * live shapes via {@link #recheck()} and refuses loudly on drift. State
 * PARTIAL DIALECT everywhere: any claim beyond the two-op program is out of
 * scope for this carrier.
 *
 * <p>Thread safety (INV-RTS-004): the carrier reference itself is safely
 * published through final fields; the copied bitmap is never aliased out
 * (cloned at construction, fresh copy per {@link #bitmap()}), so readers
 * observe either the single {@code Word64[0]} word or a naming refusal,
 * never a torn update. The aliased instruction/literal/pointer arrays stay
 * mutable by GHC aliasing semantics; concurrent mutation fails closed at
 * the next live-shape recheck rather than tearing.
 */
public final class Bco {
  // Note [B3 BCO Bound Hot-Path Budget]
  //
  // Every hot BCO/bound-task entry in Bco (dialectRefusal, recheck,
  // select0), BcoOps (newBCO, mkApUpd0, Ap0.run), BoundTask
  // (BoundTaskLane.link/cancel/afterWake, the transfer and slot entries),
  // BoundTaskEligibility (boundTaskVerdict, helperVerdict, search),
  // BoundTaskHelper (Session.acquire/bind/release, NativeOutcome.capture/
  // publishTo, Budget.tryCharge), BoundTaskPark (classify), BoundThread
  // (runBound), and the Blocker default (no-op) stays at most 325 bytes of
  // bytecode (-XX:FreqInlineSize=325), verified from real compiled .class
  // bytes by PerfRtsBcoBoundB3Check. All refusal message construction,
  // diagnostic rendering, and failure detail lives out of line in private
  // cold builders (the refuse* family here, the refuse* family in BcoOps,
  // the cold timeout/rethrow arms in BoundThread), so hot entries pay zero
  // invokedynamic string concatenation on any path; messages stay
  // byte-identical. Growth in a hot method is fixed by outlining its
  // slow/exception arms, never by growing the hot method. All 100%
  // general-purpose: no benchmark, module, symbol, or constant
  // special-casing, no new flags; exact shape gates, alias/copy contracts,
  // JMM ordering (INV-RTS-004), and bound-thread FFI semantics
  // (INV-FFI-002) unchanged.
  /** Pinned {@code bci_PUSH_G} (Bytecodes.h:36). */
  public static final int OP_PUSH_G = 11;
  /** Pinned {@code bci_ENTER} (Bytecodes.h:82). */
  public static final int OP_ENTER = 58;

  /** Instruction length in bytes ({@code Word16 [11,0,58]}, no count prefix). */
  public static final int DIALECT_INSTR_BYTES = 6;
  /** Empty literals. */
  public static final int DIALECT_LIT_BYTES = 0;
  /** Exactly one ptr-table entry. */
  public static final int DIALECT_PTR_COUNT = 1;
  /** Zero arity (the only arity {@code mkApUpd0#} wraps). */
  public static final long DIALECT_ARITY = 0L;
  /** One copied bitmap word (stack slots). */
  public static final int DIALECT_BITMAP_WORDS = 1;
  /** The copied bitmap value: {@code Word64[0]}. */
  public static final long DIALECT_BITMAP_WORD = 0L;
  /** Bitmap {@code ByteArray#} length in bytes at {@code newBCO#}. */
  public static final int DIALECT_BITMAP_BYTES = 8;
  /** The six instruction bytes {@code 0b 00 00 00 3a 00}. */
  private static final byte[] DIALECT_INSTR_BYTE = new byte[] {11, 0, 0, 0, 58, 0};

  private final ByteArray instrs;
  private final ByteArray literals;
  private final HsArray ptrs;
  private final long arity;
  /** COPIED bitmap words (never the caller's array, never aliased out). */
  private final long[] bitmap;

  /**
   * Build a dialect BCO over the given (aliased) arrays and the given bitmap
   * words (copied).
   *
   * @throws IllegalArgumentException when any shape falls outside the
   *     two-op partial dialect; the message names the offending shape
   */
  public Bco(ByteArray instrs, ByteArray literals, HsArray ptrs, long arity, long[] bitmap) {
    String refusal = dialectRefusal(instrs, literals, ptrs, arity, bitmap);
    if (refusal != null) {
      throw new IllegalArgumentException(refusal);
    }
    this.instrs = instrs;
    this.literals = literals;
    this.ptrs = ptrs;
    this.arity = arity;
    this.bitmap = bitmap.clone();
  }

  /**
   * The dialect gate: {@code null} when the shapes are exactly the two-op
   * program, otherwise a naming refusal message. Reads the LIVE array state,
   * so it doubles as the drift recheck behind {@link #recheck()}.
   */
  public static String dialectRefusal(
      ByteArray instrs, ByteArray literals, HsArray ptrs, long arity, long[] bitmap) {
    if (instrs == null) {
      return refuseNullInstrs();
    }
    if (instrs.length() != DIALECT_INSTR_BYTES) {
      return refuseInstrsLength(instrs.length());
    }
    // The aliased array may shrink between the length check and the reads;
    // that race fails closed with the naming length refusal, never a raw
    // IndexOutOfBoundsException.
    try {
      for (int i = 0; i < DIALECT_INSTR_BYTES; i++) {
        int want = DIALECT_INSTR_BYTE[i] & 0xff;
        int got = instrs.readInt8(i) & 0xff;
        if (got != want) {
          return refuseInstrByte(i, got);
        }
      }
    } catch (IndexOutOfBoundsException shrunk) {
      return refuseInstrsLength(instrs.length());
    }
    if (literals == null) {
      return refuseNullLiterals();
    }
    if (literals.length() != DIALECT_LIT_BYTES) {
      return refuseLiteralsLength(literals.length());
    }
    if (ptrs == null) {
      return refuseNullPtrs();
    }
    if (ptrs.length() != DIALECT_PTR_COUNT) {
      return refusePtrsLength(ptrs.length());
    }
    // Same aliasing race as above: a shrink between the length check and
    // the read fails closed with the naming length refusal.
    final Object ptr0;
    try {
      ptr0 = ptrs.read(0);
    } catch (IndexOutOfBoundsException shrunk) {
      return refusePtrsLength(ptrs.length());
    }
    if (ptr0 == null) {
      return refuseNullPtr0();
    }
    if (arity < 0) {
      return refuseNegativeArity(arity);
    }
    if (arity != DIALECT_ARITY) {
      return refuseArity(arity);
    }
    if (bitmap == null) {
      return refuseNullBitmap();
    }
    if (bitmap.length != DIALECT_BITMAP_WORDS) {
      return refuseBitmapLength(bitmap.length);
    }
    if (bitmap[0] != DIALECT_BITMAP_WORD) {
      return refuseBitmapWord(bitmap[0]);
    }
    return null;
  }

  /**
   * B3 cold refusal builders (See Note [B3 BCO Bound Hot-Path Budget]): every
   * naming diagnostic lives out of line so the hot {@link #dialectRefusal}
   * gate pays zero invokedynamic string concatenation. Messages verbatim.
   */
  private static String refuseNullInstrs() {
    return "bco partial dialect: instrs is null (need the 6 instruction bytes 0b0000003a00)";
  }

  private static String refuseInstrsLength(int length) {
    return "bco partial dialect: instrs length " + length
        + " (need exactly the 6 instruction bytes 0b0000003a00, no count prefix)";
  }

  private static String refuseInstrByte(int index, int got) {
    return "bco partial dialect: instrs byte " + index + " is " + got
        + " (need Word16 [11,0,58] = PUSH_G 0; ENTER)";
  }

  private static String refuseNullLiterals() {
    return "bco partial dialect: literals is null (need empty literals)";
  }

  private static String refuseLiteralsLength(int length) {
    return "bco partial dialect: literals length " + length + " (need empty literals)";
  }

  private static String refuseNullPtrs() {
    return "bco partial dialect: ptrs is null (need one ptr-table entry)";
  }

  private static String refusePtrsLength(int length) {
    return "bco partial dialect: ptrs length " + length + " (need exactly one ptr-table entry)";
  }

  private static String refuseNullPtr0() {
    return "bco partial dialect: ptrs[0] is null (PUSH_G 0 must push a closure)";
  }

  private static String refuseArity(long arity) {
    return "bco partial dialect: arity " + arity + " (need arity 0)";
  }

  private static String refuseNegativeArity(long arity) {
    // Assembled with String.concat (plain invokes, zero StringConcatFactory
    // sites) so the class-wide cold-builder concat budget stays exactly 7
    // (see PerfRtsBcoBoundB3Check); the hot dialectRefusal gate stays
    // concat-free as the B3 budget requires.
    return "bco partial dialect: negative arity ".concat(Long.toString(arity)).concat(
        " (need arity 0; ghci/bytecode/TH must not synthesize a negative BCO arity)");
  }

  private static String refuseNullBitmap() {
    return "bco partial dialect: bitmap is null (need copied Word64[0])";
  }

  private static String refuseBitmapLength(int words) {
    return "bco partial dialect: bitmap has " + words + " words (need copied Word64[0])";
  }

  private static String refuseBitmapWord(long word) {
    return "bco partial dialect: bitmap word is " + word + " (need copied Word64[0] stack slots)";
  }

  /**
   * Recheck the LIVE shapes (the aliased arrays may have been mutated since
   * construction): {@code null} when the BCO still carries exactly the
   * two-op program, otherwise a naming refusal message.
   */
  public String recheck() {
    return dialectRefusal(instrs, literals, ptrs, arity, bitmap);
  }

  /** The original instruction-array alias (never reshaped). */
  public ByteArray instrs() {
    return instrs;
  }

  /** The original literal-array alias (empty; never reshaped). */
  public ByteArray literals() {
    return literals;
  }

  /** The original ptr-table alias (never reshaped). */
  public HsArray ptrs() {
    return ptrs;
  }

  /** The arity (always 0 in this dialect). */
  public long arity() {
    return arity;
  }

  /**
   * A fresh copy of the copied bitmap words on every call (currently {@code
   * [0]}); never the live array, so callers cannot mutate the BCO back.
   */
  public long[] bitmap() {
    return bitmap.clone();
  }

  /**
   * The bounded entry selection: {@code ptrs[0]} after a live shape recheck.
   *
   * <p>A shrink or nulling between the recheck and the read fails closed
   * with a naming {@code IllegalStateException} (entry paths convert this
   * to a naming FAULT instead), never a raw {@code
   * IndexOutOfBoundsException} or a null link.
   *
   * @throws IllegalStateException when the live shapes drifted out of the
   *     dialect (entry paths convert this to a naming FAULT instead)
   */
  public Object select0() {
    String refusal = recheck();
    if (refusal != null) {
      throw new IllegalStateException(refusal);
    }
    final Object selected;
    try {
      selected = ptrs.read(0);
    } catch (IndexOutOfBoundsException shrunk) {
      throw new IllegalStateException(refusePtrsLength(ptrs.length()));
    }
    if (selected == null) {
      throw new IllegalStateException(refuseNullPtr0());
    }
    return selected;
  }
}
