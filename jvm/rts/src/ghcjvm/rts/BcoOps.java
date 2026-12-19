// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The REAL first BCO dialect entries: partial {@code newBCO#} and {@code
 * mkApUpd0#} (Goal 0028 slice {@code 0028-bco-dialect}). PARTIAL DIALECT:
 * exactly the two-op program ({@code PUSH_G 0; ENTER} over one ptr-table
 * entry, empty literals, arity 0, copied {@code Word64[0]}); no
 * general-interpreter and no general-BCO claim.
 *
 * <p>Status entries ({@link HeapClosureOps} pattern): both methods return
 * {@link Abi#RETURN} with the payload in {@code f.r[0]} (stale reference
 * lanes above {@code r[0]} cleared, the result-bank duty behind {@link
 * Fiber#liveExtentViolation}), or {@link Abi#FAULT} with a naming {@code
 * REFUSED} diagnostic. Neither enters, forces, nor parks: every shape
 * outside the two-op dialect refuses explicitly without entering.
 *
 * <p>Exactly one empty shape admits the INERT lane instead (see
 * {@link Bco#inert}): empty instrs/literals/ptrs, arity 0, and an empty
 * bitmap — inspectable through the heap carriers but refused at every
 * entry. Every other empty-instrs shape refuses with the dialect
 * naming exactly as before ({@code instrs length 0}).
 *
 * <p>{@link #newBCO} mirrors native {@code stg_newBCOzh} (pinned {@code
 * rts/PrimOps.cmm:2156-77}): it preserves the original
 * instr/literal/ptr aliases (no defensive reshape that would break
 * aliasing) and COPIES the bitmap words into the {@link Bco}. {@link
 * #mkApUpd0} mirrors native {@code stg_mkApUpd0zh}: it rechecks the live
 * dialect shapes at entry and wraps the BCO in an EXISTING {@link Thunk}
 * carrying the EXACT synthetic AP_UPD {@link Info} (built with the existing
 * {@link Info#blockWithFormal}, 0W/1REF/formal 0 — no {@code Info.java} edit
 * needed or allowed) over a one-BCO environment. Bounded entry ({@link Ap0})
 * rechecks the live shapes, sets the selected ptr into {@code r[0]}, and
 * returns {@link Abi#ENTER}; the EXISTING explicit UPDATE machinery (update
 * frame, black hole, unwind) handles everything after that and is never
 * reimplemented here.
 *
 * <p>Concurrency note: shape checks read the caller's arrays, which stay
 * mutable by GHC aliasing semantics, so a concurrent mutation between check
 * and publish fails loud (at the recheck, the carrier constructor, or entry)
 * rather than silently. Single-threaded construction is exact. Result
 * publication into {@code f.r} is fiber-confined (entries run mounted under
 * the owning capability, as all status entries do); the shared
 * {@code AP0_INFO}/{@code Ap0} code objects publish safely through class
 * initialization.
 */
public final class BcoOps {
  private BcoOps() {}

  /**
   * Partial {@code newBCO#}: {@code ByteArray# -> ByteArray# -> Array# ->
   * Int# -> ByteArray# -> State# -> (# State#, BCO #)} over the two-op program
   * or an empty, non-executable object used for heap inspection.
   *
   * @param f the running fiber; non-null
   * @param instr the instruction {@code ByteArray#} (aliased, never reshaped)
   * @param lits the literal {@code ByteArray#} (aliased; must be empty)
   * @param ptrs the ptr-table {@code Array#} (aliased; one closure or empty for an inert BCO)
   * @param arity the arity (must be 0)
   * @param bitmap the bitmap {@code ByteArray#} (COPIED per native; must hold
   *     8 zero bytes for the program or be empty for an inert BCO)
   * @return {@link Abi#RETURN} with the {@link Bco} in {@code f.r[0]}, or
   *     {@link Abi#FAULT} with a naming {@code REFUSED} diagnostic
   * @throws NullPointerException when {@code f} is null
   */
  public static int newBCO(Fiber f, Object instr, Object lits, Object ptrs, long arity, Object bitmap) {
    if (f == null) {
      throw new NullPointerException("BcoOps.newBCO fiber");
    }
    // A scheduled fiber is unmounted (zero-length register bank) until the
    // dispatcher mounts it; publishing into f.r[0] then would escape as a
    // raw ArrayIndexOutOfBoundsException. Fail closed with a naming FAULT
    // before any carrier or bank mutation (INV-STACK-002).
    if (f.r == null || f.r.length < 1) {
      return refuseBank(f, "REFUSED: newBCO# without a mounted register bank");
    }
    if (!(instr instanceof ByteArray instrs)) {
      return f.fault("REFUSED: newBCO# on a non-ByteArray# instrs (partial dialect: the 6 instruction bytes 0b0000003a00)");
    }
    if (!(lits instanceof ByteArray literals)) {
      return f.fault("REFUSED: newBCO# on a non-ByteArray# literals (partial dialect: empty literals)");
    }
    if (!(ptrs instanceof HsArray table)) {
      return f.fault("REFUSED: newBCO# on a non-Array# ptrs (partial dialect: one ptr-table entry)");
    }
    if (!(bitmap instanceof ByteArray bitmapArr)) {
      return f.fault("REFUSED: newBCO# on a non-ByteArray# bitmap (partial dialect: copied Word64[0])");
    }
    // A synthesized negative Int# arity (ghci/bytecode/TH) names itself here,
    // in the same gate order as Bco.dialectRefusal (arity before bitmap), so a
    // corrupt arity never reports as a downstream bitmap/shape refusal.
    if (arity < 0) {
      return refuseNegativeArity(f, arity);
    }
    // Empty instrs carry no code: only the exactly-empty inert shape is
    // admitted (inspectable, never entered); every other empty shape
    // refuses inside the inert lane with the original dialect naming
    // (instrs length 0), exactly as the executable gate below names it.
    if (instrs.length() == 0) {
      return newInertBCO(f, instrs, literals, table, arity, bitmapArr);
    }
    return newExecutableBCO(f, instrs, literals, table, arity, bitmapArr);
  }

  // Keep carrier checks and the two storage contracts in separate methods.
  // See Note [B3 BCO Bound Hot-Path Budget].
  private static int newExecutableBCO(Fiber f, ByteArray instrs, ByteArray literals,
      HsArray table, long arity, ByteArray bitmapArr) {
    // Gate order matches Bco.dialectRefusal (instrs, literals, ptrs, arity,
    // bitmap): a multi-fault input names the earliest dialect fault, so the
    // shape gate runs (against a valid placeholder bitmap it only reads)
    // before the bitmap length/word faults below. Single-fault diagnostics
    // are unchanged.
    String shapes = Bco.dialectRefusal(instrs, literals, table, arity, ZERO_BITMAP);
    if (shapes != null) {
      return refuseShapes(f, shapes);
    }
    if (bitmapArr.length() != Bco.DIALECT_BITMAP_BYTES) {
      return refuseBitmapLength(f, bitmapArr.length());
    }
    // The aliased bitmap may shrink between the length check and the reads;
    // that race fails closed with the naming bitmap FAULT, never a raw
    // IndexOutOfBoundsException.
    long word = 0L;
    try {
      for (int i = 0; i < Bco.DIALECT_BITMAP_BYTES; i++) {
        word |= ((long) (bitmapArr.readInt8(i) & 0xff)) << (8 * i);
      }
    } catch (IndexOutOfBoundsException shrunk) {
      return refuseBitmapLength(f, bitmapArr.length());
    }
    if (word != Bco.DIALECT_BITMAP_WORD) {
      return refuseBitmapWord(f, word);
    }
    long[] bitmapWords = new long[] {word};
    Bco bco;
    try {
      bco = new Bco(instrs, literals, table, arity, bitmapWords);
    } catch (IllegalArgumentException concurrent) {
      return refuseConcurrent(f, concurrent.getMessage());
    }
    f.r[0] = bco;
    clearStaleRefsAbove0(f);
    return Abi.RETURN;
  }

  /**
   * Inert {@code newBCO#} lane (cold): admits ONLY the exactly-empty
   * shape (empty instrs/literals/ptrs, arity 0, empty bitmap ByteArray)
   * as a non-executable carrier. Any other empty-instrs shape refuses
   * with the executable dialect naming for instrs length 0 — the
   * pre-inert refusal, unchanged. Publishes exactly like {@link #newBCO}.
   */
  private static int newInertBCO(Fiber f, ByteArray instrs, ByteArray literals, HsArray table,
      long arity, ByteArray bitmapArr) {
    if (bitmapArr.length() != 0
        || Bco.inertRefusal(instrs, literals, table, arity, NO_BITMAP) != null) {
      String dialect = Bco.dialectRefusal(instrs, literals, table, arity, ZERO_BITMAP);
      return refuseShapes(f, dialect != null ? dialect
          : "bco inert: shapes drifted during newBCO#");
    }
    Bco bco;
    try {
      bco = Bco.inert(instrs, literals, table, arity, NO_BITMAP);
    } catch (IllegalArgumentException refused) {
      return refuseShapes(f, refused.getMessage());
    }
    f.r[0] = bco;
    clearStaleRefsAbove0(f);
    return Abi.RETURN;
  }

  /**
   * Partial {@code mkApUpd0#}: {@code BCO -> (# a #)}. Rechecks the live
   * dialect shapes at entry, then wraps the BCO in an EXISTING {@link Thunk}
   * with the EXACT synthetic AP_UPD {@link Info} over a one-BCO environment.
   *
   * @param f the running fiber; non-null
   * @param bco the BCO to wrap, with its executable or inert shape intact
   * @return {@link Abi#RETURN} with the updatable {@link Thunk} in {@code
   *     f.r[0]}, or {@link Abi#FAULT} with a naming {@code REFUSED}
   *     diagnostic
   * @throws NullPointerException when {@code f} is null
   */
  public static int mkApUpd0(Fiber f, Object bco) {
    if (f == null) {
      throw new NullPointerException("BcoOps.mkApUpd0 fiber");
    }
    if (f.r == null || f.r.length < 1) {
      return refuseBank(f, "REFUSED: mkApUpd0# without a mounted register bank");
    }
    if (!(bco instanceof Bco dialect)) {
      return f.fault("REFUSED: mkApUpd0# on a non-BCO value (partial dialect: wrap exactly a two-op BCO)");
    }
    String drift = dialect.wrapRefusal();
    if (drift != null) {
      return refuseMkApDrift(f, drift);
    }
    Thunk ap;
    try {
      ap = new Thunk(AP0_INFO, new long[0], new Object[] {dialect});
    } catch (IllegalArgumentException | IllegalStateException refused) {
      return refuseWrap(f, refused.getMessage());
    }
    f.r[0] = ap;
    clearStaleRefsAbove0(f);
    return Abi.RETURN;
  }

  /** Valid placeholder bitmap for the gate-order shape pass in {@link #newBCO} (read-only there). */
  private static final long[] ZERO_BITMAP = new long[] {0L};

  /** The inert carrier's empty copied bitmap (read-only; cloned by the carrier). */
  private static final long[] NO_BITMAP = new long[0];

  /** Cold refusal for the entries above: identical diagnostics, outlined. */
  private static int refuseBank(Fiber f, String message) {
    return f.fault(message);
  }

  private static int refuseApBank(Fiber f) {
    return f.fault("bco AP_UPD entry without a mounted register bank (partial dialect: one-BCO env)");
  }

  /** Cold naming refusals for the entry above: identical diagnostics, outlined. */
  private static int refuseNegativeArity(Fiber f, long arity) {
    return f.fault("REFUSED: newBCO# with negative arity " + arity
        + " (partial dialect: ghci/bytecode/TH must not synthesize a negative BCO arity)");
  }

  private static int refuseBitmapLength(Fiber f, int length) {
    return f.fault("REFUSED: newBCO# with bitmap length " + length
        + " (partial dialect: 8 zero bytes copied to Word64[0])");
  }

  private static int refuseBitmapWord(Fiber f, long word) {
    return f.fault("REFUSED: newBCO# with nonzero bitmap word " + word
        + " (partial dialect: copied Word64[0] stack slots)");
  }

  private static int refuseShapes(Fiber f, String shapes) {
    return f.fault("REFUSED: newBCO# " + shapes);
  }

  private static int refuseConcurrent(Fiber f, String message) {
    return f.fault("REFUSED: newBCO# " + message);
  }

  private static int refuseWrap(Fiber f, String message) {
    return f.fault("REFUSED: mkApUpd0# cannot wrap (" + message + ")");
  }

  /**
   * Cold drift refusal for the entry above (See Note [B3 BCO Bound Hot-Path
   * Budget] in {@link Bco}): the live-shape drift detail lives out of line
   * so the hot entry pays zero invokedynamic string concatenation.
   * Diagnostic verbatim.
   */
  private static int refuseMkApDrift(Fiber f, String drift) {
    return f.fault("REFUSED: mkApUpd0# " + drift);
  }

  /**
   * Cold AP_UPD entry refusal (See Note [B3 BCO Bound Hot-Path Budget] in
   * {@link Bco}): the live-shape drift detail lives out of line so the hot
   * {@link Ap0#run} entry pays zero invokedynamic string concatenation.
   * Diagnostic verbatim.
   */
  private static int refuseApDrift(Fiber f, String drift) {
    return f.fault("bco AP_UPD entry refused: " + drift);
  }

  /**
   * Cold re-observation for the interpreter link above (See Note [B3 BCO
   * Bound Hot-Path Budget] in {@link Bco}): after a shrink/null race the
   * live shapes are re-read so the FAULT names the drift; the literal is
   * only a backstop for a shape that heals between the two reads.
   */
  private static String relinkDrift(Bco dialect) {
    String relink = dialect.recheck();
    return relink != null ? relink
        : "bco ptr table drifted at entry (partial dialect: one ptr-table entry)";
  }

  /** The result carries one ref: stale reference lanes above {@code r[0]} are cleared. */
  private static void clearStaleRefsAbove0(Fiber f) {
    for (int i = 1; i < f.r.length; i++) {
      f.r[i] = null;
    }
  }

  /**
   * The EXACT synthetic AP_UPD thunk descriptor: {@link Abi#THUNK} kind, tag
   * 0 (a block descriptor, never a constructor), 0 word args, 1 reference
   * arg (the BCO env on entry), formal arity 0, no frame slots — built with
   * the EXISTING {@link Info#blockWithFormal} (no {@code Info.java} edit).
   * Identity-compared by checks; update, black-hole, and unwind behavior all
   * come from the EXISTING {@link Thunk} machinery keyed off this Info.
   *
   * <p>See Note [B3 BCO Decode Inline Budget] in {@link StackDecodeLayout}:
   * the entry below shares one bitmap-words temporary between the shape gate
   * and the carrier (instead of two), and every string-assembling refusal is
   * outlined into a cold helper, keeping the hot method well inside the 325B
   * HotSpot {@code FreqInlineSize} budget with byte-identical diagnostics.
   */
  private static final Info AP0_INFO = Info.blockWithFormal(
      Ap0.CODE, 0, Abi.THUNK, "stg_AP_info:bco-ap0(partial-dialect)", 0, 1, 0, 0, 0);

  /** The synthetic AP_UPD descriptor (identity-compared; see {@link #AP0_INFO}). */
  public static Info ap0Info() {
    return AP0_INFO;
  }

  /**
   * Bounded entry for the AP_UPD thunk (PARTIAL DIALECT: no general
   * interpreter). The existing {@link Thunk#enter} claims the thunk, pushes
   * the UPDATE frame, and installs the one-BCO env in {@code r[0]} before
   * this block runs; this block rechecks the live shapes, sets the selected
   * ptr ({@code PUSH_G 0}) into {@code r[0]}, and returns {@link Abi#ENTER}
   * (native {@code bci_ENTER}). A drifted table refuses with a naming FAULT;
   * a non-closure value left in the table by post-hoc mutation reaches the
   * dispatcher's existing {@code ENTER} refusal.
   */
  static final class Ap0 extends Code {
    private Ap0() {}

    private static final Ap0 CODE = new Ap0();

    @Override
    public int run(int label, Fiber f) {
      if (f.r == null || f.r.length < 1) {
        return refuseApBank(f);
      }
      Object env = f.r[0];
      if (!(env instanceof Bco dialect)) {
        return f.fault("bco AP_UPD entry without a BCO env (partial dialect: one-BCO env)");
      }
      String drift = dialect.recheck();
      if (drift != null) {
        return refuseApDrift(f, drift);
      }
      // Interpreter link: the aliased ptr table may shrink or null between
      // the recheck and the read; either race fails closed with the naming
      // drift FAULT (re-observed live, never a raw exception or a null
      // ENTER link for the dispatcher).
      final Object selected;
      try {
        selected = dialect.ptrs().read(0);
      } catch (IndexOutOfBoundsException shrunk) {
        return refuseApDrift(f, relinkDrift(dialect));
      }
      if (selected == null) {
        return refuseApDrift(f, relinkDrift(dialect));
      }
      f.r[0] = selected;
      return Abi.ENTER;
    }

    @Override
    public Info info(int label) {
      return AP0_INFO;
    }
  }
}
