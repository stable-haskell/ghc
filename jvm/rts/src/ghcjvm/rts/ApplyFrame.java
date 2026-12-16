// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * APPLY frame for surplus arguments after a call or ENTER (ADR 0013 §4).
 *
 * <p>Stack layout below this Info: one argument slot (word or reference), or
 * no payload slot for the marker-only void frame (ADR 0018 §1). On return,
 * {@code r[0]} holds the callee result (a function value / PAP or evaluated
 * value); this frame applies the surplus argument via {@link Apply} and
 * returns that status to the dispatcher.
 *
 * <p>The void frame is ABI, not a choice: {@code Info.block(code, 0,
 * RETURN_POINT, "<apply/v>", wordArgs 0, refArgs 1, wordSlots 0, refSlots 0)}
 * after {@code reserve(0, 1)}. It must not copy {@code REF_FRAME} ({@code
 * refSlots 1}), or every slot-counted unwind pops one slot too many.
 *
 * <p>See Note [B3 RTS Scheduler Core Perf] in {@link Apply}: the
 * saturated-shortcut {@link #run} entry stays under the C2 inline budget
 * with zero string-concat {@code invokedynamic}.
 */
public final class ApplyFrame extends Code {
  private ApplyFrame(boolean word, boolean isVoid) {
    this.word = word;
    this.isVoid = isVoid;
  }

  private final boolean word;
  private final boolean isVoid;

  private static final ApplyFrame WORD = new ApplyFrame(true, false);
  private static final ApplyFrame REF = new ApplyFrame(false, false);
  private static final ApplyFrame VOID = new ApplyFrame(false, true);
  private static final Info WORD_FRAME = Info.block(WORD, 0, Abi.RETURN_POINT, "<apply/w>", 0, 1, 1, 0);
  private static final Info REF_FRAME = Info.block(REF, 0, Abi.RETURN_POINT, "<apply/r>", 0, 1, 0, 1);
  private static final Info VOID_FRAME = Info.block(VOID, 0, Abi.RETURN_POINT, "<apply/v>", 0, 1, 0, 0);

  public static Info word() {
    return WORD_FRAME;
  }

  public static Info ref() {
    return REF_FRAME;
  }

  /** The marker-only void APPLY frame (ADR 0018 §1). Push after {@code reserve(0, 1)}. */
  public static Info voidFrame() {
    return VOID_FRAME;
  }

  /**
   * Note [ApplyFrame Saturated Shortcut]: a {@code Pap} with {@code
   * arityLeft == 1} skips the drain gate, one dispatch bounce, and one
   * {@code asPap} by entering through the saturating {@code Pap.enterWith*}
   * path directly. The skip is exact because the saturating enter path never
   * consults the drain gate; every other target keeps the full {@link Apply}
   * path (thunks must be entered first, undersaturated PAPs may drain
   * stacked frames). The shortcut pushes nothing and preserves pop order —
   * the void frame pops no lane, the word frame pops its lane after this
   * Info — so the explicit-stack shape matches the slow path exactly
   * (INV-STACK-002/003 unchanged).
   * See Note [Saturated Direct-Entry Single-Pass Counts] in {@link Apply}
   * for the shared counting discipline the saturated path relies on.
   */
  @Override
  public int run(int label, Fiber f) {
    Object result = f.r[0];
    f.popR(); // this Info
    // W10-2: saturated shortcut. A PAP with arityLeft == 1 takes the
    // saturating enter path in Apply.applyWord/Ref/Void without consulting
    // the drain gate, so entering directly is exactly equivalent while
    // skipping one dispatch, one drain-gate check and one asPap. Every other
    // target (thunks, FUNCTION infos needing ofFunction, undersaturated
    // PAPs that may drain stacked frames) keeps the full Apply path.
    // W305: the shortcut enters saturating Pap directly, so it must prove
    // the same well-formed shape Apply now proves (See Note [W305 Malformed
    // Pap Saturation Guard] in Apply); a malformed Pap falls through to
    // the full Apply path, which faults it deterministically.
    if (isVoid) {
      if (result instanceof Pap pap && pap.arityLeft == 1 && Apply.papShapeOk(pap)) {
        return Pap.enterWithVoid(f, pap);
      }
      return Apply.applyVoid(f, result);
    }
    if (word) {
      long w = f.popW();
      if (result instanceof Pap pap && pap.arityLeft == 1 && Apply.papShapeOk(pap)) {
        return Pap.enterWithWord(f, pap, w);
      }
      return Apply.applyWord(f, result, w);
    }
    Object arg = f.popR();
    if (result instanceof Pap pap && pap.arityLeft == 1 && Apply.papShapeOk(pap)) {
      return Pap.enterWithRef(f, pap, arg);
    }
    return Apply.applyRef(f, result, arg);
  }

  @Override
  public Info info(int label) {
    if (isVoid) {
      return VOID_FRAME;
    }
    return word ? WORD_FRAME : REF_FRAME;
  }
}
