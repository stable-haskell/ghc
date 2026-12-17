// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * UNDERFLOW frame linking stack segments (Goal 0007). The reference under
 * the Info is a {@link Fiber.SavedSegment}. {@link Fiber#reserve} spills into
 * a new segment when the current one is full; return and unwind restore it.
 *
 * <p>Note [Underflow link fail-closed]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Both exits validate the link before trusting it (INV-STACK-002: the
 * explicit stack stays well-formed). A slot that is not a {@link
 * Fiber.SavedSegment} — a torn spill, a stale reuse, a hand-written frame
 * error — faults loudly ({@code UNDERFLOW without a SavedSegment}) instead
 * of silently continuing: {@link #run} would otherwise return into the
 * wrong segment and {@link #unwind} would otherwise keep raising with the
 * segment chain broken (committed depths wrong, saved frames unreachable).
 * The fault diverts the fiber to DONE through the standard fault arm, so no
 * corrupt state ever resumes or delivers.
 */
public final class UnderflowFrame extends Code {
  private UnderflowFrame() {}

  private static final UnderflowFrame CODE = new UnderflowFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<underflow>", 0, 0, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    // W310: label 0 is the sole stage. Any other label is corrupt: fail
    // closed before the transition can consume the segment link and
    // restore into the wrong segment (INV-STACK-002; the ContinueResume
    // sibling precedent).
    if (label != 0) {
      return failBadLabel(f, label);
    }
    return transition(f, Abi.RETURN);
  }

  /** Cold bad-label refusal; outlined so the hot entry stays string-free. */
  private static int failBadLabel(Fiber f, int label) {
    return f.fault("underflow invalid stage label " + label);
  }

  @Override
  public int unwind(Fiber f) {
    return transition(f, Abi.RAISE);
  }

  /**
   * W284: one fused link pop ({@link Stack#popUnderflowLink}: one truncate
   * instead of two {@code popR} causal guards), one instanceof site, shared
   * by both exits. End state identical to the paired pops (INV-STACK-002);
   * the transition is a single bounded call, never Java-stack recursion
   * (INV-STACK-001/004).
   */
  private static int transition(Fiber f, int status) {
    Object raw = f.popUnderflowLink();
    if (!(raw instanceof Fiber.SavedSegment prev)) {
      return refuseBrokenLink(f);
    }
    f.restoreSegment(prev);
    return status;
  }

  /**
   * Cold broken-link fault, outlined (See Note [B3 RTS Stack-Ops Inline Budget]): both handoff
   * exits share one throw site with the byte-identical diagnostic, keeping the hot restore path
   * free of string-concat sites.
   */
  private static int refuseBrokenLink(Fiber f) {
    return f.fault("UNDERFLOW without a SavedSegment");
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
