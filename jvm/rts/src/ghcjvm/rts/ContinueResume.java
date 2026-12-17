// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Value-return resume frame for resource waits that deliver into {@code r[0]}
 * before the owner re-dispatches (W1.2 Addition B.3 / O2R-11).
 *
 * <p>Unlike {@link ReEnter} (ENTER of {@code r[0]} as a closure), this frame
 * returns {@link Abi#RETURN}: the handed-off value is already in {@code r[0]},
 * and the dispatcher resumes the caller's frame (typically {@link Stop}).
 * Callers that opt in install {@link #frame()} into {@link Fiber#next} before
 * a blocking primop; {@link MVar} never fabricates this frame (O2T-3).
 */
public final class ContinueResume extends Code implements ResumePoint {
  private static final ContinueResume CODE = new ContinueResume();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<continue-resume>", 0, 1, 0, 0);

  private ContinueResume() {}

  /** Shared resume frame; install into {@link Fiber#next} before park. */
  public static Info frame() {
    return FRAME;
  }

  /** True when {@code info} is the continue-resume frame. */
  public static boolean isContinueResume(Info info) {
    return info == FRAME;
  }

  @Override
  public Info info() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    if (label != 0) {
      return failBadLabel(f, label);
    }
    // Value already in r[0]; RETURN pops to the caller's frame (typically Stop).
    // A non-zero label is a corrupt stage: fail closed with FAULT instead of
    // returning into the caller (INV-STACK-002: the explicit Haskell stack is
    // never observably advanced past a stage the frame does not define).
    return Abi.RETURN;
  }

  /**
   * Cold label refusal: the valid leg carries no error-string
   * materialization; only a corrupt stage pays for the diagnostic.
   */
  private static int failBadLabel(Fiber f, int label) {
    return f.fault("continue-resume invalid stage label " + label);
  }

  @Override
  public Info info(int label) {
    if (label != 0) {
      throw refuseLabel(label);
    }
    return FRAME;
  }

  /**
   * Cold label refusal, mirroring {@link #run}'s stage gate: this frame
   * defines only stage 0, so a lookup for any other label must fail at
   * link/lookup time instead of silently binding the stage-0 frame (which
   * would only fault later, mid-dispatch, with the stage lost).
   */
  private static IllegalArgumentException refuseLabel(int label) {
    return new IllegalArgumentException("continue-resume invalid stage label " + label);
  }
}
