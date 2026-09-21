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
    // Value already in r[0]; RETURN pops to the caller's frame (typically Stop).
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
