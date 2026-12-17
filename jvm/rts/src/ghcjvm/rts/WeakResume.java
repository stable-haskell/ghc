// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Completed-operation resume for weak-pointer registry bounces (Goal 0024,
 * M1/REV2 no-replay contract).
 *
 * <p>Creation ({@code mkWeak#}/{@code mkWeakNoFinalizer#}) and attach
 * ({@code addCFinalizerToWeak#}) publish their results into the fiber
 * registers <em>before</em> bouncing with {@link Abi#YIELD} past the
 * registry trigger. The resume therefore never re-executes and never
 * enters: {@link #run} returns {@link Abi#RETURN}, popping into the pushed
 * return frame (non-tail) or the caller (tail) with registers intact.
 * Re-entering here would be wrong — {@code r[0]} holds the fresh
 * (non-closure) wrapper on the creation path, and the attach path leaves
 * {@code r[0]} cleared with the flag in {@code w[0]} — so a generic
 * enter-style resume must not be installed for these calls.
 *
 * <p>Result shapes are exact: {@link #CREATE} is 0W/1R (the wrapper),
 * {@link #ATTACH} is 1W/0R (the flag). Pass service is explicitly
 * outstanding: resuming leaves the pending pass set for the coordinator-
 * owned service follow-up; nothing here claims the pass ran.
 *
 * <p>Bounded handling: the resume never re-executes, never enters, never
 * touches the fiber registers, and never bounces — exactly one {@link
 * Abi#RETURN} per run. A null fiber is a programming error and throws
 * instead of returning a status the dispatcher would misread as success.
 */
public final class WeakResume extends Code implements ResumePoint {
  private static final WeakResume CODE = new WeakResume();

  /** Completed creation resume: 0W/1R, {@code r[0]} holds the wrapper. */
  public static final Info CREATE = Info.block(
      CODE, 0, Abi.RETURN_POINT, "<weak-create-resume>", 0, 1, 0, 0);

  /** Completed attach resume: 1W/0R, {@code w[0]} holds the flag. */
  public static final Info ATTACH = Info.block(
      CODE, 1, Abi.RETURN_POINT, "<weak-attach-resume>", 1, 0, 0, 0);

  private WeakResume() {}

  /** Shared creation resume frame; install into {@link Fiber#next} before the call. */
  public static Info createFrame() {
    return CREATE;
  }

  /** Shared attach resume frame; install into {@link Fiber#next} before the call. */
  public static Info attachFrame() {
    return ATTACH;
  }

  @Override
  public Info info() {
    return CREATE;
  }

  @Override
  public int run(int label, Fiber f) {
    if (f == null) {
      throw new NullPointerException("WeakResume.run fiber");
    }
    // W308 fail-closed label discipline: only the CREATE (0) and ATTACH
    // (1) frames exist; any other label is a corrupt frame and must not
    // silently resume as ATTACH.
    if (label != 0 && label != 1) {
      throw new IllegalStateException("REFUSED: WeakResume label " + label);
    }
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    if (label == 0) {
      return CREATE;
    }
    if (label == 1) {
      return ATTACH;
    }
    throw new IllegalStateException("REFUSED: WeakResume label " + label);
  }
}
