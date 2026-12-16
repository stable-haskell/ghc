// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Runtime re-enter {@link Info} for RC-2 option A (W0.7).
 *
 * <p>On run, returns {@link Abi#ENTER} with {@code f.r[0]} already holding the
 * wait target (normative register convention for every {@link Blocker} resume
 * through this frame). {@code refArgs=1} so checking-mode live-extent accepts
 * {@code r[0]}; word args and frame slots are zero.
 *
 * <p>See Note [B3 Vec Spec Inline Budget] in {@link SpeculationProfiler}:
 * this resume entry is allocation-free and well under the C2 inline budget.
 */
public final class ReEnter extends Code implements ResumePoint {
  private static final ReEnter CODE = new ReEnter();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<re-enter>", 0, 1, 0, 0);

  private ReEnter() {}

  /** Shared resume frame; install into {@link Fiber#next} before park. */
  public static Info frame() {
    return FRAME;
  }

  /** True when {@code info} is the runtime re-enter frame. */
  public static boolean isReEnter(Info info) {
    return info == FRAME;
  }

  @Override
  public Info info() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    // W310: label 0 is the sole stage. Any other label is corrupt: fail
    // closed instead of ENTERing whatever r[0] happens to hold through a
    // stage this frame does not define (INV-STACK-002; the ContinueResume
    // sibling precedent).
    if (label != 0) {
      return failBadLabel(f, label);
    }
    return Abi.ENTER;
  }

  /** Cold bad-label refusal; outlined so the hot entry stays string-free. */
  private static int failBadLabel(Fiber f, int label) {
    return f.fault("re-enter invalid stage label " + label);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
