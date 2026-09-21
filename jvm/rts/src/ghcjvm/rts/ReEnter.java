// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Runtime re-enter {@link Info} for RC-2 option A (W0.7).
 *
 * <p>On run, returns {@link Abi#ENTER} with {@code f.r[0]} already holding the
 * wait target (or a wait-kind-specific register convention documented per
 * {@link Blocker}). Word and reference frame slots are zero.
 */
public final class ReEnter extends Code implements ResumePoint {
  private static final ReEnter CODE = new ReEnter();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<re-enter>", 0, 0, 0, 0);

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
    return Abi.ENTER;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
