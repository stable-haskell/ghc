// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * CAPTURE frame. A stack walk stops at ordinary frames; this one is a boundary marker.
 *
 * <p>See Note [B3 RTS Scheduler Core Perf] in {@link Apply}: {@link #push}
 * and {@link #run} stay under the C2 inline budget with zero string-concat
 * {@code invokedynamic}.
 */
public final class CaptureFrame extends Code {
  private CaptureFrame() {}

  private static final CaptureFrame CODE = new CaptureFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<capture>", 0, 0, 0, 0);

  public static Info frame() {
    return FRAME;
  }

  /** Returns false when reserve fails (raised is set). */
  public static boolean push(Fiber f) {
    if (!f.reserve(0, 1)) {
      return false;
    }
    // W13-0: pushing the first capture frame ends no-prompts speculation at
    // a global safepoint (idempotent; reserve success means we will mutate).
    RtsSwitchPoints.invalidateNoPrompts();
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
