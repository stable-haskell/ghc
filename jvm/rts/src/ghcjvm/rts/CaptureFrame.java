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
    // W310: label 0 is the sole stage. Any other label is corrupt: fail
    // closed before popR() can drop a live caller frame off the explicit
    // stack (INV-STACK-002; the ContinueResume sibling precedent).
    if (label != 0) {
      return failBadLabel(f, label);
    }
    f.popR();
    return Abi.RETURN;
  }

  /** Cold bad-label refusal; outlined so the hot entry stays string-free. */
  private static int failBadLabel(Fiber f, int label) {
    return f.fault("capture invalid stage label " + label);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
