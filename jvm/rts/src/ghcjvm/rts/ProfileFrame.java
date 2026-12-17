// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * PROFILE frame. The reference under the Info is a source label. Capture
 * prints the frame name, not the label's identity hash.
 *
 * <p>W305: {@link #run} and {@link #unwind} both fail closed with a fiber
 * fault on a truncated frame (fewer than two live ref slots: the Info plus
 * its label) instead of an array-index throw from an unchecked second pop,
 * mirroring {@code CostCentreStack.SetCcsFrame} / {@link AnnotateStackFrame}.
 * The frame is result-transparent and never intercepts an exception: unwind
 * pops the label and propagates {@link Abi#RAISE} unchanged.
 */
public final class ProfileFrame extends Code {
  private ProfileFrame() {}

  private static final ProfileFrame CODE = new ProfileFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<profile>", 0, 0, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  /**
   * Returns false when reserve fails (raised is set). W295-p03: null
   * fiber/label refuse fail-closed (a null label would poison stack
   * decode, which prints the label reference).
   */
  public static boolean push(Fiber f, Object label) {
    if (f == null) {
      throw new NullPointerException("f");
    }
    if (label == null) {
      throw new NullPointerException("label");
    }
    if (!f.reserve(0, 2)) {
      return false;
    }
    f.pushR(label);
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    if (f == null) {
      throw new NullPointerException("f");
    }
    if (f.rsp < 2) {
      return f.fault("PROFILE return truncated");
    }
    f.popR();
    f.popR();
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    if (f == null) {
      throw new NullPointerException("f");
    }
    if (f.rsp < 2) {
      return f.fault("PROFILE unwind truncated");
    }
    f.popR();
    f.popR();
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
