// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * PROFILE frame. The reference under the Info is a source label. Capture
 * prints the frame name, not the label's identity hash.
 */
public final class ProfileFrame extends Code {
  private ProfileFrame() {}

  private static final ProfileFrame CODE = new ProfileFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<profile>", 0, 0, 0, 1);

  public static Info frame() {
    return FRAME;
  }

  public static void push(Fiber f, Object label) {
    if (!f.reserve(0, 2)) {
      throw new IllegalStateException(f.faultMessage());
    }
    f.pushR(label);
    f.pushInfo(FRAME);
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    f.popR();
    return Abi.RETURN;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
