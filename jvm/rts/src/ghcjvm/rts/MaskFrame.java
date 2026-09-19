// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * MASK_RESTORE frame. The word under the Info is the mask to restore on
 * return and on unwind.
 */
public final class MaskFrame extends Code {
  private MaskFrame() {}

  private static final MaskFrame CODE = new MaskFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<mask>", 0, 0, 1, 0);

  public static Info frame() {
    return FRAME;
  }

  /** Returns false when reserve fails (raised is set). */
  public static boolean push(Fiber f, int previousMask) {
    if (!f.reserve(1, 1)) {
      return false;
    }
    f.pushW(previousMask);
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    f.mask = (int) f.popW();
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    f.mask = (int) f.popW();
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
