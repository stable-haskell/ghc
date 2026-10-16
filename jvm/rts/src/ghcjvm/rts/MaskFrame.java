// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * MASK_RESTORE frame. The word under the Info is the mask to restore on
 * return and on unwind.
 *
 * <p>The frame is transparent to the in-flight result: it consumes no
 * registers itself ({@code wordArgs}/{@code refArgs} are exactly zero),
 * and the checking live extent resolves through it to the opaque frame
 * below ({@link Fiber}'s opaque-receiver rule), which declares the exact
 * live result geometry. A blanket full-bank arity would make that
 * validation vacuous and mislabel stale registers as snapshot roots.
 *
 * <p>Retention note (pre-existing baseline, not this delta's): a mask
 * entry contributes an empty direct register prefix, so the in-flight
 * result is not a direct root; it stays reachable through the baseline
 * whole-bank copies (the snapshot's {@code rRegs} clone plus
 * {@code Fiber.resumeSnap}, which already copies and traces the whole
 * register bank).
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
