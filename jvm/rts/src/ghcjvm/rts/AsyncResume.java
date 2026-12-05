// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Resume frame packaged into an {@link ApStack} so {@code Fiber.next} and
 * live registers are not left only in Java locals during async unwind.
 */
public final class AsyncResume extends Code {
  private AsyncResume() {}

  private static final AsyncResume CODE = new AsyncResume();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<async-resume>", 0, 0, Abi.REGISTER_CAPACITY, Abi.REGISTER_CAPACITY + 1);

  public static Info frame() {
    return FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    Object next = f.popR();
    // W3-5a: pop the saved image straight into the banks instead of
    // round-tripping it through a transient Object[256] (~2 KiB per resume).
    // Pop order is unchanged (top of the image block first), so the restored
    // banks are byte-identical to the copying path.
    for (int i = Abi.REGISTER_CAPACITY - 1; i >= 0; i--) {
      f.r[i] = f.popR();
    }
    for (int i = Abi.REGISTER_CAPACITY - 1; i >= 0; i--) {
      f.w[i] = f.popW();
    }
    if (next instanceof Info info) {
      f.next = info;
      return Abi.CONTINUE;
    }
    return faultNoInfo(f);
  }

  /**
   * Cold resume-refusal builder (See Note [B3 Compact-Frame Hot-Path Budget]
   * in {@link AnnotateStackFrame}): the diagnostic lives out of line so
   * {@link #run} keeps one check and no message cost on the hot path.
   */
  private static int faultNoInfo(Fiber f) {
    return f.fault("async resume without an Info");
  }

  @Override
  public int unwind(Fiber f) {
    f.popFrameSlots(FRAME);
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
