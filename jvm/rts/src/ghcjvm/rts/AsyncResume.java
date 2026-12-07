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
    if (f == null) {
      throw new NullPointerException("async resume without a fiber");
    }
    if (f.rsp < Abi.REGISTER_CAPACITY + 2
        || f.stackDepthWords() < Abi.REGISTER_CAPACITY) {
      return faultTruncatedImage(f);
    }
    if (f.rs[f.rsp - 1] != FRAME) {
      return faultNotTop(f);
    }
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

  /**
   * Cold truncated-image refusal (See Note [B3 Compact-Frame Hot-Path
   * Budget] in {@link AnnotateStackFrame}): a resume image shorter than the
   * full register file faults closed instead of surfacing the bank's own
   * bounds failure partway through the restore. Genuine images are pushed as
   * one contiguous {@code reserve}, so the gates never fire on a valid frame.
   */
  private static int faultTruncatedImage(Fiber f) {
    return f.fault("async resume: truncated register image");
  }

  /**
   * Cold wrong-frame refusal (See Note [B3 Compact-Frame Hot-Path Budget]
   * in {@link AnnotateStackFrame}): unwinding or running a resume frame that
   * is not on top would silently discard another frame's slots. The
   * diagnostic lives out of line so {@link #run} keeps two checks and no
   * message cost on the hot path.
   */
  private static int faultNotTop(Fiber f) {
    return f.fault("async resume: resume frame is not on top");
  }

  @Override
  public int unwind(Fiber f) {
    if (f == null) {
      throw new NullPointerException("async resume without a fiber");
    }
    if (f.rsp < 1 || f.rs[f.rsp - 1] != FRAME) {
      return faultNotTop(f);
    }
    // Mirror run's full-image gate: a truncated image with FRAME on top
    // faults with attribution instead of escaping popFrameSlots' own
    // underflow throw partway through the discard.
    if (f.rsp < Abi.REGISTER_CAPACITY + 2
        || f.stackDepthWords() < Abi.REGISTER_CAPACITY) {
      return faultTruncatedImage(f);
    }
    f.popFrameSlots(FRAME);
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
