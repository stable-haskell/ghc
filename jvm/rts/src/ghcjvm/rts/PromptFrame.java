// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * A prompt delimiter on the explicit Haskell stack, not a Java call frame.
 *
 * <p>The immutable descriptor/code have no guest backreferences. Each frame
 * saves its tag in one semantic REF payload slot below its Info. A lifted
 * result passes through unchanged. The inherited {@link Code#unwind} removes
 * exactly that payload and continues the ordinary exception protocol without
 * changing masks. No continuation capture or resume operation is implemented.
 */
public final class PromptFrame extends Code {
  private PromptFrame() {}

  private static final PromptFrame CODE = new PromptFrame();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<prompt>", 0, 1, 0, 1);

  /** Exact frame identity; future delimiter matching must also compare tags. */
  public static Info frame() {
    return FRAME;
  }

  @Override public int run(int label, Fiber f) {
    f.popR(); // own Info
    f.popR(); // saved PromptTag
    return Abi.RETURN;
  }

  @Override public Info info(int label) {
    if (label != 0) {
      throw new IllegalArgumentException("prompt-frame label " + label);
    }
    return FRAME;
  }
}
