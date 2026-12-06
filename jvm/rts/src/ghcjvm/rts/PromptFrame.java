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

  /*
   * Note [B3 Prompt-Refusal Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The prompt delimiter dispatch runs on every prompt install/unwind, so
   * the valid leg stays allocation-free: the label refusal rides the cold
   * `refuseBadLabel` builder below (message byte-identical), and the
   * valid leg carries zero `invokedynamic` string concatenation.
   */
  /** Cold label refusal (See Note [B3 Prompt-Refusal Outlining]). */
  private static IllegalArgumentException refuseBadLabel(int label) {
    return new IllegalArgumentException("prompt-frame label " + label);
  }

  @Override public Info info(int label) {
    if (label != 0) {
      throw refuseBadLabel(label);
    }
    return FRAME;
  }
}
