// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * APPLY frame for surplus arguments after a call or ENTER (ADR 0013 §4).
 *
 * <p>Stack layout below this Info: one argument slot (word or reference). On
 * return, {@code r[0]} holds the callee result (a function value / PAP or
 * evaluated value); this frame applies the surplus argument via
 * {@link Apply} and returns that status to the dispatcher.
 */
public final class ApplyFrame extends Code {
  private ApplyFrame(boolean word) {
    this.word = word;
  }

  private final boolean word;

  private static final ApplyFrame WORD = new ApplyFrame(true);
  private static final ApplyFrame REF = new ApplyFrame(false);
  private static final Info WORD_FRAME = Info.block(WORD, 0, Abi.RETURN_POINT, "<apply/w>", 0, 1, 1, 0);
  private static final Info REF_FRAME = Info.block(REF, 0, Abi.RETURN_POINT, "<apply/r>", 0, 1, 0, 1);

  public static Info word() {
    return WORD_FRAME;
  }

  public static Info ref() {
    return REF_FRAME;
  }

  @Override
  public int run(int label, Fiber f) {
    Object result = f.r[0];
    f.popR(); // this Info
    if (word) {
      long w = f.popW();
      return Apply.applyWord(f, result, w);
    }
    Object arg = f.popR();
    return Apply.applyRef(f, result, arg);
  }

  @Override
  public Info info(int label) {
    return word ? WORD_FRAME : REF_FRAME;
  }
}
