// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The code of one module, or of one shard of it (ADR 0012 section 1).
 *
 * <p>A generated subclass selects a block method by label. Block methods are
 * instance methods of that subclass; code outside it reaches them only through
 * an {@link Info}. A block never calls another block's method.
 *
 * <p>A generated constructor builds its Info table with {@code this} as the
 * Code. That reference escapes before construction finishes, but only into
 * Info objects the constructor itself holds; the linker publishes them to a
 * fiber only after the constructor returns, on the linking thread.
 */
public abstract class Code {
  /**
   * Linker trust mark (Goal 0024 THUNK/PAP seam). False until the {@code
   * Linker} calls {@link #markTrusted} once, immediately after reflective
   * construction; hand-built Codes stay unmarked and their thunks refuse
   * observation fail-closed. Volatile: the mark is written on the linking
   * thread before publication and read by observing fibers. No global
   * registry, no class-name trust.
   */
  private volatile boolean trusted;

  protected Code() {}

  /**
   * Mark this Code as linker-constructed. Called once by the {@code
   * Linker} immediately after reflective construction; never called for
   * hand-built Codes.
   */
  void markTrusted() {
    trusted = true;
  }

  /** Whether this Code carries the {@link #markTrusted} trust mark. */
  boolean isTrusted() {
    return trusted;
  }

  /** Run block {@code label} on {@code f} and return its status. */
  public abstract int run(int label, Fiber f);

  /** The descriptor of block {@code label}. */
  public abstract Info info(int label);

  /**
   * Pop this frame during {@link Abi#RAISE}. The default pops the Info and
   * its declared slots and keeps unwinding. A handler returns
   * {@link Abi#CONTINUE} with {@code f.next} set.
   */
  public int unwind(Fiber f) {
    Info i = f.topInfo();
    f.popR();
    for (int k = 0; k < i.wordSlots; k++) {
      f.popW();
    }
    for (int k = 0; k < i.refSlots; k++) {
      f.popR();
    }
    return Abi.RAISE;
  }
}
