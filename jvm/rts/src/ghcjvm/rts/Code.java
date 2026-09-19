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
  protected Code() {}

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
