// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * The stop frame at the bottom of every fiber's stack.
 *
 * <p>Its block pops its own Info and returns DONE, leaving the program's
 * results in the registers.
 */
public final class Stop extends Code {
  private Stop() {}

  private static final Stop CODE = new Stop();

  /** Return point that ends the run. It reads the results it is given. */
  public static Info frame(int wordResults, int refResults) {
    return Info.block(CODE, 0, Abi.STOP, "<stop>", wordResults, refResults, 0, 0);
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR();
    return Abi.DONE;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    return f.uncaught();
  }

  @Override
  public Info info(int label) {
    throw new IllegalArgumentException("the stop frame's Info depends on its results; use Stop.frame");
  }
}
