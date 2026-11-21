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

  /**
   * Wave 29Y: flyweight cache for the hot small-arity descriptors. The
   * descriptors are immutable (all {@link Info} fields are final, the
   * synthetic {@code <stop>} cost-center id is {@code 0L}, and
   * {@code unwindKind == UNWIND_SPECIAL} follows from {@code kind ==
   * Abi.STOP}), so sharing them across fibers is safe.
   */
  private static final int CACHE_DIM = 4;

  private static final Info[][] CACHE = new Info[CACHE_DIM][CACHE_DIM];

  static {
    for (int w = 0; w < CACHE_DIM; w++) {
      for (int r = 0; r < CACHE_DIM; r++) {
        CACHE[w][r] = Info.block(CODE, 0, Abi.STOP, "<stop>", w, r, 0, 0);
      }
    }
  }

  private static final Info FRAME_0_0 = CACHE[0][0];

  /** Return point that ends the run. It reads the results it is given. */
  public static Info frame(int wordResults, int refResults) {
    if ((wordResults | refResults) >= 0 && wordResults < CACHE_DIM && refResults < CACHE_DIM) {
      return CACHE[wordResults][refResults];
    }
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
