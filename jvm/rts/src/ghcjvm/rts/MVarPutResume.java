// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Explicit pending put: r[0] is its MVar and r[1] its payload. Queue removal
 * for async cancellation preserves both so an AP_STACK can retry the put.
 * Successful immediate/queued publication consumes both under RtsLock;
 * null r[0] then means RETURN of VOID, without replaying the operation.
 */
public final class MVarPutResume extends Code implements ResumePoint {
  private static final MVarPutResume CODE = new MVarPutResume();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<mvar-put-resume>", 0, 2, 0, 0);
  private static final Info TAKE_FRAME =
      Info.block(CODE, 1, Abi.RETURN_POINT, "<mvar-take-resume>", 0, 2, 0, 0);
  private static final Info READ_FRAME =
      Info.block(CODE, 2, Abi.RETURN_POINT, "<mvar-read-resume>", 0, 2, 0, 0);

  private MVarPutResume() {}

  public static Info frame() { return FRAME; }

  public static Info takeFrame() { return TAKE_FRAME; }

  public static Info readFrame() { return READ_FRAME; }

  @Override public Info info() { return FRAME; }

  @Override public Info info(int label) {
    return switch (label) {
      case 0 -> FRAME;
      case 1 -> TAKE_FRAME;
      case 2 -> READ_FRAME;
      default -> throw refuseLabelSlow(label);
    };
  }

  /*
   * Note [B3 Outlined Resume Refusal]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The unknown-label refusal used to concatenate its message inline,
   * pinning an `invokedynamic makeConcat` bootstrap in this hot dispatch
   * entry (every take/put/read resume routes through `info(label)`).
   * The builder below runs only on the refusal arm; the hot arms keep a
   * plain `throw <builder>(label)` tail with zero string concatenation,
   * keeping the entry under the C2 `FreqInlineSize` (325 B) budget.
   * Refusal class and message are byte-identical (INV-RTS-002).
   */

  /** B3 cold refusal builder for {@link #info(int)} (see Note above). */
  private static IllegalArgumentException refuseLabelSlow(int label) {
    return new IllegalArgumentException("MVarPutResume label " + label);
  }

  @Override public int run(int label, Fiber f) {
    // B3: the take/read arms share the r[1] pending slot and the put arm
    // owns r[0] (exactly as before — every other label keeps the put-arm
    // selection); one selection keeps this resume dispatch small for the
    // C2 inline budget. Null still completes immediately on every arm, and
    // each arm keeps its exact fault text and retry entry (INV-RTS-002:
    // an interrupted waiter re-parks through the same take/put/read).
    Object pending = (label == 1 || label == 2) ? f.r[1] : f.r[0];
    if (pending == null) {
      return Abi.RETURN;
    }
    if (label == 1 || label == 2) {
      if (!(pending instanceof MVar mvar)) {
        return f.fault("MVar take/read resume without a pending MVar");
      }
      int status = (label == 1) ? mvar.take(f) : mvar.read(f);
      return status == Abi.CONTINUE ? Abi.RETURN : status;
    }
    if (!(pending instanceof MVar mvar)) {
      return f.fault("MVar put resume without a pending MVar");
    }
    // put owns all post-park state; never inspect/mutate f after BLOCK.
    int status = mvar.put(f);
    return status == Abi.CONTINUE ? Abi.RETURN : status;
  }
}
