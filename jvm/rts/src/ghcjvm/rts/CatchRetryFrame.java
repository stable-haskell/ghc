// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * CATCH_RETRY / {@code orElse} frame (W1.4). Runs left under a child
 * transaction; on {@link HsException#STM_RETRY} switches to right; if both
 * retry, merges read sets into the outer and re-raises STM retry.
 */
public final class CatchRetryFrame extends Code {
  private CatchRetryFrame() {}

  private static final CatchRetryFrame CODE = new CatchRetryFrame();
  /** Stack: leftChild, right, outer, phase(w), Info. */
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<catchRetry>", 0, 0, 1, 3);

  public static Info frame() {
    return FRAME;
  }

  /**
   * Begin left child under {@code f.currentTxn} (must be non-null). Caller
   * enters {@code left} afterward.
   */
  public static boolean push(Fiber f, Object left, Object right) {
    StmTxn outer = f.currentTxn;
    if (outer == null) {
      f.fault("catchRetry# outside atomically#");
      return false;
    }
    if (!f.reserve(2, 4)) {
      return false;
    }
    StmTxn leftTxn = outer.beginOrElse();
    f.currentTxn = leftTxn;
    f.pushR(leftTxn);
    f.pushR(right);
    f.pushR(outer);
    f.pushW(0); // phase 0 = left
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // Info
    f.popW(); // phase
    StmTxn outer = (StmTxn) f.popR();
    f.popR(); // right
    f.popR(); // leftTxn (reads already merged on phase-0→1 if phase was 1)
    StmTxn child = f.currentTxn;
    if (outer == null || child == null) {
      return f.fault("catchRetry return without txn");
    }
    outer.mergeChild(child);
    f.currentTxn = outer;
    return Abi.RETURN;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR(); // Info
    long phase = f.popW();
    StmTxn outer = (StmTxn) f.popR();
    Object right = f.popR();
    StmTxn leftTxn = (StmTxn) f.popR();
    if (f.raised == null || !HsException.STM_RETRY.equals(f.raised.tag())) {
      // D-050: a non-retry exception abandons the child like the async
      // walk (AsyncUnwind CatchRetryFrame arm): retain the child's reads
      // in the outer transaction, discard its writes, then restore outer.
      StmTxn current = f.currentTxn;
      StmCatchOps.abortChild(outer, current);
      f.currentTxn = outer;
      return Abi.RAISE;
    }
    f.raised = null;
    if (phase == 0) {
      // ST4-4: retain left-branch reads for outer commit serializability.
      outer.mergeReads(leftTxn);
      StmTxn rightTxn = outer.beginOrElse();
      f.currentTxn = rightTxn;
      if (!f.reserve(2, 4)) {
        return f.reserveFailed();
      }
      f.pushR(leftTxn);
      f.pushR(right);
      f.pushR(outer);
      f.pushW(1); // phase 1 = right
      f.pushInfo(FRAME);
      return Stm.enterNullaryAction(f, right);
    }
    StmTxn rightTxn = f.currentTxn;
    // Left reads were merged on the phase-0→1 switch; merge again is idempotent.
    outer.mergeReads(leftTxn);
    if (rightTxn != null) {
      outer.mergeReads(rightTxn);
    }
    outer.requestRetry();
    f.currentTxn = outer;
    f.raised = new HsException(HsException.STM_RETRY, null);
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
