// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * CATCH_RETRY / {@code orElse} frame (W1.4). Runs left under a child
 * transaction; on {@link HsException#STM_RETRY} switches to right; if both
 * retry, merges read sets into the outer and re-raises STM retry.
 */
public final class CatchRetryFrame extends Code {
  private CatchRetryFrame() {}

  /**
   * Wave 29E fast-mode flag, mirroring {@link CatchFrame} (packaged runtime
   * pre-armed via {@code -Dghcjvm.fastRuntime=true}; user-FFI builds take
   * every fast path). Checking fibers always bounce so they keep exercising
   * the exact frame + {@code Dispatcher} extent verification.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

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

  /**
   * Wave 29E: inline fast-path completion when the left branch returned
   * {@link Abi#RETURN} directly across {@code applyVoid} at exact ref-depth
   * {@code expectedDepthRefs}. If the branch pushed an inner frame above
   * {@code FRAME} (for example {@code ApplyFrame.voidFrame()} from an
   * over-saturated call inside the branch, or an {@code UnderflowFrame}
   * after segment spill), leaves {@code FRAME} on the stack and returns
   * {@link Abi#RETURN} so {@code Dispatcher.runInner} drives the inner
   * frame first (and then {@link #run}).
   *
   * <p>Otherwise pops {@code FRAME}, {@code phase}, {@code outer}, {@code
   * right} and {@code leftTxn}, merges the child into {@code outer} exactly
   * like {@link #run}, and returns {@link Integer#MIN_VALUE} when the
   * transaction merged cleanly with no armed async delivery and remaining
   * fuel (so generated code can resume a non-tail continuation inline), or
   * {@link Abi#RETURN} to bounce through {@code Dispatcher}.
   */
  public static int finishInline(Fiber f, int expectedDepthRefs) {
    if (f.stackDepthRefs() != expectedDepthRefs || f.topInfo() != FRAME) {
      return Abi.RETURN;
    }
    f.popR(); // Info
    f.popW(); // phase
    StmTxn outer = (StmTxn) f.popR();
    f.popR(); // right
    f.popR(); // leftTxn (reads merge through outer.mergeChild below)
    StmTxn child = f.currentTxn;
    if (outer == null || child == null) {
      return f.fault("catchRetry return without txn");
    }
    outer.mergeChild(child);
    f.currentTxn = outer;
    if (f.pollFlags != 0 || f.hasPendingAsync()) {
      f.fuel = 0L;
      return Abi.RETURN;
    }
    if (FAST_RUNTIME && !f.checking && --f.fuel > 0) {
      return Integer.MIN_VALUE;
    }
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
