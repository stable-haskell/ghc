// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * CATCH_STM / {@code catchSTM#} frame (Goal 0028 R5). Runs the protected
 * action under a child transaction; on normal return validates-and-merges
 * ({@link StmTxn#commitChildEx}), re-running the action under a fresh child
 * on a stale CHILD, and taking the explicit outer-restart path
 * ({@link StmCatchOps#restartOuter}) when an ANCESTOR is invalid (HIGH1:
 * fresh children would inherit the same stale reads forever). A synchronous
 * exception aborts the child (reads retained in the parent, writes discarded)
 * and invokes the handler in the parent transaction WITHOUT the normal-catch
 * mask transition. {@code retry#} and asynchronous delivery bypass the handler
 * (abort/read-retention still apply).
 *
 * <p>Stack (bottom→top): parentTxn, action, handler, Info. Forwards 0W/1R:
 * the STM result in {@code r[0]} — LIFTED or UNLIFTED — passes through
 * untouched.
 */
public final class CatchStmFrame extends Code {
  private CatchStmFrame() {}

  private static final CatchStmFrame CODE = new CatchStmFrame();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<catchStm>", 0, 1, 0, 3);

  public static Info frame() {
    return FRAME;
  }

  /** Cold return-path refusal: no live transaction under the frame. */
  private static int faultNoTxn(Fiber f) {
    return f.fault("catchStm return without txn");
  }

  /** Cold unwind-path refusal: no parent transaction under the frame. */
  private static int faultNoParent(Fiber f) {
    return f.fault("catchStm unwind without parent txn");
  }

  /**
   * Shared handler-bypass predicate (See Note [B3 Compact-Frame Hot-Path Budget]): retry and asynchronous delivery
   * bypass the handler while abort/read-retention still apply on every path.
   * Hoisted so {@link #unwind} keeps one call and no tag comparison inline.
   */
  static boolean shouldBypass(Fiber f) {
    // W293: identity leg first for the shared retry carrier (every retry#
    // raises it); the tag comparison stays as the fallback for a freshly
    // constructed STM_RETRY carrier. Verdicts identical on every leg.
    HsException raised = f.raised;
    return f.deliveringAsync
        || raised == null
        || raised == HsException.STM_RETRY_SHARED
        || HsException.STM_RETRY.equals(raised.tag());
  }

  /**
   * Begin a child transaction under {@code f.currentTxn} (must be non-null)
   * and push this frame. Caller enters {@code action} afterward.
   */
  public static boolean push(Fiber f, Object action, Object handler) {
    StmTxn parent = f.currentTxn;
    if (parent == null) {
      f.fault("catchSTM# outside atomically#");
      return false;
    }
    if (!f.reserve(1, 4)) {
      return false;
    }
    StmTxn child = parent.beginOrElse();
    f.currentTxn = child;
    f.pushR(parent);
    f.pushR(action);
    f.pushR(handler);
    // Not fused pushRefFrame: the SPECIAL frame must be recorded on the
    // range-unwind side stack (pushInfoCold) or the range pre-pass
    // bulk-clears this frame without running unwind (T2411).
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // Info
    Object handler = f.popR();
    Object action = f.popR();
    // W307: the parent slot is structural payload; a torn or hand-written
    // frame must fail closed with the naming FAULT, never escape as a
    // ClassCastException into the dispatcher (INV-STACK-002).
    Object parentRaw = f.popR();
    if (!(parentRaw instanceof StmTxn parent)) {
      return faultNoTxn(f);
    }
    StmTxn child = f.currentTxn;
    if (child == null) {
      return faultNoTxn(f);
    }
    // r[0] (0W/1R result, LIFTED or UNLIFTED) passes through untouched.
    StmTxn.ChildCommit nested = parent.commitChildEx(child);
    if (nested == StmTxn.ChildCommit.MERGED) {
      f.currentTxn = parent;
      return Abi.RETURN;
    }
    if (nested == StmTxn.ChildCommit.RETRY_CHILD) {
      return StmCatchOps.rerun(f, parent, action, handler);
    }
    return StmCatchOps.restartOuter(f);
  }

  @Override
  public int unwind(Fiber f) {
    // W293 fused pops: (Info, handler) returns the handler; (action,
    // parent) returns the parent and drops the dead action slot. Two
    // fused pops with one causal truncate each replace four popR legs.
    Object handler = f.popRefFrame();
    // W307: same fail-closed parent-slot validation as run (above).
    Object parentRaw = f.popRefFrame();
    if (!(parentRaw instanceof StmTxn parent)) {
      return faultNoParent(f);
    }
    StmTxn child = f.currentTxn;
    // Retry and async bypass the handler; a null raise carries no exception
    // value to handle. Abort/read-retention still apply on every path.
    boolean bypass = shouldBypass(f);
    StmCatchOps.abortChild(parent, child);
    f.currentTxn = parent;
    if (bypass) {
      return Abi.RAISE;
    }
    return StmCatchOps.enterHandler(f, handler, f.raised);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
