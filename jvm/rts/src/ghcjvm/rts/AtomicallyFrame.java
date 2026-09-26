// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * ATOMICALLY frame (W1.4). On success, validates/commits {@link Fiber#currentTxn}.
 * On {@link HsException#STM_RETRY}, parks or aborts via {@link StmTxn#finish}.
 * Nested under optional continuation / mask frames like {@link MaskFrame}.
 */
public final class AtomicallyFrame extends Code {
  private AtomicallyFrame() {}

  private static final AtomicallyFrame CODE = new AtomicallyFrame();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically>", 0, 0, 0, 2);

  public static Info frame() {
    return FRAME;
  }

  /**
   * Install a fresh transaction and this frame. Stack (bottom→top): parentTxn,
   * action, Info. Caller enters {@code action} afterward.
   */
  public static boolean push(Fiber f, Object action) {
    if (!f.reserve(1, 3)) {
      return false;
    }
    StmTxn parent = f.currentTxn;
    f.currentTxn = new StmTxn(new ArrayList<>());
    f.pushR(parent);
    f.pushR(action);
    f.pushInfo(FRAME);
    return true;
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    StmTxn txn = f.currentTxn;
    if (txn == null) {
      return f.fault("atomically return without currentTxn");
    }
    StmTxn.Outcome out = txn.finish(f, false);
    if (out == StmTxn.Outcome.COMMITTED) {
      f.currentTxn = parent;
      return Abi.RETURN;
    }
    if (out == StmTxn.Outcome.ABORTED) {
      // Conflict: re-enter the same action under a fresh transaction.
      f.currentTxn = new StmTxn(new ArrayList<>());
      if (!f.reserve(1, 3)) {
        return f.reserveFailed();
      }
      f.pushR(parent);
      f.pushR(action);
      f.pushInfo(FRAME);
      return Stm.enterNullaryAction(f, action);
    }
    // RETRY: finish already parked watches; restore parent for the outer context.
    f.currentTxn = parent;
    f.next = ContinueResume.frame();
    f.stmResumeBody =
        t -> {
          /* harness-shaped; compiled resume re-enters via scheduler + action */
        };
    return Abi.BLOCK;
  }

  @Override
  public int unwind(Fiber f) {
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    if (f.raised == null || !HsException.STM_RETRY.equals(f.raised.tag())) {
      f.currentTxn = parent;
      return Abi.RAISE;
    }
    f.raised = null;
    StmTxn txn = f.currentTxn;
    if (txn == null) {
      return f.fault("stmRetry without currentTxn");
    }
    txn.requestRetry();
    StmTxn.Outcome out = txn.finish(f, true);
    f.currentTxn = parent;
    if (out == StmTxn.Outcome.RETRY) {
      f.next = ContinueResume.frame();
      final Object act = action;
      final StmTxn p = parent;
      f.stmResumeBody =
          t -> {
            f.currentTxn = p;
            // Harness path only; compiled wake uses ContinueResume into re-push.
          };
      return Abi.BLOCK;
    }
    // Empty-read-set abort (M9): surface as a user exception.
    f.raised = new HsException(HsException.USER, null);
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
