// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;

/**
 * Shared {@code catchSTM#} operations (Goal 0028 R5).
 *
 * <p>Pinned semantics ({@code rts/PrimOps.cmm} {@code stg_catch_stm_frame} /
 * {@code stg_catchSTMzh}, {@code rts/Exception.cmm} {@code CATCH_STM_FRAME},
 * {@code rts/STM.c} {@code stmAbortTransaction}, {@code rts/Schedule.c} retry
 * walk, {@code rts/RaiseAsync.c}): the protected action runs in a child
 * transaction; its normal return validates-and-merges under the ordered TVar
 * locks ({@link StmTxn#commitChildEx}), re-running under a fresh child on a
 * stale child and taking the explicit outer-restart path
 * ({@link #restartOuter}) when an ancestor is invalid (HIGH1); a synchronous
 * exception aborts the child (reads retained in the parent, writes discarded)
 * and invokes the handler in the parent transaction; {@code retry#} and
 * asynchronous delivery bypass the handler with abort/read-retention still
 * applying.
 */
public final class StmCatchOps {
  private StmCatchOps() {}

  /**
   * Abort a {@code catchSTM#} child into its parent: retain the child's reads
   * in the parent ({@link StmTxn#mergeReads}, the {@code stmAbortTransaction}
   * nested case in {@code rts/STM.c}) and discard the child's writes by
   * dropping the child. Null-safe on both sides for the async-bypass walk.
   */
  public static void abortChild(StmTxn parent, StmTxn child) {
    if (parent != null && child != null) {
      parent.mergeReads(child);
    }
  }

  /**
   * Re-run the protected action under a fresh child (pinned
   * {@code stg_catch_stm_frame} commit-failure arm): install
   * {@code parent.beginOrElse()}, re-push the {@code catchSTM#} frame
   * (parent/action/handler, so no live Haskell state rests only in Java
   * locals), and enter the action. Returns the enter status (the bounce).
   */
  public static int rerun(Fiber f, StmTxn parent, Object action, Object handler) {
    StmTxn fresh = parent.beginOrElse();
    f.currentTxn = fresh;
    if (!f.reserve(1, 4)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushR(handler);
    f.pushInfo(CatchStmFrame.frame());
    return Stm.enterNullaryAction(f, action);
  }

  /**
   * Outer restart for an invalid ancestor (Goal 0028 R5 HIGH1). The
   * {@code catchSTM#} frame was already popped by the caller; unwind the
   * Haskell stack to the enclosing {@code ATOMICALLY} frame, discard the
   * whole stale nest (no merge, no read retention — the snapshots are
   * stale, not merely unmerged), install a fresh top-level transaction,
   * re-push the atomically frame, and enter its action from scratch. The
   * stale protected result in {@code r[0]} is discarded with the nest.
   *
   * <p>Each intermediate frame is unwound with the rollback appropriate to
   * its type (R5FIX2; the established per-frame pattern of
   * {@link AsyncUnwind}): {@link MaskFrame} restores its saved mask,
   * {@link CatchFrame} restores its saved mask and drops its handler
   * WITHOUT installing it (the STM_RETRY bypass arm — the nest is stale,
   * not raising), {@link ThunkUpdate} reverts its blackhole (owner
   * cleared, waiters woken to retry enter — the discard idiom of
   * {@link Fiber#revertOwnedBlackholes}), nested {@code orElse} /
   * {@code catchSTM#} frames are discarded WITHOUT read retention (their
   * snapshots are stale, so merging would poison the restart), and
   * pure-data frames (Haskell calls, apply, profile, capture) are popped
   * by their declared {@link Info#wordSlots}/{@link Info#refSlots}.
   * Spilled segments are restored through {@link UnderflowFrame}. Runs
   * synchronously inside the current block with no scheduler escape: no
   * live Haskell state rests only in Java locals across a safe point, and
   * no STM watches exist on this path (the stale nest never parked — a
   * park BLOCKs instead of returning here). Faults loudly when no
   * enclosing atomically frame exists.
   */
  public static int restartOuter(Fiber f) {
    while (true) {
      if (f.stackDepthRefs() <= 0) {
        return f.fault("catchSTM outer restart without atomically#");
      }
      Info top = f.topInfo();
      if (top == AtomicallyFrame.frame()) {
        break;
      }
      if (top == UnderflowFrame.frame()) {
        f.popR(); // Info
        Object raw = f.popR();
        if (!(raw instanceof Fiber.SavedSegment prev)) {
          return f.fault("catchSTM outer restart: UNDERFLOW without SavedSegment");
        }
        f.restoreSegment(prev);
        continue;
      }
      if (top.kind == Abi.STOP) {
        return f.fault("catchSTM outer restart without atomically#");
      }
      if (top == MaskFrame.frame()) {
        // Roll back the mask# transition: the re-entered action replays
        // the masking from the ambient mask (mirrors MaskFrame run/unwind).
        f.popR(); // Info
        f.mask = (int) f.popW();
        continue;
      }
      if (top == CatchFrame.frame()) {
        // catch# inside the discarded nest: restore the saved mask and
        // drop the handler WITHOUT installing it (mirrors the STM_RETRY
        // bypass arm of CatchFrame.unwind).
        f.popR(); // Info
        f.popR(); // handler (discarded, never installed)
        f.mask = (int) f.popW();
        continue;
      }
      if (top == ThunkUpdate.frame()) {
        // The discarded evaluation never completes: revert the blackhole
        // so the re-entered action re-forces the thunk from scratch, and
        // wake waiters so none is stranded (mirrors the null-raise arm of
        // ThunkUpdate.unwind and Fiber.revertOwnedBlackholes).
        f.popR(); // Info
        Object raw = f.popR();
        if (!(raw instanceof Thunk thunk)) {
          return f.fault("catchSTM outer restart: UPDATE without Thunk");
        }
        thunk.revertBlackhole();
        continue;
      }
      if (top == CatchRetryFrame.frame()) {
        // orElse inside the stale nest: discard WITHOUT read retention —
        // the snapshots are stale, so mergeReads would poison the restart.
        // Layout: leftChild, right, outer, phase(w), Info.
        f.popR(); // Info
        f.popW(); // phase
        f.popR(); // outer
        f.popR(); // right
        f.popR(); // leftTxn
        continue;
      }
      if (top == CatchStmFrame.frame()) {
        // Nested catchSTM# inside the stale nest: discard WITHOUT
        // abortChild read retention (stale). Layout: parent, action,
        // handler, Info.
        f.popR(); // Info
        f.popR(); // handler
        f.popR(); // action
        f.popR(); // parentTxn
        continue;
      }
      f.popR(); // Info
      for (int i = 0; i < top.wordSlots; i++) {
        f.popW();
      }
      for (int i = 0; i < top.refSlots; i++) {
        f.popR();
      }
    }
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    f.currentTxn = new StmTxn(new ArrayList<>());
    if (!f.reserve(1, 3)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushInfo(AtomicallyFrame.frame());
    return Stm.enterNullaryAction(f, action);
  }

  /**
   * Invoke the {@code catchSTM#} handler with the caught exception (pinned
   * {@code CATCH_STM_FRAME} raise arm in {@code rts/Exception.cmm}). The
   * handler is {@code \e s -> ...} (formal 2), so — exactly like the
   * {@code catch#} trampoline (ADR 0018 §4 VD-1b) — the marker-only void frame
   * is pushed BEFORE the lane apply and the apply's status is returned.
   *
   * <p>Unlike {@link CatchFrame#unwind}, the fiber mask is NOT touched: there
   * is no normal-catch mask transition on this path.
   */
  public static int enterHandler(Fiber f, Object handler, HsException raised) {
    Object ex = CatchFrame.handlerArgument(raised);
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    if (!f.reserve(0, 1)) {
      return f.reserveFailed();
    }
    f.pushInfo(ApplyFrame.voidFrame());
    return Apply.applyRef(f, handler, ex);
  }
}
