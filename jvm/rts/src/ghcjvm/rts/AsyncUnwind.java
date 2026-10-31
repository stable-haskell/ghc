// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * Asynchronous RAISE walk (Goal 0008 raiseAsync).
 *
 * <p>Before the walk, the current instruction pointer and live registers are
 * packaged as a resume snap so they are not unique Java-local state. Frames
 * above each {@code <update>} become an {@link ApStack} restored bottom-first.
 */
public final class AsyncUnwind {
  private AsyncUnwind() {}

  public static int run(Fiber f) {
    List<ApStack.FrameSnap> accum = new ArrayList<>();
    // Suspend f.next + live registers first (spike Machine.unwind).
    accum.add(f.resumeSnap());
    while (f.stackDepthRefs() > 0) {
      Info top = f.peekTopInfo();
      if (top == null || top.code == null) {
        return f.fault("async unwind: non-Info stack top");
      }
      if (CatchFrame.isFrame(top)) {
        return top.code.unwind(f);
      }
      if (top == MaskFrame.frame()) {
        // Copy the restore frame into the suspended computation, then apply it
        // to the exceptional continuation still on the stack below (pinned
        // rts/RaiseAsync.c mask arms; same copy-then-apply shape as
        // StmCatchOps.restartOuter).
        ApStack.FrameSnap snap = f.snapAndPop(top);
        accum.add(snap);
        f.mask = (int) snap.words[0];
        continue;
      }
      if (top == ThunkUpdate.frame()) {
        f.popR(); // Info
        Object raw = f.popR();
        if (raw instanceof Thunk thunk) {
          List<ApStack.FrameSnap> chunk = new ArrayList<>(accum);
          Collections.reverse(chunk); // bottom-first
          thunk.publishApStack(new ApStack(chunk));
          accum.clear();
          accum.add(
              new ApStack.FrameSnap(Thunk.enterUpdateeFrame(), new long[0], new Object[] {thunk}));
        }
        continue;
      }
      if (top == UnderflowFrame.frame()) {
        int st = top.code.unwind(f);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      // D-002: an enclosing UPDATE must resume atomically(action), not a
      // suffix whose transaction was aborted (pinned RaiseAsync ATOMICALLY).
      if (top == AtomicallyFrame.frame()) {
        f.popR(); // Info
        Object action = f.popR();
        StmTxn parent = (StmTxn) f.popR();
        Stm.cancel(f);
        f.currentTxn = parent;
        // Discard ONLY the residual transaction suffix. AP_STACKs already
        // published at inner UPDATEs remain intact; frames below this
        // boundary are collected normally by the continuing walk. The seed
        // carries the action, never the retired transaction or its parent.
        accum.clear();
        accum.add(new ApStack.FrameSnap(
            AtomicallyRestartFrame.frame(), new long[0], new Object[] {action}));
        continue;
      }
      // orElse frames inside an atomically block: same pinned nested abort
      // as CATCH_STM (rts/RaiseAsync.c CATCH_STM/CATCH_RETRY arm,
      // rts/STM.c stmAbortTransaction nested case) — retain the live
      // child's reads in the outer transaction, discard its writes —
      // then cancel and restore outer. Neither the handler nor the
      // alternative runs on this path.
      if (top == CatchRetryFrame.frame()) {
        f.popR(); // Info
        f.popW(); // phase
        StmTxn outer = (StmTxn) f.popR();
        f.popR(); // right
        f.popR(); // leftTxn
        StmCatchOps.abortChild(outer, f.currentTxn);
        Stm.cancel(f);
        f.currentTxn = outer;
        continue;
      }
      // R5: CATCH_STM frames inside an atomically block: abort the child
      // (reads retained in the parent, writes discarded), restore the
      // parent, and continue — the handler never runs for async delivery
      // (pinned rts/RaiseAsync.c; validity is irrelevant here).
      if (top == CatchStmFrame.frame()) {
        f.popR(); // Info
        f.popR(); // handler
        f.popR(); // action
        StmTxn parent = (StmTxn) f.popR();
        StmCatchOps.abortChild(parent, f.currentTxn);
        Stm.cancel(f);
        f.currentTxn = parent;
        continue;
      }
      accum.add(f.snapAndPop(top));
    }
    f.deliveringAsync = false;
    if (f.asyncHarness != null) {
      f.asyncHarness.noteDeath(f);
    }
    return f.uncaught();
  }
}
