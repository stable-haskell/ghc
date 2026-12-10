// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Action-only seed for an asynchronously suspended atomically computation.
 * Pinned RaiseAsync replaces the aborted transaction's residual stack with
 * a fresh atomically(action) call before continuing to enclosing UPDATEs.
 *
 * <p>The singleton Code captures no guest state. The action lives in one
 * declared explicit reference slot below the Info, so ordinary frame snapshots
 * and semantic-root tracing retain it. No original transaction context is
 * captured: a resumer's current transaction supplies the parent on entry.
 * This is an internal frame, not the retry-specific AtomicallyResume layout.
 * This fixes outer ATOMICALLY recovery only: CatchRetry child-read retention
 * and nested UPDATEs straddling child frames remain unresolved.
 */
final class AtomicallyRestartFrame extends Code {
  private AtomicallyRestartFrame() {}

  private static final AtomicallyRestartFrame CODE = new AtomicallyRestartFrame();
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically-restart>", 0, 0, 0, 1);

  static Info frame() {
    return FRAME;
  }

  /**
   * Shared push-then-enter tail (See Note [B3 Compact-Frame Hot-Path Budget]
   * in {@link AnnotateStackFrame}): one outline point for the resume entry so
   * {@link #run} stays a pop plus a single delegate call.
   */
  static int enterFresh(Fiber f, Object action) {
    // pushInternal reserves before changing currentTxn, so a failed reserve
    // leaves the resumer's parent intact and follows the existing reserve
    // status. Internal only: the resumer's transaction supplies the parent,
    // so the Haskell-level nested-atomically check must not fire here.
    if (!AtomicallyFrame.pushInternal(f, action)) {
      return f.reserveFailed();
    }
    return Stm.enterNullaryAction(f, action);
  }

  @Override
  public int run(int label, Fiber f) {
    f.popR(); // Info
    Object action = f.popR();
    return enterFresh(f, action);
  }

  @Override
  public int unwind(Fiber f) {
    f.popR(); // Info
    f.popR(); // action
    return Abi.RAISE;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
