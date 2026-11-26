// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;


/**
 * ATOMICALLY frame (W1.4). On success, validates/commits {@link Fiber#currentTxn}.
 * On {@link HsException#STM_RETRY}, parks or re-runs via {@link StmTxn#finish}.
 * Nested under optional continuation / mask frames like {@link MaskFrame}.
 *
 * <p>ST4-1: a blocked retry keeps this frame (parent + action) on the Haskell
 * stack and resumes through {@link AtomicallyResume}, which re-enters
 * {@code action} under a fresh transaction.
 */
public final class AtomicallyFrame extends Code {
  private AtomicallyFrame() {}

  /**
   * Wave 29E fast-mode flag, mirroring {@link CatchFrame} (packaged runtime
   * pre-armed via {@code -Dghcjvm.fastRuntime=true}; user-FFI builds take
   * every fast path). Checking fibers always bounce so they keep exercising
   * the exact frame + {@code Dispatcher} extent verification.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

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
    f.currentTxn = StmTxn.acquire(f, StmTxn.NO_TRACE);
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
    if (out == StmTxn.Outcome.ABORTED || out == StmTxn.Outcome.CONFLICT) {
      // Conflict: re-enter the same action under a fresh transaction.
      return reenter(f, parent, action);
    }
    // RETRY from finish (retryRequested without raise): keep frame across park.
    return parkKeepingFrame(f, parent, action);
  }

  @Override
  public int unwind(Fiber f) {
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    if (f.raised == null || !HsException.STM_RETRY.equals(f.raised.tag())) {
      StmTxn txn = f.currentTxn;
      if (f.raised != null && txn != null && !txn.validate()) {
        // Pinned rts/Exception.cmm retry_pop_stack at ATOMICALLY_FRAME: an
        // exception observed under an inconsistent read set may be spurious.
        // Discard it and re-run the transaction under a fresh log instead of
        // propagating.
        // D-128: an inconsistent-read restart is not death: clear a stale
        // stack-overflow fault so the re-entered transaction is scheduled.
        f.clearStackOverflowFault();
        f.raised = null;
        return reenter(f, parent, action);
      }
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
    if (out == StmTxn.Outcome.RETRY) {
      return parkKeepingFrame(f, parent, action);
    }
    if (out == StmTxn.Outcome.CONFLICT) {
      // ST4-3: read-set changed before park — re-run, do not raise USER.
      return reenter(f, parent, action);
    }
    // Empty-read-set abort (M9). The value is blockedIndefinitelyOnSTM.
    // Target-defined timing: GHC raises that closure from resurrectThreads
    // when GC finds the thread BlockedOnSTM (rts/Schedule.c). This abort is
    // earlier, at retry# with an empty read set, before any GC.
    f.currentTxn = parent;
    f.raised = new HsException(HsException.USER, RtsExceptions.blockedIndefinitelyOnSTM());
    // Slice 4: synchronous raise site, same gate as Fiber.raise.
    CostCentreStack.stampRaiseSite(f, f.raised);
    return Abi.RAISE;
  }

  /**
   * Wave 29E: inline fast-path completion when the STM action returned
   * {@link Abi#RETURN} directly across {@code applyVoid} at exact ref-depth
   * {@code expectedDepthRefs}. If the action pushed an inner frame above
   * {@code FRAME} (for example {@code ApplyFrame.voidFrame()} from an
   * over-saturated call inside the action, or an {@code UnderflowFrame} after
   * segment spill), leaves {@code FRAME} on the stack and returns {@link
   * Abi#RETURN} so {@code Dispatcher.runInner} drives the inner frame first
   * (and then {@link #run}). If the transaction requested retry, likewise
   * leaves {@code FRAME} in place and returns {@link Abi#RETURN} so {@code
   * Dispatcher.runInner} invokes {@link #run} to park cleanly.
   *
   * <p>Otherwise pops {@code FRAME}, {@code action} and {@code parent} and
   * returns the exact status {@link #run} would return ({@code COMMITTED}
   * restore, conflict {@code reenter}, retry {@code parkKeepingFrame},
   * {@code FAULT}), except that a clean commit with no armed async delivery
   * and remaining fuel returns {@link Integer#MIN_VALUE} so generated code
   * can resume a non-tail continuation inline instead of bouncing through
   * {@code Dispatcher}.
   */
  public static int finishInline(Fiber f, int expectedDepthRefs) {
    if (f.stackDepthRefs() != expectedDepthRefs || f.topInfo() != FRAME) {
      return Abi.RETURN;
    }
    StmTxn txn = f.currentTxn;
    if (txn != null && txn.retryRequested()) {
      return Abi.RETURN;
    }
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    if (txn == null) {
      return f.fault("atomically return without currentTxn");
    }
    StmTxn.Outcome out = txn.finish(f, false);
    if (out == StmTxn.Outcome.COMMITTED) {
      f.currentTxn = parent;
      if (f.pollFlags != 0 || f.hasPendingAsync()) {
        f.fuel = 0L;
        return Abi.RETURN;
      }
      if (FAST_RUNTIME && !f.checking && --f.fuel > 0) {
        return Integer.MIN_VALUE;
      }
      return Abi.RETURN;
    }
    if (out == StmTxn.Outcome.ABORTED || out == StmTxn.Outcome.CONFLICT) {
      // Conflict: re-enter the same action under a fresh transaction.
      return reenter(f, parent, action);
    }
    // RETRY from finish (retryRequested without raise): keep frame across park.
    return parkKeepingFrame(f, parent, action);
  }

  /** Re-push this frame and enter {@code action} under a fresh transaction. */
  private static int reenter(Fiber f, StmTxn parent, Object action) {
    f.currentTxn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    if (!f.reserve(1, 3)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushInfo(FRAME);
    return Stm.enterNullaryAction(f, action);
  }

  /**
   * ST4-1: re-push parent/action/frame, clear harness resume, and install
   * {@link AtomicallyResume} so wake re-runs the transaction from scratch.
   */
  private static int parkKeepingFrame(Fiber f, StmTxn parent, Object action) {
    Stm.clearResume(f);
    f.currentTxn = parent;
    if (!f.reserve(1, 3)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushInfo(FRAME);
    f.next = AtomicallyResume.frame();
    return Abi.BLOCK;
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
