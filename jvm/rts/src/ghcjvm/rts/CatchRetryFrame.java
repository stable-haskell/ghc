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
   * Wave 29E fast-mode flag, committed on (w271-s3a): completes the
   * w263b-02 retirement {@link Scheduler#isFastRuntime} already folded;
   * see the matching note in {@link MVar}. Checking fibers always bounce
   * so they keep exercising the exact frame + {@code Dispatcher} extent
   * verification.
   */
  private static final boolean FAST_RUNTIME = true;

  private static final CatchRetryFrame CODE = new CatchRetryFrame();
  /** Stack: leftChild, right, outer, phase(w), Info. */
  // Both alternatives return one boxed value. See Note [Boxed STM return extent] in AtomicallyFrame.
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<catchRetry>", 0, 1, 1, 3);

  public static Info frame() {
    return FRAME;
  }

  /** Cold return-path refusal: no live transaction under the frame. */
  private static int faultNoTxn(Fiber f) {
    return f.fault("catchRetry return without txn");
  }

  /** Cold unwind-path refusals: no outer transaction, bad phase, no left txn. */
  private static int faultNoOuter(Fiber f) {
    return f.fault("catchRetry unwind without outer txn");
  }

  private static int faultBadPhase(Fiber f) {
    return f.fault("catchRetry unwind with bad phase");
  }

  private static int faultNoLeftTxn(Fiber f) {
    return f.fault("catchRetry unwind without left txn");
  }

  /**
   * Cold phase-0 to phase-1 transition (See Note [B3 Compact-Frame Hot-Path Budget]): retains the left-branch reads,
   * opens the right child, and re-pushes this frame in phase 1. Only the
   * retry unwind takes this leg; the synchronous return never allocates
   * here.
   */
  private static int enterRight(Fiber f, StmTxn outer, StmTxn leftTxn, Object right) {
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

  /**
   * Cold both-branches-retried park (see the Note above): merges both read
   * sets idempotently into the outer, requests the outer retry, and raises
   * {@code STM_RETRY} to the enclosing {@code atomically#} frame.
   *
   * <p>W293 allocation slimming: the retry is raised through the shared
   * immutable {@link HsException#STM_RETRY_SHARED} carrier (the same
   * instance {@link Stm} raises on every {@code retry#}) instead of one
   * fresh wrapper per both-branches park; consumers match on the tag only
   * and clear {@code f.raised} without mutating the carrier, so verdicts
   * are unchanged.
   */
  private static int parkBoth(Fiber f, StmTxn outer, StmTxn leftTxn) {
    StmTxn rightTxn = f.currentTxn;
    // Left reads were merged on the phase-0→1 switch; merge again is idempotent.
    outer.mergeReads(leftTxn);
    if (rightTxn != null) {
      outer.mergeReads(rightTxn);
    }
    outer.requestRetry();
    f.currentTxn = outer;
    f.raised = HsException.STM_RETRY_SHARED;
    return Abi.RAISE;
  }

  /**
   * Shared synchronous-return leg of {@link #run} and {@link #finishInline}
   * (W293 fused pops): the frame top is Info+phase (one fused
   * {@code popWordFrame}, superseding the popR+popW pair and its second
   * causal truncate), then the outer transaction, then the discarded
   * right+leftTxn pair in one fused {@code popRefFrame}. Merges the child
   * into the outer exactly like the old duplicated legs; returns
   * {@link Abi#RETURN} on a clean merge or the {@code faultNoTxn} verdict.
   */
  private static int popAndMerge(Fiber f) {
    f.popWordFrame(); // Info + phase (phase is dead on the return leg)
    StmTxn outer = (StmTxn) f.popR();
    f.popRefFrame(); // right + leftTxn (reads merge through outer.mergeChild)
    StmTxn child = f.currentTxn;
    if (outer == null || child == null) {
      return faultNoTxn(f);
    }
    outer.mergeChild(child);
    f.currentTxn = outer;
    return Abi.RETURN;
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
    return popAndMerge(f);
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
    int merged = popAndMerge(f);
    if (merged != Abi.RETURN) {
      return merged;
    }
    // Same no-async-throw gate as AtomicallyFrame.finishInline (see the Note
    // above): skips the virtual hasPendingAsync call while no throwTo was
    // ever queued.
    if (AtomicallyFrame.hasArmedAsync(f)) {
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
    // W304: validate the frame geometry before any leg dereferences it,
    // mirroring CatchStmFrame.unwind's no-parent fault. The old casts let
    // a null/corrupt outer slot escape as an NPE in mergeReads on the
    // retry legs (or silently null currentTxn on the non-retry leg), and
    // any corrupt phase word parked as phase-1.
    Object outerRaw = f.popR();
    Object right = f.popR();
    Object leftRaw = f.popR();
    if (!(outerRaw instanceof StmTxn outer)) {
      return faultNoOuter(f);
    }
    if (phase != 0 && phase != 1) {
      return faultBadPhase(f);
    }
    // W293: every retry# raises the shared carrier, so the identity leg
    // answers the steady state without the tag-string comparison; a fresh
    // STM_RETRY-tagged carrier still matches through the equals fallback.
    HsException raised = f.raised;
    if (raised == null
        || (raised != HsException.STM_RETRY_SHARED
            && !HsException.STM_RETRY.equals(raised.tag()))) {
      // D-050: a non-retry exception abandons the child like the async
      // walk (AsyncUnwind CatchRetryFrame arm): retain the child's reads
      // in the outer transaction, discard its writes, then restore outer.
      StmTxn current = f.currentTxn;
      StmCatchOps.abortChild(outer, current);
      f.currentTxn = outer;
      return Abi.RAISE;
    }
    if (!(leftRaw instanceof StmTxn leftTxn)) {
      return faultNoLeftTxn(f);
    }
    f.raised = null;
    if (phase == 0) {
      return enterRight(f, outer, leftTxn, right);
    }
    return parkBoth(f, outer, leftTxn);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }
}
