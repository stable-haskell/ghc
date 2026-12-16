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
   * Wave 29E fast-mode flag, committed on (w271-s3a): completes the
   * w263b-02 retirement {@link Scheduler#isFastRuntime} already folded;
   * see the matching note in {@link MVar}. Checking fibers always bounce
   * so they keep exercising the exact frame + {@code Dispatcher} extent
   * verification.
   */
  private static final boolean FAST_RUNTIME = true;

  private static final AtomicallyFrame CODE = new AtomicallyFrame();
  // Note [Boxed STM return extent]
  // The result of atomically# is levity-polymorphic but always boxed.
  // Both frame variants receive r[0] across a dispatcher bounce. Its
  // lifetime extends through commit and the return to the caller.
  private static final Info FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically>", 0, 1, 0, 2);

  /*
   * Note [Slice-B Pap-Free Lazy Atomically Frame]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A single-use {@code [VOID]} {@code atomically#} action closing over at
   * most 2 reference lanes and zero word lanes rides {@link #LAZY2_FRAME}
   * instead of {@link #FRAME}: bottom-to-top {@code parentTxn}, the packed
   * word, captures {@code c0}/{@code c1} (null below the count), and the
   * action's linked entry-block {@link Info} (1W4R, same {@link #CODE}
   * singleton, so the precomputed {@link Info#unwindKind} stays {@link
   * Info#UNWIND_SPECIAL} and every code-dispatched walk reaches this class).
   * The packed word carries {@code freeCount} in the low byte and the
   * phase-1 Pap {@code arityLeft} above it; both are codegen-provided and
   * re-verified on materialization. No heap {@link Pap} is ever stored in
   * the frame and none is allocated on the hot commit path: the synchronous
   * {@code RETURN} completes through {@link #finishInlineLazy2} with the
   * captures discarded unread. Only the cold legs (conflict re-entry, retry
   * park, async abort, stack unwind) materialize an equal {@link Pap} via
   * {@link #materializeLazyPap} — the same raw {@code C0}/{@code R1}/{@code
   * R2} constructors (same entry, same captures, same arity, canonical
   * descriptor and all-reference reps) the phase-1 flat path would have
   * built — and then run the exact standard-frame body with it. Fail-closed:
   * a null/non-{@code FUNCTION} entry, a count outside {@code 0..2}, or a
   * failed reservation returns {@code false} (or faults) with no partial
   * frame, so the materialized-{@code Pap} path is always available.
   *
   * <p>Generality: the admission budget is capture-shape only (at most 2
   * references, zero words, local {@code [VOID]} direct closure) — no
   * workload, account, or benchmark identity anywhere on this path
   * (INV-QUAL-006). Actions outside the budget keep the exact {@link #FRAME}
   * path bit for bit.
   *
   * <p>Residual (documented, not fixed here): boundary walks keyed on {@link
   * #FRAME} identity outside this slice do not name the lazy sibling. {@code
   * StackCapture}'s capture barrier treats it as a generic return point
   * (same declared slots, so decoding stays exact and code-dispatched
   * resume runs this class's legs), and {@code StmCatchOps.restartOuter}'s
   * boundary scan faults loudly instead of restarting, both only when a
   * prompt/catchSTM# sits inside a lazy-shaped action. A future slice should
   * rewire those two sites to {@link #isFrame}.
   */
  private static final Info LAZY2_FRAME =
      Info.block(CODE, 0, Abi.RETURN_POINT, "<atomically-lazy2>", 0, 1, 1, 4);

  public static Info frame() {
    return FRAME;
  }

  /** The Pap-free lazy sibling of {@link #frame()} (see the Note above). */
  public static Info lazy2Frame() {
    return LAZY2_FRAME;
  }

  /**
   * Exact atomically identity: the standard frame or the lazy sibling, nothing
   * else. Async unwind delegates either geometry to this {@code code}'s
   * legs, so no async delivery ever observes a partial frame.
   */
  public static boolean isFrame(Info info) {
    return info == FRAME || info == LAZY2_FRAME;
  }

  /**
   * Shared armed-async probe (See Note [B3 Compact-Frame Hot-Path Budget] in
   * {@link AnnotateStackFrame}): one hoisted {@code pollFlags} + {@code
   * RtsSwitchPoints.isNoAsyncThrow} gate so the inline commit paths skip the
   * virtual {@code hasPendingAsync} call while no {@code throwTo} was ever
   * queued — the exact {@link CatchFrame} verdict, shared instead of
   * repeated at each call site.
   */
  static boolean hasArmedAsync(Fiber f) {
    return f.pollFlags != 0 || (!RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync());
  }

  /** Cold commit-path refusal: return with no current transaction. */
  private static int faultNoTxn(Fiber f) {
    return f.fault("atomically return without currentTxn");
  }

  /** Cold retry-path refusal: {@code retry#} observed with no transaction. */
  private static int faultRetryWithoutTxn(Fiber f) {
    return f.fault("stmRetry without currentTxn");
  }

  /** Cold lazy-leg refusal: the packed entry/captures failed to materialize. */
  private static int faultMaterialize(Fiber f) {
    return f.fault("atomically lazy action failed to materialize");
  }

  /**
   * Pinned nested-transaction refusal (see {@link #push}): raise
   * {@code HsIface_nestedAtomically} as the USER placeholder and report
   * reserve-failure shape ({@code reserveFailed} reads it as RAISE), so the
   * dispatcher unwinds through the enclosing transaction exactly like the
   * native {@code stg_raisezh} from {@code stg_atomicallyzh}. Cold: one
   * allocation, off every commit path.
   */
  private static boolean raiseNested(Fiber f) {
    f.raised = new HsException(HsException.USER, RtsExceptions.nestedAtomically());
    CostCentreStack.stampRaiseSite(f, f.raised);
    return false;
  }

  /**
   * Install a fresh transaction and this frame. Stack (bottom→top): parentTxn,
   * action, Info. Caller enters {@code action} afterward.
   *
   * <p>Nested {@code atomically#} refuses BEFORE reserving (pinned
   * {@code rts/PrimOps.cmm} {@code stg_atomicallyzh}: a live transaction is
   * raised on, never nested): {@link #raiseNested} records the USER
   * placeholder raise and {@code false} makes the generated caller return
   * {@code reserveFailed()} (= RAISE here) for the dispatcher unwind. The
   * enclosing transaction is untouched by the refusal itself; its own frame
   * unwind leg aborts/restores it as for any raised exception.
   */
  public static boolean push(Fiber f, Object action) {
    if (f.currentTxn != null) {
      return raiseNested(f);
    }
    return pushInternal(f, action);
  }

  /**
   * Unchecked push for internal restart entries only
   * ({@link AtomicallyRestartFrame}): the resumer's transaction supplies the
   * parent by design there, so the Haskell-level nested check must not fire.
   * Never call from the {@code atomically#} primop lowering.
   */
  static boolean pushInternal(Fiber f, Object action) {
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

  /**
   * Slice B fused lazy push: the {@link #LAZY2_FRAME} frame (1W4R payload
   * plus the {@link Info} itself, recording on the special stack like {@link
   * #FRAME}) under ONE atomic {@code reserve(1, 5)}. Either the whole frame
   * lands or nothing does, exactly like {@link #push}. See Note [Slice-B
   * Pap-Free Lazy Atomically Frame].
   *
   * @param actionEntry the action's linked entry-block {@link Info} (its
   *     {@code b<label>$direct} worker runs it on every path; the cold legs
   *     materialize the {@link Pap} from it plus the captures below).
   * @param c0 the first captured reference lane (null when {@code freeCount}
   *     is below the lane).
   * @param c1 the second captured reference lane (null when {@code freeCount}
   *     is below the lane).
   * @param freeCount the live reference captures ({@code 0..2}).
   * @param arityLeft the phase-1 Pap arity for the cold materialization.
   */
  public static boolean pushLazy2(
      Fiber f, Info actionEntry, Object c0, Object c1, int freeCount, int arityLeft) {
    // Same pinned nested refusal as {@link #push}, before any shape check:
    // the primop raises on a live transaction regardless of action shape.
    if (f.currentTxn != null) {
      return raiseNested(f);
    }
    if (actionEntry == null || actionEntry.kind != Abi.FUNCTION) {
      return false;
    }
    if (freeCount < 0 || freeCount > 2 || arityLeft < 0) {
      return false;
    }
    if (!f.reserve(1, 5)) {
      return false;
    }
    StmTxn parent = f.currentTxn;
    f.currentTxn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    f.pushR(parent);
    f.pushW((((long) arityLeft) << 8) | (freeCount & 0xFFL));
    int p = f.rsp;
    Object[] rs = f.rs;
    rs[p] = c0;
    rs[p + 1] = c1;
    rs[p + 2] = actionEntry;
    f.rsp = p + 3;
    f.pushInfo(LAZY2_FRAME);
    return true;
  }

  /** Low byte of the {@link #LAZY2_FRAME} packed word: live ref captures. */
  static int lazyFreeCountOf(long packed) {
    return (int) (packed & 0xFFL);
  }

  /** Upper bits of the {@link #LAZY2_FRAME} packed word: Pap arity. */
  static int lazyArityLeftOf(long packed) {
    return (int) ((packed >>> 8) & 0xFFFFFFL);
  }

  /**
   * Slice B cold Pap materialization for {@link #LAZY2_FRAME} (conflict
   * re-entry, retry park, async abort, stack unwind): the same raw {@code
   * C0}/{@code R1}/{@code R2} constructors (same entry, same captures, same
   * arity, canonical descriptor and all-reference reps) the phase-1 flat
   * {@code Pap.of*} path builds, mirroring {@code
   * CatchFrame.Compiled#materializeLazyPap}. Runs only off the hot commit
   * path, so the synchronous commit never allocates. Returns {@code null}
   * (fail-closed) when the count is outside the {@code 0..2} budget or the
   * entry is not a function.
   */
  static Object materializeLazyPap(
      Info actionEntry, Object c0, Object c1, int freeCount, int arityLeft) {
    if (actionEntry == null || actionEntry.kind != Abi.FUNCTION || arityLeft < 0) {
      return null;
    }
    if (freeCount == 0) {
      return new Pap.C0(actionEntry, arityLeft);
    } else if (freeCount == 1) {
      return new Pap.R1(actionEntry, c0, arityLeft);
    } else if (freeCount == 2) {
      return new Pap.R2(actionEntry, c0, c1, arityLeft);
    } else {
      return null;
    }
  }

  @Override
  public int run(int label, Fiber f) {
    // Slice B: unwrap either geometry (the lazy leg materializes the Pap —
    // the only allocation on this cold path), then run the shared body.
    if (f.topInfo() == LAZY2_FRAME) {
      f.popR(); // Info
      Info entry = (Info) f.popR();
      Object c1 = f.popR();
      Object c0 = f.popR();
      StmTxn parent = (StmTxn) f.popR();
      long packed = f.popW();
      f.dropTopSpecialIf(LAZY2_FRAME);
      Object action = materializeLazyPap(
          entry, c0, c1, lazyFreeCountOf(packed), lazyArityLeftOf(packed));
      if (action == null) {
        return faultMaterialize(f);
      }
      return runCold(f, parent, action);
    }
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    f.dropTopSpecialIf(FRAME);
    return runCold(f, parent, action);
  }

  /**
   * Shared commit body for {@link #run} over either geometry: {@code parent}
   * and the materialized {@code action} are already unwrapped. Popping the
   * frame drops its stale side-stack entry (see {@link Fiber#dropTopSpecialIf}),
   * so the next special push in a catch-heavy nest retakes the straight-line
   * append instead of funneling into {@code noteSpecialPushCold}.
   */
  private static int runCold(Fiber f, StmTxn parent, Object action) {
    StmTxn txn = f.currentTxn;
    if (txn == null) {
      return faultNoTxn(f);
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
    // Slice B: unwrap either geometry first (cold materialization only for
    // the lazy leg), then run the shared raise body below.
    StmTxn parent;
    Object action;
    if (f.topInfo() == LAZY2_FRAME) {
      f.popR(); // Info
      Info entry = (Info) f.popR();
      Object c1 = f.popR();
      Object c0 = f.popR();
      parent = (StmTxn) f.popR();
      long packed = f.popW();
      f.dropTopSpecialIf(LAZY2_FRAME);
      action = materializeLazyPap(
          entry, c0, c1, lazyFreeCountOf(packed), lazyArityLeftOf(packed));
      if (action == null) {
        return faultMaterialize(f);
      }
    } else {
      f.popR(); // Info
      action = f.popR();
      parent = (StmTxn) f.popR();
      f.dropTopSpecialIf(FRAME);
    }
    if (f.raised == null || !HsException.STM_RETRY.equals(f.raised.tag())) {
      StmTxn txn = f.currentTxn;
      // w274-s3b (stm055): the nested-atomically raise is deterministic — it
      // depends only on a live transaction existing, never on read values —
      // so it can never be a spurious stale-read exception. Discarding it
      // under an inconsistent read set re-enters the action, which re-raises
      // it forever (or, once a read lands, commits a value the pinned
      // stg_atomicallyzh raise forbids: exit 0 where 1 is owed). Propagate
      // it like any consistent-read raise.
      if (f.raised != null && txn != null && !txn.validate()
          && f.raised.payload() != RtsExceptions.nestedAtomically()) {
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
      return faultRetryWithoutTxn(f);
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
    f.dropTopSpecialIf(FRAME);
    if (txn == null) {
      return faultNoTxn(f);
    }
    StmTxn.Outcome out = txn.finish(f, false);
    if (out == StmTxn.Outcome.COMMITTED) {
      f.currentTxn = parent;
      // Post-G/H phase attribution: dispatcher-bypass inline commit.
      RtsCounters.bumpStmDirectCommit();
      // Slice B: the queued-async probe rides behind the no-async-throw
      // switchpoint (same shape as MaskFrame.finishInline): verdict-identical,
      // skips the virtual isEmpty call while no throwTo was ever queued.
      if (hasArmedAsync(f)) {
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

  /**
   * Slice B: inline fast-path completion for a {@link #LAZY2_FRAME} frame
   * whose action returned {@link Abi#RETURN} directly at {@code
   * expectedDepthRefs}. Pops the lazy frame unread — no handler {@link Pap}
   * is ever materialized on the normal path — drops its stale side-stack
   * entry, and runs the exact {@link #finishInline} async/fuel verdict
   * (commit restores, conflict re-enters, retry parks, {@code FAULT} faults).
   * Conflict/retry legs materialize the Pap from the entry plus captures
   * first (the only allocation on those cold paths).
   */
  public static int finishInlineLazy2(Fiber f, int expectedDepthRefs) {
    if (f.stackDepthRefs() != expectedDepthRefs || f.topInfo() != LAZY2_FRAME) {
      return Abi.RETURN;
    }
    StmTxn txn = f.currentTxn;
    if (txn != null && txn.retryRequested()) {
      return Abi.RETURN;
    }
    f.popR(); // Info
    Info entry = (Info) f.popR();
    Object c1 = f.popR();
    Object c0 = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    long packed = f.popW();
    f.dropTopSpecialIf(LAZY2_FRAME);
    if (txn == null) {
      return faultNoTxn(f);
    }
    StmTxn.Outcome out = txn.finish(f, false);
    if (out == StmTxn.Outcome.COMMITTED) {
      f.currentTxn = parent;
      // Post-G/H phase attribution: dispatcher-bypass inline commit.
      RtsCounters.bumpStmDirectCommit();
      // Slice B: same no-async-throw gate as finishInline above.
      if (hasArmedAsync(f)) {
        f.fuel = 0L;
        return Abi.RETURN;
      }
      if (FAST_RUNTIME && !f.checking && --f.fuel > 0) {
        return Integer.MIN_VALUE;
      }
      return Abi.RETURN;
    }
    Object action = materializeLazyPap(
        entry, c0, c1, lazyFreeCountOf(packed), lazyArityLeftOf(packed));
    if (action == null) {
      return faultMaterialize(f);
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
    // Reserve before acquiring: a failed reserve must leave the parent
    // transaction installed (see AtomicallyRestartFrame.enterFresh).
    if (!f.reserve(1, 3)) {
      return f.reserveFailed();
    }
    f.currentTxn = StmTxn.acquire(f, StmTxn.NO_TRACE);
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
