// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Shared {@code catchSTM#} operations (Goal 0028 R5).
 *
 * <p>B3 inline budget: See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}. The stale-nest repair faults below live in cold builders; messages
 * verbatim, verdicts unchanged.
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
   * W293 shared empty word lane for the restart seeds: both seeds carry
   * zero words, and {@link ApStack.FrameSnap#adopt} stores the array by
   * reference (resume paths only bulk-copy out of a snap, never write
   * into it — and an empty array admits no write in any case), so one
   * static instance replaces a fresh {@code new long[0]} plus its
   * defensive clone per seed.
   */
  private static final long[] EMPTY_WORDS = new long[0];

  /**
   * r0-transport seed for {@link #restartOuter} (R5R0SEED). STATIC and
   * capture-free: the completed {@code catchSTM#} result travels as the one
   * explicit frame payload (never only in a Java {@link Code} field, so it
   * stays a traced Haskell stack slot). Restores {@code r[0]} and returns to
   * the suspended suffix, or to the fresh {@code <update>} when the inner
   * chunk holds no suffix.
   */
  public static final class R0Seed extends Code {
    private R0Seed() {}

    private static final R0Seed CODE = new R0Seed();
    private static final Info FRAME =
        Info.block(CODE, 0, Abi.RETURN_POINT, "<catch-stm-r0-seed>", 0, 0, 0, 1);

    public static Info frame() {
      return FRAME;
    }

    @Override
    public int run(int label, Fiber f) {
      f.popR(); // this Info
      Object saved = f.popR();
      f.r[0] = saved;
      return Abi.RETURN;
    }

    @Override
    public int unwind(Fiber f) {
      f.popR(); // this Info
      f.popR(); // saved ref
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return FRAME;
    }
  }

  /**
   * Abort a {@code catchSTM#} child into its parent: retain the child's reads
   * in the parent ({@link StmTxn#mergeReads}, the {@code stmAbortTransaction}
   * nested case in {@code rts/STM.c}) and discard the child's writes by
   * dropping the child. Null-safe on both sides for the async-bypass walk.
   *
   * <p>Fail closed on a non-nested abort: when the child is neither the
   * parent nor its descendant (a stale or foreign transaction, e.g. an
   * async delivery that already restored past the frame's transaction),
   * merging its reads would poison the parent with snapshots it never
   * observed. Condemn the parent instead — it aborts and re-runs — and
   * merge nothing.
   */
  public static void abortChild(StmTxn parent, StmTxn child) {
    if (parent == null || child == null) {
      return;
    }
    if (!parent.isAncestorOfOrSelf(child)) {
      parent.markCondemned();
      return;
    }
    parent.mergeReads(child);
  }

  /**
   * Re-run the protected action under a fresh child (pinned
   * {@code stg_catch_stm_frame} commit-failure arm): install
   * {@code parent.beginOrElse()}, re-push the {@code catchSTM#} frame
   * (parent/action/handler, so no live Haskell state rests only in Java
   * locals), and enter the action. Returns the enter status (the bounce).
   */
  public static int rerun(Fiber f, StmTxn parent, Object action, Object handler) {
    Objects.requireNonNull(f, "catchSTM rerun of null Fiber");
    if (parent == null) {
      // Fail closed: a null parent is a corrupt frame slot, not a
      // transaction to re-run under (mirrors CatchStmFrame's
      // faultNoTxn). Faulting here keeps the stale nest from being
      // silently committed or dropped.
      return f.fault("catchSTM rerun without parent txn");
    }
    StmTxn fresh = parent.beginOrElse();
    f.currentTxn = fresh;
    if (!f.reserve(1, 4)) {
      return f.reserveFailed();
    }
    f.pushR(parent);
    f.pushR(action);
    f.pushR(handler);
    // Not fused pushRefFrame: see CatchStmFrame.push (T2411) — the rerun
    // frame must be recorded for the range-unwind pre-pass exactly like
    // the initial push.
    f.pushInfo(CatchStmFrame.frame());
    return Stm.enterNullaryAction(f, action);
  }

  /**
   * Cold fault builders (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
   * Stm}): the repair-path string assembly lives out of line so the repair
   * walk stays small. Messages verbatim.
   */
  private static int faultNoAtomically(Fiber f) {
    return f.fault("catchSTM outer restart without atomically#");
  }

  /** Cold fault builder: see {@link #faultNoAtomically}. Message verbatim. */
  private static int faultBadSegment(Fiber f) {
    return f.fault("catchSTM outer restart: UNDERFLOW without SavedSegment");
  }

  /** Cold fault builder: see {@link #faultNoAtomically}. Message verbatim. */
  private static int faultBadUpdate(Fiber f) {
    return f.fault("catchSTM outer restart: UPDATE without Thunk");
  }

  /**
   * Outer restart for an invalid ancestor (Goal 0028 R5 HIGH1, R5APSTACK).
   * The {@code catchSTM#} frame was already popped by the caller; unwind
   * the Haskell stack to the enclosing {@code ATOMICALLY} frame, discard
   * the whole stale nest (no merge, no read retention — the snapshots are
   * stale, not merely unmerged), install a fresh top-level transaction,
   * re-push the atomically frame, and enter its action from scratch. The
   * completed protected result in {@code r[0]} is transported into the inner
   * suspension: the walk seeds the accumulator with a static capture-free
   * {@link R0Seed} frame carrying it as explicit payload (R5R0SEED), so a
   * suffix consuming incoming {@code r[0]} — or a direct {@code <update>}
   * with no suffix — observes the completed value instead of thunk, env, or
   * unrelated resumer state. STM effects still roll back (fresh transaction,
   * no merge, no read retention); only the pure returned value is preserved,
   * matching pinned AP_STACK non-replay.
   *
   * <p>Pinned native behavior ({@code rts/Schedule.c} validation-failure
   * walk via {@code throwToSingleThreaded_(NULL, stop_at_atomically)} and
   * {@code rts/RaiseAsync.c} {@code UPDATE_FRAME} / {@code ATOMICALLY_FRAME}
   * / mask arms): partially-evaluated thunks above the atomically frame
   * are saved on the heap as {@code AP_STACK}, never reverted — the
   * re-entered action re-forces them and resumes the saved suffix without
   * re-running the prefix (non-replay, {@link ApStack}). This method uses
   * the existing {@link AsyncUnwind} machinery exactly: accumulate
   * explicit {@link ApStack.FrameSnap}s via {@link Fiber#snapAndPop},
   * reverse each chunk to bottom-first, publish via
   * {@link Thunk#publishApStack} (which wakes waiters WITHOUT reverting
   * to {@link Thunk#UNEVALUATED}), then seed the next outer chunk with
   * {@link Thunk#enterUpdateeFrame}.
   *
   * <p>No blind {@link Fiber#resumeSnap} seed: the caller popped the
   * {@code catchSTM#} frame, so {@code f.next} still names the removed
   * frame — it does not describe a resumable continuation. Only the
   * completed {@code r[0]} is live, and it travels in the {@link R0Seed}
   * payload, not in a resume snap. The inner chunk therefore holds the
   * seed plus the explicit stack frames above the innermost
   * {@code <update>}; outer chunks hold the {@code <enter-updatee>} seed
   * plus their explicit frames. Codegen always leaves a continuation
   * frame above an {@code <update>} for a live suffix, and a suffix-free
   * inner chunk publishes just the seed (the fresh {@code <update>}
   * publishes the transported value directly).
   *
   * <p>Per-frame handling mirrors {@link AsyncUnwind} with STM-stale
   * discard: {@link MaskFrame} and {@link CatchFrame} are copied into the
   * suspended chunk AND applied to the restarting continuation (mask
   * restored; catch handler dropped WITHOUT installing it — the nest is
   * stale, not raising); {@link ThunkUpdate} publishes its chunk and
   * seeds the outer chunk; nested {@code orElse} / {@code catchSTM#}
   * frames are discarded WITHOUT read retention and WITHOUT capture
   * (their snapshots are stale, so merging or resuming them would poison
   * the restart); pure-data frames (Haskell calls, apply, profile,
   * capture) are snapped into the chunk by declared slots. The outer
   * chunk below the outermost {@code <update>} (or the whole nest when no
   * update exists) is abandoned at the {@code ATOMICALLY} frame, like the
   * exceptional continuation below the last update in {@link AsyncUnwind}.
   * Spilled segments are restored through {@link UnderflowFrame} with the
   * chunk preserved across the link. Runs synchronously inside the
   * current block with no scheduler escape: no live Haskell state rests
   * only in Java locals across a safe point, and no STM watches exist on
   * this path (the stale nest never parked — a park BLOCKs instead of
   * returning here). Faults loudly when no enclosing atomically frame
   * exists.
   */
  public static int restartOuter(Fiber f) {
    // R5R0SEED: the catchSTM# frame was popped; the completed result lives
    // only in r0, and ApStack.Enter restores frames, not registers. Seed the
    // inner chunk with the static capture-free R0Seed carrying it as explicit
    // payload (first in, so last bottom-first: it runs first on resumption).
    Object completed = f.r[0];
    // W293: pre-sized to the frozen restart depth (no regrow copies);
    // seeds adopt the shared empty word lane instead of allocating and
    // defensively cloning a fresh long[0] each.
    List<ApStack.FrameSnap> accum = new ArrayList<>(16);
    accum.add(ApStack.FrameSnap.adopt(R0Seed.frame(), EMPTY_WORDS, new Object[] {completed}));
    while (true) {
      if (f.stackDepthRefs() <= 0) {
        return faultNoAtomically(f);
      }
      Info top = f.topInfo();
      if (top == AtomicallyFrame.frame()) {
        break;
      }
      if (top == UnderflowFrame.frame()) {
        f.popR(); // Info
        Object raw = f.popR();
        if (!(raw instanceof Fiber.SavedSegment prev)) {
          return faultBadSegment(f);
        }
        f.restoreSegment(prev);
        continue;
      }
      if (top.kind == Abi.STOP) {
        return faultNoAtomically(f);
      }
      if (top == MaskFrame.frame() || CatchFrame.isFrame(top)) {
        // W293 merged arm (one dispatch body for both identities): copy the
        // frame into the suspended chunk, then roll back for the restarting
        // continuation — restore the saved mask (word 0 in both shapes; the
        // snap copies declared slots). MaskFrame applies its restore to the
        // restarting continuation (pinned RaiseAsync mask arm); catch# drops
        // its handler WITHOUT installing it (mirrors the STM_RETRY bypass
        // arm of CatchFrame.unwind), because the nest is stale, not raising.
        ApStack.FrameSnap snap = f.snapAndPop(top);
        accum.add(snap);
        f.mask = (int) snap.words[0];
        continue;
      }
      if (top == ThunkUpdate.frame()) {
        // Pinned AP_STACK save/publish/seed (RaiseAsync UPDATE_FRAME):
        // the suspended suffix above this update becomes the thunk's
        // result; the outer chunk continues with an enter-updatee seed so
        // re-forcing the outer updatee re-enters this one. Waiters wake
        // via publish (never stranded); the body never re-runs.
        f.popR(); // Info
        Object raw = f.popR();
        if (!(raw instanceof Thunk thunk)) {
          return faultBadUpdate(f);
        }
        // W293: build bottom-first by reverse iteration (one pre-sized
        // allocation; replaces the copy-then-in-place-reverse pair).
        List<ApStack.FrameSnap> chunk = new ArrayList<>(accum.size());
        for (int i = accum.size() - 1; i >= 0; i--) {
          chunk.add(accum.get(i));
        }
        thunk.publishApStack(new ApStack(chunk));
        accum.clear();
        accum.add(
            ApStack.FrameSnap.adopt(
                Thunk.enterUpdateeFrame(), EMPTY_WORDS, new Object[] {thunk}));
        continue;
      }
      if (top == CatchRetryFrame.frame()) {
        // orElse inside the stale nest: discard WITHOUT read retention —
        // the snapshots are stale, so mergeReads would poison the restart.
        // Never captured: resuming a stale STM frame is unsound.
        // Layout: leftChild, right, outer, phase(w), Info. W293 fused
        // discard: popWordFrame (Info+phase), popR (outer), popRefFrame
        // (right+leftTxn) — three legs, one truncate per fused pair.
        f.popWordFrame();
        f.popR(); // outer
        f.popRefFrame();
        continue;
      }
      if (top == CatchStmFrame.frame()) {
        // Nested catchSTM# inside the stale nest: discard WITHOUT
        // abortChild read retention (stale) and WITHOUT capture.
        // Layout: parent, action, handler, Info — one bulk discard.
        f.discardRefs(4);
        continue;
      }
      accum.add(f.snapAndPop(top));
    }
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    f.currentTxn = StmTxn.acquire(f, new ArrayList<>());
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
    Objects.requireNonNull(f, "catchSTM handler of null Fiber");
    if (raised == null) {
      // Fail closed: the retry/async bypass arms own the no-exception
      // shapes (CatchStmFrame.shouldBypass); entering a handler with no
      // exception value would deliver a null argument as a catch.
      return f.fault("catchSTM handler without exception");
    }
    Object ex = CatchFrame.handlerArgument(raised);
    // See Note [RTS exception placeholders resolve independently of the
    // FFI gate] in CatchFrame: catchSTM# handlers are compiled against
    // the real exception shape too, so a placeholder (blackhole
    // <<loop>>, blockedIndefinitelyOnSTM from the empty-read-set abort)
    // resolves to the linked CAF here as well. Idempotent, and a miss
    // delivers the raw argument exactly as before.
    Object resolved = CatchFrame.resolveRtsExceptionCaf(ex);
    if (resolved != null) {
      ex = resolved;
    }
    // D-128: a catchSTM handler that caught a stack overflow continues on
    // the next schedule: clear the fault like CatchFrame.installHandler.
    f.clearStackOverflowFault();
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    // Wave 19 Track 4: the delivering/skip legs of the poll word change here.
    f.refreshPollFlags();
    if (!f.reserve(0, 1)) {
      return f.reserveFailed();
    }
    f.pushInfo(ApplyFrame.voidFrame());
    return Apply.applyRef(f, handler, ex);
  }
}
