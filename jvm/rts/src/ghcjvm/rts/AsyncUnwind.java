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
 *
 * <p>Slice 6 (profiling, INV-STACK-002): {@code <set-ccs>} frames unwind
 * through {@link CostCentreStack#unwindAsyncStep} in both walks, restoring
 * the enclosing CCS on the live carrier (and capturing the frame in the
 * capturing walk) instead of leaking the raised region's attribution.
 */
public final class AsyncUnwind {
  private AsyncUnwind() {}

  /**
   * Wave 32D: true when the walk may need to capture suspended computation.
   * A {@link ThunkUpdate} (or an {@link UnderflowFrame} segment boundary)
   * above the target {@link CatchFrame} — or on the whole unspilled stack
   * when no catch intervenes — forces the capturing walk; with zero such
   * frames the capture would only be discarded on reaching the catch (or
   * the bottom), so the zero-allocation walk below is exact. Fail-closed:
   * a missing or negative stack snapshot captures.
   */
  private static boolean needsApStackCapture(Fiber f) {
    // Wave 33D: when the side-stack index is usable, resolve the walk from
    // the nearest live special instead of scanning raw slots: the first live
    // entry top-down decides (an update/segment boundary above forces the
    // capturing walk; a catch decides the zero-allocation walk). Stale
    // entries (frame popped, slot reused) are skipped exactly like the
    // pre-pass skips them. No live catch among the specials (or an unusable
    // index) falls back to the exact legacy scan below.
    if (f.canUseSpecialUnwindIndex()) {
      for (int k = f.specialTop - 1; k >= 0; k--) {
        Info target = f.specialInfo[k];
        int tr = f.specialRsp[k];
        if (target == null || tr <= 0 || tr > f.rsp || f.rs[tr - 1] != target) {
          continue;
        }
        if (target == ThunkUpdate.frame() || target == UnderflowFrame.frame()) {
          return true;
        }
        if (CatchFrame.isFrame(target)) {
          return false;
        }
      }
    }
    Object[] rs = f.rs;
    int rsp = f.rsp;
    if (rs == null || rsp < 0) {
      return true;
    }
    // B3: an empty current segment skips the scan setup outright: the loop
    // below would execute zero iterations and fall through to the same
    // `committedR != 0` verdict, so this is pure code motion (INV-STACK-002).
    if (rsp == 0) {
      return f.committedR != 0;
    }
    for (int i = rsp - 1; i >= 0; i--) {
      Object slot = rs[i];
      if (slot == ThunkUpdate.frame() || slot == UnderflowFrame.frame()) {
        return true;
      }
      if (slot instanceof Info inf && CatchFrame.isFrame(inf)) {
        return false;
      }
    }
    return f.committedR != 0;
  }

  /**
   * Wave 32D: zero-allocation {@link #run} for stacks with no {@link
   * ThunkUpdate} above the target {@link CatchFrame} (or stack bottom).
   * Zero {@code ArrayList}, zero {@code resumeSnap}, zero {@code
   * snapAndPop}: every frame kind unwinds identically to {@link #run},
   * minus the capture bookkeeping that {@link #run} would discard unused
   * on reaching the catch or the bottom. {@code AP_STACK} / {@code
   * noDuplicate#} / {@code getApStackVal#} semantics are untouched: any
   * stack that needs them takes the capturing walk.
   *
   * <p>B3 cold arms ({@code unwindAbort*}, {@code unwindUnderflowCold},
   * {@code faultNonInfoTop} below), outlined so the hot zero-allocation
   * loop stays under the C2 {@code FreqInlineSize} (325 B) budget. Every
   * arm pops, cancels, and restores exactly the sequence the inline loop
   * ran; behavior and delivery order are unchanged (INV-STACK-002,
   * INV-RTS-002). The string-concat fault lives out of line with them, so
   * the hot body carries no {@code invokedynamic} concatenation.
   */
  private static int faultNonInfoTop(Fiber f) {
    return f.fault("async unwind: non-Info stack top");
  }

  /** Cold: abort the standard atomically frame (discards the action). */
  private static void unwindAbortAtomically(Fiber f) {
    f.popR(); // Info
    f.popR(); // action
    StmTxn parent = (StmTxn) f.popR();
    Stm.cancel(f);
    f.currentTxn = parent;
  }

  /**
   * Cold: abort the lazy atomically frame. The abort discards the action, so
   * the lazy geometry pops without materializing any Pap (same
   * cancel/restore as {@link #unwindAbortAtomically}).
   */
  private static void unwindAbortAtomicallyLazy(Fiber f) {
    f.popR(); // Info
    f.popR(); // action entry
    f.popR(); // c1
    f.popR(); // c0
    StmTxn parent = (StmTxn) f.popR();
    f.popW(); // packed freeCount/arityLeft
    Stm.cancel(f);
    f.currentTxn = parent;
  }

  /** Cold: nested orElse abort over the live child (retains reads, drops writes). */
  private static void unwindAbortCatchRetry(Fiber f) {
    f.popR(); // Info
    f.popW(); // phase
    StmTxn outer = (StmTxn) f.popR();
    f.popR(); // right
    f.popR(); // leftTxn
    StmCatchOps.abortChild(outer, f.currentTxn);
    Stm.cancel(f);
    f.currentTxn = outer;
  }

  /** Cold: CATCH_STM abort (the handler never runs for async delivery). */
  private static void unwindAbortCatchStm(Fiber f) {
    f.popR(); // Info
    f.popR(); // handler
    f.popR(); // action
    StmTxn parent = (StmTxn) f.popR();
    StmCatchOps.abortChild(parent, f.currentTxn);
    Stm.cancel(f);
    f.currentTxn = parent;
  }

  /**
   * Cold: segment-boundary unwind on the zero-allocation walk. Unreachable:
   * {@link #needsApStackCapture} forces the capturing walk when any {@link
   * UnderflowFrame} is on the stack. Mirrors {@link #run} fail-safe.
   *
   * @return {@link Abi#RAISE} to continue the walk, anything else to return it.
   */
  private static int unwindUnderflowCold(Fiber f, Info top) {
    int st = top.code.unwind(f);
    return st;
  }

  private static int unwindWithoutCapture(Fiber f) {
    // B3: hoist the pure constant frame identities out of the walk loop.
    // Every `frame()` below returns a single cached `Info` (no allocation,
    // no state), so binding them once is verdict-identical while keeping
    // the per-iteration body under the C2 inline budget. Check order is
    // unchanged (INV-STACK-002, INV-RTS-002).
    final Info maskFrame = MaskFrame.frame();
    final Info setCcsFrame = CostCentreStack.SetCcsFrame.frame();
    final Info atomicallyFrame = AtomicallyFrame.frame();
    final Info atomicallyLazyFrame = AtomicallyFrame.lazy2Frame();
    final Info catchRetryFrame = CatchRetryFrame.frame();
    final Info catchStmFrame = CatchStmFrame.frame();
    final Info underflowFrame = UnderflowFrame.frame();
    while (f.stackDepthRefs() > 0) {
      // Wave 33D: bulk-clear default frames above the nearest live special
      // in one step (64 default frames above a CatchFrame/MaskFrame clear
      // without 64 per-frame pops). The helper never runs an unwind
      // override, so per-frame effects stay identical.
      if (RtsSwitchPoints.isNoPrompts() && !f.checking && f.isTopSegmentOnly()
          && f.skipDefaultFramesToNextSpecial()) {
        continue;
      }
      Info top = f.peekTopInfo();
      if (top == null || top.code == null) {
        return faultNonInfoTop(f);
      }
      if (CatchFrame.isFrame(top)) {
        return top.code.unwind(f);
      }
      if (top == maskFrame) {
        f.popR();
        f.mask = (int) f.popW();
        continue;
      }
      // Slice 6 (INV-STACK-002): restore the enclosing CCS instead of
      // dropping the saved slot (see CostCentreStack.unwindAsyncStep).
      if (top == setCcsFrame) {
        int st = CostCentreStack.unwindAsyncStep(f, null);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      if (top == atomicallyFrame) {
        unwindAbortAtomically(f);
        continue;
      }
      if (top == atomicallyLazyFrame) {
        unwindAbortAtomicallyLazy(f);
        continue;
      }
      if (top == catchRetryFrame) {
        unwindAbortCatchRetry(f);
        continue;
      }
      if (top == catchStmFrame) {
        unwindAbortCatchStm(f);
        continue;
      }
      if (top == underflowFrame) {
        int st = unwindUnderflowCold(f, top);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      f.popFrame(top);
    }
    f.deliveringAsync = false;
    if (f.asyncHarness != null) {
      f.asyncHarness.noteDeath(f);
    }
    return f.uncaught();
  }

  /**
   * Wave 42B: {@code FreqInlineSize} dispatch for every async delivery. The
   * tight {@code Dispatcher.unwindRaise} loop calls here once per delivery
   * with {@code deliveringAsync} armed, on both the {@code async} and the
   * cancel/watchdog-kill paths. The capturing walk below is cold-only and
   * far over the C2 {@code FreqInlineSize} (325 B) budget, so it is outlined
   * into {@link #runWithCapture}: this dispatch stays small enough for C2
   * to inline into the RAISE loop, and the zero-allocation {@link
   * #unwindWithoutCapture} arm stays directly inlinable under it. Pure code
   * motion: the verdict, the capture bookkeeping, and the delivery order
   * are exactly the previously inline sequence (INV-STACK-002,
   * INV-RTS-002).
   */
  public static int run(Fiber f) {
    if (!needsApStackCapture(f)) {
      return unwindWithoutCapture(f);
    }
    return runWithCapture(f);
  }

  /**
   * Wave 42B: capturing async walk, outlined from {@link #run} so the hot
   * dispatch stays under HotSpot's {@code FreqInlineSize} inline budget.
   * Cold by design (only stacks with a {@link ThunkUpdate} or an {@link
   * UnderflowFrame} above the target catch, or above the bottom, arrive
   * here); every frame kind unwinds identically to the previously inline
   * sequence, capture bookkeeping included.
   *
   * <p>B3 cold arms ({@code capture*Arm} below): the capturing walk itself
   * stays a thin dispatch over per-kind steps. Every arm mirrors the
   * previously inline sequence exactly, capture bookkeeping included
   * (INV-STACK-002, INV-RTS-002).
   */
  private static void captureMaskArm(Fiber f, Info top, List<ApStack.FrameSnap> accum) {
    // Copy the restore frame into the suspended computation, then apply it
    // to the exceptional continuation still on the stack below (pinned
    // rts/RaiseAsync.c mask arms; same copy-then-apply shape as
    // StmCatchOps.restartOuter).
    ApStack.FrameSnap snap = f.snapAndPop(top);
    accum.add(snap);
    f.mask = (int) snap.words[0];
  }

  private static void captureThunkArm(Fiber f, List<ApStack.FrameSnap> accum) {
    f.popR(); // Info
    Object raw = f.popR();
    if (raw instanceof Thunk thunk) {
      // Wave 29AI: accum is top-first; reverse it in place to bottom-first
      // and let the ApStack constructor take its single defensive copy
      // instead of copying the list twice (copy plus constructor copy).
      // The post-publish state matches the old shape exactly: the
      // published chunk holds every frame above this update, and accum
      // restarts with only the fresh enter-updatee marker.
      Collections.reverse(accum);
      thunk.publishApStack(new ApStack(accum));
      accum.clear();
      accum.add(
          new ApStack.FrameSnap(Thunk.enterUpdateeFrame(), new long[0], new Object[] {thunk}));
    }
  }

  /**
   * Cold: D-002 resumption over the standard atomically frame. Discards ONLY
   * the residual transaction suffix; AP_STACKs already published at inner
   * UPDATEs remain intact. The seed carries the action, never the retired
   * transaction or its parent.
   */
  private static void captureAtomicallyArm(Fiber f, List<ApStack.FrameSnap> accum) {
    f.popR(); // Info
    Object action = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    Stm.cancel(f);
    f.currentTxn = parent;
    accum.clear();
    accum.add(new ApStack.FrameSnap(
        AtomicallyRestartFrame.frame(), new long[0], new Object[] {action}));
  }

  /**
   * Cold: same D-002 resumption over the lazy geometry. The seed carries the
   * cold-materialized Pap (equal to the phase-1 Pap: same entry, same
   * captures, same arity).
   *
   * @return {@link Abi#RAISE} to continue the walk, anything else to return it.
   */
  private static int captureAtomicallyLazyArm(Fiber f, List<ApStack.FrameSnap> accum) {
    f.popR(); // Info
    Info entry = (Info) f.popR();
    Object c1 = f.popR();
    Object c0 = f.popR();
    StmTxn parent = (StmTxn) f.popR();
    long packed = f.popW();
    Object action = AtomicallyFrame.materializeLazyPap(entry, c0, c1,
        AtomicallyFrame.lazyFreeCountOf(packed), AtomicallyFrame.lazyArityLeftOf(packed));
    if (action == null) {
      return f.fault("atomically lazy action failed to materialize");
    }
    Stm.cancel(f);
    f.currentTxn = parent;
    accum.clear();
    accum.add(new ApStack.FrameSnap(
        AtomicallyRestartFrame.frame(), new long[0], new Object[] {action}));
    return Abi.RAISE;
  }

  /** Cold: orElse abort (retains the live child's reads, discards writes). */
  private static void captureCatchRetryArm(Fiber f) {
    f.popR(); // Info
    f.popW(); // phase
    StmTxn outer = (StmTxn) f.popR();
    f.popR(); // right
    f.popR(); // leftTxn
    StmCatchOps.abortChild(outer, f.currentTxn);
    Stm.cancel(f);
    f.currentTxn = outer;
  }

  /** Cold: CATCH_STM abort (the handler never runs for async delivery). */
  private static void captureCatchStmArm(Fiber f) {
    f.popR(); // Info
    f.popR(); // handler
    f.popR(); // action
    StmTxn parent = (StmTxn) f.popR();
    StmCatchOps.abortChild(parent, f.currentTxn);
    Stm.cancel(f);
    f.currentTxn = parent;
  }

  private static int runWithCapture(Fiber f) {
    List<ApStack.FrameSnap> accum = new ArrayList<>();
    // B3: hoist the pure constant frame identities out of the walk loop
    // (same verdict-identical motion as unwindWithoutCapture above).
    final Info maskFrame = MaskFrame.frame();
    final Info setCcsFrame = CostCentreStack.SetCcsFrame.frame();
    final Info thunkUpdateFrame = ThunkUpdate.frame();
    final Info underflowFrame = UnderflowFrame.frame();
    final Info atomicallyFrame = AtomicallyFrame.frame();
    final Info atomicallyLazyFrame = AtomicallyFrame.lazy2Frame();
    final Info catchRetryFrame = CatchRetryFrame.frame();
    final Info catchStmFrame = CatchStmFrame.frame();
    // Suspend f.next + live registers first (spike Machine.unwind).
    accum.add(f.resumeSnap());
    while (f.stackDepthRefs() > 0) {
      Info top = f.peekTopInfo();
      if (top == null || top.code == null) {
        return faultNonInfoTop(f);
      }
      if (CatchFrame.isFrame(top)) {
        return top.code.unwind(f);
      }
      if (top == maskFrame) {
        captureMaskArm(f, top, accum);
        continue;
      }
      // Slice 6 (INV-STACK-002): restore the enclosing CCS on the live
      // carrier and capture the frame into the suspension (copy-then-apply,
      // mirroring MaskFrame above). Dropping it via the generic snap path
      // would leak the raised region's CCS (see
      // CostCentreStack.unwindAsyncStep).
      if (top == setCcsFrame) {
        int st = CostCentreStack.unwindAsyncStep(f, accum);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      if (top == thunkUpdateFrame) {
        captureThunkArm(f, accum);
        continue;
      }
      if (top == underflowFrame) {
        int st = unwindUnderflowCold(f, top);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      // D-002: an enclosing UPDATE must resume atomically(action), not a
      // suffix whose transaction was aborted (pinned RaiseAsync ATOMICALLY).
      if (top == atomicallyFrame) {
        captureAtomicallyArm(f, accum);
        continue;
      }
      // Slice B: same D-002 resumption over the lazy geometry.
      if (top == atomicallyLazyFrame) {
        int st = captureAtomicallyLazyArm(f, accum);
        if (st != Abi.RAISE) {
          return st;
        }
        continue;
      }
      // orElse frames inside an atomically block: same pinned nested abort
      // as CATCH_STM (rts/RaiseAsync.c CATCH_STM/CATCH_RETRY arm,
      // rts/STM.c stmAbortTransaction nested case).
      if (top == catchRetryFrame) {
        captureCatchRetryArm(f);
        continue;
      }
      // R5: CATCH_STM frames inside an atomically block: abort the child,
      // restore the parent, and continue (pinned rts/RaiseAsync.c).
      if (top == catchStmFrame) {
        captureCatchStmArm(f);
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
