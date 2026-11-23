// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.List;

/**
 * Wave 29AM exception catch/unwind fast-path regression check.
 *
 * <p>Pins the three benchmark shapes of {@code exception-catch-unwind} to
 * their exact semantics while the hot paths shed per-operation allocation:
 *
 * <ul>
 *   <li>Synchronous {@code raise#} / {@code bracket_} unwind: a 64-deep nest
 *       of compiled {@code catch#} frames rethrows the identical payload
 *       level by level through {@link CatchFrame#tryUnwindSyncRaiseInline}
 *       (the {@code above == 0} recursive-unwind shape), reusing the pooled
 *       USER-wrapper cell with zero fresh allocation; plus a {@link MaskFrame}
 *       interleaved above the catch (mask-state restoration across popped
 *       mask frames stays exact for every {@link Abi} mask, including
 *       {@code MASKED_UNINTERRUPTIBLE}), plus a {@link ThunkUpdate} above the
 *       catch (sync poison, never a re-run).</li>
 *   <li>{@code TimerService} + async-cancel: 2,000 rapid VIRTUAL
 *       register + immediate-cancel rounds (owner cancel and exact-token
 *       async cancel alternating) leave the deadline queue and the traced
 *       edge list empty with {@code peekNextDeadline == MAX_VALUE} every
 *       round, and already-due arms settle exactly.</li>
 *   <li>Async {@code throwTo} delivery: {@link AsyncUnwind} zero-allocation
 *       walk parity (no update above the catch installs directly; an update
 *       above the catch packages the suspension) plus {@link
 *       ThrowToWaitIndex} single-edge fast-slot parity (link/unlink/drain
 *       behavior identical with and without map fallback).</li>
 * </ul>
 *
 * <p>Note on work-order geometry: the {@code MaskAsyncExceptionsFrame} /
 * {@code MaskUninterruptibleFrame} types named in WO-W29AM do not exist in
 * this tree — every mask state restores through the single canonical {@link
 * MaskFrame} singleton, so there is no per-state frame to pool or
 * canonicalize. The interleaved-mask leg below covers all three mask states
 * through that unified frame instead.
 *
 * <p>Pure in-process RTS check, mode-agnostic (fast and flagless verdicts are
 * asserted explicitly, mirroring {@code Wave29AIExceptionCatchSub4xCheck}).
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29AMExceptionUnwindFastPathCheck}.
 */
public final class Wave29AMExceptionUnwindFastPathCheck {
  private Wave29AMExceptionUnwindFastPathCheck() {}

  private static int passed;
  private static int failures;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok " + name);
    } else {
      failures++;
      System.out.println("FAIL " + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  /** Direct-unwind pop-catch return point (never overrides unwind). */
  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Direct-geometry handler: records the delivered value and entry mask. */
  private static final class RecordingHandler extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "am-handler", 0, 0, 0, 0);
    Object got;
    int entryMask = Integer.MIN_VALUE;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      got = f.r[0];
      entryMask = f.mask;
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Body that raises a pre-installed exception. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "am-raiser", 0, 0, 0, 0);
    HsException toRaise;

    Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.raise(toRaise);
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /**
   * Behavioral fast-runtime probe: a compiled catch popped inline on a clean
   * fiber. Mirrors the exact gate the codegen inline paths test.
   */
  private static boolean fastInlineProbe() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<am-probe>");
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self)) {
        return false;
      }
      int depth = f.stackDepthRefs();
      return CatchFrame.popCompiledInline(f, pop.self, depth);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // --------------------------------- 64-deep sync raise/rethrow (WO sync)

  private static void syncDeep64(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      if (!fast) {
        // Flagless: single-level bounce verdicts (untouched stack, raise
        // still armed, mask unchanged, compiled catch on top).
        Fiber g = fiber();
        Pop pop = new Pop("<am-bounce>");
        Object payload = new Object();
        check("am-bounce-push", CatchFrame.pushCompiledWithPop(
            g, CatchFrame.standardTrampoline(), payload, g.mask, pop.self));
        int depth = g.stackDepthRefs();
        int maskBefore = g.mask;
        g.raiseUser(payload);
        int signed = CatchFrame.tryUnwindSyncRaiseInline(g, pop.self, depth);
        check("am-bounce-decline", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("am-bounce-armed", g.raised != null, "raised=" + g.raised);
        check("am-bounce-mask", g.mask == maskBefore, "mask=" + g.mask);
        check("am-bounce-top", g.topInfo() == CatchFrame.compiledFrame(), "top=" + g.topInfo());
        return;
      }
      Fiber f = fiber();
      Pop[] pops = new Pop[64];
      int[] depths = new int[64];
      Object handler = new Object();
      boolean pushed = true;
      for (int i = 0; i < 64; i++) {
        pops[i] = new Pop("<am-deep" + i + ">");
        pushed = pushed
            && CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self);
        depths[i] = f.stackDepthRefs();
      }
      check("am-deep-push64", pushed && f.stackDepthRefs() == 256, "depth=" + f.stackDepthRefs());
      Object payload = new Object();
      f.raiseUser(payload);
      HsException w0 = f.peekCachedUserExceptionForTest();
      check("am-deep-wrapper", w0 != null && w0.payload() == payload, "w=" + w0);
      int signed = Integer.MIN_VALUE;
      boolean levels = true;
      for (int i = 63; i >= 0; i--) {
        signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
        levels = levels && signed != Integer.MIN_VALUE && f.r[0] == payload;
        if (i > 0) {
          f.raiseUser(payload);
          levels = levels && f.peekCachedUserExceptionForTest() == w0;
        }
      }
      check("am-deep-levels", levels, "signed=" + signed);
      check("am-deep-finish", MaskFrame.finishInline(f, signed, null), "signed=" + signed);
      check("am-deep-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " raised=" + f.raised + " mask=" + f.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ----------------- MaskFrame interleaved above the catch (WO sync masks)

  /**
   * One compiled catch with a {@link MaskFrame} restore above it, for every
   * {@link Abi} mask state. The unified {@code <mask>} frame is the canonical
   * restore for all three states (there are no per-state mask frame types),
   * so this leg covers the WO's mask-interleaving requirement directly.
   */
  private static void maskInterleaved(boolean fast) {
    if (!fast) {
      return;
    }
    int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
    for (int m : masks) {
      RtsSwitchPoints.resetForTests();
      try {
        Fiber f = fiber();
        Pop pop = new Pop("<am-mask" + m + ">");
        Object handler = new Object();
        check("am-mask-push-" + m, CatchFrame.pushCompiledWithPop(
            f, CatchFrame.standardTrampoline(), handler, f.mask, pop.self));
        int depth = f.stackDepthRefs();
        // Save m in the interleaved restore, then run unmasked above it: the
        // unwind must pop the mask frame (restoring exactly m) before the
        // catch install observes raiseMask == m.
        f.mask = m;
        check("am-maskframe-push-" + m, MaskFrame.push(f, m));
        f.mask = Abi.UNMASKED;
        Object payload = new Object();
        f.raiseUser(payload);
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
        check("am-mask-install-" + m, signed != Integer.MIN_VALUE, "signed=" + signed);
        check("am-mask-arg-" + m, f.r[0] == payload, String.valueOf(f.r[0]));
        int expectEntry = m == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : m;
        check("am-mask-entry-" + m, f.mask == expectEntry, "mask=" + f.mask);
        // The install pushes a restore exactly for the UNMASKED raise context.
        check("am-mask-restore-" + m, (signed > 0) == (m == Abi.UNMASKED), "signed=" + signed);
        check("am-mask-finish-" + m, MaskFrame.finishInline(f, signed, null), "signed=" + signed);
        check("am-mask-clean-" + m,
            f.stackDepthRefs() == 0 && f.raised == null && f.mask == m,
            "depth=" + f.stackDepthRefs() + " raised=" + f.raised + " mask=" + f.mask);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
  }

  // ------------------------- ThunkUpdate above the catch (WO sync updates)

  /** Synchronous USER failure through an update: poison, never re-run. */
  private static void updateInterleaved() {
    Fiber f = fiber();
    f.pushInfo(Stop.frame(0, 0));
    RecordingHandler h = new RecordingHandler();
    check("am-bh-push", CatchFrame.push(f, h.self(), Abi.UNMASKED));
    Raiser body = new Raiser();
    Thunk t = new Thunk(Info.thunk(body, 0, "am-bh"));
    Object payload = new Object();
    body.toRaise = new HsException(HsException.USER, payload);
    check("am-bh-claim", t.tryClaimForTest(), "claim failed");
    check("am-bh-blackholed", t.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + t.stateAcquire());
    t.installUpdateFrameForTest(f);
    f.mask = Abi.UNMASKED;
    f.next = body.self();
    int st = Dispatcher.run(f);
    check("am-bh-done", st == Abi.DONE, "st=" + st);
    check("am-bh-poison", t.stateAcquire() == Thunk.INDIRECTION,
        "state=" + t.stateAcquire());
    check("am-bh-got", h.got == payload, String.valueOf(h.got));
  }

  // ------------------------- AsyncUnwind zero/capture walk parity (WO async)

  private static void asyncParity() {
    RtsSwitchPoints.resetForTests();
    try {
      // No update above the catch: the zero-allocation walk installs directly.
      {
        Fiber f = fiber();
        f.pushInfo(Stop.frame(0, 0));
        RecordingHandler h = new RecordingHandler();
        check("am-au-push", CatchFrame.push(f, h.self(), Abi.UNMASKED));
        f.mask = Abi.UNMASKED;
        Object payload = new Object();
        f.deliveringAsync = true;
        f.raised = new HsException(HsException.USER, payload);
        int st = AsyncUnwind.run(f);
        check("am-au-status", st == Abi.CONTINUE, "st=" + st);
        check("am-au-handler", f.next == h.self(), "next=" + f.next);
        check("am-au-arg", f.r[0] == payload, String.valueOf(f.r[0]));
        check("am-au-cleared", f.raised == null && !f.deliveringAsync, "raised=" + f.raised);
      }
      // An update above the catch: the capturing walk packages the suspension.
      {
        Fiber f = fiber();
        f.pushInfo(Stop.frame(0, 0));
        RecordingHandler h = new RecordingHandler();
        check("am-au2-push", CatchFrame.push(f, h.self(), Abi.UNMASKED));
        Raiser body = new Raiser();
        Thunk t = new Thunk(Info.thunk(body, 0, "am-au2"));
        check("am-au2-claim", t.tryClaimForTest(), "claim failed");
        t.installUpdateFrameForTest(f);
        f.mask = Abi.UNMASKED;
        Object payload = new Object();
        f.deliveringAsync = true;
        f.raised = new HsException(HsException.USER, payload);
        int st = AsyncUnwind.run(f);
        check("am-au2-status", st == Abi.CONTINUE, "st=" + st);
        check("am-au2-suspension", t.stateAcquire() == Thunk.INDIRECTION
            && t.payload() instanceof ApStack, "state=" + t.stateAcquire());
        check("am-au2-handler", f.next == h.self(), "next=" + f.next);
        check("am-au2-arg", f.r[0] == payload, String.valueOf(f.r[0]));
        check("am-au2-cleared", f.raised == null && !f.deliveringAsync, "raised=" + f.raised);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // --------------------------------- Timer rapid register/cancel (WO cancel)

  /** Already-due arm settles exactly on the spot (the delayMs <= 0 shape). */
  private static void timerDueNow() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 0L);
      WaitEdge e = h.edge;
      check("am-timer-due-awake", e.state() == WaitEdge.State.AWAKE, "edge=" + e.state());
      check("am-timer-due-posted", h.cancel(f, e) == CancelResult.LOST, "cancel won a fired wait");
      h.afterWake(f, e);
      check("am-timer-due-pruned", ts.waitEdges().isEmpty(), "edges=" + ts.waitEdges());
      check("am-timer-due-idle", ts.peekNextDeadline() == Long.MAX_VALUE,
          "next=" + ts.peekNextDeadline());
    } finally {
      s.shutdown();
    }
  }

  /** Fired-but-unapplied completion stays traced until the owner applies it. */
  private static void timerFireRetainApply() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      Fiber f = s.newFiber(0);
      f.next = ContinueResume.frame();
      TimerService.Handle h = ts.arm(f, 10L);
      WaitEdge e = h.edge;
      ts.advanceVirtual(10L);
      check("am-timer-fire-awake", e.state() == WaitEdge.State.AWAKE, "edge=" + e.state());
      check("am-timer-fire-retained", ts.waitEdges().contains(e), "edges=" + ts.waitEdges());
      check("am-timer-fire-cancel-loses", h.cancel(f, e) == CancelResult.LOST, "cancel won");
      check("am-timer-fire-still-traced", ts.waitEdges().contains(e), "edges=" + ts.waitEdges());
      h.afterWake(f, e);
      check("am-timer-fire-pruned", !ts.waitEdges().contains(e), "edges=" + ts.waitEdges());
    } finally {
      s.shutdown();
    }
  }

  /**
   * 2,000 rapid VIRTUAL register + immediate-cancel rounds: even rounds take
   * the owner cancel ({@code clearBlockForAsync}, detach + requeue), odd
   * rounds the exact-token async cancel ({@code Handle#cancel}, settle only).
   * Every round must leave the deadline queue and the traced edge list empty
   * with no next deadline — no dead-heap growth across the burst.
   */
  private static void timerRapid2000() {
    Scheduler s = new Scheduler(1);
    try {
      TimerService ts = new TimerService(TimerService.Mode.VIRTUAL, s.trace);
      s.attachTimers(ts);
      int firstBad = -1;
      String firstWhy = "";
      for (int i = 0; i < 2000; i++) {
        Fiber f = s.newFiber(0);
        f.next = ContinueResume.frame();
        TimerService.Handle h = ts.arm(f, 5000L);
        WaitEdge e = h.edge;
        boolean ok = e.state() == WaitEdge.State.BLOCKED
            && f.blockedOn == h
            && f.waitToken == e;
        if ((i & 1) == 0) {
          CancelResult r;
          synchronized (RtsLock.LOCK) {
            r = f.clearBlockForAsync();
          }
          ok = ok && r == CancelResult.REMOVED
              && !ts.cancel(h);
        } else {
          ok = ok && h.cancel(f, e) == CancelResult.REMOVED
              && !ts.cancel(h)
              && e.state() == WaitEdge.State.CANCELLED
              && h.cancel(f, e) == CancelResult.LOST;
        }
        ok = ok && ts.waitEdges().isEmpty() && ts.peekNextDeadline() == Long.MAX_VALUE;
        if (!ok && firstBad < 0) {
          firstBad = i;
          firstWhy = "blockedOn=" + f.blockedOn + " token=" + f.waitToken + " edge=" + e.state()
              + " edges=" + ts.waitEdges().size() + " next=" + ts.peekNextDeadline();
        }
      }
      check("am-timer-rapid-2000", firstBad < 0, "round=" + firstBad + " " + firstWhy);
      check("am-timer-rapid-bounded",
          ts.waitEdges().isEmpty() && ts.peekNextDeadline() == Long.MAX_VALUE,
          "edges=" + ts.waitEdges().size() + " next=" + ts.peekNextDeadline());
    } finally {
      s.shutdown();
    }
  }

  // --------------------------- ThrowToWaitIndex fast-slot parity (WO async)

  private static Fiber indexFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
  }

  /** Single-edge fast path: link/unlink/drain with zero map traffic. */
  private static void throwToSingle() {
    ThrowToWaitIndex idx = new ThrowToWaitIndex();
    Fiber target = indexFiber();
    Fiber sender = indexFiber();
    synchronized (RtsLock.LOCK) {
      check("am-idx-empty", idx.isEmpty() && idx.size() == 0, "size=" + idx.size());
      idx.link(target, sender, target);
      check("am-idx-link", idx.size() == 1 && idx.hasSender(sender) && idx.hasWaiters(target),
          "size=" + idx.size());
      idx.link(target, sender, target);
      check("am-idx-idempotent", idx.size() == 1, "size=" + idx.size());
      idx.unlink(target, sender, target);
      check("am-idx-unlink", idx.isEmpty() && !idx.hasSender(sender) && !idx.hasWaiters(target),
          "size=" + idx.size());
      idx.unlink(target, sender, target);
      check("am-idx-unlink-idempotent", idx.isEmpty(), "size=" + idx.size());
      idx.link(target, sender, target);
      List<Fiber> drained = idx.removeAll(target);
      check("am-idx-drain-single", drained != null && drained.size() == 1 && drained.get(0) == sender,
          "drained=" + drained);
      check("am-idx-drain-empty", idx.isEmpty(), "size=" + idx.size());
      check("am-idx-drain-null", idx.removeAll(target) == null, "repeat drain");
    }
  }

  /** Re-park supersedes; legacy pair end and removeSender clear exactly. */
  private static void throwToReplace() {
    ThrowToWaitIndex idx = new ThrowToWaitIndex();
    Fiber t1 = indexFiber();
    Fiber t2 = indexFiber();
    Fiber s = indexFiber();
    Object b1 = new Object();
    Object b2 = new Object();
    synchronized (RtsLock.LOCK) {
      idx.link(t1, s, b1);
      idx.link(t2, s, b2);
      check("am-idx-repark", idx.size() == 1 && !idx.hasWaiters(t1) && idx.hasWaiters(t2),
          "size=" + idx.size());
      check("am-idx-repark-sender", idx.hasSender(s), "sender lost");
      idx.unlink(t2, s);
      check("am-idx-pair-unlink", idx.isEmpty() && !idx.hasSender(s), "size=" + idx.size());
      idx.link(t1, s, b1);
      idx.link(t2, s, b1);
      check("am-idx-shared-blocker", idx.size() == 2, "size=" + idx.size());
      idx.removeSender(s);
      check("am-idx-remove-sender", idx.isEmpty(), "size=" + idx.size());
      idx.link(t1, s, b1);
      idx.clear();
      check("am-idx-clear", idx.isEmpty() && !idx.hasSender(s) && !idx.hasWaiters(t1),
          "size=" + idx.size());
    }
  }

  /** Mixed fast-plus-maps drain and the multi-waiter map drain agree as sets. */
  private static void throwToMixedDrain() {
    ThrowToWaitIndex idx = new ThrowToWaitIndex();
    Fiber t1 = indexFiber();
    Fiber t2 = indexFiber();
    Fiber s1 = indexFiber();
    Fiber s2 = indexFiber();
    Fiber s3 = indexFiber();
    synchronized (RtsLock.LOCK) {
      // First edge lands in the fast slot, the second falls to the maps.
      idx.link(t1, s1, t1);
      idx.link(t2, s2, t2);
      check("am-idx-mixed-live", idx.size() == 2 && idx.hasWaiters(t1) && idx.hasWaiters(t2),
          "size=" + idx.size());
      List<Fiber> d1 = idx.removeAll(t1);
      check("am-idx-mixed-d1", d1 != null && d1.size() == 1 && d1.get(0) == s1, "d1=" + d1);
      check("am-idx-mixed-rest", idx.size() == 1 && idx.hasSender(s2) && !idx.hasSender(s1),
          "size=" + idx.size());
      List<Fiber> d2 = idx.removeAll(t2);
      check("am-idx-mixed-d2", d2 != null && d2.size() == 1 && d2.get(0) == s2, "d2=" + d2);
      check("am-idx-mixed-empty", idx.isEmpty(), "size=" + idx.size());
      // Pure map multi-waiter drain on one target returns the sender set.
      idx.link(t1, s1, new Object());
      idx.link(t1, s2, new Object());
      idx.link(t1, s3, new Object());
      List<Fiber> all = idx.removeAll(t1);
      check("am-idx-multi-set", all != null && all.size() == 3
          && all.contains(s1) && all.contains(s2) && all.contains(s3), "all=" + all);
      check("am-idx-multi-empty", idx.isEmpty(), "size=" + idx.size());
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    System.out.println("w29am-mode");
    boolean fast = fastInlineProbe();
    System.out.println("w29am-fast=" + fast);
    syncDeep64(fast);
    maskInterleaved(fast);
    updateInterleaved();
    asyncParity();
    timerDueNow();
    timerFireRetainApply();
    timerRapid2000();
    throwToSingle();
    throwToReplace();
    throwToMixedDrain();
    System.out.println(
        "Wave29AMExceptionUnwindFastPathCheck: " + passed + " passed, " + failures + " failed");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + (passed + failures) + " failed");
    }
  }
}
