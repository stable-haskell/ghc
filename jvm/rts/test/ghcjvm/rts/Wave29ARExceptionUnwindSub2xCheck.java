// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave 29AR exception-catch-unwind sub-2x regression check.
 *
 * <p>Pins the {@code exception-catch-unwind} benchmark shapes (the 64-deep
 * {@code bracket_} nest of {@code sync}, the {@code modifyMVar_} cleanup
 * rethrow chain shared with {@code atomic-primops-cas}, the
 * non-allocating-loop {@code cancel-O0} unmask boundary, and the async
 * delivery boundary) to their exact semantics while the hot paths stay
 * outlined-cold in {@link Dispatcher}, {@link CatchFrame}, and {@link
 * MaskFrame}:
 *
 * <ul>
 *   <li>64-deep nested {@code CatchFrame} compiled catches (the canonical
 *       {@code STANDARD_TRAMPOLINE}) unwound and rethrown level by level
 *       through {@link CatchFrame#tryUnwindSyncRaiseInline} for 1,000
 *       rounds: exact cleanup count (64,000), pooled USER-wrapper reuse
 *       across all 64,000 rethrows, and exact {@code f.mask} restoration
 *       at every install and at the outer catch.</li>
 *   <li>One 64-deep run with a {@link MaskFrame} restore, a {@link
 *       ThunkUpdate} frame over a fresh unforced thunk, and an ordinary
 *       continuation frame above the innermost catch: the bulk commit pops
 *       all three exactly (mask restore, thunk poison via the exact {@link
 *       ThunkUpdate} unwind effect, default-frame pop) before installing
 *       the handler.</li>
 *   <li>Normal return through {@link CatchFrame#pushCompiledWithPop} plus
 *       {@link CatchFrame#popCompiledInline}, and {@link
 *       MaskFrame#finishInline} with both a pushed restore ({@code
 *       signedDepth > 0}) and the already-masked skip ({@code signedDepth
 *       <= 0}).</li>
 *   <li>Pending async {@code throwTo} forces the unmask-boundary bounce
 *       (INV-RTS-002), {@code STM_RETRY} propagates across the compiled
 *       catch without running any handler, and the checking fiber plus
 *       {@link StackClone} observe the same explicit stack the unwinder
 *       walks.</li>
 * </ul>
 *
 * <p>Pure in-process RTS check, mode-agnostic (fast and flagless verdicts
 * are asserted explicitly, mirroring {@code Wave29AMExceptionUnwindFastPathCheck}).
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.Wave29ARExceptionUnwindSub2xCheck}.
 */
public final class Wave29ARExceptionUnwindSub2xCheck {
  private Wave29ARExceptionUnwindSub2xCheck() {}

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

  /** Custom trampoline for the legacy (non-standard) install leg. */
  private static final class CustomTrampoline extends Code {
    final Info self;

    CustomTrampoline() {
      self = Info.block(this, 0, Abi.FUNCTION, "ar-custom-trampoline", 0, 2, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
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
      Pop pop = new Pop("<ar-probe>");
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

  // ---------------- 64-deep sync unwind and rethrow chain, 1,000 rounds

  /** Flagless parity: the inline path declines with the stack untouched. */
  private static void syncDeepBounce() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber g = fiber();
      Pop pop = new Pop("<ar-bounce>");
      Object payload = new Object();
      check("ar-bounce-push",
          CatchFrame.pushCompiledWithPop(
              g, CatchFrame.standardTrampoline(), payload, g.mask, pop.self));
      int depth = g.stackDepthRefs();
      int maskBefore = g.mask;
      g.raiseUser(payload);
      int signed = CatchFrame.tryUnwindSyncRaiseInline(g, pop.self, depth);
      check("ar-bounce-decline", signed == Integer.MIN_VALUE, "signed=" + signed);
      check("ar-bounce-armed", g.raised != null, "raised=" + g.raised);
      check("ar-bounce-mask", g.mask == maskBefore, "mask=" + g.mask);
      check("ar-bounce-top", g.topInfo() == CatchFrame.compiledFrame(), "top=" + g.topInfo());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * The benchmark shape: 64 nested compiled catches rethrowing the identical
   * payload level by level, 1,000 rounds. Every install must deliver the
   * payload with a clean raise, the pooled USER wrapper must never move
   * across all 64,000 rethrows, and every round must restore the entry mask
   * exactly with an empty stack.
   */
  private static void syncDeep1000() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[64];
      int[] depths = new int[64];
      for (int i = 0; i < 64; i++) {
        pops[i] = new Pop("<ar-deep" + i + ">");
      }
      Object handler = new Object();
      Object payload = new Object();
      long cleanups = 0L;
      boolean levelsOk = true;
      boolean reuseOk = true;
      boolean masksOk = true;
      String firstWhy = "";
      HsException w0 = null;
      for (int round = 0; round < 1000; round++) {
        boolean pushed = true;
        for (int i = 0; i < 64; i++) {
          pushed =
              pushed
                  && CatchFrame.pushCompiledWithPop(
                      f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self);
          depths[i] = f.stackDepthRefs();
        }
        if (!pushed) {
          levelsOk = false;
          if (firstWhy.isEmpty()) {
            firstWhy = "push failed round=" + round;
          }
          break;
        }
        f.raiseUser(payload);
        if (w0 == null) {
          w0 = f.peekCachedUserExceptionForTest();
        }
        int signed = Integer.MIN_VALUE;
        boolean roundOk = true;
        for (int i = 63; i >= 0; i--) {
          signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
          roundOk = roundOk && signed != Integer.MIN_VALUE && f.r[0] == payload;
          if (f.peekCachedUserExceptionForTest() != w0) {
            reuseOk = false;
          }
          if (i > 0) {
            f.raiseUser(payload);
          }
        }
        levelsOk = levelsOk && roundOk;
        if (!roundOk) {
          if (firstWhy.isEmpty()) {
            firstWhy = "install failed round=" + round + " signed=" + signed;
          }
          break;
        }
        cleanups += 64;
        masksOk = masksOk && MaskFrame.finishInline(f, signed, null);
        if (f.stackDepthRefs() != 0 || f.raised != null || f.mask != Abi.UNMASKED) {
          masksOk = false;
          if (firstWhy.isEmpty()) {
            firstWhy =
                "dirty round="
                    + round
                    + " depth="
                    + f.stackDepthRefs()
                    + " mask="
                    + f.mask;
          }
          break;
        }
      }
      check("ar-deep1000-levels", levelsOk, firstWhy);
      check("ar-deep1000-reuse", reuseOk, "pooled USER wrapper moved");
      check("ar-deep1000-masks", masksOk, firstWhy);
      check("ar-deep1000-count", cleanups == 64000L, "cleanups=" + cleanups);
      check(
          "ar-deep1000-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " raised=" + f.raised + " mask=" + f.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * One 64-deep run with a {@link MaskFrame} restore, a {@link ThunkUpdate}
   * frame over a fresh unforced thunk, and an ordinary continuation frame
   * above the innermost catch. The bulk commit must pop all three with their
   * exact effects (mask restore, thunk poison, default-frame pop) before
   * installing the handler; the remaining 63 levels then rethrow exactly.
   */
  private static void syncCombined64() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[64];
      int[] depths = new int[64];
      for (int i = 0; i < 64; i++) {
        pops[i] = new Pop("<ar-comb" + i + ">");
      }
      Object handler = new Object();
      Object payload = new Object();
      boolean pushed = true;
      for (int i = 0; i < 64; i++) {
        pushed =
            pushed
                && CatchFrame.pushCompiledWithPop(
                    f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self);
        depths[i] = f.stackDepthRefs();
      }
      check("ar-comb-push", pushed && f.stackDepthRefs() == 256, "depth=" + f.stackDepthRefs());
      check("ar-comb-maskframe", MaskFrame.push(f, f.mask));
      Pop body = new Pop("<ar-comb-body>");
      Thunk t = new Thunk(Info.thunk(body, 0, "ar-comb-thunk"));
      check("ar-comb-claim", t.tryClaimForTest(), "claim failed");
      t.installUpdateFrameForTest(f);
      Pop extra = new Pop("<ar-comb-extra>");
      f.pushContinuation(extra.self);
      f.raiseUser(payload);
      HsException w0 = f.peekCachedUserExceptionForTest();
      int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[63].self, depths[63]);
      check("ar-comb-install", signed != Integer.MIN_VALUE, "signed=" + signed);
      check("ar-comb-arg", f.r[0] == payload, String.valueOf(f.r[0]));
      check(
          "ar-comb-poison",
          t.stateAcquire() == Thunk.INDIRECTION,
          "state=" + t.stateAcquire());
      check(
          "ar-comb-entry",
          f.mask == Abi.MASKED_INTERRUPTIBLE,
          "mask=" + f.mask);
      boolean levels = true;
      for (int i = 62; i >= 0; i--) {
        f.raiseUser(payload);
        levels = levels && f.peekCachedUserExceptionForTest() == w0;
        signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
        levels = levels && signed != Integer.MIN_VALUE && f.r[0] == payload;
      }
      check("ar-comb-levels", levels, "signed=" + signed);
      check("ar-comb-finish", MaskFrame.finishInline(f, signed, null), "signed=" + signed);
      check(
          "ar-comb-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " raised=" + f.raised + " mask=" + f.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------- normal return and mask-restore completion

  /** Normal return through the fused catch and both mask-finish signs. */
  private static void normalReturn(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop p1 = new Pop("<ar-n1>");
      Pop p2 = new Pop("<ar-n2>");
      Pop p3 = new Pop("<ar-n3>");
      Object handler = new Object();
      check(
          "ar-nest-push1",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, p1.self));
      int d1 = f.stackDepthRefs();
      check(
          "ar-nest-push2",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, p2.self));
      int d2 = f.stackDepthRefs();
      check(
          "ar-nest-push3",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, p3.self));
      int d3 = f.stackDepthRefs();
      check("ar-nest-depths", d2 == d1 + 4 && d3 == d2 + 4, "d1=" + d1 + " d2=" + d2 + " d3=" + d3);
      check(
          "ar-nest-pop3", CatchFrame.popCompiledInline(f, p3.self, d3) == fast, "fast=" + fast);
      check("ar-nest-depth3", f.stackDepthRefs() == d2, "depth=" + f.stackDepthRefs());
      check(
          "ar-nest-pop2", CatchFrame.popCompiledInline(f, p2.self, d2) == fast, "fast=" + fast);
      check("ar-nest-depth2", f.stackDepthRefs() == d1, "depth=" + f.stackDepthRefs());
      check(
          "ar-nest-pop1", CatchFrame.popCompiledInline(f, p1.self, d1) == fast, "fast=" + fast);
      check("ar-nest-depth1", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
      check("ar-nest-mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      check("ar-maskret-push", MaskFrame.push(f, f.mask));
      int md = f.stackDepthRefs();
      check(
          "ar-maskret-finish",
          MaskFrame.finishInline(f, md, null) == fast,
          "fast=" + fast);
      check("ar-maskret-depth", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
      check("ar-maskret-mask", f.mask == Abi.UNMASKED, "mask=" + f.mask);
      Pop skip = new Pop("<ar-skip>");
      f.pushContinuation(skip.self);
      int sd = f.stackDepthRefs();
      check(
          "ar-skip-finish",
          MaskFrame.finishInline(f, -sd, skip.self) == fast,
          "fast=" + fast);
      check(
          "ar-skip-retained",
          f.stackDepthRefs() == sd && f.topInfo() == skip.self,
          "depth=" + f.stackDepthRefs() + " top=" + f.topInfo());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Sync poison of an unforced thunk through the exact update unwind. */
  private static void updateDirectPoison() {
    Fiber f = fiber();
    Pop body = new Pop("<ar-poison-body>");
    Thunk t = new Thunk(Info.thunk(body, 0, "ar-poison"));
    Object payload = new Object();
    check("ar-poison-claim", t.tryClaimForTest(), "claim failed");
    check(
        "ar-poison-blackholed",
        t.stateAcquire() == Thunk.BLACKHOLE,
        "state=" + t.stateAcquire());
    t.installUpdateFrameForTest(f);
    f.raised = new HsException(HsException.USER, payload);
    int st = ThunkUpdate.frame().code.unwind(f);
    check("ar-poison-raise", st == Abi.RAISE, "st=" + st);
    check(
        "ar-poison-state", t.stateAcquire() == Thunk.INDIRECTION, "state=" + t.stateAcquire());
    check(
        "ar-poison-armed",
        f.raised != null && f.raised.payload() == payload,
        "raised=" + f.raised);
    check("ar-poison-depth", f.stackDepthRefs() == 0, "depth=" + f.stackDepthRefs());
  }

  // --------- async delivery at the unmask boundary and STM_RETRY bypass

  /**
   * A queued async request forces the unmask-boundary bounce (INV-RTS-002)
   * on both mask-finish signs; the probe never consumes the request.
   */
  private static void asyncUnmaskBoundary(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      {
        Fiber f = fiber();
        check("ar-async-clean-push", MaskFrame.push(f, f.mask));
        int md = f.stackDepthRefs();
        check(
            "ar-async-clean",
            MaskFrame.finishInline(f, md, null) == fast,
            "fast=" + fast);
      }
      {
        Fiber f = fiber();
        check("ar-async-push", MaskFrame.push(f, f.mask));
        int md = f.stackDepthRefs();
        f.enqueueAsync(
            new AsyncReq(0L, new HsException(HsException.USER, new Object()), "w29ar"));
        check("ar-async-queued", f.hasPendingAsync(), "queue lost");
        boolean bounced = !MaskFrame.finishInline(f, md, null);
        check("ar-async-bounce", bounced, "delivered through a masked boundary");
        check("ar-async-fuel", f.fuel == 0L, "fuel=" + f.fuel);
        check("ar-async-armed", f.hasPendingAsync(), "request consumed by the probe");
      }
      {
        Fiber g = fiber();
        Pop skip = new Pop("<ar-async-skip>");
        g.pushContinuation(skip.self);
        int sd = g.stackDepthRefs();
        g.enqueueAsync(
            new AsyncReq(1L, new HsException(HsException.USER, new Object()), "w29ar-skip"));
        boolean bounced = !MaskFrame.finishInline(g, -sd, skip.self);
        check("ar-async-skip-bounce", bounced, "delivered through a masked boundary");
        check("ar-async-skip-fuel", g.fuel == 0L, "fuel=" + g.fuel);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * {@code STM_RETRY} propagates across the compiled catch without running
   * any handler (the inline decline leaves the stack untouched; the direct
   * compiled unwind restores the mask and keeps raising), and a custom
   * trampoline keeps the exact legacy install (covers the outlined cold
   * leg).
   */
  private static void stmRetryPropagation() {
    RtsSwitchPoints.resetForTests();
    try {
      {
        Fiber f = fiber();
        Pop pop = new Pop("<ar-retry>");
        check(
            "ar-retry-push",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self));
        int depth = f.stackDepthRefs();
        int maskBefore = f.mask;
        f.raised = HsException.STM_RETRY_SHARED;
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
        check("ar-retry-decline", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("ar-retry-armed", f.raised == HsException.STM_RETRY_SHARED, "raised=" + f.raised);
        check("ar-retry-mask", f.mask == maskBefore, "mask=" + f.mask);
        check("ar-retry-depth", f.stackDepthRefs() == depth, "depth=" + f.stackDepthRefs());
        check("ar-retry-top", f.topInfo() == pop.self, "top=" + f.topInfo());
      }
      {
        Fiber g = fiber();
        Object closure = new Object();
        int maskBefore = g.mask;
        int d0 = g.stackDepthRefs();
        check(
            "ar-retry-direct-push",
            CatchFrame.pushCompiled(g, CatchFrame.standardTrampoline(), closure, maskBefore));
        g.raised = HsException.STM_RETRY_SHARED;
        int st = CatchFrame.compiledFrame().code.unwind(g);
        check("ar-retry-direct-raise", st == Abi.RAISE, "st=" + st);
        check("ar-retry-direct-depth", g.stackDepthRefs() == d0, "depth=" + g.stackDepthRefs());
        check("ar-retry-direct-mask", g.mask == maskBefore, "mask=" + g.mask);
        check(
            "ar-retry-direct-armed",
            g.raised == HsException.STM_RETRY_SHARED,
            "raised=" + g.raised);
      }
      {
        Fiber h = fiber();
        CustomTrampoline ct = new CustomTrampoline();
        Object closure = new Object();
        Object payload = new Object();
        check(
            "ar-legacy-push",
            CatchFrame.pushCompiled(h, ct.self, closure, h.mask));
        h.raised = new HsException(HsException.USER, payload);
        int st = CatchFrame.compiledFrame().code.unwind(h);
        check("ar-legacy-install", st == Abi.CONTINUE, "st=" + st);
        check("ar-legacy-next", h.next == ct.self, "next=" + h.next);
        check("ar-legacy-arg", h.r[0] == payload, String.valueOf(h.r[0]));
        check("ar-legacy-closure", h.r[1] == closure, String.valueOf(h.r[1]));
        check(
            "ar-legacy-entry",
            h.mask == Abi.MASKED_INTERRUPTIBLE,
            "mask=" + h.mask);
        check(
            "ar-legacy-restore",
            h.topInfo() == MaskFrame.frame(),
            "top=" + h.topInfo());
        check("ar-legacy-cleared", h.raised == null, "raised=" + h.raised);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------- checking parity and StackClone agreement

  /** Checking fibers fail closed inline; clones see the unwinder stack. */
  private static void checkingAndClone() throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber c = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, true);
      Pop pop = new Pop("<ar-check>");
      Object payload = new Object();
      check(
          "ar-check-push",
          CatchFrame.pushCompiledWithPop(
              c, CatchFrame.standardTrampoline(), payload, c.mask, pop.self));
      int depth = c.stackDepthRefs();
      int maskBefore = c.mask;
      c.raiseUser(payload);
      int signed = CatchFrame.tryUnwindSyncRaiseInline(c, pop.self, depth);
      check("ar-check-decline", signed == Integer.MIN_VALUE, "signed=" + signed);
      check("ar-check-armed", c.raised != null, "raised=" + c.raised);
      check("ar-check-mask", c.mask == maskBefore, "mask=" + c.mask);
      check("ar-check-clone", StackClone.snapshot(c) != null, "clone failed");
      Fiber f = fiber();
      Pop q1 = new Pop("<ar-clone1>");
      Pop q2 = new Pop("<ar-clone2>");
      Object handler = new Object();
      check(
          "ar-clone-push1",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, q1.self));
      check(
          "ar-clone-push2",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, q2.self));
      check("ar-clone-snap", StackClone.snapshot(f) != null, "clone failed");
      check("ar-clone-budget", StackClone.snapshot(f, 20_000) != null, "budget clone failed");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) throws Exception {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    boolean fast = fastInlineProbe();
    System.out.println("w29ar-mode");
    System.out.println("w29ar-fast=" + fast);
    if (fast) {
      syncDeep1000();
      syncCombined64();
    } else {
      syncDeepBounce();
    }
    normalReturn(fast);
    updateDirectPoison();
    asyncUnmaskBoundary(fast);
    stmRetryPropagation();
    checkingAndClone();
    System.out.println(
        "Wave29ARExceptionUnwindSub2xCheck: " + passed + " passed, " + failures + " failed");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + (passed + failures) + " failed");
    }
  }
}
