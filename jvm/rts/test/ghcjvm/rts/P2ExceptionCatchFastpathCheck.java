// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * P2 exception catch/unwind fast-path parity check (closed-loop-remediation
 * {@code rem-p2-perf-sub2x}).
 *
 * <p>Drives the general-purpose synchronous {@code raise#} / {@code catch#}
 * fast path ({@link Fiber#raiseUser} + {@link
 * CatchFrame#tryUnwindSyncRaiseInline} + {@link MaskFrame#finishInline}),
 * the {@link MaskFrame} restore lattice, and the pending-async
 * ({@code throwTo}) interleave queue, on clean fibers with no benchmark,
 * symbol, or constant special-casing anywhere on the path (identity-based
 * {@code Info} + slot-count geometry only):
 *
 * <ul>
 *   <li>Synchronous catch/throw round-trips, timed in-process
 *       ({@code metric p2-sync-ns-per-op}).</li>
 *   <li>8-deep nested compiled catches rethrown level by level, timed
 *       ({@code metric p2-nested-ns-per-level}).</li>
 *   <li>Mask push/restore round-trips over all three {@link Abi} masks,
 *       timed ({@code metric p2-mask-ns-per-op}), with exact restore.</li>
 *   <li>Masked async deferral: a request enqueued under
 *       {@code MASKED_INTERRUPTIBLE} is never delivered through the
 *       unmask-boundary bounce (fail-closed, INV-RTS-002); after unmasking,
 *       queued requests drain newest-first (LIFO, RaiseAsync.c parity).</li>
 *   <li>{@code STM_RETRY} propagates across the compiled catch without
 *       running any handler (fail-closed).</li>
 *   <li>Fast-path engagement: {@code unwindFastJumps} is nonzero after the
 *       sync legs, proving the range-unwind pre-pass engaged instead of a
 *       frame-by-frame unwind.</li>
 * </ul>
 *
 * <p>INV-STACK-001..005: every leg asserts exact explicit-stack depth
 * ({@code stackDepthRefs}), mask restore, and {@code raised} clearing — no
 * Java-stack state carries Haskell semantics. INV-RTS-001..002: async
 * requests stay queued under mask and the boundary bounce arms fuel without
 * consuming the request.
 *
 * <p>Pure in-process RTS check, mode-agnostic (fast and flagless verdicts
 * asserted explicitly). Run: {@code java -Xmx1g -cp <rts>:<rts-test>
 * ghcjvm.rts.P2ExceptionCatchFastpathCheck}.
 */
public final class P2ExceptionCatchFastpathCheck {
  private P2ExceptionCatchFastpathCheck() {}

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

  static final int SYNC_WARMUP = 20_000;
  static final int SYNC_TIMED = 400_000;
  static final int NESTED_DEPTH = 8;
  static final int NESTED_WARMUP = 2_000;
  static final int NESTED_TIMED = 40_000;
  static final int MASK_WARMUP = 20_000;
  static final int MASK_TIMED = 400_000;
  static final int MASKED_CATCH_TIMED = 400_000;

  /**
   * Behavioral fast-runtime probe: a compiled catch popped inline on a clean
   * fiber. Mirrors the exact gate the codegen inline paths test (same idiom
   * as {@code Wave29ARExceptionUnwindSub2xCheck}).
   */
  private static boolean fastInlineProbe() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<p2-probe>");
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

  /** One sync round-trip: push, raise, inline unwind, mask finish. */
  private static boolean syncRoundTrip(Fiber f, Pop pop, Object handler, Object payload) {
    if (!CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, pop.self)) {
      return false;
    }
    int depth = f.stackDepthRefs();
    f.raiseUser(payload);
    int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
    if (signed == Integer.MIN_VALUE || f.r[0] != payload) {
      return false;
    }
    if (!MaskFrame.finishInline(f, signed, null)) {
      return false;
    }
    return f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED;
  }

  /**
   * Flagless parity: the inline path declines with the stack untouched and
   * the raise stays armed for the dispatcher slow path (INV-STACK-002: the
   * pre-pass never mutates when it declines).
   */
  private static void syncDecline() {
    RtsSwitchPoints.resetForTests();
    try {
      // Decline shape on one fiber: the raise stays armed for the dispatcher
      // slow path and the stack is untouched (fiber discarded after).
      Fiber f = fiber();
      Pop pop = new Pop("<p2-decline>");
      Object payload = new Object();
      check("p2-decline-push",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), payload, f.mask, pop.self));
      int depth = f.stackDepthRefs();
      int maskBefore = f.mask;
      f.raiseUser(payload);
      int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
      check("p2-decline-declines", signed == Integer.MIN_VALUE, "signed=" + signed);
      check("p2-decline-armed", f.raised != null, "raised=" + f.raised);
      check("p2-decline-mask", f.mask == maskBefore, "mask=" + f.mask);
      check("p2-decline-top", f.topInfo() == CatchFrame.compiledFrame(),
          "top=" + f.topInfo());
      // Pop mechanics on a second fiber with no raise armed (the exact
      // Wave29AR normal-return shape): the slow path reports non-fast and
      // restores the depth exactly.
      Fiber g = fiber();
      Pop q = new Pop("<p2-decline-pop>");
      check("p2-decline-push2",
          CatchFrame.pushCompiledWithPop(
              g, CatchFrame.standardTrampoline(), payload, g.mask, q.self));
      int gd = g.stackDepthRefs();
      check("p2-decline-pop", !CatchFrame.popCompiledInline(g, q.self, gd),
          "slow path must report non-fast");
      check("p2-decline-clean",
          g.stackDepthRefs() == 0 && g.mask == Abi.UNMASKED,
          "depth=" + g.stackDepthRefs() + " mask=" + g.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void syncThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<p2-sync>");
      Object handler = new Object();
      Object payload = new Object();
      for (int i = 0; i < SYNC_WARMUP; i++) {
        if ((i & 0x3FF) == 0) {
          // Production quantum refill (the dispatcher tops fuel up every
          // quantum); without it the loop measures quantum exhaustion.
          f.resetFuel();
        }
        if (!syncRoundTrip(f, pop, handler, payload)) {
          check("p2-sync-warmup", false, "round=" + i);
          return;
        }
      }
      check("p2-sync-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int i = 0; i < SYNC_TIMED; i++) {
        if ((i & 0x3FF) == 0) {
          f.resetFuel();
        }
        ok = ok && syncRoundTrip(f, pop, handler, payload);
      }
      long elapsed = System.nanoTime() - start;
      check("p2-sync-roundtrip", ok, "mid-timing failure");
      check("p2-sync-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      double perOp = (double) elapsed / (double) SYNC_TIMED;
      System.out.println("metric p2-sync-ns-per-op=" + perOp);
      check("p2-sync-timed", elapsed > 0, "non-positive clock");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void nestedThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[NESTED_DEPTH];
      int[] depths = new int[NESTED_DEPTH];
      for (int i = 0; i < NESTED_DEPTH; i++) {
        pops[i] = new Pop("<p2-nested" + i + ">");
      }
      Object handler = new Object();
      Object payload = new Object();
      // Warmup (un-timed) to settle C2 on the rethrow shape (mirrors the
      // Wave29AR 64-deep round: re-raise per level, one mask finish).
      for (int w = 0; w < NESTED_WARMUP; w++) {
        if ((w & 0xFF) == 0) {
          f.resetFuel();
        }
        for (int i = 0; i < NESTED_DEPTH; i++) {
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self);
          depths[i] = f.stackDepthRefs();
        }
        f.raiseUser(payload);
        boolean ok = true;
        int signed = Integer.MIN_VALUE;
        for (int i = NESTED_DEPTH - 1; i >= 0; i--) {
          signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
          ok = ok && signed != Integer.MIN_VALUE && f.r[0] == payload;
          if (i > 0) {
            f.raiseUser(payload);
          }
        }
        ok = ok && MaskFrame.finishInline(f, signed, null);
        if (!ok || f.stackDepthRefs() != 0 || f.raised != null) {
          check("p2-nested-warmup", false, "w=" + w);
          return;
        }
      }
      check("p2-nested-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      long levels = 0L;
      for (int round = 0; round < NESTED_TIMED; round++) {
        if ((round & 0x3FF) == 0) {
          f.resetFuel();
        }
        for (int i = 0; i < NESTED_DEPTH; i++) {
          if (!CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self)) {
            ok = false;
          }
          depths[i] = f.stackDepthRefs();
        }
        f.raiseUser(payload);
        int signed = Integer.MIN_VALUE;
        for (int i = NESTED_DEPTH - 1; i >= 0; i--) {
          signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
          ok = ok && signed != Integer.MIN_VALUE && f.r[0] == payload;
          levels++;
          if (i > 0) {
            f.raiseUser(payload);
          }
        }
        ok = ok && MaskFrame.finishInline(f, signed, null);
      }
      long elapsed = System.nanoTime() - start;
      check("p2-nested-install", ok, "mid-timing failure");
      check("p2-nested-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      double perLevel = (double) elapsed / (double) levels;
      System.out.println("metric p2-nested-ns-per-level=" + perLevel);
      check("p2-nested-count", levels == (long) NESTED_TIMED * NESTED_DEPTH,
          "levels=" + levels);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Masked-region catch: the full push/raise/inline-unwind/finish cycle run
   * with the fiber pre-masked ({@code MASKED_INTERRUPTIBLE}), mirroring a
   * {@code mask_ (catch ...)} region. The handler installs under the masked
   * entry state and the finish restores the pre-catch (masked) state, which
   * the leg then resets to {@code UNMASKED}. Timed only when fast (the
   * install declines flagless).
   */
  private static void maskedCatchThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<p2-masked-catch>");
      Object handler = new Object();
      Object payload = new Object();
      for (int i = 0; i < SYNC_WARMUP; i++) {
        if ((i & 0x3FF) == 0) {
          f.resetFuel();
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        if (!syncRoundTripMasked(f, pop, handler, payload)) {
          check("p2-masked-catch-warmup", false, "round=" + i);
          return;
        }
      }
      check("p2-masked-catch-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int i = 0; i < MASKED_CATCH_TIMED; i++) {
        if ((i & 0x3FF) == 0) {
          f.resetFuel();
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        ok = ok && syncRoundTripMasked(f, pop, handler, payload);
      }
      long elapsed = System.nanoTime() - start;
      check("p2-masked-catch-roundtrip", ok, "mid-timing failure");
      check("p2-masked-catch-clean",
          f.stackDepthRefs() == 0 && f.raised == null,
          "depth=" + f.stackDepthRefs() + " raised=" + f.raised);
      System.out.println(
          "metric p2-masked-catch-ns-per-op=" + ((double) elapsed / (double) MASKED_CATCH_TIMED));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * One masked round-trip: like {@link #syncRoundTrip} but entered masked;
   * the finish restores the pre-catch masked state, reset to unmasked after.
   */
  private static boolean syncRoundTripMasked(Fiber f, Pop pop, Object handler, Object payload) {
    if (!CatchFrame.pushCompiledWithPop(
        f, CatchFrame.standardTrampoline(), handler, f.mask, pop.self)) {
      return false;
    }
    int depth = f.stackDepthRefs();
    f.raiseUser(payload);
    int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
    if (signed == Integer.MIN_VALUE || f.r[0] != payload) {
      return false;
    }
    if (f.mask != Abi.MASKED_INTERRUPTIBLE) {
      return false;
    }
    if (!MaskFrame.finishInline(f, signed, null)) {
      return false;
    }
    if (f.stackDepthRefs() != 0 || f.raised != null || f.mask != Abi.MASKED_INTERRUPTIBLE) {
      return false;
    }
    f.mask = Abi.UNMASKED;
    return true;
  }

  /**
   * Mask push/restore over all three {@link Abi} masks. The inline report
   * bit tracks the ambient mode ({@code fast}); the restored state is exact
   * in both modes. The timed round-trip leg runs only when fast.
   */
  private static void maskRestore(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      int[] masks = {Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE, Abi.MASKED_UNINTERRUPTIBLE};
      for (int m : masks) {
        Fiber f = fiber();
        f.mask = m;
        check("p2-mask-push-" + m, MaskFrame.push(f, m));
        int md = f.stackDepthRefs();
        check("p2-mask-finish-" + m, MaskFrame.finishInline(f, md, null) == fast,
            "fast=" + fast);
        check("p2-mask-restore-" + m,
            f.stackDepthRefs() == 0 && f.mask == m,
            "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      }
      if (!fast) {
        return;
      }
      // Timed mask leg on a single fiber at UNMASKED (production default).
      Fiber g = fiber();
      check("p2-mask-push", MaskFrame.push(g, g.mask));
      int md = g.stackDepthRefs();
      for (int w = 0; w < MASK_WARMUP; w++) {
        if ((w & 0x3FF) == 0) {
          g.resetFuel();
        }
        if (!MaskFrame.finishInline(g, md, null) || !MaskFrame.push(g, g.mask)) {
          check("p2-mask-warmup", false, "w=" + w);
          return;
        }
      }
      check("p2-mask-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int i = 0; i < MASK_TIMED; i++) {
        if ((i & 0x3FF) == 0) {
          g.resetFuel();
        }
        ok = ok && MaskFrame.finishInline(g, md, null);
        ok = ok && MaskFrame.push(g, g.mask);
      }
      long elapsed = System.nanoTime() - start;
      ok = ok && MaskFrame.finishInline(g, md, null);
      check("p2-mask-roundtrip", ok, "mid-timing failure");
      check("p2-mask-clean",
          g.stackDepthRefs() == 0 && g.raised == null && g.mask == Abi.UNMASKED,
          "depth=" + g.stackDepthRefs() + " mask=" + g.mask);
      System.out.println("metric p2-mask-ns-per-op=" + ((double) elapsed / (2.0 * MASK_TIMED)));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  static final int ASYNC_BURST = 4;
  static final int ASYNC_WARMUP = 20_000;
  static final int ASYNC_TIMED = 200_000;

  /**
   * Timed async interleave: bursts of {@link #ASYNC_BURST} concurrent
   * {@code throwTo} requests enqueued and drained per round (LIFO order).
   * The queue path is a plain deque and mode-agnostic, so this leg runs in
   * both modes. Order is verified on every warmup burst and every 1024th
   * timed round; the final state must drain empty.
   */
  private static void asyncInterleaveThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Object[] payloads = new Object[ASYNC_BURST];
      for (int i = 0; i < ASYNC_BURST; i++) {
        payloads[i] = new Object();
      }
      for (int w = 0; w < ASYNC_WARMUP; w++) {
        for (int i = 0; i < ASYNC_BURST; i++) {
          f.enqueueAsync(new AsyncReq(w, new HsException(HsException.USER, payloads[i]), "p2-burst"));
        }
        for (int i = ASYNC_BURST - 1; i >= 0; i--) {
          AsyncReq req = f.pollAsync();
          if (req == null || req.exception.payload() != payloads[i]) {
            check("p2-async-burst-warmup", false, "w=" + w + " i=" + i);
            return;
          }
        }
      }
      check("p2-async-burst-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      long ops = 0L;
      for (int round = 0; round < ASYNC_TIMED; round++) {
        for (int i = 0; i < ASYNC_BURST; i++) {
          f.enqueueAsync(new AsyncReq(round, new HsException(HsException.USER, payloads[i]), "p2-burst"));
        }
        if ((round & 0x3FF) == 0) {
          for (int i = ASYNC_BURST - 1; i >= 0; i--) {
            AsyncReq req = f.pollAsync();
            ok = ok && req != null && req.exception.payload() == payloads[i];
            ops++;
          }
        } else {
          for (int i = 0; i < ASYNC_BURST; i++) {
            ok = ok && f.pollAsync() != null;
            ops++;
          }
        }
      }
      long elapsed = System.nanoTime() - start;
      check("p2-async-burst", ok, "mid-timing failure");
      check("p2-async-burst-drain", !f.hasPendingAsync(),
          "count=" + f.pendingAsyncCount());
      check("p2-async-burst-count", ops == (long) ASYNC_TIMED * ASYNC_BURST,
          "ops=" + ops);
      System.out.println("metric p2-async-ns-per-op=" + ((double) elapsed / (double) ops));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /**
   * Masked async deferral (fail-closed, INV-RTS-002): requests enqueued
   * under mask are never delivered through the unmask-boundary bounce; the
   * bounce arms fuel without consuming the request. After unmasking, the
   * queue drains newest-first (LIFO RaiseAsync.c parity) and empties.
   */
  private static void asyncInterleave() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Object p1 = new Object();
      Object p2 = new Object();
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      check("p2-async-push", MaskFrame.push(f, f.mask));
      int md = f.stackDepthRefs();
      f.enqueueAsync(new AsyncReq(0L, new HsException(HsException.USER, p1), "p2-first"));
      f.enqueueAsync(new AsyncReq(1L, new HsException(HsException.USER, p2), "p2-second"));
      check("p2-async-queued", f.pendingAsyncCount() == 2,
          "count=" + f.pendingAsyncCount());
      boolean bounced = !MaskFrame.finishInline(f, md, null);
      check("p2-async-masked-defers", bounced, "delivered through a masked boundary");
      check("p2-async-fuel", f.fuel == 0L, "fuel=" + f.fuel);
      check("p2-async-retained", f.pendingAsyncCount() == 2,
          "request consumed by the probe count=" + f.pendingAsyncCount());
      // Unmask and drain: LIFO — the most recently enqueued request first.
      f.mask = Abi.UNMASKED;
      AsyncReq newest = f.pollAsync();
      check("p2-async-lifo-order",
          newest != null && newest.exception.payload() == p2,
          "order=" + newest);
      AsyncReq oldest = f.pollAsync();
      check("p2-async-lifo-second",
          oldest != null && oldest.exception.payload() == p1,
          "order=" + oldest);
      check("p2-async-drain-empty", !f.hasPendingAsync()
          && f.drainPendingAsync().isEmpty(), "queue not empty");
      check("p2-async-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** STM_RETRY crosses the compiled catch without running any handler. */
  private static void retryBypass() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<p2-retry>");
      check("p2-retry-push",
          CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self));
      int depth = f.stackDepthRefs();
      f.raised = HsException.STM_RETRY_SHARED;
      int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
      check("p2-retry-declines", signed == Integer.MIN_VALUE, "signed=" + signed);
      check("p2-retry-armed", f.raised == HsException.STM_RETRY_SHARED,
          "raised=" + f.raised);
      check("p2-retry-depth", f.stackDepthRefs() == depth,
          "depth=" + f.stackDepthRefs());
      f.raised = null;
      while (f.stackDepthRefs() > 0) {
        f.popR();
      }
      check("p2-retry-clean", f.stackDepthRefs() == 0 && f.raised == null,
          "depth=" + f.stackDepthRefs());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    boolean fast = fastInlineProbe();
    System.out.println("p2-mode");
    System.out.println("p2-fast=" + fast);
    if (fast) {
      syncThroughput();
      nestedThroughput();
      maskedCatchThroughput();
    } else {
      syncDecline();
    }
    maskRestore(fast);
    asyncInterleaveThroughput();
    asyncInterleave();
    retryBypass();
    // Engagement is proven per-fiber: one round-trip on a fresh fiber must
    // move the range-unwind counter when fast, and a decline must leave it
    // untouched when flagless.
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<p2-engage>");
      Object payload = new Object();
      long before = f.unwindFastJumps;
      if (fast) {
        boolean ok = syncRoundTrip(f, pop, new Object(), payload);
        check("p2-engage-roundtrip", ok, "round-trip failed");
        check("p2-engage-jumps", f.unwindFastJumps > before,
            "before=" + before + " after=" + f.unwindFastJumps);
      } else {
        // Flagless decline still runs the range pre-pass (the counter may
        // move); the pin here is the decline itself with zero mutation.
        check("p2-engage-push",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self));
        int depth = f.stackDepthRefs();
        int maskBefore = f.mask;
        f.raiseUser(payload);
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
        check("p2-engage-declines", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("p2-engage-armed", f.raised != null, "raised=" + f.raised);
        check("p2-engage-mask", f.mask == maskBefore, "mask=" + f.mask);
        check("p2-engage-top", f.topInfo() == CatchFrame.compiledFrame(),
            "top=" + f.topInfo());
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println(
        "P2ExceptionCatchFastpathCheck: " + passed + " passed, " + failures + " failed");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + (passed + failures) + " failed");
    }
  }
}
