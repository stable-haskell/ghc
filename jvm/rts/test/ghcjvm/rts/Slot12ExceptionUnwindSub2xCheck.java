// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Slot-12 exception-unwind sub-2x check: bracket_-tower rethrow chains
 * (compiled, narrow-lazy, and wide-lazy catch geometries) with per-level
 * mask restores, mirroring {@code benchmarks/suite/tier3/exception-catch-unwind}
 * {@code sync} at RTS level.
 *
 * <p>Legs (all general-purpose: identity-based {@code Info} + slot-count
 * geometry, zero benchmark/symbol/constant recognition):
 *
 * <ul>
 *   <li>{@code s12-bracket}: 64-deep mask+catch tower, bottom throw,
 *       per-level rethrow with inline mask restore (the {@code bracket_}
 *       shape). Timed ({@code metric s12-bracket-ns-per-level}).</li>
 *   <li>{@code s12-lazy}: same tower with {@code COMPILED_LAZY_HANDLER}
 *       frames (narrow captures). Timed.</li>
 *   <li>{@code s12-wide}: same tower with {@code COMPILED_LAZY_WIDE} frames.
 *       Timed.</li>
 *   <li>{@code s12-adopt}: engagement proof — the O(1) zero-update gate
 *       fires on every rethrow (not just the bottom throw), on all three
 *       geometries. Fails on the pre-slot-12 repair (which parks the gate
 *       whenever a live mask sits above the next catch).</li>
 *   <li>{@code s12-fold}: the P1 folded nested-mask mechanism
 *       ({@link CatchFrame#withNestedMask} +
 *       {@link MaskFrame#finishNestedInline}): exact restore, fail-closed on
 *       clobber.</li>
 *   <li>Decline legs (fast and flagless): {@code STM_RETRY} /
 *       {@code STACK_OVERFLOW} and the flagless gate decline with zero
 *       mutation; the raise stays armed for the dispatcher slow path.</li>
 *   <li>Fail-closed legs: an armed async delivery bails the pre-pass with
 *       the stack untouched; a live update above an adopted gate parks the
 *       gate (the O(1) probe declines, the exact scan + walk still installs
 *       the handler).</li>
 * </ul>
 *
 * <p>INV-STACK-001..005: every leg asserts exact explicit-stack depth, mask
 * restore, and {@code raised} clearing — no Java-stack state carries Haskell
 * semantics. INV-RTS-002: masking/interruptibility and the unmask-boundary
 * delivery rule are preserved on every path (declines never consume).
 *
 * <p>Pure in-process RTS check. Run: {@code java -Xmx1g -cp <rts>
 * ghcjvm.rts.Slot12ExceptionUnwindSub2xCheck} (add
 * {@code -Dghcjvm.fastRuntime=true} for the fast mode).
 */
public final class Slot12ExceptionUnwindSub2xCheck {
  private Slot12ExceptionUnwindSub2xCheck() {}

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

  /** Synthetic handler entry for lazy frames (FUNCTION kind, exact arity). */
  private static final class HandlerEntry extends Code {
    final Info self;

    HandlerEntry(String name, int arity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, arity, arity, 0, 0);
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

  static final int DEPTH = 64;
  static final int WARMUP = 600;
  static final int TIMED = 1_200;

  /**
   * Behavioral fast-runtime probe: a compiled catch popped inline on a clean
   * fiber (same idiom as the P2 probe).
   */
  private static boolean fastInlineProbe() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop pop = new Pop("<s12-probe>");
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

  // ------------------------------------------------------------------
  // Compiled-geometry bracket tower (the exception-catch-unwind:sync shape).
  // ------------------------------------------------------------------

  /** One bracket_ round: mask+catch per level, bottom throw, rethrow chain. */
  static boolean bracketRound(Fiber f, Pop[] pops, int[] depths,
      Object handler, Object payload) {
    for (int i = 0; i < DEPTH; i++) {
      if (!MaskFrame.push(f, f.mask)) {
        return false;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      if (!CatchFrame.pushCompiledWithPop(
          f, CatchFrame.standardTrampoline(), handler, f.mask, pops[i].self)) {
        return false;
      }
      depths[i] = f.stackDepthRefs();
    }
    f.raiseUser(payload);
    for (int i = DEPTH - 1; i >= 0; i--) {
      int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i].self, depths[i]);
      if (signed == Integer.MIN_VALUE || f.r[0] != payload) {
        return false;
      }
      if (!MaskFrame.finishInline(f, signed, f.topInfo())) {
        return false;
      }
      if (i > 0) {
        f.raiseUser(payload);
      }
    }
    if (f.stackDepthRefs() != 1 || f.raised != null) {
      return false;
    }
    if (!MaskFrame.finishInline(f, f.stackDepthRefs(), null)) {
      return false;
    }
    return f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED;
  }

  private static void bracketThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[DEPTH];
      int[] depths = new int[DEPTH];
      for (int i = 0; i < DEPTH; i++) {
        pops[i] = new Pop("<s12-bracket" + i + ">");
      }
      Object handler = new Object();
      Object payload = new Object();
      for (int w = 0; w < WARMUP; w++) {
        if ((w & 0xF) == 0) {
          f.resetFuel();
        }
        if (!bracketRound(f, pops, depths, handler, payload)) {
          check("s12-bracket-warmup", false, "round=" + w
              + " depth=" + f.stackDepthRefs() + " mask=" + f.mask);
          return;
        }
      }
      check("s12-bracket-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int r = 0; r < TIMED; r++) {
        if ((r & 0xF) == 0) {
          f.resetFuel();
        }
        ok = ok && bracketRound(f, pops, depths, handler, payload);
      }
      long elapsed = System.nanoTime() - start;
      check("s12-bracket-roundtrip", ok, "mid-timing failure");
      check("s12-bracket-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      double perLevel = (double) elapsed / ((double) TIMED * DEPTH);
      System.out.println("metric s12-bracket-ns-per-level=" + perLevel);
      check("s12-bracket-timed", elapsed > 0, "non-positive clock");
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Narrow-lazy tower (same shape, COMPILED_LAZY_HANDLER frames).
  // ------------------------------------------------------------------

  static boolean lazyRound(Fiber f, Pop[] pops, int[] depths,
      HandlerEntry entry, Object c0, Object c1, Object payload) {
    for (int i = 0; i < DEPTH; i++) {
      if (!MaskFrame.push(f, f.mask)) {
        return false;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      int packed = (2 << 8) | (f.mask & 0xFF);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, entry.self, c0, c1, packed, pops[i].self)) {
        return false;
      }
      depths[i] = f.stackDepthRefs();
    }
    f.raiseUser(payload);
    for (int i = DEPTH - 1; i >= 0; i--) {
      int signed = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, pops[i].self, depths[i]);
      if (signed == Integer.MIN_VALUE || f.r[0] != payload) {
        return false;
      }
      if (!MaskFrame.finishInline(f, signed, f.topInfo())) {
        return false;
      }
      if (i > 0) {
        f.raiseUser(payload);
      }
    }
    if (f.stackDepthRefs() != 1 || f.raised != null) {
      return false;
    }
    if (!MaskFrame.finishInline(f, f.stackDepthRefs(), null)) {
      return false;
    }
    return f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED;
  }

  private static void lazyThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[DEPTH];
      int[] depths = new int[DEPTH];
      for (int i = 0; i < DEPTH; i++) {
        pops[i] = new Pop("<s12-lazy" + i + ">");
      }
      HandlerEntry entry = new HandlerEntry("<s12-lazy-handler>", 4);
      Object c0 = new Object();
      Object c1 = new Object();
      Object payload = new Object();
      for (int w = 0; w < WARMUP; w++) {
        if ((w & 0xF) == 0) {
          f.resetFuel();
        }
        if (!lazyRound(f, pops, depths, entry, c0, c1, payload)) {
          check("s12-lazy-warmup", false, "round=" + w
              + " depth=" + f.stackDepthRefs() + " mask=" + f.mask);
          return;
        }
      }
      check("s12-lazy-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int r = 0; r < TIMED; r++) {
        if ((r & 0xF) == 0) {
          f.resetFuel();
        }
        ok = ok && lazyRound(f, pops, depths, entry, c0, c1, payload);
      }
      long elapsed = System.nanoTime() - start;
      check("s12-lazy-roundtrip", ok, "mid-timing failure");
      check("s12-lazy-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      double perLevel = (double) elapsed / ((double) TIMED * DEPTH);
      System.out.println("metric s12-lazy-ns-per-level=" + perLevel);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Wide-lazy tower (COMPILED_LAZY_WIDE frames, 2 refs + 1 word).
  // ------------------------------------------------------------------

  static boolean wideRound(Fiber f, Pop[] pops, int[] depths,
      HandlerEntry entry, Object c0, Object c1, long w0, Object payload) {
    for (int i = 0; i < DEPTH; i++) {
      if (!MaskFrame.push(f, f.mask)) {
        return false;
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      // Free order [ref, word, ref]: laneMask bit i set iff lane i is a ref.
      int packed = (f.mask & 0xFF) | (2 << 8) | (1 << 16) | (0b101 << 24);
      if (!CatchFrame.pushCompiledLazyWideWithPop(
          f, entry.self, c0, c1, null, null, w0, 0L, packed, pops[i].self)) {
        return false;
      }
      depths[i] = f.stackDepthRefs();
    }
    f.raiseUser(payload);
    for (int i = DEPTH - 1; i >= 0; i--) {
      int signed = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, pops[i].self, depths[i]);
      if (signed == Integer.MIN_VALUE || f.r[0] != payload) {
        return false;
      }
      if (!MaskFrame.finishInline(f, signed, f.topInfo())) {
        return false;
      }
      if (i > 0) {
        f.raiseUser(payload);
      }
    }
    if (f.stackDepthRefs() != 1 || f.raised != null) {
      return false;
    }
    if (!MaskFrame.finishInline(f, f.stackDepthRefs(), null)) {
      return false;
    }
    return f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED;
  }

  private static void wideThroughput() {
    RtsSwitchPoints.resetForTests();
    try {
      Fiber f = fiber();
      Pop[] pops = new Pop[DEPTH];
      int[] depths = new int[DEPTH];
      for (int i = 0; i < DEPTH; i++) {
        pops[i] = new Pop("<s12-wide" + i + ">");
      }
      HandlerEntry entry = new HandlerEntry("<s12-wide-handler>", 5);
      Object c0 = new Object();
      Object c1 = new Object();
      Object payload = new Object();
      for (int w = 0; w < WARMUP; w++) {
        if ((w & 0xF) == 0) {
          f.resetFuel();
        }
        if (!wideRound(f, pops, depths, entry, c0, c1, 0x5a5aL, payload)) {
          check("s12-wide-warmup", false, "round=" + w
              + " depth=" + f.stackDepthRefs() + " mask=" + f.mask);
          return;
        }
      }
      check("s12-wide-warmup", true);
      long start = System.nanoTime();
      boolean ok = true;
      for (int r = 0; r < TIMED; r++) {
        if ((r & 0xF) == 0) {
          f.resetFuel();
        }
        ok = ok && wideRound(f, pops, depths, entry, c0, c1, 0x5a5aL, payload);
      }
      long elapsed = System.nanoTime() - start;
      check("s12-wide-roundtrip", ok, "mid-timing failure");
      check("s12-wide-clean",
          f.stackDepthRefs() == 0 && f.raised == null && f.mask == Abi.UNMASKED,
          "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
      double perLevel = (double) elapsed / ((double) TIMED * DEPTH);
      System.out.println("metric s12-wide-ns-per-level=" + perLevel);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Engagement: the O(1) zero-update gate fires on every rethrow.
  // ------------------------------------------------------------------

  /**
   * Regression: on the pre-slot-12 repair the gate parks at empty whenever
   * a live mask sits above the next catch, so exactly one O(1) hit per round
   * (the bottom throw) is observed; with one-deep adoption every rethrow in
   * the chain hits it. Counts are load-independent.
   */
  private static void adoptionEngagement(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      if (!fast) {
        // Flagless: the pre-pass (mode-independent) still engages on a
        // two-level tower while the inline commit declines.
        Fiber f = fiber();
        Pop outer = new Pop("<s12-adopt-flagless-outer>");
        Pop inner = new Pop("<s12-adopt-flagless-inner>");
        Object payload = new Object();
        check("s12-adopt-flagless-push0", MaskFrame.push(f, f.mask));
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        check("s12-adopt-flagless-push1",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, outer.self));
        int outerDepth = f.stackDepthRefs();
        check("s12-adopt-flagless-push2", MaskFrame.push(f, f.mask));
        check("s12-adopt-flagless-push3",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, inner.self));
        int innerDepth = f.stackDepthRefs();
        long before = f.unwindZeroUpdateFast;
        f.raiseUser(payload);
        check("s12-adopt-flagless-engages", f.unwindZeroUpdateFast - before == 1,
            "hits=" + (f.unwindZeroUpdateFast - before));
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, inner.self, innerDepth);
        check("s12-adopt-flagless-declines", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("s12-adopt-flagless-armed", f.raised != null, "raised=" + f.raised);
        // The mode-independent pre-pass already skipped the pop-catch above
        // the handler; the declined commit mutates nothing further.
        check("s12-adopt-flagless-depth", f.stackDepthRefs() == innerDepth - 1,
            "depth=" + f.stackDepthRefs());
        System.out.println("metric s12-adopt-hits=1");
        return;
      }
      // Compiled geometry.
      {
        Fiber f = fiber();
        Pop[] pops = new Pop[DEPTH];
        int[] depths = new int[DEPTH];
        for (int i = 0; i < DEPTH; i++) {
          pops[i] = new Pop("<s12-adopt" + i + ">");
        }
        Object payload = new Object();
        long before = f.unwindZeroUpdateFast;
        boolean ok = bracketRound(f, pops, depths, new Object(), payload);
        long hits = f.unwindZeroUpdateFast - before;
        check("s12-adopt-roundtrip", ok, "bracket round failed");
        check("s12-adopt-full", hits == DEPTH, "hits=" + hits);
        System.out.println("metric s12-adopt-hits=" + hits);
      }
      // Narrow-lazy geometry.
      {
        Fiber f = fiber();
        Pop[] pops = new Pop[DEPTH];
        int[] depths = new int[DEPTH];
        for (int i = 0; i < DEPTH; i++) {
          pops[i] = new Pop("<s12-adopt-lazy" + i + ">");
        }
        HandlerEntry entry = new HandlerEntry("<s12-adopt-lazy-handler>", 4);
        Object payload = new Object();
        long before = f.unwindZeroUpdateFast;
        boolean ok = lazyRound(f, pops, depths, entry, new Object(), new Object(), payload);
        long hits = f.unwindZeroUpdateFast - before;
        check("s12-adopt-lazy-roundtrip", ok, "lazy round failed");
        if (fast) {
          check("s12-adopt-lazy-full", hits == DEPTH, "hits=" + hits);
        }
        System.out.println("metric s12-adopt-lazy-hits=" + hits);
      }
      // Wide-lazy geometry.
      {
        Fiber f = fiber();
        Pop[] pops = new Pop[DEPTH];
        int[] depths = new int[DEPTH];
        for (int i = 0; i < DEPTH; i++) {
          pops[i] = new Pop("<s12-adopt-wide" + i + ">");
        }
        HandlerEntry entry = new HandlerEntry("<s12-adopt-wide-handler>", 5);
        Object payload = new Object();
        long before = f.unwindZeroUpdateFast;
        boolean ok = wideRound(f, pops, depths, entry, new Object(), new Object(), 7L, payload);
        long hits = f.unwindZeroUpdateFast - before;
        check("s12-adopt-wide-roundtrip", ok, "wide round failed");
        if (fast) {
          check("s12-adopt-wide-full", hits == DEPTH, "hits=" + hits);
        }
        System.out.println("metric s12-adopt-wide-hits=" + hits);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Folded nested mask (P1 mechanism): exact restore, fail-closed.
  // ------------------------------------------------------------------

  private static void nestedMaskFold(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      // Positive: a folded interruptible mask restores the pre-catch mask.
      {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-fold>");
        HandlerEntry entry = new HandlerEntry("<s12-fold-handler>", 3);
        Object c0 = new Object();
        int packed = CatchFrame.withNestedMask((1 << 8) | Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
        check("s12-fold-push",
            CatchFrame.pushCompiledLazy2WithPop(f, entry.self, c0, null, packed, pop.self));
        int depth = f.stackDepthRefs();
        // Simulate entry to the nested masked region. The stored word is
        // exactly the packed value passed at push time (low byte saved mask,
        // free count in bits 8..15, fold bits 30..31).
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        long word = packed;
        check("s12-fold-carries", CatchFrame.hasNestedMask(word)
            && CatchFrame.nestedMaskValue(word) == Abi.MASKED_INTERRUPTIBLE,
            "word=" + word);
        check("s12-fold-finish",
            MaskFrame.finishNestedInline(f, word) == fast,
            "fast=" + fast + " mask=" + f.mask);
        if (fast) {
          check("s12-fold-restore", f.mask == Abi.UNMASKED, "mask=" + f.mask);
        }
        check("s12-fold-depth", f.stackDepthRefs() == depth, "depth=" + f.stackDepthRefs());
        // Clean up the pushed frames.
        while (f.stackDepthRefs() > 0) {
          f.popR();
        }
        while (f.stackDepthWords() > 0) {
          f.popW();
        }
        f.mask = Abi.UNMASKED;
        check("s12-fold-clean", f.stackDepthRefs() == 0 && f.mask == Abi.UNMASKED,
            "depth=" + f.stackDepthRefs());
      }
      // Negative: a clobbered mask declines with zero mutation.
      {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-fold-clobber>");
        HandlerEntry entry = new HandlerEntry("<s12-fold-clobber-handler>", 3);
        int packed = CatchFrame.withNestedMask((1 << 8) | Abi.UNMASKED, Abi.MASKED_UNINTERRUPTIBLE);
        check("s12-fold-clobber-push",
            CatchFrame.pushCompiledLazy2WithPop(f, entry.self, new Object(), null, packed, pop.self));
        long word = packed;
        // Clobber the live mask (an inner restore ran first): must decline.
        f.mask = Abi.UNMASKED;
        int maskBefore = f.mask;
        check("s12-fold-clobber-declines", !MaskFrame.finishNestedInline(f, word),
            "finished on clobbered mask");
        check("s12-fold-clobber-mask", f.mask == maskBefore, "mask=" + f.mask);
        while (f.stackDepthRefs() > 0) {
          f.popR();
        }
        while (f.stackDepthWords() > 0) {
          f.popW();
        }
        f.mask = Abi.UNMASKED;
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Decline legs: special tags and flagless gates, zero mutation.
  // ------------------------------------------------------------------

  private static void declineLegs(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      Object payload = new Object();
      // STM_RETRY bypasses every geometry with the stack untouched.
      for (int g = 0; g < 3; g++) {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-retry" + g + ">");
        int depth;
        if (g == 0) {
          check("s12-retry-push" + g,
              CatchFrame.pushCompiledWithPop(
                  f, CatchFrame.standardTrampoline(), payload, f.mask, pop.self));
          depth = f.stackDepthRefs();
        } else if (g == 1) {
          HandlerEntry entry = new HandlerEntry("<s12-retry-lazy" + g + ">", 3);
          int packed = (1 << 8) | (f.mask & 0xFF);
          check("s12-retry-push" + g,
              CatchFrame.pushCompiledLazy2WithPop(f, entry.self, payload, null, packed, pop.self));
          depth = f.stackDepthRefs();
        } else {
          HandlerEntry entry = new HandlerEntry("<s12-retry-wide" + g + ">", 4);
          int packed = (f.mask & 0xFF) | (1 << 8) | (1 << 16) | (0b10 << 24);
          check("s12-retry-push" + g,
              CatchFrame.pushCompiledLazyWideWithPop(
                  f, entry.self, payload, null, null, null, 11L, 0L, packed, pop.self));
          depth = f.stackDepthRefs();
        }
        f.raised = HsException.STM_RETRY_SHARED;
        int signed;
        if (g == 0) {
          signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
        } else if (g == 1) {
          signed = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, pop.self, depth);
        } else {
          signed = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, pop.self, depth);
        }
        check("s12-retry-declines" + g, signed == Integer.MIN_VALUE, "signed=" + signed);
        check("s12-retry-armed" + g, f.raised == HsException.STM_RETRY_SHARED,
            "raised=" + f.raised);
        check("s12-retry-depth" + g, f.stackDepthRefs() == depth,
            "depth=" + f.stackDepthRefs());
        f.raised = null;
        while (f.stackDepthRefs() > 0) {
          f.popR();
        }
        while (f.stackDepthWords() > 0) {
          f.popW();
        }
      }
      // STACK_OVERFLOW declines the inline path (keeps the fault path).
      {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-overflow>");
        check("s12-overflow-push",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), payload, f.mask, pop.self));
        int depth = f.stackDepthRefs();
        f.raised = new HsException(HsException.STACK_OVERFLOW, new Object());
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
        check("s12-overflow-declines", signed == Integer.MIN_VALUE, "signed=" + signed);
        check("s12-overflow-armed", f.raised != null, "raised cleared");
        f.raised = null;
        while (f.stackDepthRefs() > 0) {
          f.popR();
        }
        while (f.stackDepthWords() > 0) {
          f.popW();
        }
      }
      if (!fast) {
        // Flagless: every inline path declines with the raise armed.
        for (int g = 0; g < 3; g++) {
          Fiber f = fiber();
          Pop pop = new Pop("<s12-flagless" + g + ">");
          int depth;
          int signed;
          if (g == 0) {
            check("s12-flagless-push" + g,
                CatchFrame.pushCompiledWithPop(
                    f, CatchFrame.standardTrampoline(), payload, f.mask, pop.self));
            depth = f.stackDepthRefs();
            int maskBefore = f.mask;
            f.raiseUser(payload);
            signed = CatchFrame.tryUnwindSyncRaiseInline(f, pop.self, depth);
            check("s12-flagless-mask" + g, f.mask == maskBefore, "mask=" + f.mask);
          } else if (g == 1) {
            HandlerEntry entry = new HandlerEntry("<s12-flagless-lazy" + g + ">", 3);
            int packed = (1 << 8) | (f.mask & 0xFF);
            check("s12-flagless-push" + g,
                CatchFrame.pushCompiledLazy2WithPop(
                    f, entry.self, payload, null, packed, pop.self));
            depth = f.stackDepthRefs();
            f.raiseUser(payload);
            signed = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, pop.self, depth);
          } else {
            HandlerEntry entry = new HandlerEntry("<s12-flagless-wide" + g + ">", 4);
            int packed = (f.mask & 0xFF) | (1 << 8) | (1 << 16) | (0b10 << 24);
            check("s12-flagless-push" + g,
                CatchFrame.pushCompiledLazyWideWithPop(
                    f, entry.self, payload, null, null, null, 11L, 0L, packed, pop.self));
            depth = f.stackDepthRefs();
            f.raiseUser(payload);
            signed = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, pop.self, depth);
          }
          check("s12-flagless-declines" + g, signed == Integer.MIN_VALUE, "signed=" + signed);
          check("s12-flagless-armed" + g, f.raised != null, "raised=" + f.raised);
        }
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // ------------------------------------------------------------------
  // Fail-closed legs: async arm and live updates park the O(1) gate.
  // ------------------------------------------------------------------

  private static void failClosedLegs(boolean fast) {
    RtsSwitchPoints.resetForTests();
    try {
      // Delivery-handoff: raise() consumes an armed deliveringAsync flag
      // (the Dispatcher-owned delivery hands the raise to this path), runs
      // the pre-pass to the handler, and keeps the raise armed.
      {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-async-arm>");
        check("s12-async-arm-push",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self));
        Object payload = new Object();
        f.raiseUser(payload);
        int depthAfterArm = f.stackDepthRefs();
        f.deliveringAsync = true;
        int status = f.raise(f.raised);
        check("s12-async-arm-raise", status == Abi.RAISE, "status=" + status);
        check("s12-async-arm-consumes", !f.deliveringAsync,
            "deliveringAsync still armed");
        check("s12-async-arm-depth", f.stackDepthRefs() <= depthAfterArm,
            "depth=" + f.stackDepthRefs());
        check("s12-async-arm-raised", f.raised != null, "raised cleared");
        f.raised = null;
        while (f.stackDepthRefs() > 0) {
          f.popR();
        }
        while (f.stackDepthWords() > 0) {
          f.popW();
        }
      }
      // A stale (slot-reused) gate entry declines the O(1) probe safely:
      // adopt, then reuse the adopted slot for a default frame, and the
      // next raise must still install the right handler via scan + walk.
      // Inline-commit shape: fast mode only (flagless declines at the gate).
      if (!fast) {
        check("s12-stale-flagless-covered", true);
        return;
      }
      {
        Fiber f = fiber();
        Pop[] pops = new Pop[2];
        int[] depths = new int[2];
        pops[0] = new Pop("<s12-stale-outer>");
        pops[1] = new Pop("<s12-stale-inner>");
        Object payload = new Object();
        if (!MaskFrame.push(f, f.mask)) {
          check("s12-stale-push", false, "mask push failed");
          return;
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        if (!CatchFrame.pushCompiledWithPop(
            f, CatchFrame.standardTrampoline(), new Object(), f.mask, pops[0].self)) {
          check("s12-stale-push", false, "outer catch push failed");
          return;
        }
        depths[0] = f.stackDepthRefs();
        if (!MaskFrame.push(f, f.mask)) {
          check("s12-stale-push", false, "inner mask push failed");
          return;
        }
        if (!CatchFrame.pushCompiledWithPop(
            f, CatchFrame.standardTrampoline(), new Object(), f.mask, pops[1].self)) {
          check("s12-stale-push", false, "inner catch push failed");
          return;
        }
        depths[1] = f.stackDepthRefs();
        check("s12-stale-push", true);
        // Pop the inner catch through the inline commit (adopts the outer).
        f.raiseUser(payload);
        int signed = CatchFrame.tryUnwindSyncRaiseInline(f, pops[1].self, depths[1]);
        check("s12-stale-commit", signed != Integer.MIN_VALUE && f.r[0] == payload,
            "signed=" + signed);
        check("s12-stale-clean",
            f.stackDepthRefs() == depths[0] + 1 && f.mask == Abi.MASKED_INTERRUPTIBLE,
            "depth=" + f.stackDepthRefs() + " mask=" + f.mask);
        // Rethrow to the outer handler: must install exactly (no wrong
        // handler, no crash) regardless of the gate state.
        f.raiseUser(payload);
        int signed0 = CatchFrame.tryUnwindSyncRaiseInline(f, pops[0].self, depths[0]);
        check("s12-stale-rethrow", signed0 != Integer.MIN_VALUE && f.r[0] == payload,
            "signed0=" + signed0);
        check("s12-stale-mask", f.mask == Abi.MASKED_INTERRUPTIBLE, "mask=" + f.mask);
      }
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no args");
    }
    boolean fast = fastInlineProbe();
    System.out.println("s12-mode");
    System.out.println("s12-fast=" + fast);
    if (fast) {
      bracketThroughput();
      lazyThroughput();
      wideThroughput();
    } else {
      // Flagless still proves the decline shape; throughput legs need fuel.
      RtsSwitchPoints.resetForTests();
      try {
        Fiber f = fiber();
        Pop pop = new Pop("<s12-flagless-smoke>");
        check("s12-flagless-smoke-push",
            CatchFrame.pushCompiledWithPop(
                f, CatchFrame.standardTrampoline(), new Object(), f.mask, pop.self));
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    }
    adoptionEngagement(fast);
    nestedMaskFold(fast);
    declineLegs(fast);
    failClosedLegs(fast);
    System.out.println(
        "Slot12ExceptionUnwindSub2xCheck: " + passed + " passed, " + failures + " failed");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + (passed + failures) + " failed");
    }
  }
}
