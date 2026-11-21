// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.KillThreadOps;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.RtsExceptions;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 35A Gate-1 regression suite: zero-bounce synchronous and asynchronous
 * exception catch/unwind fast paths (the {@code exception-catch-unwind}
 * dashboard cluster: {@code sync}, {@code cancel-O0}, {@code async}).
 *
 * <p>Covers the Wave 35A deltas in exclusively owned files:
 * <ul>
 *   <li>{@code CatchFrame}: the startup-folded {@code allowUserFfi} grant
 *       (steady-state static read, live toggle fallback), the reordered
 *       {@code tryUnwindSyncRaiseInline} guards, and {@code ThunkUpdate}
 *       acceptance in the scan-slow path (exact blackhole settlement
 *       inline, exotic frames still decline with zero mutation).</li>
 *   <li>{@code KillThreadOps}: the startup-folded cross-scheduler park
 *       gate plus the single kind-word resume fast check (verdict-identical
 *       to {@code Dispatcher.hasResumeNext}).</li>
 *   <li>{@code MaskFrame}: direct unwind/restore contract (audited; no
 *       hot-path change needed — the fold already lives in its
 *       {@code FAST_RUNTIME}).</li>
 * </ul>
 *
 * <p>Run in both modes: {@code ... Wave35AExceptionCatchUnwindFastCheck}
 * with default flags and with {@code -Dghcjvm.fastRuntime=true
 * -Dghcjvm.allowUserFfi=true}. Legs needing the FFI grant arm it live via
 * {@code withProp}; legs asserting pre-pass parking run before the prompt
 * latch leg (which one-way retires the range pre-pass for the rest of the
 * JVM, forcing the scan-slow path deterministically).
 */
public final class Wave35AExceptionCatchUnwindFastCheck {
  private Wave35AExceptionCatchUnwindFastCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      timingSyncInlineFastPath();
      syncInlineHappyPath();
      retryDeclineParity();
      promptLatchedUpdateScanSlow();
      exoticDeclinePostLatch();
      maskUpdateCombinedScanSlow();
      timingScanSlowPath();
      maskUnwindDirect();
      updateRevertDirect();
      killThreadGate();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE35A-EXCEPTION-CATCH-UNWIND-FAST-CHECK: PASS (" + checks
          + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE35A-EXCEPTION-CATCH-UNWIND-FAST-CHECK: FAILURES="
          + FAILURES.size());
      for (String f : FAILURES) {
        System.out.println("FAIL " + f);
      }
      System.exit(1);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    checks++;
    if (!ok) {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
    } else {
      System.out.println("ok " + name);
    }
  }

  private interface ThrowingRunnable {
    void run() throws Exception;
  }

  private static void withProp(String key, String value, ThrowingRunnable body) throws Exception {
    String saved = System.getProperty(key);
    System.setProperty(key, value);
    try {
      body.run();
    } finally {
      if (saved == null) {
        System.clearProperty(key);
      } else {
        System.setProperty(key, saved);
      }
    }
  }

  private static Fiber freshFiber() {
    return new Fiber(FUEL, LIMIT, false);
  }

  // ------------------------------------------------------------ scaffolding

  /** Default-unwind probe frame (counts pops only through depth changes). */
  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /**
   * Exotic custom-unwind probe: overrides {@code unwind} (so its
   * {@code unwindKind} is special, never default), but the scan-slow path
   * must decline it before the commit ever runs this body.
   */
  private static final class ExoticCode extends Code {
    final Info entry;

    ExoticCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.CONTINUE;
    }

    @Override
    public int unwind(Fiber f) {
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 0, 0, 1);
  }

  private static Info catchTrampInfo() {
    return Info.block(new NopCode("w35a-tramp"), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
  }

  private static Thunk freshThunk(String name) {
    return new Thunk(Info.thunk(new NopCode(name + "-body"), 0, name));
  }

  // ------------------------------------------------------------ legs

  /**
   * Micro-timing A (pre prompt latch): the tight sync round-trip the {@code
   * sync} benchmark hammers — fused catch push, {@code raiseUser}, inline
   * unwind, product epilogue. Prints ns/op; never fails the suite.
   */
  private static void timingSyncInlineFastPath() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber probe = freshFiber();
        probe.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-timeA-pop");
        Info tramp = catchTrampInfo();
        if (!CatchFrame.pushCompiledWithPop(
            probe, tramp, new Object(), Abi.UNMASKED, popCatch)) {
          System.out.println("w35a: timing-A skipped (push failed)");
          return;
        }
        int depth = probe.stackDepthRefs();
        Object payload = new Object();
        probe.raiseUser(payload);
        if (CatchFrame.tryUnwindSyncRaiseInline(probe, popCatch, depth) == Integer.MIN_VALUE) {
          System.out.println("w35a: timing-A skipped (no inline grant in this mode)");
          return;
        }
        int iters = 1_000_000;
        Fiber f = new Fiber(50_000_000L, LIMIT, false);
        Object closure = new Object();
        // Warmup: balance-checked, so a frame-accounting bug trips here.
        for (int i = 0; i < 100_000; i++) {
          roundTrip(f, popCatch, tramp, closure, payload);
        }
        // Multi-round: a shared 10-core host injects scheduling noise, so
        // every round is printed and the best (least-interrupted) round is
        // the comparison signal.
        for (int round = 0; round < 5; round++) {
          long start = System.nanoTime();
          for (int i = 0; i < iters; i++) {
            roundTrip(f, popCatch, tramp, closure, payload);
          }
          long elapsed = System.nanoTime() - start;
          System.out.printf("w35a: timing-A sync-inline round %d %.1f ns/op (%d iters)%n",
              round, (double) elapsed / iters, iters);
        }
      });
    } catch (Throwable t) {
      check("w35a: timing-A", false, String.valueOf(t));
    }
  }

  /** One product-faithful sync round-trip; asserts exact frame accounting. */
  private static void roundTrip(Fiber f, Info popCatch, Info tramp, Object closure, Object payload)
      throws Exception {
    f.mask = Abi.UNMASKED;
    if (!CatchFrame.pushCompiledWithPop(f, tramp, closure, Abi.UNMASKED, popCatch)) {
      throw new IllegalStateException("push: " + f.faultMessage());
    }
    int depth = f.stackDepthRefs();
    int words = f.stackDepthWords();
    f.raiseUser(payload);
    int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
    if (sd == Integer.MIN_VALUE) {
      throw new IllegalStateException("inline declined mid-timing");
    }
    if (f.r[0] != payload) {
      throw new IllegalStateException("payload lost");
    }
    f.takeR(0);
    MaskFrame.finishInline(f, sd, null);
    if (f.stackDepthRefs() != depth - 4 || f.stackDepthWords() != words - 1
        || f.mask != Abi.UNMASKED || f.raised != null) {
      throw new IllegalStateException(
          "unbalanced: refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords()
              + " mask=" + f.mask);
    }
  }

  /**
   * Happy path with full frame accounting: pre-pass parks on COMPILED, the
   * inline path installs, the signed depth encodes the pushed restore, and
   * the product epilogue balances refs/words/mask exactly.
   */
  private static void syncInlineHappyPath() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-happy-pop");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Object payload = new Object();
        f.raiseUser(payload);
        check("w35a: happy pre-pass parks on COMPILED",
            f.stackDepthRefs() == depth - 1 && f.topInfo() == CatchFrame.compiledFrame(),
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
        check("w35a: happy installs inline",
            sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                && f.mask == Abi.MASKED_INTERRUPTIBLE,
            "sd=" + sd + " r0=" + f.r[0] + " mask=" + f.mask);
        check("w35a: happy signed depth encodes the restore", sd == f.stackDepthRefs(),
            "sd=" + sd + " refs=" + f.stackDepthRefs());
        f.takeR(0);
        MaskFrame.finishInline(f, sd, null);
        check("w35a: happy epilogue balances frames",
            f.stackDepthRefs() == depth - 4 && f.stackDepthWords() == words - 1
                && f.mask == Abi.UNMASKED,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords() + " mask=" + f.mask);
      });
    } catch (Throwable t) {
      check("w35a: happy path", false, String.valueOf(t));
    }
  }

  /**
   * Decline parity in both modes: {@code STM_RETRY} and a foreign pop-catch
   * decline with zero mutation, with or without the FFI grant.
   */
  private static void retryDeclineParity() {
    try {
      for (String mode : List.of("plain", "ffi")) {
        ThrowingRunnable body = () -> {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35a-decline-pop");
          Info tramp = catchTrampInfo();
          Object handlerClosure = new Object();
          if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          f.raised = new HsException(HsException.STM_RETRY, new Object());
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          check("w35a: retry declines (" + mode + ")", sd == Integer.MIN_VALUE, "sd=" + sd);
          check("w35a: retry mutates nothing (" + mode + ")",
              f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
                  && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
          f.raised = new HsException(HsException.USER, new Object());
          Info foreign = popCatchInfo("w35a-foreign-pop");
          int sd2 = CatchFrame.tryUnwindSyncRaiseInline(f, foreign, refsBefore);
          check("w35a: foreign pop declines (" + mode + ")", sd2 == Integer.MIN_VALUE,
              "sd=" + sd2);
          check("w35a: foreign mutates nothing (" + mode + ")",
              f.stackDepthRefs() == refsBefore && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
        };
        if (mode.equals("ffi")) {
          withProp("ghcjvm.allowUserFfi", "true", body);
        } else {
          body.run();
        }
      }
    } catch (Throwable t) {
      check("w35a: decline parity", false, String.valueOf(t));
    }
  }

  /**
   * Wave 35A core: a forced-thunk {@code ThunkUpdate} above the fused catch
   * settles inline through the scan-slow path. The prompt latch retires the
   * range pre-pass for the rest of this JVM (mirroring a real prompt /
   * segmented stack, the only states that reach the scan), so the raise
   * leaves the stack untouched and the inline path runs the exact
   * {@code ThunkUpdate.unwind} effect: the blackhole publishes the re-raise
   * instead of declining to the dispatcher.
   */
  private static void promptLatchedUpdateScanSlow() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        RtsSwitchPoints.invalidateNoPrompts();
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-update-pop");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        int words = f.stackDepthWords();
        Thunk target = freshThunk("w35a-update");
        if (!f.reserve(0, 2)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushR(target);
        f.pushInfo(ThunkUpdate.frame());
        Object payload = new Object();
        f.raiseUser(payload);
        check("w35a: latched raise leaves the stack untouched",
            f.stackDepthRefs() == depth + 2 && f.topInfo() == ThunkUpdate.frame()
                && f.raised != null,
            "refs=" + f.stackDepthRefs() + " top=" + f.topInfo());
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
        check("w35a: update-above installs inline via scan-slow",
            sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                && f.mask == Abi.MASKED_INTERRUPTIBLE,
            "sd=" + sd + " r0=" + f.r[0] + " mask=" + f.mask);
        check("w35a: update-above settles the blackhole",
            target.stateAcquire() == Thunk.INDIRECTION, "state=" + target.stateAcquire());
        check("w35a: update-above balances frames",
            sd == depth - 3 && f.stackDepthRefs() == depth - 3
                && f.stackDepthWords() == words,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      });
    } catch (Throwable t) {
      check("w35a: update scan-slow", false, String.valueOf(t));
    }
  }

  /**
   * Exotic frames still decline with zero mutation once the pre-pass is
   * retired: the scan meets a custom-unwind frame and bails before touching
   * the stack.
   */
  private static void exoticDeclinePostLatch() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-exotic-pop");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        int words = f.stackDepthWords();
        ExoticCode exotic = new ExoticCode("w35a-exotic");
        if (!f.reserve(0, 1)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushInfo(exotic.entry);
        Object payload = new Object();
        f.raiseUser(payload);
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
        check("w35a: exotic above declines", sd == Integer.MIN_VALUE, "sd=" + sd);
        check("w35a: exotic mutates nothing",
            f.stackDepthRefs() == depth + 1 && f.stackDepthWords() == words
                && f.raised != null && f.topInfo() == exotic.entry,
            "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
      });
    } catch (Throwable t) {
      check("w35a: exotic decline", false, String.valueOf(t));
    }
  }

  /**
   * Combined mask + update above the catch: the commit restores the mask,
   * settles the blackhole, pops the fused catch, and installs under the
   * raise-context mask with exact ref/word accounting.
   */
  private static void maskUpdateCombinedScanSlow() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-combo-pop");
        Info tramp = catchTrampInfo();
        Object handlerClosure = new Object();
        if (!CatchFrame.pushCompiledWithPop(f, tramp, handlerClosure, Abi.UNMASKED, popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        int words = f.stackDepthWords();
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + f.faultMessage());
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        Thunk target = freshThunk("w35a-combo");
        if (!f.reserve(0, 2)) {
          throw new IllegalStateException("reserve: " + f.faultMessage());
        }
        f.pushR(target);
        f.pushInfo(ThunkUpdate.frame());
        Object payload = new Object();
        f.raiseUser(payload);
        int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
        check("w35a: mask+update installs inline",
            sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                && f.mask == Abi.MASKED_INTERRUPTIBLE
                && target.stateAcquire() == Thunk.INDIRECTION,
            "sd=" + sd + " r0=" + f.r[0] + " mask=" + f.mask
                + " state=" + target.stateAcquire());
        // Above frames (1 mask ref + 2 update refs) and the fused catch
        // (4 refs, 1 word) popped; the UNMASKED raise context pushes one
        // 1W1R restore, so refs = depth-4+1 and words return to baseline.
        check("w35a: mask+update balances frames",
            sd == depth - 3 && f.stackDepthRefs() == depth - 3
                && f.stackDepthWords() == words,
            "sd=" + sd + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      });
    } catch (Throwable t) {
      check("w35a: mask+update scan-slow", false, String.valueOf(t));
    }
  }

  /** Micro-timing B (post latch): the same round-trip via the scan-slow path. */
  private static void timingScanSlowPath() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber probe = freshFiber();
        probe.mask = Abi.UNMASKED;
        Info popCatch = popCatchInfo("w35a-timeB-pop");
        Info tramp = catchTrampInfo();
        if (!CatchFrame.pushCompiledWithPop(
            probe, tramp, new Object(), Abi.UNMASKED, popCatch)) {
          System.out.println("w35a: timing-B skipped (push failed)");
          return;
        }
        int depth = probe.stackDepthRefs();
        Object payload = new Object();
        probe.raiseUser(payload);
        if (CatchFrame.tryUnwindSyncRaiseInline(probe, popCatch, depth) == Integer.MIN_VALUE) {
          System.out.println("w35a: timing-B skipped (no inline grant in this mode)");
          return;
        }
        int iters = 1_000_000;
        Fiber f = new Fiber(50_000_000L, LIMIT, false);
        Object closure = new Object();
        for (int i = 0; i < 100_000; i++) {
          roundTrip(f, popCatch, tramp, closure, payload);
        }
        for (int round = 0; round < 5; round++) {
          long start = System.nanoTime();
          for (int i = 0; i < iters; i++) {
            roundTrip(f, popCatch, tramp, closure, payload);
          }
          long elapsed = System.nanoTime() - start;
          System.out.printf("w35a: timing-B scan-slow round %d %.1f ns/op (%d iters)%n",
              round, (double) elapsed / iters, iters);
        }
      });
    } catch (Throwable t) {
      check("w35a: timing-B", false, String.valueOf(t));
    }
  }

  /** {@code MaskFrame.unwind} restores the saved mask and keeps raising. */
  private static void maskUnwindDirect() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.raised = new HsException(HsException.USER, new Object());
      int st = MaskFrame.frame().code.unwind(f);
      check("w35a: mask unwind restores and raises",
          st == Abi.RAISE && f.mask == Abi.UNMASKED && f.raised != null,
          "st=" + st + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w35a: mask unwind", false, String.valueOf(t));
    }
  }

  /**
   * {@code ThunkUpdate} revert branch: a {@code STACK_OVERFLOW} unwind
   * reverts instead of publishing (base behavior — re-forcing with more
   * stack re-runs the body; no wedged blackhole).
   */
  private static void updateRevertDirect() {
    try {
      Fiber f = freshFiber();
      f.mask = Abi.UNMASKED;
      Thunk target = freshThunk("w35a-revert");
      if (!f.reserve(0, 2)) {
        throw new IllegalStateException("reserve: " + f.faultMessage());
      }
      f.pushR(target);
      f.pushInfo(ThunkUpdate.frame());
      f.raised = new HsException(HsException.STACK_OVERFLOW, RtsExceptions.stackOverflow());
      int st = ThunkUpdate.frame().code.unwind(f);
      check("w35a: overflow unwind reverts the thunk",
          st == Abi.RAISE && target.stateAcquire() == Thunk.UNEVALUATED,
          "st=" + st + " state=" + target.stateAcquire());
    } catch (Throwable t) {
      check("w35a: update revert", false, String.valueOf(t));
    }
  }

  /**
   * {@code KillThreadOps} fast gates: the bounded inline-continuation gate
   * tracks the fast runtime in both launch modes and always declines for
   * checking fibers (INV-RTS-002: checking fibers keep the exact
   * dispatcher boundary).
   */
  private static void killThreadGate() {
    try {
      Fiber f = freshFiber();
      check("w35a: canResumeInline tracks the fast gate",
          KillThreadOps.canResumeInline(f) == FAST, "fast=" + FAST);
      Fiber checking = new Fiber(FUEL, LIMIT, true);
      check("w35a: canResumeInline declines when checking",
          !KillThreadOps.canResumeInline(checking), "checking inline granted");
      f.pollFlags = 1;
      try {
        check("w35a: canResumeInline declines when polled",
            !KillThreadOps.canResumeInline(f), "polled inline granted");
      } finally {
        f.pollFlags = 0;
      }
    } catch (Throwable t) {
      check("w35a: kill gate", false, String.valueOf(t));
    }
  }
}
