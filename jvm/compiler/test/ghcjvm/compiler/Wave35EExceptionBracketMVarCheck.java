// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.MVar;
import ghcjvm.rts.RtsSwitchPoints;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 35E Gate-1 regression suite: deep nested {@code bracket_} +
 * {@code onException} rethrow chains over a single uncontended {@code MVar}
 * (the {@code exception-catch-unwind:sync} warm shape: 64 nested
 * {@code bracket_} frames, each cleanup running {@code modifyMVar_} and
 * re-raising up the stack).
 *
 * <p>Covers the Wave 35E deltas in exclusively owned files:
 * <ul>
 *   <li>{@code CatchFrame}: the nested rethrow-chain inline path (one fused
 *       catch per level, exact per-level payload delivery, signed-depth
 *       accounting, and full ref/word/mask balance after every level).</li>
 *   <li>{@code MVar}: the uncontended single-cap {@code take#}/{@code put#}
 *       fast paths (hit identity, bank-untouched contract, miss identity)
 *       and the {@code take}/{@code put} Fiber-entry contract.</li>
 *   <li>{@code ExceptionFamily}: every {@code ghcjvm/rts} owner referenced
 *       by the emitted {@code catch#}/{@code mask*#}/{@code raise#} bytecode
 *       stays inside {@link Loader#RTS_ALLOWLIST}, so {@code Loader.check}
 *       keeps passing without an ADR.</li>
 * </ul>
 *
 * <p>Also pins the neighboring invariants the slice must not move:
 * async-{@code throwTo} delivery guards decline inline work with zero
 * mutation (INV-RTS-002), {@code Mask}/{@code Unmask} restore on both normal
 * return and {@code raiseIO#} (INV-STACK-002), and the one-way prompt latch
 * retires the range pre-pass while the scan path keeps exact accounting
 * (ContinuationCapture prompt safety).
 *
 * <p>Run with the benchmark harness flags
 * ({@code -Dghcjvm.fastRuntime=true -Dghcjvm.allowUserFfi=true}) for the
 * fast-path legs; every leg also passes without the flags by asserting the
 * exact slow-path fallback contract instead.
 */
public final class Wave35EExceptionBracketMVarCheck {
  private Wave35EExceptionBracketMVarCheck() {}

  private static int checks;
  private static final List<String> FAILURES = new ArrayList<>();

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  /** Live fast-path probe: true once a sync MVar hit completes. */
  private static boolean mvarFastAvailable() {
    try {
      Fiber f = new Fiber(FUEL, LIMIT, false);
      MVar m = new MVar();
      Object v = new Object();
      return m.tryPutSyncFast(f, v) && m.tryTakeSyncFast(f) == v;
    } catch (Throwable t) {
      return false;
    }
  }

  public static int run() {
    FAILURES.clear();
    checks = 0;
    try {
      timingBracketChainRoundTrip();
      deepRethrowChainBalance();
      standardTrampolineMarker();
      modifyMVarFastPaths();
      asyncDeliveryGuards();
      maskRestoreSemantics();
      exceptionFamilyAllowlistParity();
      // The prompt latch retires the range pre-pass for the rest of this
      // JVM; it runs last so the inline legs above see the unlatched shape.
      promptLatchScanSafety();
      timingScanSlowPath();
    } catch (Exception e) {
      FAILURES.add("unexpected exception: " + e);
      e.printStackTrace(System.out);
    }
    if (FAILURES.isEmpty()) {
      System.out.println("WAVE35E-EXCEPTION-BRACKET-MVAR-CHECK: PASS (" + checks
          + " checks)");
    }
    return FAILURES.size();
  }

  public static void main(String[] args) throws Exception {
    if (run() != 0) {
      System.out.println("WAVE35E-EXCEPTION-BRACKET-MVAR-CHECK: FAILURES="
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
  private static final class NopCode extends ghcjvm.rts.Code {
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
   * Exotic custom-unwind probe: overrides {@code unwind} (so its unwind kind
   * is special, never default), but the scan path must decline it before the
   * commit ever runs this body.
   */
  private static final class ExoticCode extends ghcjvm.rts.Code {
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
    return Info.block(new NopCode("w35e-tramp"), 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);
  }

  // ------------------------------------------------------------------ legs

  /**
   * Micro-timing (pre prompt latch): one bracket_-shaped round trip (fused
   * catch push, {@code raiseUser}, inline unwind, mask epilogue). Prints
   * ns/op; never fails the suite.
   */
  private static void timingBracketChainRoundTrip() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Info popCatch = popCatchInfo("w35e-time-pop");
        Info tramp = catchTrampInfo();
        Object closure = new Object();
        Object payload = new Object();
        Fiber probe = freshFiber();
        probe.mask = Abi.UNMASKED;
        if (!CatchFrame.pushCompiledWithPop(probe, tramp, closure, Abi.UNMASKED, popCatch)) {
          System.out.println("w35e: timing skipped (push failed)");
          return;
        }
        int depth = probe.stackDepthRefs();
        probe.raiseUser(payload);
        if (CatchFrame.tryUnwindSyncRaiseInline(probe, popCatch, depth) == Integer.MIN_VALUE) {
          System.out.println("w35e: timing skipped (no inline grant in this mode)");
          return;
        }
        int iters = 500_000;
        Fiber f = new Fiber(50_000_000L, LIMIT, false);
        for (int i = 0; i < 50_000; i++) {
          bracketRoundTrip(f, popCatch, tramp, closure, payload);
        }
        for (int round = 0; round < 5; round++) {
          long start = System.nanoTime();
          for (int i = 0; i < iters; i++) {
            bracketRoundTrip(f, popCatch, tramp, closure, payload);
          }
          long elapsed = System.nanoTime() - start;
          System.out.printf("w35e: timing bracket round trip %d %.1f ns/op (%d iters)%n",
              round, (double) elapsed / iters, iters);
        }
      });
    } catch (Throwable t) {
      check("w35e: timing bracket", false, String.valueOf(t));
    }
  }

  /** One bracket_-shaped round trip; asserts exact frame accounting. */
  private static void bracketRoundTrip(Fiber f, Info popCatch, Info tramp,
      Object closure, Object payload) throws Exception {
    f.mask = Abi.UNMASKED;
    if (!MaskFrame.push(f, Abi.UNMASKED)) {
      throw new IllegalStateException("mask push: " + f.faultMessage());
    }
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!CatchFrame.pushCompiledWithPop(f, tramp, closure, Abi.MASKED_INTERRUPTIBLE, popCatch)) {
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
    // The return value tracks the fast gate (false without harness flags);
    // the accounting below is the mode-independent contract.
    MaskFrame.finishInline(f, sd, null);
    // Pop the level mask: finishInline pops exactly the top MaskFrame.
    MaskFrame.finishInline(f, f.stackDepthRefs(), null);
    if (f.stackDepthRefs() != depth - 5 || f.stackDepthWords() != words - 2
        || f.mask != Abi.UNMASKED || f.raised != null) {
      throw new IllegalStateException(
          "unbalanced: refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords()
              + " mask=" + f.mask);
    }
  }

  /**
   * The sync rethrow chain: 8 nested {@code bracket_} levels (mask frame +
   * fused catch each, UNMASKED raise context like the real {@code restore}
   * boundary), one {@code raiseUser} per level from the inside out, exact
   * per-level payload delivery and full ref/word/mask balance after every
   * level. Mirrors {@code syncRound}: the handler of level N re-raises into
   * level N-1's catch.
   */
  private static void deepRethrowChainBalance() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        final int levels = 8;
        Fiber f = freshFiber();
        f.mask = Abi.UNMASKED;
        Info tramp = catchTrampInfo();
        Info[] pops = new Info[levels];
        Object[] closures = new Object[levels];
        Object[] payloads = new Object[levels];
        int[] depths = new int[levels];
        int[] words = new int[levels];
        for (int i = 0; i < levels; i++) {
          pops[i] = popCatchInfo("w35e-chain-pop-" + i);
          closures[i] = new Object();
          payloads[i] = new Object();
          depths[i] = f.stackDepthRefs();
          words[i] = f.stackDepthWords();
          if (!MaskFrame.push(f, Abi.UNMASKED)) {
            throw new IllegalStateException("mask push " + i + ": " + f.faultMessage());
          }
          f.mask = Abi.MASKED_INTERRUPTIBLE;
          if (!CatchFrame.pushCompiledWithPop(
              f, tramp, closures[i], Abi.MASKED_INTERRUPTIBLE, pops[i])) {
            throw new IllegalStateException("catch push " + i + ": " + f.faultMessage());
          }
        }
        check("w35e: chain pushes 8 nested bracket levels",
            f.stackDepthRefs() == depths[0] + 8 * 5
                && f.stackDepthWords() == words[0] + 8 * 2,
            "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        for (int i = levels - 1; i >= 0; i--) {
          f.raiseUser(payloads[i]);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, pops[i], depths[i] + 5);
          check("w35e: chain level " + i + " installs with its payload",
              sd != Integer.MIN_VALUE && f.r[0] == payloads[i] && f.raised == null
                  && f.mask == Abi.MASKED_INTERRUPTIBLE,
              "sd=" + sd + " r0-ok=" + (f.r[0] == payloads[i]) + " mask=" + f.mask);
          check("w35e: chain level " + i + " signed depth encodes no restore",
              sd == -f.stackDepthRefs(),
              "sd=" + sd + " refs=" + f.stackDepthRefs());
          f.takeR(0);
          MaskFrame.finishInline(f, sd, null);
          int md = f.stackDepthRefs();
          boolean maskOnTop = f.topInfo() == MaskFrame.frame();
          if (maskOnTop) {
            MaskFrame.finishInline(f, md, null);
          }
          check("w35e: chain level " + i + " mask frame restores UNMASKED",
              maskOnTop && f.mask == Abi.UNMASKED,
              "onTop=" + maskOnTop + " mask=" + f.mask);
          check("w35e: chain level " + i + " balances frames exactly",
              f.stackDepthRefs() == depths[i] && f.stackDepthWords() == words[i],
              "refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
        }
        check("w35e: chain fully unwound to baseline",
            f.stackDepthRefs() == depths[0] && f.stackDepthWords() == words[0]
                && f.mask == Abi.UNMASKED && f.raised == null,
            "refs=" + f.stackDepthRefs() + " mask=" + f.mask);
      });
    } catch (Throwable t) {
      check("w35e: rethrow chain", false, String.valueOf(t));
    }
  }

  /**
   * Wave 35E marker contract: codegen-emitted sites store the canonical
   * marker instead of a per-site trampoline block. The singleton is stable
   * and standard-named; every unwind geometry that discards the slot
   * (retry bypass, inline install, exotic decline) keeps exact accounting
   * with the marker in place, and dispatching through the marker stays
   * possible because it is a fully functional trampoline.
   */
  private static void standardTrampolineMarker() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        check("w35e: marker singleton is stable",
            CatchFrame.standardTrampoline() != null
                && CatchFrame.standardTrampoline() == CatchFrame.standardTrampoline(),
            String.valueOf(CatchFrame.standardTrampoline()));
        check("w35e: marker carries the standard name",
            "<catch-handler>".equals(CatchFrame.standardTrampoline().name),
            CatchFrame.standardTrampoline().name);
        // Retry bypass with the marker: no handler runs, mask restores.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-marker-retry-pop");
          if (!CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          f.raised = new HsException(HsException.STM_RETRY, new Object());
          f.mask = Abi.MASKED_INTERRUPTIBLE;
          int st = CatchFrame.compiledFrame().code.unwind(f);
          // The direct unwind pops the fused triple (handler, trampoline,
          // COMPILED) plus the saved word; popCatch stays for the
          // dispatcher, and the retry propagates with the saved mask.
          check("w35e: marker retry bypasses with the saved mask",
              st == Abi.RAISE && f.raised != null && f.mask == Abi.UNMASKED
                  && f.stackDepthRefs() == refsBefore - 3
                  && f.stackDepthWords() == wordsBefore - 1,
              "st=" + st + " mask=" + f.mask + " refs=" + f.stackDepthRefs());
        }
        // Inline install with the marker: exact balance, payload delivered.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-marker-inline-pop");
          if (!CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int depth = f.stackDepthRefs();
          int words = f.stackDepthWords();
          Object payload = new Object();
          f.raised = new HsException(HsException.USER, payload);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
          check("w35e: marker inline install keeps exact accounting",
              sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                  && f.mask == Abi.MASKED_INTERRUPTIBLE
                  && sd == f.stackDepthRefs()
                  && f.stackDepthRefs() == depth - 3
                  && f.stackDepthWords() == words,
              "sd=" + sd + " refs=" + f.stackDepthRefs());
          f.takeR(0);
          MaskFrame.finishInline(f, sd, null);
        }
        // Exotic above with the marker: declines with zero mutation.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-marker-exotic-pop");
          if (!CatchFrame.pushCompiledWithPop(
              f, CatchFrame.standardTrampoline(), new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          ExoticCode exotic = new ExoticCode("w35e-marker-exotic");
          if (!f.reserve(0, 1)) {
            throw new IllegalStateException("reserve: " + f.faultMessage());
          }
          f.pushInfo(exotic.entry);
          f.raised = new HsException(HsException.USER, new Object());
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          check("w35e: marker exotic above declines", sd == Integer.MIN_VALUE,
              "sd=" + sd);
          check("w35e: marker exotic mutates nothing",
              f.stackDepthRefs() == refsBefore + 1
                  && f.stackDepthWords() == wordsBefore && f.raised != null,
              "refs=" + f.stackDepthRefs());
        }
      });
    } catch (Throwable t) {
      check("w35e: trampoline marker", false, String.valueOf(t));
    }
  }

  /**
   * The {@code modifyMVar_} shape at RTS level: uncontended {@code take#} /
   * {@code put#} pairs. A hit never touches the caller bank (the generated
   * code moves the payload straight from its local); a miss is the dedicated
   * {@link MVar#FAST_MISS} sentinel, never a staged null. The Fiber-entry
   * {@code take}/{@code put} keep the exact CONTINUE + value contract with
   * no frame pushed.
   */
  private static void modifyMVarFastPaths() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        // The probe is the ground truth (the MVar static fold reads the
        // live flags at MVar class-load, which happens inside this
        // withProp): it must be deterministic across repeats.
        boolean fast = mvarFastAvailable();
        check("w35e: mvar fast probe is deterministic",
            fast == mvarFastAvailable(), "fast=" + fast);
        // Empty take misses with the sentinel in both modes (the gate runs
        // before any mode check that could stage a null).
        {
          Fiber f = freshFiber();
          MVar m = new MVar();
          Object miss = m.tryTakeSyncFast(f);
          check("w35e: empty take misses with FAST_MISS",
              miss == MVar.FAST_MISS, "miss=" + miss);
        }
        // Full-cell put misses (parks on the slow path) without consuming.
        // Setup goes through the slow entry so this leg runs in both modes.
        {
          Fiber f = freshFiber();
          MVar m = new MVar();
          Object v = new Object();
          f.r[1] = v;
          if (m.put(f) != Abi.CONTINUE) {
            throw new IllegalStateException("setup put parked");
          }
          Object seen = m.tryReadSyncFast(f);
          check("w35e: full put misses without consuming",
              !m.tryPutSyncFast(f, new Object())
                  && (fast ? seen == v : seen == MVar.FAST_MISS),
              "cell disturbed, seen=" + seen + " fast=" + fast);
        }
        if (fast) {
          // Hit pair: banks untouched, values flow, no frame pushed.
          Fiber f = freshFiber();
          MVar m = new MVar();
          Object bankR0 = new Object();
          Object bankR1 = new Object();
          f.r[0] = bankR0;
          f.r[1] = bankR1;
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          Object v = new Object();
          check("w35e: fast put hits", m.tryPutSyncFast(f, v), "missed");
          check("w35e: fast put leaves the caller bank untouched",
              f.r[0] == bankR0 && f.r[1] == bankR1,
              "r0=" + f.r[0] + " r1=" + f.r[1]);
          Object got = m.tryTakeSyncFast(f);
          check("w35e: fast take delivers the payload",
              got == v && f.r[0] == bankR0 && f.r[1] == bankR1,
              "got=" + got);
          check("w35e: fast pair pushes no frame",
              f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore,
              "refs=" + f.stackDepthRefs());
          // 2000 modifyMVar_-shaped pairs stay balanced and exact.
          Object cur = new Object();
          if (!m.tryPutSyncFast(f, cur)) {
            throw new IllegalStateException("pair setup missed");
          }
          for (int i = 0; i < 2000; i++) {
            Object a = m.tryTakeSyncFast(f);
            if (a == MVar.FAST_MISS) {
              throw new IllegalStateException("pair take missed at " + i);
            }
            Object b = new Object();
            if (!m.tryPutSyncFast(f, b)) {
              throw new IllegalStateException("pair put missed at " + i);
            }
            cur = b;
          }
          Object last = m.tryTakeSyncFast(f);
          check("w35e: 2000 take/put pairs stay exact and balanced",
              last == cur && f.stackDepthRefs() == refsBefore
                  && f.stackDepthWords() == wordsBefore && f.r[0] == bankR0,
              "last-ok=" + (last == cur));
        }
        // Fiber-entry contract in both modes: CONTINUE + value, no frame.
        {
          Fiber f = freshFiber();
          MVar m = new MVar();
          Object v = new Object();
          f.r[1] = v;
          int refsBefore = f.stackDepthRefs();
          int st = m.put(f);
          Object w = new Object();
          f.r[1] = w;
          int st2 = m.take(f);
          check("w35e: put/take entries return CONTINUE with the value",
              st == Abi.CONTINUE && st2 == Abi.CONTINUE && f.r[0] == v,
              "st=" + st + "/" + st2 + " r0=" + f.r[0]);
          check("w35e: entries push no frame",
              f.stackDepthRefs() == refsBefore, "refs=" + f.stackDepthRefs());
        }
      });
    } catch (Throwable t) {
      check("w35e: mvar fast paths", false, String.valueOf(t));
    }
  }

  /**
   * Async delivery guards (INV-RTS-002): an armed async state misses every
   * inline path with zero mutation — the work reaches the dispatcher poll
   * boundary instead of being skipped by an inline hit.
   */
  private static void asyncDeliveryGuards() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        // In-flight async delivery declines the sync unwind with the stack
        // exactly as found.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-async-pop");
          Info tramp = catchTrampInfo();
          if (!CatchFrame.pushCompiledWithPop(f, tramp, new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          f.raised = new HsException(HsException.USER, new Object());
          f.deliveringAsync = true;
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          check("w35e: deliveringAsync declines the inline unwind",
              sd == Integer.MIN_VALUE, "sd=" + sd);
          check("w35e: deliveringAsync mutates nothing",
              f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
                  && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
          f.deliveringAsync = false;
        }
        // The MVar sync gates miss while delivery is armed.
        {
          Fiber f = freshFiber();
          MVar m = new MVar();
          Object v = new Object();
          f.deliveringAsync = true;
          try {
            check("w35e: armed take misses", m.tryTakeSyncFast(f) == MVar.FAST_MISS,
                "hit while armed");
            check("w35e: armed put misses", !m.tryPutSyncFast(f, v), "hit while armed");
            check("w35e: armed read misses", m.tryReadSyncFast(f) == MVar.FAST_MISS,
                "hit while armed");
          } finally {
            f.deliveringAsync = false;
          }
        }
        // A pending poll at an unmask boundary forces a dispatcher bounce
        // (fuel zeroed) instead of an inline resume past the delivery point.
        {
          Fiber f = freshFiber();
          if (!MaskFrame.push(f, Abi.UNMASKED)) {
            throw new IllegalStateException("mask push: " + f.faultMessage());
          }
          int depth = f.stackDepthRefs();
          f.pollFlags = 1;
          try {
            boolean resumed = MaskFrame.finishInline(f, depth, null);
            check("w35e: polled unmask bounces to the dispatcher",
                !resumed && f.fuel == 0L, "resumed=" + resumed + " fuel=" + f.fuel);
          } finally {
            f.pollFlags = 0;
            f.fuel = FUEL;
          }
        }
      });
    } catch (Throwable t) {
      check("w35e: async guards", false, String.valueOf(t));
    }
  }

  /**
   * Mask/Unmask restoration on both exits (INV-STACK-002): normal return
   * restores through {@code finishInline}, and a synchronous
   * {@code raiseIO#} out of a masked region restores the raise-context mask
   * with the handler installed masked at least interruptibly.
   */
  private static void maskRestoreSemantics() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        // Normal return: pushed mask restores the entry mask exactly.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          if (!MaskFrame.push(f, Abi.UNMASKED)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          f.mask = Abi.MASKED_UNINTERRUPTIBLE;
          int depth = f.stackDepthRefs();
          int words = f.stackDepthWords();
          MaskFrame.finishInline(f, depth, null);
          check("w35e: normal return restores the entry mask",
              f.mask == Abi.UNMASKED
                  && f.stackDepthRefs() == depth - 1 && f.stackDepthWords() == words - 1,
              "mask=" + f.mask + " refs=" + f.stackDepthRefs());
        }
        // raiseIO# out of a masked region: the fused catch installs inline,
        // the UNMASKED raise context pushes its restore, and the handler
        // runs masked at least interruptibly.
        {
          Fiber f = freshFiber();
          f.mask = Abi.MASKED_INTERRUPTIBLE;
          Info popCatch = popCatchInfo("w35e-maskraise-pop");
          Info tramp = catchTrampInfo();
          if (!CatchFrame.pushCompiledWithPop(
              f, tramp, new Object(), Abi.MASKED_INTERRUPTIBLE, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int depth = f.stackDepthRefs();
          int words = f.stackDepthWords();
          f.mask = Abi.UNMASKED;
          Object payload = new Object();
          f.raiseUser(payload);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
          check("w35e: raise out of unmasked region installs masked",
              sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                  && f.mask == Abi.MASKED_INTERRUPTIBLE,
              "sd=" + sd + " mask=" + f.mask);
          check("w35e: raise pushes the UNMASKED restore", sd == f.stackDepthRefs(),
              "sd=" + sd + " refs=" + f.stackDepthRefs());
          f.takeR(0);
          MaskFrame.finishInline(f, sd, null);
          check("w35e: restore pops back to UNMASKED",
              f.mask == Abi.UNMASKED
                  && f.stackDepthRefs() == depth - 4 && f.stackDepthWords() == words - 1,
              "mask=" + f.mask + " refs=" + f.stackDepthRefs());
        }
        // Already-masked raise installs with no restore pushed.
        {
          Fiber f = freshFiber();
          f.mask = Abi.MASKED_UNINTERRUPTIBLE;
          Info popCatch = popCatchInfo("w35e-maskedraise-pop");
          Info tramp = catchTrampInfo();
          if (!CatchFrame.pushCompiledWithPop(
              f, tramp, new Object(), Abi.MASKED_UNINTERRUPTIBLE, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int depth = f.stackDepthRefs();
          Object payload = new Object();
          f.raiseUser(payload);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, depth);
          check("w35e: masked raise installs with no restore",
              sd != Integer.MIN_VALUE && sd == -f.stackDepthRefs()
                  && f.mask == Abi.MASKED_UNINTERRUPTIBLE && f.r[0] == payload,
              "sd=" + sd + " mask=" + f.mask);
          f.takeR(0);
        }
      });
    } catch (Throwable t) {
      check("w35e: mask restore", false, String.valueOf(t));
    }
  }

  /**
   * {@code Loader.check} parity for the exception family: every
   * {@code ghcjvm/rts} owner the {@code catch#}/{@code mask*#}/{@code
   * raise#} emitters reference ({@code pushCompiledWithPop}, {@code
   * popCompiledInline}, {@code tryUnwindSyncRaiseInline}, {@code MaskFrame}
   * push/finish, {@code Fiber} raise/mask lanes, {@code Info} trampolines,
   * {@code HsException} wrappers, {@code RtsExceptions} placeholders,
   * {@code Con} payloads) is inside {@link Loader#RTS_ALLOWLIST}, so
   * generated catch/mask sites keep passing {@code Loader.check} without an
   * ADR. {@code MVar} membership is pinned too: the {@code takeMVar#}/
   * {@code putMVar#} sites call it. (The owners live in the <em>emitted</em>
   * bytecode as runtime {@code ClassDesc} values, so the leg pins the
   * exact emitted set rather than the emitter's own constant pool, which
   * only carries the emitter's {@code java.util} scaffolding.)
   */
  private static void exceptionFamilyAllowlistParity() {
    try {
      check("w35e: allowlist pins CatchFrame",
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/CatchFrame"), "missing");
      check("w35e: allowlist pins MaskFrame",
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/MaskFrame"), "missing");
      check("w35e: allowlist pins MVar",
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/MVar"), "missing");
      check("w35e: allowlist pins Fiber",
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Fiber"), "missing");
      check("w35e: allowlist pins Info",
          Loader.RTS_ALLOWLIST.contains("ghcjvm/rts/Info"), "missing");
      String[] emitted = {
          "ghcjvm/rts/Fiber",
          "ghcjvm/rts/CatchFrame",
          "ghcjvm/rts/MaskFrame",
          "ghcjvm/rts/Info",
          "ghcjvm/rts/HsException",
          "ghcjvm/rts/RtsExceptions",
          "ghcjvm/rts/Con",
      };
      List<String> outside = new ArrayList<>();
      for (String o : emitted) {
        if (!Loader.RTS_ALLOWLIST.contains(o) && !o.startsWith("ghcjvm/rts/Con$")
            && !o.startsWith("ghcjvm/rts/UnboxedRet$")) {
          outside.add(o);
        }
      }
      check("w35e: every emitted RTS owner is allowlisted", outside.isEmpty(),
          outside.toString());
    } catch (Throwable t) {
      check("w35e: allowlist parity", false, String.valueOf(t));
    }
  }

  /**
   * Prompt safety (runs last): the one-way prompt latch retires the
   * range-unwind pre-pass while the scan path keeps exact accounting, so a
   * captured continuation is never bulk-cleared under a prompt.
   * ContinuationCapture-style exotic frames above the catch decline with
   * zero mutation in both latch states.
   */
  private static void promptLatchScanSafety() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        check("w35e: prompts unlatch in a fresh JVM",
            RtsSwitchPoints.isNoPrompts(), "already latched");
        RtsSwitchPoints.invalidateNoPrompts();
        check("w35e: latch retires prompts one way",
            !RtsSwitchPoints.isNoPrompts(), "still latched clear");
        // The retired pre-pass leaves the stack untouched.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-latch-pop");
          Info tramp = catchTrampInfo();
          if (!CatchFrame.pushCompiledWithPop(
              f, tramp, new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          Object payload = new Object();
          f.raiseUser(payload);
          check("w35e: latched raise leaves the stack untouched",
              f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore
                  && f.raised != null,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          // Above-0 streamlined commit: the fused catch (4 refs, 1 word)
          // pops and the UNMASKED raise-context restore pushes (1 ref,
          // 1 word), so refs settle at refsBefore - 3 and words return to
          // baseline with the handler masked interruptibly.
          check("w35e: latched install keeps exact accounting",
              sd != Integer.MIN_VALUE && f.r[0] == payload && f.raised == null
                  && f.mask == Abi.MASKED_INTERRUPTIBLE
                  && sd == f.stackDepthRefs()
                  && f.stackDepthRefs() == refsBefore - 3
                  && f.stackDepthWords() == wordsBefore,
              "sd=" + sd + " refs=" + f.stackDepthRefs()
                  + " words=" + f.stackDepthWords());
          f.takeR(0);
          MaskFrame.finishInline(f, sd, null);
        }
        // Exotic (prompt-like custom unwind) frames above the catch decline
        // with zero mutation.
        {
          Fiber f = freshFiber();
          f.mask = Abi.UNMASKED;
          Info popCatch = popCatchInfo("w35e-exotic-pop");
          Info tramp = catchTrampInfo();
          if (!CatchFrame.pushCompiledWithPop(
              f, tramp, new Object(), Abi.UNMASKED, popCatch)) {
            throw new IllegalStateException("push: " + f.faultMessage());
          }
          int refsBefore = f.stackDepthRefs();
          int wordsBefore = f.stackDepthWords();
          ExoticCode exotic = new ExoticCode("w35e-exotic");
          if (!f.reserve(0, 1)) {
            throw new IllegalStateException("reserve: " + f.faultMessage());
          }
          f.pushInfo(exotic.entry);
          Object payload = new Object();
          f.raiseUser(payload);
          int sd = CatchFrame.tryUnwindSyncRaiseInline(f, popCatch, refsBefore);
          check("w35e: exotic above declines post latch", sd == Integer.MIN_VALUE,
              "sd=" + sd);
          check("w35e: exotic mutates nothing post latch",
              f.stackDepthRefs() == refsBefore + 1
                  && f.stackDepthWords() == wordsBefore && f.raised != null
                  && f.topInfo() == exotic.entry,
              "refs=" + f.stackDepthRefs() + " raised=" + f.raised);
        }
      });
    } catch (Throwable t) {
      check("w35e: prompt latch", false, String.valueOf(t));
    }
  }

  /** Micro-timing (post latch): the same round trip via the scan path. */
  private static void timingScanSlowPath() {
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Info popCatch = popCatchInfo("w35e-timeb-pop");
        Info tramp = catchTrampInfo();
        Object closure = new Object();
        Object payload = new Object();
        Fiber probe = freshFiber();
        probe.mask = Abi.UNMASKED;
        if (!CatchFrame.pushCompiledWithPop(probe, tramp, closure, Abi.UNMASKED, popCatch)) {
          System.out.println("w35e: timing-B skipped (push failed)");
          return;
        }
        int depth = probe.stackDepthRefs();
        probe.raiseUser(payload);
        if (CatchFrame.tryUnwindSyncRaiseInline(probe, popCatch, depth) == Integer.MIN_VALUE) {
          System.out.println("w35e: timing-B skipped (no inline grant in this mode)");
          return;
        }
        int iters = 500_000;
        Fiber f = new Fiber(50_000_000L, LIMIT, false);
        for (int i = 0; i < 50_000; i++) {
          bracketRoundTrip(f, popCatch, tramp, closure, payload);
        }
        for (int round = 0; round < 5; round++) {
          long start = System.nanoTime();
          for (int i = 0; i < iters; i++) {
            bracketRoundTrip(f, popCatch, tramp, closure, payload);
          }
          long elapsed = System.nanoTime() - start;
          System.out.printf("w35e: timing scan round trip %d %.1f ns/op (%d iters)%n",
              round, (double) elapsed / iters, iters);
        }
      });
    } catch (Throwable t) {
      check("w35e: timing scan", false, String.valueOf(t));
    }
  }
}
