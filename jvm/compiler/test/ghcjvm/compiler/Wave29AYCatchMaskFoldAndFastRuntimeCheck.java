// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.rts.Abi;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.JvmDirectSupport;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29AY check: {@code FAST_RUNTIME} decoupling, lazy {@code ScanSlow}
 * inline unwind, and nested-{@code MaskFrame} tag-bit folding.
 *
 * <p>Leg A (pure-profile decoupling): under an explicit pure profile ({@code
 * -Dghcjvm.allowUserFfi=false}, {@code ghcjvm.fastRuntime} unset) the inline
 * {@code catch#}/{@code mask#} fast paths stay active (narrow/wide pop,
 * sync-raise commit, unmask finish) while the FFI permission stays closed
 * (no direct handler transfer on the cold path); an explicit {@code
 * -Dghcjvm.fastRuntime=false} still declines the inline paths; {@link
 * JvmDirectSupport#maxDepth()} stays frozen at the 64-step default ({@link
 * JvmDirectSupport#FAST_DEFAULT_MAX_DEPTH}).
 *
 * <p>Leg B (lazy ScanSlow): bounded {@code <= 64}-ref inline unwind for
 * {@code COMPILED_LAZY_HANDLER} and {@code COMPILED_LAZY_WIDE} over {@link
 * MaskFrame}, {@link ThunkUpdate} (blackhole settles exactly), and
 * default-unwind frames — mixed runs commit with zero handler {@code Pap};
 * longer runs, custom-unwind frames, disallowed tags, and armed guards
 * decline with zero mutation.
 *
 * <p>Leg C (P1 fold mechanism + unmask half): tag-bit pack/unpack
 * round-trips, {@link MaskFrame#finishNestedInline} success/decline parity,
 * folded raise round-trips (narrow + wide), the folded cold unwind, and the
 * reordered unmask probe.
 *
 * <p>Run with NO {@code -Dghcjvm.*} flags (pure profile): {@code java -cp
 * <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.Wave29AYCatchMaskFoldAndFastRuntimeCheck}. The harness
 * normalizes the profile properties itself before any RTS class loads, so
 * the legs are hermetic. Functional checks only; no timing loops.
 */
public final class Wave29AYCatchMaskFoldAndFastRuntimeCheck {
  private Wave29AYCatchMaskFoldAndFastRuntimeCheck() {}

  private static int passed;
  private static final List<String> FAILURES = new ArrayList<>();

  private static final long FUEL = 1_000_000L;
  private static final int LIMIT = 1 << 20;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name + ": " + detail);
      System.out.println("FAIL " + name + ": " + detail);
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

  private static Fiber freshFiber(boolean checking) {
    return new Fiber(FUEL, LIMIT, checking);
  }

  private static Con.W1 boxVal(long v) {
    return new Con.W1(Info.constructor("Box", 1, new byte[] {Abi.REP_INT}), v);
  }

  /** Default-unwind probe frame (identity unwind only, like Wave 32F NeverRuns). */
  private static final class NopCode extends Code {
    final Info entry;

    NopCode(String name) {
      this.entry = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("probe");
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  /** Custom-unwind probe frame: the ScanSlow legs must decline above it. */
  private static final class CustomUnwind extends Code {
    final Info self;

    CustomUnwind(String name) {
      this.self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      throw new UnsupportedOperationException("probe");
    }

    @Override
    public int unwind(Fiber f) {
      throw new UnsupportedOperationException("probe unwind must not run");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Info popCatchInfo(String name) {
    return Info.block(new NopCode(name + "-probe"), 0, Abi.RETURN_POINT, name, 0, 1, 0, 0);
  }

  /**
   * Probe handler entry: records the delivered registers and answers
   * {@code Box(4242)} with {@code DONE}. On inline paths it must NEVER run
   * (the generated site invokes the {@code $direct} worker instead).
   */
  private static final class ProbeHandler extends Code {
    final Info entry;
    final Object[] seen = new Object[3];
    boolean ran;

    ProbeHandler(String name, int freeCount) {
      this.entry = Info.block(this, 0, Abi.FUNCTION, name, 0, freeCount + 1, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      ran = true;
      seen[0] = f.r[0];
      seen[1] = f.r[1];
      seen[2] = f.r[2];
      f.r[0] = boxVal(4242);
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return entry;
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: Wave29AYCatchMaskFoldAndFastRuntimeCheck");
    }
    // Pure profile FIRST, before any RTS class loads (class-load folds read
    // these once): explicit allowUserFfi=false, fastRuntime unset,
    // maxDepth unset. Everything below then observes the pure profile
    // deterministically, regardless of runner flags.
    String savedFast = System.getProperty("ghcjvm.fastRuntime");
    String savedFfi = System.getProperty("ghcjvm.allowUserFfi");
    String savedMaxDepth = System.getProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    System.setProperty("ghcjvm.allowUserFfi", "false");
    System.clearProperty("ghcjvm.fastRuntime");
    System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
    try {
      maxDepthFrozen();
      pureFastActivation();
      explicitFalseDeclines();
      narrowScanSlowCommits();
      narrowScanSlowDeclines();
      wideScanSlow();
      tagBitRoundtrip();
      finishNestedInlineLegs();
      foldedRaiseRoundtrips();
      foldedColdUnwind();
      unmaskProbeParity();
    } finally {
      if (savedFast == null) {
        System.clearProperty("ghcjvm.fastRuntime");
      } else {
        System.setProperty("ghcjvm.fastRuntime", savedFast);
      }
      if (savedFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", savedFfi);
      }
      if (savedMaxDepth == null) {
        System.clearProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY);
      } else {
        System.setProperty(JvmDirectSupport.JVM_DIRECT_MAX_DEPTH_PROPERTY, savedMaxDepth);
      }
    }
    if (!FAILURES.isEmpty()) {
      System.out.println("Wave29AYCatchMaskFoldAndFastRuntimeCheck: " + passed + " passed, "
          + FAILURES.size() + " failed");
      for (String fl : FAILURES) {
        System.out.println("FAIL " + fl);
      }
      System.exit(1);
    }
    System.out.println("Wave29AYCatchMaskFoldAndFastRuntimeCheck: " + passed + " passed, 0 failed");
  }

  // ------------------------------------------------- Leg A: pure-profile decoupling

  /** {@code maxDepth()} stays frozen at the 64-step default under pure (no per-call lookup). */
  private static void maxDepthFrozen() {
    try {
      check("w29ay: maxDepth frozen at 64 under pure",
          JvmDirectSupport.maxDepth() == JvmDirectSupport.FAST_DEFAULT_MAX_DEPTH
              && JvmDirectSupport.maxDepth() == 64,
          "was " + JvmDirectSupport.maxDepth());
      check("w29ay: jvmDirect speculation enabled under pure", JvmDirectSupport.enabled(),
          "disabled?!");
    } catch (Throwable t) {
      check("w29ay: maxDepth frozen", false, String.valueOf(t));
    }
  }

  /**
   * Pure profile ({@code allowUserFfi=false} explicit, {@code fastRuntime}
   * unset): narrow/wide pops, sync-raise commits, and unmask finishes stay
   * inline, while the FFI permission reads closed.
   */
  private static void pureFastActivation() {
    try {
      check("w29ay: pure closes user FFI", !Boolean.getBoolean("ghcjvm.allowUserFfi"),
          "allowUserFfi=" + System.getProperty("ghcjvm.allowUserFfi"));
      // Narrow lazy pop stays inline.
      Fiber f = freshFiber(false);
      ProbeHandler probe = new ProbeHandler("w29ay-pure-n", 1);
      Object c0 = new Object();
      Info popCatch = popCatchInfo("w29ay-pure-n");
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, Abi.UNMASKED, popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      boolean ok = CatchFrame.popCompiledLazy2Inline(f, popCatch, depth);
      check("w29ay: pure narrow pop inline",
          ok && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0 && !probe.ran,
          "ok=" + ok + " ran=" + probe.ran);
      // Wide lazy pop stays inline.
      Fiber fw = freshFiber(false);
      ProbeHandler probeW = new ProbeHandler("w29ay-pure-w", 2);
      Info popCatchW = popCatchInfo("w29ay-pure-w");
      int packedW = (2 << 8) | (1 << 16) | (0b101 << 24);
      if (!CatchFrame.pushCompiledLazyWideWithPop(fw, probeW.entry, new Object(), new Object(),
          null, null, 7L, 0L, packedW, popCatchW)) {
        throw new IllegalStateException("wide push: " + fw.faultMessage());
      }
      int depthW = fw.stackDepthRefs();
      boolean okW = CatchFrame.popCompiledLazyWideInline(fw, popCatchW, depthW);
      check("w29ay: pure wide pop inline",
          okW && fw.stackDepthRefs() == 0 && fw.stackDepthWords() == 0 && !probeW.ran,
          "ok=" + okW + " ran=" + probeW.ran);
      // Narrow sync raise commits above-0.
      Fiber g = freshFiber(false);
      ProbeHandler probe2 = new ProbeHandler("w29ay-pure-r", 1);
      Info popCatch2 = popCatchInfo("w29ay-pure-r");
      if (!CatchFrame.pushCompiledLazy2WithPop(g, probe2.entry, new Object(), null,
          Abi.UNMASKED, popCatch2)) {
        throw new IllegalStateException("push: " + g.faultMessage());
      }
      int depth2 = g.stackDepthRefs();
      g.raised = new HsException(HsException.USER, boxVal(5));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(g, popCatch2, depth2);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(g, sd, null);
      check("w29ay: pure narrow raise inline",
          finished && g.raised == null && g.r[0] instanceof Con.W1 w && w.w0 == 5
              && !probe2.ran && g.mask == Abi.UNMASKED,
          "sd=" + sd + " r0=" + g.r[0]);
      // Unmask stays inline.
      Fiber m = freshFiber(false);
      if (!MaskFrame.push(m, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + m.faultMessage());
      }
      int mrefs = m.stackDepthRefs();
      boolean mok = MaskFrame.finishInline(m, mrefs, null);
      check("w29ay: pure unmask inline", mok && m.mask == Abi.UNMASKED, "ok=" + mok);
    } catch (Throwable t) {
      check("w29ay: pure activation", false, String.valueOf(t));
    }
  }

  /** An explicit {@code -Dghcjvm.fastRuntime=false} still declines the inline paths. */
  private static void explicitFalseDeclines() {
    try {
      withProp("ghcjvm.fastRuntime", "false", () -> {
        Fiber f = freshFiber(false);
        ProbeHandler probe = new ProbeHandler("w29ay-slow-n", 1);
        Info popCatch = popCatchInfo("w29ay-slow-n");
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, null, null, Abi.UNMASKED,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        int depth = f.stackDepthRefs();
        long fuelBefore = f.fuel;
        // Pop-first, verdict-second (like the compiled pop and
        // MaskFrame.finishInline): a geometry match always frees the dead
        // frame; the gate only withholds the inline-continuation verdict
        // (and the fuel decrement). The dispatcher owns the rest.
        boolean popped = CatchFrame.popCompiledLazy2Inline(f, popCatch, depth);
        check("w29ay: explicit-false narrow pop declines",
            !popped && f.stackDepthRefs() == depth - 5 && f.stackDepthWords() == 0
                && f.fuel == fuelBefore,
            "popped=" + popped + " refs=" + f.stackDepthRefs());
        Fiber g = freshFiber(false);
        ProbeHandler probe2 = new ProbeHandler("w29ay-slow-r", 1);
        Info popCatch2 = popCatchInfo("w29ay-slow-r");
        if (!CatchFrame.pushCompiledLazy2WithPop(g, probe2.entry, null, null, Abi.UNMASKED,
            popCatch2)) {
          throw new IllegalStateException("push: " + g.faultMessage());
        }
        int depth2 = g.stackDepthRefs();
        g.raised = new HsException(HsException.USER, boxVal(6));
        check("w29ay: explicit-false narrow raise declines",
            CatchFrame.tryUnwindSyncRaiseLazy2Inline(g, popCatch2, depth2) == Integer.MIN_VALUE
                && g.raised != null,
            "committed?!");
        Fiber m = freshFiber(false);
        if (!MaskFrame.push(m, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + m.faultMessage());
        }
        check("w29ay: explicit-false unmask declines",
            !MaskFrame.finishInline(m, m.stackDepthRefs(), null), "finished?!");
      });
    } catch (Throwable t) {
      check("w29ay: explicit-false declines", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg B: lazy ScanSlow

  /** Pushes one narrow lazy frame (plus its popCatch) with explicit captures. */
  private static final class NarrowPushed {
    ProbeHandler probe;
    Info popCatch;
    int depth;
  }

  private static NarrowPushed pushNarrow(Fiber f, Object c0, Object c1, int savedMask,
      String tag) {
    ProbeHandler probe = new ProbeHandler("w29ay-n-" + tag, c1 != null ? 2 : (c0 != null ? 1 : 0));
    Info popCatch = popCatchInfo("w29ay-n-" + tag);
    if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, c1, savedMask, popCatch)) {
      throw new IllegalStateException("push " + tag + ": " + f.faultMessage());
    }
    NarrowPushed p = new NarrowPushed();
    p.probe = probe;
    p.popCatch = popCatch;
    p.depth = f.stackDepthRefs();
    return p;
  }

  private static void pushThunkUpdate(Fiber f, Thunk target) {
    if (!f.reserve(0, 2)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushR(target);
    f.pushInfo(ThunkUpdate.frame());
  }

  /** Narrow ScanSlow commits over MaskFrame / ThunkUpdate / default runs (zero Pap). */
  private static void narrowScanSlowCommits() {
    // One MaskFrame above.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, new Object(), null, Abi.UNMASKED, "mask1");
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.raised = new HsException(HsException.USER, boxVal(70));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: narrow scanslow over mask",
          finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 70
              && !p.probe.ran && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "sd=" + sd + " r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w29ay: narrow scanslow over mask", false, String.valueOf(t));
    }
    // One live ThunkUpdate above: blackhole settles exactly, then commits.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, new Object(), new Object(), Abi.UNMASKED, "thunk1");
      Info thunkInfo = Info.thunk(new NopCode("w29ay-th"), 0, "w29ay-thunk");
      Thunk target = new Thunk(thunkInfo);
      pushThunkUpdate(f, target);
      f.raised = new HsException(HsException.USER, boxVal(71));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: narrow scanslow over update",
          finished && target.stateAcquire() == Thunk.INDIRECTION
              && f.r[0] instanceof Con.W1 w && w.w0 == 71 && !p.probe.ran,
          "sd=" + sd + " state=" + target.stateAcquire());
    } catch (Throwable t) {
      check("w29ay: narrow scanslow over update", false, String.valueOf(t));
    }
    // One default-unwind frame above.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "def1");
      f.pushInfo(new NopCode("w29ay-def").entry);
      f.raised = new HsException(HsException.USER, boxVal(72));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: narrow scanslow over default",
          finished && f.r[0] instanceof Con.W1 w && w.w0 == 72 && !p.probe.ran,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: narrow scanslow over default", false, String.valueOf(t));
    }
    // Mixed run: mask + update + default above (mask_ entered from UNMASKED).
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, new Object(), null, Abi.UNMASKED, "mixed");
      if (!MaskFrame.push(f, f.mask)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Info thunkInfo = Info.thunk(new NopCode("w29ay-thm"), 0, "w29ay-thunkm");
      Thunk target = new Thunk(thunkInfo);
      pushThunkUpdate(f, target);
      f.pushInfo(new NopCode("w29ay-defm").entry);
      f.raised = new HsException(HsException.USER, boxVal(73));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: narrow scanslow mixed",
          finished && target.stateAcquire() == Thunk.INDIRECTION
              && f.r[0] instanceof Con.W1 w && w.w0 == 73 && !p.probe.ran && sd > 0
              && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "sd=" + sd + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29ay: narrow scanslow mixed", false, String.valueOf(t));
    }
  }

  /** Narrow ScanSlow fail-closed parity: every disallowed shape declines untouched. */
  private static void narrowScanSlowDeclines() {
    // Longer than 64 refs declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "toolong");
      for (int i = 0; i < 65; i++) {
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + f.faultMessage());
        }
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, boxVal(74));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      check("w29ay: narrow scanslow over-64 declines",
          sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
              && f.stackDepthWords() == words,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: narrow scanslow over-64 declines", false, String.valueOf(t));
    }
    // A custom-unwind frame above declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "custom");
      f.pushInfo(new CustomUnwind("w29ay-custom").self);
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, boxVal(75));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      check("w29ay: narrow scanslow custom declines",
          sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
              && f.stackDepthWords() == words,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: narrow scanslow custom declines", false, String.valueOf(t));
    }
    // Disallowed raise tags decline untouched.
    for (String tag : new String[] {HsException.STM_RETRY, HsException.STACK_OVERFLOW}) {
      try {
        Fiber f = freshFiber(false);
        NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "tag-" + tag);
        int refs = f.stackDepthRefs();
        int words = f.stackDepthWords();
        f.raised = new HsException(tag, null);
        int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, refs);
        check("w29ay: narrow scanslow " + tag + " declines",
            sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
                && f.stackDepthWords() == words,
            "sd=" + sd);
      } catch (Throwable t) {
        check("w29ay: narrow scanslow " + tag + " declines", false, String.valueOf(t));
      }
    }
    // Drained fuel declines.
    try {
      Fiber f = new Fiber(1, LIMIT, false);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "fuel");
      f.raised = new HsException(HsException.USER, boxVal(76));
      check("w29ay: narrow scanslow fuel declines",
          CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth) == Integer.MIN_VALUE
              && f.raised != null,
          "committed?!");
    } catch (Throwable t) {
      check("w29ay: narrow scanslow fuel declines", false, String.valueOf(t));
    }
    // Checking fibers never take the inline path.
    try {
      Fiber f = freshFiber(true);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "checking");
      f.raised = new HsException(HsException.USER, boxVal(77));
      check("w29ay: narrow scanslow checking declines",
          CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth) == Integer.MIN_VALUE
              && f.raised != null,
          "committed?!");
    } catch (Throwable t) {
      check("w29ay: narrow scanslow checking declines", false, String.valueOf(t));
    }
    // An armed poll word declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      NarrowPushed p = pushNarrow(f, null, null, Abi.UNMASKED, "poll");
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, boxVal(78));
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      boolean armed = f.pollFlags != 0;
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, p.popCatch, p.depth);
      check("w29ay: narrow scanslow poll declines",
          !armed || (sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
              && f.stackDepthWords() == words),
          "armed=" + armed + " sd=" + sd);
      f.skipAsyncPoll = false;
      f.refreshPollFlags();
    } catch (Throwable t) {
      check("w29ay: narrow scanslow poll declines", false, String.valueOf(t));
    }
  }

  /** Pushes one wide lazy frame (plus its popCatch) with explicit lanes. */
  private static final class WidePushed {
    ProbeHandler probe;
    Info popCatch;
    int depth;
  }

  private static WidePushed pushWide(Fiber f, Object c0, Object c1, Object c2, Object c3,
      long w0, long w1, int refCount, int wordCount, int laneMask, int savedMask, String tag) {
    ProbeHandler probe = new ProbeHandler("w29ay-w-" + tag, refCount + wordCount);
    Info popCatch = popCatchInfo("w29ay-w-" + tag);
    int packed = (savedMask & 0xFF) | (refCount << 8) | (wordCount << 16) | (laneMask << 24);
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, probe.entry, c0, c1, c2, c3, w0, w1, packed,
        popCatch)) {
      throw new IllegalStateException("wide push " + tag + ": " + f.faultMessage());
    }
    WidePushed p = new WidePushed();
    p.probe = probe;
    p.popCatch = popCatch;
    p.depth = f.stackDepthRefs();
    return p;
  }

  /** Wide ScanSlow commits and fail-closed parity (subset mirroring the narrow legs). */
  private static void wideScanSlow() {
    // Mask above a 2-ref/1-word frame commits.
    try {
      Fiber f = freshFiber(false);
      WidePushed p = pushWide(f, new Object(), new Object(), null, null, 7L, 0L, 2, 1, 0b101,
          Abi.UNMASKED, "mask1");
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.raised = new HsException(HsException.USER, boxVal(80));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: wide scanslow over mask",
          finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 80
              && !p.probe.ran && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "sd=" + sd + " r0=" + f.r[0]);
    } catch (Throwable t) {
      check("w29ay: wide scanslow over mask", false, String.valueOf(t));
    }
    // Mixed mask + update above a full 4-ref/2-word frame commits.
    try {
      Fiber f = freshFiber(false);
      WidePushed p = pushWide(f, new Object(), new Object(), new Object(), new Object(), 11L,
          13L, 4, 2, 0b110011, Abi.UNMASKED, "mixed");
      if (!MaskFrame.push(f, f.mask)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      Info thunkInfo = Info.thunk(new NopCode("w29ay-thw"), 0, "w29ay-thunkw");
      Thunk target = new Thunk(thunkInfo);
      pushThunkUpdate(f, target);
      f.raised = new HsException(HsException.USER, boxVal(81));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: wide scanslow mixed",
          finished && target.stateAcquire() == Thunk.INDIRECTION
              && f.r[0] instanceof Con.W1 w && w.w0 == 81 && !p.probe.ran && sd > 0
              && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "sd=" + sd + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29ay: wide scanslow mixed", false, String.valueOf(t));
    }
    // Longer than 64 refs declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      WidePushed p = pushWide(f, null, null, null, null, 0L, 0L, 0, 1, 0b0, Abi.UNMASKED,
          "toolong");
      for (int i = 0; i < 65; i++) {
        if (!MaskFrame.push(f, Abi.UNMASKED)) {
          throw new IllegalStateException("mask push: " + f.faultMessage());
        }
      }
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, boxVal(82));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29ay: wide scanslow over-64 declines",
          sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
              && f.stackDepthWords() == words,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: wide scanslow over-64 declines", false, String.valueOf(t));
    }
    // A custom-unwind frame above declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      WidePushed p = pushWide(f, null, null, null, null, 0L, 0L, 0, 0, 0b0, Abi.UNMASKED,
          "custom");
      f.pushInfo(new CustomUnwind("w29ay-wcustom").self);
      int refs = f.stackDepthRefs();
      int words = f.stackDepthWords();
      f.raised = new HsException(HsException.USER, boxVal(83));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, p.depth);
      check("w29ay: wide scanslow custom declines",
          sd == Integer.MIN_VALUE && f.raised != null && f.stackDepthRefs() == refs
              && f.stackDepthWords() == words,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: wide scanslow custom declines", false, String.valueOf(t));
    }
    // STM_RETRY propagates past.
    try {
      Fiber f = freshFiber(false);
      WidePushed p = pushWide(f, new Object(), null, null, null, 0L, 0L, 1, 0, 0b1,
          Abi.UNMASKED, "retry");
      int refs = f.stackDepthRefs();
      f.raised = new HsException(HsException.STM_RETRY, null);
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, p.popCatch, refs);
      check("w29ay: wide scanslow retry declines", sd == Integer.MIN_VALUE && f.raised != null,
          "sd=" + sd);
    } catch (Throwable t) {
      check("w29ay: wide scanslow retry declines", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------- Leg C: P1 fold + unmask half

  /** Tag-bit pack/unpack round-trips, including the fail-closed shapes. */
  private static void tagBitRoundtrip() {
    try {
      int packedI = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
      check("w29ay: fold interruptible sets active",
          CatchFrame.hasNestedMask(packedI)
              && CatchFrame.nestedMaskValue(packedI) == Abi.MASKED_INTERRUPTIBLE
              && (packedI & 0xFF) == Abi.UNMASKED,
          "packed=" + Integer.toHexString(packedI));
      int packedU = CatchFrame.withNestedMask(Abi.MASKED_INTERRUPTIBLE,
          Abi.MASKED_UNINTERRUPTIBLE);
      check("w29ay: fold uninterruptible sets value",
          CatchFrame.hasNestedMask(packedU)
              && CatchFrame.nestedMaskValue(packedU) == Abi.MASKED_UNINTERRUPTIBLE
              && (packedU & 0xFF) == Abi.MASKED_INTERRUPTIBLE,
          "packed=" + Integer.toHexString(packedU));
      int plain = Abi.UNMASKED;
      check("w29ay: unfolded word reads inactive",
          !CatchFrame.hasNestedMask(plain) && CatchFrame.withNestedMask(plain, plain) == plain,
          "packed=" + Integer.toHexString(plain));
      check("w29ay: unmasked nest folds nothing",
          CatchFrame.withNestedMask(Abi.UNMASKED, Abi.UNMASKED) == Abi.UNMASKED,
          "folded?!");
    } catch (Throwable t) {
      check("w29ay: tag roundtrip", false, String.valueOf(t));
    }
  }

  /** {@link MaskFrame#finishNestedInline} success and fail-closed parity. */
  private static void finishNestedInlineLegs() {
    // Success: folded interruptible exits back to the pre-mask.
    try {
      Fiber f = freshFiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long packed = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE)
          & 0xFFFFFFFFL;
      long fuelBefore = f.fuel;
      boolean ok = MaskFrame.finishNestedInline(f, packed);
      check("w29ay: nested finish restores",
          ok && f.mask == Abi.UNMASKED && f.fuel == fuelBefore - 1,
          "ok=" + ok + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29ay: nested finish restores", false, String.valueOf(t));
    }
    // Clobbered live mask declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      f.mask = Abi.UNMASKED;
      long packed = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE)
          & 0xFFFFFFFFL;
      long fuelBefore = f.fuel;
      check("w29ay: nested finish clobber declines",
          !MaskFrame.finishNestedInline(f, packed) && f.mask == Abi.UNMASKED
              && f.fuel == fuelBefore,
          "finished?!");
    } catch (Throwable t) {
      check("w29ay: nested finish clobber declines", false, String.valueOf(t));
    }
    // An unfolded word declines with zero mutation.
    try {
      Fiber f = freshFiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long fuelBefore = f.fuel;
      check("w29ay: nested finish unfolded declines",
          !MaskFrame.finishNestedInline(f, Abi.MASKED_INTERRUPTIBLE)
              && f.mask == Abi.MASKED_INTERRUPTIBLE && f.fuel == fuelBefore,
          "finished?!");
    } catch (Throwable t) {
      check("w29ay: nested finish unfolded declines", false, String.valueOf(t));
    }
    // An armed poll word bounces with zeroed fuel.
    try {
      Fiber f = freshFiber(false);
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      long packed = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE)
          & 0xFFFFFFFFL;
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      boolean armed = f.pollFlags != 0;
      boolean ok = MaskFrame.finishNestedInline(f, packed);
      // Restore-then-probe: the mask is already restored when the bounce
      // fires, and fuel zeroes so the dispatcher takes this boundary.
      check("w29ay: nested finish poll bounces",
          !armed || (!ok && f.fuel == 0L && f.mask == Abi.UNMASKED),
          "armed=" + armed + " ok=" + ok);
      f.skipAsyncPoll = false;
      f.refreshPollFlags();
    } catch (Throwable t) {
      check("w29ay: nested finish poll bounces", false, String.valueOf(t));
    }
  }

  /**
   * Folded raise round-trips: a lazy catch whose packed word carries the
   * fold restores the pre-catch mask on the inline raise path (no {@code
   * MaskFrame} was pushed), then the standard raise-context transition
   * runs. Narrow (interruptible) and wide (uninterruptible) shapes.
   */
  private static void foldedRaiseRoundtrips() {
    // Narrow: folded mask_ (interruptible) inside the catch.
    try {
      Fiber f = freshFiber(false);
      ProbeHandler probe = new ProbeHandler("w29ay-fold-n", 1);
      Info popCatch = popCatchInfo("w29ay-fold-n");
      int folded = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, new Object(), null, folded,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      // No MaskFrame push: the folded region sets the mask directly.
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, boxVal(90));
      int sd = CatchFrame.tryUnwindSyncRaiseLazy2Inline(f, popCatch, depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: folded narrow raise restores",
          finished && sd > 0 && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 90
              && !probe.ran && f.mask == Abi.UNMASKED && f.stackDepthRefs() == 0
              && f.stackDepthWords() == 0,
          "sd=" + sd + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29ay: folded narrow raise restores", false, String.valueOf(t));
    }
    // Wide: folded maskUninterruptible_ inside the catch.
    try {
      Fiber f = freshFiber(false);
      ProbeHandler probe = new ProbeHandler("w29ay-fold-w", 4);
      Info popCatch = popCatchInfo("w29ay-fold-w");
      int base = Abi.MASKED_INTERRUPTIBLE | (3 << 8) | (1 << 16) | (0b0111 << 24);
      int folded = CatchFrame.withNestedMask(base, Abi.MASKED_UNINTERRUPTIBLE);
      if (!CatchFrame.pushCompiledLazyWideWithPop(f, probe.entry, new Object(), new Object(),
          new Object(), null, 9L, 0L, folded, popCatch)) {
        throw new IllegalStateException("wide push: " + f.faultMessage());
      }
      int depth = f.stackDepthRefs();
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, boxVal(91));
      int sd = CatchFrame.tryUnwindSyncRaiseLazyWideInline(f, popCatch, depth);
      boolean finished = sd != Integer.MIN_VALUE && MaskFrame.finishInline(f, sd, null);
      check("w29ay: folded wide raise restores",
          finished && f.raised == null && f.r[0] instanceof Con.W1 w && w.w0 == 91
              && !probe.ran && f.mask == Abi.MASKED_INTERRUPTIBLE
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "sd=" + sd + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w29ay: folded wide raise restores", false, String.valueOf(t));
    }
  }

  /**
   * Folded cold unwind: the dispatcher leg over a folded lazy frame
   * restores the pre-catch mask too. Without the FFI grant it takes the
   * legacy install (proving the security boundary still switches: the
   * handler is installed, never entered); with the grant it transfers
   * directly to the materialized handler. Wave 29BC: the legacy install is
   * Pap-free (captures plus the exception straight into the reference bank,
   * {@code next} = the handler entry — no heap {@code Pap}, no trampoline
   * hop); driving it runs the probe to DONE exactly like the direct leg.
   */
  private static void foldedColdUnwind() {
    // Legacy install without the grant.
    try {
      Fiber f = freshFiber(false);
      f.pushInfo(Stop.frame(0, 1));
      ProbeHandler probe = new ProbeHandler("w29ay-cold-n", 1);
      Object c0 = new Object();
      Info popCatch = popCatchInfo("w29ay-cold-n");
      int folded = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
      if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, c0, null, folded,
          popCatch)) {
        throw new IllegalStateException("push: " + f.faultMessage());
      }
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, boxVal(92));
      f.popR(); // popCatch: the dispatcher loop pops the default frame first.
      int st = f.topInfo().code.unwind(f);
      check("w29ay: folded cold legacy installs",
          st == Abi.CONTINUE && f.next == probe.entry && f.r[0] == c0
              && f.r[1] instanceof Con.W1 && f.r[2] == null
              && f.mask == Abi.MASKED_INTERRUPTIBLE && !probe.ran,
          "st=" + st + " next=" + f.next);
      for (int i = 0; i < 4 && st == Abi.CONTINUE; i++) {
        Info nx = f.next;
        if (nx == null) {
          break;
        }
        st = nx.code.run(nx.label, f);
      }
      check("w29ay: folded cold legacy transfers",
          st == Abi.DONE && probe.ran && probe.seen[0] == c0
              && f.r[0] instanceof Con.W1 w && w.w0 == 4242,
          "st=" + st + " ran=" + probe.ran);
    } catch (Throwable t) {
      check("w29ay: folded cold legacy installs", false, String.valueOf(t));
    }
    // Direct transfer with the grant: the unwind ENTERS the materialized
    // handler (CONTINUE with the handler entry installed, like the
    // dispatcher loop observes it); driving it runs the probe to DONE.
    try {
      withProp("ghcjvm.allowUserFfi", "true", () -> {
        Fiber f = freshFiber(false);
        f.pushInfo(Stop.frame(0, 1));
        ProbeHandler probe = new ProbeHandler("w29ay-cold-g", 1);
        Info popCatch = popCatchInfo("w29ay-cold-g");
        int folded = CatchFrame.withNestedMask(Abi.UNMASKED, Abi.MASKED_INTERRUPTIBLE);
        if (!CatchFrame.pushCompiledLazy2WithPop(f, probe.entry, new Object(), null, folded,
            popCatch)) {
          throw new IllegalStateException("push: " + f.faultMessage());
        }
        f.mask = Abi.MASKED_INTERRUPTIBLE;
        f.raised = new HsException(HsException.USER, boxVal(93));
        f.popR(); // popCatch: the dispatcher loop pops the default frame first.
        int st = f.topInfo().code.unwind(f);
        check("w29ay: folded cold direct enters",
            st == Abi.CONTINUE && f.next == probe.entry && !probe.ran,
            "st=" + st + " next=" + f.next);
        for (int i = 0; i < 4 && st == Abi.CONTINUE; i++) {
          Info nx = f.next;
          if (nx == null) {
            break;
          }
          st = nx.code.run(nx.label, f);
        }
        check("w29ay: folded cold direct transfers",
            st == Abi.DONE && probe.ran && f.r[0] instanceof Con.W1 w && w.w0 == 4242,
            "st=" + st + " ran=" + probe.ran);
      });
    } catch (Throwable t) {
      check("w29ay: folded cold direct transfers", false, String.valueOf(t));
    }
  }

  /** Unmask probe parity on the plain path (bounce, fuel, tail shape). */
  private static void unmaskProbeParity() {
    // Armed poll bounces with zeroed fuel and the mask untouched.
    try {
      Fiber f = freshFiber(false);
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      int refs = f.stackDepthRefs();
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
      boolean armed = f.pollFlags != 0;
      long fuelBefore = f.fuel;
      boolean ok = MaskFrame.finishInline(f, refs, null);
      // Pop/restore-then-probe: the frame is already freed and the mask
      // restored when the bounce fires; fuel zeroes for the dispatcher turn.
      check("w29ay: unmask poll bounces",
          !armed || (!ok && f.fuel == 0L && f.mask == Abi.UNMASKED
              && f.stackDepthRefs() == refs - 1 && fuelBefore > 0),
          "armed=" + armed + " ok=" + ok);
      f.skipAsyncPoll = false;
      f.refreshPollFlags();
    } catch (Throwable t) {
      check("w29ay: unmask poll bounces", false, String.valueOf(t));
    }
    // Checking fibers never finish inline.
    try {
      Fiber f = freshFiber(true);
      if (!MaskFrame.push(f, Abi.UNMASKED)) {
        throw new IllegalStateException("mask push: " + f.faultMessage());
      }
      check("w29ay: unmask checking declines",
          !MaskFrame.finishInline(f, f.stackDepthRefs(), null), "finished?!");
    } catch (Throwable t) {
      check("w29ay: unmask checking declines", false, String.valueOf(t));
    }
  }
}
