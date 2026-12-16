// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * CATCH frames (RTS-SEMANTICS §3), direct and compiled geometries.
 *
 * <p>Direct ({@link #frame()}, 1W1REF, unchanged): slots under the Info are
 * the saved mask (word) and the handler Info (ref). Unwind installs the
 * handler under the raise-context mask and restores the pre-catch mask when
 * the handler returns; retry propagates with the saved word. A normal return
 * into this frame is a fault.
 *
 * <p>Compiled ({@link #compiledFrame()}, 1W2REF, DISTINCT label): slots
 * under the Info are the saved mask (word) plus, bottom-to-top, the Haskell
 * handler closure and the trampoline Info (refs). Unwind pops both refs plus
 * the saved word, installs the same mask restore, and sends the exception in
 * {@code r[0]} plus the handler closure in {@code r[1]} to the trampoline
 * (0W2R/arity2, no stack pop); {@code STM_RETRY} drops both refs and restores
 * the mask without running any handler. Which geometry a frame has is decided
 * by exact Info identity ({@link #isFrame}), never by handler naming.
 */
public final class CatchFrame extends Code {
  private CatchFrame() {}

  /**
   * Wave 29AY: startup freeze for the decoupled fast-runtime gate. An
   * explicit {@code -Dghcjvm.fastRuntime=true} freezes the inline grant
   * with zero property lookup (the old Wave 30C shape); a startup {@code
   * -Dghcjvm.allowUserFfi=true} freezes it too, preserving the
   * long-standing class-load-under-harness behavior the Wave 35A suite
   * relies on (its first leg arms the FFI flag live before this class
   * loads, which used to freeze {@code ALLOW_FFI_GRANTED} for the rest of
   * the JVM). Any other startup state falls through to the live read in
   * {@link #isFastRuntime}. The freeze is a startup snapshot for harness
   * compatibility; live verdicts below never consult the FFI flag's value.
   */
  private static final boolean FAST_RUNTIME_STARTUP_ON =
      "true".equalsIgnoreCase(System.getProperty("ghcjvm.fastRuntime"))
          || "true".equalsIgnoreCase(System.getProperty("ghcjvm.allowUserFfi"));

  /**
   * Wave 29AY: fast-runtime gate for the inline {@code catch#} paths,
   * decoupled from the {@code ghcjvm.allowUserFfi} FFI capability gate.
   * {@code allowUserFfi} gates user-FFI permission ONLY (Loader/FFI
   * admission and the cold dispatcher legs below keep reading it alone via
   * {@link #isFastOrAllowUserFfi}); it is never a slow/debug-runtime
   * toggle and is never consulted here, so flipping it can neither enable
   * nor disable a fast path. The inline paths (the {@code pop*Inline}
   * returns and the {@code tryUnwindSyncRaise*Inline} sync-raise commits)
   * go fast whenever {@code -Dghcjvm.fastRuntime} is unset-but-profiled or
   * {@code "true"}: an explicit {@code -Dghcjvm.fastRuntime=false} disables
   * them, and a both-unset JVM (plain dev/test launch with no profile
   * flags) keeps the legacy slow default so suites pinning the old default
   * stay green. Concretely: {@code --profile pure} ({@code
   * -Dghcjvm.allowUserFfi=false} passed explicitly, no fastRuntime flag)
   * runs the inline paths; {@code --profile native} and explicit {@code
   * -Dghcjvm.fastRuntime=true} do too. A startup grant freezes above
   * with zero property lookup; otherwise live reads per guard honor
   * mid-JVM toggles at the same cost as the old {@link
   * Scheduler#isAllowUserFfi} fallback it replaces on these paths. Note
   * the live rule tests only the FFI flag's <em>presence</em> (an explicit
   * profile was passed), never its value.
   * {@code f.checking} stays a call-site conjunct, never folded in here.
   */
  static boolean isFastRuntime() {
    // Wave 293: startup grant stays inline (one folded static load); the
    // live property probe rides outlined in isFastRuntimeLiveCold so the
    // pop*/tryUnwind*Inline entries keep no synchronized map lookups in
    // their inline bodies (the MaskFrame precedent). Same reads, same
    // order, same verdicts.
    return FAST_RUNTIME_STARTUP_ON || isFastRuntimeLiveCold();
  }

  /** Wave 293 cold tail of {@link #isFastRuntime}: the live property probe. */
  private static boolean isFastRuntimeLiveCold() {
    String fastRuntime = System.getProperty("ghcjvm.fastRuntime");
    if (fastRuntime != null) {
      return !"false".equalsIgnoreCase(fastRuntime);
    }
    // fastRuntime unset: any explicit profile flag (pure or native) opts
    // into the fast runtime; both-unset keeps the legacy slow default.
    return System.getProperty("ghcjvm.allowUserFfi") != null;
  }

  /**
   * Wave 293 cold pending-async probe shared by the inline pop entries and
   * the synchronous-raise entries: the no-async-throw switchpoint test
   * plus the virtual queue probe, outlined so every hot entry keeps one
   * call instead of a switchpoint load and a virtual call in its inline
   * body (the MaskFrame {@code hasPendingDelivery} precedent). Callers
   * still test the poll word first, so the delivery-due bounce leg skips
   * this probe exactly as before (INV-RTS-002 verdicts identical).
   */
  private static boolean pendingAsyncCold(Fiber f) {
    return !RtsSwitchPoints.isNoAsyncThrow() && f.hasPendingAsync();
  }

  /**
   * Wave 30C: folded once at class load from the startup-time flag. When the
   * packaged/fast runtime is on, every {@code catch#} unwind level skips
   * the per-level {@code System.getProperty} map lookup; otherwise this is
   * false and {@link #isFastOrAllowUserFfi} delegates purely to {@link
   * Scheduler#isAllowUserFfi}, preserving mid-JVM property toggles.
   *
   * <p>Wave 29AY: this stays the FFI-permission snapshot ONLY (cold
   * dispatcher legs and handler installs below). The inline fast paths
   * above gate on {@link #isFastRuntime} instead.
   */
  private static final boolean FAST_GRANTED = Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Wave 35A: the same startup fold for the plain {@code
   * -Dghcjvm.allowUserFfi=true} harness grant (the benchmark harness pairs
   * it with the fast runtime, but unit/Gate-1 runs often set it alone).
   * Previously every sync raise paid one synchronized {@code
   * System.getProperty} map read here even when the grant was steady; now
   * the steady state is a static-field read. The live {@link
   * Scheduler#isAllowUserFfi} fallback below still honors mid-JVM toggles
   * whenever neither flag was granted at startup, exactly as before.
   */
  private static final boolean ALLOW_FFI_GRANTED = Boolean.getBoolean("ghcjvm.allowUserFfi");

  /**
   * Wave 30C: true when the fast runtime was granted at startup (which the
   * packaged jars and the benchmark harness always pair with {@code
   * -Dghcjvm.allowUserFfi=true}) or the live {@code ghcjvm.allowUserFfi}
   * toggle allows user FFI. Semantics match the old direct {@link
   * Scheduler#isAllowUserFfi} read whenever {@code ghcjvm.fastRuntime} is
   * unset.
   */
  private static boolean isFastOrAllowUserFfi() {
    return FAST_GRANTED || ALLOW_FFI_GRANTED || Scheduler.isAllowUserFfi();
  }

  private static final CatchFrame CODE = new CatchFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch>", 0, 0, 1, 1);

  private static final Compiled COMPILED_CODE = new Compiled();
  private static final Info COMPILED =
      Info.block(COMPILED_CODE, 0, Abi.RETURN_POINT, "<catch-compiled>", 0, 0, 1, 2);

  /**
   * Wave 29AU: sibling of {@link #COMPILED} for a {@code catch#} whose handler
   * is an elided single-use local {@code [REF, VOID]} closure (WO-W29AU).
   *
   * <p>Layout bottom-to-top: the packed word {@code savedMask | (freeCount
   * << 8)}, then {@code c0}, {@code c1} (null when {@code freeCount} is
   * below the lane), {@code handlerEntry} (the handler's linked entry-block
   * {@link Info}, arity {@code freeCount + 2}), then this Info. The frame
   * pushes together with its {@code popCatch} return point under one atomic
   * {@code reserve(1, 5)} (see {@link #pushCompiledLazy2WithPop}).
   *
   * <p>The {@link Code} is the shared {@link #COMPILED_CODE} singleton, so
   * the precomputed {@link Info#unwindKind} is {@link Info#UNWIND_CATCH} and
   * every existing Fiber funnel (catch tops, the side stack, {@link
   * Fiber#unwindRangeFast}, the dispatcher loop, async unwind) treats this
   * frame as a catch with zero changes. Geometry is distinguished by exact
   * Info identity (never by handler naming): {@link Compiled#unwind}
   * delegates to the lazy legs when this Info is on top, and the inline
   * {@code popCompiledLazy2Inline} / {@code tryUnwindSyncRaiseLazy2Inline}
   * paths pop it without ever materializing a handler {@code Pap} (only the
   * cold dispatcher path materializes one, then applies it exactly like the
   * standard path). No null handler slot ever sits under {@link #COMPILED}.
   */
  private static final Info COMPILED_LAZY_HANDLER =
      Info.block(COMPILED_CODE, 0, Abi.RETURN_POINT, "<catch-compiled-lazy>", 0, 0, 1, 3);

  /**
   * Wave 29AW: wide sibling of {@link #COMPILED_LAZY_HANDLER} for a {@code
   * catch#} whose handler is an elided single-use local {@code [REF, VOID]}
   * closure capturing up to 4 reference lanes plus up to 2 word ({@code
   * Int#}/{@code Word#}) lanes (the {@code Base.bracket} 3-ref and {@code
   * exception-catch-unwind} mixed shapes that miss the narrow budget).
   *
   * <p>Layout bottom-to-top: the packed word {@code savedMask | (refCount
   * << 8) | (wordCount << 16) | (laneMask << 24)} (bit {@code i} of {@code
   * laneMask} set iff capture {@code i} in free order is a reference lane),
   * then {@code w0}, {@code w1} (0 when {@code wordCount} is below the
   * lane), then {@code c0..c3} (null when {@code refCount} is below the
   * lane), {@code handlerEntry} (the handler's linked entry-block {@link
   * Info}, arity {@code freeCount + 2}), then this Info. The frame pushes
   * together with its {@code popCatch} return point under one atomic {@code
   * reserve(3, 7)} (see {@link #pushCompiledLazyWideWithPop}).
   *
   * <p>The narrow {@link #COMPILED_LAZY_HANDLER} geometry is untouched, so
   * every existing narrow caller and check keeps its exact extents. The
   * {@link Code} is the shared {@link #COMPILED_CODE} singleton, so the
   * precomputed {@link Info#unwindKind} is {@link Info#UNWIND_CATCH} and
   * {@link StackClone} decodes the fixed {@code (3, 5)} payload generically
   * with zero special-casing. {@link Fiber#unwindRangeFast} names the narrow
   * lazy frame at its catch-stop (so a narrow frame stops the pre-pass) but
   * does not name this wide sibling: a wide frame declines the pre-pass
   * through the slow step and unwinds frame-by-frame through {@link
   * Compiled#unwind}'s wide leg, which recognizes this Info by exact
   * identity (Wave 29BA: the asymmetry is called out here for the
   * integration owner — naming the wide frame at the catch-stop would let it
   * stop the pre-pass exactly like the narrow frame; that edit lives in
   * {@code Fiber.java}, outside this work order's owned paths). The inline
   * {@code popCompiledLazyWideInline} / {@code
   * tryUnwindSyncRaiseLazyWideInline} paths pop it without ever
   * materializing a handler {@code Pap} (only the cold dispatcher path
   * materializes one, then applies it exactly like the standard path).
   */
  private static final Info COMPILED_LAZY_WIDE =
      Info.block(COMPILED_CODE, 0, Abi.RETURN_POINT, "<catch-compiled-lazy-wide>", 0, 0, 3, 5);

  /**
   * Wave 35E: canonical standard-trampoline marker. Every codegen-emitted
   * {@code catch#} site stores this singleton (instead of its own
   * per-site trampoline block) in the compiled frame's trampoline slot,
   * so the dispatcher unwind recognizes the standard shape by a single
   * reference compare instead of a per-unwind {@code String.endsWith}
   * scan (the sync bracket_ chain rethrows through this path 128 times
   * per round). The marker is a fully functional trampoline: its
   * {@code run} performs the exact generated-block transfer (handler
   * from {@code r[1]} with consumer-clear, exception from {@code r[0]},
   * {@link Apply#applyRefVoid}), so any legacy install (fuel exhaustion,
   * armed async delivery, checking, overflow rethrow, custom-unwind
   * decline) that installs the slot value behaves exactly as with a
   * per-site block. Direct {@link #pushCompiled} pushers keep working:
   * their real trampoline Infos take the structural check as before.
   */
  private static final StandardTrampoline STANDARD_CODE = new StandardTrampoline();
  private static final Info STANDARD_TRAMPOLINE =
      Info.block(STANDARD_CODE, 0, Abi.FUNCTION, "<catch-handler>", 0, 2, 0, 0);

  /** Canonical standard-trampoline marker for codegen-emitted catches. */
  public static Info standardTrampoline() {
    return STANDARD_TRAMPOLINE;
  }

  public static Info frame() {
    return FRAME;
  }

  public static Info compiledFrame() {
    return COMPILED;
  }

  /** The lazy-handler sibling of {@link #compiledFrame()} (Wave 29AU). */
  public static Info compiledLazyFrame() {
    return COMPILED_LAZY_HANDLER;
  }

  /** The wide lazy-handler sibling of {@link #compiledFrame()} (Wave 29AW). */
  public static Info compiledLazyWideFrame() {
    return COMPILED_LAZY_WIDE;
  }

  /*
   * Wave 29AY (P1): nested-mask tag bits for the lazy packed words.
   *
   * <p>When codegen can prove a {@code mask#} region is strictly nested
   * inside a lazy {@code catch#} (no intervening guard observes the mask),
   * it may skip the {@link MaskFrame} push and fold the nested mask into the
   * catch frame's already-reserved packed word instead: bit 30 records that a
   * mask was folded, bit 31 records an uninterruptible (vs interruptible)
   * nested value. Bits 30–31 are free in BOTH lazy geometries (narrow uses
   * bits 8–15 for the free count; wide uses bits 8–29 for
   * refCount/wordCount/laneMask — the deep-dive's suggested bits 16–17 would
   * collide with the wide word count, so 30–31 carry the fold). The low byte
   * stays the pre-catch saved mask, restored on the folded paths below.
   *
   * <p>Staged scope: no emitter sets these bits yet (emission is unchanged,
   * so every existing census still observes unfused {@code MaskFrame}
   * pushes); the helpers below plus {@link MaskFrame#finishNestedInline}
   * are the fail-closed mechanism, proven by {@code
   * Wave29AYCatchMaskFoldAndFastRuntimeCheck}. Emitters staged later must
   * set these bits ONLY on the lazy geometries until the {@code COMPILED}
   * unwind legs learn the restore (their current unconditional discard is
   * correct exactly because a {@code MaskFrame} always exists there today).
   */
  /** Wave 29AY (P1): tag bit marking a folded nested mask in a lazy packed word. */
  public static final int NESTED_MASK_ACTIVE_BIT = 1 << 30;
  /** Wave 29AY (P1): tag bit marking the folded mask uninterruptible (vs interruptible). */
  public static final int NESTED_MASK_UNINTERRUPTIBLE_BIT = 1 << 31;

  /** Packs a statically-nested mask into a lazy catch packed word (P1). */
  public static int withNestedMask(int packedWord, int nestedMask) {
    if (nestedMask != Abi.MASKED_INTERRUPTIBLE && nestedMask != Abi.MASKED_UNINTERRUPTIBLE) {
      return packedWord;
    }
    int out = packedWord | NESTED_MASK_ACTIVE_BIT;
    if (nestedMask == Abi.MASKED_UNINTERRUPTIBLE) {
      out |= NESTED_MASK_UNINTERRUPTIBLE_BIT;
    }
    return out;
  }

  /** True when the lazy packed word carries a folded nested mask (P1). */
  public static boolean hasNestedMask(long packedWord) {
    return (packedWord & NESTED_MASK_ACTIVE_BIT) != 0;
  }

  /** The folded nested mask value (P1); only meaningful when {@link #hasNestedMask}. */
  public static int nestedMaskValue(long packedWord) {
    return (packedWord & NESTED_MASK_UNINTERRUPTIBLE_BIT) != 0
        ? Abi.MASKED_UNINTERRUPTIBLE
        : Abi.MASKED_INTERRUPTIBLE;
  }

  /**
   * P1 folded-mask restore for lazy catch pops (raise paths). When the
   * popped packed word carries a folded nested mask, no {@link MaskFrame}
   * was pushed for it, so nothing on the unwind restored the pre-catch
   * mask: restore it from the word's low byte (the capture-time saved
   * mask) before the caller's raise-context transition. When no mask was
   * folded this is a single predictable-not-taken branch (today's
   * unconditional-discard behavior, bit for bit).
   */
  static void restoreNestedMaskIfFolded(Fiber f, long packedWord) {
    if (hasNestedMask(packedWord)) {
      f.mask = ((int) packedWord) & 0xFF;
    }
  }

  /*
   * Note [W288 Catch Unwind Slimming]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Per-level bulk pops in this class called
   * {@link Fiber#truncateCausalToRsp} unconditionally, paying a call plus
   * an argument computation on every catch pop/unwind level even though
   * the callee's first instruction returns when no causal (thunk-update)
   * frame is live — the overwhelmingly common shape on the
   * exception-catch-unwind trajectory. {@link #truncateCausalIfLive}
   * guards at the call site (the {@code Fiber.popR} precedent): identical
   * verdicts, identical mutation order, zero call on the no-causal-frame
   * path. The fused pushers likewise wrote the {@code popCatch} return
   * point through {@link Fiber#pushContinuation}, whose checking-mode
   * special-frame refusal is the only semantic beyond the slot write;
   * {@link #pushPopCatch} keeps that refusal bit-exact (delegating to
   * {@code pushContinuation} at the same point, after the same partial
   * writes) and otherwise writes through {@code pushR} plus the same
   * {@code framesPushed} increment, so the high-water mark, the counter,
   * and every stack extent are identical. Zero new flags, zero workload
   * identity (INV-QUAL-006); INV-STACK-001..005 and INV-RTS-002 untouched.
   */

  /*
   * Note [W293 Catch/Mask Hot-Entry Slimming]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The inline entries in this class (popCompiledInline and its lazy
   * siblings, tryUnwindSyncRaise*Inline) each carried the live
   * fast-runtime property probe and the pending-async switchpoint+queue
   * probe verbatim, inflating every hot body toward C2's FreqInlineSize
   * budget on the exception-catch-unwind trajectory. isFastRuntime now
   * keeps only the folded startup grant inline (the live reads ride
   * isFastRuntimeLiveCold, the MaskFrame precedent), and the six
   * pending-async sites share the outlined pendingAsyncCold probe
   * behind their existing poll-word-first test. Reads, order, and
   * verdicts are bit-identical (INV-RTS-002 masking/delivery and
   * INV-STACK-001..005 untouched); only the inline bodies shrink.
   */

  /** Guarded causal truncation: no call when no causal frame is live. */
  private static void truncateCausalIfLive(Fiber f, int absRsp) {
    if (f.activeThunkUpdateDepth != 0) {
      f.truncateCausalToRsp(absRsp);
    }
  }

  /** Fused-pusher {@code popCatch} write (see Note [W288 Catch Unwind Slimming]). */
  private static void pushPopCatch(Fiber f, Info popCatch) {
    if (f.checking && popCatch.unwindKind != Info.UNWIND_NORMAL) {
      f.pushContinuation(popCatch); // identical checking refusal (throws)
      return;
    }
    f.pushR(popCatch);
    f.framesPushed++;
  }

  /**
   * Exact catch identity: the direct frame, the compiled frame, or either
   * lazy-handler compiled frame, nothing else. Async unwind delegates any of
   * the four to its {@code code.unwind} (the lazy geometries run the lazy
   * legs there), so no async delivery ever observes a partial frame.
   */
  public static boolean isFrame(Info info) {
    return info == FRAME || info == COMPILED || info == COMPILED_LAZY_HANDLER
        || info == COMPILED_LAZY_WIDE;
  }

  /**
   * Returns false when reserve fails (raised is set). The saved word keeps
   * capture-time storage (retry propagation reads it); handler entry follows
   * the raise context, never this word.
   */
  public static boolean push(Fiber f, Info handler, int savedMask) {
    if (!f.reserve(1, 2)) {
      return false;
    }
    f.pushW(savedMask);
    // Wave 286-e12: direct ref-bank write instead of pushR's call plus its
    // per-call rhw max-update; pushInfo below recomputes rhw at the larger
    // post-push rsp, so the high-water mark is identical. pushInfo itself
    // (special-stack registration, framesPushed) is unchanged.
    int p = f.rsp;
    f.rs[p] = handler;
    f.rsp = p + 1;
    f.pushInfo(FRAME);
    return true;
  }

  /**
   * Pushes the compiled 1W2REF layout: the saved mask word, then
   * bottom-to-top the Haskell handler closure, the trampoline Info, and the
   * compiled catch Info. The 1W3R reservation happens atomically before any
   * mutation, so a failed reservation leaves no partial frame. Returns false
   * when reserve fails (raised is set).
   *
   * <p>Fail-closed on a null trampoline or handler closure: returns false
   * with zero mutation (same convention as the lazy pushers below), so a
   * bad install faults at the push site instead of corrupting the unwind.
   */
  public static boolean pushCompiled(
      Fiber f, Info trampoline, Object handlerClosure, int savedMask) {
    if (trampoline == null || handlerClosure == null) {
      return false;
    }
    if (!f.reserve(1, 3)) {
      return false;
    }
    f.pushW(savedMask);
    // Wave 286-e12: direct ref-bank writes (same shape as the fused
    // pushCompiledWithPop below) instead of two pushR calls; pushInfo
    // recomputes rhw at the final rsp, framesPushed/special registration
    // unchanged.
    int p = f.rsp;
    Object[] rs = f.rs;
    rs[p] = handlerClosure;
    rs[p + 1] = trampoline;
    f.rsp = p + 2;
    f.pushInfo(COMPILED);
    return true;
  }

  /**
   * Wave 29A fused push: the compiled {@code CatchFrame} (1W3R, recording
   * {@code COMPILED} on the special stack) plus its {@code popCatch}
   * return point (0W1R) under ONE atomic {@code reserve(1, 4)}. Either both
   * frames land or neither does: a failed reservation mutates nothing (the
   * stack depths and {@code raised} are exactly as the single failed
   * reserve left them), so generated {@code catch#} sites halve their
   * reserve checks with identical overflow, unwind, retry, and
   * live-extent behavior.
   */
  public static boolean pushCompiledWithPop(
      Fiber f, Info trampoline, Object handlerClosure, int savedMask, Info popCatch) {
    // Fail-closed on a null trampoline, handler closure, or popCatch (same
    // convention as pushCompiled and the lazy pushers): zero mutation.
    if (trampoline == null || handlerClosure == null || popCatch == null) {
      return false;
    }
    if (!f.reserve(1, 4)) {
      return false;
    }
    f.pushW(savedMask);
    int p = f.rsp;
    Object[] rs = f.rs;
    rs[p] = handlerClosure;
    rs[p + 1] = trampoline;
    f.rsp = p + 2;
    f.pushInfo(COMPILED);
    pushPopCatch(f, popCatch);
    return true;
  }

  /**
   * Wave 29AU fused lazy push: the {@link #COMPILED_LAZY_HANDLER} frame (1W3R,
   * recording on the special stack like {@link #COMPILED}) plus its {@code
   * popCatch} return point (0W1R) under ONE atomic {@code reserve(1, 5)}.
   * Either both frames land or neither does, exactly like {@link
   * #pushCompiledWithPop}.
   *
   * <p>{@code handlerEntry} is the handler's linked entry-block Info (arity
   * {@code freeCount + 2}); {@code c0}/{@code c1} are its captured reference
   * lanes (null when the handler captures below the lane); {@code savedMask}
   * is the capture-time mask ({@link Abi#UNMASKED}, {@link
   * Abi#MASKED_INTERRUPTIBLE}, or {@link Abi#MASKED_UNINTERRUPTIBLE}). The
   * packed word stores {@code (savedMask & 0xFF) | (freeCount << 8)} with
   * {@code freeCount} inferred from the non-null capture prefix (see the
   * codegen caller, which passes all three lanes explicitly).
   */
  public static boolean pushCompiledLazy2WithPop(
      Fiber f, Info handlerEntry, Object c0, Object c1, int savedMask, Info popCatch) {
    if (handlerEntry == null || handlerEntry.kind != Abi.FUNCTION) {
      return false;
    }
    int explicitCount = (savedMask >>> 8) & 0xFF;
    int freeCount = explicitCount != 0 ? explicitCount : (c1 != null ? 2 : (c0 != null ? 1 : 0));
    if (!f.reserve(1, 5)) {
      return false;
    }
    // Wave 29AY (P1): an explicitly folded nested mask (see {@link
    // #withNestedMask}) rides through in bits 30-31; ordinary callers pass
    // a small Abi mask so this preserves their word bit for bit.
    f.pushW((savedMask & 0xFF) | (freeCount << 8)
        | (savedMask & (NESTED_MASK_ACTIVE_BIT | NESTED_MASK_UNINTERRUPTIBLE_BIT)));
    int p = f.rsp;
    Object[] rs = f.rs;
    rs[p] = c0;
    rs[p + 1] = c1;
    rs[p + 2] = handlerEntry;
    f.rsp = p + 3;
    f.pushInfo(COMPILED_LAZY_HANDLER);
    pushPopCatch(f, popCatch);
    return true;
  }

  /**
   * Wave 29AW fused wide lazy push: the {@link #COMPILED_LAZY_WIDE} frame
   * (3W5R, recording on the special stack like {@link #COMPILED}) plus its
   * {@code popCatch} return point (0W1R) under ONE atomic {@code reserve(3,
   * 7)}. Either both frames land or neither does, exactly like {@link
   * #pushCompiledLazy2WithPop}.
   *
   * <p>{@code handlerEntry} is the handler's linked entry-block Info (arity
   * {@code refCount + wordCount + 2}); {@code c0..c3} are its captured
   * reference lanes in free order (null when {@code refCount} is below the
   * lane); {@code w0}/{@code w1} are its captured word lanes in free order
   * (0 when {@code wordCount} is below the lane); {@code packedMask} is the
   * capture-time mask ({@link Abi#UNMASKED}, {@link
   * Abi#MASKED_INTERRUPTIBLE}, or {@link Abi#MASKED_UNINTERRUPTIBLE}) in the
   * low byte, the reference count in bits {@code 8..15}, the word count in
   * bits {@code 16..23}, and the free-order lane mask (bit {@code i} set iff
   * capture {@code i} is a reference lane) in bits {@code 24..29}. Codegen
   * always passes all three counts explicitly. A zero-counts word keeps the
   * legacy inference (references from the non-null {@code c0..c3} prefix,
   * zero words), and a zero lane mask over a positive reference-only count
   * reads as all-references, so narrow-era direct pushers keep working. The
   * stored word is normalized to the decoded counts. Counts outside {@code
   * 0..4} references / {@code 0..2} words (or above 6 total) fail closed
   * with {@code false} before any reservation, mutating nothing.
   */
  public static boolean pushCompiledLazyWideWithPop(
      Fiber f, Info handlerEntry, Object c0, Object c1, Object c2, Object c3,
      long w0, long w1, int packedMask, Info popCatch) {
    if (handlerEntry == null || handlerEntry.kind != Abi.FUNCTION) {
      return false;
    }
    // Wave 29BA: the packed-word decode/infer/validate/normalize preamble is
    // outlined (see normalizedLazyWideWord) so this hot push stays under
    // HotSpot's inline budget. -1 is fail-closed (unreachable post-validation:
    // a normalized word carries refCount <= 4 in bits 8..15, so it can never
    // be 0xFFFFFFFF).
    int normalized = normalizedLazyWideWord(packedMask, c0, c1, c2, c3);
    if (normalized == -1) {
      return false;
    }
    if (!f.reserve(3, 7)) {
      return false;
    }
    f.pushW(normalized);
    f.pushW(w0);
    f.pushW(w1);
    int p = f.rsp;
    Object[] rs = f.rs;
    rs[p] = c0;
    rs[p + 1] = c1;
    rs[p + 2] = c2;
    rs[p + 3] = c3;
    rs[p + 4] = handlerEntry;
    f.rsp = p + 5;
    f.pushInfo(COMPILED_LAZY_WIDE);
    pushPopCatch(f, popCatch);
    return true;
  }

  /**
   * Wave 29BA: packed-word decode/infer/validate/normalize for {@link
   * #pushCompiledLazyWideWithPop}, outlined so the hot push stays under
   * HotSpot's inline budget. Decodes the reference count (bits {@code
   * 8..15}), word count (bits {@code 16..23}), and free-order lane mask
   * (bits {@code 24..29}) with the same legacy inference (references from
   * the non-null {@code c0..c3} prefix, zero words; zero lane mask over a
   * positive reference-only count reads as all-references). Counts outside
   * {@code 0..4} references / {@code 0..2} words (or above 6 total) fail
   * closed. Returns the normalized stored word (low byte capture-time mask,
   * counts, lane mask, plus any explicitly folded nested-mask bits 30-31,
   * see {@link #withNestedMask}), or {@code -1} on failure (unreachable for
   * a validated word: bits {@code 8..15} carry a count {@code <= 4}).
   */
  private static int normalizedLazyWideWord(
      int packedMask, Object c0, Object c1, Object c2, Object c3) {
    int refCount = (packedMask >>> 8) & 0xFF;
    int wordCount = (packedMask >>> 16) & 0xFF;
    int laneMask = (packedMask >>> 24) & 0xFF;
    if (refCount == 0 && wordCount == 0) {
      refCount = c3 != null ? 4 : c2 != null ? 3 : c1 != null ? 2 : c0 != null ? 1 : 0;
      laneMask = refCount == 0 ? 0 : (1 << refCount) - 1;
    } else if (wordCount == 0 && laneMask == 0 && refCount > 0) {
      laneMask = (1 << refCount) - 1;
    }
    if (refCount > 4 || wordCount > 2 || refCount + wordCount > 6) {
      return -1;
    }
    // Wave 29AY (P1): an explicitly folded nested mask rides through in bits
    // 30-31; ordinary callers pass counts plus a small Abi mask so this
    // preserves their word bit for bit.
    return (packedMask & 0xFF) | (refCount << 8) | (wordCount << 16) | ((laneMask & 0x3F) << 24)
        | (packedMask & (NESTED_MASK_ACTIVE_BIT | NESTED_MASK_UNINTERRUPTIBLE_BIT));
  }

  /**
   * Shared bounced-return pop for {@code <catch-pop>} return points over
   * {@link #COMPILED} (1W3R), {@link #COMPILED_LAZY_HANDLER} (1W4R), or
   * {@link #COMPILED_LAZY_WIDE} (3W6R, Wave 29AW).
   */
  public static void popFromReturnPoint(Fiber f) {
    // Wave 286-e12: bulk pop instead of 4-7 per-slot popR() calls (each
    // re-read rsp, nulled one slot, and re-tested activeThunkUpdateDepth
    // for its own causal truncate). One span null, one rsp store, and at
    // most one truncate to the final depth: truncateCausalToRsp is
    // monotonic, so the intermediate truncates of the per-slot shape are
    // unobservable (the Fiber.popRefFrame argument). The catch Info is
    // read at rsp-2 before any store; word lanes still go through popW
    // (the word bank is private) and are discarded unread exactly as
    // before. Geometries: COMPILED (4R,1W), LAZY2 (5R,1W), WIDE (7R,3W);
    // any other catchInfo keeps the legacy COMPILED assumption.
    int top = f.rsp;
    Object catchInfo = f.rs[top - 2];
    int refs;
    int words;
    if (catchInfo == COMPILED_LAZY_WIDE) {
      refs = 7;
      words = 3;
    } else if (catchInfo == COMPILED_LAZY_HANDLER) {
      refs = 5;
      words = 1;
    } else {
      refs = 4;
      words = 1;
    }
    int base = top - refs;
    Object[] rs = f.rs;
    for (int i = base; i < top; i++) {
      rs[i] = null;
    }
    f.rsp = base;
    if (f.activeThunkUpdateDepth != 0) {
      f.truncateCausalToRsp(f.committedR + base);
    }
    long packed = 0;
    for (int i = 0; i < words; i++) {
      packed = f.popW(); // last pop is the packed word (pushed first)
    }
    // W310: folded nested mask (lazy geometries): no MaskFrame exists to
    // restore the pre-catch mask on normal return either, so restore it
    // from the packed word's low byte here, exactly like the bounced
    // ExceptionFamily.popCatchNoExc leg. Plain savedMask words (COMPILED)
    // never carry bit 30: one predictable branch.
    if ((packed & NESTED_MASK_ACTIVE_BIT) != 0) {
      f.mask = (int) packed & 0xFF;
    }
  }

  /**
   * Wave 30G: inline fast-path pop when the guarded action of a compiled
   * {@code catch#} returned {@link Abi#RETURN} directly across {@code
   * applyVoid} INTO {@code expectedPopCatch} at {@code expectedDepthRefs}.
   * If {@code io} returned {@link Abi#RETURN} to an inner frame pushed above
   * {@code expectedPopCatch} (for example {@code ApplyFrame.voidFrame()} from
   * an over-saturated call inside {@code io}, or an {@code UnderflowFrame}
   * after segment spill), leaves the stack untouched and returns false so
   * {@code Dispatcher.runInner} drives the inner frame first.
   */
  public static boolean popCompiledInline(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    // Wave 286-e12: direct committedR+rsp depth read and rs top compare
    // instead of the virtual stackDepthRefs()/topInfo() hops (topInfo also
    // cast and indexed rsp-1 unchecked: an empty stack at the expected
    // depth threw instead of declining). Verdict-identical on every
    // reachable geometry; the empty shape now declines cleanly.
    if (f.committedR + f.rsp != expectedDepthRefs || f.rsp <= 0
        || f.rs[f.rsp - 1] != expectedPopCatch) {
      return false;
    }
    int p = f.rsp;
    if (p >= 4) {
      Object[] rs = f.rs;
      int base = p - 4;
      rs[base] = null;
      rs[base + 1] = null;
      rs[base + 2] = null;
      rs[base + 3] = null;
      f.rsp = base;
    } else {
      f.popR(); // pop-catch Info
      f.popR(); // compiledCatch Info
      f.popR(); // trampoline Info
      f.popR(); // handler closure
    }
    f.popW(); // savedMask word
    // Wave 286-e12: skip the call entirely when the side stack is empty
    // (the ExceptionFamily shape); dropTopSpecialIf would no-op there.
    if (f.specialTop != 0) {
      f.dropTopSpecialIf(COMPILED);
    }
    // Wave 293: poll word first, then the outlined pending-async probe
    // (see pendingAsyncCold); verdict-identical to the Wave 29AF shape.
    if (f.pollFlags != 0 || pendingAsyncCold(f)) {
      f.fuel = 0L;
      return false;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot): the
    // pop stays inline under --profile pure.
    return isFastRuntime()
        && !f.checking
        && --f.fuel > 0;
  }

  /**
   * Wave 29AU: inline fast-path pop for a lazy {@link
   * #COMPILED_LAZY_HANDLER} frame whose guarded action returned {@link
   * Abi#RETURN} directly across {@code applyVoid} INTO {@code
   * expectedPopCatch} at {@code expectedDepthRefs}. Pops the 5 fused refs
   * (pop-catch, lazy Info, handler entry, both captures) plus the packed
   * word, drops the lazy special entry, and runs the exact {@link
   * #popCompiledInline} async/fuel verdict. The captures and the handler
   * entry are discarded unread: no handler {@code Pap} is ever materialized
   * on the normal path.
   */
  public static boolean popCompiledLazy2Inline(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    // Wave 286-e12: direct depth/top reads (see popCompiledInline).
    if (f.committedR + f.rsp != expectedDepthRefs || f.rsp <= 0
        || f.rs[f.rsp - 1] != expectedPopCatch) {
      return false;
    }
    int p = f.rsp;
    if (p >= 5) {
      Object[] rs = f.rs;
      int base = p - 5;
      rs[base] = null;
      rs[base + 1] = null;
      rs[base + 2] = null;
      rs[base + 3] = null;
      rs[base + 4] = null;
      f.rsp = base;
    } else {
      f.popR(); // pop-catch Info
      f.popR(); // lazy catch Info
      f.popR(); // handler entry Info
      f.popR(); // c1 capture (possibly null)
      f.popR(); // c0 capture (possibly null)
    }
    long packed = f.popW(); // packed word (see popFromReturnPoint W310 note)
    if ((packed & NESTED_MASK_ACTIVE_BIT) != 0) {
      f.mask = (int) packed & 0xFF;
    }
    if (f.specialTop != 0) { // Wave 286-e12: empty side stack skips the call
      f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
    }
    // Wave 293: poll word first, then the outlined probe (pendingAsyncCold).
    if (f.pollFlags != 0 || pendingAsyncCold(f)) {
      f.fuel = 0L;
      return false;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot): the
    // pop stays inline under --profile pure.
    return isFastRuntime()
        && !f.checking
        && --f.fuel > 0;
  }

  /**
   * Wave 29AW: inline fast-path pop for a wide {@link #COMPILED_LAZY_WIDE}
   * frame whose guarded action returned {@link Abi#RETURN} directly across
   * {@code applyVoid} INTO {@code expectedPopCatch} at {@code
   * expectedDepthRefs}. Pops the 7 fused refs (pop-catch, wide Info, handler
   * entry, four captures) plus the 3 packed/word lanes, drops the wide
   * special entry, and runs the exact {@link #popCompiledInline} async/fuel
   * verdict. The captures and the handler entry are discarded unread: no
   * handler {@code Pap} is ever materialized on the normal path.
   */
  public static boolean popCompiledLazyWideInline(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    // Wave 286-e12: direct depth/top reads (see popCompiledInline).
    if (f.committedR + f.rsp != expectedDepthRefs || f.rsp <= 0
        || f.rs[f.rsp - 1] != expectedPopCatch) {
      return false;
    }
    int p = f.rsp;
    if (p >= 7) {
      Object[] rs = f.rs;
      int base = p - 7;
      rs[base] = null;
      rs[base + 1] = null;
      rs[base + 2] = null;
      rs[base + 3] = null;
      rs[base + 4] = null;
      rs[base + 5] = null;
      rs[base + 6] = null;
      f.rsp = base;
    } else {
      f.popR(); // pop-catch Info
      f.popR(); // wide catch Info
      f.popR(); // handler entry Info
      f.popR(); // c3 capture (possibly null)
      f.popR(); // c2 capture (possibly null)
      f.popR(); // c1 capture (possibly null)
      f.popR(); // c0 capture (possibly null)
    }
    f.popW(); // w1 lane: capture-time storage only, never the handler mask.
    f.popW(); // w0 lane: capture-time storage only, never the handler mask.
    long packed = f.popW(); // packed word (see popFromReturnPoint W310 note)
    if ((packed & NESTED_MASK_ACTIVE_BIT) != 0) {
      f.mask = (int) packed & 0xFF;
    }
    if (f.specialTop != 0) { // Wave 286-e12: empty side stack skips the call
      f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
    }
    // Wave 293: poll word first, then the outlined probe (pendingAsyncCold).
    if (f.pollFlags != 0 || pendingAsyncCold(f)) {
      f.fuel = 0L;
      return false;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot): the
    // pop stays inline under --profile pure.
    return isFastRuntime()
        && !f.checking
        && --f.fuel > 0;
  }

  /**
   * Wave 32B: fail-closed synchronous-raise counterpart of {@link
   * #popCompiledInline} for the fused {@code pushCompiledWithPop} geometry
   * (pop-catch return point over {@code COMPILED} over the trampoline over
   * the handler closure over the saved mask word).
   *
   * <p>Returns the signed mask depth for {@code MaskFrame.finishInline} on
   * success, {@link Integer#MIN_VALUE} with zero mutation on decline. Success
   * requires ALL of:
   * {@link #isFastRuntime()} (Wave 29AY: decoupled from the FFI snapshot),
   * no checking, no in-flight async delivery, a clean poll word, no queued
   * async work, {@code fuel > 1}, a
   * raised exception that is neither {@code STM_RETRY} ({@code retry#}
   * propagates past {@code catch#}, W1.4) nor {@code STACK_OVERFLOW} (which
   * keeps the full {@code Compiled.unwind} fault-clearing path), the
   * expected pop-catch at {@code expectedDepthRefs} with {@code COMPILED}
   * immediately below and an {@link Info} trampoline below that, and every
   * frame strictly above the catch (at most 64 ref slots, Wave 32D: deeper
   * non-tail call chains) being ONLY a {@link MaskFrame} restore, a {@link
   * ThunkUpdate} frame (Wave 35A: a {@code catch#} whose guarded action
   * forces a thunk, the async-recovery shape), or a default-{@link
   * Code#unwind} frame.
   *
   * <p>The above-catch scan is a non-mutating read of the current segment
   * through direct package-private {@link Fiber} field reads (same package;
   * no accessor, no allocation, no semantics change). Anything else — a
   * custom-unwind frame (STM frames, {@code CatchRetryFrame}, {@code
   * UnderflowFrame}, ...) above the catch, a cross-segment catch, a word
   * underflow — declines.
   *
   * <p>On success the above frames unwind exactly like {@code
   * Dispatcher.unwindRaise} (inline {@code popR}/{@code popW} mask restore
   * for {@code MaskFrame}, the exact {@link ThunkUpdate#unwind} blackhole
   * settlement for {@code ThunkUpdate}, {@link Fiber#popFrame} otherwise), then the
   * fused catch pops exactly like {@code Compiled.unwind} (including the
   * unconditional {@code resolveRtsExceptionCaf} probe (see Note [RTS
   * exception placeholders resolve independently of the FFI gate]) and the
   * {@code Exception.cmm:601} mask transition: from UNMASKED without a
   * matching {@code MaskFrame} on top, push the raise-mask restore and run
   * the handler {@code MASKED_INTERRUPTIBLE}). The exception lands in
   * {@code r[0]}. The trampoline and handler closure are popped and discarded:
   * the compiled {@code catch#} site reloads the handler from its own local
   * and applies it directly, so {@code next} is left for that transfer to
   * set. The bounced-handler poll skip is armed, exactly like {@code
   * Compiled.unwind} via {@code installHandler}.
   *
   * <p>Encoding (verified against {@link MaskFrame#finishInline}): a
   * positive depth means a handler {@code MaskFrame} was pushed and sits on
   * top at exactly that ref depth; a negative value means no restore was
   * pushed and {@code -value} is the current ref depth (whose top frame is
   * the caller's skip-top, mirroring {@code finishInline}'s {@code
   * expectedSkipTop} at {@code -signedDepth}). {@link Integer#MIN_VALUE} is
   * reserved for "declined" (never produced here; depths are small and
   * non-negative).
   */
  public static int tryUnwindSyncRaiseInline(Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    // Wave 35A: cheapest pure-field guards first; the fast-runtime gate (a
    // live property read unless startup froze it on) runs only after the
    // free rejections. No mutation happens in any guard, so the order is
    // verdict-identical to the old gate-first shape. Wave 29AY: the
    // decoupled fast-runtime gate (NOT the FFI snapshot).
    if (f.checking || f.deliveringAsync) {
      return Integer.MIN_VALUE;
    }
    // Wave 293: poll word first, then the outlined pending-async probe
    // (see pendingAsyncCold); verdict-identical to the Wave 29AF shape.
    if (f.pollFlags != 0
        || pendingAsyncCold(f)
        || f.fuel <= 1) {
      return Integer.MIN_VALUE;
    }
    if (!isFastRuntime()) {
      return Integer.MIN_VALUE;
    }
    HsException raised = f.raised;
    if (raised == null) {
      return Integer.MIN_VALUE;
    }
    // Slot-12: reference-first tag test (same verdict as the Wave 35A2 shape
    // in Compiled.unwind): raises built by Fiber.raiseUser carry the interned
    // USER constant, so the hot USER path skips both String.equals scans;
    // foreign tags with an equal spelling still decline via equals.
    String raisedTag = raised.tag();
    if (raisedTag != HsException.USER
        && (HsException.STM_RETRY.equals(raisedTag)
            || HsException.STACK_OVERFLOW.equals(raisedTag))) {
      return Integer.MIN_VALUE;
    }
    // Wave 32D: direct package-private field reads (same package, same
    // carrier) — zero StackView allocation on this hot path.
    int depth = f.committedR + f.rsp;
    int above = depth - expectedDepthRefs;
    if (above == -1) {
      // Wave 33D: post-unwindRangeFast() entry (outlined cold to protect
      // this entry's HotSpot inline budget; see tryUnwindSyncRaisePostFast
      // for the identical sequence).
      return tryUnwindSyncRaisePostFast(f, expectedDepthRefs, raised);
    }
    // Anything else (including above == 0, the recursive bracket_ unwind
    // shape) runs the streamlined helper at the head of the scan-slow
    // path, keeping this method at its HotSpot inline budget.
    return tryUnwindSyncRaiseScanSlow(f, expectedPopCatch, expectedDepthRefs, raised, above);
  }

  /**
   * Wave 29BA: post-{@code unwindRangeFast} commit for {@link
   * #tryUnwindSyncRaiseInline}, outlined so the entry stays under HotSpot's
   * inline budget. raiseUser -&gt; raise -&gt; unwindRangeFast() already
   * unwound every frame above COMPILED (including popCatch) and stopped with
   * COMPILED on top at depth == expectedDepthRefs - 1. Accepts only that
   * exact fused geometry under a prompt-free switch, then pops the fused
   * catch like Compiled.unwind. Byte-identical geometry and commit to the
   * previously inline {@code above == -1} leg.
   */
  private static int tryUnwindSyncRaisePostFast(
      Fiber f, int expectedDepthRefs, HsException raised) {
    // Wave 33D: post-unwindRangeFast() entry. Accept only the exact fused
    // geometry under a prompt-free switch, then pop the fused catch like
    // Compiled.unwind.
    if (!RtsSwitchPoints.isNoPrompts()) {
      return Integer.MIN_VALUE;
    }
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 4 || f.rsp != catchBase - 1) {
      return Integer.MIN_VALUE;
    }
    Object[] rsFast = f.rs;
    if (rsFast == null || rsFast.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsFast[catchBase - 2] != COMPILED) {
      return Integer.MIN_VALUE;
    }
    if (!(rsFast[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 1) {
      return Integer.MIN_VALUE;
    }
    int base = f.rsp - 3;
    rsFast[base] = null;
    rsFast[base + 1] = null;
    rsFast[base + 2] = null;
    f.rsp = base;
    f.popW(); // saved install word: storage only, never the handler mask.
    f.dropTopSpecialIf(COMPILED);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 35A2: streamlined {@code above == 0} commit for {@link
   * #tryUnwindSyncRaiseInline}, outlined for the same inline-budget reason
   * as {@link #tryUnwindSyncRaiseScanSlow}. Nothing sits above the fused
   * catch (the guarded action ran on the Java stack via a direct worker
   * and raised with no fiber frames pushed above popCatch — the recursive
   * bracket_ unwind shape). Verifies the exact fused geometry with direct
   * field reads and commits exactly like the scan-slow path would for
   * above == 0: its while loop runs zero times, the word floor is 1, and
   * the commit pops popCatch, COMPILED, the trampoline, and the handler
   * closure plus the saved install word. Skips only the frame-kind loads
   * and scan setup; every check and every mutation matches the scan-slow
   * above == 0 verdict slot for slot.
   */
  private static int tryUnwindSyncRaiseAboveZero(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised) {
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 4 || f.rsp != catchBase) {
      return Integer.MIN_VALUE;
    }
    Object[] rsAbove0 = f.rs;
    if (rsAbove0 == null || rsAbove0.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsAbove0[catchBase - 1] != expectedPopCatch || rsAbove0[catchBase - 2] != COMPILED) {
      return Integer.MIN_VALUE;
    }
    if (!(rsAbove0[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 1) {
      return Integer.MIN_VALUE;
    }
    // Bulk pop of the 4 fused ref slots (popCatch, COMPILED, trampoline,
    // handler — the handler reloads from the catch# site's own local, so
    // no value is retained). Equivalent to four popRs: the slots are all
    // in the current segment (rsp == catchBase >= 4), each slot is nulled
    // (INV-HEAP-002), and the single causal truncation to the final depth
    // matches the last of the four monotonic truncations.
    int base0 = f.rsp - 4;
    rsAbove0[base0] = null;
    rsAbove0[base0 + 1] = null;
    rsAbove0[base0 + 2] = null;
    rsAbove0[base0 + 3] = null;
    f.rsp = base0;
    truncateCausalIfLive(f, f.committedR + base0);
    f.popW(); // saved install word: storage only, never the handler mask.
    f.dropTopSpecialIf(COMPILED);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29H: cold above-catch scan + commit, outlined so {@link
   * #tryUnwindSyncRaiseInline} (guards + post-{@code unwindRangeFast} fast
   * path + shared tail) stays under HotSpot's {@code FreqInlineSize} and
   * inlines at every {@code catch#} call site. Byte-identical geometry and
   * commit to the previously inline {@code else} branch.
   */
  private static int tryUnwindSyncRaiseScanSlow(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised, int above) {
    // Wave 35A2: above == 0 short-circuits to the streamlined helper (same
    // verdict as the general scan below, whose loop would run zero times).
    // Lives here — not at the call site — so tryUnwindSyncRaiseInline keeps
    // its HotSpot FreqInlineSize inline budget.
    if (above == 0) {
      return tryUnwindSyncRaiseAboveZero(f, expectedPopCatch, expectedDepthRefs, raised);
    }
    // Perf lever 2: the read-only span verify lives in the shared halves
    // ({@link #checkCatchGeometry} plus {@link #scanAboveRun}, one copy for
    // all three geometries); the commit loop below delegates to the shared
    // {@link #unwindAboveCatchFramesSlow} (byte-identical effects to the
    // previously inline loop: same pop/mask/unwind/popFrame sequence, same
    // loud-trip exceptions). Every piece stays under FreqInlineSize so C2
    // can inline the whole warm path at the hot entry.
    int localCatch =
        checkCatchGeometry(f, expectedPopCatch, COMPILED, expectedDepthRefs, above, 4);
    if (localCatch < 0 || scanAboveRun(f, localCatch, above, 1) < 0) {
      return Integer.MIN_VALUE;
    }
    // Geometry verified with zero mutation; commit exactly like
    // Dispatcher.unwindRaise, then the fused catch like Compiled.unwind.
    unwindAboveCatchFramesSlow(f, expectedDepthRefs);
    f.popR(); // expectedPopCatch
    f.popR(); // COMPILED
    f.popR(); // trampoline (bypassed: the catch# site applies the handler directly)
    f.popR(); // handler closure (reloaded from the catch# site's own local)
    f.popW(); // saved install word: storage only, never the handler mask.
    f.dropTopSpecialIf(COMPILED);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AU: fail-closed synchronous-raise counterpart of {@link
   * #tryUnwindSyncRaiseInline} for the lazy {@link #COMPILED_LAZY_HANDLER}
   * geometry. Returns the signed mask depth for {@link MaskFrame#finishInline}
   * on success, {@link Integer#MIN_VALUE} with zero mutation on decline.
   *
   * <p>Success requires the exact {@link #tryUnwindSyncRaiseInline} guards
   * plus the lazy geometry: either the post-{@code unwindRangeFast} shape
   * (lazy frame on top, {@code above == -1}) or the empty-above shape ({@code
   * above == 0}, the direct-worker raise with nothing pushed over the fused
   * catch). The packed word's low byte restores nothing (the saved mask is
   * capture-time storage, discarded like the compiled word); the free count
   * rides out in the discarded captures. The exception lands in {@code r[0]}
   * via the shared {@link #finishRaiseInline} tail, and the {@code catch#}
   * site invokes its {@code b<handler>$direct} worker with the live capture
   * locals — zero {@code Pap} allocated.
   *
   * <p>Anything else — a non-lazy geometry above the catch, a cross-segment
   * catch, a word underflow, a disallowed raise tag, or an above-run that is
   * not ONLY {@link MaskFrame} restores, {@link ThunkUpdate} frames, or
   * default-{@link Code#unwind} frames (or is longer than 64 refs) — declines,
   * and the dispatcher unwinds frame by frame through the lazy {@link
   * Compiled#unwind} leg instead (which materializes the handler {@code Pap}
   * exactly once on that cold path).
   *
   * <p>Wave 29AY: the {@code above ∉ {-1, 0}} fallthrough runs the bounded
   * {@code <= 64}-ref {@code ScanSlow} leg ({@link
   * #tryUnwindSyncRaiseLazy2ScanSlow}), mirroring {@link
   * #tryUnwindSyncRaiseScanSlow} for the 5-slot lazy geometry: the verify
   * pass mutates nothing, and the commit unwinds every above frame with its
   * exact dispatcher effect, pops the lazy catch without materializing a
   * handler {@code Pap}, and returns inline to the generated {@code
   * b<handler>$direct} worker. The entry itself stays small so C2 keeps
   * inlining the {@code above == 0} / {@code above == -1} fast shapes.
   */
  public static int tryUnwindSyncRaiseLazy2Inline(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    if (f.checking || f.deliveringAsync) {
      return Integer.MIN_VALUE;
    }
    // Wave 293: poll word first, then the outlined probe (pendingAsyncCold).
    if (f.pollFlags != 0
        || pendingAsyncCold(f)
        || f.fuel <= 1) {
      return Integer.MIN_VALUE;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot).
    if (!isFastRuntime()) {
      return Integer.MIN_VALUE;
    }
    HsException raised = f.raised;
    if (raised == null) {
      return Integer.MIN_VALUE;
    }
    // Slot-12: reference-first tag test (same verdict as the Wave 35A2 shape
    // in Compiled.unwind): raises built by Fiber.raiseUser carry the interned
    // USER constant, so the hot USER path skips both String.equals scans;
    // foreign tags with an equal spelling still decline via equals.
    String raisedTag = raised.tag();
    if (raisedTag != HsException.USER
        && (HsException.STM_RETRY.equals(raisedTag)
            || HsException.STACK_OVERFLOW.equals(raisedTag))) {
      return Integer.MIN_VALUE;
    }
    int depth = f.committedR + f.rsp;
    int above = depth - expectedDepthRefs;
    if (above == -1) {
      return tryUnwindSyncRaiseLazyPostFast(f, expectedDepthRefs, raised);
    }
    if (above == 0) {
      return tryUnwindSyncRaiseLazyAboveZero(f, expectedPopCatch, expectedDepthRefs, raised);
    }
    // Wave 29AY: bounded ScanSlow leg for any other non-empty above-run
    // (outlined to protect this entry's inline budget).
    return tryUnwindSyncRaiseLazy2ScanSlow(f, expectedPopCatch, expectedDepthRefs, raised, above);
  }

  /**
   * Wave 29AU: post-{@code unwindRangeFast} commit for {@link
   * #tryUnwindSyncRaiseLazy2Inline}. The range pre-pass already unwound every
   * frame above the lazy catch (including {@code popCatch}) and stopped with
   * the lazy frame on top; pops the lazy frame plus its payload and packed
   * word exactly like the {@code above == -1} leg of {@link
   * #tryUnwindSyncRaiseInline}, then the shared {@link #finishRaiseInline}
   * tail. Outlined so the entry keeps its HotSpot inline budget.
   */
  private static int tryUnwindSyncRaiseLazyPostFast(
      Fiber f, int expectedDepthRefs, HsException raised) {
    if (!RtsSwitchPoints.isNoPrompts()) {
      return Integer.MIN_VALUE;
    }
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 5 || f.rsp != catchBase - 1) {
      return Integer.MIN_VALUE;
    }
    Object[] rsFast = f.rs;
    if (rsFast == null || rsFast.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsFast[catchBase - 2] != COMPILED_LAZY_HANDLER) {
      return Integer.MIN_VALUE;
    }
    if (!(rsFast[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 1) {
      return Integer.MIN_VALUE;
    }
    int base = f.rsp - 4;
    rsFast[base] = null;
    rsFast[base + 1] = null;
    rsFast[base + 2] = null;
    rsFast[base + 3] = null;
    f.rsp = base;
    long packedPost = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packedPost);
    f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AU: streamlined {@code above == 0} commit for {@link
   * #tryUnwindSyncRaiseLazy2Inline}. Nothing sits above the fused lazy catch
   * (the guarded action raised on the Java stack with no fiber frames pushed
   * over {@code popCatch}); verifies the exact fused geometry and commits
   * like the post-fast leg, then the shared {@link #finishRaiseInline} tail.
   */
  private static int tryUnwindSyncRaiseLazyAboveZero(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised) {
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 5 || f.rsp != catchBase) {
      return Integer.MIN_VALUE;
    }
    Object[] rsAbove0 = f.rs;
    if (rsAbove0 == null || rsAbove0.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsAbove0[catchBase - 1] != expectedPopCatch
        || rsAbove0[catchBase - 2] != COMPILED_LAZY_HANDLER) {
      return Integer.MIN_VALUE;
    }
    if (!(rsAbove0[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 1) {
      return Integer.MIN_VALUE;
    }
    int base0 = f.rsp - 5;
    rsAbove0[base0] = null;
    rsAbove0[base0 + 1] = null;
    rsAbove0[base0 + 2] = null;
    rsAbove0[base0 + 3] = null;
    rsAbove0[base0 + 4] = null;
    f.rsp = base0;
    truncateCausalIfLive(f, f.committedR + base0);
    long packed0 = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packed0);
    f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AY: shared commit-drive for the {@code ScanSlow} legs ({@link
   * #tryUnwindSyncRaiseScanSlow}, {@link #tryUnwindSyncRaiseLazy2ScanSlow},
   * and {@link #tryUnwindSyncRaiseLazyWideScanSlow}; the compiled leg
   * delegates here since perf lever 2). Unwinds every frame strictly above
   * {@code expectedDepthRefs} with its exact {@code Dispatcher.unwindRaise}
   * effect — inline {@code popR}/{@code popW} mask restore for {@link
   * MaskFrame}, the exact {@link ThunkUpdate#unwind} blackhole settlement for
   * {@link ThunkUpdate} (INV-RTS-004, INV-HEAP-002), {@link Fiber#popFrame}
   * otherwise — exactly like {@link #tryUnwindSyncRaiseScanSlow}. The caller
   * has already verified the run (zero mutation before this point); a frame
   * that no longer matches trips loud instead of silently double-settling the
   * blackhole or leaking a restore (the existing compiled-leg pattern).
   */
  private static void unwindAboveCatchFramesSlow(Fiber f, int expectedDepthRefs) {
    Info maskFrame = MaskFrame.frame();
    Info updateFrame = ThunkUpdate.frame();
    while (f.stackDepthRefs() > expectedDepthRefs) {
      Info top = f.topInfo();
      if (top == maskFrame) {
        f.popR();
        f.mask = (int) f.popW();
      } else if (top == updateFrame) {
        // Exact ThunkUpdate.unwind effect (blackhole publishRaise, or revert
        // on STACK_OVERFLOW/SPACE_LEAK/null raise). deliveringAsync was clear
        // at entry and nothing on this path arms it; re-check so a
        // concurrent arm trips loud instead of silently double-settling.
        // B3: the refusal throws ride outlined (See Note
        // [B3 Hot-Cold Inline Splits] in MVar), so this commit drive keeps
        // no string-concat builders.
        if (f.deliveringAsync) {
          unwindAsyncArmedCold();
        }
        int st = top.code.unwind(f);
        if (st != Abi.RAISE) {
          unwindStatusCold(st);
        }
      } else if (top.code != null && top.code.defaultUnwind) {
        f.popFrame(top);
      } else {
        unwindStackChangedCold();
      }
    }
  }

  /*
   * B3 cold refusal builders (See Note [B3 Hot-Cold Inline Splits] in
   * MVar): the three loud-commit refusals above, byte-identical classes
   * and messages, outlined so the commit drive keeps no throw
   * construction or string-concat builders. Same verdicts, same order
   * (INV-RTS-002 masking/delivery, INV-RTS-004 JMM ordering,
   * INV-STACK-001..005). Zero new flags, zero workload identity
   * (INV-QUAL-006).
   */

  /** Cold tail of {@link #unwindAboveCatchFramesSlow}: the async-armed refusal. */
  private static void unwindAsyncArmedCold() {
    throw new IllegalStateException("tryCatchSyncRaiseInline: async armed mid-commit");
  }

  /** Cold tail of {@link #unwindAboveCatchFramesSlow}: the unwind-status refusal. */
  private static void unwindStatusCold(int st) {
    throw new IllegalStateException("tryCatchSyncRaiseInline: update unwind returned " + st);
  }

  /** Cold tail of {@link #unwindAboveCatchFramesSlow}: the stack-changed refusal. */
  private static void unwindStackChangedCold() {
    throw new IllegalStateException("tryCatchSyncRaiseInline: stack changed after scan");
  }

  /**
   * B3 cold diagnostic builder (See Note [B3 Hot-Cold Inline Splits] in
   * MVar): the narrow lazy-catch free-count fault text for {@link
   * #installLazyNarrow} and {@code Compiled#unwindLazy}, outlined so both
   * install legs keep no string-concat builder. Byte-identical fault.
   */
  static int faultFreeCountCold(Fiber f, int freeCount) {
    return f.fault("lazy catch frame carries freeCount " + freeCount);
  }

  /**
   * B3 cold diagnostic builder (See Note [B3 Hot-Cold Inline Splits] in
   * MVar): the wide lazy-catch ref/word-count fault text for {@link
   * #installWidePapCold} and {@code Compiled#unwindLazyWide}, outlined so
   * both legs keep no string-concat builder. Byte-identical fault.
   */
  static int faultRefWordCold(Fiber f, int refCount, int wordCount) {
    return f.fault("wide lazy catch frame carries refCount " + refCount + " wordCount "
        + wordCount);
  }

  /**
   * Perf lever 2 (C2 {@code FreqInlineSize} audit): shared read-only
   * above-catch span verifier for the three synchronous-raise scan-slow
   * paths (compiled {@code COMPILED}, lazy-narrow {@code
   * COMPILED_LAZY_HANDLER}, wide {@code COMPILED_LAZY_WIDE}).
   *
   * <p>The three scan-slow tails each carried a verbatim copy of the
   * verify-then-commit sequence, pushing every one of them over HotSpot's
   * {@code FreqInlineSize} (325 bytes: the compiled tail measured 576 B, the
   * lazy-narrow 455 B, the wide 476 B), so C2 refused to inline the warm
   * deep-unwind leg at the hot {@code tryUnwindSyncRaise*Inline} call sites
   * ({@code callee is too large} under {@code -XX:+PrintInlining}). The
   * verify is split in two halves, both strictly under budget: {@link
   * #checkCatchGeometry} (~110 B: bounds plus fused-catch identity) inlines
   * at the hot entry, and {@link #scanAboveRun} (~210 B: the bounded
   * above-frame walk plus the word floor) is small enough for C2 to inline
   * on the warm deep-unwind path too. The commit half ({@link
   * #unwindAboveCatchFramesSlow} plus the geometry pops) stays a cold call.
   * Zero verdict change: every decline the inline sequence produced before
   * produces the same decline now.
   *
   * <p>Returns the ref-bank base of the fused catch ({@code expectedDepthRefs
   * - f.committedR}) iff {@code 1 <= above <= 64} with the fused catch
   * geometry intact ({@code expectedPopCatch} on top of {@code
   * expectedCatch} on top of a handler {@link Info}); {@code -1} otherwise.
   * Zero mutation on every path.
   */
  private static int checkCatchGeometry(Fiber f, Info expectedPopCatch, Info expectedCatch,
      int expectedDepthRefs, int above, int minRefSlots) {
    if (above <= 0 || above > 64) {
      return -1;
    }
    int localCatch = expectedDepthRefs - f.committedR;
    if (localCatch < minRefSlots || localCatch > f.rsp) {
      return -1;
    }
    Object[] rsView = f.rs;
    if (rsView == null || rsView.length < f.rsp) {
      return -1;
    }
    if (rsView[localCatch - 1] != expectedPopCatch || rsView[localCatch - 2] != expectedCatch) {
      return -1;
    }
    if (!(rsView[localCatch - 3] instanceof Info)) {
      return -1;
    }
    return localCatch;
  }

  /**
   * Perf lever 2: shared bounded above-frame walk plus word floor for the
   * three scan-slow paths (second half of the split; see {@link
   * #checkCatchGeometry} for the first half).
   *
   * <p>Walks the {@code above} ref span above the fused catch (whose
   * ref-bank base is {@code localCatch}) over the live ref bank: every frame
   * must be a {@link MaskFrame} restore, a {@link ThunkUpdate} frame, or a
   * default-{@link Code#unwind} frame. Returns the accumulated word count
   * when the walk consumes exactly the span with a sufficient word floor
   * for the commit's {@code popW} run ({@code wordLanes} is 1 for the
   * compiled and lazy-narrow frames, 3 for the wide frame's packed plus
   * {@code w0}/{@code w1} lanes); {@code -1} on any decline. Zero mutation
   * on every path.
   *
   * <p>Word floor uses the total word depth, not the current segment's: word
   * and ref banks spill independently, so the above frames' words may live
   * in older word segments while the frames themselves are all in the
   * current ref segment. The commit pops via Fiber.popW, which crosses
   * segments; with no poll/async/checking activity nothing can concurrently
   * pop, so the total cannot underflow mid-commit.
   */
  private static int scanAboveRun(Fiber f, int localCatch, int above, int wordLanes) {
    // Re-guards the bank the geometry half just validated (same thread, no
    // mutation between the halves, so the verdict is identical; the guard
    // keeps this half total on its own, exactly like the unsplit sequence).
    Object[] rsView = f.rs;
    if (rsView == null || rsView.length < f.rsp) {
      return -1;
    }
    Info maskFrame = MaskFrame.frame();
    int maskRefs = maskFrame.refSlots;
    int maskWords = maskFrame.wordSlots;
    Info updateFrame = ThunkUpdate.frame();
    int updateRefs = updateFrame.refSlots;
    int updateWords = updateFrame.wordSlots;
    int idx = f.rsp - 1;
    int remaining = above;
    int wordsAbove = 0;
    while (remaining > 0) {
      if (idx < localCatch || idx < 0) {
        return -1;
      }
      if (!(rsView[idx] instanceof Info cur)) {
        return -1;
      }
      if (cur == maskFrame) {
        idx -= 1 + maskRefs;
        remaining -= 1 + maskRefs;
        wordsAbove += maskWords;
      } else if (cur == updateFrame) {
        idx -= 1 + updateRefs;
        remaining -= 1 + updateRefs;
        wordsAbove += updateWords;
      } else if (cur.code != null && cur.code.defaultUnwind) {
        int refs = cur.refSlots;
        int words = cur.wordSlots;
        if (refs < 0 || words < 0) {
          return -1;
        }
        idx -= 1 + refs;
        remaining -= 1 + refs;
        wordsAbove += words;
      } else {
        return -1;
      }
    }
    if (idx != localCatch - 1 || wordsAbove < 0
        || f.stackDepthWords() < wordsAbove + wordLanes) {
      return -1;
    }
    return wordsAbove;
  }

  /**
   * Wave 29AY: bounded above-catch scan + commit for {@link
   * #tryUnwindSyncRaiseLazy2Inline}, mirroring {@link
   * #tryUnwindSyncRaiseScanSlow} for the 5-slot {@link
   * #COMPILED_LAZY_HANDLER} geometry (pop-catch + lazy Info + handler entry
   * + 2 captures + packed word). Outlined so the entry keeps its HotSpot
   * {@code FreqInlineSize} inline budget.
   *
   * <p>Zero mutation before the verdict: every frame in the {@code 0 < above
   * <= 64} ref span above {@code expectedPopCatch} must be a {@link
   * MaskFrame} restore, a {@link ThunkUpdate} frame, or a default-{@link
   * Code#unwind} frame. On success the above frames unwind exactly like
   * {@code Dispatcher.unwindRaise}, then the fused lazy catch pops exactly
   * like {@link #tryUnwindSyncRaiseLazyAboveZero} (the exception lands in
   * {@code r[0]} via the shared {@link #finishRaiseInline} tail, and the
   * {@code catch#} site invokes its {@code b<handler>$direct} worker with
   * the live capture locals — zero {@code Pap} allocated).
   */
  private static int tryUnwindSyncRaiseLazy2ScanSlow(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised, int above) {
    // Same streamlined above == 0 shape as the compiled ScanSlow path (its
    // loop would run zero times); lives here so the entry keeps its budget.
    if (above == 0) {
      return tryUnwindSyncRaiseLazyAboveZero(f, expectedPopCatch, expectedDepthRefs, raised);
    }
    // Perf lever 2: shared read-only verify ({@link #checkCatchGeometry}
    // plus {@link #scanAboveRun}); the commit below is unchanged.
    int localCatch = checkCatchGeometry(
        f, expectedPopCatch, COMPILED_LAZY_HANDLER, expectedDepthRefs, above, 5);
    if (localCatch < 0 || scanAboveRun(f, localCatch, above, 1) < 0) {
      return Integer.MIN_VALUE;
    }
    // Geometry verified with zero mutation; commit exactly like
    // Dispatcher.unwindRaise, then the fused lazy catch.
    unwindAboveCatchFramesSlow(f, expectedDepthRefs);
    f.popR(); // expectedPopCatch
    f.popR(); // COMPILED_LAZY_HANDLER
    f.popR(); // handler entry (bypassed: the catch# site applies the $direct worker)
    f.popR(); // c1 capture (reloaded from the catch# site's own local)
    f.popR(); // c0 capture (reloaded from the catch# site's own local)
    long packed = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packed);
    f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AW counterpart of {@link #tryUnwindSyncRaiseLazy2Inline} for the
   * wide {@link #COMPILED_LAZY_WIDE} geometry. Returns the signed mask depth
   * for {@link MaskFrame#finishInline} on success, {@link
   * Integer#MIN_VALUE} with zero mutation on decline.
   *
   * <p>Success requires the exact {@link #tryUnwindSyncRaiseInline} guards
   * plus the wide geometry: the post-{@code unwindRangeFast} shape (wide
   * frame on top, {@code above == -1}), the empty-above shape ({@code above
   * == 0}, the direct-worker raise with nothing pushed over the fused
   * catch), or — Wave 29AY — a bounded {@code 0 < above <= 64} ref run of
   * ONLY {@link MaskFrame} restores, {@link ThunkUpdate} frames, or
   * default-{@link Code#unwind} frames ({@link
   * #tryUnwindSyncRaiseLazyWideScanSlow}). The packed word's low byte
   * restores nothing on the unfused shape (the saved mask is capture-time
   * storage, discarded like the compiled word); the counts ride out in the
   * discarded captures. The exception lands in {@code r[0]} via the shared
   * {@link #finishRaiseInline} tail, and the {@code catch#} site invokes
   * its {@code b<handler>$direct} worker with the live capture locals —
   * zero {@code Pap} allocated. The entry itself stays small so C2 keeps
   * inlining the {@code above == 0} / {@code above == -1} fast shapes.
   */
  public static int tryUnwindSyncRaiseLazyWideInline(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs) {
    if (f.checking || f.deliveringAsync) {
      return Integer.MIN_VALUE;
    }
    // Wave 293: poll word first, then the outlined probe (pendingAsyncCold).
    if (f.pollFlags != 0
        || pendingAsyncCold(f)
        || f.fuel <= 1) {
      return Integer.MIN_VALUE;
    }
    // Wave 29AY: decoupled fast-runtime gate (NOT the FFI snapshot).
    if (!isFastRuntime()) {
      return Integer.MIN_VALUE;
    }
    HsException raised = f.raised;
    if (raised == null) {
      return Integer.MIN_VALUE;
    }
    // Slot-12: reference-first tag test (same verdict as the Wave 35A2 shape
    // in Compiled.unwind): raises built by Fiber.raiseUser carry the interned
    // USER constant, so the hot USER path skips both String.equals scans;
    // foreign tags with an equal spelling still decline via equals.
    String raisedTag = raised.tag();
    if (raisedTag != HsException.USER
        && (HsException.STM_RETRY.equals(raisedTag)
            || HsException.STACK_OVERFLOW.equals(raisedTag))) {
      return Integer.MIN_VALUE;
    }
    int depth = f.committedR + f.rsp;
    int above = depth - expectedDepthRefs;
    if (above == -1) {
      return tryUnwindSyncRaiseLazyWidePostFast(f, expectedDepthRefs, raised);
    }
    if (above == 0) {
      return tryUnwindSyncRaiseLazyWideAboveZero(f, expectedPopCatch, expectedDepthRefs, raised);
    }
    // Wave 29AY: bounded ScanSlow leg for any other non-empty above-run
    // (outlined to protect this entry's inline budget).
    return tryUnwindSyncRaiseLazyWideScanSlow(
        f, expectedPopCatch, expectedDepthRefs, raised, above);
  }

  /**
   * Wave 29AW: post-{@code unwindRangeFast} commit for {@link
   * #tryUnwindSyncRaiseLazyWideInline}. The range pre-pass already unwound
   * every frame above the wide catch (including {@code popCatch}) and stopped
   * with the wide frame on top; pops the wide frame plus its payload and
   * packed/word lanes exactly like the {@code above == -1} leg of {@link
   * #tryUnwindSyncRaiseInline}, then the shared {@link #finishRaiseInline}
   * tail. Outlined so the entry keeps its HotSpot inline budget.
   */
  private static int tryUnwindSyncRaiseLazyWidePostFast(
      Fiber f, int expectedDepthRefs, HsException raised) {
    if (!RtsSwitchPoints.isNoPrompts()) {
      return Integer.MIN_VALUE;
    }
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 7 || f.rsp != catchBase - 1) {
      return Integer.MIN_VALUE;
    }
    Object[] rsFast = f.rs;
    if (rsFast == null || rsFast.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsFast[catchBase - 2] != COMPILED_LAZY_WIDE) {
      return Integer.MIN_VALUE;
    }
    if (!(rsFast[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 3) {
      return Integer.MIN_VALUE;
    }
    int base = f.rsp - 6;
    rsFast[base] = null;
    rsFast[base + 1] = null;
    rsFast[base + 2] = null;
    rsFast[base + 3] = null;
    rsFast[base + 4] = null;
    rsFast[base + 5] = null;
    f.rsp = base;
    f.popW(); // w1 lane: storage only, never the handler mask.
    f.popW(); // w0 lane: storage only, never the handler mask.
    long packedFast = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packedFast);
    f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AW: streamlined {@code above == 0} commit for {@link
   * #tryUnwindSyncRaiseLazyWideInline}. Nothing sits above the fused wide
   * catch (the guarded action raised on the Java stack with no fiber frames
   * pushed over {@code popCatch}); verifies the exact fused geometry and
   * commits like the post-fast leg, then the shared {@link
   * #finishRaiseInline} tail.
   */
  private static int tryUnwindSyncRaiseLazyWideAboveZero(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised) {
    int catchBase = expectedDepthRefs - f.committedR;
    if (catchBase < 7 || f.rsp != catchBase) {
      return Integer.MIN_VALUE;
    }
    Object[] rsAbove0 = f.rs;
    if (rsAbove0 == null || rsAbove0.length < f.rsp) {
      return Integer.MIN_VALUE;
    }
    if (rsAbove0[catchBase - 1] != expectedPopCatch
        || rsAbove0[catchBase - 2] != COMPILED_LAZY_WIDE) {
      return Integer.MIN_VALUE;
    }
    if (!(rsAbove0[catchBase - 3] instanceof Info)) {
      return Integer.MIN_VALUE;
    }
    if (f.stackDepthWords() < 3) {
      return Integer.MIN_VALUE;
    }
    int base0 = f.rsp - 7;
    rsAbove0[base0] = null;
    rsAbove0[base0 + 1] = null;
    rsAbove0[base0 + 2] = null;
    rsAbove0[base0 + 3] = null;
    rsAbove0[base0 + 4] = null;
    rsAbove0[base0 + 5] = null;
    rsAbove0[base0 + 6] = null;
    f.rsp = base0;
    truncateCausalIfLive(f, f.committedR + base0);
    f.popW(); // w1 lane: storage only, never the handler mask.
    f.popW(); // w0 lane: storage only, never the handler mask.
    long packedWide = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packedWide);
    f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AY: bounded above-catch scan + commit for {@link
   * #tryUnwindSyncRaiseLazyWideInline}, mirroring {@link
   * #tryUnwindSyncRaiseScanSlow} for the 7-ref/3-word {@link
   * #COMPILED_LAZY_WIDE} geometry (pop-catch + wide Info + handler entry +
   * 4 captures + packed/word lanes). Outlined so the entry keeps its
   * HotSpot {@code FreqInlineSize} inline budget.
   *
   * <p>Zero mutation before the verdict: every frame in the {@code 0 < above
   * <= 64} ref span above {@code expectedPopCatch} must be a {@link
   * MaskFrame} restore, a {@link ThunkUpdate} frame, or a default-{@link
   * Code#unwind} frame. On success the above frames unwind exactly like
   * {@code Dispatcher.unwindRaise}, then the fused wide catch pops exactly
   * like {@link #tryUnwindSyncRaiseLazyWideAboveZero} (the exception lands
   * in {@code r[0]} via the shared {@link #finishRaiseInline} tail, and the
   * {@code catch#} site invokes its {@code b<handler>$direct} worker with
   * the live capture locals — zero {@code Pap} allocated).
   */
  private static int tryUnwindSyncRaiseLazyWideScanSlow(
      Fiber f, Info expectedPopCatch, int expectedDepthRefs, HsException raised, int above) {
    // Same streamlined above == 0 shape as the compiled ScanSlow path (its
    // loop would run zero times); lives here so the entry keeps its budget.
    if (above == 0) {
      return tryUnwindSyncRaiseLazyWideAboveZero(f, expectedPopCatch, expectedDepthRefs, raised);
    }
    // Perf lever 2: shared read-only verify ({@link #checkCatchGeometry}
    // plus {@link #scanAboveRun}); the commit below is unchanged.
    int localCatch = checkCatchGeometry(
        f, expectedPopCatch, COMPILED_LAZY_WIDE, expectedDepthRefs, above, 7);
    if (localCatch < 0 || scanAboveRun(f, localCatch, above, 3) < 0) {
      return Integer.MIN_VALUE;
    }
    // Geometry verified with zero mutation; commit exactly like
    // Dispatcher.unwindRaise, then the fused wide catch.
    unwindAboveCatchFramesSlow(f, expectedDepthRefs);
    f.popR(); // expectedPopCatch
    f.popR(); // COMPILED_LAZY_WIDE
    f.popR(); // handler entry (bypassed: the catch# site applies the $direct worker)
    f.popR(); // c3 capture (reloaded from the catch# site's own local)
    f.popR(); // c2 capture (reloaded from the catch# site's own local)
    f.popR(); // c1 capture (reloaded from the catch# site's own local)
    f.popR(); // c0 capture (reloaded from the catch# site's own local)
    f.popW(); // w1 lane: storage only, never the handler mask.
    f.popW(); // w0 lane: storage only, never the handler mask.
    long packed = f.popW(); // packed word: storage only, never the handler mask.
    restoreNestedMaskIfFolded(f, packed);
    f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
    return finishRaiseInline(f, raised);
  }

  /**
   * Wave 29AI: shared raise-context mask-restore push for the two synchronous
   * compiled-catch install tails ({@link #finishRaiseInline} and {@link
   * Compiled#unwind}'s standard path). Pushes the restore exactly when the
   * raise ran {@link Abi#UNMASKED} without a matching restore on top (native
   * {@code Exception.cmm:601}); returns whether a restore was pushed.
   * Outlined so both hot installers stay under their C2 inline budgets.
   */
  private static boolean pushMaskRestoreIfUnmasked(Fiber f, int raiseMask) {
    if (raiseMask == Abi.UNMASKED && !f.topIsMaskFrame(raiseMask)) {
      f.pushW(raiseMask);
      f.pushMaskInfo();
      return true;
    }
    return false;
  }

  /**
   * Wave 29H: shared raise-install tail of {@link #tryUnwindSyncRaiseInline}
   * (handler-argument resolve, raise-context mask transition, delivery).
   * Called by both the post-{@code unwindRangeFast} fast path and {@link
   * #tryUnwindSyncRaiseScanSlow}; keeping one copy keeps both callers small.
   */
  private static int finishRaiseInline(Fiber f, HsException raised) {
    // Post-G/H phase attribution: a synchronous raise committed to the
    // handler inline (every inline geometry funnels through here).
    RtsCounters.bumpSyncHandlerTransfer();
    Object argument = handlerArgument(raised);
    Object resolved = Compiled.resolveRtsExceptionCaf(argument);
    if (resolved != null) {
      argument = resolved;
    }
    int raiseMask = f.mask;
    boolean pushedMaskRestore = pushMaskRestoreIfUnmasked(f, raiseMask);
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    f.r[0] = argument;
    f.clearStackOverflowFault();
    f.raised = null;
    f.deliveringAsync = false;
    // No poll-skip arming here: the inline handler runs synchronously inside
    // the raiser's clean poll generation, so arming would leak a skip that
    // blocks the next inline step (tryDirectUnknownReturn, finishInline, and
    // a nested tryUnwind all require a clean poll word). The compiled catch#
    // site arms the skip explicitly on the bounced (CONTINUE/ENTER) paths,
    // exactly matching installHandler for those paths.
    int depth = f.committedR + f.rsp;
    return pushedMaskRestore ? depth : -depth;
  }

  /**
   * Wave 29BA: handler-argument tail for the two lazy cold-dispatcher legs,
   * outlined so each leg stays under HotSpot's inline budget: the {@link
   * #handlerArgument} projection, the unconditional {@link
   * Fiber#clearStackOverflowFault} (D-103), and the shared {@link
   * #resolveRaiseArgument} tail. Register and fault effects are exactly the
   * replaced per-leg sequences.
   */
  private static Object unwindLazyArgument(
      Fiber f, HsException raised, String tag, boolean allowUserFfi) {
    Object argument = handlerArgument(raised);
    f.clearStackOverflowFault();
    return resolveRaiseArgument(f, argument, tag, allowUserFfi);
  }

  /**
   * Wave 29BA: shared {@code STACK_OVERFLOW} fault clear plus RTS-exception
   * CAF resolution for the three cold-dispatcher handler-install legs
   * ({@link Compiled#unwind}, {@code unwindLazy}, {@code unwindLazyWide}),
   * outlined so each leg stays under HotSpot's inline budget. The
   * {@code STACK_OVERFLOW} fault clear keeps the caller's {@code
   * allowUserFfi} snapshot; the placeholder resolution itself is
   * unconditional (See Note [RTS exception placeholders resolve
   * independently of the FFI gate]). The unconditional {@link
   * Fiber#clearStackOverflowFault} stays at the call sites (D-103). Register
   * and fault effects are exactly the replaced per-leg sequences.
   */
  private static Object resolveRaiseArgument(
      Fiber f, Object argument, String tag, boolean allowUserFfi) {
    if (allowUserFfi) {
      if (tag == HsException.STACK_OVERFLOW || HsException.STACK_OVERFLOW.equals(tag)) {
        f.clearFault();
      }
    }
    Object resolved = Compiled.resolveRtsExceptionCaf(argument);
    if (resolved != null) {
      argument = resolved;
    }
    return argument;
  }

  /**
   * Wave 29BA: shared direct handler transfer for the three
   * cold-dispatcher install legs, outlined so each leg stays under HotSpot's
   * inline budget. Runs the exact standard-path sequence: the {@link
   * #pushMaskRestoreIfUnmasked} raise-context mask transition, register
   * clearing, the direct {@link Apply#applyRefVoid} transfer, and the
   * bounced-handler poll skip. Register, mask, poll-skip, and fuel effects
   * are exactly the replaced per-leg sequences.
   */
  private static int directHandlerTransfer(Fiber f, Object closure, Object argument) {
    // Exact mask transition of installHandler above.
    int raiseMask = f.mask;
    pushMaskRestoreIfUnmasked(f, raiseMask);
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    f.r[0] = null;
    f.r[1] = null;
    f.raised = null;
    f.deliveringAsync = false;
    f.fuel--;
    int st = Apply.applyRefVoid(f, closure, argument);
    if (st == Abi.CONTINUE || st == Abi.ENTER) {
      armBouncedHandlerPollSkip(f);
    }
    return st;
  }

  /*
   * Note [Pap-free sync catch transfer]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The cold-dispatcher lazy legs ({@code unwindLazy}, {@code unwindLazyWide})
   * on the fuel-rich, async-free, unchecking clean path used to materialize one
   * handler {@code Pap} per level and run it through the saturating-apply
   * cascade (handler-{@code Pap} materialization plus the enter/apply frames).
   * The frame already carries the captures in partitioned order and compiled
   * handler entries expose scalar {@code b<label>$direct} workers, so
   * {@link #tryDirectLazyTransferNarrow} and {@link #tryDirectLazyTransferWide}
   * run the worker directly with {@code (captures..., exception)} as JVM
   * arguments: zero heap allocation on the leg, zero {@code ApplyFrame}, zero
   * trampoline hop.
   *
   * <p>Each transfer runs the exact {@link #directHandlerTransfer} prefix (the
   * raise-context mask transition via {@link #pushMaskRestoreIfUnmasked},
   * register clearing, delivery clearing, one fuel unit) plus the
   * bounded-nesting grant (the second fuel unit, unit for unit with the
   * {@code Apply.tryDirectRef} path the materialized {@code Pap} used to take)
   * and the shared direct-return epilogue ({@code BLOCK} short-circuits
   * without touching the fiber; every other status leaves the grant first,
   * then arms the bounced-handler poll skip on {@code CONTINUE}/{@code ENTER}).
   *
   * <p>Fail-closed: any doubt returns {@code Integer.MIN_VALUE} with zero fiber
   * mutation and the caller runs the exact previous materialize + transfer path
   * bit for bit unchanged. The gates, in order, are: a non-null raise that is
   * neither {@code STM_RETRY} (which propagates past {@code catch#}) nor
   * {@code STACK_OVERFLOW} (which keeps the full fault-clearing path); a
   * non-null {@code FUNCTION} handler entry; the narrow {@code 0..2} free-count
   * envelope (or {@link #checkLazyWideEnvelope} for the wide lanes); the
   * {@code Apply.drainGateOpen} async/checking discipline plus a clean poll
   * word; a resolved import target that is still a plain {@code FUNCTION}; a
   * scalar lane image the entry's compiled {@code $direct} worker serves; and
   * the bounded-nesting grant. Covered images are the narrow {@code (0 words,
   * 1..3 refs)} captures-plus-exception (see {@link #tryDirectLazyTransferNarrow})
   * and the wide {@code (words, refs+1)} images {@code (0,1..3)}, {@code
   * (1,1..2)}, {@code (2,1)} (see {@link #tryDirectLazyTransferWide}).
   *
   * <p>Invariants: INV-STACK-001..005 hold because the leg only settles
   * explicit-stack accounting (the popped frame stays popped, {@code next} is
   * never set) under the same bounded direct grant the saturating path takes,
   * so no unique live Haskell state sits only in JVM arguments past the grant.
   * INV-RTS-002 holds because the masking, delivery, tag, and poll gates are
   * untouched: every armed async state declines, and {@code throwTo} at this
   * boundary behaves exactly as on the materialize path.
   */

  /*
   * Note [B3 Exception Async Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The `exception-catch-unwind` hot slice keeps every `catch#` /
   * `maskAsyncExceptions#` / `raise#` / async-unwind entry under C2
   * `FreqInlineSize` (325 B) with zero `invokedynamic` string concats:
   * every cold refusal, fault text, descriptor builder, and
   * rarely-taken transfer tail rides outlined in a `*Cold` helper (same
   * classes, same messages, same verdicts, same mutation order —
   * INV-RTS-002 masking/delivery, INV-RTS-004 JMM ordering,
   * INV-STACK-001..005). The outlined legs here are the shared
   * direct-transfer guard prefix (`directTransferGuardsOk`), the wide
   * scalar-coverage gate (`isScalarCoveredWide`), and the wide-Pap
   * `ofN` fallback tail (`materializeLazyWidePapWideCold`). Zero new
   * flags, zero workload identity (INV-QUAL-006).
   */

  /**
   * B3 shared guard prefix for {@link #tryDirectLazyTransferNarrow} and
   * {@link #tryDirectLazyTransferWide} (See Note [B3 Exception Async Inline
   * Budget]): the non-null raise that is neither `STM_RETRY` (which
   * propagates past `catch#`) nor `STACK_OVERFLOW` (which keeps the full
   * fault-clearing path), plus a non-null `FUNCTION` handler entry. Pure
   * reads in the exact historical order, so both call sites keep their
   * verdicts bit for bit while each sheds its guard prefix from the C2
   * inline budget.
   */
  private static boolean directTransferGuardsOk(
      HsException raised, String tag, Info handlerEntry) {
    // See Note [Pap-free sync catch transfer].
    if (raised == null) {
      return false;
    }
    if (tag == HsException.STM_RETRY || HsException.STM_RETRY.equals(tag)) {
      return false;
    }
    if (tag == HsException.STACK_OVERFLOW || HsException.STACK_OVERFLOW.equals(tag)) {
      return false;
    }
    return handlerEntry != null && handlerEntry.kind == Abi.FUNCTION;
  }

  /**
   * B3 wide scalar-coverage gate for {@link #tryDirectLazyTransferWide}
   * (See Note [B3 Exception Async Inline Budget]): true exactly for the
   * covered `(words, refs+1)` images `(0,1..3)`, `(1,1..2)`, `(2,1)`.
   * Verbatim move of the inline predicate, so the uncovered-envelope
   * decline keeps zero fiber mutation.
   */
  private static boolean isScalarCoveredWide(int refCount, int wordCount) {
    return refCount + wordCount == 0
        || (wordCount == 0 && (refCount == 1 || refCount == 2))
        || (wordCount == 1 && (refCount == 0 || refCount == 1))
        || (wordCount == 2 && refCount == 0);
  }

  /*
   * Note [Direct-leg gate and wide dispatch budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three cold-dispatcher install legs ({@code unwindCompiledStandard},
   * {@code unwindLazy}, {@code unwindLazyWide}) admit the immediate scalar
   * transfer under one identical predicate: the FFI-packaging grant, no
   * in-flight async delivery, no checking, a clean poll word, remaining fuel,
   * and a non-control raise tag. The predicate is a pure conjunction of field
   * reads (plus one pure {@code String.equals} on a local tag), so sharing it
   * in {@link #canTakeDirectLeg} is verdict-identical at every site and keeps
   * the two lazy legs from drifting apart silently. Sharing also keeps both
   * lazy legs under HotSpot's {@code FreqInlineSize} (325 B): {@code
   * unwindLazyWide} sat exactly at the budget, and the wide direct entry
   * ({@code tryDirectLazyTransferWide}, 470 B pre-split) declined C2 inlining
   * on the 3-ref bracket shape until its 7-way worker dispatch moved to {@link
   * #invokeWideDirectWorker} (the narrow leg never needed the move at 306 B).
   * The moved dispatch is verbatim, including the unreachable
   * uncovered-geometry arm, so register, mask, poll-skip, and fuel effects
   * match the inline sequence unit for unit.
   */

  /**
   * Shared admission predicate for the immediate scalar transfer on the three
   * cold-dispatcher install legs (See Note [Direct-leg gate and wide dispatch
   * budget]). Pure field reads in the exact historical order, so every call
   * site keeps its verdict bit for bit.
   */
  static boolean canTakeDirectLeg(
      Fiber f, HsException raised, String tag, boolean allowUserFfi) {
    // See Note [Direct-leg gate and wide dispatch budget].
    return allowUserFfi
        && !f.deliveringAsync
        && !f.checking
        && f.pollFlags == 0
        && f.fuel > 1
        && (raised == null
            || (tag != HsException.STACK_OVERFLOW && !HsException.STACK_OVERFLOW.equals(tag)));
  }

  /**
   * Pap-free immediate transfer for the {@code unwindLazy} direct leg over
   * narrow {@code 0..2} captures (See Note [Pap-free sync catch transfer]).
   *
   * <p>Runs the exact {@link #directHandlerTransfer} prefix (mask transition,
   * register clearing, delivery clearing, one fuel unit) plus the bounded
   * {@link Fiber#tryEnterApplyDirect} grant (the second fuel unit) and the
   * shared direct-return epilogue, invoking the handler entry's scalar worker
   * with {@code (captures..., exception)}: {@link Info#invokeDirectR1},
   * {@link Info#invokeDirectR2}, or {@link Info#invokeDirectR3}. Zero heap
   * allocation on the leg. Any doubt (tag gates, non-{@code FUNCTION} entry,
   * out-of-range free count, closed drain gate, unresolved or proxy entry
   * without a compiled scalar worker, uncovered shape, refused grant) returns
   * {@code Integer.MIN_VALUE} with zero fiber mutation.
   */
  static int tryDirectLazyTransferNarrow(Fiber f, Info handlerEntry, Object c0, Object c1,
      int freeCount, Object argument, HsException raised, String tag) {
    // See Note [Pap-free sync catch transfer]; B3: the shared guard prefix
    // rides outlined (See Note [B3 Exception Async Inline Budget]).
    if (!directTransferGuardsOk(raised, tag, handlerEntry)) {
      return Integer.MIN_VALUE;
    }
    if (freeCount < 0 || freeCount > 2) {
      return Integer.MIN_VALUE;
    }
    if (!Apply.drainGateOpen(f)) {
      return Integer.MIN_VALUE;
    }
    if (f.pollFlags != 0) {
      return Integer.MIN_VALUE;
    }
    Info fun = Linker.resolvedImportTarget(handlerEntry);
    if (fun == null || fun.kind != Abi.FUNCTION) {
      return Integer.MIN_VALUE;
    }
    if (fun.wordArgs != 0 || fun.refArgs != freeCount + 1) {
      return Integer.MIN_VALUE;
    }
    if (fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterApplyDirect()) {
      return Integer.MIN_VALUE;
    }
    int raiseMask = f.mask;
    pushMaskRestoreIfUnmasked(f, raiseMask);
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    f.r[0] = null;
    f.r[1] = null;
    f.raised = null;
    f.deliveringAsync = false;
    f.fuel--;
    int st;
    if (freeCount == 0) {
      st = fun.invokeDirectR1(f, argument);
    } else if (freeCount == 1) {
      st = fun.invokeDirectR2(f, c0, argument);
    } else {
      st = fun.invokeDirectR3(f, c0, c1, argument);
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    if (st == Abi.CONTINUE || st == Abi.ENTER) {
      armBouncedHandlerPollSkip(f);
    }
    return st;
  }

  /**
   * Pap-free immediate transfer for the {@code unwindLazyWide} direct leg over
   * the {@code 0..4}-reference / {@code 0..2}-word envelope (See Note [Pap-free
   * sync catch transfer]).
   *
   * <p>Same prefix, grant, and epilogue as {@link #tryDirectLazyTransferNarrow},
   * invoking the scalar worker for the covered {@code (words, refs+1)} images
   * {@code (0,1..3)}, {@code (1,1..2)}, {@code (2,1)} (the capture-free {@code
   * (0,1)} image included). The scalar-shape gate runs ahead of the grant so
   * uncovered envelope-admissible geometries decline with zero fiber mutation.
   * Zero heap allocation on the leg; any other doubt returns {@code
   * Integer.MIN_VALUE} with zero fiber mutation.
   */
  static int tryDirectLazyTransferWide(Fiber f, Info handlerEntry,
      Object c0, Object c1, Object c2, Object c3,
      long w0, long w1, int refCount, int wordCount, int laneMask,
      Object argument, HsException raised, String tag) {
    // See Note [Pap-free sync catch transfer]; B3: the shared guard prefix
    // rides outlined (See Note [B3 Exception Async Inline Budget]).
    if (!directTransferGuardsOk(raised, tag, handlerEntry)) {
      return Integer.MIN_VALUE;
    }
    if (!checkLazyWideEnvelope(refCount, wordCount, laneMask)) {
      return Integer.MIN_VALUE;
    }
    if (!Apply.drainGateOpen(f)) {
      return Integer.MIN_VALUE;
    }
    if (f.pollFlags != 0) {
      return Integer.MIN_VALUE;
    }
    Info fun = Linker.resolvedImportTarget(handlerEntry);
    if (fun == null || fun.kind != Abi.FUNCTION) {
      return Integer.MIN_VALUE;
    }
    if (fun.wordArgs != wordCount || fun.refArgs != refCount + 1) {
      return Integer.MIN_VALUE;
    }
    if (fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    // B3: the scalar-coverage gate rides outlined (See Note
    // [B3 Exception Async Inline Budget]).
    if (!isScalarCoveredWide(refCount, wordCount)) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterApplyDirect()) {
      return Integer.MIN_VALUE;
    }
    int raiseMask = f.mask;
    pushMaskRestoreIfUnmasked(f, raiseMask);
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    f.r[0] = null;
    f.r[1] = null;
    f.raised = null;
    f.deliveringAsync = false;
    f.fuel--;
    // See Note [Direct-leg gate and wide dispatch budget].
    return invokeWideDirectWorker(f, fun, c0, c1, c2, c3, w0, w1, refCount, wordCount, argument);
  }

  /**
   * Scalar-worker dispatch plus direct-return epilogue for {@link
   * #tryDirectLazyTransferWide} (See Note [Direct-leg gate and wide dispatch
   * budget]). Verbatim move of the inline tail: the covered {@code
   * (words, refs+1)} images invoke their scalar worker; {@code BLOCK}
   * short-circuits without touching the fiber; every other status leaves the
   * grant first, then arms the bounced-handler poll skip on {@code
   * CONTINUE}/{@code ENTER}. The trailing arm is unreachable (the scalar gate
   * admits only dispatched shapes) and stays exactly as before.
   */
  private static int invokeWideDirectWorker(Fiber f, Info fun, Object c0, Object c1, Object c2,
      Object c3, long w0, long w1, int refCount, int wordCount, Object argument) {
    // See Note [Direct-leg gate and wide dispatch budget].
    int st;
    if (refCount + wordCount == 0) {
      st = fun.invokeDirectR1(f, argument);
    } else if (wordCount == 0 && refCount == 1) {
      st = fun.invokeDirectR2(f, c0, argument);
    } else if (wordCount == 0) {
      st = fun.invokeDirectR3(f, c0, c1, argument);
    } else if (wordCount == 1 && refCount == 0) {
      st = fun.invokeDirectW1R1(f, w0, argument);
    } else if (wordCount == 1) {
      st = fun.invokeDirectW1R2(f, w0, c0, argument);
    } else if (refCount == 0) {
      st = fun.invokeDirectW2R1(f, w0, w1, argument);
    } else {
      f.leaveDirect();
      return Integer.MIN_VALUE;
    }
    if (st == Abi.BLOCK) {
      return Abi.BLOCK;
    }
    f.leaveDirect();
    if (st == Abi.CONTINUE || st == Abi.ENTER) {
      armBouncedHandlerPollSkip(f);
    }
    return st;
  }

  /**
   * Wave 29BA: builds the handler {@code Pap} for {@code unwindLazy} from
   * the popped narrow-frame captures, outlined so the leg stays under
   * HotSpot's inline budget. Returns {@code null} (fail-closed, the caller
   * faults) when the free count falls outside the admitted {@code 0..2}
   * all-reference envelope. Allocation behavior is exactly the replaced
   * inline switch (one flat {@code Pap} on the cold path only).
   */
  private static Object materializeLazyPap(
      Info handlerEntry, Object c0, Object c1, int freeCount) {
    Object out;
    if (freeCount == 0) {
      out = new Pap.C0(handlerEntry, 2);
    } else if (freeCount == 1) {
      out = new Pap.R1(handlerEntry, c0, 2);
    } else if (freeCount == 2) {
      out = new Pap.R2(handlerEntry, c0, c1, 2);
    } else {
      out = null;
    }
    // Post-G/H phase attribution: the cold path materialized a Pap
    // (fail-closed nulls allocate nothing and are not counted).
    if (out != null) {
      RtsCounters.bumpSyncPapFallback();
    }
    return out;
  }

  /**
   * Wave 32B: arm the one-shot async-poll skip after a bounced (non-{@code
   * pollAsync}) handler install. The refresh (never a raw word clear) keeps
   * a concurrent foreign inbox post visible. No-op while an async delivery
   * is in flight. Called by the compiled {@code catch#} site when the
   * handler transfer bounces, never on the fully-inline path.
   */
  public static void armBouncedHandlerPollSkip(Fiber f) {
    if (!f.deliveringAsync) {
      f.skipAsyncPoll = true;
      f.refreshPollFlags();
    }
  }

  /**
   * Wave 32D: true for the standard codegen-emitted compiled catch
   * trampoline (a 0-word/2-ref arity-2 FUNCTION whose name ends in
   * {@code "<catch-handler>"}). Synthetic RTS tests use custom trampoline
   * Infos with other names and keep the exact legacy install path.
   */
  private static boolean isStandardCompiledTrampoline(Info trampoline) {
    return trampoline != null
        && trampoline.kind == Abi.FUNCTION
        && trampoline.wordArgs == 0
        && trampoline.refArgs == 2
        && trampoline.formalArity == 2
        && trampoline.name != null
        && trampoline.name.endsWith("<catch-handler>");
  }

  @Override
  public int run(int label, Fiber f) {
    return f.fault("RETURN into <catch>");
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    // STM retry is not a user exception — propagate past catch# (W1.4).
    // Wave 35A2: reference-first test (verdict-identical; raiseUser-built
    // retries carry the interned constant).
    HsException raised = f.raised;
    String tag = raised == null ? null : raised.tag();
    if (tag == HsException.STM_RETRY || HsException.STM_RETRY.equals(tag)) {
      f.popR(); // handler
      f.mask = (int) f.popW();
      return Abi.RAISE;
    }
    Info handler = (Info) f.popR();
    f.popW(); // saved install word: storage only, never the handler mask.
    f.dropTopSpecialIf(FRAME);
    // Pinned native rule (Exception.cmm:579-620, T23513): the handler runs
    // masked at least interruptibly, and the raise-context (pre-catch) mask
    // is restored exactly when it returns.
    installHandler(f, handler, handlerArgument(f.raised), isFastOrAllowUserFfi());
    return Abi.CONTINUE;
  }

  /*
   * Note [RTS exception placeholders resolve independently of the FFI gate]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The RTS-owned exception placeholders (RtsExceptions.nonTermination
   * for blackhole <<loop>>, blockedIndefinitelyOnMVar/STM for deadlock
   * detection, the arithmetic and stack-overflow stand-ins) are core
   * evaluation semantics, not user-FFI artifacts: they arise in pure
   * programs (a self-looping thunk under forkIO's `catch action
   * childHandler`, see concurrent/should_run T4030) and every Haskell
   * catch# handler is compiled against the REAL exception shape
   * (SomeException is a wide constructor). Delivering the raw Con.C0
   * placeholder to such a handler tears the type system: the handler
   * entry checkcasts to the wide shape and the fiber dies with
   * ClassCastException instead of reporting the exception.
   *
   * Therefore placeholder -> linked-CAF resolution
   * (Compiled.resolveRtsExceptionCaf) runs on EVERY catch# handler
   * install, and the nine exception CAFs are linked as extra roots,
   * unconditionally: never gated on ghcjvm.allowUserFfi, which permits
   * user FFI only (Loader/FFI admission). When the image genuinely lacks
   * the CAF (pruned/broken packaging) resolution misses and the raw
   * placeholder is delivered, as before: that packaging defect surfaces
   * as the handler's own fault, never masked here. The choke points are
   * the base/legacy/wide installs (installHandler), the sync-inline tail
   * (finishRaiseInline), the lazy argument tail (resolveRaiseArgument),
   * and the Pap-free direct register images (installLazyNarrow,
   * tryInstallLazyWide, which re-probe idempotently at entry); the
   * catchSTM# delivery (StmCatchOps.enterHandler) resolves through the
   * same helper for the same reason. Resolution is idempotent (a linked
   * CAF is never Con.C0, so a second probe is one instanceof), and no
   * JMM, masking, or stack discipline moves (INV-STACK-001..005,
   * INV-RTS-001..003): only which object lands in r[0] changes.
   */
  /**
   * Shared direct/compiled handler install: the restore goes atop the freed
   * slots (the install cannot fail — both geometries freed at least 1W+1R),
   * entry follows the raise-context mask, and the raised state clears. The
   * caller sets any extra delivery registers (compiled {@code r[1]}) before
   * calling; {@code argument} is the already-computed {@code r[0]} value.
   *
   * <p>W20-3: the caller passes the per-unwind {@code allowUserFfi} snapshot
   * ({@link Scheduler#isAllowUserFfi}) so each unwind pays one cached read
   * instead of one {@code Hashtable} lookup per level. Semantics are
   * identical to the old live {@code Boolean.getBoolean} read: the snapshot
   * honors mid-JVM {@code System.setProperty} toggles on every call (the
   * Wave 8 toggle stress pins this), it just skips re-parsing when the
   * property reference is unchanged.
   */
  private static void installHandler(
      Fiber f, Info handler, Object argument, boolean allowUserFfi) {
    // See Note [RTS exception placeholders resolve independently of the
    // FFI gate]: every install offers the linked CAF when one is present.
    // Idempotent for already-resolved arguments (never Con.C0): one
    // instanceof when the registry has nothing to offer.
    Object resolved = Compiled.resolveRtsExceptionCaf(argument);
    if (resolved != null) {
      argument = resolved;
    }
    int raiseMask = f.mask;
    // WT-7-5: mask condition first so the common unmasked catch# never pays
    // even the cached read; the snapshot still honors dynamic
    // System.setProperty toggles whenever the mask condition holds.
    if ((raiseMask != Abi.UNMASKED || f.topIsMaskFrame(raiseMask)) && allowUserFfi) {
      // Native Exception.cmm:601 only pushes a mask restore frame when
      // entering the handler from UNMASKED (changing mask to MASKED_INTERRUPTIBLE).
    } else {
      f.pushW(raiseMask);
      f.pushMaskInfo();
    }
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    f.r[0] = argument;
    // D-103: a caught stack overflow must not kill the next schedule: clear
    // the fault on every handler install, not only under allowUserFfi.
    f.clearStackOverflowFault();
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    // Wave 19 Track 4: the delivering/skip legs of the poll word change here.
    f.refreshPollFlags();
    f.next = handler;
  }

  /**
   * Wave 29BC: Pap-free install for a narrow lazy {@code catch#} on the
   * dispatcher (async/bounced/cross-segment/fuel-drained) path. Installs the
   * exact post-{@code Pap.enterWithRef} fiber state — the captures then the
   * exception in the reference bank, {@code next} = the handler entry —
   * without materializing the intermediate heap {@code Pap} and without the
   * {@code STANDARD_TRAMPOLINE} hop: the dispatcher's next step runs the
   * entry block directly, exactly as after a saturated {@code Pap}
   * application (the direct leg already installs the same state through
   * {@code tryDirectRef}/{@code enterWithRef}). The mask transition,
   * poll-skip arming, fault clearing, and delivery clearing match {@link
   * #installHandler} bit for bit (including its {@code allowUserFfi}
   * restore-push rule); reference lanes above the image are nulled
   * deterministically, and under a missing grant or checking the tail is
   * cleared exactly like {@code enterWithRef}'s lane-clearing parity.
   * Zero allocation on the install leg.
   *
   * <p>Fail-closed: an exotic handler entry (not {@code FUNCTION}) or a free
   * count outside the narrow {@code 0..2} envelope keeps the exact replaced
   * {@code Pap} + {@code STANDARD_TRAMPOLINE} install.
   */
  private static int installLazyNarrow(
      Fiber f, Info handlerEntry, Object c0, Object c1, int freeCount, Object argument,
      boolean allowUserFfi) {
    // See Note [RTS exception placeholders resolve independently of the
    // FFI gate]: the direct register image must carry the linked CAF,
    // exactly like installHandler does for the trampoline legs. Live
    // callers pre-resolve, so this is normally one instanceof
    // (idempotent: a linked CAF is never Con.C0); it keeps this leg
    // correct for every future caller on its own.
    Object resolvedNarrow = Compiled.resolveRtsExceptionCaf(argument);
    if (resolvedNarrow != null) {
      argument = resolvedNarrow;
    }
    if (handlerEntry == null
        || handlerEntry.kind != Abi.FUNCTION
        || freeCount < 0
        || freeCount > 2) {
      Object closure = materializeLazyPap(handlerEntry, c0, c1, freeCount);
      if (closure == null) {
        return faultFreeCountCold(f, freeCount);
      }
      f.r[1] = closure;
      installHandler(f, STANDARD_TRAMPOLINE, argument, allowUserFfi);
      return Abi.CONTINUE;
    }
    // Exact mask transition of installHandler above.
    int raiseMask = f.mask;
    if ((raiseMask != Abi.UNMASKED || f.topIsMaskFrame(raiseMask)) && allowUserFfi) {
      // Native Exception.cmm:601 only pushes a mask restore frame when
      // entering the handler from UNMASKED (changing mask to MASKED_INTERRUPTIBLE).
    } else {
      f.pushW(raiseMask);
      f.pushMaskInfo();
    }
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    // Exact enterWithRef image: captures in order, then the exception.
    // Lanes above the image are nulled deterministically (no new retention).
    if (freeCount == 0) {
      f.r[0] = argument;
      f.r[1] = null;
      f.r[2] = null;
    } else if (freeCount == 1) {
      f.r[0] = c0;
      f.r[1] = argument;
      f.r[2] = null;
    } else {
      f.r[0] = c0;
      f.r[1] = c1;
      f.r[2] = argument;
    }
    f.r[3] = null;
    if (!allowUserFfi || f.checking) {
      Arrays.fill(f.r, 4, Abi.REGISTER_CAPACITY, null);
    }
    f.clearStackOverflowFault();
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    f.refreshPollFlags();
    f.next = handlerEntry;
    return Abi.CONTINUE;
  }

  /**
   * Wave 5a: shared wide-geometry envelope check for the two cold wide
   * {@code catch#} install paths ({@link #materializeLazyWidePap} and {@link
   * #tryInstallLazyWide}). True exactly for the structurally admissible
   * shapes: {@code 0..4} reference lanes, {@code 0..2} word lanes, at most 6
   * total lanes, no lane-mask bits above the total, and a lane-mask
   * reference count that agrees with {@code refCount}. One site, so the
   * Pap-building and the Pap-free installs can never disagree on which
   * shapes are admissible (the triad pins their agreement differentially).
   */
  private static boolean checkLazyWideEnvelope(int refCount, int wordCount, int laneMask) {
    if (refCount < 0 || refCount > 4 || wordCount < 0 || wordCount > 2
        || refCount + wordCount > 6) {
      return false;
    }
    int total = refCount + wordCount;
    int mask = laneMask & 0x3F;
    if ((mask >>> total) != 0) {
      return false;
    }
    int refs = 0;
    for (int i = 0; i < total; i++) {
      if (((mask >>> i) & 1) != 0) {
        refs++;
      }
    }
    return refs == refCount;
  }

  /**
   * Wave 5a: Pap-free install for a wide {@code catch#} on the dispatcher
   * slow path (checking, armed async delivery, raised poll flags, drained
   * fuel, or a {@code STACK_OVERFLOW} tag — the gates the direct {@code
   * Pap} transfer declines). Installs the exact post-{@code
   * Pap.enterWithRef} fiber state — the captured words then the captured
   * references in free order plus the exception in the lanes, {@code next}
   * = the handler entry — without materializing the intermediate heap
   * {@code Pap} and without the {@code STANDARD_TRAMPOLINE} hop, exactly
   * like {@link #installLazyNarrow} does for the narrow geometry. The mask
   * transition, poll-skip arming, fault clearing, and delivery clearing
   * match {@link #installHandler} bit for bit (including its {@code
   * allowUserFfi} restore-push rule); lanes above the image are nulled or
   * zeroed deterministically, and under a missing grant or checking the
   * tail is cleared exactly like {@code enterWithRef}'s lane-clearing
   * parity. Zero allocation on the install leg.
   *
   * <p>Fail-closed: returns {@code false} (the caller keeps the exact
   * replaced {@code Pap} + {@code STANDARD_TRAMPOLINE} install) when the
   * handler entry is not a plain {@code FUNCTION} or the counts/lane mask
   * fall outside the admitted envelope (see {@link #checkLazyWideEnvelope}).
   * The popped frame stays popped either way (the cold pop prologue already
   * ran); only the install differs.
   */
  private static boolean tryInstallLazyWide(
      Fiber f, Info handlerEntry, Object c0, Object c1, Object c2, Object c3,
      long w0, long w1, int refCount, int wordCount, int laneMask,
      Object argument, boolean allowUserFfi) {
    // See Note [RTS exception placeholders resolve independently of the
    // FFI gate]: the direct register image must carry the linked CAF,
    // exactly like installHandler does for the trampoline legs. Live
    // callers pre-resolve, so this is normally one instanceof
    // (idempotent: a linked CAF is never Con.C0); it keeps this leg
    // correct for every future caller on its own.
    Object resolvedWide = Compiled.resolveRtsExceptionCaf(argument);
    if (resolvedWide != null) {
      argument = resolvedWide;
    }
    if (handlerEntry == null
        || handlerEntry.kind != Abi.FUNCTION
        || !checkLazyWideEnvelope(refCount, wordCount, laneMask)) {
      return false;
    }
    // Exact mask transition of installHandler above.
    int raiseMask = f.mask;
    if ((raiseMask != Abi.UNMASKED || f.topIsMaskFrame(raiseMask)) && allowUserFfi) {
      // Native Exception.cmm:601 only pushes a mask restore frame when
      // entering the handler from UNMASKED (changing mask to MASKED_INTERRUPTIBLE).
    } else {
      f.pushW(raiseMask);
      f.pushMaskInfo();
    }
    f.mask = raiseMask == Abi.UNMASKED ? Abi.MASKED_INTERRUPTIBLE : raiseMask;
    // Exact enterWithRef image: captured words in free order, captured
    // references in free order, then the exception. Storage already
    // separates the lanes (words in w0/w1, references in c0..c3), so the
    // image is the lane prefixes, matching the materialized Pap's
    // words-first/refs-first partition order.
    if (wordCount >= 1) {
      f.w[0] = w0;
    }
    if (wordCount >= 2) {
      f.w[1] = w1;
    }
    if (refCount >= 1) {
      f.r[0] = c0;
    }
    if (refCount >= 2) {
      f.r[1] = c1;
    }
    if (refCount >= 3) {
      f.r[2] = c2;
    }
    if (refCount >= 4) {
      f.r[3] = c3;
    }
    f.r[refCount] = argument;
    // Lanes above the image are cleared deterministically (no retention):
    // the small prefix always, the tail exactly like enterWithRef's
    // lane-clearing parity under a missing grant or checking.
    for (int i = refCount + 1; i <= 4; i++) {
      f.r[i] = null;
    }
    for (int i = wordCount; i < 2; i++) {
      f.w[i] = 0L;
    }
    if (!allowUserFfi || f.checking) {
      Arrays.fill(f.w, 2, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, 5, Abi.REGISTER_CAPACITY, null);
    }
    f.clearStackOverflowFault();
    f.raised = null;
    f.deliveringAsync = false;
    f.skipAsyncPoll = true;
    f.refreshPollFlags();
    f.next = handlerEntry;
    return true;
  }

  /**
   * Wave 5a: cold {@code Pap} + standard-trampoline install tail of {@link
   * Compiled#unwindLazyWide} for shapes {@link #tryInstallLazyWide}
   * declines, outlined so the admissible-shape leg stays straight-line.
   * Materializes the handler {@code Pap} (the single cold-path allocation,
   * counted), then the exact standard-path install. Register, mask,
   * poll-skip, and fuel effects are exactly the previously inline sequence.
   */
  private static int installWidePapCold(
      Fiber f, Compiled.LazyCatchPop pop, Object argument, boolean allowUserFfi) {
    Object closure = Compiled.materializeLazyWidePap(pop.handlerEntry, pop.c0, pop.c1, pop.c2,
        pop.c3, pop.w0, pop.w1, pop.refCount, pop.wordCount, pop.laneMask);
    if (closure == null) {
      return faultRefWordCold(f, pop.refCount, pop.wordCount);
    }
    // Post-G/H phase attribution: the cold path materialized a Pap
    // (fail-closed nulls allocate nothing and fault above uncounted).
    RtsCounters.bumpSyncPapFallback();
    f.r[1] = closure;
    installHandler(f, STANDARD_TRAMPOLINE, argument, allowUserFfi);
    return Abi.CONTINUE;
  }

  /**
   * Value placed in {@code r[0]} when a {@code catch#} handler is installed.
   *
   * <p>USER delivers {@link HsException#payload()}, the thrown Haskell value.
   * A null USER payload stays null. The handler does not receive the wrapper.
   *
   * <p>A non-USER tag that carries a Haskell closure
   * ({@link HsException#STACK_OVERFLOW}) delivers that closure. The non-USER
   * branch stays for tags that still have no payload
   * ({@link HsException#RESOURCE_CLOSED}). {@link HsException#STM_RETRY} never
   * reaches this method.
   */
  static Object handlerArgument(HsException raised) {
    if (raised == null) {
      return null;
    }
    // Wave 35A2: reference-first tag test. Raises built by Fiber.raiseUser
    // (the raise#/raiseIO# path) carry the interned USER constant, so the
    // hot USER path skips the String.equals scan; foreign tags with an
    // equal spelling still match via equals. Verdict-identical: either
    // test grants exactly when the tag spells "user".
    String tag = raised.tag();
    // Single payload fetch: payload() reads a final field, so one read
    // serves both the null test and the return (was two virtual calls per
    // handler install on this hot path).
    Object payload = raised.payload();
    if (tag == HsException.USER || HsException.USER.equals(tag) || payload != null) {
      return payload;
    }
    return raised;
  }

  /**
   * Package-visible projection of {@link Compiled#resolveRtsExceptionCaf}
   * for non-{@code catch#} delivery legs (see {@link StmCatchOps}): the
   * linked CAF for an RTS-owned placeholder, or {@code null} when the
   * argument is not a placeholder or the image lacks the CAF. Never
   * throws; a miss delivers the raw argument exactly as before.
   */
  static Object resolveRtsExceptionCaf(Object arg) {
    return Compiled.resolveRtsExceptionCaf(arg);
  }

  @Override
  public Info info(int label) {
    return FRAME;
  }

  /**
   * Cold {@code STM_RETRY} leg of {@link Compiled#unwind} (WO-W29AR): {@code
   * retry#} propagates past {@code catch#} without running any handler,
   * restoring the saved mask. Outlined so the hot USER standard-trampoline
   * path stays straight-line for C2. The bulk pop, the per-slot clearing
   * (INV-HEAP-002), the causal truncation, the mask restore, and the {@code
   * RAISE} verdict are exactly the replaced sequence.
   */
  private static int unwindRetryCold(Fiber f) {
    int p = f.rsp;
    if (p >= 3) {
      Object[] rs = f.rs;
      rs[p - 1] = null;
      rs[p - 2] = null;
      rs[p - 3] = null;
      f.rsp = p - 3;
      truncateCausalIfLive(f, f.committedR + f.rsp);
    } else {
      f.popR(); // compiled Info
      f.popR(); // trampoline
      f.popR(); // handler closure
    }
    f.mask = (int) f.popW();
    return Abi.RAISE;
  }

  /**
   * Cold legacy-install leg of {@link Compiled#unwind} (WO-W29AR): custom
   * (non-standard) trampolines install via the shared {@link
   * #installHandler} tail with the handler closure in {@code r[1]}. Outlined
   * so the hot standard-trampoline direct-apply path stays straight-line for
   * C2. Register and mask effects are exactly the replaced sequence.
   */
  private static int installLegacyCold(
      Fiber f, Info trampoline, Object closure, Object argument, boolean allowUserFfi) {
    f.r[1] = closure;
    installHandler(f, trampoline, argument, allowUserFfi);
    return Abi.CONTINUE;
  }

  /** Code for the compiled 1W2REF geometry ({@link #compiledFrame()}). */
  private static final class Compiled extends Code {
    private Compiled() {}

    @Override
    public int run(int label, Fiber f) {
      return f.fault("RETURN into <catch-compiled>");
    }

    @Override
    public int unwind(Fiber f) {
      // Wave 29AU: the lazy-handler sibling geometry (no handler Pap on the
      // stack, captures plus the handler entry instead) runs its own legs.
      // The frame Info on top distinguishes the geometries by exact identity.
      if (f.rsp > 0 && f.rs[f.rsp - 1] == COMPILED_LAZY_HANDLER) {
        return unwindLazy(f);
      }
      // Wave 29AW: the wide lazy-handler sibling geometry runs the wide legs.
      if (f.rsp > 0 && f.rs[f.rsp - 1] == COMPILED_LAZY_WIDE) {
        return unwindLazyWide(f);
      }
      HsException raised = f.raised;
      // Wave 35A2: reference-first tag tests. Raises built by
      // Fiber.raiseUser carry the interned constants, so the hot USER path
      // skips both String.equals scans; foreign tags with an equal
      // spelling still match via equals. Verdict-identical to the old
      // equals-only shape.
      String tag = raised == null ? null : raised.tag();
      // STM retry bypasses the handler: drop both refs, restore the saved
      // mask, keep propagating. Outlined cold (WO-W29AR); see
      // unwindRetryCold for the identical sequence.
      if (tag == HsException.STM_RETRY || HsException.STM_RETRY.equals(tag)) {
        return unwindRetryCold(f);
      }
      // Wave 29BA: the standard-geometry commit is outlined (see
      // unwindCompiledStandard) so this dispatch entry stays under HotSpot's
      // inline budget.
      return unwindCompiledStandard(f, raised, tag);
    }

    /**
     * Wave 29BA: standard-geometry commit of {@link #unwind}, outlined so
     * the dispatch entry stays under HotSpot's inline budget. Pops the
     * compiled frame (bulk pop with per-slot clearing, INV-HEAP-002), runs
     * the shared {@link CatchFrame#resolveRaiseArgument} tail, then either
     * the direct {@link CatchFrame#directHandlerTransfer} for the standard
     * compiled {@code <catch-handler>} trampoline (zero ApplyFrame hops) or
     * the exact legacy install path for custom trampolines (see {@link
     * CatchFrame#installLegacyCold}). Register, mask, poll-skip, fault, and
     * fuel effects are exactly the previously inline sequence.
     */
    private static int unwindCompiledStandard(Fiber f, HsException raised, String tag) {
      // Wave 35A2: same bulk pop for the handler-install leg (compiled
      // Info, trampoline, handler closure, bottom-to-top). Values the site
      // needs (trampoline, closure) are read before nulling.
      Info trampoline;
      Object closure;
      {
        int p = f.rsp;
        if (p >= 3) {
          Object[] rs = f.rs;
          trampoline = (Info) rs[p - 2];
          closure = rs[p - 3];
          rs[p - 1] = null;
          rs[p - 2] = null;
          rs[p - 3] = null;
          f.rsp = p - 3;
          truncateCausalIfLive(f, f.committedR + f.rsp);
        } else {
          f.popR(); // compiled Info
          trampoline = (Info) f.popR();
          closure = f.popR();
        }
      }
      f.popW(); // saved install word: storage only, never the handler mask.
      f.dropTopSpecialIf(COMPILED);
      // The trampoline reads the handler closure from r1 (0W2R/arity2, no
      // stack pop), so the restore goes atop the freed slots (popped 1W+3R,
      // push 1W+1R). The install cannot fail.
      // W20-3: one snapshot per unwind, shared with installHandler below
      // (was two Hashtable lookups per level). D-103: the fault clear runs
      // on every compiled unwind (inside unwindLazyArgument), not only
      // under allowUserFfi.
      boolean allowUserFfi = isFastOrAllowUserFfi();
      Object argument = unwindLazyArgument(f, raised, tag, allowUserFfi);
      // Wave 32D: synchronous raises through the standard compiled
      // <catch-handler> trampoline apply the handler closure directly in
      // the dispatcher RAISE loop — zero ApplyFrame.voidFrame, zero
      // bootstrap hops, zero extra poll refreshes per level. Custom
      // trampolines (synthetic RTS tests whose names do not end in
      // "<catch-handler>") keep the exact legacy install path below.
      // Wave 35E: codegen-emitted sites store the canonical marker, so the
      // identity compare short-circuits the suffix scan; the structural
      // check stays for direct pushers with real per-site blocks.
      // See Note [Direct-leg gate and wide dispatch budget].
      if ((trampoline == STANDARD_TRAMPOLINE || isStandardCompiledTrampoline(trampoline))
          && canTakeDirectLeg(f, raised, tag, allowUserFfi)) {
        return directHandlerTransfer(f, closure, argument);
      }
      // Custom trampolines keep the exact legacy install path, outlined
      // cold (WO-W29AR); see installLegacyCold for the identical sequence.
      return installLegacyCold(f, trampoline, closure, argument, allowUserFfi);
    }

    /**
     * Wave 29BA: popped lazy-catch payload (cold path only). Lets {@link
     * #unwindLazy} / {@link #unwindLazyWide} stay under HotSpot's inline
     * budget: the pop prologue fills one of these and the leg consumes it.
     * Never a {@link Fiber} field (INV-STACK-004): one reusable holder per
     * thread via {@link #CATCH_POP_CACHE}, so the cold legs allocate zero
     * heap per unwind (the holder's fields are fully overwritten by the pop
     * prologue before every use, and consumed before any re-entrant Haskell
     * execution, so sharing is sound).
     */
    private static final ThreadLocal<LazyCatchPop> CATCH_POP_CACHE =
        ThreadLocal.withInitial(LazyCatchPop::new);

    private static final class LazyCatchPop {
      Info handlerEntry;
      Object c0;
      Object c1;
      Object c2;
      Object c3;
      long w0;
      long w1;
      int refCount;
      int wordCount;
      int laneMask;
      int freeCount;
    }

    /**
     * Wave 29BA: narrow-frame pop prologue of {@link #unwindLazy}, outlined
     * so the leg stays under HotSpot's inline budget. Bulk-pops the lazy
     * frame plus its payload and packed word (per-slot clearing,
     * INV-HEAP-002), restores a folded nested mask if present (P1), drops
     * the lazy special entry, and decodes the free count. Register, mask,
     * and causal effects are exactly the previously inline sequence.
     */
    private static void unwindLazyPopNarrow(Fiber f, LazyCatchPop out) {
      Info handlerEntry;
      Object c0;
      Object c1;
      long packed;
      {
        int p = f.rsp;
        if (p >= 4) {
          Object[] rs = f.rs;
          handlerEntry = (Info) rs[p - 2];
          c1 = rs[p - 3];
          c0 = rs[p - 4];
          rs[p - 1] = null;
          rs[p - 2] = null;
          rs[p - 3] = null;
          rs[p - 4] = null;
          f.rsp = p - 4;
          truncateCausalIfLive(f, f.committedR + f.rsp);
        } else {
          f.popR(); // lazy Info
          handlerEntry = (Info) f.popR();
          c1 = f.popR();
          c0 = f.popR();
        }
      }
      packed = f.popW(); // capture-time storage only, never the handler mask.
      // Wave 29AY (P1): a folded nested mask has no MaskFrame to restore
      // the pre-catch mask on this cold path either.
      restoreNestedMaskIfFolded(f, packed);
      f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
      out.handlerEntry = handlerEntry;
      out.c0 = c0;
      out.c1 = c1;
      out.freeCount = (int) ((packed >>> 8) & 0xFF);
    }

    /**
     * Wave 29BA: wide-frame pop prologue of {@link #unwindLazyWide}, outlined
     * so the leg stays under HotSpot's inline budget. Bulk-pops the wide
     * frame plus its payload and packed/word lanes (per-slot clearing,
     * INV-HEAP-002), restores a folded nested mask if present (P1), drops
     * the wide special entry, and decodes the counts. Register, mask, and
     * causal effects are exactly the previously inline sequence.
     */
    private static void unwindLazyPopWide(Fiber f, LazyCatchPop out) {
      unwindLazyPopWideRefs(f, out);
      long w1 = f.popW(); // capture-time storage only, never the handler mask.
      long w0 = f.popW(); // capture-time storage only, never the handler mask.
      long packed = f.popW(); // capture-time storage only, never the handler mask.
      // Wave 29AY (P1): a folded nested mask has no MaskFrame to restore
      // the pre-catch mask on this cold path either.
      restoreNestedMaskIfFolded(f, packed);
      f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
      out.w0 = w0;
      out.w1 = w1;
      out.refCount = (int) ((packed >>> 8) & 0xFF);
      out.wordCount = (int) ((packed >>> 16) & 0xFF);
      out.laneMask = (int) ((packed >>> 24) & 0xFF);
    }

    /**
     * Wave 29BA: wide-frame reference-lane pop of {@link #unwindLazyPopWide},
     * outlined so both halves stay under HotSpot's inline budget. Pops the
     * wide Info, the handler entry, and the four capture lanes (bulk pop
     * with per-slot clearing, INV-HEAP-002, else the cross-segment {@code
     * popR} chain). Register and causal effects are exactly the previously
     * inline sequence.
     */
    private static void unwindLazyPopWideRefs(Fiber f, LazyCatchPop out) {
      int p = f.rsp;
      if (p >= 6) {
        Object[] rs = f.rs;
        out.handlerEntry = (Info) rs[p - 2];
        out.c3 = rs[p - 3];
        out.c2 = rs[p - 4];
        out.c1 = rs[p - 5];
        out.c0 = rs[p - 6];
        rs[p - 1] = null;
        rs[p - 2] = null;
        rs[p - 3] = null;
        rs[p - 4] = null;
        rs[p - 5] = null;
        rs[p - 6] = null;
        f.rsp = p - 6;
        truncateCausalIfLive(f, f.committedR + f.rsp);
      } else {
        f.popR(); // wide Info
        out.handlerEntry = (Info) f.popR();
        out.c3 = f.popR();
        out.c2 = f.popR();
        out.c1 = f.popR();
        out.c0 = f.popR();
      }
    }

    /**
     * Cold {@code STM_RETRY} leg of {@link #unwindLazy} (Wave 29AU): {@code
     * retry#} propagates past the lazy {@code catch#} without running any
     * handler, restoring the saved mask from the packed word's low byte. The
     * free count rides out in the discarded captures. Outlined cold so the
     * hot handler-install leg stays straight-line for C2. Register and mask
     * effects are exactly the {@link #unwindRetryCold} sequence over the lazy
     * 1W4R extent.
     */
    private static int unwindLazyRetryCold(Fiber f) {
      int p = f.rsp;
      if (p >= 4) {
        Object[] rs = f.rs;
        rs[p - 1] = null;
        rs[p - 2] = null;
        rs[p - 3] = null;
        rs[p - 4] = null;
        f.rsp = p - 4;
        truncateCausalIfLive(f, f.committedR + f.rsp);
      } else {
        f.popR(); // lazy Info
        f.popR(); // handler entry
        f.popR(); // c1 capture (possibly null)
        f.popR(); // c0 capture (possibly null)
      }
      f.mask = ((int) f.popW()) & 0xFF;
      f.dropTopSpecialIf(COMPILED_LAZY_HANDLER);
      return Abi.RAISE;
    }

    /**
     * Cold-dispatcher install of a lazy {@code catch#} handler (Wave 29AU):
     * the async/bounced/cross-segment path that the inline {@code
     * tryUnwindSyncRaiseLazy2Inline} declines. Runs the exact standard-path
     * sequence: {@code STACK_OVERFLOW} clears the fault first, then the
     * direct {@link Apply#applyRefVoid} transfer (over a materialized handler
     * {@code Pap}) under the usual gates, else the Pap-free {@link
     * CatchFrame#installLazyNarrow} install (captures plus the exception
     * straight into the reference bank, {@code next} = the handler entry —
     * zero heap allocation). Register, mask, poll-skip, and fuel effects in
     * each leg are exactly the standard {@link #unwind} legs.
     */
    private static int unwindLazy(Fiber f) {
      HsException raised = f.raised;
      String tag = raised == null ? null : raised.tag();
      if (tag == HsException.STM_RETRY || HsException.STM_RETRY.equals(tag)) {
        return unwindLazyRetryCold(f);
      }
      // Wave 29BA: the pop prologue is outlined (see unwindLazyPopNarrow)
      // so this leg stays under HotSpot's inline budget.
      // Slot-12: reused thread-local holder, zero heap per unwind.
      LazyCatchPop pop = CATCH_POP_CACHE.get();
      unwindLazyPopNarrow(f, pop);
      boolean allowUserFfi = isFastOrAllowUserFfi();
      // Wave 29BA: shared argument tail (see unwindLazyArgument).
      Object argument = unwindLazyArgument(f, raised, tag, allowUserFfi);
      // See Note [Direct-leg gate and wide dispatch budget].
      if (canTakeDirectLeg(f, raised, tag, allowUserFfi)) {
        // See Note [Pap-free sync catch transfer]: the immediate scalar
        // transfer runs first (zero allocation); any doubt falls through to
        // the exact previous materialize + transfer path below.
        int fast = tryDirectLazyTransferNarrow(
            f, pop.handlerEntry, pop.c0, pop.c1, pop.freeCount, argument, raised, tag);
        if (fast != Integer.MIN_VALUE) {
          return fast;
        }
        // The direct transfer applies a heap Pap. Synthetic entries need
        // the Pap.apply protocol (they run entry.run, not runDirect*), so
        // the direct leg keeps materializing (see materializeLazyPap).
        Object closure = materializeLazyPap(pop.handlerEntry, pop.c0, pop.c1, pop.freeCount);
        if (closure == null) {
          return faultFreeCountCold(f, pop.freeCount);
        }
        return directHandlerTransfer(f, closure, argument);
      }
      // Wave 29BC: Pap-free install (see installLazyNarrow): zero heap
      // allocation on async/bounced/cross-segment/fuel-drained delivery.
      return installLazyNarrow(
          f, pop.handlerEntry, pop.c0, pop.c1, pop.freeCount, argument, allowUserFfi);
    }

    /**
     * Cold {@code STM_RETRY} leg of {@link #unwindLazyWide} (Wave 29AW):
     * {@code retry#} propagates past the wide {@code catch#} without running
     * any handler, restoring the saved mask from the packed word's low byte.
     * The counts ride out in the discarded captures. Outlined cold so the
     * hot handler-install leg stays straight-line for C2. Register and mask
     * effects are exactly the {@link #unwindRetryCold} sequence over the
     * wide 3W6R extent.
     */
    private static int unwindLazyWideRetryCold(Fiber f) {
      int p = f.rsp;
      if (p >= 6) {
        Object[] rs = f.rs;
        rs[p - 1] = null;
        rs[p - 2] = null;
        rs[p - 3] = null;
        rs[p - 4] = null;
        rs[p - 5] = null;
        rs[p - 6] = null;
        f.rsp = p - 6;
        truncateCausalIfLive(f, f.committedR + f.rsp);
      } else {
        f.popR(); // wide Info
        f.popR(); // handler entry
        f.popR(); // c3 capture (possibly null)
        f.popR(); // c2 capture (possibly null)
        f.popR(); // c1 capture (possibly null)
        f.popR(); // c0 capture (possibly null)
      }
      f.popW(); // w1 lane: storage only, never the handler mask.
      f.popW(); // w0 lane: storage only, never the handler mask.
      f.mask = ((int) f.popW()) & 0xFF;
      f.dropTopSpecialIf(COMPILED_LAZY_WIDE);
      return Abi.RAISE;
    }

    /**
     * Cold-dispatcher install of a wide {@code catch#} handler (Wave 29AW):
     * the async/bounced/cross-segment path that the inline {@code
     * tryUnwindSyncRaiseLazyWideInline} declines. Materializes the handler
     * {@code Pap} from the frame's captures (the single cold-path
     * allocation, words-first then references with the free-order lane mask)
     * and runs the exact standard-path sequence: {@code STACK_OVERFLOW}
     * clears the fault first, then the direct {@link Apply#applyRefVoid}
     * transfer under the usual gates, else the shared {@link
     * #installHandler} tail with the canonical {@link #STANDARD_TRAMPOLINE}
     * marker and the materialized closure in {@code r[1]}. Register, mask,
     * poll-skip, and fuel effects in each leg are exactly the standard
     * {@link #unwind} legs over the same materialized closure.
     */
    private static int unwindLazyWide(Fiber f) {
      HsException raised = f.raised;
      String tag = raised == null ? null : raised.tag();
      if (tag == HsException.STM_RETRY || HsException.STM_RETRY.equals(tag)) {
        return unwindLazyWideRetryCold(f);
      }
      // Wave 29BA: the pop prologue is outlined (see unwindLazyPopWide)
      // so this leg stays under HotSpot's inline budget.
      // Slot-12: reused thread-local holder, zero heap per unwind.
      LazyCatchPop pop = CATCH_POP_CACHE.get();
      unwindLazyPopWide(f, pop);
      boolean allowUserFfi = isFastOrAllowUserFfi();
      // Wave 29BA: shared argument + direct-transfer tails (see
      // unwindLazyArgument, directHandlerTransfer).
      Object argument = unwindLazyArgument(f, raised, tag, allowUserFfi);
      // See Note [Direct-leg gate and wide dispatch budget].
      if (canTakeDirectLeg(f, raised, tag, allowUserFfi)) {
        // See Note [Pap-free sync catch transfer]: the immediate scalar
        // transfer runs first (zero allocation); any doubt falls through to
        // the exact previous materialize + transfer path below.
        int fast = tryDirectLazyTransferWide(f, pop.handlerEntry, pop.c0, pop.c1, pop.c2,
            pop.c3, pop.w0, pop.w1, pop.refCount, pop.wordCount, pop.laneMask, argument,
            raised, tag);
        if (fast != Integer.MIN_VALUE) {
          return fast;
        }
        Object closure = materializeLazyWidePap(pop.handlerEntry, pop.c0, pop.c1, pop.c2, pop.c3,
            pop.w0, pop.w1, pop.refCount, pop.wordCount, pop.laneMask);
        if (closure == null) {
          return faultRefWordCold(f, pop.refCount, pop.wordCount);
        }
        // Post-G/H phase attribution: the cold path materialized a Pap
        // (fail-closed nulls allocate nothing and fault above uncounted).
        RtsCounters.bumpSyncPapFallback();
        return directHandlerTransfer(f, closure, argument);
      }
      // Wave 5a: Pap-free typed transfer for structurally admissible handlers
      // (zero allocation, no trampoline hop); exotic shapes keep the exact
      // Pap + STANDARD_TRAMPOLINE install (see installWidePapCold).
      if (tryInstallLazyWide(f, pop.handlerEntry, pop.c0, pop.c1, pop.c2, pop.c3,
          pop.w0, pop.w1, pop.refCount, pop.wordCount, pop.laneMask, argument,
          allowUserFfi)) {
        return Abi.CONTINUE;
      }
      return installWidePapCold(f, pop, argument, allowUserFfi);
    }

    /*
     * Note [Zero-scratch wide Pap materialization]
     * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
     * The ofN fallback below (3..4 captured references, e.g. the {@code
     * Base.bracket} 3-ref handler) used to copy the frame lanes through two
     * scratch partition inputs (an {@code Object[4]} plus a {@code long[2]})
     * on top of the Pap itself, its {@code ofN} inputs, and their defensive
     * copies. The frame already stores each lane kind in free order
     * (references in {@code c0..c3}, words in {@code w0..w1}), so the k-th
     * free-order reference (word) is indexed directly through {@link
     * #refLane} (a {@code wi == 0} select), and no scratch array is
     * allocated on any admissible shape. The remaining arrays ({@code reps},
     * {@code words}, {@code rfs}) are the {@code ofN} inputs the {@code Pap}
     * contract copies, so they stay.
     *
     * <p>Invariants: the partition image is bit-for-bit the scratch version
     * (the envelope verdict in {@link #checkLazyWideEnvelope} proves the
     * mask's ref-bit count equals {@code refCount} and the lane total
     * equals {@code refCount + wordCount}, so every lane is classified
     * exactly once and the cursors never overrun); the fail-closed {@code
     * null} on envelope violation is unchanged.
     */
    /**
     * Wave 29AW: builds the handler {@code Pap} for {@link #unwindLazyWide}
     * from the popped wide-frame lanes. Words and references ride in free
     * order through the {@code laneMask} (bit {@code i} set iff capture
     * {@code i} is a reference lane); storage is words-first then references
     * with the free-order reps, exactly like the phase-1 flat {@code Pap}
     * shapes, so the saturated {@link Apply#applyRefVoid} transfer (words
     * into {@code f.w}, references plus the exception into {@code f.r})
     * delivers every capture to the handler entry. Shapes at or below
     * {@code 2} words by {@code 2} references use the flat constructors;
     * wider captures (3..4 references) use the array-backed {@link Pap#ofN}
     * with the handler descriptor. Returns {@code null} (fail-closed, the
     * caller faults) when the counts or the lane mask fall outside the
     * admitted {@code 0..4} reference / {@code 0..2} word envelope.
     *
     * <p>See Note [Zero-scratch wide Pap materialization] for the
     * scratch-free partition.
     */
    private static Object materializeLazyWidePap(Info handlerEntry, Object c0, Object c1,
        Object c2, Object c3, long w0, long w1, int refCount, int wordCount, int laneMask) {
      // Wave 5a: the envelope verdict is shared with tryInstallLazyWide (see
      // checkLazyWideEnvelope), so the two installs admit exactly the same
      // shapes; only the install differs.
      if (!checkLazyWideEnvelope(refCount, wordCount, laneMask)) {
        return null;
      }
      // Tiny shapes first: the 0..2-reference / 0-word envelopes below use
      // only the direct capture locals (identical to the partitioned refs by
      // the envelope verdict above), so they return before the partition
      // arrays are allocated — two fewer heap arrays per build.
      if (wordCount == 0 && refCount == 0) {
        return new Pap.C0(handlerEntry, 2);
      }
      if (wordCount == 0 && refCount == 1) {
        return new Pap.R1(handlerEntry, c0, 2);
      }
      if (wordCount == 0 && refCount == 2) {
        return new Pap.R2(handlerEntry, c0, c1, 2);
      }
      // B3: everything wider (the partitioned flat shapes plus the `ofN`
      // fallback) rides outlined (See Note [B3 Exception Async Inline
      // Budget]), so this entry stays under C2 `FreqInlineSize`. The
      // partition image and the fail-closed `null` are unchanged (See Note
      // [Zero-scratch wide Pap materialization]).
      return materializeLazyWidePapWideCold(handlerEntry, c0, c1, c2, c3, w0, w1,
          refCount, wordCount, laneMask);
    }

    /**
     * B3 cold tail of {@link #materializeLazyWidePap} (See Note
     * [B3 Exception Async Inline Budget]): the partitioned flat shapes plus
     * the `ofN` fallback for captures wider than 2 references at 0 words.
     * Verbatim move of the previously inline tail (same envelope already
     * proven by the caller, same constructors, same descriptor, same
     * fail-closed `null`); only the install site differs.
     */
    private static Object materializeLazyWidePapWideCold(Info handlerEntry, Object c0, Object c1,
        Object c2, Object c3, long w0, long w1, int refCount, int wordCount, int laneMask) {
      int total = refCount + wordCount;
      int mask = laneMask & 0x3F;
      // Partition free order into words-first / refs-first storage with
      // plain per-lane cursors: the i-th reference in free order is the
      // next reference slot, and likewise for words (See Note [Zero-scratch
      // wide Pap materialization]: the lanes index the frame captures
      // directly, no scratch partition inputs).
      byte[] reps = new byte[total];
      long[] words = new long[wordCount];
      Object[] rfs = new Object[refCount];
      int wi = 0;
      int ri = 0;
      for (int i = 0; i < total; i++) {
        if (((mask >>> i) & 1) != 0) {
          reps[i] = Abi.REP_REF;
          rfs[ri] = refLane(c0, c1, c2, c3, ri);
          ri++;
        } else {
          reps[i] = Abi.REP_INT;
          words[wi] = wi == 0 ? w0 : w1;
          wi++;
        }
      }
      if (wordCount <= 2 && refCount <= 2) {
        if (wordCount == 0) {
          return new Pap.R2(handlerEntry, rfs[0], rfs[1], 2);
        }
        byte[] canonical = Pap.canonicalReps(mask, total);
        if (wordCount == 1 && refCount == 0) {
          return new Pap.W1(handlerEntry, words[0], 2);
        }
        if (wordCount == 2 && refCount == 0) {
          return new Pap.W2(handlerEntry, words[0], words[1], 2);
        }
        if (wordCount == 1 && refCount == 1) {
          return new Pap.W1R1(handlerEntry, words[0], rfs[0], canonical, 2);
        }
        if (wordCount == 1) {
          return new Pap.W1R2(handlerEntry, words[0], rfs[0], rfs[1], canonical, 2);
        }
        if (refCount == 1) {
          return new Pap.W2R1(handlerEntry, words[0], words[1], rfs[0], canonical, 2);
        }
        return new Pap.W2R2(handlerEntry, words[0], words[1], rfs[0], rfs[1], canonical, 2);
      }
      // B3: the descriptor-name concat rides outlined (See Note
      // [B3 Hot-Cold Inline Splits] in MVar); identical descriptor.
      return Pap.ofN(papDescriptorCold(handlerEntry), handlerEntry, words, rfs,
          reps, 2);
    }

    /**
     * B3 cold builder (See Note [B3 Hot-Cold Inline Splits] in MVar):
     * the {@code name + "/pap"} descriptor concat for {@link
     * #materializeLazyWidePap}. Identical descriptor, zero concat
     * builders on the materialization leg.
     */
    private static Info papDescriptorCold(Info handlerEntry) {
      return Pap.descriptor(handlerEntry.name + "/pap");
    }

    /**
     * Free-order reference-lane read for {@link #materializeLazyWidePap}
     * (See Note [Zero-scratch wide Pap materialization]). The wide frame
     * stores captured references in free order in {@code c0..c3}, so lane
     * {@code k} is selected without a per-build scratch array. The caller
     * only reaches here with {@code 0 <= k < refCount <= 4} (see {@link
     * #checkLazyWideEnvelope}), so the final {@code else} names {@code c3}
     * exactly.
     */
    private static Object refLane(Object c0, Object c1, Object c2, Object c3, int k) {
      if (k == 0) {
        return c0;
      }
      if (k == 1) {
        return c1;
      }
      if (k == 2) {
        return c2;
      }
      return c3;
    }

    private static Object resolveRtsExceptionCaf(Object arg) {
      // Wave 30C: every placeholder checked below is a 0-field Con.C0,
      // while real Haskell SomeException values are at least Con.R2, so a
      // single class-word compare rejects user exceptions before the
      // identity comparisons below.
      if (!(arg instanceof Con.C0)) {
        return null;
      }
      String key = null;
      if (arg == RtsExceptions.underflow()) {
        key =
            "GHC.Internal.Exception.Type.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Exception.Type\",\"name\":\"underflowException\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.overflow()) {
        key =
            "GHC.Internal.Exception.Type.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Exception.Type\",\"name\":\"overflowException\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.divZero()) {
        key =
            "GHC.Internal.Exception.Type.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Exception.Type\",\"name\":\"divZeroException\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.nonTermination()) {
        key =
            "GHC.Internal.Control.Exception.Base.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Control.Exception.Base\",\"name\":\"nonTermination\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.stackOverflow()) {
        key =
            "GHC.Internal.IO.Exception.{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Exception\",\"name\":\"stackOverflow\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.allocationLimitExceeded()) {
        key =
            "GHC.Internal.IO.Exception.{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Exception\",\"name\":\"allocationLimitExceeded\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.blockedIndefinitelyOnMVar()) {
        key =
            "GHC.Internal.IO.Exception.{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Exception\",\"name\":\"blockedIndefinitelyOnMVar\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.blockedIndefinitelyOnSTM()) {
        key =
            "GHC.Internal.IO.Exception.{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Exception\",\"name\":\"blockedIndefinitelyOnSTM\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (PromptTagOps.isMissingPromptException(arg)) {
        // See Note [Missing-prompt raise for control0#].
        key =
            "GHC.Internal.Control.Exception.Base.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Control.Exception.Base\",\"name\":\"noMatchingContinuationPrompt\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.nestedAtomically()) {
        // w273-s3e: without this arm the placeholder reached the Haskell
        // handler unsubstituted and faulted on its SomeException cast.
        key =
            "GHC.Internal.Control.Exception.Base.{\"entity\":\"binding\",\"module\":\"GHC.Internal.Control.Exception.Base\",\"name\":\"nestedAtomically\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      } else if (arg == RtsExceptions.cannotCompactFunction()) {
        key =
            "GHC.Internal.IO.Exception.{\"entity\":\"binding\",\"module\":\"GHC.Internal.IO.Exception\",\"name\":\"cannotCompactFunction\",\"ns\":\"v\",\"unit\":\"ghc-internal\"}";
      }
      return key == null ? null : CafRegistry.lookup(key);
    }

    @Override
    public Info info(int label) {
      return COMPILED;
    }
  }

  /**
   * Wave 35E: the canonical marker's code. Performs the exact generated
   * {@code <catch-handler>} block transfer (handler from {@code r[1]} with
   * consumer-clear, exception from {@code r[0]}, one {@link Apply#applyRefVoid}
   * transfer), so a legacy install of the marker behaves exactly like a
   * legacy install of a per-site block. Reached only through the legacy
   * path; the standard path applies the handler closure directly without
   * entering this code.
   */
  private static final class StandardTrampoline extends Code {
    private StandardTrampoline() {}

    @Override
    public int run(int label, Fiber f) {
      Object handler = f.r[1];
      f.r[1] = null;
      Object ex = f.r[0];
      return Apply.applyRefVoid(f, handler, ex);
    }

    @Override
    public Info info(int label) {
      return STANDARD_TRAMPOLINE;
    }
  }
}
