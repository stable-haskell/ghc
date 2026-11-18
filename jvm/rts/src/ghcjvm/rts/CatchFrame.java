// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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
   * Wave 30C: folded once at class load from the startup-time flag. When the
   * packaged/fast runtime is on, every {@code catch#} unwind level skips
   * the per-level {@code System.getProperty} map lookup; otherwise this is
   * false and {@link #isFastOrAllowUserFfi} delegates purely to {@link
   * Scheduler#isAllowUserFfi}, preserving mid-JVM property toggles.
   */
  private static final boolean FAST_GRANTED = Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * Wave 30C: true when the fast runtime was granted at startup (which the
   * packaged jars and the benchmark harness always pair with {@code
   * -Dghcjvm.allowUserFfi=true}) or the live {@code ghcjvm.allowUserFfi}
   * toggle allows user FFI. Semantics match the old direct {@link
   * Scheduler#isAllowUserFfi} read whenever {@code ghcjvm.fastRuntime} is
   * unset.
   */
  private static boolean isFastOrAllowUserFfi() {
    return FAST_GRANTED || Scheduler.isAllowUserFfi();
  }

  private static final CatchFrame CODE = new CatchFrame();
  private static final Info FRAME = Info.block(CODE, 0, Abi.RETURN_POINT, "<catch>", 0, 0, 1, 1);

  private static final Compiled COMPILED_CODE = new Compiled();
  private static final Info COMPILED =
      Info.block(COMPILED_CODE, 0, Abi.RETURN_POINT, "<catch-compiled>", 0, 0, 1, 2);

  public static Info frame() {
    return FRAME;
  }

  public static Info compiledFrame() {
    return COMPILED;
  }

  /** Exact catch identity: the direct frame or the compiled frame, nothing else. */
  public static boolean isFrame(Info info) {
    return info == FRAME || info == COMPILED;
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
    f.pushR(handler);
    f.pushInfo(FRAME);
    return true;
  }

  /**
   * Pushes the compiled 1W2REF layout: the saved mask word, then
   * bottom-to-top the Haskell handler closure, the trampoline Info, and the
   * compiled catch Info. The 1W3R reservation happens atomically before any
   * mutation, so a failed reservation leaves no partial frame. Returns false
   * when reserve fails (raised is set).
   */
  public static boolean pushCompiled(
      Fiber f, Info trampoline, Object handlerClosure, int savedMask) {
    if (!f.reserve(1, 3)) {
      return false;
    }
    f.pushW(savedMask);
    f.pushR(handlerClosure);
    f.pushR(trampoline);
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
    if (!f.reserve(1, 4)) {
      return false;
    }
    f.pushW(savedMask);
    f.pushR(handlerClosure);
    f.pushR(trampoline);
    f.pushInfo(COMPILED);
    f.pushInfo(popCatch);
    return true;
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
    if (f.stackDepthRefs() != expectedDepthRefs || f.topInfo() != expectedPopCatch) {
      return false;
    }
    f.popR(); // pop-catch Info
    f.popR(); // compiledCatch Info
    f.popR(); // trampoline Info
    f.popR(); // handler closure
    f.popW(); // savedMask word
    if (f.pollFlags != 0 || f.hasPendingAsync()) {
      f.fuel = 0L;
      return false;
    }
    return isFastOrAllowUserFfi()
        && !f.checking
        && --f.fuel > 0;
  }

  @Override
  public int run(int label, Fiber f) {
    return f.fault("RETURN into <catch>");
  }

  @Override
  public int unwind(Fiber f) {
    f.popR();
    // STM retry is not a user exception — propagate past catch# (W1.4).
    if (f.raised != null && HsException.STM_RETRY.equals(f.raised.tag())) {
      f.popR(); // handler
      f.mask = (int) f.popW();
      return Abi.RAISE;
    }
    Info handler = (Info) f.popR();
    f.popW(); // saved install word: storage only, never the handler mask.
    // Pinned native rule (Exception.cmm:579-620, T23513): the handler runs
    // masked at least interruptibly, and the raise-context (pre-catch) mask
    // is restored exactly when it returns.
    installHandler(f, handler, handlerArgument(f.raised), isFastOrAllowUserFfi());
    return Abi.CONTINUE;
  }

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
    int raiseMask = f.mask;
    // WT-7-5: mask condition first so the common unmasked catch# never pays
    // even the cached read; the snapshot still honors dynamic
    // System.setProperty toggles whenever the mask condition holds.
    if ((raiseMask != Abi.UNMASKED || f.topIsMaskFrame(raiseMask)) && allowUserFfi) {
      // Native Exception.cmm:601 only pushes a mask restore frame when
      // entering the handler from UNMASKED (changing mask to MASKED_INTERRUPTIBLE).
    } else {
      f.pushW(raiseMask);
      f.pushInfo(MaskFrame.frame());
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
    if (HsException.USER.equals(raised.tag()) || raised.payload() != null) {
      return raised.payload();
    }
    return raised;
  }

  @Override
  public Info info(int label) {
    return FRAME;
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
      f.popR(); // compiled Info
      // STM retry bypasses the handler: drop both refs, restore the saved
      // mask, keep propagating.
      if (f.raised != null && HsException.STM_RETRY.equals(f.raised.tag())) {
        f.popR(); // trampoline
        f.popR(); // handler closure
        f.mask = (int) f.popW();
        return Abi.RAISE;
      }
      Info trampoline = (Info) f.popR();
      Object closure = f.popR();
      f.popW(); // saved install word: storage only, never the handler mask.
      // The trampoline reads the handler closure from r1 (0W2R/arity2, no
      // stack pop), so the restore goes atop the freed slots (popped 1W+3R,
      // push 1W+1R). The install cannot fail.
      Object argument = handlerArgument(f.raised);
      // D-103: clear the stack-overflow fault on every compiled unwind, not
      // only under allowUserFfi (installHandler below repeats the clear).
      f.clearStackOverflowFault();
      // W20-3: one snapshot per unwind, shared with installHandler below
      // (was two Hashtable lookups per level).
      boolean allowUserFfi = isFastOrAllowUserFfi();
      if (allowUserFfi) {
        if (f.raised != null && HsException.STACK_OVERFLOW.equals(f.raised.tag())) {
          f.clearFault();
        }
        Object resolved = resolveRtsExceptionCaf(argument);
        if (resolved != null) {
          argument = resolved;
        }
      }
      f.r[1] = closure;
      installHandler(f, trampoline, argument, allowUserFfi);
      return Abi.CONTINUE;
    }

    private static Object resolveRtsExceptionCaf(Object arg) {
      // Wave 30C: every placeholder checked below is a 0-field Con.C0,
      // while real Haskell SomeException values are at least Con.R2, so a
      // single class-word compare rejects user exceptions before the eight
      // identity comparisons below (verified against RtsExceptions).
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
      }
      return key == null ? null : CafRegistry.lookup(key);
    }

    @Override
    public Info info(int label) {
      return COMPILED;
    }
  }
}
