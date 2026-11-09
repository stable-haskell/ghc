// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Generic apply of one argument to an unknown function value (Goal 0006).
 *
 * <p>The target is a {@link Pap} (including a zero-capture function value). A
 * thunk must be entered before apply. Undersaturation leaves a larger PAP in
 * {@code f.r[0]} and returns {@link Abi#RETURN}; saturation installs arguments
 * and returns {@link Abi#CONTINUE} with {@code f.next} set to the function
 * entry. Oversaturation and apply-of-thunk push an {@link ApplyFrame} on the
 * explicit stack (ADR 0013 §4) then ENTER or continue as needed.
 */
public final class Apply {
  private Apply() {}

  private static final boolean ALLOW_USER_FFI = Boolean.getBoolean("ghcjvm.allowUserFfi");

  private static boolean canFastSaturate(Fiber f, Pap pap) {
    return ALLOW_USER_FFI
        && !f.checking
        && !f.deliveringAsync
        && !f.allocLimitEnabled
        && !f.skipAsyncPoll
        && f.deferredAsync == null
        && !f.hasPendingAsync()
        && f.canSaturateFromStack(pap.arityLeft - 1);
  }

  /** Apply one word-lane argument to {@code target}. */
  public static int applyWord(Fiber f, Object target, long w) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyWord(f, thunk, w);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 1) {
      return Pap.enterWithWord(f, pap, w);
    }
    if (canFastSaturate(f, pap)) {
      int st = Pap.enterFromStack(f, pap, 0, w, null);
      if (st >= 0) {
        return st;
      }
    }
    Object result = pap.applyWord(w);
    return finish(f, result);
  }

  /** Apply one reference-lane argument to {@code target}. */
  public static int applyRef(Fiber f, Object target, Object arg) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyRef(f, thunk, arg);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    if (pap.arityLeft == 1) {
      return Pap.enterWithRef(f, pap, arg);
    }
    if (canFastSaturate(f, pap)) {
      int st = Pap.enterFromStack(f, pap, 1, 0L, arg);
      if (st >= 0) {
        return st;
      }
    }
    Object result = pap.applyRef(arg);
    return finish(f, result);
  }

  /**
   * Deliver one void actual to {@code target} (ADR 0018 §1/§3, the
   * {@code stg_ap_v} analogue with the thunk path).
   *
   * <ul>
   *   <li>PAP or FUNCTION with formal arity ≥ 1: decrement by exactly one;
   *       enter at 0.
   *   <li>THUNK (any state; blackhole behaviour belongs to {@link Thunk#enter})
   *       or FUNCTION with formal arity 0: push the marker-only void frame,
   *       then ENTER.
   *   <li>Anything else: the named fault (target-defined, unreachable from
   *       admitted GHC output).
   * </ul>
   */
  public static int applyVoid(Fiber f, Object target) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyVoid(f, thunk);
    }
    // D-089: an ApStack action (e.g. a suspended mkWeak# finalizer) enters
    // like a thunk instead of faulting: push the void frame, then ENTER,
    // which runs the suspended computation via the Dispatcher ApStack arm.
    if (target instanceof ApStack ap) {
      if (!f.reserve(0, 1)) {
        return f.reserveFailed();
      }
      f.pushInfo(ApplyFrame.voidFrame());
      f.r[0] = ap;
      return Abi.ENTER;
    }
    if (target instanceof Pap pap) {
      if (pap.arityLeft == 1) {
        return Pap.enterWithVoid(f, pap);
      }
      if (canFastSaturate(f, pap)) {
        int st = Pap.enterFromStack(f, pap, 2, 0L, null);
        if (st >= 0) {
          return st;
        }
      }
      Object result = pap.applyVoid();
      return finish(f, result);
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity == 0) {
        if (!f.reserve(0, 1)) {
          return f.reserveFailed();
        }
        f.pushInfo(ApplyFrame.voidFrame());
        f.next = info;
        return Abi.CONTINUE;
      }
      Pap pap = Pap.ofFunction(info);
      if (pap.arityLeft == 1) {
        return Pap.enterWithVoid(f, pap);
      }
      if (canFastSaturate(f, pap)) {
        int st = Pap.enterFromStack(f, pap, 2, 0L, null);
        if (st >= 0) {
          return st;
        }
      }
      Object result = pap.applyVoid();
      return finish(f, result);
    }
    f.fault("apply of void# to a non-function value: "
        + (target == null ? "null" : target.getClass().getName()));
    return Abi.FAULT;
  }

  /** Force {@code thunk}, then apply the word argument to the result. */
  private static int enterThenApplyWord(Fiber f, Thunk thunk, long w) {
    if (!f.reserve(1, 2)) {
      return f.reserveFailed();
    }
    f.pushW(w);
    f.pushInfo(ApplyFrame.word());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  /** Force {@code thunk}, then apply the reference argument to the result. */
  private static int enterThenApplyRef(Fiber f, Thunk thunk, Object arg) {
    if (!f.reserve(0, 3)) {
      return f.reserveFailed();
    }
    f.pushR(arg);
    f.pushInfo(ApplyFrame.ref());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  /** Force {@code thunk}, then deliver the void to the forced function (VD-2 case (a)). */
  private static int enterThenApplyVoid(Fiber f, Thunk thunk) {
    if (!f.reserve(0, 1)) {
      return f.reserveFailed();
    }
    f.pushInfo(ApplyFrame.voidFrame());
    f.r[0] = thunk;
    return Abi.ENTER;
  }

  private static Pap asPap(Fiber f, Object target) {
    if (target instanceof Pap pap) {
      return pap;
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      if (info.formalArity < 1) {
        f.fault("apply of lane argument to formal-0 function (entered, never a value): " + info.name);
        return null;
      }
      return Pap.ofFunction(info);
    }
    f.fault(
        "apply of non-function: " + (target == null ? "null" : target.getClass().getName()));
    return null;
  }

  private static int finish(Fiber f, Object result) {
    if (result instanceof Pap pap) {
      f.r[0] = pap;
      return Abi.RETURN;
    }
    if (result instanceof Pap.Saturated sat) {
      return Pap.enter(f, sat);
    }
    return f.fault("PAP apply returned unexpected " + result.getClass().getName());
  }
}
