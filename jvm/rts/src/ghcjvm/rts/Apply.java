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

  /** Apply one word-lane argument to {@code target}. */
  public static int applyWord(Fiber f, Object target, long w) {
    if (target instanceof Thunk thunk) {
      return enterThenApplyWord(f, thunk, w);
    }
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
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
    Object result = pap.applyRef(arg);
    return finish(f, result);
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

  private static Pap asPap(Fiber f, Object target) {
    if (target instanceof Pap pap) {
      return pap;
    }
    if (target instanceof Info info && info.kind == Abi.FUNCTION) {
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
