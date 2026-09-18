// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Generic apply of one argument to an unknown function value (Goal 0006).
 *
 * <p>The target is a {@link Pap} (including a zero-capture function value). A
 * thunk must be entered before apply. Undersaturation leaves a larger PAP in
 * {@code f.r[0]} and returns {@link Abi#RETURN}; saturation installs arguments
 * and returns {@link Abi#CONTINUE} with {@code f.next} set to the function
 * entry. Oversaturation is not handled here: codegen pushes an APPLY frame
 * before calling when it knows surplus arguments remain.
 */
public final class Apply {
  private Apply() {}

  /** Apply one word-lane argument to {@code target}. */
  public static int applyWord(Fiber f, Object target, long w) {
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    Object result = pap.applyWord(w);
    return finish(f, result);
  }

  /** Apply one reference-lane argument to {@code target}. */
  public static int applyRef(Fiber f, Object target, Object arg) {
    Pap pap = asPap(f, target);
    if (pap == null) {
      return Abi.FAULT;
    }
    Object result = pap.applyRef(arg);
    return finish(f, result);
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
