// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Sole-VOID unknown apply (queue2-VOID, Goal 0024).
 *
 * <p>Exact-one-VOID contract (Q2-R2): delivers exactly one zero-width actual
 * to an unknown function value by delegating to {@link Apply#applyVoid}.
 * Any {@code voids != 1} faults before any mutation (no reserve, no push),
 * so the helper performs no count arithmetic and cannot overflow the stack
 * limit through integer wrap. Multi-VOID compiler admission stays excluded;
 * the helper matches the planned single-VOID Codegen change.
 *
 * <p>Explicit-stack discipline only: faults (non-function target,
 * non-positive or multi count) push nothing. No Java stack state is
 * load-bearing (INV-STACK-001/003).
 */
public final class Queue2VoidApply {
  private Queue2VoidApply() {}

  /**
   * Apply exactly one void actual to {@code target}.
   *
   * @param f the running fiber; registers, explicit stack, and {@code next}
   *     already hold every live Haskell value
   * @param target a {@link Thunk}, {@link Pap}, or {@link Info} of kind
   *     {@link Abi#FUNCTION}
   * @param voids number of void actuals; must be exactly {@code 1}
   * @return the dispatch status ({@link Abi#CONTINUE}, {@link Abi#RETURN},
   *     {@link Abi#ENTER}, {@link Abi#RAISE}, or {@link Abi#FAULT})
   */
  public static int applyVoids(Fiber f, Object target, int voids) {
    if (voids <= 0) {
      return f.fault("queue2 sole-void apply requires >= 1 void actuals, got " + voids);
    }
    boolean isFunction = target instanceof Thunk
        || target instanceof Pap
        || (target instanceof Info info && info.kind == Abi.FUNCTION);
    if (!isFunction) {
      return f.fault("apply of void# to a non-function value: "
          + (target == null ? "null" : target.getClass().getName()));
    }
    if (voids != 1) {
      return f.fault("queue2 sole-void apply requires exactly 1 void actual, got " + voids);
    }
    return Apply.applyVoid(f, target);
  }
}
