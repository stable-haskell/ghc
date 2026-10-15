// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wait resource that can cancel a parked fiber (W0.7).
 *
 * <p>Link and unlink run under the blocker's guard (the shared {@link RtsLock}
 * for D2's first implementation). The {@code token} is the identity returned by
 * {@link Fiber#park(Fiber, Blocker, WaitEdge)} (the {@link WaitEdge} object for
 * WE-9). Replaces ad-hoc {@code cancel(Fiber)} and the
 * {@link Fiber#clearBlockForAsync()} instanceof chain once Goal 0023 wires
 * producers.
 */
public interface Blocker {
  /** Declared interruptibility of this wait kind. */
  Interruptibility interruptibility();

  /**
   * Link {@code fiber} into this wait resource under the blocker's guard.
   * Called by {@link Fiber#park} while the guard is held (WE-1).
   *
   * @param fiber the parking waiter
   * @param edge settled wait-edge (token carrier)
   */
  void link(Fiber fiber, WaitEdge edge);

  /**
   * Attempt to unlink {@code fiber} identified by {@code token}.
   *
   * @param fiber the parked waiter
   * @param token cancel token from {@link Fiber#park}; typically the
   *     {@link WaitEdge} object identity
   */
  CancelResult cancel(Fiber fiber, Object token);

  /**
   * Owner wake-application unlink hook, called under the guard after
   * the fiber transitions to READY with its token cleared. Lanes
   * whose {@link #cancel} is nonmutating (a settled request must
   * survive a late async cancel until the owner applies the wake)
   * remove the exact {@code (fiber, token)} waiter here. Default
   * no-op: lanes that unlink in {@link #cancel} keep that behavior.
   *
   * @param fiber the woken waiter
   * @param token the applied wake token, identity-matched
   */
  default void afterWake(Fiber fiber, Object token) {}
}
