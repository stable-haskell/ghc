// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Sole funnel for cross-fiber effects (W0.7 / WE-3 / operator D2 Option 4).
 *
 * <p>Wake, {@code throwTo}, black-hole wake, blocked-indefinitely, and value
 * hand-off completion notices go through {@link #postToOwner}. A foreign
 * carrier may publish; only the owning capability applies. Under D2's first
 * implementation (one shared RTS lock), {@code postToOwner} may be a direct
 * call under that lock; the inbox API and drain obligations still exist so
 * Option 4 is the public shape from day one.
 *
 * <p>Together with {@link Fiber#park}, this is a Goal 0023 harness preemption
 * seam (WE-11). No other production {@code beforeX}/{@code duringX} hooks.
 *
 * <p>W0.7 freezes the interface only. Scheduler wiring is Goal 0023.
 */
public interface Waker {
  /**
   * Publish {@code message} for the owner of {@code fiber} to apply.
   *
   * @param fiber target fiber (must match {@link Message#target()})
   * @param message wake / throwTo / blocked-indefinitely / …
   */
  void postToOwner(Fiber fiber, Message message);
}
