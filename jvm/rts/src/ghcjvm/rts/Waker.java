// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Sole funnel for cross-fiber effects (W0.7 / WE-3 / operator D2 Option 4).
 *
 * <p>Wake, {@code throwTo}, black-hole wake, hand-off completion,
 * blocked-indefinitely, and shutdown notices go through {@link #postToOwner}.
 * A foreign carrier may publish; only the owning capability applies. Under
 * D2's first implementation every publisher holds {@link RtsLock#LOCK} across
 * the foreign register write and this post; the unlock (or the owner's later
 * acquisition of the posted {@link Message}) is the release/acquire edge for
 * those writes (WE-2 / INV-RTS-004).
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
   * @param message wake / throwTo / hand-off / black-hole / shutdown / …
   */
  void postToOwner(Fiber fiber, Message message);
}
