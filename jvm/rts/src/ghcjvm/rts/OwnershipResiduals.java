// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Named ownership residuals for W1.2 (O2R-7 / verdict Also-list item 6).
 *
 * <p>These sites are <em>not</em> converted in this slice; they remain on the
 * legacy path until the owning work package lands. Documented here so W1.3+
 * does not treat them as forgotten holes.
 *
 * <ul>
 *   <li>{@link Scheduler#throwTo} — owner-carrier delivery still uses the sync
 *       {@link AsyncHarness} path; foreign / unbound callers park on
 *       {@link ThrowToBlocker} whose {@code link} {@link Waker#postToOwner}
 *       {@link MessageThrowTo} only (R-3 / OU-6: never mutate shared
 *       AsyncHarness / {@code pending} before the ownership check).
 *   <li>{@link Thunk} black-hole park/publish — still clears {@code blockedOn}
 *       from the publishing carrier and does not use {@link Fiber#park};
 *       conversion is <b>W1.7</b> ({@link MessageBlackHoleWake}).
 *   <li>Message kinds posted only by the iface harness today (production WP
 *       that will post each): {@link MessageThrowTo} (W1.6; also posted by
 *       foreign {@code throwTo} as of this delta),
 *       {@link MessageBlackHoleWake} (W1.7), {@link MessageBlockedIndefinitely}
 *       (Timer/NIO close posts it as of W1.2-r3; HRP detection remains Goal
 *       0012), {@link MessageShutdown} (scheduler teardown / W1.2 apply path).
 * </ul>
 */
public final class OwnershipResiduals {
  private OwnershipResiduals() {}
}
