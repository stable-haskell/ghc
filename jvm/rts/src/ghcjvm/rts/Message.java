// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Cross-fiber effect delivered through {@link Waker#postToOwner} (W0.7 / WE-3).
 *
 * <p>Owner drains at semantic safe points only (dispatcher between blocks), not
 * inside a block and not while holding an object lock (WD-4). Append is FIFO
 * (Goal 0008 / R2-5). On migrate, forward when {@link Fiber#capId} mismatches;
 * do not apply locally.
 */
public sealed interface Message
    permits MessageWakeup, MessageThrowTo, MessageBlockedIndefinitely {
  /** Fiber the owner must apply this message to. */
  Fiber target();
}
