// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Cross-fiber effect delivered through {@link Waker#postToOwner} (W0.7 / WE-3).
 *
 * <p>Owner drains at semantic safe points only (dispatcher between blocks), not
 * inside a block and not while holding an object lock (WD-4). Append order under
 * the shared RTS lock is Goal 0023 / R2-5; this freeze does not claim
 * single-threaded evidence of FIFO. On migrate, forward when {@link Fiber#capId}
 * mismatches; do not apply locally.
 *
 * <p>Reachability (REACHABILITY-AND-GC §4): every message holds a strong
 * {@link Fiber} reference that is a <em>scheduler administrative root</em>
 * owned by the capability inbox. It is neither {@link WaitEdge.EdgeClass#ADMIN_ONLY}
 * nor {@link WaitEdge.EdgeClass#RESOURCE_TO_WAITER}. Classification lands in the
 * Goal 0012 edge table; W0.7 freezes the obligation so an inbox cannot appear
 * unclassified.
 */
public sealed interface Message
    permits MessageWakeup,
        MessageThrowTo,
        MessageHandOffComplete,
        MessageBlackHoleWake,
        MessageBlockedIndefinitely,
        MessageFdComplete,
        MessageFdReadyComplete,
        MessageSafeIoComplete,
        MessageShutdown {
  /** Fiber the owner must apply this message to. */
  Fiber target();
}
