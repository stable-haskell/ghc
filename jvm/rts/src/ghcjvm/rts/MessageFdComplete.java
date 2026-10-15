// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * fd-wait completion for one parked fiber (Goal 0024 fd-wait row).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge} object
 * identity, WE-9) so the owner can reject ABA wakes after a later
 * park. {@code READY} requeues plainly; {@code BAD_FD} requeues with
 * a synchronous {@code awaitEvent} IOError pending (raised at the
 * resume point regardless of mask, like the native primop outcome).
 */
public record MessageFdComplete(Fiber target, Object token, Outcome outcome, String failureText)
    implements Message {
  /** Existing completion shape for non-failure outcomes and legacy callers. */
  public MessageFdComplete(Fiber target, Object token, Outcome outcome) {
    this(target, token, outcome, null);
  }

  /**
   * Completion outcome: readiness observed; the fd went bad
   * (raise the synchronous {@code awaitEvent} IOError); the lane
   * worker died (failure text is applied by the owner); the lane shut
   * down (async {@code RESOURCE_CLOSED}, NioWait close shape).
   * Every outcome is token-checked at apply; stale ones no-op.
   */
  public enum Outcome {
    READY,
    BAD_FD,
    FAILED,
    CLOSED
  }

  public MessageFdComplete {
    if (target == null) {
      throw new NullPointerException("target");
    }
    if (token == null) {
      throw new NullPointerException("token");
    }
    if (outcome == null) {
      throw new NullPointerException("outcome");
    }
  }
}
