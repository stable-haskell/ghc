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
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructors keep only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below.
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
      throw rejectNullTarget();
    }
    if (token == null) {
      throw rejectNullToken();
    }
    if (outcome == null) {
      throw rejectNullOutcome();
    }
  }

  /**
   * Cold refusal builder (See Note [B3 RTS Message Wakeup Hot-Path Budget]):
   * the exception object lives out of line so the hot constructor pays zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNullTarget() {
    return new NullPointerException("target");
  }

  /**
   * Cold refusal builder (See Note [B3 RTS Message Wakeup Hot-Path Budget]):
   * the exception object lives out of line so the hot constructor pays zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNullToken() {
    return new NullPointerException("token");
  }

  /**
   * Cold refusal builder (See Note [B3 RTS Message Wakeup Hot-Path Budget]):
   * the exception object lives out of line so the hot constructor pays zero
   * {@code new} on the success path. Message verbatim.
   */
  private static NullPointerException rejectNullOutcome() {
    return new NullPointerException("outcome");
  }

  /**
   * Cold diagnostic renderer (See Note [B3 RTS Message Wakeup Hot-Path
   * Budget]): the only string concatenation in this record, kept out of the
   * hot constructors and accessors. Output byte-identical to the generated
   * record rendering.
   */
  private static String describe(
      Fiber target, Object token, Outcome outcome, String failureText) {
    return "MessageFdComplete[target="
        + target
        + ", token="
        + token
        + ", outcome="
        + outcome
        + ", failureText="
        + failureText
        + "]";
  }

  @Override
  public String toString() {
    return describe(target, token, outcome, failureText);
  }
}
