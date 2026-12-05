// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Value hand-off completion notice (W0.7 / WE-3 / W1.3).
 *
 * <p>{@code token} is the park cancel token for ABA checks. {@code payloadSlot}
 * identifies where the owner (or prior foreign write under the shared lock)
 * left the handed-off value — typically a register index boxed as
 * {@link Integer}, or a wait-kind-specific slot object. Apply is Goal 0023.
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructor keeps only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below. The slot reference is stored as-is: no copy, no
 * re-boxing, so the post still allocates exactly the one record object.
 */
public record MessageHandOffComplete(Fiber target, Object token, Object payloadSlot)
    implements Message {
  public MessageHandOffComplete {
    if (target == null) {
      throw rejectNullTarget();
    }
    if (token == null) {
      throw rejectNullToken();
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
   * Cold diagnostic renderer (See Note [B3 RTS Message Wakeup Hot-Path
   * Budget]): the only string concatenation in this record, kept out of the
   * hot constructor and accessors. Output byte-identical to the generated
   * record rendering.
   */
  private static String describe(Fiber target, Object token, Object payloadSlot) {
    return "MessageHandOffComplete[target="
        + target
        + ", token="
        + token
        + ", payloadSlot="
        + payloadSlot
        + "]";
  }

  @Override
  public String toString() {
    return describe(target, token, payloadSlot);
  }
}
