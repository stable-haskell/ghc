// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wake a blocked fiber onto the owner's run queue (W0.7 / WE-3).
 *
 * <p>{@code token} is the park cancel token ({@link WaitEdge} object identity,
 * WE-9) so the owner can reject ABA wakes after a later park. On a
 * {@link FiberState#DONE} target the owner refuses (ready refuses DONE).
 *
 * <p>See Note [B3 RTS Message Wakeup Hot-Path Budget] in {@link Message}: the
 * hot constructor keeps only null-check branches; refusal construction and
 * diagnostic rendering live in the cold {@code rejectNull*} / {@code
 * describe} builders below.
 */
public record MessageWakeup(Fiber target, Object token) implements Message {
  public MessageWakeup {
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
  private static String describe(Fiber target, Object token) {
    return "MessageWakeup[target=" + target + ", token=" + token + "]";
  }

  @Override
  public String toString() {
    return describe(target, token);
  }
}
